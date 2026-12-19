;;; test-agent-shell-workflow-multi-package.el --- Tests for multi-package workflow -*- lexical-binding: t; -*-

;;; Commentary:
;; Unit and end-to-end ERT tests for `agent-shell-workflow-multi-package'.
;; Uses isolated temporary Git repositories and mocked process/prompt/GitHub
;; adapters so no network or real `gh' calls occur.

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'agent-shell-workflow-multi-package)

(defvar magit-dash-repo-list)

(defun test-asw-mp--init-temp-repo (name &optional dirty-file)
  "Create a temporary Git repository named NAME with one initial commit.
When DIRTY-FILE is non-nil, leave an uncommitted file in the working tree."
  (let* ((root (make-temp-file (format "asw-mp-%s-" name) t))
         (default-directory root))
    (call-process "git" nil nil nil "init" "-b" "main")
    (call-process "git" nil nil nil "config" "user.name" "Test")
    (call-process "git" nil nil nil "config" "user.email" "test@example.com")
    (with-temp-file (expand-file-name "README.md" root)
      (insert "# Test\n"))
    (call-process "git" nil nil nil "add" "README.md")
    (call-process "git" nil nil nil "commit" "-m" "chore: init")
    (when dirty-file
      (with-temp-file (expand-file-name dirty-file root)
        (insert ";; modified\n")))
    (file-name-as-directory root)))

(ert-deftest test-asw-mp-resolve-repos-by-tag-and-group ()
  "Resolve repositories by `magit-dash' tag and `agent-shell-workflow' group."
  (let* ((r1 (test-asw-mp--init-temp-repo "pkg-a"))
         (r2 (test-asw-mp--init-temp-repo "pkg-b"))
         (magit-dash-repo-list (list (list :name "pkg-a" :path r1 :tags '(emacs))
                                     (list :name "pkg-b" :path r2 :tags '(golang))))
         (agent-shell-workflow-repo-groups `((emacs-pkgs . (,r1 ,r2)))))
    (unwind-protect
        (cl-letf (((symbol-function 'magit-dash-repo-tags)
                   (lambda (r) (plist-get r :tags)))
                  ((symbol-function 'magit-dash-repo-path)
                   (lambda (r) (plist-get r :path))))
          (should (equal (agent-shell-workflow-multi-package-resolve-repos :tag 'emacs)
                         (list r1)))
          (should (equal (agent-shell-workflow-multi-package-resolve-repos :group 'emacs-pkgs)
                         (list r1 r2)))
          (should-error (agent-shell-workflow-multi-package-resolve-repos :tag 'missing)
                        :type 'user-error))
      (delete-directory r1 t)
      (delete-directory r2 t))))

(ert-deftest test-asw-mp-inspect-repo-detects-dirty-and-clean ()
  "Detect dirty vs clean repositories and derive package symbol."
  (let* ((dirty (test-asw-mp--init-temp-repo "foo.el" "foo.el"))
         (clean (test-asw-mp--init-temp-repo "bar")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--resolve-repo-slug)
                   (lambda (&optional _r) "tychoish/test")))
          (let ((d-info (agent-shell-workflow-multi-package-inspect-repo dirty))
                (c-info (agent-shell-workflow-multi-package-inspect-repo clean)))
            (should (plist-get d-info :dirty-p))
            (should-not (plist-get c-info :dirty-p))
            (should (eq (plist-get d-info :package-name)
                        (intern (replace-regexp-in-string
                                 "\\.el\\'" ""
                                 (file-name-nondirectory
                                  (directory-file-name dirty))))))))
      (delete-directory dirty t)
      (delete-directory clean t))))

(ert-deftest test-asw-mp-classify-ci-runs ()
  "Classify GitHub Actions runs accurately for expected SHA."
  (let ((sha "abcdef1234567890"))
    ;; No runs yet -> pending
    (should (eq (plist-get (agent-shell-workflow-multi-package--classify-ci-runs nil sha)
                           :verdict)
                'pending))
    ;; Running check -> pending
    (should (eq (plist-get (agent-shell-workflow-multi-package--classify-ci-runs
                            `(((headSha . ,sha) (status . "in_progress") (conclusion . nil)))
                            sha)
                           :verdict)
                'pending))
    ;; Failure -> failed with failing checks
    (let ((fail-res (agent-shell-workflow-multi-package--classify-ci-runs
                     `(((headSha . ,sha) (status . "completed")
                        (conclusion . "failure") (displayTitle . "lint")
                        (url . "https://example.invalid/1")))
                     sha)))
      (should (eq (plist-get fail-res :verdict) 'failed))
      (should (= (length (plist-get fail-res :failing-checks)) 1)))
    ;; Success -> succeeded
    (should (eq (plist-get (agent-shell-workflow-multi-package--classify-ci-runs
                            `(((headSha . ,sha) (status . "completed")
                               (conclusion . "success")))
                            sha)
                           :verdict)
                'succeeded))))

(ert-deftest test-asw-mp-parse-gptel-commits ()
  "Validate structured JSON commit proposals from gptel."
  (let ((parsed (agent-shell-workflow-multi-package--parse-gptel-commits
                 "{\"summary\":\"two commits\",\"commits\":[{\"message\":\"feat: a\",\"files\":[\"a.el\"]}]}")))
    (should (equal (plist-get parsed :summary) "two commits"))
    (should (= (length (plist-get parsed :commits)) 1))
    (should-not (agent-shell-workflow-multi-package--parse-gptel-commits "not-json"))
    (should-not (agent-shell-workflow-multi-package--parse-gptel-commits
                 "{\"summary\":\"empty\",\"commits\":[{\"message\":\"\",\"files\":[]}]}"))))

(ert-deftest test-asw-mp-end-to-end-together-fix-ci-and-rebuild ()
  "Walk through together commit, push, fix-ci review loop, ELPAish rebuild, and upgrade."
  (let* ((dirty (test-asw-mp--init-temp-repo "alpha" "alpha.el"))
         (clean (test-asw-mp--init-temp-repo "beta"))
         (agent-shell-workflow-multi-package--runs (make-hash-table :test #'equal))
         (prompts nil)
         (dispatched nil)
         (rebuilt nil)
         (upgraded nil)
         (ci-verdict 'failed)
         (run-id nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--resolve-repo-slug)
                   (lambda (&optional r)
                     (if (equal r clean) "tychoish/beta" "tychoish/alpha")))
                  ((symbol-function 'agent-shell-workflow-multi-package--prompt-user)
                   (lambda (&rest args)
                     (push (plist-get args :id) prompts)
                     (let ((opts (plist-get args :options))
                           (cb (plist-get args :callback)))
                       (cond
                        ((string-prefix-p "mp-commit-" (plist-get args :id))
                         (funcall cb (car opts)))
                        ((string-prefix-p "mp-push-" (plist-get args :id))
                         (funcall cb "Push and watch CI"))
                        ((string-prefix-p "mp-fix-review-" (plist-get args :id))
                         (funcall cb "Approve, commit, and push fixes"))
                        ((string-prefix-p "mp-post-ci-" (plist-get args :id))
                         (funcall cb "Rebuild ELPAish locally & wait, then arch-elpa-upgrade-packages"))))))
                  ((symbol-function 'agent-shell-workflow-dispatch)
                   (lambda (id &rest keys)
                     (push (cons id keys) dispatched)
                     (cond
                      ((eq id 'multi-package-commit)
                       (let ((default-directory dirty))
                         (call-process "git" nil nil nil "add" "alpha.el")
                         (call-process "git" nil nil nil "commit" "-m" "feat: add alpha"))
                       (agent-shell-workflow-multi-package--on-commit-done
                        (plist-get (plist-get keys :args) :multi-package-run-id)))
                      ((eq id 'multi-package-fix-ci)
                       (with-temp-file (expand-file-name "alpha.el" dirty)
                         (insert ";; fixed\n"))
                       (setq ci-verdict 'succeeded)
                       (agent-shell-workflow-multi-package--on-fix-ci-done
                        (plist-get (plist-get keys :args) :multi-package-run-id))))))
                  ((symbol-function 'agent-shell-workflow-multi-package--run-git-async-list)
                   (lambda (dirs _args-fn cb)
                     (funcall cb (seq-map (lambda (d) (cons d (list :ok t :output "pushed"))) dirs))))
                  ((symbol-function 'run-with-timer)
                   (lambda (_secs _repeat _fn) 'fake-timer))
                  ((symbol-function 'cancel-timer) #'ignore)
                  ((symbol-function 'agent-shell-workflow-multi-package--fetch-runs-async)
                   (lambda (slug cb)
                     (let* ((dir (if (equal slug "tychoish/beta") clean dirty))
                            (default-directory dir)
                            (sha (string-trim
                                  (shell-command-to-string "git rev-parse HEAD")))
                            (verdict (if (equal slug "tychoish/beta") 'succeeded ci-verdict)))
                       (funcall cb
                                (if (eq verdict 'failed)
                                    `(((headSha . ,sha) (status . "completed")
                                       (conclusion . "failure") (displayTitle . "ert")))
                                  `(((headSha . ,sha) (status . "completed")
                                     (conclusion . "success") (displayTitle . "ert"))))))))
                  ((symbol-function 'elpaish-ops-rebuild)
                   (lambda (&rest args)
                     (setq rebuilt args)
                     (list :status "ok" :count 1)))
                  ((symbol-function 'arch-elpa-upgrade-packages)
                   (lambda (&rest args)
                     (setq upgraded args))))
          (let ((arch-elpa--active-plan nil)
                (arch-elpa-packages-list nil))
            (setq run-id (agent-shell-workflow-multi-package-run
                          :repos (list dirty clean)
                          :commit-mode 'together))
            ;; Trigger first CI poll (failure -> fix-ci -> review -> push)
            (agent-shell-workflow-multi-package--poll-ci-tick run-id)
            ;; Trigger second CI poll (success -> post-CI prompt -> rebuild + upgrade)
            (agent-shell-workflow-multi-package--poll-ci-tick run-id)
            (let ((run (map-elt agent-shell-workflow-multi-package--runs run-id)))
              (should (eq (plist-get run :state) 'completed))
              (should (= (plist-get run :ci-round) 1))
              (should (assoc 'multi-package-commit dispatched))
              (should (assoc 'multi-package-fix-ci dispatched))
              (should (equal (plist-get rebuilt :behind-only) t))
              (should (memq :refresh upgraded))
              (should (= (length prompts) 4)))))
      (delete-directory dirty t)
      (delete-directory clean t))))

(ert-deftest test-asw-mp-serial-and-gptel-and-cancel ()
  "Verify serial queue watcher, gptel commit mode, and cancellation cleanup."
  (let* ((dirty (test-asw-mp--init-temp-repo "gamma" "gamma.el"))
         (agent-shell-workflow-multi-package--runs (make-hash-table :test #'equal))
         (agent-shell-workflow-multi-package--serial-watchers (make-hash-table :test #'equal))
         (pushed-to-post-ci nil))
    (unwind-protect
        (progn
          ;; 1. Serial mode via queue item completion hook
          (cl-letf (((symbol-function 'agent-shell-workflow-multi-package--prompt-user)
                     (lambda (&rest args)
                       (let ((id (plist-get args :id))
                             (cb (plist-get args :callback)))
                         (cond
                          ((string-prefix-p "mp-commit-" id)
                           (funcall cb "Commit via per-repo agent-shell-queue (serial)"))
                          ((string-prefix-p "mp-push-" id)
                           (funcall cb "Skip CI & go to ELPAish/Upgrade"))
                          ((string-prefix-p "mp-post-ci-" id)
                           (setq pushed-to-post-ci t)
                           (funcall cb "Complete without upgrading"))))))
                    ((symbol-function 'agent-shell-workflow-dispatch-group)
                     (lambda (_id dirs &rest _keys)
                       (let ((default-directory dirty))
                         (call-process "git" nil nil nil "add" "gamma.el")
                         (call-process "git" nil nil nil "commit" "-m" "feat: serial"))
                       (list (cons (car dirs) "q-item-99")))))
            (let ((run-id (agent-shell-workflow-multi-package-run
                           :repos (list dirty)
                           :commit-mode 'serial)))
              (should (equal (map-elt agent-shell-workflow-multi-package--serial-watchers "q-item-99")
                             run-id))
              (agent-shell-workflow-multi-package--on-queue-item-done "buf" '(:id "q-item-99"))
              (should pushed-to-post-ci)
              (should (eq (plist-get (map-elt agent-shell-workflow-multi-package--runs run-id) :state)
                          'completed))))

          ;; 2. gptel commit proposal + cancel
          (with-temp-file (expand-file-name "delta.el" dirty)
            (insert ";; delta\n"))
          (let ((gptel-called nil)
                (cancelled-timer nil))
            (cl-letf (((symbol-function 'agent-shell-workflow-multi-package--prompt-user)
                       (lambda (&rest args)
                         (let ((id (plist-get args :id))
                               (cb (plist-get args :callback)))
                           (cond
                            ((string-prefix-p "mp-commit-" id)
                             (funcall cb "Propose commits via gptel & confirm"))
                            ((string-prefix-p "mp-gptel-" id)
                             (funcall cb "Apply commits"))
                            ((string-prefix-p "mp-push-" id)
                             (funcall cb "Cancel"))))))
                      ((symbol-function 'gptel-request)
                       (lambda (_prompt &rest keys)
                         (setq gptel-called t)
                         (funcall (plist-get keys :callback)
                                  "{\"summary\":\"add delta\",\"commits\":[{\"message\":\"feat: delta\",\"files\":[\"delta.el\"]}]}"
                                  nil)))
                      ((symbol-function 'cancel-timer)
                       (lambda (tm) (setq cancelled-timer tm))))
              (let ((run-id (agent-shell-workflow-multi-package-run
                             :repos (list dirty)
                             :commit-mode 'gptel)))
                (should gptel-called)
                (let ((run (map-elt agent-shell-workflow-multi-package--runs run-id)))
                  (should (eq (plist-get run :state) 'cancelled))
                  (ignore cancelled-timer))))))
      (delete-directory dirty t))))

(provide 'test-agent-shell-workflow-multi-package)
;;; test-agent-shell-workflow-multi-package.el ends here
