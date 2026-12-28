;;; test-agent-shell-workflow-task-source.el --- Task-source adapter tests -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT tests for Org/Denote, Beads (`bd'), and `beads_rust' (`br') adapters.

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(require 'test-helper)
(require 'agent-shell-workflow-task-source)

(defconst test-asw-ts--org
  "* Tasks
** TODO Alpha task
:PROPERTIES:
:CUSTOM_ID: alpha
:MODEL_TIER: deep
:VERIFY_COMMAND: make test
:RUNTIME: gptel-agent
:END:
See [[denote:20261225T054534][Fleet plan]].
** TODO Beta task
:PROPERTIES:
:CUSTOM_ID: beta
:END:
")

(defmacro test-asw-ts--with-org (var &rest body)
  "Run BODY with VAR bound to a source over a temp Org fixture."
  (declare (indent 1))
  `(let* ((file (make-temp-file "asw-ts-" nil ".org" test-asw-ts--org))
          (,var (list :backend 'org-denote :file file))
          (agent-shell-workflow-task-source--backends nil))
     (agent-shell-workflow-task-source-register-builtin)
     (unwind-protect
         (progn ,@body)
       (when-let* ((b (find-buffer-visiting file)))
         (with-current-buffer b (set-buffer-modified-p nil))
         (kill-buffer b))
       (delete-file file))))

(ert-deftest test-asw-task-source-org-roundtrip ()
  (test-asw-ts--with-org src
    (let ((ready (plist-get (agent-shell-workflow-task-list-ready src) :tasks)))
      (should (= (length ready) 2))
      (let ((alpha (car ready)))
        (should (equal (plist-get alpha :id) "alpha"))
        (should (equal (plist-get alpha :model-tier) "deep"))
        (should (equal (plist-get alpha :verify-command) "make test"))
        (should (equal (plist-get alpha :runtime) "gptel-agent"))
        (should (equal (plist-get alpha :denote-links) '("20261225T054534")))))
    (should (plist-get (agent-shell-workflow-task-claim
                        src "alpha" :actor "bot" :session-id "s1")
                       :ok))
    (should (plist-get (agent-shell-workflow-task-checkpoint
                        src "alpha" "step 1 done" :note "ckpt: ")
                       :ok))
    (should (plist-get (agent-shell-workflow-task-complete
                        src "alpha" :summary "all green" :evidence "make test ok")
                       :ok))
    (should (plist-get (agent-shell-workflow-task-block src "beta" "needs input")
                       :ok))
    (should-not (plist-get (agent-shell-workflow-task-claim src "missing")
                           :ok))
    (let ((text (with-temp-buffer
                  (insert-file-contents (plist-get src :file))
                  (buffer-string))))
      (should (string-match-p "^\\*\\* DONE Alpha task" text))
      (should (string-match-p "^\\*\\* BLOCKED Beta task" text))
      (should (string-match-p ":LOGBOOK:" text))
      (should (string-match-p "Claimed by bot" text))
      (should (string-match-p "make test ok" text))
      (should (string-match-p "Blocked: needs input" text)))
    ;; Only no TODO remain ready
    (should (null (plist-get (agent-shell-workflow-task-list-ready src) :tasks)))))

(ert-deftest test-asw-task-source-beads-mocked-runner ()
  (let* ((dir (make-temp-file "asw-beads-" t))
         (calls nil)
         (agent-shell-workflow-task-source--backends nil)
         (agent-shell-workflow-task-beads-runner
          (lambda (_dir args)
            (push args calls)
            (if (equal (car args) "ready")
                (list :exit 0
                      :output "[{\"id\":\"bd-1\",\"title\":\"T\",\"status\":\"open\",\"labels\":[\"tier:fast\",\"denote:2026X\"]}]")
              (list :exit 0 :output "{}"))))
         (src (list :backend 'beads :dir dir)))
    (unwind-protect
        (progn
          (agent-shell-workflow-task-source-register-builtin)
          (make-directory (expand-file-name ".beads" dir))
          (let ((task (car (plist-get (agent-shell-workflow-task-list-ready src)
                                      :tasks))))
            (should (equal (plist-get task :id) "bd-1"))
            (should (equal (plist-get task :model-tier) "fast"))
            (should (equal (plist-get task :denote-links) '("2026X"))))
          (agent-shell-workflow-task-claim src "bd-1" :actor "bot")
          (agent-shell-workflow-task-checkpoint src "bd-1" "cp")
          (agent-shell-workflow-task-complete src "bd-1" :summary "ok" :evidence "ev")
          (agent-shell-workflow-task-block src "bd-1" "why")
          (let ((all (reverse calls)))
            (should (member '("update" "bd-1" "--claim" "--assignee" "bot" "--json") all))
            (should (member '("update" "bd-1" "--append-notes" "cp" "--json") all))
            (should (member '("comments" "add" "bd-1" "ev" "--json") all))
            (should (member '("close" "bd-1" "--reason" "ok" "--json") all))
            (should (member '("update" "bd-1" "--status" "blocked"
                              "--append-notes" "why" "--json")
                            all))))
      (delete-directory dir t))))

(ert-deftest test-asw-task-source-beads-missing-setup ()
  (let* ((dir (make-temp-file "asw-nobeads-" t))
         (agent-shell-workflow-task-source--backends nil)
         (agent-shell-workflow-task-beads-runner (lambda (&rest _) (list :exit 0 :output "[]")))
         (src (list :backend 'beads :dir dir)))
    (unwind-protect
        (progn
          (agent-shell-workflow-task-source-register-builtin)
          (let ((res (agent-shell-workflow-task-list-ready src)))
            (should-not (plist-get res :ok))
            (should (equal (plist-get res :reason) "beads-not-initialized")))
          (let ((agent-shell-workflow-task-beads-runner nil)
                (agent-shell-workflow-task-source-bd-program "bd-does-not-exist-xyz"))
            (should (equal (plist-get (agent-shell-workflow-task-list-ready src)
                                      :reason)
                           "bd-not-found"))))
      (delete-directory dir t))))

(ert-deftest test-asw-task-source-br-mocked-runner ()
  (let* ((dir (make-temp-file "asw-br-" t))
         (calls nil)
         (agent-shell-workflow-task-source--backends nil)
         (agent-shell-workflow-task-br-runner
          (lambda (_dir args)
            (push args calls)
            (pcase (car args)
              ("ready"
               (list :exit 0
                     :output "[{\"id\":\"br-1\",\"title\":\"T\",\"status\":\"open\",\"labels\":[\"tier:fast\",\"denote:2026X\"]}]"))
              ("fail-cmd" (list :exit 1 :output "boom"))
              (_ (list :exit 0 :output "{}")))))
         (src (list :backend 'br :dir dir)))
    (unwind-protect
        (progn
          (agent-shell-workflow-task-source-register-builtin)
          (make-directory (expand-file-name ".beads" dir))
          (let ((task (car (plist-get (agent-shell-workflow-task-list-ready src)
                                      :tasks))))
            (should (equal (plist-get task :id) "br-1"))
            (should (equal (plist-get task :model-tier) "fast"))
            (should (equal (plist-get task :denote-links) '("2026X"))))
          (agent-shell-workflow-task-claim src "br-1" :actor "bot")
          (agent-shell-workflow-task-checkpoint src "br-1" "cp")
          (agent-shell-workflow-task-complete src "br-1" :summary "ok" :evidence "ev")
          (agent-shell-workflow-task-block src "br-1" "why")
          (let ((all (reverse calls)))
            (should (member '("update" "br-1" "--claim" "--assignee" "bot" "--json") all))
            (should (member '("update" "br-1" "--append-notes" "cp" "--json") all))
            (should (member '("comments" "add" "br-1" "--message" "ev" "--json") all))
            (should (member '("close" "br-1" "--reason" "ok" "--json") all))
            (should (member '("update" "br-1" "--status" "blocked"
                              "--append-notes" "why" "--json")
                            all)))
          (let ((err (agent-shell-workflow-task-source--br-run src '("fail-cmd"))))
            (should-not (plist-get err :ok))
            (should (equal (plist-get err :reason) "br-failed"))
            (should (equal (plist-get err :error) "boom"))))
      (delete-directory dir t))))

(ert-deftest test-asw-task-source-br-missing-setup ()
  (let* ((dir (make-temp-file "asw-nobr-" t))
         (agent-shell-workflow-task-source--backends nil)
         (agent-shell-workflow-task-br-runner (lambda (&rest _) (list :exit 0 :output "[]")))
         (src (list :backend 'br :dir dir)))
    (unwind-protect
        (progn
          (agent-shell-workflow-task-source-register-builtin)
          (let ((res (agent-shell-workflow-task-list-ready src)))
            (should-not (plist-get res :ok))
            (should (equal (plist-get res :reason) "beads-not-initialized")))
          (let ((agent-shell-workflow-task-br-runner nil)
                (agent-shell-workflow-task-source-br-program "br-does-not-exist-xyz"))
            (should (equal (plist-get (agent-shell-workflow-task-list-ready src)
                                      :reason)
                           "br-not-found"))))
      (delete-directory dir t))))

(ert-deftest test-asw-task-source-br-run-uses-cwd-and-no-color ()
  (let ((captured nil)
        (agent-shell-workflow-task-source-br-program "br-test"))
    (cl-letf (((symbol-function 'call-process)
               (lambda (prog _in _buf _disp &rest args)
                 (setq captured (list :prog prog
                                      :args args
                                      :dir default-directory
                                      :no-color (member "NO_COLOR=1" process-environment)))
                 (insert "[]")
                 0)))
      (let ((res (agent-shell-workflow-task-source--run-br
                  "/tmp/some-repo" '("ready" "--json"))))
        (should (eql (plist-get res :exit) 0))
        (should (equal (plist-get res :output) "[]"))
        (should (equal (plist-get captured :prog) "br-test"))
        (should (equal (plist-get captured :args) '("ready" "--json")))
        (should-not (member "-C" (plist-get captured :args)))
        (should (equal (plist-get captured :dir) "/tmp/some-repo/"))
        (should (plist-get captured :no-color))))))

(ert-deftest test-asw-task-source-detect-source ()
  (let ((dir (make-temp-file "asw-det-" t)))
    (unwind-protect
        (progn
          (should-not (agent-shell-workflow-task-detect-source dir))
          (make-directory (expand-file-name ".beads" dir))
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (prog) (and (equal prog "bd") "/bin/bd"))))
            (should (eq (plist-get (agent-shell-workflow-task-detect-source dir)
                                   :backend)
                        'beads)))
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (prog) (and (equal prog "br") "/bin/br"))))
            (should (eq (plist-get (agent-shell-workflow-task-detect-source dir)
                                   :backend)
                        'br))))
      (delete-directory dir t))))

(provide 'test-agent-shell-workflow-task-source)
;;; test-agent-shell-workflow-task-source.el ends here
