;;; test-agent-shell-workflow-review-worker.el --- Tests for review & worker -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT tests for `agent-shell-workflow-review' and `agent-shell-workflow-worker'.

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'agent-shell-workflow-review)
(require 'agent-shell-workflow-worker)

(ert-deftest test-asw-review-digest-expiry-and-provenance ()
  (let ((agent-shell-workflow-review--requests (make-hash-table :test #'equal)))
    (agent-shell-workflow-request-review
     :request-id "rev-1" :train-id "tr-1" :task-id "t1"
     :subject-digest "sha256:aaa" :review-kind 'diff-review
     :allowed-continuations '(approve revise cancel)
     :generation 1 :expires-at 2000 :partial-p nil :now 1000)
    ;; Unauthenticated provenance forbidden
    (let ((bad-prov (agent-shell-workflow-respond-review
                     "rev-1" :action 'approve :subject-digest "sha256:aaa"
                     :generation 1 :provenance 'agent-claim :now 1500)))
      (should (eq (plist-get bad-prov :outcome) 'forbidden)))
    ;; Stale subject digest rejected
    (let ((stale (agent-shell-workflow-respond-review
                  "rev-1" :action 'approve :subject-digest "sha256:CHANGED"
                  :generation 1 :provenance 'interactive-human :now 1500)))
      (should (eq (plist-get stale :outcome) 'conflict))
      (should-not (plist-get stale :approved)))
    ;; Non-terminal diff buffer close/save ignored
    (let ((ign (agent-shell-workflow-review-from-diff-event
                "rev-1" 'buffer-saved "sha256:aaa" :provenance 'interactive-human :now 1500)))
      (should (eq (plist-get ign :outcome) 'invalid)))
    ;; Expired review never approves
    (let ((exp (agent-shell-workflow-respond-review
                "rev-1" :action 'approve :subject-digest "sha256:aaa"
                :generation 1 :provenance 'interactive-human :now 2500)))
      (should (eq (plist-get exp :outcome) 'conflict))
      (should-not (plist-get exp :approved)))))

(ert-deftest test-asw-review-partial-and-mcp-origin-proposal ()
  (let ((agent-shell-workflow-review--requests (make-hash-table :test #'equal))
        (agent-shell-workflow-review--proposals (make-hash-table :test #'equal)))
    (agent-shell-workflow-request-review
     :request-id "rev-p" :train-id "tr-1" :task-id "t1"
     :subject-digest "sha256:bbb" :review-kind 'denote-review
     :allowed-continuations '(approve revise cancel)
     :generation 1 :expires-at 2000 :partial-p t :now 1000)
    (let ((ok (agent-shell-workflow-respond-review
               "rev-p" :action 'approve :subject-digest "sha256:bbb"
               :generation 1 :provenance 'authenticated-human
               :accepted-ids '("a1") :rejected-ids '("a2") :now 1500)))
      (should (eq (plist-get ok :outcome) 'accepted))
      (should (plist-get ok :approved)))
    ;; MCP-origin plan stages proposal instead of bypassing origin restriction
    (let ((prop (agent-shell-workflow-review-propose-plan-steps
                 '(:id "plan-1" :metadata (:origin mcp))
                 '((:op fix :target "foo"))
                 :rationale "Add lint step")))
      (should (eq (plist-get prop :outcome) 'accepted))
      (should (plist-get prop :staged-proposal)))))

(ert-deftest test-asw-worker-routing-discovery-and-wait-release ()
  (let ((agent-shell-workflow-worker--bindings (make-hash-table :test #'equal))
        (stopped nil))
    ;; Refuses fallback to coordinator Emacs
    (should-error
     (agent-shell-workflow-worker-bind
      "att-bad" :target-id "main" :checkout "/tmp/wt")
     :type 'user-error)
    ;; Bind isolated sprite
    (agent-shell-workflow-worker-bind
     "att-1" :sprite-name "wt-fix" :target-id "work.6.wt-fix"
     :endpoint "http://127.0.0.1:8765/sprite/work.6.wt-fix/mcp"
     :checkout "/tmp/wt-fix" :generation 1
     :coordinator-endpoint "http://127.0.0.1:8765/mcp")
    ;; Discover tools
    (let ((disc (agent-shell-workflow-worker-discover-capabilities
                 "att-1" (lambda (_tid) '("edit_file" "run_tests")))))
      (should (equal (plist-get disc :capabilities) '("edit_file" "run_tests"))))
    ;; Lost route fails visibly
    (should-error
     (agent-shell-workflow-worker-discover-capabilities "att-1" (lambda (_tid) nil)))
    ;; Entering wait releases idle worker while preserving checkout
    (let ((rel (agent-shell-workflow-worker-release-for-wait
                "att-1" (lambda (tid) (push tid stopped)))))
      (should (plist-get rel :released))
      (should (equal stopped '("work.6.wt-fix")))
      (should (= (agent-shell-workflow-worker-active-count) 0)))
    ;; Documented retain-lease keeps worker alive during wait
    (agent-shell-workflow-worker-bind
     "att-2" :target-id "work.6.wt-lease" :checkout "/tmp/wt-lease" :retain-lease t)
    (let ((kept (agent-shell-workflow-worker-release-for-wait
                 "att-2" (lambda (_tid) (error "Should not stop leased worker")))))
      (should (plist-get kept :retained))
      (should (= (agent-shell-workflow-worker-active-count) 1)))))

(defun test-asw-review--write-json (file data)
  "Write DATA as JSON into FILE."
  (with-temp-file file
    (insert (json-serialize data))))

(ert-deftest test-asw-review-read-diff-review-file-without-git ()
  (let* ((tmp-dir (make-temp-file "asw-diff-rev-" t))
         (rev-file (expand-file-name "review.json" tmp-dir))
         (non-git (expand-file-name "not-git" tmp-dir)))
    (unwind-protect
        (progn
          (make-directory non-git t)
          (test-asw-review--write-json
           rev-file
           (list :format "diff-review/1"
                 :root non-git
                 :base "main"
                 :head "feature/x"
                 :verdict (list :state "changes"
                                :head "0123456789abcdef0123456789abcdef01234567"
                                :by "tycho"
                                :at "2026-12-19T12:00:00Z")
                 :comments (vector
                            (list :id "c-resolved"
                                  :path "src/a.el"
                                  :lines [5 7]
                                  :body "Fixed already"
                                  :author "tycho"
                                  :at "2026-12-19T11:00:00Z"
                                  :resolved t)
                            (list :id "c-open-1"
                                  :path "src/a.el"
                                  :lines [10 12]
                                  :body "Needs nil guard"
                                  :author "tycho"
                                  :at "2026-12-19T11:05:00Z"
                                  :resolved :false)
                            (list :id "c-open-dup"
                                  :path "src/a.el"
                                  :lines [10 12]
                                  :body "Needs nil guard"
                                  :author "other"
                                  :at "2026-12-19T11:06:00Z")
                            (list :id "c-wide"
                                  :body "Overall good"
                                  :author "tycho"
                                  :at "2026-12-19T11:10:00Z"))))
          (let* ((parsed (agent-shell-workflow-review-read-diff-review-file rev-file non-git))
                 (verdict (plist-get parsed :verdict))
                 (comments (plist-get parsed :comments)))
            (should-not (featurep 'diff-review))
            (should (equal (plist-get parsed :root) non-git))
            (should (equal (plist-get parsed :base) "main"))
            (should (equal (plist-get parsed :head) "feature/x"))
            (should (equal (plist-get verdict :state) "changes"))
            (should (equal (plist-get verdict :head)
                           "0123456789abcdef0123456789abcdef01234567"))
            (should (equal (plist-get verdict :by) "tycho"))
            (should (equal (plist-get verdict :at) "2026-12-19T12:00:00Z"))
            (should (= (length comments) 3))
            (should-not (seq-find (lambda (c) (equal (plist-get c :id) "c-resolved"))
                                  comments))
            (let ((c1 (nth 0 comments))
                  (c2 (nth 1 comments))
                  (c3 (nth 2 comments)))
              (should (equal (plist-get c1 :lines) '(10 12)))
              (should-not (plist-get c1 :hunk))
              (should (string-match-p "\\`[0-9a-f]\\{64\\}\\'" (plist-get c1 :digest)))
              (should (equal (plist-get c1 :digest) (plist-get c2 :digest)))
              (should-not (equal (plist-get c1 :digest) (plist-get c3 :digest)))))
          ;; Reject wrong format and missing file
          (test-asw-review--write-json rev-file '(:format "diff-review/2"))
          (should-error (agent-shell-workflow-review-read-diff-review-file rev-file)
                        :type 'user-error)
          (should-error (agent-shell-workflow-review-read-diff-review-file
                         (expand-file-name "missing.json" tmp-dir))
                        :type 'user-error))
      (delete-directory tmp-dir t))))

(ert-deftest test-asw-review-read-diff-review-file-with-git-hunk ()
  (let* ((repo (make-temp-file "asw-git-rev-" t))
         (rev-file (expand-file-name "review.json" repo)))
    (unwind-protect
        (let ((default-directory repo))
          (should (zerop (call-process "git" nil nil nil "init" "-b" "main")))
          (should (zerop (call-process "git" nil nil nil "config" "user.name" "Test")))
          (should (zerop (call-process "git" nil nil nil "config" "user.email" "test@example.com")))
          (with-temp-file (expand-file-name "foo.el" repo)
            (insert "(defun foo ()\n  1)\n"))
          (should (zerop (call-process "git" nil nil nil "add" "foo.el")))
          (should (zerop (call-process "git" nil nil nil "commit" "-m" "init")))
          (should (zerop (call-process "git" nil nil nil "checkout" "-b" "feature")))
          (with-temp-file (expand-file-name "foo.el" repo)
            (insert "(defun foo ()\n  2)\n"))
          (should (zerop (call-process "git" nil nil nil "add" "foo.el")))
          (should (zerop (call-process "git" nil nil nil "commit" "-m" "change")))
          (let ((head-sha (string-trim
                           (with-output-to-string
                             (with-current-buffer standard-output
                               (call-process "git" nil t nil "rev-parse" "HEAD"))))))
            (test-asw-review--write-json
             rev-file
             (list :format "diff-review/1"
                   :root repo
                   :base "main"
                   :head head-sha
                   :verdict (list :state "changes" :head head-sha :by "tycho" :at "2026-12-19T12:00:00Z")
                   :comments (vector (list :id "c1" :path "foo.el" :lines [2 2]
                                           :body "Why 2?" :author "tycho" :at "2026-12-19T12:00:00Z"))))
            (let* ((parsed (agent-shell-workflow-review-read-diff-review-file rev-file repo))
                   (finding (car (plist-get parsed :comments))))
              (should (stringp (plist-get finding :hunk)))
              (should (string-match-p "@@" (plist-get finding :hunk)))
              (should (string-match-p "\\+  2)" (plist-get finding :hunk))))))
      (delete-directory repo t))))

(ert-deftest test-asw-review-submit-diff-file ()
  (let* ((tmp-dir (make-temp-file "asw-submit-rev-" t))
         (rev-file (expand-file-name "review.json" tmp-dir))
         (head-sha "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
         (agent-shell-workflow-review--requests (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          ;; Approved verdict with zero unresolved comments approves request
          (agent-shell-workflow-request-review
           :request-id "req-approve" :train-id "tr-1" :task-id "t1"
           :subject-digest head-sha :review-kind 'diff-review
           :allowed-continuations '(approve revise cancel)
           :generation 1 :expires-at 2000 :now 1000)
          (test-asw-review--write-json
           rev-file
           (list :format "diff-review/1"
                 :root tmp-dir
                 :base "main"
                 :head head-sha
                 :verdict (list :state "approved" :head head-sha :by "tycho" :at "2026-12-19T12:00:00Z")
                 :comments (vector (list :id "done-1" :path "a.el" :lines [1 1]
                                         :body "Fixed" :resolved t))))
          (let* ((res (agent-shell-workflow-review-submit-diff-file
                       rev-file "req-approve" :repo-root tmp-dir :now 1500))
                 (ev (plist-get res :event-result)))
            (should (eq (plist-get ev :outcome) 'accepted))
            (should (eq (plist-get ev :action) 'approve))
            (should (plist-get ev :approved))
            (should-not (plist-get res :findings)))
          ;; Changes verdict / unresolved comments map to review-submitted-changes
          (agent-shell-workflow-request-review
           :request-id "req-changes" :train-id "tr-1" :task-id "t1"
           :subject-digest head-sha :review-kind 'diff-review
           :allowed-continuations '(approve revise cancel)
           :generation 1 :expires-at 2000 :now 1000)
          (test-asw-review--write-json
           rev-file
           (list :format "diff-review/1"
                 :root tmp-dir
                 :base "main"
                 :head head-sha
                 :verdict (list :state "approved" :head head-sha :by "tycho" :at "2026-12-19T12:00:00Z")
                 :comments (vector (list :id "open-1" :path "a.el" :lines [3 4]
                                         :body "Fix error check" :author "tycho" :resolved :false))))
          (let* ((res (agent-shell-workflow-review-submit-diff-file
                       rev-file "req-changes" :repo-root tmp-dir :now 1500))
                 (ev (plist-get res :event-result)))
            (should (eq (plist-get ev :outcome) 'accepted))
            (should (eq (plist-get ev :action) 'revise))
            (should-not (plist-get ev :approved))
            (should (= (length (plist-get res :findings)) 1))
            (should (= (length (plist-get (plist-get ev :response) :comments)) 1)))
          ;; Stale head SHA fails with conflict
          (agent-shell-workflow-request-review
           :request-id "req-stale" :train-id "tr-1" :task-id "t1"
           :subject-digest head-sha :review-kind 'diff-review
           :allowed-continuations '(approve revise cancel)
           :generation 1 :expires-at 2000 :now 1000)
          (test-asw-review--write-json
           rev-file
           (list :format "diff-review/1"
                 :root tmp-dir
                 :base "main"
                 :head "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
                 :verdict (list :state "approved"
                                :head "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
                                :by "tycho")))
          (let* ((res (agent-shell-workflow-review-submit-diff-file
                       rev-file "req-stale" :now 1500))
                 (ev (plist-get res :event-result)))
            (should (eq (plist-get ev :outcome) 'conflict))
            (should (equal (plist-get ev :reason) "stale-subject-digest"))
            (should-not (plist-get ev :approved)))
          ;; Missing verdict and no unresolved comments is non-terminal
          (test-asw-review--write-json
           rev-file
           (list :format "diff-review/1" :root tmp-dir :base "main" :head head-sha :comments []))
          (let* ((res (agent-shell-workflow-review-submit-diff-file
                       rev-file "req-stale" :now 1500))
                 (ev (plist-get res :event-result)))
            (should (eq (plist-get ev :outcome) 'invalid))
            (should (equal (plist-get ev :reason) "non-terminal-buffer-event"))))
      (delete-directory tmp-dir t))))

(provide 'test-agent-shell-workflow-review-worker)
;;; test-agent-shell-workflow-review-worker.el ends here
