;;; test-agent-shell-workflow-fleet-integration.el --- Workflow integration -*- lexical-binding: t; -*-

;;; Commentary:
;; End-to-end integration tests covering Denote & mocked Beads handoffs,
;; evidence write-back, checkpoint resume, Front Desk digest & rollover,
;; and continuous CI/PR reconciliation with worker release and gating.

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(require 'test-helper)
(require 'agent-shell-workflow-task-source)
(require 'agent-shell-workflow-train)
(require 'agent-shell-workflow-roles)
(require 'agent-shell-workflow-ci-loop)

(ert-deftest test-asw-fleet-integration-denote-and-beads-handoff-flow ()
  (let* ((tmp-dir (make-temp-file "asw-int-" t))
         (org-file (make-temp-file "asw-int-plan-" nil ".org"
                                   "* Tasks\n** TODO Ship feature\n:PROPERTIES:\n:CUSTOM_ID: ship\n:MODEL_TIER: balanced\n:VERIFY_COMMAND: make check\n:END:\nSee [[denote:20261225T054534][Fleet]].\n"))
         (bd-calls nil)
         (agent-shell-workflow-task-source--backends nil)
         (agent-shell-workflow-task-beads-runner
          (lambda (_dir args)
            (push args bd-calls)
            (if (equal (car args) "ready")
                (list :exit 0
                      :output "[{\"id\":\"bd-42\",\"title\":\"Ship bead\",\"status\":\"open\",\"labels\":[\"tier:fast\",\"denote:20261225T054534\"]}]")
              (list :exit 0 :output "{}"))))
         (org-src (list :backend 'org-denote :file org-file))
         (beads-src (list :backend 'beads :dir tmp-dir))
         (train '(:id "tr-int" :revision 1 :resource "/tmp/wt"
                  :limits (:max-turns 4 :max-retries 2 :max-duration 3600)
                  :usage (:turns 0 :retries 0))))
    (make-directory (expand-file-name ".beads" tmp-dir))
    (agent-shell-workflow-task-source-register-builtin)
    (unwind-protect
        (let* ((org-task (car (plist-get (agent-shell-workflow-task-list-ready org-src)
                                         :tasks)))
               (bd-task (car (plist-get (agent-shell-workflow-task-list-ready beads-src)
                                        :tasks)))
               (cp-org (agent-shell-workflow-train-build-handoff
                        train org-task :require-verify-command t))
               (cp-bd (agent-shell-workflow-train-build-handoff
                       train bd-task :verify-command "make check"
                       :require-verify-command t))
               (ckpt-file (agent-shell-workflow-train-save-checkpoint cp-org tmp-dir)))
          (agent-shell-workflow-task-claim org-src "ship" :actor "orchestrator")
          (should (equal (plist-get
                          (agent-shell-workflow-train-resume-from-checkpoint ckpt-file)
                          :task-id)
                         "ship"))
          (agent-shell-workflow-train-write-back-result
           cp-org '(:outcome succeeded :final t :summary "passed" :evidence "make check 0")
           :task-source org-src)
          (agent-shell-workflow-train-write-back-result
           cp-bd '(:outcome succeeded :final t :summary "bead closed" :evidence "ok")
           :task-source beads-src)
          (let ((org-text (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
            (should (string-match-p "^\\*\\* DONE Ship feature" org-text))
            (should (string-match-p "make check 0" org-text)))
          (should (member '("close" "bd-42" "--reason" "bead closed" "--json") bd-calls)))
      (when-let* ((b (find-buffer-visiting org-file)))
        (with-current-buffer b (set-buffer-modified-p nil))
        (kill-buffer b))
      (ignore-errors (delete-file org-file))
      (ignore-errors (delete-directory tmp-dir t)))))

(ert-deftest test-asw-fleet-integration-rollover-and-continuous-loops ()
  (let* ((sha1 "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
         (sha2 "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
         (agent-shell-workflow-worker--bindings (make-hash-table :test #'equal))
         (stopped nil)
         (gated nil)
         (snap '(:sessions ((:session-id "fd-1" :role front-desk :runtime agent-shell
                             :instance-id "coord" :model-id "sonnet" :status active
                             :transcript "HUGE_RAW_TRANSCRIPT"
                             :usage (:context-used 800 :context-size 1000
                                     :context-percent 80.0 :cost-usd 0.10)))
                 :trains nil :leases nil :instances nil))
         (check (agent-shell-workflow-roles-check-rollover
                 (car (plist-get snap :sessions))))
         (rollover (agent-shell-workflow-roles-perform-rollover
                    "fd-1" snap
                    :spawn-fn (lambda (args)
                                (list :session-id "fd-2"
                                      :digest (plist-get args :digest)))))
         (ci (agent-shell-workflow-ci-loop-activate
              (agent-shell-workflow-ci-loop-stage
               :id "ci-int" :repository "tychoish/foo" :branch "main"
               :expected-sha sha1 :resource "/tmp/wt" :now 1000)
              1001))
         (rec (agent-shell-workflow-coordinator-reconcile-loops
               (list ci)
               :ci-observer (lambda (_l)
                              (list :verdict 'failed :actual-sha sha1
                                    :failing-checks '((:name "ert" :conclusion "failure"))))
               :dispatcher-fn #'ignore
               :now 1010))
         (ci2 (car (plist-get rec :loops))))
    (should (plist-get check :rollover-needed))
    (should-not (string-match-p "HUGE_RAW_TRANSCRIPT" (plist-get rollover :digest)))
    (should (= (plist-get rec :woken) 1))
    (agent-shell-workflow-worker-bind
     (plist-get ci2 :active-attempt) :target-id "work.10.ci" :checkout "/tmp/wt")
    (let* ((after (agent-shell-workflow-ci-loop-after-repair
                   ci2 (list :local-head sha2 :remote-sha sha2 :dirty-p nil)
                   (lambda (tid) (push tid stopped))))
           (gate (agent-shell-workflow-ci-loop-park-gate
                  (plist-get after :loop) 'push '(:branch "main")
                  :hitl-fn (lambda (_l act _p) (setq gated act) 'hitl-q))))
      (should (eq (plist-get after :status) 'waiting-ci))
      (should (equal stopped '("work.10.ci")))
      (should (eq gated 'push))
      (should (eq (plist-get gate :status) 'needs-human)))))

(provide 'test-agent-shell-workflow-fleet-integration)
;;; test-agent-shell-workflow-fleet-integration.el ends here