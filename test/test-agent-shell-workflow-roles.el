;;; test-agent-shell-workflow-roles.el --- Role contract tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(require 'test-helper)
(require 'agent-shell-workflow-roles)

(ert-deftest test-asw-roles-capabilities-and-routing ()
  (should-not (plist-get (agent-shell-workflow-role-validate-capability
                          'front-desk 'edit)
                         :allowed))
  (should-not (plist-get (agent-shell-workflow-role-validate-capability
                          'orchestrator 'shell)
                         :allowed))
  (should (plist-get (agent-shell-workflow-role-validate-capability
                      'orchestrator "asq_dispatch_task")
                     :allowed))
  (should-not (plist-get (agent-shell-workflow-role-validate-capability
                          'leaf "asq_spawn_session")
                         :allowed))
  (should (plist-get (agent-shell-workflow-role-validate-capability
                      'leaf 'edit)
                     :allowed))
  (should (eq (agent-shell-workflow-role-routing-mode
               '(:objective "Fix typo" :directory "/repo"))
              'direct-dispatcher))
  (should (eq (agent-shell-workflow-role-routing-mode
               '(:objective "Refactor fleet" :needs-decomposition t))
              'llm-orchestrator))
  (should (eq (agent-shell-workflow-role-routing-mode
               '(:objective "Diagnose CI" :failure-triage t))
              'llm-orchestrator)))

(ert-deftest test-asw-roles-digest-strips-transcripts-and-caps-size ()
  (let* ((snap `(:sessions ((:session-id "s1" :role leaf :runtime gptel-agent
                             :instance-id "w1" :model-id "sonnet" :status active
                             :transcript "SECRET_RAW_TRANSCRIPT_DO_NOT_LEAK"
                             :raw-output "RAW_OUTPUT_NOISE"
                             :usage (:context-percent 45.0 :cost-usd 0.03)))
                 :trains ((:id "tr-1" :state active :revision 2 :tasks (a b)))
                 :leases ((:resource "/repo"))
                 :instances ((:instance-id "w1"))))
         (digest (agent-shell-workflow-roles-build-fleet-digest snap))
         (short (agent-shell-workflow-roles-build-fleet-digest snap :max-chars 60)))
    (should (string-match-p "gptel-agent" digest))
    (should (string-match-p "tr-1" digest))
    (should-not (string-match-p "SECRET_RAW_TRANSCRIPT" digest))
    (should-not (string-match-p "RAW_OUTPUT_NOISE" digest))
    (should (<= (length short) 60))
    (should (string-match-p "truncated" short))))

(ert-deftest test-asw-roles-rollover-threshold-and-perform ()
  (let* ((low (agent-shell-workflow-roles-check-rollover
               '(:usage (:context-used 500 :context-size 1000))
               :threshold 70.0))
         (high (agent-shell-workflow-roles-check-rollover
                '(:usage (:context-used 750 :context-size 1000))
                :threshold 70.0))
         (ckpt nil)
         (spawned nil)
         (res (agent-shell-workflow-roles-perform-rollover
               "fd-1" '(:sessions nil :trains nil :leases nil :instances nil)
               :checkpoint-fn (lambda (sid dig)
                                (setq ckpt (cons sid dig))
                                "/tmp/ckpt.org")
               :spawn-fn (lambda (args)
                           (setq spawned args)
                           '(:session-id "fd-2")))))
    (should-not (plist-get low :rollover-needed))
    (should (plist-get high :rollover-needed))
    (should (plist-get res :ok))
    (should (equal (car ckpt) "fd-1"))
    (should (equal (plist-get spawned :role) 'front-desk))
    (should (equal (plist-get (plist-get res :new-session) :session-id) "fd-2"))
    (should (string-match-p "Front Desk"
                            (agent-shell-workflow-roles-system-prompt
                             'front-desk :digest "ok" :denote-links '("2026X"))))))

(provide 'test-agent-shell-workflow-roles)
;;; test-agent-shell-workflow-roles.el ends here