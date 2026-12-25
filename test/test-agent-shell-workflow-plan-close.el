;;; test-agent-shell-workflow-plan-close.el --- Tests for active plan recording -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell-workflow)

(ert-deftest test-asw-plan-close/records-plan-id-on-dispatch ()
  (with-temp-buffer
    (let ((recorded nil)
          (spec (agent-shell-workflow-spec--make
                 :id 'denote-plan-next-task
                 :template "Do {{args.note}}")))
      (cl-letf (((symbol-function 'agent-shell-queue-set-active-plan)
                 (lambda (plan-id &optional buf)
                   (setq recorded (list plan-id buf)))))
        (agent-shell-workflow--maybe-record-active-plan
         spec (list :args (list :note "20261225T112732")) (current-buffer))
        (should (equal recorded (list "20261225T112732" (current-buffer))))))))

(provide 'test-agent-shell-workflow-plan-close)
;;; test-agent-shell-workflow-plan-close.el ends here
