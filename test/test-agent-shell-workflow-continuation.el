;;; test-agent-shell-workflow-continuation.el --- Continuation tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Generic post-CI lifecycle tests without release dependencies.

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'agent-shell-workflow-multi-package)

(ert-deftest test-asw-continuation-without-release-dependencies ()
  (let ((expression
         `(progn
            (setq load-path ',load-path)
            (require 'agent-shell-workflow-multi-package)
            (cl-letf (((symbol-function 'agent-shell-workflow-multi-package--inspect-all)
                       (lambda (_dirs) nil))
                      ((symbol-function 'agent-shell-workflow-multi-package--prompt-user)
                       (lambda (&rest args)
                         (funcall (plist-get args :callback) "Continue"))))
              (let* ((id (agent-shell-workflow-multi-repo-run
                          :repos (list temporary-file-directory)))
                     (run (agent-shell-workflow-multi-package--get-run id)))
                (unless (eq (plist-get run :state) 'completed)
                  (error "Generic run did not complete"))))
            (dolist (feature '(builder builder-elisp-release elpaish
                              elpaish-ops arch arch-elpa-bootstrap))
              (when (featurep feature)
                (error "Unexpected release dependency: %s" feature))))))
    (with-temp-buffer
      (should (zerop (call-process
                      (expand-file-name invocation-name invocation-directory)
                      nil (current-buffer) nil "-Q" "--batch" "--eval"
                      (prin1-to-string expression)))))))

(ert-deftest test-asw-continuation-lifecycle ()
  (dolist (scenario '(absent success failure quit deferred))
    (let* ((agent-shell-workflow-multi-package--runs
            (make-hash-table :test #'equal))
           (finish nil)
           (run (list :id "test" :state 'waiting-ci
                      :post-ci
                      (pcase scenario
                        ('absent nil)
                        ('success (lambda (_run done) (funcall done)))
                        ('failure (lambda (_run _done) (error "Broken")))
                        ('quit (lambda (_run _done) (signal 'quit nil)))
                        ('deferred (lambda (_run done) (setq finish done)))))))
      (setf (map-elt agent-shell-workflow-multi-package--runs "test") run)
      (agent-shell-workflow-multi-package--continue "test")
      (should (eq (plist-get run :state)
                  (pcase scenario
                    ('failure 'blocked)
                    ('quit 'cancelled)
                    ('deferred 'continuing)
                    (_ 'completed))))
      (when finish
        (agent-shell-workflow-multi-package-cancel "test")
        (funcall finish)
        (should (eq (plist-get run :state) 'cancelled))))))

(ert-deftest test-asw-continuation-completion-is-once ()
  (let* ((agent-shell-workflow-multi-package--runs
          (make-hash-table :test #'equal))
         (finish nil)
         (run (list :id "test" :state 'waiting-ci
                    :post-ci (lambda (_run done) (setq finish done)))))
    (setf (map-elt agent-shell-workflow-multi-package--runs "test") run)
    (agent-shell-workflow-multi-package--continue "test")
    (funcall finish "Asynchronous failure")
    (funcall finish)
    (agent-shell-workflow-multi-package--continue "test")
    (should (eq (plist-get run :state) 'blocked))
    (should (equal (plist-get run :error) "Asynchronous failure"))))

(provide 'test-agent-shell-workflow-continuation)
;;; test-agent-shell-workflow-continuation.el ends here
