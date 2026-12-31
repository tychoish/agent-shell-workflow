;;; test-agent-shell-workflow-runtime.el --- Multi-runtime dispatch tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'agent-shell-workflow)
(require 'agent-shell-workflow-menu)
(require 'agent-shell-workflow-library)

(defmacro asw-rt-test--isolate (&rest body)
  "Run BODY with an isolated workflow registry and clean in-flight state."
  (declare (indent 0))
  `(let ((agent-shell-workflow-registry (make-hash-table :test #'eq))
         (agent-shell-workflow--in-flight-dispatches (make-hash-table :test #'equal)))
     ,@body))

(ert-deftest asw-runtime/existing-specs-default-to-agent-shell ()
  (asw-rt-test--isolate
    (agent-shell-workflow-define legacy-wf
      :doc "Legacy spec without runtime fields"
      :template "Do {{args.task}}")
    (let ((spec (agent-shell-workflow-get 'legacy-wf)))
      (should (null (agent-shell-workflow-spec-supported-runtimes spec)))
      (should (null (agent-shell-workflow-spec-default-runtime spec)))
      (should (null (agent-shell-workflow-spec-gptel spec)))
      (should (equal (agent-shell-workflow-spec-effective-runtimes spec)
                     '(agent-shell)))
      (should (eq (agent-shell-workflow-spec-effective-runtime spec)
                  'agent-shell)))))

(ert-deftest asw-runtime/create-commit-carries-gptel-metadata ()
  (let* ((spec (agent-shell-workflow-get 'create-commit))
         (series (agent-shell-workflow-get 'create-commit-series))
         (meta (agent-shell-workflow-spec-gptel spec)))
    (should (equal (agent-shell-workflow-spec-effective-runtimes spec)
                   '(agent-shell gptel-agent)))
    (should (eq (agent-shell-workflow-spec-effective-runtime spec)
                'agent-shell))
    (should (eq (plist-get meta :task-profile) 'commit-changes))
    (should (equal (plist-get meta :tools) '("Bash")))
    (should (eq (plist-get meta :permission-profile) 'leaf-worktree))
    (should (plist-get meta :embed-git-context))
    (should (null (plist-get meta :mcp-enabled)))
    (should (equal (agent-shell-workflow-spec-effective-runtimes series)
                   '(agent-shell gptel-agent)))
    (should (eq (plist-get (agent-shell-workflow-spec-gptel series) :task-profile)
                'commit-changes))))

(ert-deftest asw-runtime/dispatch-same-spec-to-both-runtimes ()
  (asw-rt-test--isolate
    (agent-shell-workflow-define dual-wf
      :doc "Dual-runtime test workflow"
      :args ((msg :prompt "Message: "))
      :template "Hello {{args.msg}}"
      :submit t
      :post-op (lambda (_buf _ctx resp) (list :captured resp))
      :supported-runtimes (agent-shell gptel-agent)
      :default-runtime agent-shell
      :gptel (:task-profile commit-changes
              :tools ("Bash")
              :permission-profile leaf-worktree
              :temperature 0.0
              :max-tokens 256
              :mcp-enabled nil))
    (let ((spawned (make-hash-table :test #'eq))
          (submitted (make-hash-table :test #'eq))
          (post-seen nil)
          (as-buf (generate-new-buffer " *mock-as*"))
          (gp-buf (generate-new-buffer " *mock-gp*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-workflow--runtime-available-p)
                     (lambda () t))
                    ((symbol-function 'agent-shell-queue-get-runtime)
                     (lambda (id) (and (memq id '(agent-shell gptel-agent)) id)))
                    ((symbol-function 'agent-shell-queue-runtime-spawn)
                     (lambda (spec)
                       (let ((rt (plist-get spec :runtime)))
                         (setf (map-elt spawned rt) spec)
                         (if (eq rt 'gptel-agent) gp-buf as-buf))))
                    ((symbol-function 'agent-shell-queue-runtime--slot-subscribe)
                     (lambda (_rt) #'ignore))
                    ((symbol-function 'agent-shell-queue-runtime--slot-unsubscribe)
                     (lambda (_rt) #'ignore))
                    ((symbol-function 'agent-shell-queue-runtime--slot-extract-response)
                     (lambda (_rt) #'ignore))
                    ((symbol-function 'agent-shell-queue-runtime-call)
                     (lambda (rt slot _buf &rest args)
                       (pcase slot
                         ('subscribe
                          (push (cons rt (nth 1 args)) post-seen)
                          'sub-1)
                         ('submit
                          (setf (map-elt submitted rt) (car args))
                          1)
                         (_ t)))))
            (let ((res-as (agent-shell-workflow-dispatch
                           'dual-wf
                           :runtime 'agent-shell
                           :context-dir "/tmp"
                           :args '(:msg "acp")))
                  (res-gp (agent-shell-workflow-dispatch
                           'dual-wf
                           :runtime 'gptel-agent
                           :context-dir "/tmp"
                           :display :background
                           :args '(:msg "gptel"))))
              (should (eq (plist-get res-as :runtime) 'agent-shell))
              (should (eq (plist-get res-as :buffer) as-buf))
              (should (equal (map-elt submitted 'agent-shell) "Hello acp"))
              (should-not (plist-get (map-elt spawned 'agent-shell) :task-profile))
              (should (eq (plist-get res-gp :runtime) 'gptel-agent))
              (should (eq (plist-get res-gp :buffer) gp-buf))
              (should (equal (map-elt submitted 'gptel-agent) "Hello gptel"))
              (let ((gp-spec (map-elt spawned 'gptel-agent)))
                (should (eq (plist-get gp-spec :task-profile) 'commit-changes))
                (should (equal (plist-get gp-spec :allowed-tools) '("Bash")))
                (should (eq (plist-get gp-spec :permission-profile) 'leaf-worktree))
                (should (equal (plist-get gp-spec :temperature) 0.0))
                (should (= (plist-get gp-spec :max-tokens) 256))
                (should (plist-get gp-spec :headless)))
              (should (assq 'agent-shell post-seen))
              (should (assq 'gptel-agent post-seen))))
        (when (buffer-live-p as-buf) (kill-buffer as-buf))
        (when (buffer-live-p gp-buf) (kill-buffer gp-buf))))))

(ert-deftest asw-runtime/rejects-unsupported-runtime ()
  (asw-rt-test--isolate
    (agent-shell-workflow-define acp-only
      :template "Only ACP")
    (cl-letf (((symbol-function 'agent-shell-workflow--runtime-available-p)
               (lambda () t))
              ((symbol-function 'agent-shell-queue-get-runtime)
               (lambda (id) id)))
      (should-error
       (agent-shell-workflow-dispatch 'acp-only :runtime 'gptel-agent)
       :type 'user-error))))

(ert-deftest asw-runtime/menu-read-runtime ()
  (asw-rt-test--isolate
    (agent-shell-workflow-define single-rt :template "one")
    (agent-shell-workflow-define multi-rt
      :template "two"
      :supported-runtimes (agent-shell gptel-agent)
      :default-runtime agent-shell)
    (should (eq (agent-shell-workflow-read-runtime
                 (agent-shell-workflow-get 'single-rt))
                'agent-shell))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (_table &rest _args) 'gptel-agent)))
      (should (eq (agent-shell-workflow-read-runtime
                   (agent-shell-workflow-get 'multi-rt))
                  'gptel-agent)))))

(ert-deftest asw-runtime/public-queue-helpers ()
  (let ((removed nil)
        (set-calls nil))
    (require 'agent-shell-workflow-workspace-actions)
    (cl-letf (((symbol-function 'agent-shell-queue-list-items)
               (lambda (&optional _buf _status)
                 (list (cons "*as*"
                             (agent-shell-queue-item--make
                              :id "op-item-1"
                              :args (prin1-to-string '(:ctx (:operation-id "op-1")))))
                       (cons "*as*"
                             (agent-shell-queue-item--make
                              :id "op-item-2"
                              :args (prin1-to-string '(:ctx (:operation-id "op-2"))))))))
              ((symbol-function 'agent-shell-queue-remove)
               (lambda (id) (push id removed)))
              ((symbol-function 'agent-shell-queue-set-item-status)
               (lambda (item status) (push (cons item status) set-calls) status)))
      (agent-shell-workflow--workspace-cancel '(:operation-id "op-1"))
      (should (equal removed '("op-item-1")))
      (should (eq (agent-shell-workflow--set-queue-item-status 'item-a 'blocked.dep)
                  'blocked.dep))
      (should (equal set-calls '((item-a . blocked.dep)))))))

(provide 'test-agent-shell-workflow-runtime)
;;; test-agent-shell-workflow-runtime.el ends here
