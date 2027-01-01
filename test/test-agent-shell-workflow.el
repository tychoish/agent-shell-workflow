;;; test-agent-shell-workflow.el --- Tests for agent-shell-workflow -*- lexical-binding: t; no-byte-compile: t; -*-

;; Tests for the prompt registry, template rendering, pre/post
;; execution engine, dispatch routing, queue integration, and the ACR
;; picker added by agent-shell-workflow / agent-shell-workflow-menu /
;; agent-shell-workflow-library.
;;
;; Batch run:
;;   ./scripts/run-tests.el

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'agent-shell nil t)
(require 'agent-shell-workflow)
(require 'agent-shell-workflow-menu)
(require 'agent-shell-workflow-library)

;;; Isolation macro (mirrors asq-types-test/isolate)

(defmacro asw-test/isolate (&rest body)
  "Execute BODY with a clean prompt registry and isolated queue state."
  `(let ((agent-shell-workflow-registry (make-hash-table :test #'eq))
         (agent-shell-workflow--in-flight-dispatches (make-hash-table :test 'equal))
         (agent-shell-queue--store
          (agent-shell-queue--make-store :items nil :format 'plist :file nil))
         (agent-shell-queue--queue
          (agent-shell-queue-queue--make
           :store 'agent-shell-queue--store
           :session-paused nil
           :editing-ids nil
           :interjection-pending nil))
         (agent-shell-queue--loaded t))
     (cl-letf (((symbol-function 'agent-shell-queue--save) #'ignore)
               ((symbol-function 'agent-shell-queue--refresh-buffer) #'ignore)
               ((symbol-function 'agent-shell-queue--ensure-subscription) #'ignore))
       ,@body)))

;;; ─────────────────────────────────────────────────────────────
;;; Registry

(ert-deftest agent-shell-workflow/def-registers-spec ()
  "agent-shell-workflow-define registers a retrievable spec."
  (asw-test/isolate
   (agent-shell-workflow-define sample
     :doc "A sample prompt"
     :category "Testing"
     :args ((thing :prompt "Thing: "))
     :template "Do {{args.thing}}"
     :target :session-reuse)
   (let ((spec (agent-shell-workflow-get 'sample)))
     (should spec)
     (should (equal (agent-shell-workflow-spec-doc spec) "A sample prompt"))
     (should (equal (agent-shell-workflow-spec-category spec) "Testing"))
     (should (eq (agent-shell-workflow-spec-target spec) :session-reuse)))))

(ert-deftest agent-shell-workflow/def-defaults-category-and-target ()
  "Category defaults to General and target defaults to :ask when omitted."
  (asw-test/isolate
   (agent-shell-workflow-define bare :template "hi")
   (let ((spec (agent-shell-workflow-get 'bare)))
     (should (equal (agent-shell-workflow-spec-category spec) "General"))
     (should (eq (agent-shell-workflow-spec-target spec) :ask)))))

(ert-deftest agent-shell-workflow/def-requires-template ()
  "Registering without :template signals an error."
  (asw-test/isolate
   (should-error (agent-shell-workflow-register :id 'no-template))))

(ert-deftest agent-shell-workflow/redefine-replaces-entry ()
  "Re-registering an existing id replaces rather than duplicates it."
  (asw-test/isolate
   (agent-shell-workflow-define dup :template "one")
   (agent-shell-workflow-define dup :template "two")
   (should (= 1 (hash-table-count agent-shell-workflow-registry)))
   (should (equal (agent-shell-workflow-spec-template (agent-shell-workflow-get 'dup)) "two"))))

(ert-deftest agent-shell-workflow/list-returns-all-specs ()
  "agent-shell-workflow-list returns every registered spec."
  (asw-test/isolate
   (agent-shell-workflow-define a :template "a")
   (agent-shell-workflow-define b :template "b")
   (should (= 2 (length (agent-shell-workflow-list))))))

;;; ─────────────────────────────────────────────────────────────
;;; Template rendering

(ert-deftest agent-shell-workflow/render-substitutes-args ()
  "{{args.KEY}} resolves against the :args sub-plist."
  (should (equal (agent-shell-workflow-render "Hello {{args.name}}" (list :args (list :name "world")))
                 "Hello world")))

(ert-deftest agent-shell-workflow/render-substitutes-top-level ()
  "{{key}} without an args. prefix resolves against the top-level ctx."
  (should (equal (agent-shell-workflow-render "Log:\n{{ci-log}}" (list :ci-log "boom"))
                 "Log:\nboom")))

(ert-deftest agent-shell-workflow/render-missing-key-is-empty ()
  "An unresolved placeholder renders as an empty string, not an error."
  (should (equal (agent-shell-workflow-render "[{{missing}}]" nil) "[]")))

(ert-deftest agent-shell-workflow/render-multiple-placeholders ()
  "Multiple placeholders in one template all resolve correctly.
Regression test: `split-string' inside the replacer must not clobber the
match-data `replace-regexp-in-string' relies on for subsequent matches."
  (should (equal (agent-shell-workflow-render
                  "{{args.repo}}#{{args.run-id}} {{ci-summary}}"
                  (list :args (list :repo "acme/x" :run-id 42) :ci-summary "OK"))
                 "acme/x#42 OK")))

(ert-deftest agent-shell-workflow/render-numeric-arg-stringified ()
  "A non-string value (e.g. an integer arg) is stringified for substitution."
  (should (equal (agent-shell-workflow-render "run {{args.run-id}}" (list :args (list :run-id 7)))
                 "run 7")))

;;; ─────────────────────────────────────────────────────────────
;;; Argument collection

(ert-deftest agent-shell-workflow/collect-args-skips-provided ()
  "Arguments already present in the provided plist are not re-read."
  (asw-test/isolate
   (agent-shell-workflow-define needs-arg
     :args ((thing :prompt "Thing: "))
     :template "{{args.thing}}")
   (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (error "should not prompt"))))
     (should (equal (agent-shell-workflow--collect-args
                     (agent-shell-workflow-get 'needs-arg) (list :thing "given"))
                    (list :thing "given"))))))

(ert-deftest agent-shell-workflow/collect-args-reads-missing ()
  "A missing argument is read interactively via its declared prompt."
  (asw-test/isolate
   (agent-shell-workflow-define needs-arg
     :args ((thing :prompt "Thing: "))
     :template "{{args.thing}}")
   (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "typed")))
     (should (equal (agent-shell-workflow--collect-args (agent-shell-workflow-get 'needs-arg) nil)
                    (list :thing "typed"))))))

(ert-deftest agent-shell-workflow/collect-args-normalizes-bare-symbol-names ()
  "Bare-symbol arg-spec names normalize to keyword plist keys."
  (asw-test/isolate
   (should (eq (agent-shell-workflow--arg-key 'thing) :thing))
   (should (eq (agent-shell-workflow--arg-key :thing) :thing))))

(ert-deftest agent-shell-workflow/read-arg-integer-type-uses-read-number ()
  "An arg-spec of :type integer reads its value via `read-number'."
  (cl-letf (((symbol-function 'read-number) (lambda (&rest _) 7)))
    (should (equal (agent-shell-workflow--read-arg '(run-id :type integer)) '(:run-id . 7)))))

(ert-deftest agent-shell-workflow/read-arg-symbol-type-uses-completing-read ()
  "An arg-spec of :type symbol reads its value via `completing-read', interned."
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "chosen")))
    (should (equal (agent-shell-workflow--read-arg '(mode :type symbol)) '(:mode . chosen)))))

(ert-deftest agent-shell-workflow/read-arg-required-empty-signals-error ()
  "A required (non-optional) arg-spec errors when the typed value is empty."
  (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
    (should-error (agent-shell-workflow--read-arg '(thing :prompt "Thing: ")) :type 'user-error)))

(ert-deftest agent-shell-workflow/read-arg-optional-empty-is-allowed ()
  "An :optional arg-spec permits an empty typed value without erroring."
  (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
    (should (equal (agent-shell-workflow--read-arg '(thing :optional t)) '(:thing . "")))))

;;; ─────────────────────────────────────────────────────────────
;;; Pre/post execution engine

(ert-deftest agent-shell-workflow/exec-pre-noop-without-pre-op ()
  "With no pre-op, exec-pre calls back with ctx unchanged."
  (asw-test/isolate
   (agent-shell-workflow-define no-pre :template "x")
   (let (result)
     (agent-shell-workflow-exec-pre (agent-shell-workflow-get 'no-pre) '(:a 1)
                                  (lambda (ctx) (setq result ctx)))
     (should (equal result '(:a 1))))))

(ert-deftest agent-shell-workflow/exec-pre-synchronous ()
  "A one-argument pre-op runs synchronously and its return value is passed on."
  (asw-test/isolate
   (agent-shell-workflow-define sync-pre
     :pre-op (lambda (ctx) (plist-put ctx :extra "added"))
     :template "x")
   (let (result)
     (agent-shell-workflow-exec-pre (agent-shell-workflow-get 'sync-pre) (list :a 1)
                                  (lambda (ctx) (setq result ctx)))
     (should (equal (plist-get result :extra) "added")))))

(ert-deftest agent-shell-workflow/exec-pre-asynchronous ()
  "A two-argument pre-op is treated as async and must invoke its own callback."
  (asw-test/isolate
   (agent-shell-workflow-define async-pre
     :pre-op (lambda (ctx callback) (funcall callback (plist-put ctx :extra "async")))
     :template "x")
   (let (result)
     (agent-shell-workflow-exec-pre (agent-shell-workflow-get 'async-pre) (list :a 1)
                                  (lambda (ctx) (setq result ctx)))
     (should (equal (plist-get result :extra) "async")))))

(ert-deftest agent-shell-workflow/exec-pre-skip-sync-ends-turn-silently ()
  "A synchronous pre-op that signals skip never reaches the callback."
  (asw-test/isolate
   (register-agent-shell-workflow skip-sync
     :pre-op (lambda (_ctx) (agent-shell-workflow-skip "nothing new"))
     :template "x")
   (let (called msgs)
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest a) (push (apply #'format fmt a) msgs))))
       (agent-shell-workflow-exec-pre (agent-shell-workflow-get 'skip-sync) nil
                                      (lambda (_) (setq called t))))
     (should-not called)
     (should (seq-some (lambda (m) (string-match-p "skipped: nothing new" m)) msgs)))))

(ert-deftest agent-shell-workflow/exec-pre-skip-async-and-default-reason ()
  "An asynchronous pre-op can skip too; the reason defaults to \"nothing to do\"."
  (asw-test/isolate
   (register-agent-shell-workflow skip-async
     :pre-op (lambda (_ctx _callback) (agent-shell-workflow-skip))
     :template "x")
   (let (called msgs)
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest a) (push (apply #'format fmt a) msgs))))
       (agent-shell-workflow-exec-pre (agent-shell-workflow-get 'skip-async) nil
                                      (lambda (_) (setq called t))))
     (should-not called)
     (should (seq-some (lambda (m) (string-match-p "skipped: nothing to do" m)) msgs)))))

(ert-deftest agent-shell-workflow/exec-pre-callback-errors-are-not-skips ()
  "An error in the callback of a synchronous pre-op propagates instead of being swallowed."
  (asw-test/isolate
   (register-agent-shell-workflow cb-error
     :pre-op (lambda (ctx) ctx)
     :template "x")
   (should-error (agent-shell-workflow-exec-pre (agent-shell-workflow-get 'cb-error) nil
                                                (lambda (_) (error "downstream boom")))
                 :type 'error)
   ;; A skip signalled by the callback is likewise not absorbed by the pre-op guard.
   (should-error (agent-shell-workflow-exec-pre
                  (agent-shell-workflow-get 'cb-error) nil
                  (lambda (_) (agent-shell-workflow-skip "from callback")))
                 :type 'agent-shell-workflow-skip)))

(defmacro asw-test/with-dispatch-rendered-stubbed (delivery &rest body)
  "Run BODY with `--dispatch-rendered' delivery replaced by function DELIVERY."
  (declare (indent 1))
  `(let ((agent-shell-workflow-dispatch-target-functions nil))
     (cl-letf (((symbol-function 'agent-shell-workflow--dispatch-to-buffer) ,delivery))
       ,@body)))

(defvar asw-test--handoff-calls nil
  "Recorded `:after-handoff' invocations.")

(defun asw-test--record-handoff (ctx)
  "Record CTX as an :after-handoff call."
  (push ctx asw-test--handoff-calls))

(defun asw-test--failing-handoff (_ctx)
  "Signal an error from :after-handoff."
  (error "handoff exploded"))

(ert-deftest agent-shell-workflow/after-handoff-runs-once-after-delivery ()
  "`:after-handoff' is called with ctx after a successful hand-off."
  (asw-test/isolate
   (register-agent-shell-workflow handoff-ok :template "x" :target :session-reuse)
   (let ((asw-test--handoff-calls nil)
         (order nil)
         (spec (agent-shell-workflow-get 'handoff-ok))
         (ctx (list :shell-buffer (current-buffer)
                    :after-handoff #'asw-test--record-handoff)))
     (asw-test/with-dispatch-rendered-stubbed (lambda (&rest _) (push 'delivered order) 'done)
       (should (eq 'done (agent-shell-workflow--dispatch-rendered spec ctx nil nil "/tmp/x"))))
     (should (= 1 (length asw-test--handoff-calls)))
     (should (eq (plist-get (car asw-test--handoff-calls) :after-handoff)
                 #'asw-test--record-handoff))
     (should (equal order '(delivered))))))

(ert-deftest agent-shell-workflow/after-handoff-skipped-when-delivery-fails ()
  "A delivery error propagates and `:after-handoff' never runs."
  (asw-test/isolate
   (register-agent-shell-workflow handoff-fail :template "x" :target :session-reuse)
   (let ((asw-test--handoff-calls nil)
         (spec (agent-shell-workflow-get 'handoff-fail))
         (ctx (list :shell-buffer (current-buffer)
                    :after-handoff #'asw-test--record-handoff)))
     (asw-test/with-dispatch-rendered-stubbed (lambda (&rest _) (error "no shell"))
       (should-error (agent-shell-workflow--dispatch-rendered spec ctx nil nil "/tmp/x")))
     (should-not asw-test--handoff-calls))))

(ert-deftest agent-shell-workflow/after-handoff-error-is-reported-not-raised ()
  "A failing `:after-handoff' is reported via `message' and the result is kept."
  (asw-test/isolate
   (register-agent-shell-workflow handoff-boom :template "x" :target :session-reuse)
   (let ((spec (agent-shell-workflow-get 'handoff-boom))
         (ctx (list :shell-buffer (current-buffer)
                    :after-handoff #'asw-test--failing-handoff))
         msgs)
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest a) (push (apply #'format fmt a) msgs))))
       (asw-test/with-dispatch-rendered-stubbed (lambda (&rest _) 'kept)
         (should (eq 'kept (agent-shell-workflow--dispatch-rendered spec ctx nil nil "/tmp/x")))))
     (should (seq-some (lambda (m) (string-match-p "after-handoff failed: handoff exploded" m))
                       msgs)))))

(ert-deftest agent-shell-workflow/after-handoff-non-function-is-ignored ()
  "A non-function `:after-handoff' value is ignored."
  (asw-test/isolate
   (register-agent-shell-workflow handoff-bad :template "x" :target :session-reuse)
   (let ((spec (agent-shell-workflow-get 'handoff-bad))
         (ctx (list :shell-buffer (current-buffer) :after-handoff "not-a-function")))
     (asw-test/with-dispatch-rendered-stubbed (lambda (&rest _) 'ok)
       (should (eq 'ok (agent-shell-workflow--dispatch-rendered spec ctx nil nil "/tmp/x")))))))

(ert-deftest agent-shell-workflow/exec-post-defaults-to-done ()
  "With no post-op, exec-post returns :done."
  (asw-test/isolate
   (agent-shell-workflow-define no-post :template "x")
   (should (eq (agent-shell-workflow-exec-post (agent-shell-workflow-get 'no-post) nil nil "resp")
              :done))))

(ert-deftest agent-shell-workflow/exec-post-invokes-post-op ()
  "The post-op is called with shell-buffer, ctx, and response text."
  (asw-test/isolate
   (let (seen)
     (agent-shell-workflow-define with-post
       :post-op (lambda (buf ctx resp) (setq seen (list buf ctx resp)) :close)
       :template "x")
     (should (eq (agent-shell-workflow-exec-post (agent-shell-workflow-get 'with-post) 'buf '(:a 1) "resp")
                :close))
     (should (equal seen (list 'buf '(:a 1) "resp"))))))

(ert-deftest agent-shell-workflow/apply-post-result-drop-context ()
  ":drop-context enqueues a clear command for the shell buffer."
  (asw-test/isolate
   (let ((called nil))
     (cl-letf (((symbol-function 'agent-shell-queue-enqueue-clear)
                (lambda (buf) (setq called buf))))
       (agent-shell-workflow--apply-post-result :drop-context 'my-buf)
       (should (eq called 'my-buf))))))

(ert-deftest agent-shell-workflow/apply-post-result-close-kills-buffer ()
  ":close kills a live shell buffer."
  (asw-test/isolate
   (let ((buf (generate-new-buffer "asw-test-close")))
     (unwind-protect
         (progn
           (agent-shell-workflow--apply-post-result :close buf)
           (should-not (buffer-live-p buf)))
       (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest agent-shell-workflow/apply-post-result-chain-dispatches-next ()
  "(:chain ID ARGS) dispatches the next prompt with session-reuse and submit."
  (asw-test/isolate
   (let (seen)
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (id &rest keys) (setq seen (cons id keys)))))
       (agent-shell-workflow--apply-post-result '(:chain next-id (:x 1)) 'buf)
       (should (eq (car seen) 'next-id))
       (should (equal (plist-get (cdr seen) :target) :session-reuse))
       (should (plist-get (cdr seen) :submit))))))

(ert-deftest agent-shell-workflow/apply-post-result-done-is-noop ()
  ":done (and any unrecognized value) does nothing observable."
  (asw-test/isolate
   (should (null (agent-shell-workflow--apply-post-result :done 'buf)))
   (should (null (agent-shell-workflow--apply-post-result :unknown-flag 'buf)))))

;;; ─────────────────────────────────────────────────────────────
;;; Dispatch routing

(ert-deftest agent-shell-workflow/resolve-target-passes-through-concrete-target ()
  "A concrete target resolves to itself without prompting."
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (error "should not prompt"))))
    (should (eq (agent-shell-workflow--resolve-target :session-new) :session-new))))

(ert-deftest agent-shell-workflow/resolve-target-ask-prompts-via-completing-read ()
  ":ask resolves interactively via `completing-read', interned to a keyword."
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) ":queue")))
    (should (eq (agent-shell-workflow--resolve-target :ask) :queue))))

(ert-deftest agent-shell-workflow/dispatch-unknown-id-errors ()
  "Dispatching an unregistered id signals an error."
  (asw-test/isolate
   (should-error (agent-shell-workflow-dispatch 'does-not-exist))))

(ert-deftest agent-shell-workflow/dispatch-queue-target-enqueues ()
  "A :queue target enqueues a prompt-library item instead of inserting."
  (asw-test/isolate
   (agent-shell-workflow-define queued
     :args ((thing :prompt "Thing: "))
     :template "do {{args.thing}}"
     :target :queue)
   (let (enqueued)
     (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args)
                (lambda (args kind buf) (setq enqueued (list args kind buf)))))
       (agent-shell-workflow-dispatch 'queued :args (list :thing "x"))
       (should (eq (nth 1 enqueued) 'workflow))
       (should (null (nth 2 enqueued)))
       (should (equal (plist-get (read (nth 0 enqueued)) :rendered) "do x"))))))

(ert-deftest agent-shell-workflow/dispatch-session-inserts-rendered-text ()
  "A session target renders the template and inserts it via agent-shell-insert."
  (asw-test/isolate
   (agent-shell-workflow-define direct
     :args ((thing :prompt "Thing: "))
     :template "do {{args.thing}}"
     :target :session-new
     :submit t)
   (let (inserted)
     (cl-letf (((symbol-function 'agent-shell-new-shell) (lambda (&rest _) 'new-buf))
               ((symbol-function 'agent-shell-insert)
                (lambda (&rest keys) (setq inserted keys))))
       (agent-shell-workflow-dispatch 'direct :args (list :thing "x"))
       (should (equal (plist-get inserted :text) "do x"))
       (should (plist-get inserted :submit))
       (should (eq (plist-get inserted :shell-buffer) 'new-buf))))))

(ert-deftest agent-shell-workflow/dispatch-session-reuse-prefers-existing-buffer ()
  ":session-reuse picks an existing directory-scoped buffer over creating one."
  (asw-test/isolate
   (agent-shell-workflow-define reuse-target :template "hi" :target :session-reuse :submit t)
   (let* ((buf (generate-new-buffer "asw-test-reuse"))
          new-shell-called)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers) (lambda (_dir) (list buf)))
                   ((symbol-function 'agent-shell-new-shell) (lambda (&rest _) (setq new-shell-called t)))
                   ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                   ((symbol-function 'agent-shell-insert) #'ignore))
           (agent-shell-workflow-dispatch 'reuse-target)
           (should-not new-shell-called))
       (kill-buffer buf)))))

(ert-deftest agent-shell-workflow/dispatch-with-post-op-subscribes-using-insertion-end ()
  "When a spec has a post-op, dispatch subscribes to turn-complete with a
:response-start position taken from agent-shell-insert's return value."
  (asw-test/isolate
   (agent-shell-workflow-define with-post
     :template "hi"
     :target :session-new
     :post-op (lambda (_buf _ctx _resp) :done))
   (let (subscribed-args)
     (cl-letf (((symbol-function 'agent-shell-new-shell) (lambda (&rest _) 'new-buf))
               ((symbol-function 'agent-shell-insert) (lambda (&rest _) (list (cons :end 42))))
               ((symbol-function 'agent-shell-subscribe-to)
                (lambda (&rest keys) (setq subscribed-args keys) 'token)))
       (agent-shell-workflow-dispatch 'with-post)
       (should (eq (plist-get subscribed-args :shell-buffer) 'new-buf))
       (should (eq (plist-get subscribed-args :event) 'turn-complete))))))

(ert-deftest agent-shell-workflow/dispatch-without-post-op-does-not-subscribe ()
  "When a spec has no post-op, dispatch never calls agent-shell-subscribe-to."
  (asw-test/isolate
   (agent-shell-workflow-define no-post-dispatch :template "hi" :target :session-new)
   (let (subscribe-called)
     (cl-letf (((symbol-function 'agent-shell-new-shell) (lambda (&rest _) 'new-buf))
               ((symbol-function 'agent-shell-insert) (lambda (&rest _) (list (cons :end 1))))
               ((symbol-function 'agent-shell-subscribe-to)
                (lambda (&rest _) (setq subscribe-called t))))
       (agent-shell-workflow-dispatch 'no-post-dispatch)
       (should-not subscribe-called)))))

(ert-deftest agent-shell-workflow/last-response-text-delegates-to-queue-walker ()
  "agent-shell-workflow--last-response-text reuses the queue's visible-text walk."
  (let ((buf (generate-new-buffer "asw-test-response")) seen)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-queue--collect-visible-response-text)
                   (lambda (sbuf start) (setq seen (list sbuf start)) "captured")))
          (should (equal (agent-shell-workflow--last-response-text buf 7) "captured"))
          (should (equal seen (list buf 7))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/last-response-text-nil-without-start-pos ()
  "With no :response-start (no post-op was registered), no text is captured."
  (let ((buf (generate-new-buffer "asw-test-response-nil")))
    (unwind-protect
        (should (null (agent-shell-workflow--last-response-text buf nil)))
      (kill-buffer buf))))

;;; ─────────────────────────────────────────────────────────────
;;; Queue integration

(ert-deftest agent-shell-workflow/queue-item-type-registered ()
  "The prompt-library item type is registered against agent-shell-queue."
  (should (agent-shell-queue--type-for-kind 'workflow)))

(ert-deftest agent-shell-workflow/dispatch-queue-item-inserts-rendered-text ()
  "Dispatching a queued prompt-library item inserts its stored rendered text."
  (asw-test/isolate
   (let* ((buf (generate-new-buffer "asw-test-queue-item"))
          (item (agent-shell-queue--make-item
                 (prin1-to-string (list :prompt-id 'x :rendered "queued text"))
                 nil 'workflow))
          inserted)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-insert)
                    (lambda (&rest keys) (setq inserted keys))))
           (agent-shell-workflow--dispatch-queue-item item (buffer-name buf))
           (should (equal (plist-get inserted :text) "queued text"))
           (should (plist-get inserted :submit)))
       (kill-buffer buf)))))

;;; ─────────────────────────────────────────────────────────────
;;; Built-in library prompts

(ert-deftest agent-shell-workflow/built-in-load-order ()
  "Built-in modules load and register workflows from each entry point."
  (let* ((pkg-root (or (bound-and-true-p agent-shell-workflow-test--root)
                       "/home/tychoish/src/agent-shell-workflow/"))
         (load-prefer-newer t)
         (load-path (cons pkg-root
                          (seq-remove (lambda (dir)
                                        (and (stringp dir)
                                             (string-match-p "/elpa/agent-shell-workflow-" dir)))
                                      load-path))))
    (dolist (entry '(agent-shell-workflow agent-shell-workflow-library
                     agent-shell-workflow-github agent-shell-workflow-pipeline
                     agent-shell-workflow-menu))
      (cl-progv '(features)
          (list (seq-remove
                 (lambda (feature)
                   (string-prefix-p "agent-shell-workflow" (symbol-name feature)))
                 features))
        (let ((agent-shell-workflow-registry (make-hash-table :test #'eq)))
          (require entry)
          (dolist (id '(create-commit fix-ci executor-pipeline-run))
            (should (agent-shell-workflow-get id))))))))

(ert-deftest agent-shell-workflow/library-registers-built-ins ()
  "The example prompt library registers all four built-in workflows."
  (dolist (id '(create-commit create-commit-series fix-ci group-fix-ci group-create-commit group-create-commit-series pr-review-patch expand-coverage refactor-module executor-pipeline-run executor-pipeline-verify))
    (should (agent-shell-workflow-get id))))

(ert-deftest agent-shell-workflow/library-diff-summary-short-diff ()
  "Short diff (<= 5 lines) is returned in full."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
             (lambda (&rest _) "--- a/f\n+++ b/f\n@@ -1 +1 @@\n-a\n+b")))
    (let ((res (agent-shell-workflow-library--diff-summary '("HEAD") 5)))
      (should (string-match-p "\\+b" res))
      (should-not (string-match-p "Diff exceeds" res)))))

(ert-deftest agent-shell-workflow/library-diff-summary-long-diff-uses-stat ()
  "Long diff (> 5 lines) uses diffstat and note."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
             (lambda (&rest args)
               (if (member "--stat" args)
                   " foo.el | 10 +++++-----\n 1 file changed"
                 "line1\nline2\nline3\nline4\nline5\nline6\nline7"))))
    (let ((res (agent-shell-workflow-library--diff-summary '("HEAD") 5)))
      (should (string-match-p "foo\\.el | 10" res))
      (should (string-match-p "Diff exceeds 5 lines" res)))))

(ert-deftest agent-shell-workflow/library-diff-summary-empty ()
  "Empty diff returns (no changes)."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
             (lambda (&rest _) "")))
    (should (equal (agent-shell-workflow-library--diff-summary '("HEAD") 5) "(no changes)"))))

(ert-deftest agent-shell-workflow/library-sanitize-name ()
  "agent-shell-workflow-library--sanitize-name strips invalid characters, prefixes, and truncates."
  (should (equal (agent-shell-workflow-library--sanitize-name "feature/cool-branch#42") "feature-cool-branch-42"))
  (should (equal (agent-shell-workflow-library--sanitize-name "---lead-and-trail---") "lead-and-trail"))
  (should (equal (agent-shell-workflow-library--sanitize-name "...lead.and.trail...") "lead.and.trail"))
  (should (equal (agent-shell-workflow-library--sanitize-name "safe.branch_1") "safe.branch_1"))
  (should (equal (agent-shell-workflow-library--sanitize-name "refs/heads/feature/login") "feature-login"))
  (should (equal (agent-shell-workflow-library--sanitize-name "origin/feature/login") "feature-login"))
  (should (equal (agent-shell-workflow-library--sanitize-name "feature//multiple---dashes") "feature-multiple-dashes"))
  ;; Truncation tests
  (should (equal (agent-shell-workflow-library--sanitize-name "a-very-long-branch-name-with-many-words" 15) "a-very-long-bra"))
  ;; 12 characters would end in trailing hyphen "a-very-long-", which must be trimmed to "a-very-long"
  (should (equal (agent-shell-workflow-library--sanitize-name "a-very-long-branch-name-with-many-words" 12) "a-very-long"))
  (should (equal (agent-shell-workflow-library--sanitize-name nil) ""))
  (should (equal (agent-shell-workflow-library--sanitize-name "") "")))

(ert-deftest agent-shell-workflow/library-unique-artifact-dir-truncates-long-branch ()
  "agent-shell-workflow-library--unique-artifact-dir truncates branch names in dir path."
  (let ((tmp-dir (make-temp-file "asq-uniq-trunc-test-" t)))
    (unwind-protect
        (let* ((long-branch "feature/JIRA-12345-extremely-long-branch-name-describing-a-huge-refactor")
               (d (agent-shell-workflow-library--unique-artifact-dir tmp-dir "run-100" long-branch "20260927")))
          ;; Branch portion should be truncated to 30 characters
          (should (equal (file-name-nondirectory d)
                         "20260927-run-100-feature-JIRA-12345-extremely-l-1"))
          (should (file-directory-p d))
          ;; Custom max length (13 chars would be "feature-JIRA-", trimmed to "feature-JIRA")
          (let ((d-custom (agent-shell-workflow-library--unique-artifact-dir tmp-dir "run-101" long-branch "20260927" 13)))
            (should (equal (file-name-nondirectory d-custom)
                           "20260927-run-101-feature-JIRA-1"))
            (should (file-directory-p d-custom))))
      (delete-directory tmp-dir t))))

(ert-deftest agent-shell-workflow/library-unique-artifact-dir-increments ()
  "agent-shell-workflow-library--unique-artifact-dir increments counter when directory exists."
  (let ((tmp-dir (make-temp-file "asq-uniq-dir-test-" t)))
    (unwind-protect
        (let* ((d1 (agent-shell-workflow-library--unique-artifact-dir tmp-dir "run-99" "main" "20260927"))
               (d2 (agent-shell-workflow-library--unique-artifact-dir tmp-dir "run-99" "main" "20260927"))
               (d3 (agent-shell-workflow-library--unique-artifact-dir tmp-dir "run-99" "main" "20260927"))
               (d-other (agent-shell-workflow-library--unique-artifact-dir tmp-dir "run-99" "feat/x" "20260927")))
          (should (equal (file-name-nondirectory d1) "20260927-run-99-main-1"))
          (should (equal (file-name-nondirectory d2) "20260927-run-99-main-2"))
          (should (equal (file-name-nondirectory d3) "20260927-run-99-main-3"))
          (should (equal (file-name-nondirectory d-other) "20260927-run-99-feat-x-1"))
          (should (file-directory-p d1))
          (should (file-directory-p d2))
          (should (file-directory-p d3))
          (should (file-directory-p d-other)))
      (delete-directory tmp-dir t))))

(ert-deftest agent-shell-workflow/library-fix-ci-pre-op-populates-ctx ()
  "fix-ci's pre-op fetches summary and log text via gh into ctx."
  (let ((tmp-dir (make-temp-file "asq-fix-ci-pre-" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--project-root)
                   (lambda () (file-name-as-directory tmp-dir)))
                  ((symbol-function 'agent-shell-workflow-library--shell)
                   (lambda (&rest args) (mapconcat #'identity args " "))))
          (let ((ctx (agent-shell-workflow-library--fix-ci-pre-op
                      (list :args (list :repo "acme/x" :run-id 9)))))
            (should (string-match-p "acme/x" (plist-get ctx :ci-summary)))
            (should (string-match-p "--log-failed" (plist-get ctx :ci-log)))))
      (delete-directory tmp-dir t))))

(ert-deftest agent-shell-workflow/library-fix-ci-saves-files-and-renders-template ()
  "Legacy fix-ci pre-op saves logs/jobs/index to filesystem without inlining logs."
  (let ((tmp-dir (make-temp-file "asq-fix-ci-test-" t)))
    (unwind-protect
        (cl-letf (((symbol-function (quote agent-shell-workflow-library--project-root))
                   (lambda () (file-name-as-directory tmp-dir)))
                  ((symbol-function (quote agent-shell-workflow-library--shell))
                   (lambda (&rest args)
                     (cond
                      ((member "--log-failed" args)
                       "--- FAIL: TestWidget (0.05s)\n    widget_test.go:42: unexpected nil\nFAIL")
                      ((member "--json" args)
                       "{\"jobs\":[{\"name\":\"test\",\"conclusion\":\"failure\"}]}")
                      (t
                       "X Run #123 (Workflow: CI, Branch: main)")))))
          (let* ((ctx (agent-shell-workflow-library--fix-ci-pre-op
                       (list :args (list :repo "org/app" :run-id 123))))
                 (log-path (expand-file-name (plist-get ctx :ci-log-file) tmp-dir))
                 (jobs-path (expand-file-name (plist-get ctx :ci-jobs-file) tmp-dir))
                 (index-path (expand-file-name (plist-get ctx :ci-index-file) tmp-dir)))
            (should (file-exists-p log-path))
            (should (file-exists-p jobs-path))
            (should (file-exists-p index-path))
            (with-temp-buffer
              (insert-file-contents log-path)
              (should (string-match-p "TestWidget" (buffer-string))))
            (with-temp-buffer
              (insert-file-contents index-path)
              (should (string-match-p "CI Triage Index" (buffer-string))))
            (should (string-match-p "\\.agent/fix-ci/[^/]+/run-123-logs\\.txt" (plist-get ctx :ci-log-file)))
            (should (string-match-p "\\.agent/fix-ci/[^/]+/run-123-jobs\\.json" (plist-get ctx :ci-jobs-file)))
            (should (string-match-p "\\.agent/fix-ci/[^/]+/ci-triage-index\\.md" (plist-get ctx :ci-index-file)))
            (should (string-match-p "\\.agent/fix-ci/[^/]+/fix-plan\\.md" (plist-get ctx :ci-plan-file)))))
      (delete-directory tmp-dir t))))

(ert-deftest agent-shell-workflow/fix-ci-tool-based-directive ()
  "fix-ci skips pre-op and directs the agent to call `magit_dash_ci_fetch_artifacts'."
  (let* ((spec (agent-shell-workflow-get 'fix-ci))
         (rendered (agent-shell-workflow-render
                    (agent-shell-workflow-spec-template spec)
                    (list :args (list :repo "org/app" :run-id 123 :branch "main")))))
    (should-not (agent-shell-workflow-spec-pre-op spec))
    (should (string-match-p "magit_dash_ci_fetch_artifacts" rendered))
    (should (string-match-p "magit-dash" rendered))
    (should (string-match-p "org/app" rendered))
    (should (string-match-p "123" rendered))
    (should (string-match-p "Do NOT read the entire log file into context" rendered))
    (should (string-match-p "150-200 lines" rendered))))



(ert-deftest agent-shell-workflow/fix-ci-shared-repair-contract ()
  "Every CI repair entry point retains confirmation, prevention and commits."
  (seq-do
   (lambda (id)
     (let ((text (agent-shell-workflow-render
                  (agent-shell-workflow-spec-template
                   (agent-shell-workflow-get id))
                  (list :repos (list (list :name "sample" :path "/tmp/sample"))
                        :args (list :repo "org/sample" :branch "main"
                                    :multi-package-run-id "sample")))))
       (seq-do (lambda (instruction)
                 (should (string-match-p (regexp-quote instruction) text)))
               '("ask_question" "AskUserQuestion" "request_user_input"
                 "wait for confirmation before editing source"
                 "prevent this class of bug recurring"
                 "After initial validation passes"
                 "Keep the plan/tracker current" "Conventional"
                 "elisp_validate" "NEVER" "PUSH"))
       (should (string-match-p "magit_dash_ci_fetch_artifacts" text))))
   '(fix-ci group-fix-ci multi-package-fix-ci)))

(ert-deftest agent-shell-workflow/library-fix-ci-unique-directories-prevent-collision ()
  "fix-ci pre-op creates distinct directories across multiple attempts without overwriting."
  (let ((tmp-dir (make-temp-file "asq-fix-ci-col-test-" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--project-root)
                   (lambda () (file-name-as-directory tmp-dir)))
                  ((symbol-function 'agent-shell-workflow-library--shell)
                   (lambda (&rest args)
                     (cond
                      ((member "--log-failed" args) "attempt log")
                      ((member "--json" args) "{\"jobs\":[]}")
                      (t "Run summary")))))
          (let* ((ctx1 (agent-shell-workflow-library--fix-ci-pre-op
                        (list :args (list :repo "org/app" :run-id 123 :date "20260927"))))
                 (log1 (expand-file-name (plist-get ctx1 :ci-log-file) tmp-dir))
                 (plan1 (expand-file-name (plist-get ctx1 :ci-plan-file) tmp-dir)))
            ;; Simulate agent writing plan in attempt 1
            (with-temp-file plan1 (insert "plan for attempt 1"))
            ;; Now run fix-ci again for the same run
            (let* ((ctx2 (agent-shell-workflow-library--fix-ci-pre-op
                          (list :args (list :repo "org/app" :run-id 123 :date "20260927"))))
                   (log2 (expand-file-name (plist-get ctx2 :ci-log-file) tmp-dir))
                   (plan2 (expand-file-name (plist-get ctx2 :ci-plan-file) tmp-dir)))
              (should-not (equal (plist-get ctx1 :ci-dir) (plist-get ctx2 :ci-dir)))
              (should (string-match-p "-1$" (plist-get ctx1 :ci-dir)))
              (should (string-match-p "-2$" (plist-get ctx2 :ci-dir)))
              ;; Attempt 1 plan is not overwritten
              (with-temp-buffer
                (insert-file-contents plan1)
                (should (equal (buffer-string) "plan for attempt 1")))
              ;; Attempt 2 plan file is distinct and does not yet exist
              (should-not (file-exists-p plan2))
              (should (file-exists-p log1))
              (should (file-exists-p log2)))))
      (delete-directory tmp-dir t))))

(ert-deftest agent-shell-workflow/library-resolve-ci-run-auto-selects-failing ()
  "Auto-selects the latest run when its conclusion indicates failure."
  (let ((runs '(((databaseId . 34348785571) (displayTitle . "bump: dependencies") (status . "completed") (conclusion . "failure") (headBranch . "main") (headSha . "dd16f2f0107ebda9373d78cda7049397db797605"))
                ((databaseId . 34295328476) (displayTitle . "fix bug") (status . "completed") (conclusion . "success") (headBranch . "main") (headSha . "cdc9b486796226f379f82f32a66b385408cc19be")))))
    (cl-letf (((symbol-function 'agent-shell-workflow-library--fetch-runs) (lambda (&rest _) runs))
              ((symbol-function 'agent-shell-workflow-library--current-branch) (lambda () "main"))
              ((symbol-function 'annotated-completing-read) (lambda (&rest _) (error "should not prompt"))))
      (should (= 34348785571 (agent-shell-workflow-library--resolve-ci-run "acme/x" "main"))))))

(ert-deftest agent-shell-workflow/library-resolve-ci-run-prefers-head-commit-failure ()
  "Auto-selects the failing run corresponding to the local HEAD commit even if a newer run exists on branch."
  (let ((runs '(((databaseId . 999) (displayTitle . "newer run") (status . "completed") (conclusion . "success") (headBranch . "main") (headSha . "sha-newer"))
                ((databaseId . 888) (displayTitle . "local commit run") (status . "completed") (conclusion . "failure") (headBranch . "main") (headSha . "sha-head-12345")))))
    (cl-letf (((symbol-function 'agent-shell-workflow-library--fetch-runs) (lambda (&rest _) runs))
              ((symbol-function 'agent-shell-workflow-library--current-branch) (lambda () "main"))
              ((symbol-function 'agent-shell-workflow-library--git-output)
               (lambda (&rest args) (if (equal args '("rev-parse" "HEAD")) "sha-head-12345" "")))
              ((symbol-function 'annotated-completing-read) (lambda (&rest _) (error "should not prompt"))))
      (should (= 888 (agent-shell-workflow-library--resolve-ci-run "acme/x" "main"))))))

(ert-deftest agent-shell-workflow/library-resolve-ci-run-uses-acr-picker-when-not-failing ()
  "Presents an ACR picker when the latest run is not failing."
  (let ((runs '(((databaseId . 111) (displayTitle . "feat: test") (status . "completed") (conclusion . "success") (headBranch . "main") (headSha . "abc1234567") (startedAt . "2026-09-09T10:00:00Z") (updatedAt . "2026-09-09T10:02:00Z") (createdAt . "2026-09-09T10:00:00Z"))
                ((databaseId . 222) (displayTitle . "fix: bug") (status . "completed") (conclusion . "failure") (headBranch . "main") (headSha . "def9876543") (startedAt . "2026-09-09T08:00:00Z") (updatedAt . "2026-09-09T08:01:30Z") (createdAt . "2026-09-09T08:00:00Z"))))
        acr-called)
    (cl-letf (((symbol-function 'agent-shell-workflow-library--fetch-runs) (lambda (&rest _) runs))
              ((symbol-function 'agent-shell-workflow-library--current-branch) (lambda () "main"))
              ((symbol-function 'annotated-completing-read)
               (lambda (table &rest _) (setq acr-called table) (caar table)))
              ((symbol-function 'completing-read)
               (lambda (_prompt table &rest _) (setq acr-called table) (caar table))))
      (should (= 111 (agent-shell-workflow-library--resolve-ci-run "acme/x" "main")))
      (should acr-called)
      (should (string-match-p "success" (cdar acr-called))))))
(ert-deftest agent-shell-workflow/library-gather-runs-each-pair-into-ctx ()
  "agent-shell-workflow-library--gather stores each command's output under its key."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--shell)
             (lambda (&rest args) (mapconcat #'identity args " "))))
    (let ((ctx (agent-shell-workflow-library--gather
                '(:a 1) (list (list :one "echo" "one") (list :two "echo" "two")))))
      (should (equal (plist-get ctx :one) "echo one"))
      (should (equal (plist-get ctx :two) "echo two"))
      (should (= 1 (plist-get ctx :a))))))

(ert-deftest agent-shell-workflow/library-pr-review-pre-op-populates-ctx ()
  "pr-review-patch's pre-op fetches PR comments via gh into ctx."
  (let ((tmp-dir (make-temp-file "asq-pr-pre-" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--project-root)
                   (lambda () (file-name-as-directory tmp-dir)))
                  ((symbol-function 'agent-shell-workflow-library--shell)
                   (lambda (&rest args) (mapconcat #'identity args " "))))
          (let ((ctx (agent-shell-workflow-library--pr-review-pre-op
                      (list :args (list :pr-number 42)))))
            (should (string-match-p "42" (plist-get ctx :pr-comments)))
            (should (string-match-p "--comments" (plist-get ctx :pr-comments)))))
      (delete-directory tmp-dir t))))

(ert-deftest agent-shell-workflow/library-pr-review-saves-files-and-renders-template ()
  "pr-review-patch pre-op saves markdown/JSON to filesystem and renders template with paths."
  (let ((tmp-dir (make-temp-file "asq-pr-review-test-" t)))
    (unwind-protect
        (cl-letf (((symbol-function (quote agent-shell-workflow-library--project-root))
                   (lambda () (file-name-as-directory tmp-dir)))
                  ((symbol-function (quote agent-shell-workflow-library--shell))
                   (lambda (&rest args)
                     (cond
                      ((member "--json" args)
                       "{\"title\":\"Support Foo\",\"author\":{\"login\":\"alice\"},\"url\":\"https://github.com/org/app/pull/55\",\"reviews\":[{\"author\":{\"login\":\"bob\"},\"state\":\"COMMENTED\",\"body\":\"Please simplify this function.\"}],\"comments\":[]}")
                      ((member "repos/org/app/pulls/55/comments" args)
                       "[{\"user\":{\"login\":\"carol\"},\"path\":\"widget.go\",\"line\":25,\"diff_hunk\":\"@@ -20,4 +20,5 @@\",\"body\":\"Handle error return here.\"}]")
                      ((member "--comments" args)
                       "Review by bob: Please simplify this function.")
                      (t "")))))
          (let* ((spec (agent-shell-workflow-get (quote pr-review-patch)))
                 (ctx (agent-shell-workflow-library--pr-review-pre-op
                       (list :args (list :repo "org/app" :pr-number 55))))
                 (md-path (expand-file-name (plist-get ctx :pr-comments-file) tmp-dir))
                 (json-path (expand-file-name (plist-get ctx :pr-comments-json-file) tmp-dir))
                 (alias-md (expand-file-name "pr-comments.md" (expand-file-name (plist-get ctx :pr-dir) tmp-dir)))
                 (rendered (agent-shell-workflow-render (agent-shell-workflow-spec-template spec) ctx)))
            ;; Files exist on disk
            (should (file-exists-p md-path))
            (should (file-exists-p json-path))
            (should (file-exists-p alias-md))
            ;; Markdown formatted properly
            (with-temp-buffer
              (insert-file-contents md-path)
              (let ((text (buffer-string)))
                (should (string-match-p "PR #55 Comments: Support Foo" text))
                (should (string-match-p "Review by @bob" text))
                (should (string-match-p "Inline Comment by @carol on `widget\\.go`" text))))
            ;; Rendered template directs agent to MCP tool (no pre-op dump)
            (should-not (agent-shell-workflow-spec-pre-op spec))
            (should (string-match-p "magit_dash_pr_review_artifacts" rendered))
            (should (string-match-p "comments_file" rendered))
            (should (string-match-p "json_file" rendered))
            (should (string-match-p "plan_file" rendered))
            (should (string-match-p "Do NOT read all raw comment data into context" rendered))
            (should (string-match-p "change-required" rendered))
            ;; Rendered template does NOT inline the entire comments dump
            (should-not (string-match-p "Please simplify this function" rendered))))
      (delete-directory tmp-dir t))))



(ert-deftest agent-shell-workflow/library-pr-review-unique-directories-prevent-collision ()
  "pr-review-patch pre-op creates distinct directories across multiple attempts without overwriting."
  (let ((tmp-dir (make-temp-file "asq-pr-col-test-" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--project-root)
                   (lambda () (file-name-as-directory tmp-dir)))
                  ((symbol-function 'agent-shell-workflow-library--shell)
                   (lambda (&rest args)
                     (cond
                      ((member "--json" args) "{\"title\":\"Col PR\",\"author\":{\"login\":\"u\"},\"reviews\":[],\"comments\":[]}")
                      (t "")))))
          (let* ((ctx1 (agent-shell-workflow-library--pr-review-pre-op
                        (list :args (list :repo "org/app" :pr-number 42 :date "20260927"))))
                 (plan1 (expand-file-name (plist-get ctx1 :pr-plan-file) tmp-dir)))
            (with-temp-file plan1 (insert "review plan 1"))
            (let* ((ctx2 (agent-shell-workflow-library--pr-review-pre-op
                          (list :args (list :repo "org/app" :pr-number 42 :date "20260927"))))
                   (plan2 (expand-file-name (plist-get ctx2 :pr-plan-file) tmp-dir)))
              (should-not (equal (plist-get ctx1 :pr-dir) (plist-get ctx2 :pr-dir)))
              (should (string-match-p "-1$" (plist-get ctx1 :pr-dir)))
              (should (string-match-p "-2$" (plist-get ctx2 :pr-dir)))
              (with-temp-buffer
                (insert-file-contents plan1)
                (should (equal (buffer-string) "review plan 1")))
              (should-not (file-exists-p plan2)))))
      (delete-directory tmp-dir t))))

(ert-deftest agent-shell-workflow/library-coverage-pre-op-populates-ctx ()
  "expand-coverage's pre-op diffs :file against HEAD into ctx."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
             (lambda (&rest args) (mapconcat #'identity args " "))))
    (let ((ctx (agent-shell-workflow-library--coverage-pre-op
                (list :args (list :file "foo.el")))))
      (should (string-match-p "HEAD -- foo.el" (plist-get ctx :file-diff))))))

(ert-deftest agent-shell-workflow/library-refactor-pre-op-populates-ctx ()
  "refactor-module's pre-op gathers recent git log for :file into ctx."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
             (lambda (&rest args) (mapconcat #'identity args " "))))
    (let ((ctx (agent-shell-workflow-library--refactor-pre-op
                (list :args (list :file "foo.el")))))
      (should (string-match-p "log --oneline -n 5 -- foo.el" (plist-get ctx :recent-history))))))

(ert-deftest agent-shell-workflow/library-git-output-delegates-to-magit ()
  "agent-shell-workflow-library--git-output uses magit-git-output."
  (let (called-with)
    (cl-letf (((symbol-function 'magit-git-output)
               (lambda (&rest args) (setq called-with args) " magit-result \n")))
      (should (equal (agent-shell-workflow-library--git-output "status" "--short") "magit-result"))
      (should (equal called-with '("status" "--short"))))))

(ert-deftest agent-shell-workflow/library-create-commit-pre-op-without-files ()
  "create-commit pre-op gathers status, diff HEAD, and recent log without files arg."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
             (lambda (&rest args) (mapconcat #'identity args " "))))
    (let ((ctx (agent-shell-workflow-library--create-commit-pre-op nil)))
      (should (string-match-p "status --short" (plist-get ctx :git-status)))
      (should (string-match-p "HEAD" (plist-get ctx :git-diff)))
      (should (string-match-p "log --oneline -n 5" (plist-get ctx :recent-log))))))

(ert-deftest agent-shell-workflow/library-create-commit-pre-op-keeps-full-diff ()
  "Synchronous preflight supplies the complete diff for the commit prompt."
  (let ((diff (mapconcat (lambda (n) (format "+line %d" n)) (number-sequence 1 10) "\n")))
    (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
               (lambda (&rest args) (if (equal (car args) "diff") diff "sample"))))
      (should (equal (plist-get (agent-shell-workflow-library--create-commit-pre-op nil)
                                :git-diff)
                     diff)))))

(ert-deftest agent-shell-workflow/library-commit-variants ()
  "Single and series commit workflows use thin MCP directives without pre-op."
  (let* ((single (agent-shell-workflow-get 'create-commit))
         (series (agent-shell-workflow-get 'create-commit-series))
         (single-text (agent-shell-workflow-spec-template single))
         (series-text (agent-shell-workflow-spec-template series)))
    (should-not (agent-shell-workflow-spec-pre-op single))
    (should-not (agent-shell-workflow-spec-pre-op series))
    (should (string-match-p "Create one git commit" single-text))
    (should (string-match-p "logical series of commits" series-text))
    (should (string-match-p "magit_dash_git_context" single-text))
    (should (string-match-p "magit_dash_git_context" series-text))
    (should (string-match-p "untracked" single-text))
    (should (string-match-p "untracked" series-text))
    (should (string-match-p "diff_file" single-text))
    (should (string-match-p "diff_file" series-text))
    (dolist (text (list single-text series-text))
      (should (string-match-p "conventional commit" text))
      (should (string-match-p "Co-authored-by" text)))))

(ert-deftest agent-shell-workflow/library-create-commit-pre-op-errors-when-clean ()
  "create-commit pre-op signals user-error when diff and status are empty."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
             (lambda (&rest _) "")))
    (should-error (agent-shell-workflow-library--create-commit-pre-op nil)
                  :type 'user-error)))

(ert-deftest agent-shell-workflow/library-create-commit-pre-op-allows-untracked ()
  "create-commit pre-op succeeds when diff is empty but untracked files exist."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
             (lambda (&rest args)
               (if (equal (car args) "status") "?? new-file.el\n" ""))))
    (let ((ctx (agent-shell-workflow-library--create-commit-pre-op nil)))
      (should (string-match-p "new-file\\.el" (plist-get ctx :git-status)))
      (should (equal (plist-get ctx :git-diff) "(no diff)")))))

;;; ─────────────────────────────────────────────────────────────
;;; ACR menu

(ert-deftest agent-shell-workflow/select-dispatches-chosen-prompt ()
  "agent-shell-workflow-select dispatches whichever spec the picker returns."
  (asw-test/isolate
   (agent-shell-workflow-define choosable :template "hi")
   (let (dispatched)
     (cl-letf (((symbol-function 'annotated-completing-read)
                (lambda (table &rest _) (cddr (assoc "choosable" table))))
               ((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (id &rest _) (setq dispatched id))))
       (agent-shell-workflow-select)
       (should (eq dispatched 'choosable))))))

(ert-deftest agent-shell-workflow/select-errors-when-registry-empty ()
  "Selecting from an empty registry signals a user-error."
  (asw-test/isolate
   (should-error (agent-shell-workflow-select) :type 'user-error)))

(ert-deftest agent-shell-workflow/select-filters-by-category ()
  "Passing a category to agent-shell-workflow-select narrows the candidates."
  (asw-test/isolate
   (agent-shell-workflow-define in-cat :category "CI/CD" :template "hi")
   (agent-shell-workflow-define other-cat :category "Testing" :template "hi")
   (should (= 1 (length (agent-shell-workflow--candidates "CI/CD"))))))

(ert-deftest agent-shell-workflow/select-is-interactive ()
  (should (commandp 'agent-shell-workflow-select)))

(ert-deftest agent-shell-workflow/create-shell-binds-default-directory ()
  "agent-shell-workflow--create-shell calls agent-shell-new-shell with default-directory set."
  (let ((seen-dir nil))
    (cl-letf (((symbol-function 'agent-shell-new-shell)
               (lambda () (setq seen-dir default-directory) 'new-shell-buffer)))
      (let ((res (agent-shell-workflow--create-shell "/tmp/test-dir/")))
        (should (eq res 'new-shell-buffer))
        (should (equal seen-dir "/tmp/test-dir/"))))))

(ert-deftest agent-shell-workflow/session-buffer-session-new ()
  "agent-shell-workflow--session-buffer creates new shell buffer for :session-new."
  (cl-letf (((symbol-function 'agent-shell-workflow--create-shell)
             (lambda (&optional _dir) 'created-shell)))
    (should (eq (agent-shell-workflow--session-buffer :session-new) 'created-shell))))

(ert-deftest agent-shell-workflow/session-buffer-session-reuse-fallback ()
  "agent-shell-workflow--session-buffer prompts to create shell when no project buffers exist."
  (let (prompt-seen)
    (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
               (lambda (_dir) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (prompt) (setq prompt-seen prompt) t))
              ((symbol-function 'agent-shell-workflow--create-shell)
               (lambda (&optional _dir) 'fallback-shell)))
      (should (eq (agent-shell-workflow--session-buffer :session-reuse) 'fallback-shell))
      (should (string-match-p "No agent-shell open" prompt-seen)))))

(ert-deftest agent-shell-workflow/session-buffer-session-reuse-fallback-declined ()
  "agent-shell-workflow--session-buffer aborts when user declines creating shell."
  (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
             (lambda (_dir) nil))
            ((symbol-function 'y-or-n-p)
             (lambda (_prompt) nil)))
    (should-error (agent-shell-workflow--session-buffer :session-reuse)
                  :type 'user-error)))

(ert-deftest agent-shell-workflow/session-buffer-session-reuse-declined ()
  "agent-shell-workflow--session-buffer creates shell when user declines reuse but accepts creating new."
  (let ((buf (generate-new-buffer "asp-reuse-declined"))
        (call-count 0))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
                   (lambda (_dir) (list buf)))
                  ((symbol-function 'y-or-n-p)
                   (lambda (_prompt)
                     (cl-incf call-count)
                     (if (= call-count 1) nil t)))
                  ((symbol-function 'agent-shell-workflow--create-shell)
                   (lambda (&optional _dir) 'declined-shell)))
          (should (eq (agent-shell-workflow--session-buffer :session-reuse) 'declined-shell)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/session-buffer-session-reuse-declined-both ()
  "agent-shell-workflow--session-buffer aborts when user declines reuse and declines creating new."
  (let ((buf (generate-new-buffer "asp-reuse-declined-both")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
                   (lambda (_dir) (list buf)))
                  ((symbol-function 'y-or-n-p) (lambda (_prompt) nil)))
          (should-error (agent-shell-workflow--session-buffer :session-reuse)
                        :type 'user-error))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/session-buffer-session-reuse-multiple-prompts ()
  "agent-shell-workflow--session-buffer prompts with completing-read when multiple buffers exist."
  (let ((b1 (generate-new-buffer "asp-reuse-b1"))
        (b2 (generate-new-buffer "asp-reuse-b2"))
        picked)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
                   (lambda (_dir) (list b1 b2)))
                  ((symbol-function 'y-or-n-p) (lambda (_prompt) t))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _) (setq picked (buffer-name b1)) (buffer-name b1))))
          (let ((res (agent-shell-workflow--session-buffer :session-reuse)))
            (should (eq res b1))
            (should (equal picked (buffer-name b1)))))
      (kill-buffer b1)
      (kill-buffer b2))))


(ert-deftest agent-shell-workflow/dispatch-target-functions-hook ()
  "agent-shell-workflow-dispatch-target-functions intercepts custom targets."
  (asw-test/isolate
   (agent-shell-workflow-define custom-tgt
     :args ((val :prompt "Val: "))
     :template "Custom {{args.val}}"
     :target :custom-worker)
   (let (hook-args)
     (let ((agent-shell-workflow-dispatch-target-functions
            (list (lambda (spec ctx target submit)
                    (when (eq target :custom-worker)
                      (setq hook-args (list spec ctx target submit))
                      t)))))
       (agent-shell-workflow-dispatch 'custom-tgt :args (list :val "123"))
       (should hook-args)
       (should (eq (nth 2 hook-args) :custom-worker))
       (should (equal (plist-get (nth 1 hook-args) :rendered) "Custom 123"))))))

(ert-deftest agent-shell-workflow/dispatch-queue-unregistered-fails ()
  "Dispatching to :queue without a registered handler raises a user-error."
  (asw-test/isolate
   (agent-shell-workflow-define queue-unreg
     :template "Queue this"
     :target :queue)
   (let ((agent-shell-workflow-dispatch-target-functions nil))
     (should-error
      (agent-shell-workflow-dispatch 'queue-unreg)
      :type 'user-error))))

(ert-deftest agent-shell-workflow/library-pipeline-run-pre-op ()
  "pipeline-run-pre-op populates worktree, context-dir, and op-id."
  (let ((ctx (list :args (list :file "test.el" :instruction "Fix bug" :op-id "op-101"))))
    (cl-letf (((symbol-function 'agent-shell-workflow-library--project-root)
               (lambda () "/tmp/mock-repo"))
              ((symbol-function 'sprite-mcp-spawn)
               (lambda (&rest args)
                 (let ((id (plist-get args :name)))
                   (list :id id :worktree (format "/tmp/mock-repo/.wt/%s" id)))))
              ((symbol-function 'sprite-mcp-worktree) (lambda (e) (plist-get e :worktree)))
              ((symbol-function 'sprite-mcp-sprite-id) (lambda (e) (plist-get e :id)))
              ((symbol-function 'sprite-mcp-branch) (lambda (e) (format "branch-%s" (plist-get e :id)))))
      (let ((res (agent-shell-workflow-library--pipeline-run-pre-op ctx)))
        (should (equal (plist-get res :op-id) "op-101"))
        (should (equal (plist-get res :repo-root) "/tmp/mock-repo"))
        (should (equal (plist-get res :worktree-dir) "/tmp/mock-repo/.wt/op-101"))
        (should (equal (plist-get res :context-dir) "/tmp/mock-repo/.wt/op-101"))
        (should (equal (plist-get res :sprite-id) "op-101"))
        (should (equal (plist-get res :branch) "branch-op-101"))))))

(ert-deftest agent-shell-workflow/library-pipeline-run-pre-op-validates-args ()
  "pipeline-run-pre-op signals error when required arguments are missing."
  (should-error (agent-shell-workflow-library--pipeline-run-pre-op (list :args (list :file "foo.el")))
                :type 'user-error)
  (should-error (agent-shell-workflow-library--pipeline-run-pre-op (list :args (list :instruction "do it")))
                :type 'user-error))

(ert-deftest agent-shell-workflow/library-pipeline-run-post-op-chains ()
  "pipeline-run-post-op captures git diff and chains to executor-pipeline-verify."
  (let ((ctx (list :op-id "op-101"
                   :repo-root "/tmp/mock-repo"
                   :worktree-dir "/tmp/mock-wt"
                   :sprite-id "sp-101"
                   :branch "branch-op-101"
                   :args (list :file "test.el" :instruction "Fix bug"))))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t))
              ((symbol-function 'agent-shell-workflow-library--git-output)
               (lambda (&rest args)
                 (if (member "HEAD" args)
                     "+ (fixed bug)"
                   ""))))
      (let ((res (agent-shell-workflow-library--pipeline-run-post-op nil ctx nil)))
        (should (consp res))
        (should (eq (car res) :chain))
        (should (eq (cadr res) 'executor-pipeline-verify))
        (let ((chain-args (caddr res)))
          (should (equal (plist-get chain-args :op-id) "op-101"))
          (should (equal (plist-get chain-args :file) "test.el"))
          (should (equal (plist-get chain-args :instruction) "Fix bug"))
          (should (equal (plist-get chain-args :diff) "+ (fixed bug)"))
          (should (equal (plist-get chain-args :worktree-dir) "/tmp/mock-wt"))
          (should (equal (plist-get chain-args :sprite-id) "sp-101"))
          (should (equal (plist-get chain-args :branch) "branch-op-101")))))))

(ert-deftest agent-shell-workflow/library-pipeline-verify-pre-op-empty-diff ()
  "pipeline-verify-pre-op rejects immediately when diff is empty."
  (let* ((ctx (list :args (list :file "test.el" :instruction "Fix" :diff "   ")))
         called-ctx)
    (agent-shell-workflow-library--pipeline-verify-pre-op
     ctx
     (lambda (updated) (setq called-ctx updated)))
    (should called-ctx)
    (let ((res (plist-get called-ctx :verify-result)))
      (should (null (plist-get res :accepted)))
      (should (= (plist-get res :confidence) 1.0))
      (should (equal (plist-get res :issues) '("Empty diff: instruction was not applied"))))))

(ert-deftest agent-shell-workflow/library-pipeline-verify-pre-op-gptel ()
  "pipeline-verify-pre-op calls gptel-request with schema and parses JSON response."
  (let* ((ctx (list :args (list :file "test.el" :instruction "Fix" :diff "+ fix")))
         gptel-called-prompt
         gptel-called-schema
         called-ctx)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (prompt &rest plist)
                 (setq gptel-called-prompt prompt)
                 (setq gptel-called-schema (plist-get plist :schema))
                 (let ((cb (plist-get plist :callback)))
                   (funcall cb "{\"accepted\": true, \"confidence\": 0.95, \"summary\": \"Correct fix\", \"issues\": []}" nil)))))
      (agent-shell-workflow-library--pipeline-verify-pre-op
       ctx
       (lambda (updated) (setq called-ctx updated)))
      (should called-ctx)
      (should (string-match-p "test.el" gptel-called-prompt))
      (should gptel-called-schema)
      (let ((res (plist-get called-ctx :verify-result)))
        (should (eq (plist-get res :accepted) t))
        (should (= (plist-get res :confidence) 0.95))
        (should (equal (plist-get res :summary) "Correct fix"))
        (should (null (plist-get res :issues)))))))

(ert-deftest agent-shell-workflow/library-pipeline-verify-post-op-accepted ()
  "pipeline-verify-post-op cleans up worktree when verified with high confidence."
  (let* ((ctx (list :verify-result (list :accepted t :confidence 0.95 :summary "Great")
                    :args (list :op-id "op-101" :sprite-id "sp-101")))
         killed-id
         killed-cleanup)
    (cl-letf (((symbol-function 'sprite-mcp-kill)
               (lambda (id &rest plist)
                 (setq killed-id id)
                 (setq killed-cleanup (plist-get plist :cleanup-worktree)))))
      (let ((res (agent-shell-workflow-library--pipeline-verify-post-op nil ctx nil)))
        (should (eq res :done))
        (should (equal killed-id "sp-101"))
        (should (eq killed-cleanup t))))))

(ert-deftest agent-shell-workflow/library-pipeline-verify-post-op-escalates-to-hitl ()
  "pipeline-verify-post-op creates hitl question when rejected or low confidence."
  (let* ((ctx (list :verify-result (list :accepted nil :confidence 0.9 :summary "Broke tests" :issues '("Syntax err"))
                    :args (list :op-id "op-101" :file "test.el" :diff "+ broken"
                                :worktree-dir "/tmp/wt" :sprite-id "sp-101")))
         hitl-called-args)
    (cl-letf (((symbol-function 'hitl-ask)
               (lambda (&rest plist)
                 (setq hitl-called-args plist)
                 t)))
      (let ((res (agent-shell-workflow-library--pipeline-verify-post-op nil ctx nil)))
        (should (eq res :done))
        (should hitl-called-args)
        (should (equal (plist-get hitl-called-args :id) "verify-op-101"))
        (should (string-match-p "Broke tests" (plist-get hitl-called-args :prompt)))
        (should (equal (plist-get hitl-called-args :options)
                       '("Accept and Merge" "Reject and Discard" "Keep Worktree")))))))

(ert-deftest agent-shell-workflow/benchmark-cascade-scenarios ()
  "Benchmark 5 representative edit scenarios through the executor/verifier cascade."
  (let* ((cases
          (list
           (list :id "case-1-clean" :diff "+ (defun foo () t)" :accepted t :conf 0.98 :exp-hitl nil :exp-clean t)
           (list :id "case-2-syntax-err" :diff "+ (defun foo (x (unclosed)" :accepted nil :conf 0.95 :exp-hitl t :exp-clean nil)
           (list :id "case-3-ambiguous" :diff "+ (setq timeout (if flag 10 20))" :accepted t :conf 0.70 :exp-hitl t :exp-clean nil)
           (list :id "case-4-empty" :diff "" :accepted nil :conf 1.0 :exp-hitl t :exp-clean nil)
           (list :id "case-5-breaking" :diff "- (f a b)\n+ (f a b c)" :accepted nil :conf 0.92 :exp-hitl t :exp-clean nil))))
    (dolist (c cases)
      (let ((hitl-called nil)
            (cleaned nil))
        (cl-letf (((symbol-function 'gptel-request)
                   (lambda (_prompt &rest plist)
                     (let ((cb (plist-get plist :callback)))
                       (funcall cb (format "{\"accepted\": %s, \"confidence\": %s, \"summary\": \"eval\", \"issues\": []}"
                                           (if (plist-get c :accepted) "true" "false")
                                           (plist-get c :conf))
                                nil))))
                  ((symbol-function 'hitl-ask)
                   (lambda (&rest _) (setq hitl-called t) t))
                  ((symbol-function 'sprite-mcp-kill)
                   (lambda (_id &rest plist)
                     (when (plist-get plist :cleanup-worktree)
                       (setq cleaned t)))))
          (let ((ctx (list :args (list :op-id (plist-get c :id) :file "test.el"
                                       :diff (plist-get c :diff) :sprite-id "sp-1")))
                verify-ctx)
            (agent-shell-workflow-library--pipeline-verify-pre-op
             ctx (lambda (up) (setq verify-ctx up)))
            (agent-shell-workflow-library--pipeline-verify-post-op nil verify-ctx nil)
            (should (eq hitl-called (plist-get c :exp-hitl)))
            (should (eq cleaned (plist-get c :exp-clean)))))))))


;;; ─────────────────────────────────────────────────────────────
;;; Additional Coverage: Core Stringification, Directory, and Post Results

(ert-deftest agent-shell-workflow/stringify-handles-various-types ()
  "agent-shell-workflow--stringify formats strings, symbols, nil, numbers, and lists."
  (should (equal (agent-shell-workflow--stringify "plain string") "plain string"))
  (should (equal (agent-shell-workflow--stringify nil) ""))
  (should (equal (agent-shell-workflow--stringify 'foo-symbol) "foo-symbol"))
  (should (equal (agent-shell-workflow--stringify 42) "42"))
  (should (equal (agent-shell-workflow--stringify 3.14) "3.14"))
  (should (equal (agent-shell-workflow--stringify '(a b c)) "(a b c)")))

(ert-deftest agent-shell-workflow/canonicalize-dir-handles-inputs ()
  "agent-shell-workflow--canonicalize-dir normalizes nil, relative, and absolute paths."
  (let ((default-directory "/tmp/default-dir/"))
    (should (equal (agent-shell-workflow--canonicalize-dir nil) "/tmp/default-dir/"))
    (should (equal (agent-shell-workflow--canonicalize-dir "/tmp/some-path") "/tmp/some-path/"))
    (should (equal (agent-shell-workflow--canonicalize-dir "/tmp/some-path/") "/tmp/some-path/"))))

(ert-deftest agent-shell-workflow/insert-renders-template ()
  "agent-shell-workflow--insert renders the template and passes arguments to agent-shell-insert."
  (asw-test/isolate
   (let* ((spec (agent-shell-workflow-register :id 'test-ins :template "Hello {{name}}!"))
          (ctx (list :name "World"))
          inserted-args)
     (cl-letf (((symbol-function 'agent-shell-insert)
                (lambda (&rest keys)
                  (setq inserted-args keys)
                  '((:end . 100)))))
       (let ((res (agent-shell-workflow--insert spec ctx 'mock-buf t)))
         (should (equal (plist-get inserted-args :text) "Hello World!"))
         (should (eq (plist-get inserted-args :shell-buffer) 'mock-buf))
         (should (eq (plist-get inserted-args :submit) t))
         (should (equal res '((:end . 100)))))))))

(ert-deftest agent-shell-workflow/apply-post-result-restart-and-unrecognized ()
  "agent-shell-workflow--apply-post-result handles :restart and unrecognized flags."
  (let (interrupt-called
        (buf (generate-new-buffer "asw-restart-test")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-interrupt)
                   (lambda () (setq interrupt-called t))))
          (agent-shell-workflow--apply-post-result :restart buf)
          (should interrupt-called)
          ;; Unrecognized flag should be a safe no-op
          (should-not (agent-shell-workflow--apply-post-result :unknown-flag buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/apply-post-result-drop-context-fallback ()
  "agent-shell-workflow--apply-post-result falls back to agent-shell-clear when queue clear is not fboundp."
  (let (clear-called
        (buf (generate-new-buffer "asw-clear-test"))
        (orig-fboundp (symbol-function 'fboundp)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-clear)
                   (lambda (b) (setq clear-called b)))
                  ((symbol-function 'fboundp)
                   (lambda (sym)
                     (if (eq sym 'agent-shell-queue-enqueue-clear)
                         nil
                       (funcall orig-fboundp sym)))))
          (agent-shell-workflow--apply-post-result :drop-context buf)
          (should (eq clear-called buf)))
      (kill-buffer buf))))

;;; ─────────────────────────────────────────────────────────────
;;; Additional Coverage: Queue Target Handler and Setup

(ert-deftest agent-shell-workflow/queue-target-handler-returns-nil-for-other-targets ()
  "agent-shell-workflow--queue-target-handler ignores non-:queue targets."
  (asw-test/isolate
   (let ((spec (agent-shell-workflow-register :id 'q-test :template "hi")))
     (should-not (agent-shell-workflow--queue-target-handler spec nil :session-reuse nil))
     (should-not (agent-shell-workflow--queue-target-handler spec nil :session-new nil)))))

(ert-deftest agent-shell-workflow/queue-target-handler-errors-when-queue-unavailable ()
  "agent-shell-workflow--queue-target-handler raises user-error when queue is not loaded."
  (asw-test/isolate
   (let ((spec (agent-shell-workflow-register :id 'q-test :template "hi"))
         (orig-fboundp (symbol-function 'fboundp)))
     (cl-letf (((symbol-function 'fboundp)
                (lambda (sym) (if (eq sym 'agent-shell-queue--enqueue-args) nil (funcall orig-fboundp sym)))))
       (should-error (agent-shell-workflow--queue-target-handler spec nil :queue nil)
                     :type 'user-error)))))

(ert-deftest agent-shell-workflow/setup-queue-integration-adds-hook ()
  "agent-shell-workflow--setup-queue-integration registers target hook and queue item type."
  (let ((agent-shell-workflow-dispatch-target-functions nil)
        type-registered-args)
    (cl-letf (((symbol-function 'agent-shell-queue-register-item-type)
               (lambda (&rest args) (setq type-registered-args args))))
      (agent-shell-workflow--setup-queue-integration)
      (should (memq #'agent-shell-workflow--queue-target-handler
                    agent-shell-workflow-dispatch-target-functions))
      (should type-registered-args)
      (should (eq (plist-get type-registered-args :kind) 'workflow)))))

(ert-deftest agent-shell-workflow/on-queue-loaded-registers-and-unhooks ()
  "agent-shell-workflow--on-queue-loaded runs setup and unhooks after-load-functions."
  (let (setup-called)
    (cl-letf (((symbol-function 'agent-shell-workflow--setup-queue-integration)
               (lambda () (setq setup-called t)))
              ((symbol-function 'agent-shell-queue-register-item-type)
               #'ignore))
      (add-hook 'after-load-functions #'agent-shell-workflow--on-queue-loaded)
      (unwind-protect
          (progn
            (agent-shell-workflow--on-queue-loaded "/path/to/other.el")
            (should-not setup-called)
            (should (memq #'agent-shell-workflow--on-queue-loaded after-load-functions))
            (agent-shell-workflow--on-queue-loaded "/path/to/agent-shell-queue.el")
            (should setup-called)
            (should-not (memq #'agent-shell-workflow--on-queue-loaded after-load-functions)))
        (remove-hook 'after-load-functions #'agent-shell-workflow--on-queue-loaded)))))

;;; ─────────────────────────────────────────────────────────────
;;; Additional Coverage: Library ISO Timestamps and Formatting

(ert-deftest agent-shell-workflow/library-iso-to-seconds-test ()
  "agent-shell-workflow-library--iso-to-seconds parses ISO timestamps and handles nil/empty."
  (should (null (agent-shell-workflow-library--iso-to-seconds nil)))
  (should (null (agent-shell-workflow-library--iso-to-seconds "")))
  (should (null (agent-shell-workflow-library--iso-to-seconds "not-a-date")))
  (let ((sec (agent-shell-workflow-library--iso-to-seconds "2026-10-04T12:00:00Z")))
    (should (numberp sec))
    (should (> sec 0))))

(ert-deftest agent-shell-workflow/library-format-duration-test ()
  "agent-shell-workflow-library--format-duration formats seconds, minutes, and hours."
  (should (equal (agent-shell-workflow-library--format-duration nil nil) "n/a"))
  (should (equal (agent-shell-workflow-library--format-duration "invalid" "invalid") "n/a"))
  (let ((start "2026-10-04T12:00:00Z")
        (end-sec "2026-10-04T12:00:45Z")
        (end-min "2026-10-04T12:05:30Z")
        (end-hr "2026-10-04T14:15:00Z"))
    (should (equal (agent-shell-workflow-library--format-duration start end-sec) "45s"))
    (should (equal (agent-shell-workflow-library--format-duration start end-min) "5m 30s"))
    (should (equal (agent-shell-workflow-library--format-duration start end-hr) "2h 15m"))))

(ert-deftest agent-shell-workflow/library-format-time-ago-test ()
  "agent-shell-workflow-library--format-time-ago formats elapsed relative time."
  (should (equal (agent-shell-workflow-library--format-time-ago nil) "n/a"))
  (should (equal (agent-shell-workflow-library--format-time-ago "invalid") "n/a"))
  (let* ((real-float-time (symbol-function 'float-time))
         (now (funcall real-float-time))
         (fmt (lambda (ts) (format-time-string "%Y-%m-%dT%T%z" ts))))
    (cl-letf (((symbol-function 'float-time)
               (lambda (&optional specified-time)
                 (if specified-time
                     (funcall real-float-time specified-time)
                   now))))
      ;; 30 seconds ago
      (should (equal (agent-shell-workflow-library--format-time-ago (funcall fmt (- now 30))) "just now"))
      ;; 10 minutes ago
      (should (equal (agent-shell-workflow-library--format-time-ago (funcall fmt (- now 600))) "10m ago"))
      ;; 3 hours ago
      (should (equal (agent-shell-workflow-library--format-time-ago (funcall fmt (- now 10800))) "3h ago"))
      ;; 2 days ago
      (should (equal (agent-shell-workflow-library--format-time-ago (funcall fmt (- now 172800))) "2d ago")))))

;;; ─────────────────────────────────────────────────────────────
;;; Additional Coverage: Library Repo Slug Resolution and File Writing

(ert-deftest agent-shell-workflow/library-owner-repo-from-url-test ()
  "Tests parsing owner/repo slugs from various git remote URL formats."
  (should (equal "owner/repo" (agent-shell-workflow-library--owner-repo-from-url "git@github.com:owner/repo.git")))
  (should (equal "owner/repo" (agent-shell-workflow-library--owner-repo-from-url "https://github.com/owner/repo.git")))
  (should (equal "owner/repo" (agent-shell-workflow-library--owner-repo-from-url "https://github.com/owner/repo")))
  (should (equal "owner/repo" (agent-shell-workflow-library--owner-repo-from-url "owner/repo"))))

(ert-deftest agent-shell-workflow/library-resolve-repo-slug-prefers-origin-remote ()
  "Local git remote origin URL takes precedence over gh repo view."
  (cl-letf (((symbol-function 'magit-get)
             (lambda (&rest args)
               (cond ((equal args '("remote" "origin" "url"))
                      "git@github.com:myfork/myproject.git")
                     (t nil))))
            ((symbol-function 'shell-command-to-string)
             (lambda (_) "upstream/myproject\n")))
    (should (equal (agent-shell-workflow-library--resolve-repo-slug) "myfork/myproject"))))

(ert-deftest agent-shell-workflow/library-resolve-repo-slug-test ()
  "agent-shell-workflow-library--resolve-repo-slug handles slashed names, gh cli, and magit-dash."
  ;; Slashed name passes through directly
  (should (equal (agent-shell-workflow-library--resolve-repo-slug "owner/repo") "owner/repo"))
  ;; Resolves via gh repo view
  (cl-letf (((symbol-function 'shell-command-to-string)
             (lambda (_) "upstream/cool-project
")))
    (should (equal (agent-shell-workflow-library--resolve-repo-slug "cool-project")
                   "upstream/cool-project")))
  ;; Resolves via magit-dash-gh--repo-info
  (cl-letf (((symbol-function 'shell-command-to-string) (lambda (_) "error: not a repo
"))
            ((symbol-function 'magit-dash-gh--repo-info)
             (lambda () '(:owner "dash-owner" :repo "dash-repo"))))
    (should (equal (agent-shell-workflow-library--resolve-repo-slug "unslashed")
                   "dash-owner/dash-repo")))
  ;; Fallback when all fail
  (cl-letf (((symbol-function 'shell-command-to-string) (lambda (_) ""))
            ((symbol-function 'magit-dash-gh--repo-info) (lambda () nil)))
    (should (equal (agent-shell-workflow-library--resolve-repo-slug "fallback-name")
                   "fallback-name"))))

(ert-deftest agent-shell-workflow/library-write-file-creates-parents ()
  "agent-shell-workflow-library--write-file creates directories and writes content."
  (let* ((temp-dir (make-temp-file "asw-write-test" t))
         (target-file (expand-file-name "nested/sub/artifact.txt" temp-dir)))
    (unwind-protect
        (progn
          (agent-shell-workflow-library--write-file target-file "test file content")
          (should (file-exists-p target-file))
          (with-temp-buffer
            (insert-file-contents target-file)
            (should (equal (buffer-string) "test file content")))
          ;; Also handles nil content
          (agent-shell-workflow-library--write-file target-file nil)
          (with-temp-buffer
            (insert-file-contents target-file)
            (should (equal (buffer-string) ""))))
      (delete-directory temp-dir t))))

;;; ─────────────────────────────────────────────────────────────
;;; Additional Coverage: PR Comments Formatting

(ert-deftest agent-shell-workflow/library-format-pr-comments-markdown-test ()
  "agent-shell-workflow-library--format-pr-comments-markdown formats structured PR data."
  (let* ((view-obj (let ((h (make-hash-table :test #'equal)))
                     (puthash "title" "Fix edge case in auth" h)
                     (puthash "url" "https://github.com/foo/bar/pull/42" h)
                     (puthash "author" (let ((a (make-hash-table :test #'equal)))
                                         (puthash "login" "octocat" a)
                                         a)
                              h)
                     (puthash "reviews"
                              (vector
                               (let ((r (make-hash-table :test #'equal)))
                                 (puthash "author" (let ((u (make-hash-table :test #'equal)))
                                                     (puthash "login" "reviewer1" u)
                                                     u)
                                          r)
                                 (puthash "state" "APPROVED" r)
                                 (puthash "body" "Looks good to me!" r)
                                 r)
                               (let ((r (make-hash-table :test #'equal)))
                                 (puthash "author" (let ((u (make-hash-table :test #'equal)))
                                                     (puthash "login" "github-actions" u)
                                                     u)
                                          r)
                                 (puthash "state" "COMMENTED" r)
                                 (puthash "body" "Bot comment" r)
                                 r))
                              h)
                     (puthash "comments"
                              (vector
                               (let ((c (make-hash-table :test #'equal)))
                                 (puthash "author" (let ((u (make-hash-table :test #'equal)))
                                                     (puthash "login" "commenter1" u)
                                                     u)
                                          c)
                                 (puthash "body" "Great catch." c)
                                 c))
                              h)
                     h))
         (inline-comments
          (vector
           (let ((c (make-hash-table :test #'equal)))
             (puthash "path" "auth.el" c)
             (puthash "line" 15 c)
             (puthash "user" (let ((u (make-hash-table :test #'equal)))
                               (puthash "login" "inline-reviewer" u)
                               u)
                      c)
             (puthash "body" "Consider checking nil here." c)
             c)))
         (output (agent-shell-workflow-library--format-pr-comments-markdown
                  "foo/bar" "42" view-obj inline-comments nil)))
    (should (string-match-p "# PR #42 Comments: Fix edge case in auth" output))
    (should (string-match-p "foo/bar" output))
    (should (string-match-p "@octocat" output))
    (should (string-match-p "Review by @reviewer1" output))
    (should (string-match-p "Looks good to me!" output))
    ;; Bot comment should be filtered out
    (should-not (string-match-p "Review by @github-actions" output))
    (should (string-match-p "Comment by @commenter1" output))
    (should (string-match-p "Great catch." output))
    (should (string-match-p "auth.el:15" output))
    (should (string-match-p "inline-reviewer" output))))

;;; ─────────────────────────────────────────────────────────────
;;; Additional Coverage: Pipeline HITL Callbacks and Fallbacks

(ert-deftest agent-shell-workflow/library-pipeline-run-post-op-diff-head-1-fallback ()
  "pipeline-run-post-op falls back to git diff HEAD~1 when diff HEAD is empty."
  (let ((ctx (list :op-id "op-fallback"
                   :repo-root "/tmp/mock-repo"
                   :worktree-dir "/tmp/mock-wt"
                   :sprite-id "sp-fallback"
                   :branch "branch-fallback"
                   :args (list :file "test.el" :instruction "Fix commit"))))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t))
              ((symbol-function 'agent-shell-workflow-library--git-output)
               (lambda (&rest args)
                 (cond
                  ((member "HEAD" args) "   ")
                  ((member "HEAD~1" args) "+ (committed fix)")
                  (t "")))))
      (let ((res (agent-shell-workflow-library--pipeline-run-post-op nil ctx nil)))
        (should (eq (car res) :chain))
        (let ((chain-args (caddr res)))
          (should (equal (plist-get chain-args :diff) "+ (committed fix)")))))))

(ert-deftest agent-shell-workflow/library-pipeline-verify-post-op-hitl-callbacks ()
  "pipeline-verify-post-op HITL interactive choices execute expected cleanup."
  (let* ((ctx (list :verify-result (list :accepted nil :confidence 0.5 :summary "Ambiguous" :issues '("Warn"))
                    :args (list :op-id "op-hitl" :file "test.el" :diff "+ edit"
                                :worktree-dir "/tmp/wt" :sprite-id "sp-hitl")))
         captured-callback
         killed-id
         killed-cleanup)
    (cl-letf (((symbol-function 'hitl-ask)
               (lambda (&rest plist)
                 (setq captured-callback (plist-get plist :callback))
                 t))
              ((symbol-function 'sprite-mcp-kill)
               (lambda (id &rest plist)
                 (setq killed-id id)
                 (setq killed-cleanup (plist-get plist :cleanup-worktree)))))
      (agent-shell-workflow-library--pipeline-verify-post-op nil ctx nil)
      (should captured-callback)

      ;; Choice 1: "Accept and Merge" -> cleanup-worktree nil
      (setq killed-id nil killed-cleanup nil)
      (funcall captured-callback "Accept and Merge" nil)
      (should (equal killed-id "sp-hitl"))
      (should (null killed-cleanup))

      ;; Choice 2: "Reject and Discard" -> cleanup-worktree t
      (setq killed-id nil killed-cleanup nil)
      (funcall captured-callback "Reject and Discard" nil)
      (should (equal killed-id "sp-hitl"))
      (should (eq killed-cleanup t))

      ;; Choice 3: "Keep Worktree" -> sprite-mcp-kill not called
      (setq killed-id nil killed-cleanup nil)
      (funcall captured-callback "Keep Worktree" nil)
      (should-not killed-id))))

(ert-deftest agent-shell-workflow/library-pipeline-verify-pre-op-gptel-unavailable-fallback ()
  "pipeline-verify-pre-op falls back gracefully when gptel-request is not fboundp."
  (let* ((ctx (list :args (list :file "test.el" :instruction "Fix" :diff "+ fix")))
         called-ctx
         (orig-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (sym) (if (eq sym 'gptel-request) nil (funcall orig-fboundp sym)))))
      (agent-shell-workflow-library--pipeline-verify-pre-op
       ctx
       (lambda (updated) (setq called-ctx updated)))
      (should called-ctx)
      (let ((res (plist-get called-ctx :verify-result)))
        (should (eq (plist-get res :accepted) t))
        (should (= (plist-get res :confidence) 0.5))
        (should (string-match-p "gptel is not loaded" (plist-get res :summary)))))))

;;; ─────────────────────────────────────────────────────────────
;;; Additional Coverage: Menu Candidates and Selection

(ert-deftest agent-shell-workflow/candidates-filters-by-category ()
  "agent-shell-workflow--candidates filters specs by category or returns all."
  (asw-test/isolate
   (agent-shell-workflow-define c-cat1 :template "a" :category "Alpha")
   (agent-shell-workflow-define c-cat2 :template "b" :category "Beta")
   (agent-shell-workflow-define c-cat3 :template "c" :category "Alpha")
   ;; Without filter
   (let ((all (agent-shell-workflow--candidates)))
     (should (seq-find (lambda (s) (eq (agent-shell-workflow-spec-id s) 'c-cat1)) all))
     (should (seq-find (lambda (s) (eq (agent-shell-workflow-spec-id s) 'c-cat2)) all))
     (should (seq-find (lambda (s) (eq (agent-shell-workflow-spec-id s) 'c-cat3)) all)))
   ;; With filter
   (let ((alpha (agent-shell-workflow--candidates "Alpha")))
     (should (= (length alpha) 2))
     (should (seq-every-p (lambda (s) (equal (agent-shell-workflow-spec-category s) "Alpha")) alpha)))))

;;; ─────────────────────────────────────────────────────────
;;; Context clearing, Async execution, and Eager Session Resolution

(ert-deftest agent-shell-workflow/clear-command-resolution-omp ()
  "_clear-command-for-buffer resolves /shake for omp buffers."
  (let ((buf (generate-new-buffer "*omp*")))
    (unwind-protect
        (should (equal (agent-shell-workflow--clear-command-for-buffer buf) "/shake"))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/clear-command-resolution-default ()
  "_clear-command-for-buffer resolves /clear by default."
  (let ((buf (generate-new-buffer "*agent-shell*")))
    (unwind-protect
        (should (equal (agent-shell-workflow--clear-command-for-buffer buf) "/clear"))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/clear-command-resolution-custom ()
  "_clear-command-for-buffer respects agent-shell-workflow-clear-commands."
  (let ((agent-shell-workflow-clear-commands (quote ((omp . "/shake") (t . "/wipe"))))
        (buf (generate-new-buffer "*generic-agent*")))
    (unwind-protect
        (should (equal (agent-shell-workflow--clear-command-for-buffer buf) "/wipe"))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/maybe-clear-reused-buffer-confirmed ()
  "_maybe-clear-reused-buffer inserts clear command when user confirms."
  (let ((buf (generate-new-buffer "*test-clear*"))
        inserted-text
        inserted-submit)
    (unwind-protect
        (cl-letf (((symbol-function (quote y-or-n-p)) (lambda (&rest _) t))
                  ((symbol-function (quote agent-shell-insert))
                   (lambda (&rest args)
                     (setq inserted-text (plist-get args :text))
                     (setq inserted-submit (plist-get args :submit)))))
          (let ((res (agent-shell-workflow--maybe-clear-reused-buffer buf)))
            (should (eq res t))
            (should (equal inserted-text "/clear"))
            (should (eq inserted-submit t))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/maybe-clear-reused-buffer-declined ()
  "_maybe-clear-reused-buffer does nothing when user declines."
  (let ((buf (generate-new-buffer "*test-clear-declined*"))
        insert-called)
    (unwind-protect
        (cl-letf (((symbol-function (quote y-or-n-p)) (lambda (&rest _) nil))
                  ((symbol-function (quote agent-shell-insert))
                   (lambda (&rest _) (setq insert-called t))))
          (let ((res (agent-shell-workflow--maybe-clear-reused-buffer buf)))
            (should-not res)
            (should-not insert-called)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/clear-command-resolution-none ()
  "_clear-command-for-buffer returns nil when no clear command is configured."
  (let ((agent-shell-workflow-clear-commands '((omp . "/shake")))
        (buf (generate-new-buffer "*generic-agent*")))
    (unwind-protect
        (should-not (agent-shell-workflow--clear-command-for-buffer buf))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/clear-command-resolution-explicit-nil ()
  "_clear-command-for-buffer returns nil when shell type is explicitly mapped to nil."
  (let ((agent-shell-workflow-clear-commands '((omp . nil) (t . "/clear")))
        (buf (generate-new-buffer "*omp*")))
    (unwind-protect
        (should-not (agent-shell-workflow--clear-command-for-buffer buf))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/maybe-clear-reused-buffer-respects-spec-clear-nil ()
  "_maybe-clear-reused-buffer does nothing without prompting when spec clear is nil."
  (let ((buf (generate-new-buffer "*test-clear-spec-nil*"))
        (spec (agent-shell-workflow-spec--make :id 'no-clear :template "hi" :clear nil))
        prompted
        insert-called)
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (setq prompted t) t))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest _) (setq insert-called t))))
          (let ((res (agent-shell-workflow--maybe-clear-reused-buffer buf spec)))
            (should-not res)
            (should-not prompted)
            (should-not insert-called)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/maybe-clear-reused-buffer-respects-spec-clear-t ()
  "_maybe-clear-reused-buffer clears immediately without prompt when spec clear is t."
  (let ((buf (generate-new-buffer "*test-clear-spec-t*"))
        (spec (agent-shell-workflow-spec--make :id 'yes-clear :template "hi" :clear t))
        prompted
        inserted-text
        inserted-submit)
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (setq prompted t) t))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest args)
                     (setq inserted-text (plist-get args :text))
                     (setq inserted-submit (plist-get args :submit)))))
          (let ((res (agent-shell-workflow--maybe-clear-reused-buffer buf spec)))
            (should (eq res t))
            (should-not prompted)
            (should (equal inserted-text "/clear"))
            (should (eq inserted-submit t))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/maybe-clear-reused-buffer-skips-when-no-clear-defined ()
  "_maybe-clear-reused-buffer does nothing when clear is t but no clear command is defined."
  (let ((agent-shell-workflow-clear-commands '((omp . "/shake")))
        (buf (generate-new-buffer "*generic-no-clear*"))
        (spec (agent-shell-workflow-spec--make :id 'yes-clear :template "hi" :clear t))
        prompted
        insert-called)
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (setq prompted t) t))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest _) (setq insert-called t))))
          (let ((res (agent-shell-workflow--maybe-clear-reused-buffer buf spec)))
            (should-not res)
            (should-not prompted)
            (should-not insert-called)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/fix-ci-has-clear-and-create-commit-does-not ()
  "Built-in fix-ci has :clear t while create-commit has :clear nil."
  (should (agent-shell-workflow-spec-clear (agent-shell-workflow-get 'fix-ci)))
  (should-not (agent-shell-workflow-spec-clear (agent-shell-workflow-get 'create-commit))))

(ert-deftest agent-shell-workflow/run-process-async-echo ()
  "_run-process-async completes and invokes callback with stdout."
  (let ((done nil)
        (result nil))
    (agent-shell-workflow--run-process-async
     "sh" (list "-c" "echo async-test-output") nil
     (lambda (out)
       (setq result out)
       (setq done t)))
    (while (not done)
      (accept-process-output nil 0.05))
    (should (equal result "async-test-output"))))

(ert-deftest agent-shell-workflow/run-process-async-uses-pipe ()
  "Background commands do not inherit the interactive PTY default."
  (let ((process-connection-type t)
        (done nil)
        (result nil)
        (deadline (+ (float-time) 5)))
    (agent-shell-workflow--run-process-async
     "sh" (list "-c" "if test -t 1; then echo tty; else echo pipe; fi") nil
     (lambda (out) (setq result out done t)))
    (while (and (not done) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should done)
    (should (equal result "pipe"))))

(ert-deftest agent-shell-workflow/run-git-async-uses-magit ()
  "Collect a real Git result through Magit without blocking on a pager."
  (let* ((repo (make-temp-file "asw-git-test-" t))
         (default-directory (file-name-as-directory repo))
         (process-connection-type t)
         (process-environment (cons "GIT_PAGER=sleep 30" process-environment))
         (magit-start (symbol-function 'magit-start-git))
         (called nil)
         (done nil)
         (result nil)
         (deadline (+ (float-time) 5)))
    (unwind-protect
        (progn
          (should (zerop (call-process "git" nil nil nil "init" "-q")))
          (cl-letf (((symbol-function 'magit-start-git)
		     (lambda (&rest args)
                       (setq called t)
                       (apply magit-start args))))
	    (agent-shell-workflow--run-process-async
	     "git" '("rev-parse" "--show-toplevel") nil
	     (lambda (out) (setq result out done t)))
	    (while (and (not done) (< (float-time) deadline))
              (accept-process-output nil 0.05)))
          (should called)
          (should done)
          (should (equal (file-name-as-directory (file-truename result))
                         (file-name-as-directory (file-truename repo)))))
      (delete-directory repo t))))

(ert-deftest agent-shell-workflow/run-git-async-sentinel-error ()
  "A Magit sentinel error does not escape or suppress the callback."
  (let ((done nil)
        (result nil)
        (deadline (+ (float-time) 5)))
    (cl-letf (((symbol-function 'magit-start-git)
               (lambda (&rest _)
                 (let ((proc (start-process "asw-test-git" nil "sh" "-c" "echo result")))
                   (set-process-sentinel proc (lambda (&rest _) (error "sentinel failure")))
                   proc))))
      (agent-shell-workflow--run-git-async
       nil nil (lambda (out) (setq result out done t)))
      (while (and (not done) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (should done)
    (should (equal result "result"))))

(ert-deftest agent-shell-workflow/gather-async-multi ()
  "_gather-async runs specs and collects alist in key order."
  (let ((done nil)
        (results nil))
    (agent-shell-workflow--gather-async
     (quote ((:first "sh" "-c" "echo 1")
             (:second "sh" "-c" "echo 2")))
     (lambda (res)
       (setq results res)
       (setq done t)))
    (while (not done)
      (accept-process-output nil 0.05))
    (should (equal results (quote ((:first . "1") (:second . "2")))))))

(ert-deftest agent-shell-workflow/eager-session-resolution-order ()
  "Dispatch resolves session-buffer eagerly before pre-op runs."
  (asw-test/isolate
   (let ((order nil)
         (test-buf (generate-new-buffer "*asw-order-shell*")))
     (unwind-protect
         (progn
           (agent-shell-workflow-define eager-order-test
             :template "Order: {{step}}"
             :target :session-reuse
             :pre-op (lambda (ctx callback)
                       (push (cons :pre-op (plist-get ctx :shell-buffer)) order)
                       (funcall callback (plist-put ctx :step "done"))))
           (cl-letf (((symbol-function (quote agent-shell-workflow--project-buffers))
                      (lambda (_dir) (list test-buf)))
                     ((symbol-function (quote y-or-n-p))
                      (lambda (_prompt) (push :prompted order) t))
                     ((symbol-function (quote agent-shell-insert))
                      (lambda (&rest args)
                        (push (cons :insert (plist-get args :text)) order))))
             (agent-shell-workflow-dispatch (quote eager-order-test))
             ;; Verification: reuse prompt occurred, then pre-op ran with shell-buffer in ctx
             (should (member :prompted order))
             (should (equal (alist-get :pre-op order) test-buf))))
       (kill-buffer test-buf)))))

(ert-deftest agent-shell-workflow/dispatch-to-buffer-waits-for-pending-clear ()
  "_dispatch-to-buffer defers insert when pending clear is active."
  (let ((buf (generate-new-buffer "*asw-pending-clear*"))
        (inserted nil)
        (sub-callback nil))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (agent-shell-mode)
            (setq-local agent-shell-workflow--pending-clear t))
          (cl-letf (((symbol-function (quote agent-shell-subscribe-to))
                     (lambda (&rest args)
                       (setq sub-callback (plist-get args :on-event))
                       (quote test-sub)))
                    ((symbol-function (quote agent-shell-unsubscribe))
                     (lambda (&rest _) t))
                    ((symbol-function (quote agent-shell-workflow--insert))
                     (lambda (&rest _) (setq inserted t) (quote ((:end . 10))))))
            (agent-shell-workflow--dispatch-to-buffer
             (agent-shell-workflow-spec--make :template "hi")
             nil buf nil)
            ;; Insertion should be deferred because pending clear is t
            (should-not inserted)
            (should sub-callback)
            ;; Trigger turn-complete callback
            (funcall sub-callback nil)
            ;; Now insertion should have executed and pending flag cleared
            (should inserted)
            (should-not (buffer-local-value (quote agent-shell-workflow--pending-clear) buf))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/library-fix-ci-pre-op-async ()
  "library--fix-ci-pre-op invokes callback with populated ctx when given callback."
  (let ((called nil)
        (ctx (list :args (quote (:repo "foo/bar" :run-id 123)))))
    (cl-letf (((symbol-function (quote agent-shell-workflow--gather-async))
               (lambda (_pairs callback &rest _)
                 (funcall callback
                          (quote ((:ci-summary . "All passed")
                                  (:ci-log . "Log output")
                                  (:ci-jobs . "[]")))))))
      (agent-shell-workflow-library--fix-ci-pre-op
       ctx
       (lambda (updated-ctx)
         (setq called t)
         (should (equal (plist-get updated-ctx :ci-summary) "All passed"))
         (should (equal (plist-get updated-ctx :ci-log) "Log output")))))
    (should called)))

(ert-deftest agent-shell-workflow/library-pr-review-pre-op-async ()
  "library--pr-review-pre-op invokes callback with populated ctx when given callback."
  (let ((called nil)
        (ctx (list :args (quote (:repo "foo/bar" :pr-number 42)))))
    (cl-letf (((symbol-function (quote agent-shell-workflow--gather-async))
               (lambda (_pairs callback &rest _)
                 (funcall callback
                          (quote ((:view . "{\"title\":\"Test PR\"}")
                                  (:api . "[]")
                                  (:raw . "raw comments")))))))
      (agent-shell-workflow-library--pr-review-pre-op
       ctx
       (lambda (updated-ctx)
         (setq called t)
         (should (string-match-p "PR #42" (plist-get updated-ctx :pr-summary))))))
    (should called)))

(ert-deftest agent-shell-workflow/library-coverage-pre-op-async ()
  "library--coverage-pre-op invokes callback with populated ctx when given callback."
  (let ((called nil)
        (ctx (list :args (quote (:file "test.el")))))
    (cl-letf (((symbol-function (quote agent-shell-workflow--run-process-async))
               (lambda (_prog _args _dir callback)
                 (funcall callback "+added line"))))
      (agent-shell-workflow-library--coverage-pre-op
       ctx
       (lambda (updated-ctx)
         (setq called t)
         (should (equal (plist-get updated-ctx :file-diff) "+added line")))))
    (should called)))

(ert-deftest agent-shell-workflow/library-refactor-pre-op-async ()
  "library--refactor-pre-op invokes callback with populated ctx when given callback."
  (let ((called nil)
        (ctx (list :args (quote (:file "test.el")))))
    (cl-letf (((symbol-function (quote agent-shell-workflow--run-process-async))
               (lambda (_prog _args _dir callback)
                 (funcall callback "1234567 commit msg"))))
      (agent-shell-workflow-library--refactor-pre-op
       ctx
       (lambda (updated-ctx)
         (setq called t)
         (should (equal (plist-get updated-ctx :recent-history) "1234567 commit msg")))))
    (should called)))

(ert-deftest agent-shell-workflow/library-create-commit-pre-op-async ()
  "library--create-commit-pre-op invokes callback with populated ctx when given callback."
  (let ((called nil)
        (ctx (list :args (quote (:files "foo.el")))))
    (cl-letf (((symbol-function (quote agent-shell-workflow--gather-async))
               (lambda (_pairs callback &rest _)
                 (funcall callback
                          (quote ((:status . "M foo.el")
                                  (:diff . "+diff")
                                  (:log . "recent log")))))))
      (agent-shell-workflow-library--create-commit-pre-op
       ctx
       (lambda (updated-ctx)
         (setq called t)
         (should (equal (plist-get updated-ctx :git-status) "M foo.el"))
         (should (equal (plist-get updated-ctx :git-diff) "+diff"))
         (should (equal (plist-get updated-ctx :recent-log) "recent log")))))
    (should called)))

;;; ─────────────────────────────────────────────────────────────
;;; Busy Shell Detection, Defcustom, and Queue Dispatch

(ert-deftest agent-shell-workflow/buffer-busy-p-idle ()
  "agent-shell-workflow--buffer-busy-p returns nil for idle or nil buffers."
  (should-not (agent-shell-workflow--buffer-busy-p nil))
  (should-not (agent-shell-workflow--buffer-busy-p 'symbol-not-buffer))
  (let ((buf (generate-new-buffer "asw-test-idle")))
    (unwind-protect
        (should-not (agent-shell-workflow--buffer-busy-p buf))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/buffer-busy-p-pending-clear ()
  "agent-shell-workflow--buffer-busy-p returns t when pending clear is set."
  (let ((buf (generate-new-buffer "asw-test-pending-clear")))
    (unwind-protect
        (with-current-buffer buf
          (setq-local agent-shell-workflow--pending-clear t)
          (should (agent-shell-workflow--buffer-busy-p buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/buffer-busy-p-shell-maker-busy ()
  "agent-shell-workflow--buffer-busy-p returns t when shell-maker is busy."
  (let ((buf (generate-new-buffer "asw-test-shell-maker-busy")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (setq-local shell-maker--busy t))
          (should (agent-shell-workflow--buffer-busy-p buf))
          (with-current-buffer buf
            (setq-local shell-maker--busy nil))
          (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t)))
            (should (agent-shell-workflow--buffer-busy-p buf))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/buffer-busy-p-queue-running ()
  "agent-shell-workflow--buffer-busy-p returns t when queue has running item."
  (let ((buf (generate-new-buffer "asw-test-queue-busy")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-queue--has-running-item-p)
                   (lambda (name) (equal name (buffer-name buf)))))
          (should (agent-shell-workflow--buffer-busy-p buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/resolve-busy-action-queue-available ()
  "agent-shell-workflow--resolve-busy-action returns `queue' when queue is available."
  (let ((agent-shell-workflow-busy-shell-behavior 'queue))
    (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args) #'ignore))
      (should (eq (agent-shell-workflow--resolve-busy-action "test-buf") 'queue)))))

(ert-deftest agent-shell-workflow/resolve-busy-action-queue-unavailable-falls-back-to-wait ()
  "agent-shell-workflow--resolve-busy-action falls back to `wait' when queue is not loaded."
  (let ((agent-shell-workflow-busy-shell-behavior 'queue)
        (orig-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (sym) (if (eq sym 'agent-shell-queue--enqueue-args) nil (funcall orig-fboundp sym)))))
      (should (eq (agent-shell-workflow--resolve-busy-action "test-buf") 'wait)))))

(ert-deftest agent-shell-workflow/resolve-busy-action-ask ()
  "agent-shell-workflow--resolve-busy-action prompts user when set to `ask'."
  (let ((agent-shell-workflow-busy-shell-behavior 'ask))
    ;; User answers 'y' -> returns 'queue
    (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args) #'ignore)
              ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (should (eq (agent-shell-workflow--resolve-busy-action "test-buf") 'queue)))
    ;; User answers 'n' -> returns 'wait
    (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args) #'ignore)
              ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
      (should (eq (agent-shell-workflow--resolve-busy-action "test-buf") 'wait)))))

(ert-deftest agent-shell-workflow/resolve-busy-action-passthrough ()
  "agent-shell-workflow--resolve-busy-action passes through `wait', `insert', and `error'."
  (let ((agent-shell-workflow-busy-shell-behavior 'wait))
    (should (eq (agent-shell-workflow--resolve-busy-action "test-buf") 'wait)))
  (let ((agent-shell-workflow-busy-shell-behavior 'insert))
    (should (eq (agent-shell-workflow--resolve-busy-action "test-buf") 'insert)))
  (let ((agent-shell-workflow-busy-shell-behavior 'error))
    (should (eq (agent-shell-workflow--resolve-busy-action "test-buf") 'error))))

(ert-deftest agent-shell-workflow/enqueue-for-buffer-enqueues-args ()
  "agent-shell-workflow--enqueue-for-buffer enqueues item into shell-buffer bucket."
  (let* ((buf (generate-new-buffer "asw-test-buf"))
          (spec (agent-shell-workflow-spec--make :id 'test-wf :template "hello {{args.target}}"))
          (ctx (list :args '(:target "world")))
          enqueued-args)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args)
                   (lambda (&rest args) (setq enqueued-args args))))
          (should (agent-shell-workflow--enqueue-for-buffer spec ctx buf t))
          (should enqueued-args)
          (let ((plist (read (car enqueued-args))))
            (should (eq (plist-get plist :workflow-id) 'test-wf))
            (should (equal (plist-get plist :rendered) "hello world"))
            (should (plist-get plist :submit)))
          (should (eq (nth 1 enqueued-args) 'workflow))
          (should (eq (nth 2 enqueued-args) buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/enqueue-for-buffer-errors-when-queue-unavailable ()
  "agent-shell-workflow--enqueue-for-buffer signals user-error when queue is not loaded."
  (let ((spec (agent-shell-workflow-spec--make :id 'test-wf :template "hello"))
        (orig-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (sym) (if (eq sym 'agent-shell-queue--enqueue-args) nil (funcall orig-fboundp sym)))))
      (should-error (agent-shell-workflow--enqueue-for-buffer spec nil "any-buf" t)
                    :type 'user-error))))

(ert-deftest agent-shell-workflow/dispatch-to-busy-buffer-enqueues-by-default ()
  "When submitting to a busy buffer, dispatch-to-buffer enqueues automatically by default."
  (let* ((buf (generate-new-buffer "asw-busy-dispatch"))
         (spec (agent-shell-workflow-spec--make :id 'busy-wf :template "work on busy"))
         enqueued-target)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'agent-shell-workflow--buffer-busy-p) (lambda (_) t))
                    ((symbol-function 'agent-shell-queue--enqueue-args)
                     (lambda (_args _kind target-buf) (setq enqueued-target target-buf))))
            (agent-shell-workflow--dispatch-to-buffer spec nil buf t)
            (should (eq enqueued-target buf))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/dispatch-to-busy-buffer-respects-insert-and-error ()
  "dispatch-to-buffer handles `insert' and `error' behaviors when buffer is busy."
  (let* ((buf (generate-new-buffer "asw-busy-custom"))
         (spec (agent-shell-workflow-spec--make :id 'busy-wf :template "custom action"))
         inserted-submit)
    (unwind-protect
        (progn
          ;; Behavior 'insert: inserts with submit=nil
          (let ((agent-shell-workflow-busy-shell-behavior 'insert))
            (cl-letf (((symbol-function 'agent-shell-workflow--buffer-busy-p) (lambda (_) t))
                      ((symbol-function 'agent-shell-workflow--insert)
                       (lambda (_spec _ctx _shell-buf submit)
                         (setq inserted-submit submit)
                         '((:end . 10)))))
              (agent-shell-workflow--dispatch-to-buffer spec nil buf t)
              (should (null inserted-submit))))
          ;; Behavior 'error: signals user-error
          (let ((agent-shell-workflow-busy-shell-behavior 'error))
            (cl-letf (((symbol-function 'agent-shell-workflow--buffer-busy-p) (lambda (_) t)))
              (should-error (agent-shell-workflow--dispatch-to-buffer spec nil buf t)
                            :type 'user-error))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/dispatch-to-busy-buffer-unsubmitted-does-not-queue ()
  "When submit is nil, dispatch-to-buffer does not queue even if buffer is busy."
  (let* ((buf (generate-new-buffer "asw-busy-unsubmitted"))
         (spec (agent-shell-workflow-spec--make :id 'busy-wf :template "unsubmitted prompt"))
         inserted-submit
         enqueued-called)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow--buffer-busy-p) (lambda (_) t))
                  ((symbol-function 'agent-shell-queue--enqueue-args)
                   (lambda (&rest _) (setq enqueued-called t)))
                  ((symbol-function 'agent-shell-workflow--insert)
                   (lambda (_spec _ctx _shell-buf submit)
                     (setq inserted-submit submit)
                     '((:end . 10)))))
          (agent-shell-workflow--dispatch-to-buffer spec nil buf nil)
          (should-not enqueued-called)
          (should (null inserted-submit)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/dispatch-queue-item-executes-and-chains-post-op ()
  "dispatch-queue-item inserts prompt and attaches post-op when workflow spec defines one."
  (asw-test/isolate
   (let* ((buf (generate-new-buffer "asw-queue-exec"))
          (post-op-called nil)
          (item-payload (prin1-to-string (list :workflow-id 'q-post-wf
                                               :rendered "queued text"
                                               :ctx '(:x 1)
                                               :submit t)))
          (item (agent-shell-queue--make-item item-payload nil 'workflow))
          sub-callback)
     (unwind-protect
         (progn
           (agent-shell-workflow-define q-post-wf
             :template "queued text"
             :post-op (lambda (_shell-buf _ctx _resp)
                        (setq post-op-called t)
                        :done))
           (cl-letf (((symbol-function 'agent-shell-insert)
                      (lambda (&rest _) '((:end . 15))))
                     ((symbol-function 'agent-shell-subscribe-to)
                      (lambda (&rest args)
                        (setq sub-callback (plist-get args :on-event))))
                     ((symbol-function 'agent-shell-workflow--last-response-text)
                      (lambda (&rest _) "response text")))
             (agent-shell-workflow--dispatch-queue-item item buf)
             (should sub-callback)
             ;; Trigger turn complete
             (funcall sub-callback nil)
             (should post-op-called)))
       (kill-buffer buf)))))

(ert-deftest agent-shell-workflow/resolve-busy-action-upfront-nil-when-not-submitting ()
  "resolve-busy-action-upfront returns nil when will-submit or shell-buffer is nil."
  (should-not (agent-shell-workflow--resolve-busy-action-upfront "buf" nil))
  (should-not (agent-shell-workflow--resolve-busy-action-upfront nil t)))

(ert-deftest agent-shell-workflow/resolve-busy-action-upfront-queue-default ()
  "resolve-busy-action-upfront returns `queue' when queue is available and behavior is `queue'."
  (let ((agent-shell-workflow-busy-shell-behavior 'queue))
    (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args) #'ignore))
      (should (eq (agent-shell-workflow--resolve-busy-action-upfront "test-buf" t) 'queue)))))

(ert-deftest agent-shell-workflow/resolve-busy-action-upfront-ask-when-already-busy ()
  "resolve-busy-action-upfront asks immediate question when buffer is currently busy."
  (let ((agent-shell-workflow-busy-shell-behavior 'ask)
        (prompt-seen nil))
    (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args) #'ignore)
              ((symbol-function 'agent-shell-workflow--buffer-busy-p) (lambda (_) t))
              ((symbol-function 'y-or-n-p)
               (lambda (p) (setq prompt-seen p) t)))
      (should (eq (agent-shell-workflow--resolve-busy-action-upfront "test-buf" t) 'queue))
      (should (string-match-p "currently busy" prompt-seen)))))

(ert-deftest agent-shell-workflow/resolve-busy-action-upfront-ask-conditional-when-idle ()
  "resolve-busy-action-upfront asks conditional question when buffer is currently idle."
  (let ((agent-shell-workflow-busy-shell-behavior 'ask)
        (prompt-seen nil))
    (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args) #'ignore)
              ((symbol-function 'agent-shell-workflow--buffer-busy-p) (lambda (_) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (p) (setq prompt-seen p) t)))
      (should (eq (agent-shell-workflow--resolve-busy-action-upfront "test-buf" t) 'queue))
      (should (string-match-p "If agent shell.*is busy" prompt-seen)))))

(ert-deftest agent-shell-workflow/dispatch-asks-conditional-busy-upfront-before-pre-op ()
  "Dispatch asks busy question upfront, and never prompts after async pre-op completes."
  (asw-test/isolate
   (let* ((buf (generate-new-buffer "asw-async-pre-busy"))
          (agent-shell-workflow-busy-shell-behavior 'ask)
          (order nil)
          (enqueued-target nil)
          (async-cb nil))
     (unwind-protect
         (progn
           (agent-shell-workflow-define async-busy-test
             :template "Test async busy"
             :target :session-reuse
             :submit t
             :pre-op (lambda (ctx callback)
                       (push :pre-op-started order)
                       (setq async-cb callback)))
           (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
                      (lambda (_) (list buf)))
                     ((symbol-function 'y-or-n-p)
                      (lambda (p)
                        (push (cons :prompt p) order)
                        ;; If prompted after pre-op started, signal error
                        (if (member :pre-op-started order)
                            (error "Interactive prompt called AFTER pre-op started: %s" p)
                          t)))
                     ((symbol-function 'agent-shell-queue--enqueue-args)
                      (lambda (_args _kind target-buf)
                        (push :enqueued order)
                        (setq enqueued-target target-buf))))
             ;; Buffer is idle initially when dispatch starts
             (agent-shell-workflow-dispatch 'async-busy-test)
             (should (member :pre-op-started order))
             (should async-cb)
             ;; Now make buffer busy while pre-op was running
             (with-current-buffer buf
               (setq-local agent-shell-workflow--pending-clear t))
             ;; Now async pre-op finishes and calls back
             (funcall async-cb (list :shell-buffer buf :submit t))
             ;; Verification: Enqueued without any prompt called after pre-op
             (should (member :enqueued order))
             (should (eq enqueued-target buf))))
       (kill-buffer buf)))))

(ert-deftest agent-shell-workflow/resolve-busy-action-upfront-busy-declined-selects-different ()
  "When buffer is busy and user declines queuing, prompt to select a different shell."
  (let ((agent-shell-workflow-busy-shell-behavior 'ask)
        (prompts nil))
    (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args) #'ignore)
              ((symbol-function 'agent-shell-workflow--buffer-busy-p) (lambda (_) t))
              ((symbol-function 'y-or-n-p)
               (lambda (p)
                 (push p prompts)
                 (if (string-match-p "currently busy" p)
                     nil
                   t))))
      (should (eq (agent-shell-workflow--resolve-busy-action-upfront "test-buf" t) 'select))
      (should (= (length prompts) 2)))))

(ert-deftest agent-shell-workflow/resolve-busy-action-upfront-busy-declined-both ()
  "When buffer is busy and user declines both queue and select, fall back to wait."
  (let ((agent-shell-workflow-busy-shell-behavior 'ask)
        (prompts nil))
    (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args) #'ignore)
              ((symbol-function 'agent-shell-workflow--buffer-busy-p) (lambda (_) t))
              ((symbol-function 'y-or-n-p)
               (lambda (p)
                 (push p prompts)
                 nil)))
      (should (eq (agent-shell-workflow--resolve-busy-action-upfront "test-buf" t) 'wait))
      (should (= (length prompts) 2)))))

(ert-deftest agent-shell-workflow/dispatch-busy-shell-select-different-creates-new ()
  "When upfront busy choice is `select', dispatch loops to create a new shell session."
  (asw-test/isolate
   (let* ((busy-buf (generate-new-buffer "busy-buf"))
          (new-buf (generate-new-buffer "new-buf"))
          (agent-shell-workflow-busy-shell-behavior 'ask)
          (new-shell-created nil)
          (inserted-buf nil))
     (unwind-protect
         (progn
           (agent-shell-workflow-define busy-select-wf
             :template "Run task"
             :target :session-reuse
             :submit t)
           (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
                      (lambda (_) (list busy-buf)))
                     ((symbol-function 'agent-shell-workflow--buffer-busy-p)
                      (lambda (b) (eq b busy-buf)))
                     ((symbol-function 'y-or-n-p)
                      (lambda (p)
                        (cond
                         ((string-match-p "Reuse open agent-shell" p) t)
                         ((string-match-p "currently busy" p) nil)
                         ((string-match-p "Select or create" p) t)
                         (t t))))
                     ((symbol-function 'agent-shell-workflow--create-shell)
                      (lambda (&rest _)
                        (setq new-shell-created t)
                        new-buf))
                     ((symbol-function 'agent-shell-insert)
                      (lambda (&rest keys)
                        (setq inserted-buf (plist-get keys :shell-buffer))
                        (list :shell-buffer inserted-buf :start 1 :end 1))))
             (agent-shell-workflow-dispatch 'busy-select-wf)
             (should new-shell-created)
             (should (eq inserted-buf new-buf))))
       (kill-buffer busy-buf)
       (kill-buffer new-buf)))))

(ert-deftest agent-shell-workflow/insert-submit-ask-prompts-user ()
  "`agent-shell-workflow--insert' prompts when submit is `:ask'."
  (asw-test/isolate
   (agent-shell-workflow-define submit-ask-wf
     :template "Hello ask")
   (let* ((spec (agent-shell-workflow-get 'submit-ask-wf))
          (asked nil)
          (submitted-val nil))
     (cl-letf (((symbol-function 'y-or-n-p)
                (lambda (p)
                  (setq asked p)
                  t))
               ((symbol-function 'agent-shell-insert)
                (lambda (&rest keys)
                  (setq submitted-val (plist-get keys :submit)))))
       (agent-shell-workflow--insert spec nil "buf" :ask)
       (should (string-match-p "Submit rendered prompt" asked))
       (should (eq submitted-val t))))))


(ert-deftest agent-shell-workflow/dispatch-flow-no-shell-creates-after-clarifications ()
  "Flow: No shell open prompts to create, selects agent, gathers clarifications,
then creates shell, runs pre-op, inserts prompt, and submits with opt-in prompt."
  (asw-test/isolate
   (agent-shell-workflow-define flow-no-shell
     :template "Task: {{args.task}}"
     :target :session-reuse
     :submit :ask
     :args ((task :required t :prompt "Task description: "))
     :pre-op (lambda (ctx callback)
               (funcall callback ctx)))
   (let* ((order nil)
          (new-buf (generate-new-buffer "asw-flow-new-buf"))
          (created-shell-config nil)
          (inserted-buf nil)
          (inserted-text nil)
          (inserted-submit nil)
          (agent-shell-workflow-test-mode t))
     (unwind-protect
         (cl-letf* (((symbol-function 'agent-shell-workflow--project-buffers)
                     (lambda (_dir) nil))
                    ((symbol-function 'y-or-n-p)
                     (lambda (p)
                       (cond
                        ((string-match-p "No agent-shell open" p)
                         (push :prompt-create-shell order)
                         t)
                        ((string-match-p "Submit rendered prompt" p)
                         (push :prompt-submit order)
                         t)
                        (t
                         (push (list :unexpected-prompt p) order)
                         t))))
                    ((symbol-function 'agent-shell-select-config)
                     (lambda (&rest _)
                       (push :select-agent-config order)
                       'test-agent-cfg))
                    ((symbol-function 'read-string)
                     (lambda (_prompt &rest _)
                       (push :preflight-clarification order)
                       "clean refactor"))
                    ((symbol-function 'agent-shell-workflow--create-shell)
                     (lambda (_dir &optional cfg)
                       (push :create-shell order)
                       (setq created-shell-config cfg)
                       new-buf))
                    ((symbol-function 'agent-shell-insert)
                     (lambda (&rest keys)
                       (push :insert order)
                       (setq inserted-buf (plist-get keys :shell-buffer))
                       (setq inserted-text (plist-get keys :text))
                       (setq inserted-submit (plist-get keys :submit))
                       (list :shell-buffer inserted-buf :start 1 :end 1))))
           (agent-shell-workflow-dispatch 'flow-no-shell)
           (should (equal (nreverse order)
                          '(:prompt-create-shell
                            :select-agent-config
                            :preflight-clarification
                            :create-shell
                            :prompt-submit
                            :insert)))
           (should (eq created-shell-config 'test-agent-cfg))
           (should (eq inserted-buf new-buf))
           (should (equal inserted-text "Task: clean refactor"))
           (should (eq inserted-submit t)))
       (kill-buffer new-buf)))))

(ert-deftest agent-shell-workflow/dispatch-flow-reuse-shell-with-conditional-busy ()
  "Flow: Eligible shell open asks reuse, sets conditional busy upfront, gathers clarifications,
and reuses existing shell without creating a new one."
  (asw-test/isolate
   (agent-shell-workflow-define flow-reuse-shell
     :template "Task: {{args.task}}"
     :target :session-reuse
     :submit t
     :args ((task :required t :prompt "Task description: "))
     :pre-op (lambda (ctx callback)
               (funcall callback ctx)))
   (let* ((order nil)
          (existing-buf (generate-new-buffer "asw-flow-existing-buf"))
          (created-called nil)
          (inserted-buf nil)
          (agent-shell-workflow-busy-shell-behavior 'ask))
     (unwind-protect
         (cl-letf* (((symbol-function 'agent-shell-workflow--project-buffers)
                     (lambda (_dir) (list existing-buf)))
                    ((symbol-function 'agent-shell-workflow--buffer-busy-p)
                     (lambda (_) nil))
                    ((symbol-function 'agent-shell-queue--enqueue-args) #'ignore)
                    ((symbol-function 'y-or-n-p)
                     (lambda (p)
                       (cond
                        ((string-match-p "Reuse open agent-shell" p)
                         (push :prompt-reuse order)
                         t)
                        ((string-match-p "busy when preflight completes" p)
                         (push :prompt-conditional-busy order)
                         t)
                        (t (push (list :unexpected-prompt p) order) t))))
                    ((symbol-function 'read-string)
                     (lambda (&rest _)
                       (push :preflight-clarification order)
                       "fix build"))
                    ((symbol-function 'agent-shell-workflow--create-shell)
                     (lambda (&rest _)
                       (setq created-called t)))
                    ((symbol-function 'agent-shell-insert)
                     (lambda (&rest keys)
                       (push :insert order)
                       (setq inserted-buf (plist-get keys :shell-buffer))
                       (list :shell-buffer inserted-buf :start 1 :end 1))))
           (agent-shell-workflow-dispatch 'flow-reuse-shell)
           (should (equal (nreverse order)
                          '(:prompt-reuse
                            :prompt-conditional-busy
                            :preflight-clarification
                            :insert)))
           (should-not created-called)
           (should (eq inserted-buf existing-buf)))
       (kill-buffer existing-buf)))))

(ert-deftest agent-shell-workflow/dispatch-flow-multiple-shells-choice ()
  "Flow: Multiple eligible shells prompt completing-read to select target."
  (asw-test/isolate
   (agent-shell-workflow-define flow-multi-shell
     :template "Run task"
     :target :session-reuse
     :submit t)
   (let* ((b1 (generate-new-buffer "asw-multi-b1"))
          (b2 (generate-new-buffer "asw-multi-b2"))
          (chosen-buf nil))
     (unwind-protect
         (cl-letf* (((symbol-function 'agent-shell-workflow--project-buffers)
                     (lambda (_dir) (list b1 b2)))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt choices &rest _)
                       (should (member "[New agent-shell]" choices))
                       (should (member (buffer-name b1) choices))
                       (should (member (buffer-name b2) choices))
                       (buffer-name b2)))
                    ((symbol-function 'agent-shell-insert)
                     (lambda (&rest keys)
                       (setq chosen-buf (plist-get keys :shell-buffer))
                       (list :shell-buffer chosen-buf :start 1 :end 1))))
           (agent-shell-workflow-dispatch 'flow-multi-shell)
           (should (eq chosen-buf b2)))
       (kill-buffer b1)
       (kill-buffer b2)))))

(ert-deftest agent-shell-workflow/dispatch-flow-busy-shell-select-different-shell ()
  "Flow: Selected shell is busy, user declines queue and selects new shell,
agent config selected, clarifications asked, then shell created."
  (asw-test/isolate
   (agent-shell-workflow-define flow-busy-select
     :template "Task: {{args.task}}"
     :target :session-reuse
     :submit t
     :args ((task :required t :prompt "Task description: ")))
   (let* ((order nil)
          (busy-buf (generate-new-buffer "asw-flow-busy-buf"))
          (new-buf (generate-new-buffer "asw-flow-busy-new-buf"))
          (inserted-buf nil)
          (agent-shell-workflow-busy-shell-behavior 'ask)
          (agent-shell-workflow-test-mode t))
     (unwind-protect
         (cl-letf* (((symbol-function 'agent-shell-workflow--project-buffers)
                     (lambda (_dir) (list busy-buf)))
                    ((symbol-function 'agent-shell-workflow--buffer-busy-p)
                     (lambda (b) (eq b busy-buf)))
                    ((symbol-function 'agent-shell-queue--enqueue-args) #'ignore)
                    ((symbol-function 'y-or-n-p)
                     (lambda (p)
                       (cond
                        ((string-match-p "Reuse open agent-shell" p)
                         (push :prompt-reuse order)
                         t)
                        ((string-match-p "currently busy" p)
                         (push :prompt-busy-queue order)
                         nil)
                        ((string-match-p "Select or create" p)
                         (push :prompt-select-different order)
                         t)
                        (t (push (list :unexpected-prompt p) order) t))))
                    ((symbol-function 'agent-shell-select-config)
                     (lambda (&rest _)
                       (push :select-agent-config order)
                       'cfg-new))
                    ((symbol-function 'read-string)
                     (lambda (&rest _)
                       (push :preflight-clarification order)
                       "new task"))
                    ((symbol-function 'agent-shell-workflow--create-shell)
                     (lambda (_dir cfg)
                       (push (list :create-shell cfg) order)
                       new-buf))
                    ((symbol-function 'agent-shell-insert)
                     (lambda (&rest keys)
                       (push :insert order)
                       (setq inserted-buf (plist-get keys :shell-buffer))
                       (list :shell-buffer inserted-buf :start 1 :end 1))))
           (agent-shell-workflow-dispatch 'flow-busy-select)
           (should (equal (nreverse order)
                          '(:prompt-reuse
                            :prompt-busy-queue
                            :prompt-select-different
                            :select-agent-config
                            :preflight-clarification
                            (:create-shell cfg-new)
                            :insert)))
           (should (eq inserted-buf new-buf)))
       (kill-buffer busy-buf)
       (kill-buffer new-buf)))))

(ert-deftest agent-shell-workflow/dispatch-flow-busy-shell-enqueue ()
  "Flow: Selected shell is busy, user opts to enqueue, preflight clarifications run,
and prompt is enqueued for target shell."
  (asw-test/isolate
   (agent-shell-workflow-define flow-busy-queue
     :template "Task: {{args.task}}"
     :target :session-reuse
     :submit t
     :args ((task :required t :prompt "Task description: ")))
   (let* ((order nil)
          (busy-buf (generate-new-buffer "asw-flow-busy-buf2"))
          (enqueued-buf nil)
          (agent-shell-workflow-busy-shell-behavior 'ask))
     (unwind-protect
         (cl-letf* (((symbol-function 'agent-shell-workflow--project-buffers)
                     (lambda (_dir) (list busy-buf)))
                    ((symbol-function 'agent-shell-workflow--buffer-busy-p)
                     (lambda (b) (eq b busy-buf)))
                    ((symbol-function 'agent-shell-queue--enqueue-args) #'ignore)
                    ((symbol-function 'y-or-n-p)
                     (lambda (p)
                       (cond
                        ((string-match-p "Reuse open agent-shell" p)
                         (push :prompt-reuse order)
                         t)
                        ((string-match-p "currently busy" p)
                         (push :prompt-busy-queue order)
                         t)
                        (t (push (list :unexpected-prompt p) order) t))))
                    ((symbol-function 'read-string)
                     (lambda (&rest _)
                       (push :preflight-clarification order)
                       "queue task"))
                    ((symbol-function 'agent-shell-queue--enqueue-args)
                     (lambda (_args _kind target-buf)
                       (push :enqueued order)
                       (setq enqueued-buf target-buf))))
           (agent-shell-workflow-dispatch 'flow-busy-queue)
           (should (equal (nreverse order)
                          '(:prompt-reuse
                            :prompt-busy-queue
                            :preflight-clarification
                            :enqueued)))
           (should (eq enqueued-buf busy-buf)))
       (kill-buffer busy-buf)))))


(ert-deftest agent-shell-workflow/dispatch-new-shell-skips-clear-operation ()
  "Creating a new shell buffer skips clear operation even when spec has :clear t."
  (let ((spec (agent-shell-workflow-spec--make
               :id 'test-new-shell-clear
               :template "echo hi"
               :target :session-new
               :clear t))
        (dummy-buf (generate-new-buffer "*asw-test-dummy*"))
        (clear-called nil)
        (created-shell nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-get)
                   (lambda (id) (if (eq id 'test-new-shell-clear) spec nil)))
                  ((symbol-function 'agent-shell-workflow--create-shell)
                   (lambda (&rest _)
                     (setq created-shell t)
                     dummy-buf))
                  ((symbol-function 'agent-shell-workflow--maybe-clear-reused-buffer)
                   (lambda (&rest _)
                     (setq clear-called t)))
                  ((symbol-function 'agent-shell-workflow--dispatch-rendered)
                   (lambda (&rest _) t)))
          (agent-shell-workflow-dispatch 'test-new-shell-clear)
          (should created-shell)
          (should-not clear-called))
      (kill-buffer dummy-buf))))

(ert-deftest agent-shell-workflow/dispatch-to-buffer-waits-for-pending-clear-with-submit-t ()
  "When pending clear is active and submit is t, defer instead of queueing."
  (let ((buf (generate-new-buffer "*asw-pending-clear-submit*"))
        (inserted nil)
        (queued nil)
        (sub-callback nil))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (agent-shell-mode)
            (setq-local agent-shell-workflow--pending-clear t))
          (cl-letf (((symbol-function 'agent-shell-subscribe-to)
                     (lambda (&rest args)
                       (setq sub-callback (plist-get args :on-event))
                       'test-sub))
                    ((symbol-function 'agent-shell-unsubscribe)
                     (lambda (&rest _) t))
                    ((symbol-function 'agent-shell-workflow--enqueue-for-buffer)
                     (lambda (&rest _) (setq queued t)))
                    ((symbol-function 'agent-shell-workflow--insert)
                     (lambda (&rest _) (setq inserted t) '((:end . 10)))))
            (agent-shell-workflow--dispatch-to-buffer
             (agent-shell-workflow-spec--make :template "hi")
             nil buf t)
            (should-not queued)
            (should-not inserted)
            (should sub-callback)
            (funcall sub-callback nil)
            (should inserted)
            (should-not (buffer-local-value 'agent-shell-workflow--pending-clear buf))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/enqueue-for-buffer-sanitizes-live-buffers ()
  "Enqueuing for buffer serializes buffer objects safely as readable strings."
  (let ((buf (generate-new-buffer "*asw-enqueue-buf*"))
        (captured-args nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-queue--enqueue-args)
                   (lambda (args _kind _buf) (setq captured-args args))))
          (agent-shell-workflow--enqueue-for-buffer
           (agent-shell-workflow-spec--make :id 'san-test :template "hi {{val}}")
           (list :shell-buffer buf :val "world" :nested (list buf))
           buf
           t)
          (should captured-args)
          (should (stringp captured-args))
          ;; Deserializing via read must not signal invalid-read-syntax
          (let ((parsed (read captured-args)))
            (should (equal (plist-get parsed :workflow-id) 'san-test))
            (should (equal (plist-get parsed :rendered) "hi world"))
            (should (equal (plist-get (plist-get parsed :ctx) :shell-buffer)
                           (buffer-name buf)))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/dispatch-queue-item-tolerates-unreadable-syntax ()
  "Queue item containing unreadable #<buffer ...> syntax parses safely and dispatches."
  (asw-test/isolate
   (let* ((buf (generate-new-buffer "*asw-dqi-buf*"))
          (inserted-text nil)
          (inserted-buf nil)
          (inserted-submit nil)
          (item (agent-shell-queue--make-item
                 "(:workflow-id nil :rendered \"echo safe\" :ctx (:shell-buffer #<buffer *test*> :target #<buffer *test*>))"
                 nil 'workflow)))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-insert)
                    (lambda (&rest args)
                      (setq inserted-text (plist-get args :text))
                      (setq inserted-buf (plist-get args :shell-buffer))
                      (setq inserted-submit (plist-get args :submit)))))
           (agent-shell-workflow--dispatch-queue-item item buf)
           (should (equal inserted-text "echo safe"))
           (should (eq inserted-buf buf))
           (should (eq inserted-submit t)))
       (kill-buffer buf)))))

(ert-deftest agent-shell-workflow/fresh-shell-p-new-shell-flag ()
  "agent-shell-workflow--fresh-shell-p identifies buffer with new-shell flag as fresh."
  (let ((buf (generate-new-buffer "*asw-fresh-flag*")))
    (unwind-protect
        (progn
          (should-not (agent-shell-workflow--fresh-shell-p buf))
          (with-current-buffer buf
            (setq-local agent-shell-workflow--new-shell t))
          (should (agent-shell-workflow--fresh-shell-p buf))
          (with-current-buffer buf
            (setq-local agent-shell-workflow--new-shell nil))
          (should-not (agent-shell-workflow--fresh-shell-p buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/fresh-shell-p-agent-shell-mode ()
  "agent-shell-workflow--fresh-shell-p identifies fresh agent-shell-mode buffer."
  (let ((buf (generate-new-buffer "*asw-fresh-mode*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (agent-shell-mode))
          (should (agent-shell-workflow--fresh-shell-p buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/fresh-shell-p-dirty-agent-shell-mode ()
  "agent-shell-workflow--fresh-shell-p returns nil for active/used agent-shell-mode buffer."
  (let ((buf (generate-new-buffer "*asw-dirty-mode*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (agent-shell-mode)
            ;; Simulate a previous request having been run
            (setq-local shell-maker--current-request-id 1))
          (should-not (agent-shell-workflow--fresh-shell-p buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/maybe-clear-reused-buffer-skips-fresh-shell ()
  "agent-shell-workflow--maybe-clear-reused-buffer does nothing on a fresh shell."
  (let ((buf (generate-new-buffer "*asw-skip-clear-fresh*"))
        (spec (agent-shell-workflow-spec--make :id 'clear-fresh :template "hi" :clear t))
        clear-executed
        prompted)
    (unwind-protect
        (progn
          (with-current-buffer buf
            (agent-shell-mode))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (setq prompted t) t))
                    ((symbol-function 'agent-shell-workflow--execute-clear)
                     (lambda (&rest _) (setq clear-executed t))))
            (let ((res (agent-shell-workflow--maybe-clear-reused-buffer buf spec)))
              (should-not res)
              (should-not clear-executed)
              (should-not prompted))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/dispatch-fresh-shell-target-skips-clear ()
  "Dispatching to a fresh shell buffer skips clear operation even when spec has :clear t."
  (let ((spec (agent-shell-workflow-spec--make
               :id 'test-dispatch-fresh-clear
               :template "echo hi"
               :clear t))
        (fresh-buf (generate-new-buffer "*asw-target-fresh*"))
        clear-called
        dispatched)
    (unwind-protect
        (progn
          (with-current-buffer fresh-buf
            (agent-shell-mode))
          (cl-letf (((symbol-function 'agent-shell-workflow-get)
                     (lambda (id) (if (eq id 'test-dispatch-fresh-clear) spec nil)))
                    ((symbol-function 'agent-shell-workflow--maybe-clear-reused-buffer)
                     (lambda (&rest _) (setq clear-called t)))
                    ((symbol-function 'agent-shell-workflow--dispatch-rendered)
                     (lambda (&rest _) (setq dispatched t))))
            (agent-shell-workflow-dispatch 'test-dispatch-fresh-clear :target fresh-buf)
            (should dispatched)
            (should-not clear-called)))
      (kill-buffer fresh-buf))))

(ert-deftest agent-shell-workflow/dispatch-dirty-shell-target-runs-clear ()
  "Dispatching to a used shell buffer executes clear operation when spec has :clear t."
  (let ((spec (agent-shell-workflow-spec--make
               :id 'test-dispatch-dirty-clear
               :template "echo hi"
               :clear t))
        (dirty-buf (generate-new-buffer "*asw-target-dirty*"))
        clear-called
        dispatched)
    (unwind-protect
        (progn
          (with-current-buffer dirty-buf
            (agent-shell-mode)
            (setq-local shell-maker--current-request-id 1))
          (cl-letf (((symbol-function 'agent-shell-workflow-get)
                     (lambda (id) (if (eq id 'test-dispatch-dirty-clear) spec nil)))
                    ((symbol-function 'agent-shell-workflow--execute-clear)
                     (lambda (&rest _) (setq clear-called t)))
                    ((symbol-function 'agent-shell-workflow--dispatch-rendered)
                     (lambda (&rest _) (setq dispatched t))))
            (agent-shell-workflow-dispatch 'test-dispatch-dirty-clear :target dirty-buf)
            (should dispatched)
            (should clear-called)))
      (kill-buffer dirty-buf))))

(ert-deftest agent-shell-workflow/session-buffer-skips-clear-on-fresh-buffer ()
  "agent-shell-workflow--session-buffer skips clear when reusing a fresh shell buffer."
  (let ((buf (generate-new-buffer "*asw-session-fresh*"))
        (spec (agent-shell-workflow-spec--make :id 'sb-fresh :template "hi" :clear t))
        clear-called)
    (unwind-protect
        (progn
          (with-current-buffer buf
            (agent-shell-mode))
          (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
                     (lambda (_dir) (list buf)))
                    ((symbol-function 'y-or-n-p)
                     (lambda (_prompt) t))
                    ((symbol-function 'agent-shell-workflow--maybe-clear-reused-buffer)
                     (lambda (&rest _) (setq clear-called t))))
            (let ((res (agent-shell-workflow--session-buffer :session-reuse default-directory spec)))
              (should (eq res buf))
              (should-not clear-called))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/buffer-busy-p-fresh-shell-is-never-busy ()
  "A fresh agent-shell buffer is never considered busy even if internal flags are set."
  (let ((buf (generate-new-buffer "*asw-fresh-busy-test*")))
    (unwind-protect
        (with-current-buffer buf
          (agent-shell-mode)
          (setq-local agent-shell-workflow--new-shell t)
          (setq-local shell-maker--busy t)
          (setq-local agent-shell--busy t)
          (should-not (agent-shell-workflow--buffer-busy-p buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/quiet-display-remembers-previous-buffer ()
  "Quiet dispatch keeps the selected window and makes the shell previous."
  (save-window-excursion
    (let ((origin (window-buffer))
          (window (selected-window))
          (shell (generate-new-buffer "*asw-quiet-test*")))
      (unwind-protect
          (progn
            (should (eq (agent-shell-workflow--resolve-display) :quiet))
            (agent-shell-workflow--show-buffer shell :quiet)
            (should (eq (selected-window) window))
            (should (eq (window-buffer window) origin))
            (should-not (get-buffer-window shell))
            (switch-to-prev-buffer window)
            (should (eq (window-buffer window) shell)))
        (kill-buffer shell)))))

(ert-deftest agent-shell-workflow/create-shell-displays-buffer ()
  "agent-shell-workflow--create-shell displays the buffer in a window."
  (let ((displayed-buffer nil)
        (test-buf (generate-new-buffer "*asw-create-test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--start)
                   (lambda (&rest _) test-buf))
                  ((symbol-function 'display-buffer)
                   (lambda (buf &rest _) (setq displayed-buffer buf))))
          (let ((noninteractive nil))
            (agent-shell-workflow--create-shell "/tmp" "test-config" :display)
            (should (eq displayed-buffer test-buf))
            (with-current-buffer test-buf
              (should agent-shell-workflow--new-shell))))
      (kill-buffer test-buf))))

(ert-deftest agent-shell-workflow/dispatch-debounces-rapid-duplicate-calls ()
  "Rapid duplicate dispatches for the same workflow in the same directory are debounced."
  (asw-test/isolate
   (let* ((call-count 0)
          (spec (agent-shell-workflow-spec--make
                 :id 'test-debounce
                 :template "hello"
                 :target :test-target)))
     (cl-letf (((symbol-function 'agent-shell-workflow-get)
                (lambda (id) (if (eq id 'test-debounce) spec nil)))
               ((symbol-function 'agent-shell-workflow--collect-args)
                (lambda (&rest _) nil))
               ((symbol-function 'agent-shell-workflow-exec-pre)
                (lambda (_spec ctx callback)
                  (setq call-count (1+ call-count))
                  (funcall callback ctx)))
               ((symbol-function 'agent-shell-workflow--dispatch-rendered)
                (lambda (&rest _) t)))
       ;; First dispatch executes
       (let ((agent-shell-workflow-debounce-interval 2.0))
         (agent-shell-workflow-dispatch 'test-debounce :context-dir "/tmp/debounce-dir")
         (should (= call-count 1))
         ;; Second rapid dispatch within interval is dropped
         (agent-shell-workflow-dispatch 'test-debounce :context-dir "/tmp/debounce-dir")
         (should (= call-count 1))
         ;; Dispatch in a different directory is not dropped
         (agent-shell-workflow-dispatch 'test-debounce :context-dir "/tmp/other-dir")
         (should (= call-count 2)))))))

(ert-deftest agent-shell-workflow/dispatch-debouncing-disabled-when-nil ()
  "When debounce-interval is nil, successive dispatches are not dropped."
  (asw-test/isolate
   (let* ((call-count 0)
          (spec (agent-shell-workflow-spec--make
                 :id 'test-no-debounce
                 :template "hello"
                 :target :test-target)))
     (cl-letf (((symbol-function 'agent-shell-workflow-get)
                (lambda (id) (if (eq id 'test-no-debounce) spec nil)))
               ((symbol-function 'agent-shell-workflow--collect-args)
                (lambda (&rest _) nil))
               ((symbol-function 'agent-shell-workflow-exec-pre)
                (lambda (_spec ctx callback)
                  (setq call-count (1+ call-count))
                  (funcall callback ctx)))
               ((symbol-function 'agent-shell-workflow--dispatch-rendered)
                (lambda (&rest _) t)))
       (let ((agent-shell-workflow-debounce-interval nil))
         (agent-shell-workflow-dispatch 'test-no-debounce :context-dir "/tmp/test-dir")
         (agent-shell-workflow-dispatch 'test-no-debounce :context-dir "/tmp/test-dir")
         (should (= call-count 2)))))))

;; Tests for workflow default behavior (shell-reuse, new-shell-providers, buffer-display)

(ert-deftest agent-shell-workflow/spec-fields-registered ()
  "Workflow registration records shell-reuse, new-shell-providers, and buffer-display."
  (asw-test/isolate
   (agent-shell-workflow-define test-defaults-wf
     :template "hi"
     :target :session-new
     :shell-reuse always
     :new-shell-providers ((antigravity :model "gemini-2.5-pro"))
     :buffer-display :foreground)
   (let ((spec (agent-shell-workflow-get 'test-defaults-wf)))
     (should spec)
     (should (eq (agent-shell-workflow-spec-target spec) :session-new))
     (should (eq (agent-shell-workflow-spec-shell-reuse spec) 'always))
     (should (equal (agent-shell-workflow-spec-new-shell-providers spec)
                    '((antigravity :model "gemini-2.5-pro"))))
     (should (eq (agent-shell-workflow-spec-buffer-display spec) :foreground)))))

(ert-deftest agent-shell-workflow/session-reuse-always-no-prompt ()
  "Target :session-reuse-always reuses existing buffer without y-or-n-p."
  (asw-test/isolate
   (agent-shell-workflow-define test-always-reuse
     :template "hi"
     :target :session-reuse-always
     :submit t)
   (let* ((buf (generate-new-buffer "asw-test-always-reuse"))
          y-or-n-p-called
          new-shell-called
          dispatched-buf)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
                    (lambda (_dir) (list buf)))
                   ((symbol-function 'y-or-n-p)
                    (lambda (&rest _) (setq y-or-n-p-called t) t))
                   ((symbol-function 'agent-shell-new-shell)
                    (lambda (&rest _) (setq new-shell-called t) nil))
                   ((symbol-function 'agent-shell-insert)
                    (lambda (&rest keys)
                      (setq dispatched-buf (plist-get keys :shell-buffer))
                      '((:end . 100)))))
           (agent-shell-workflow-dispatch 'test-always-reuse)
           (should-not y-or-n-p-called)
           (should-not new-shell-called)
           (should (eq dispatched-buf buf)))
       (kill-buffer buf)))))

(ert-deftest agent-shell-workflow/shell-reuse-always-creates-when-none ()
  "When shell-reuse is always and no shells exist, creates one without prompting."
  (asw-test/isolate
   (agent-shell-workflow-define test-reuse-fallback
     :template "hi"
     :target :session-reuse
     :shell-reuse always
     :submit t)
   (let* ((created-buf (generate-new-buffer "asw-test-created"))
          y-or-n-p-called
          dispatched-buf)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
                    (lambda (_dir) nil))
                   ((symbol-function 'y-or-n-p)
                    (lambda (&rest _) (setq y-or-n-p-called t) t))
                   ((symbol-function 'agent-shell-workflow--create-shell)
                    (lambda (&rest _) created-buf))
                   ((symbol-function 'agent-shell-insert)
                    (lambda (&rest keys)
                      (setq dispatched-buf (plist-get keys :shell-buffer))
                      '((:end . 100)))))
           (agent-shell-workflow-dispatch 'test-reuse-fallback)
           (should-not y-or-n-p-called)
           (should (eq dispatched-buf created-buf)))
       (kill-buffer created-buf)))))

(ert-deftest agent-shell-workflow/session-new-always-creates-shell ()
  "Target :session-new creates a new shell even when matching buffers exist."
  (asw-test/isolate
   (agent-shell-workflow-define test-always-new
     :template "hi"
     :target :session-new
     :new-shell-providers (antigravity)
     :submit t)
   (let* ((existing-buf (generate-new-buffer "asw-existing"))
          (new-buf (generate-new-buffer "asw-brand-new"))
          created-called
          dispatched-buf)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-workflow--project-buffers)
                    (lambda (_dir) (list existing-buf)))
                   ((symbol-function 'agent-shell-workflow--create-shell)
                    (lambda (&rest _)
                      (setq created-called t)
                      new-buf))
                   ((symbol-function 'agent-shell-insert)
                    (lambda (&rest keys)
                      (setq dispatched-buf (plist-get keys :shell-buffer))
                      '((:end . 100)))))
           (agent-shell-workflow-dispatch 'test-always-new)
           (should created-called)
           (should (eq dispatched-buf new-buf)))
       (kill-buffer existing-buf)
       (kill-buffer new-buf)))))

(ert-deftest agent-shell-workflow/single-provider-no-prompt-with-model ()
  "A single new-shell-provider specifies the default model and avoids select-config prompt."
  (asw-test/isolate
   (agent-shell-workflow-define test-model-wf
     :template "hi"
     :target :session-new
     :new-shell-providers ((antigravity :model "gemini-2.5-pro"))
     :submit t)
   (let* ((shell-buf (generate-new-buffer "asw-prov-buf"))
          select-config-called
          passed-config)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-select-config)
                    (lambda (&rest _) (setq select-config-called t) nil))
                   ((symbol-function 'agent-shell--start)
                    (lambda (&rest keys)
                      (setq passed-config (plist-get keys :config))
                      shell-buf))
                   ((symbol-function 'agent-shell-insert) #'ignore))
           (agent-shell-workflow-dispatch 'test-model-wf)
           (should-not select-config-called)
           (should passed-config)
           (should (equal (funcall (map-elt passed-config :default-model-id)) "gemini-2.5-pro"))
           (let ((opts-fn (map-elt passed-config :default-config-options)))
             (when opts-fn
               (should (equal (cdr (assoc "model" (funcall opts-fn))) "gemini-2.5-pro")))))
       (kill-buffer shell-buf)))))

(ert-deftest agent-shell-workflow/multiple-providers-prompts-choice ()
  "Multiple new-shell-providers prompts via completing-read and applies chosen model."
  (asw-test/isolate
   (agent-shell-workflow-define test-multi-prov
     :template "hi"
     :target :session-new
     :new-shell-providers ((antigravity :model "flash-v1")
                           (claude-code :model "sonnet-v2"))
     :submit t)
   (let* ((shell-buf (generate-new-buffer "asw-multi-buf"))
          completing-prompt
          completing-table
          passed-config)
     (unwind-protect
         (cl-letf (((symbol-function 'completing-read)
                    (lambda (prompt table &rest _)
                      (setq completing-prompt prompt
                            completing-table table)
                      ;; Pick the second choice
                      (cadr table)))
                   ((symbol-function 'agent-shell--start)
                    (lambda (&rest keys)
                      (setq passed-config (plist-get keys :config))
                      shell-buf))
                   ((symbol-function 'agent-shell-insert) #'ignore))
           (agent-shell-workflow-dispatch 'test-multi-prov)
           (should (string-match-p "Select agent" completing-prompt))
           (should (= (length completing-table) 2))
           (should (equal (funcall (map-elt passed-config :default-model-id)) "sonnet-v2")))
       (kill-buffer shell-buf)))))

(ert-deftest agent-shell-workflow/buffer-display-foreground ()
  "buffer-display :foreground pops to buffer."
  (asw-test/isolate
   (agent-shell-workflow-define test-fg-wf
     :template "hi"
     :target :session-new
     :new-shell-providers (antigravity)
     :buffer-display :foreground
     :submit t)
   (let* ((shell-buf (generate-new-buffer "asw-fg-buf"))
          popped-buf)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell--start)
                    (lambda (&rest _) shell-buf))
                   ((symbol-function 'pop-to-buffer)
                    (lambda (buf &rest _) (setq popped-buf buf)))
                   ((symbol-function 'display-buffer)
                    (lambda (buf &rest _)
                      (when (eq buf shell-buf)
                        (ert-fail "display-buffer should not be called on shell-buf"))))
                   ((symbol-function 'agent-shell-insert) #'ignore))
           (let ((noninteractive nil))
             (agent-shell-workflow-dispatch 'test-fg-wf)
             (should (eq popped-buf shell-buf))))
       (kill-buffer shell-buf)))))

(ert-deftest agent-shell-workflow/buffer-display-background ()
  "buffer-display :background does not call display-buffer or pop-to-buffer."
  (asw-test/isolate
   (agent-shell-workflow-define test-bg-wf
     :template "hi"
     :target :session-new
     :new-shell-providers (antigravity)
     :buffer-display :background
     :submit t)
   (let* ((shell-buf (generate-new-buffer "asw-bg-buf")))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell--start)
                    (lambda (&rest _) shell-buf))
                   ((symbol-function 'pop-to-buffer)
                    (lambda (buf &rest _)
                      (when (eq buf shell-buf)
                        (ert-fail "pop-to-buffer should not be called on shell-buf"))))
                   ((symbol-function 'display-buffer)
                    (lambda (buf &rest _)
                      (when (eq buf shell-buf)
                        (ert-fail "display-buffer should not be called on shell-buf"))))
                   ((symbol-function 'agent-shell-insert) #'ignore))
           (let ((noninteractive nil))
             (agent-shell-workflow-dispatch 'test-bg-wf)))
       (kill-buffer shell-buf)))))

(ert-deftest agent-shell-workflow/variant-inherits-and-overrides-defaults ()
  "Workflow variants inherit or override shell-reuse, providers, and display."
  (asw-test/isolate
   (agent-shell-workflow-define test-variant-parent
     :template "hi"
     :target :session-new
     :shell-reuse always
     :new-shell-providers ((antigravity :model "base-model"))
     :buffer-display :foreground
     :variants ((var-one :template "one")
                (var-two :template "two"
                         :buffer-display :background
                         :new-shell-providers ((claude-code :model "custom-model")))))
   (let ((v1 (agent-shell-workflow-get 'test-variant-parent-var-one))
         (v2 (agent-shell-workflow-get 'test-variant-parent-var-two)))
     (should v1)
     (should (eq (agent-shell-workflow-spec-shell-reuse v1) 'always))
     (should (equal (agent-shell-workflow-spec-new-shell-providers v1)
                    '((antigravity :model "base-model"))))
     (should (eq (agent-shell-workflow-spec-buffer-display v1) :foreground))

     (should v2)
     (should (eq (agent-shell-workflow-spec-shell-reuse v2) 'always))
     (should (equal (agent-shell-workflow-spec-new-shell-providers v2)
                    '((claude-code :model "custom-model"))))
     (should (eq (agent-shell-workflow-spec-buffer-display v2) :background)))))

(ert-deftest agent-shell-workflow/quoted-symbols-accepted ()
  "Arguments to :target, :buffer-display, and :shell-reuse can be quoted symbols."
  (asw-test/isolate
   (agent-shell-workflow-define test-quoted-flags
     :template "hi"
     :target 'session-reuse-always
     :buffer-display 'foreground
     :shell-reuse 'always)
   (let ((spec (agent-shell-workflow-get 'test-quoted-flags)))
     (should (eq (agent-shell-workflow-spec-target spec) :session-reuse-always))
     (should (eq (agent-shell-workflow-spec-buffer-display spec) :foreground))
     (should (eq (agent-shell-workflow-spec-shell-reuse spec) 'always)))))

(ert-deftest agent-shell-workflow/bare-symbols-in-macro ()
  "Bare unquoted symbols in agent-shell-workflow-define are quoted and normalized."
  (asw-test/isolate
   (agent-shell-workflow-define test-bare-flags
     :template "hi"
     :target session-new
     :buffer-display background
     :shell-reuse always)
   (let ((spec (agent-shell-workflow-get 'test-bare-flags)))
     (should (eq (agent-shell-workflow-spec-target spec) :session-new))
     (should (eq (agent-shell-workflow-spec-buffer-display spec) :background))
     (should (eq (agent-shell-workflow-spec-shell-reuse spec) 'always)))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Flattened dispatch options (ACR) & Repository Groups

(ert-deftest agent-shell-workflow/target-candidates-includes-new-project-other-and-queue ()
  "Target candidates alist includes new shell, project shells, other shells, and queue."
  (let ((proj-buf (generate-new-buffer "*agent: proj*"))
        (other-buf (generate-new-buffer "*agent: other*")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list proj-buf other-buf)))
                  ((symbol-function 'agent-shell-workflow--project-buffers)
                   (lambda (_dir) (list proj-buf))))
          (let ((candidates (agent-shell-workflow--target-candidates "/mock/repo" t)))
            ;; Contains new shell
            (should (seq-some (lambda (c) (eq (cddr c) :session-new)) candidates))
            ;; Contains project buffer
            (should (seq-some (lambda (c) (eq (cddr c) proj-buf)) candidates))
            ;; Contains other open buffer
            (should (seq-some (lambda (c) (eq (cddr c) other-buf)) candidates))
            ;; Contains queue
            (should (seq-some (lambda (c) (eq (cddr c) :queue)) candidates))))
      (kill-buffer proj-buf)
      (kill-buffer other-buf))))

(ert-deftest agent-shell-workflow/target-candidates-respects-include-queue-nil ()
  "Target candidates excludes queue when INCLUDE-QUEUE is nil."
  (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () nil))
            ((symbol-function 'agent-shell-workflow--project-buffers) (lambda (_) nil)))
    (let ((candidates (agent-shell-workflow--target-candidates "/mock/repo" nil)))
      (should-not (seq-some (lambda (c) (eq (cddr c) :queue)) candidates)))))

(ert-deftest agent-shell-workflow/pick-dispatch-target-returns-concrete-target ()
  "Pick dispatch target invokes annotated-completing-read and returns target."
  (let ((buf (generate-new-buffer "*test-target-buf*")))
    (unwind-protect
        (progn
          ;; Returns buffer
          (cl-letf (((symbol-function 'annotated-completing-read)
                     (lambda (&rest _) buf)))
            (should (eq (agent-shell-workflow--pick-dispatch-target "/mock/dir") buf)))
          ;; Returns :session-new
          (cl-letf (((symbol-function 'annotated-completing-read)
                     (lambda (&rest _) :session-new)))
            (should (eq (agent-shell-workflow--pick-dispatch-target "/mock/dir") :session-new)))
          ;; Returns :queue
          (cl-letf (((symbol-function 'annotated-completing-read)
                     (lambda (&rest _) :queue)))
            (should (eq (agent-shell-workflow--pick-dispatch-target "/mock/dir") :queue))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/dispatch-ask-dispatches-to-selected-other-shell ()
  "Dispatching with target :ask allows dispatching to an open shell from another project."
  (asw-test/isolate
   (agent-shell-workflow-define test-ask-other
     :template "Hello ask: {{args.task}}"
     :target :ask
     :submit t)
   (let ((other-buf (generate-new-buffer "*agent: other-repo*"))
         delivered-buf)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-workflow--pick-dispatch-target)
                    (lambda (&optional _dir _prompt) other-buf))
                   ((symbol-function 'agent-shell-insert)
                    (lambda (&rest keys)
                      (setq delivered-buf (plist-get keys :shell-buffer))
                      (list :shell-buffer delivered-buf :start 1 :end 1))))
           (agent-shell-workflow-dispatch 'test-ask-other :args '(:task "check"))
           (should (eq delivered-buf other-buf)))
       (kill-buffer other-buf)))))

(ert-deftest agent-shell-workflow/target-candidates-prioritizes-ready-before-busy-and-configs ()
  "Target candidates prioritizes current project ready before busy, followed by configs."
  (asw-test/isolate
   (let ((proj-ready (generate-new-buffer "*asw-cand-proj-ready*"))
         (proj-busy (generate-new-buffer "*asw-cand-proj-busy*"))
         (other-buf (generate-new-buffer "*asw-cand-other*")))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-buffers)
                    (lambda () (list proj-busy other-buf proj-ready)))
                   ((symbol-function 'agent-shell-workflow--project-buffers)
                    (lambda (_dir) (list proj-busy proj-ready)))
                   ((symbol-function 'agent-shell-workflow--buffer-busy-p)
                    (lambda (b) (eq b proj-busy)))
                   ((symbol-function 'agent-shell--resolved-agent-configs)
                    (lambda () (list '((:identifier . mock-claude) (:buffer-name . "claude"))))))
           (let* ((candidates (agent-shell-workflow--target-candidates "/mock/repo" t))
                  (targets (mapcar #'cddr candidates)))
             ;; 1. proj-ready comes first
             (should (eq (car targets) proj-ready))
             ;; 2. proj-busy comes second
             (should (eq (cadr targets) proj-busy))
             ;; 3. config session-new exists
             (should (seq-some (lambda (trg) (and (consp trg) (eq (car trg) :session-new))) targets))
             ;; 4. other-buf exists
             (should (member other-buf targets))))
       (when (buffer-live-p proj-ready) (kill-buffer proj-ready))
       (when (buffer-live-p proj-busy) (kill-buffer proj-busy))
       (when (buffer-live-p other-buf) (kill-buffer other-buf))))))

(ert-deftest agent-shell-workflow/dispatch-to-busy-buffer-auto-enqueues ()
  "Dispatching to a busy buffer automatically enqueues without asking."
  (asw-test/isolate
   (agent-shell-workflow-define test-busy-auto-enqueue
     :template "Hello busy: {{args.task}}"
     :target :ask
     :submit t)
   (let ((busy-buf (generate-new-buffer "*agent: busy-buf*"))
         enqueued-item)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-workflow--pick-dispatch-target)
                    (lambda (&optional _dir _prompt) busy-buf))
                   ((symbol-function 'agent-shell-workflow--buffer-busy-p)
                    (lambda (b) (eq b busy-buf)))
                   ((symbol-function 'agent-shell-queue--enqueue-args)
                    (lambda (args type buf)
                      (setq enqueued-item (list :args args :type type :buf buf))
                      t)))
           (agent-shell-workflow-dispatch 'test-busy-auto-enqueue :args '(:task "test-enqueue"))
           (should (equal (plist-get enqueued-item :type) 'workflow))
           (should (eq (plist-get enqueued-item :buf) busy-buf)))
       (kill-buffer busy-buf)))))

(ert-deftest agent-shell-workflow/read-returns-spec-and-uses-prompt ()
  "agent-shell-workflow-read returns the chosen spec and honors CATEGORY and PROMPT."
  (asw-test/isolate
   (agent-shell-workflow-define read-a :template "a" :category "Alpha")
   (agent-shell-workflow-define read-b :template "b" :category "Beta")
   (let (seen-table seen-prompt)
     (cl-letf (((symbol-function 'annotated-completing-read)
                (lambda (table &rest keys)
                  (setq seen-table table)
                  (setq seen-prompt (plist-get keys :prompt))
                  (cddr (car table)))))
       (should (eq 'read-a (agent-shell-workflow-spec-id
                            (agent-shell-workflow-read "Alpha" "Pick: "))))
       (should (equal "Pick: " seen-prompt))
       (should (equal '("read-a") (seq-map #'car seen-table)))
       (agent-shell-workflow-read)
       (should (equal "Select workflow: " seen-prompt))))))

(ert-deftest agent-shell-workflow/read-without-workflows-signals ()
  "agent-shell-workflow-read signals `user-error' when nothing matches."
  (asw-test/isolate
   (should-error (agent-shell-workflow-read "No-Such-Category") :type 'user-error)))

(ert-deftest agent-shell-workflow/select-menu-prefix-forces-ask ()
  "agent-shell-workflow-select with prefix argument forces :target :ask."
  (asw-test/isolate
   (agent-shell-workflow-define test-menu-prefix
     :template "Menu task"
     :target :session-reuse
     :submit t)
   (let ((spec (agent-shell-workflow-get 'test-menu-prefix))
         dispatched-target)
     (cl-letf (((symbol-function 'annotated-completing-read)
                (lambda (&rest _) spec))
               ((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (id &rest keys)
                  (setq dispatched-target (plist-get keys :target)))))
       ;; Without prefix: no explicit :target :ask passed
       (agent-shell-workflow-select nil nil)
       (should-not dispatched-target)
       ;; With prefix: passes :target :ask
       (agent-shell-workflow-select nil '(4))
       (should (eq dispatched-target :ask))))))

(ert-deftest agent-shell-workflow/repo-groups-register-and-resolve ()
  "Repository groups can be registered and resolved by symbol or string list."
  (let ((agent-shell-workflow-repo-groups nil))
    (agent-shell-workflow-register-repo-group 'my-group '("/tmp/repo1" "/tmp/repo2"))
    (should (equal (agent-shell-workflow-resolve-repo-group 'my-group)
                   (list (expand-file-name "/tmp/repo1") (expand-file-name "/tmp/repo2"))))
    ;; Resolve raw list of strings
    (should (equal (agent-shell-workflow-resolve-repo-group '("/tmp/a" "/tmp/b"))
                   (list (expand-file-name "/tmp/a") (expand-file-name "/tmp/b"))))
    ;; Unknown group errors
    (should-error (agent-shell-workflow-resolve-repo-group 'unknown-group)
                  :type 'user-error)))

(ert-deftest agent-shell-workflow/dispatch-group-dispatches-across-repos ()
  "agent-shell-workflow-dispatch-group dispatches workflow in each repository."
  (asw-test/isolate
   (agent-shell-workflow-define test-group-wf
     :template "Run in {{dir}}"
     :target :session-reuse)
   (let ((agent-shell-workflow-repo-groups nil)
         (dispatched-dirs nil))
     (agent-shell-workflow-register-repo-group 'group-a '("/tmp/repo-a" "/tmp/repo-b"))
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (_id &rest keys)
                  (let ((dir (plist-get keys :context-dir)))
                    (push dir dispatched-dirs)
                    (format "result-for-%s" (file-name-nondirectory dir))))))
       (let ((results (agent-shell-workflow-dispatch-group 'test-group-wf 'group-a)))
         (should (= (length results) 2))
         (should (member (expand-file-name "/tmp/repo-a") dispatched-dirs))
         (should (member (expand-file-name "/tmp/repo-b") dispatched-dirs))
         (should (equal (cdr (assoc (expand-file-name "/tmp/repo-a") results)) "result-for-repo-a"))
         (should (equal (cdr (assoc (expand-file-name "/tmp/repo-b") results)) "result-for-repo-b")))))))

(ert-deftest agent-shell-workflow/dispatch-group-real-dispatch-sets-context-dir ()
  "Through the real `dispatch', each repository is the context dir seen by the pre-op."
  (asw-test/isolate
   (let* ((dir-a (file-name-as-directory (make-temp-file "asw-repo-a" t)))
          (dir-b (file-name-as-directory (make-temp-file "asw-repo-b" t)))
          (shell-buf (generate-new-buffer "asw-group-real-buf"))
          seen)
     (unwind-protect
         (progn
           (agent-shell-workflow-define test-group-real
             :template "hi" :target :session-new :new-shell-providers (antigravity)
             :buffer-display :background :submit t
             :pre-op (lambda (ctx)
                       (push (list (plist-get ctx :context-dir) default-directory) seen)
                       ctx))
           (cl-letf (((symbol-function 'agent-shell--start) (lambda (&rest _) shell-buf))
                     ((symbol-function 'agent-shell-insert) #'ignore))
             (agent-shell-workflow-dispatch-group 'test-group-real (list dir-a dir-b)))
           (should (equal (seq-map (lambda (e) (file-truename (car e))) (reverse seen))
                          (list (file-truename dir-a) (file-truename dir-b))))
           (should (equal (seq-map (lambda (e) (file-truename (cadr e))) (reverse seen))
                          (list (file-truename dir-a) (file-truename dir-b)))))
       (kill-buffer shell-buf)
       (delete-directory dir-a t)
       (delete-directory dir-b t)))))

(ert-deftest agent-shell-workflow/select-group-prompts-and-dispatches ()
  "agent-shell-workflow-select-group prompts for group and workflow, then dispatches."
  (asw-test/isolate
   (agent-shell-workflow-define test-grp-sel
     :template "Work"
     :target :session-reuse)
   (let ((agent-shell-workflow-repo-groups '((core . ("/tmp/r1" "/tmp/r2"))))
         (spec (agent-shell-workflow-get 'test-grp-sel))
         dispatched-group
         dispatched-id)
     (cl-letf (((symbol-function 'annotated-completing-read)
                (lambda (_table &key prompt &rest _)
                  (if (string-match-p "repository group" (downcase prompt))
                      'core
                    spec)))
               ((symbol-function 'agent-shell-workflow-dispatch-group)
                (lambda (id group)
                  (setq dispatched-id id
                        dispatched-group group))))
       (agent-shell-workflow-select-group)
       (should (eq dispatched-id 'test-grp-sel))
       (should (eq dispatched-group 'core))))))

(ert-deftest agent-shell-workflow/group-status-pre-op-reports-each-repo ()
  "Library group-git-status pre-op reports status across all repositories in the group."
  (let ((agent-shell-workflow-repo-groups '((tools . ("/tmp/tool1" "/tmp/tool2")))))
    (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
               (lambda (&rest args)
                 (if (member "status" args)
                     " M file.el"
                   "main"))))
      (let* ((ctx (list :args '(:group tools)))
             (res (agent-shell-workflow-library--group-status-pre-op ctx)))
        (should (plist-get res :group-report))
        (should (string-match-p "tool1" (plist-get res :group-report)))
        (should (string-match-p "tool2" (plist-get res :group-report)))
        (should (string-match-p "M file.el" (plist-get res :group-report)))))))

;;; ─────────────────────────────────────────────────────────────
;;; Multi-repository workflows

(defmacro asw-test/with-repo-dirs (vars &rest body)
  "Bind each symbol in VARS to a fresh temporary directory while running BODY."
  (declare (indent 1))
  `(let ,(seq-map (lambda (v) `(,v (file-name-as-directory (make-temp-file "asw-repo" t)))) vars)
     (unwind-protect (progn ,@body)
       ,@(seq-map (lambda (v) `(delete-directory ,v t)) vars))))

(defun asw-test/record-pre-op (seen)
  "Return a pre-op that pushes (CONTEXT-DIR REPOS DEFAULT-DIRECTORY) onto SEEN."
  (lambda (ctx)
    (push (list (plist-get ctx :context-dir) (plist-get ctx :repos) default-directory)
          (symbol-value seen))
    ctx))

(ert-deftest agent-shell-workflow/render-repos-one-per-line ()
  "A list of strings renders one element per line in templates."
  (should (equal "a\nb"
                 (agent-shell-workflow-render "{{repos}}" '(:repos ("a" "b")))))
  (should (equal "" (agent-shell-workflow-render "{{repos}}" nil))))

(ert-deftest agent-shell-workflow/dispatch-repos-reach-pre-op ()
  "`:repos' gives the pre-op every directory; the first is the context dir."
  (asw-test/with-repo-dirs (a b)
    (asw-test/isolate
     (defvar asw-test--seen nil)
     (let ((asw-test--seen nil)
           (shell-buf (generate-new-buffer "asw-repos-buf")))
       (unwind-protect
           (progn
             (agent-shell-workflow-define test-repos-wf
               :template "{{repos}}" :target :session-new :new-shell-providers (antigravity)
               :buffer-display :background :submit t
               :pre-op (asw-test/record-pre-op 'asw-test--seen))
             (cl-letf (((symbol-function 'agent-shell--start) (lambda (&rest _) shell-buf))
                       ((symbol-function 'agent-shell-insert) #'ignore))
               (agent-shell-workflow-dispatch 'test-repos-wf :repos (list a b)))
             (pcase-let ((`((,ctx-dir ,repos ,default-dir)) asw-test--seen))
               (should (equal (file-truename ctx-dir) (file-truename a)))
               (should (equal (seq-map #'file-truename repos)
                              (list (file-truename a) (file-truename b))))
               (should (equal (file-truename default-dir) (file-truename a)))))
         (kill-buffer shell-buf))))))

(ert-deftest agent-shell-workflow/dispatch-repos-default-to-context-dir ()
  "Without `:repos', `:repos' is the single context directory."
  (asw-test/with-repo-dirs (a)
    (asw-test/isolate
     (defvar asw-test--seen nil)
     (let ((asw-test--seen nil)
           (shell-buf (generate-new-buffer "asw-repos-default-buf")))
       (unwind-protect
           (progn
             (agent-shell-workflow-define test-repos-default-wf
               :template "x" :target :session-new :new-shell-providers (antigravity)
               :buffer-display :background :submit t
               :pre-op (asw-test/record-pre-op 'asw-test--seen))
             (cl-letf (((symbol-function 'agent-shell--start) (lambda (&rest _) shell-buf))
                       ((symbol-function 'agent-shell-insert) #'ignore))
               (agent-shell-workflow-dispatch 'test-repos-default-wf :context-dir a))
             (should (equal (seq-map #'file-truename (nth 1 (car asw-test--seen)))
                            (list (file-truename a)))))
         (kill-buffer shell-buf))))))

(ert-deftest agent-shell-workflow/debounce-key-includes-repo-set ()
  "Debounce is per primary directory and repo set: repeats drop, other sets do not."
  (asw-test/with-repo-dirs (a b c)
    (asw-test/isolate
     (let ((agent-shell-workflow-debounce-interval 60)
           (shell-buf (generate-new-buffer "asw-debounce-repos-buf"))
           (count 0))
       (unwind-protect
           (progn
             (agent-shell-workflow-define test-debounce-repos
               :template "x" :target :session-new :new-shell-providers (antigravity)
               :buffer-display :background :submit t
               :pre-op (lambda (ctx) (setq count (1+ count)) ctx))
             (cl-letf (((symbol-function 'agent-shell--start) (lambda (&rest _) shell-buf))
                       ((symbol-function 'agent-shell-insert) #'ignore))
               (agent-shell-workflow-dispatch 'test-debounce-repos :repos (list a b))
               (agent-shell-workflow-dispatch 'test-debounce-repos :repos (list a b))
               (should (= count 1))
               (agent-shell-workflow-dispatch 'test-debounce-repos :repos (list a c))
               (should (= count 2))
               ;; Same set, different primary directory: a separate shell.
               (agent-shell-workflow-dispatch 'test-debounce-repos :repos (list b a))
               (should (= count 3))))
         (kill-buffer shell-buf))))))

(ert-deftest agent-shell-workflow/dispatch-group-together-is-one-dispatch ()
  "`:together' makes one dispatch carrying every repository."
  (asw-test/isolate
   (let (calls)
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (_id &rest keys) (push keys calls) 'done)))
       (let ((res (agent-shell-workflow-dispatch-group
                   'x '("/tmp/a" "/tmp/b" "/tmp/c") :together t :display :foreground)))
         (should (= 1 (length calls)))
         (should (equal (plist-get (car calls) :repos) '("/tmp/a" "/tmp/b" "/tmp/c")))
         (should-not (plist-member (car calls) :together))
         (should (eq (plist-get (car calls) :display) :foreground))
         (should (equal res '(("/tmp/a" . done)))))))))

(ert-deftest agent-shell-workflow/dispatch-group-each-is-n-dispatches ()
  "Without `:together' each repository gets its own dispatch and context dir."
  (asw-test/isolate
   (let (calls)
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (_id &rest keys) (push keys calls) t)))
       (agent-shell-workflow-dispatch-group 'x '("/tmp/a" "/tmp/b" "/tmp/c"))
       (should (= 3 (length calls)))
       (should (equal (seq-map (lambda (k) (plist-get k :context-dir)) (reverse calls))
                      '("/tmp/a" "/tmp/b" "/tmp/c")))
       (should-not (seq-some (lambda (k) (plist-get k :repos)) calls))))))

(ert-deftest agent-shell-workflow/group-exec-all-template-lists-all-repos ()
  "The group-exec-all library workflow renders every repository."
  (let* ((spec (agent-shell-workflow-get 'group-exec-all))
         (text (agent-shell-workflow-render
                (agent-shell-workflow-spec-template spec)
                '(:repos ("/r/one" "/r/two") :args (:instruction "bump go")))))
    (should (string-match-p "/r/one\n/r/two" text))
    (should (string-match-p "bump go" text))))

(ert-deftest agent-shell-workflow/group-status-pre-op-uses-ctx-repos ()
  "Without a group arg the git-status pre-op reads the dispatched `:repos'."
  (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
             (lambda (&rest args) (if (member "status" args) " M f.el" "main"))))
    (let ((res (agent-shell-workflow-library--group-status-pre-op
                '(:repos ("/tmp/solo") :args nil))))
      (should (string-match-p "solo" (plist-get res :group-report)))
      (should-not (string-match-p "other" (plist-get res :group-report))))))

;;; ─────────────────────────────────────────────────────────────
;;; Display configuration

(ert-deftest agent-shell-workflow/normalize-display-aliases ()
  "Display aliases map to canonical keywords; actions pass through."
  (should (null (agent-shell-workflow--normalize-display nil)))
  (should (eq (agent-shell-workflow--normalize-display 'focus) :foreground))
  (should (eq (agent-shell-workflow--normalize-display 'show) :display))
  (should (eq (agent-shell-workflow--normalize-display 'bury) :background))
  (should (eq (agent-shell-workflow--normalize-display :background) :background))
  (should (equal (agent-shell-workflow--normalize-display '((display-buffer-pop-up-window)))
                 '((display-buffer-pop-up-window))))
  (should (eq (agent-shell-workflow--normalize-display #'ignore) #'ignore))
  ;; Unknown names are ignored so the next candidate or the default applies.
  (should (null (agent-shell-workflow--normalize-display :foregroud)))
  (let ((agent-shell-workflow-default-display :background))
    (should (eq (agent-shell-workflow--resolve-display 'foo nil) :background))))

(ert-deftest agent-shell-workflow/show-buffer-dispatches-by-mode ()
  "show-buffer selects, shows, or buries the buffer according to DISPLAY."
  (let ((buf (generate-new-buffer "asw-mode-buf")) calls)
    (unwind-protect
        (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (push (list 'pop b) calls)))
                  ((symbol-function 'display-buffer) (lambda (b &rest _) (push (list 'show b) calls)))
                  ((symbol-function 'bury-buffer) (lambda (b) (push (list 'bury b) calls))))
          (agent-shell-workflow--show-buffer buf :foreground)
          (agent-shell-workflow--show-buffer buf :display)
          (agent-shell-workflow--show-buffer buf :background)
          (should (equal (nreverse calls) (list (list 'pop buf) (list 'show buf) (list 'bury buf)))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/default-display-applies-when-unspecified ()
  "An unspecified spec display falls back to `agent-shell-workflow-default-display'."
  (asw-test/isolate
   (agent-shell-workflow-define test-default-wf
     :template "hi" :target :session-new :new-shell-providers (antigravity) :submit t)
   (should (null (agent-shell-workflow-spec-buffer-display
                  (agent-shell-workflow-get 'test-default-wf))))
   (let ((shell-buf (generate-new-buffer "asw-default-buf"))
         (agent-shell-workflow-default-display :background))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell--start) (lambda (&rest _) shell-buf))
                   ((symbol-function 'pop-to-buffer)
                    (lambda (buf &rest _)
                      (when (eq buf shell-buf)
                        (ert-fail "pop-to-buffer should not be called on shell-buf"))))
                   ((symbol-function 'display-buffer)
                    (lambda (buf &rest _)
                      (when (eq buf shell-buf)
                        (ert-fail "display-buffer should not be called on shell-buf"))))
                   ((symbol-function 'agent-shell-insert) #'ignore))
           (let ((noninteractive nil))
             (agent-shell-workflow-dispatch 'test-default-wf)))
       (kill-buffer shell-buf)))))

(ert-deftest agent-shell-workflow/dispatch-display-overrides-spec ()
  "A :display argument to dispatch beats the spec's display."
  (asw-test/isolate
   (agent-shell-workflow-define test-override-wf
     :template "hi" :target :session-new :new-shell-providers (antigravity)
     :buffer-display :foreground :submit t)
   (let ((shell-buf (generate-new-buffer "asw-override-buf")))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell--start) (lambda (&rest _) shell-buf))
                   ((symbol-function 'pop-to-buffer)
                    (lambda (buf &rest _)
                      (when (eq buf shell-buf)
                        (ert-fail "pop-to-buffer should not be called on shell-buf"))))
                   ((symbol-function 'display-buffer)
                    (lambda (buf &rest _)
                      (when (eq buf shell-buf)
                        (ert-fail "display-buffer should not be called on shell-buf"))))
                   ((symbol-function 'agent-shell-insert) #'ignore))
           (let ((noninteractive nil))
             (agent-shell-workflow-dispatch 'test-override-wf :display 'bury)))
       (kill-buffer shell-buf)))))

(ert-deftest agent-shell-workflow/display-action-alist-passed-to-display-buffer ()
  "A display-buffer action alist is handed to `display-buffer' verbatim."
  (let ((buf (generate-new-buffer "asw-action-buf"))
        (action '((display-buffer-pop-up-window)))
        seen)
    (unwind-protect
        (cl-letf (((symbol-function 'display-buffer)
                   (lambda (b &optional a &rest _) (setq seen (list b a)))))
          (agent-shell-workflow--show-buffer buf action)
          (should (equal seen (list buf action))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/display-function-called-with-buffer ()
  "A display function is called with the buffer."
  (let ((buf (generate-new-buffer "asw-fn-buf")) seen)
    (unwind-protect
        (progn
          (agent-shell-workflow--show-buffer buf (lambda (b) (setq seen b)))
          (should (eq seen buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/display-list-function-called-with-buffer ()
  "A list-represented function is called rather than treated as an action."
  (let ((buf (generate-new-buffer "asw-list-fn-buf"))
        (display '(lambda (buffer) buffer)))
    (unwind-protect
        (progn
          (should (consp display))
          (should (eq (agent-shell-workflow--show-buffer buf display) buf)))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/announce-messages-and-alerts ()
  "Announce always messages; alerts only when notify is set and `alert' exists."
  (let (msgs alerts)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest a) (push (apply #'format fmt a) msgs)))
              ((symbol-function 'alert)
               (lambda (text &rest _) (push text alerts))))
      (let ((agent-shell-workflow-notify nil))
        (agent-shell-workflow--announce 'fix-ci "/tmp/repo/")
        (should (seq-some (lambda (m) (string-match-p "fix-ci.*dispatched.*repo" m)) msgs))
        (should (null alerts)))
      (let ((agent-shell-workflow-notify t))
        (agent-shell-workflow--announce 'fix-ci "/tmp/repo/")
        (should (= (length alerts) 1))))))

(ert-deftest agent-shell-workflow/announce-notify-without-alert-is-visible ()
  "With notify set but `alert' unbound, the skip is reported."
  (let (msgs)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest a) (push (apply #'format fmt a) msgs)))
              ((symbol-function 'alert) nil))
      (let ((agent-shell-workflow-notify t))
        (agent-shell-workflow--announce 'fix-ci "/tmp/repo/")
        (should (seq-some (lambda (m) (string-match-p "alert.*skipped" m)) msgs))))))

(ert-deftest agent-shell-workflow/dispatch-group-shows-only-first-repo ()
  "Group dispatch shows at most one shell; others are backgrounded."
  (asw-test/isolate
   (let (calls)
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (_id &rest keys) (push (plist-get keys :display) calls) t)))
       (agent-shell-workflow-dispatch-group 'x '("/tmp/a" "/tmp/b" "/tmp/c")
                                            :display :foreground)
       (should (equal (nreverse calls) '(:display :background :background)))))))

(ert-deftest agent-shell-workflow/dispatch-group-background-stays-background ()
  "A background group display is applied to every repo."
  (asw-test/isolate
   (let (calls)
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (_id &rest keys) (push (plist-get keys :display) calls) t)))
       (agent-shell-workflow-dispatch-group 'x '("/tmp/a" "/tmp/b") :display 'bury)
       (should (equal calls '(:background :background)))))))

(ert-deftest agent-shell-workflow/fire-and-forget-workflows-are-background ()
  "fix-ci registers with a background display."
  (require 'agent-shell-workflow-github)
  (should (eq (agent-shell-workflow-spec-buffer-display
               (agent-shell-workflow-get 'fix-ci))
              :background)))

(ert-deftest agent-shell-workflow/diff-review-remediate-and-draft-pass ()
  "diff-review-remediate and review-draft-pass register and extract artifacts cleanly."
  (require 'agent-shell-workflow-github)
  (should (agent-shell-workflow-get 'diff-review-remediate))
  (should (agent-shell-workflow-get 'review-draft-pass))
  (let ((dir (make-temp-file "asw-diff-review-test-" t)))
    (unwind-protect
        (let* ((review-file (expand-file-name "review/pr-42.json" dir))
               (c1 (make-hash-table :test #'equal))
               (c-done (make-hash-table :test #'equal))
               (data (make-hash-table :test #'equal)))
          (make-directory (file-name-directory review-file) t)
          (setf (map-elt c1 "id") "th-1")
          (setf (map-elt c1 "path") "lisp/foo.el")
          (setf (map-elt c1 "lines") [15 20])
          (setf (map-elt c1 "author") "reviewer")
          (setf (map-elt c1 "body") "Handle nil return")
          (setf (map-elt c1 "resolved") :false)
          (setf (map-elt c1 "replies") [])

          (setf (map-elt c-done "id") "th-2")
          (setf (map-elt c-done "path") "lisp/foo.el")
          (setf (map-elt c-done "lines") [1 1])
          (setf (map-elt c-done "author") "reviewer")
          (setf (map-elt c-done "body") "Already resolved")
          (setf (map-elt c-done "resolved") t)
          (setf (map-elt c-done "replies") [])

          (setf (map-elt data "format") "diff-review/1")
          (setf (map-elt data "root") dir)
          (setf (map-elt data "base") "main")
          (setf (map-elt data "head") "feat")
          (setf (map-elt data "viewed") (make-hash-table :test #'equal))
          (setf (map-elt data "comments") (vector c1 c-done))
          (with-temp-file review-file
            (insert (json-serialize data :null-object nil :false-object :false)))

          ;; Test diff-review-remediate pre-op
          (let* ((ctx (list :args (list :review-file review-file :root dir)))
                 (out (agent-shell-workflow-library--diff-review-remediate-pre-op ctx))
                 (findings-path (expand-file-name (plist-get out :findings-file) dir)))
            (should (= (plist-get out :findings-count) 1))
            (should (equal (plist-get out :review-json-file) review-file))
            (should (file-exists-p findings-path))
            (with-temp-buffer
              (insert-file-contents findings-path)
              (should (string-match-p "lisp/foo.el:15-20" (buffer-string)))
              (should (string-match-p "Handle nil return" (buffer-string)))
              (should-not (string-match-p "Already resolved" (buffer-string)))))

          ;; Test review-draft-pass pre-op
          (let* ((ctx2 (list :args (list :review-file review-file :root dir :focus "concurrency")))
                 (out2 (agent-shell-workflow-library--review-draft-pass-pre-op ctx2))
                 (diff-path (expand-file-name (plist-get out2 :diff-file) dir)))
            (should (equal (plist-get out2 :focus) "concurrency"))
            (should (file-exists-p diff-path))))
      (delete-directory dir t))))

(ert-deftest agent-shell-workflow/implement-org-task-spec-registered ()
  "Test that implement-org-task is registered with appropriate metadata."
  (require 'agent-shell-workflow-library)
  (let ((spec (agent-shell-workflow-get 'implement-org-task)))
    (should spec)
    (should (equal (agent-shell-workflow-spec-category spec) "Org"))
    (should (eq (agent-shell-workflow-spec-target spec) :ask))
    (should (agent-shell-workflow-spec-submit spec))))

(ert-deftest agent-shell-workflow/implement-org-task-extraction-and-render ()
  "Test extracting Org task metadata and rendering the implement-org-task template."
  (require 'agent-shell-workflow-library)
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Refactor authentication middleware :auth:security:\nDetailed instructions for middleware refactor.\n")
    (goto-char (point-min))
    (let* ((spec (agent-shell-workflow-get 'implement-org-task))
           (ctx (agent-shell-workflow-library--org-task-pre-op nil))
           (rendered (agent-shell-workflow-render (agent-shell-workflow-spec-template spec) ctx)))
      (should (equal (plist-get ctx :task-title) "Refactor authentication middleware"))
      (should (string-match-p "Detailed instructions for middleware refactor" (plist-get ctx :task-body)))
      (should (string-match-p "Refactor authentication middleware" rendered))
      (should (string-match-p "Detailed instructions" rendered))
      (should (string-match-p "Provide progress updates" rendered)))))

(ert-deftest agent-shell-workflow/implement-org-task-non-org-error ()
  "Test that extracting task outside org buffers raises an error."
  (require 'agent-shell-workflow-library)
  (with-temp-buffer
    (fundamental-mode)
    (insert "not an org file")
    (should-error (agent-shell-workflow-library--extract-org-task) :type 'user-error)))

(ert-deftest agent-shell-workflow/group-fix-ci-downloads-only-failing-repos ()
  "group-fix-ci downloads artifacts only for failing repos and skips passing ones."
  (let* ((tmp (make-temp-file "asw-group-fix-ci-" t))
         (repo-a (file-name-as-directory (expand-file-name "repo-a" tmp)))
         (repo-b (file-name-as-directory (expand-file-name "repo-b" tmp)))
         (agent-shell-workflow-repo-groups `((demo . (,repo-a ,repo-b)))))
    (make-directory repo-a t)
    (make-directory repo-b t)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--group-ci-repo-meta)
                   (lambda (dir _branch)
                     (let ((name (file-name-nondirectory (directory-file-name dir))))
                       (list :root (file-name-as-directory (expand-file-name dir))
                             :slug (concat "tychoish/" name)
                             :branch "main"
                             :head-sha "abc1234"))))
                  ((symbol-function 'agent-shell-workflow-library--fetch-runs)
                   (lambda (slug &optional _limit)
                     (if (equal slug "tychoish/repo-a")
                         '(((databaseId . 101) (headBranch . "main")
                            (headSha . "abc1234") (conclusion . "failure")))
                       '(((databaseId . 202) (headBranch . "main")
                          (headSha . "abc1234") (conclusion . "success"))))))
                  ((symbol-function 'agent-shell-workflow-library--shell)
                   (lambda (&rest args)
                     (cond
                      ((member "--log-failed" args)
                       "repo-a.el:10:1: Error: reference to free variable `foo'")
                      ((member "--json" args)
                       "{\"headBranch\":\"main\",\"jobs\":[{\"name\":\"test (31.1)\",\"conclusion\":\"failure\"}]}")
                      (t "Run #101 failed")))))
          (let* ((spec (agent-shell-workflow-get 'group-fix-ci))
                 (ctx (agent-shell-workflow-library--group-fix-ci-pre-op
                       (list :args (list :group 'demo :date "20261128"))))
                 (rendered (agent-shell-workflow-render
                            (agent-shell-workflow-spec-template spec) ctx))
                 (art (car (plist-get ctx :ci-group-artifacts))))
            (should spec)
            (should-not (agent-shell-workflow-spec-pre-op spec))
            (should (= (plist-get ctx :ci-group-failed-count) 1))
            (should (= (plist-get ctx :ci-group-healthy-count) 1))
            (should (file-exists-p (plist-get art :log-file)))
            (should (file-exists-p (plist-get art :jobs-file)))
            (should (file-exists-p (plist-get art :index-file)))
            (should (string-match-p "magit_dash_ci_fetch_artifacts" rendered))
            (should (string-match-p "tychoish/repo-a" (plist-get ctx :ci-group-report)))
            (should (string-match-p "test (31\\.1)" (plist-get ctx :ci-group-report)))
            (should (string-match-p "run-101-logs\\.txt" (plist-get ctx :ci-group-report)))
            (should (string-match-p "tychoish/repo-b" (plist-get ctx :ci-group-healthy)))
            ;; Raw log body is not inlined into the prompt.
            (should-not (string-match-p "reference to free variable" rendered))))
      (delete-directory tmp t))))

(ert-deftest agent-shell-workflow/group-fix-ci-skips-when-all-passing ()
  "group-fix-ci signals `agent-shell-workflow-skip' when every repo is green."
  (let* ((tmp (make-temp-file "asw-group-fix-ci-ok-" t))
         (repo-a (file-name-as-directory (expand-file-name "repo-a" tmp))))
    (make-directory repo-a t)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--group-ci-repo-meta)
                   (lambda (dir _branch)
                     (list :root (file-name-as-directory (expand-file-name dir))
                           :slug "tychoish/repo-a" :branch "main" :head-sha "abc1234")))
                  ((symbol-function 'agent-shell-workflow-library--fetch-runs)
                   (lambda (_slug &optional _limit)
                     '(((databaseId . 202) (headBranch . "main")
                        (headSha . "abc1234") (conclusion . "success"))))))
          (should-error
           (agent-shell-workflow-library--group-fix-ci-pre-op
            (list :repos (list repo-a)))
           :type 'agent-shell-workflow-skip))
      (delete-directory tmp t))))

(ert-deftest agent-shell-workflow/group-fix-ci-async-parallel-gather ()
  "group-fix-ci async path fetches runs and logs in two parallel waves."
  (let* ((tmp (make-temp-file "asw-group-fix-ci-async-" t))
         (repo-a (file-name-as-directory (expand-file-name "repo-a" tmp)))
         (repo-b (file-name-as-directory (expand-file-name "repo-b" tmp)))
         (waves 0)
         (result-ctx nil))
    (make-directory repo-a t)
    (make-directory repo-b t)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--group-ci-repo-meta)
                   (lambda (dir _branch)
                     (let ((name (file-name-nondirectory (directory-file-name dir))))
                       (list :root (file-name-as-directory (expand-file-name dir))
                             :slug (concat "tychoish/" name)
                             :branch "main"
                             :head-sha "def5678"))))
                  ((symbol-function 'agent-shell-workflow--gather-async)
                   (lambda (pairs cb &optional _dir)
                     (setq waves (1+ waves))
                     (funcall
                      cb
                      (seq-map
                       (lambda (p)
                         (let ((key (car p))
                               (cmd-args (cddr p)))
                           (cons key
                                 (cond
                                  ((member "list" cmd-args)
                                   (if (equal key repo-a)
                                       "[{\"databaseId\":303,\"headBranch\":\"main\",\"headSha\":\"def5678\",\"conclusion\":\"failure\"}]"
                                     "[{\"databaseId\":404,\"headBranch\":\"main\",\"headSha\":\"def5678\",\"conclusion\":\"success\"}]"))
                                  ((member "--log-failed" cmd-args)
                                   "FAILED test-foo")
                                  ((member "--json" cmd-args)
                                   "{\"headBranch\":\"main\",\"jobs\":[{\"name\":\"lint\",\"conclusion\":\"failure\"}]}")
                                  (t "Run #303 failed")))))
                       pairs)))))
          (agent-shell-workflow-library--group-fix-ci-pre-op
           (list :repos (list repo-a repo-b) :args (list :date "20261128"))
           (lambda (ctx) (setq result-ctx ctx)))
          (should (= waves 2))
          (should result-ctx)
          (should (= (plist-get result-ctx :ci-group-failed-count) 1))
          (should (= (plist-get result-ctx :ci-group-healthy-count) 1))
          (should (file-exists-p (plist-get (car (plist-get result-ctx :ci-group-artifacts)) :log-file))))
      (delete-directory tmp t))))

(ert-deftest agent-shell-workflow/dispatch-group-honors-spec-together ()
  "Specs with `:together t' default `dispatch-group' to a single `:repos' call."
  (should (agent-shell-workflow-spec-together (agent-shell-workflow-get 'group-fix-ci)))
  (should (agent-shell-workflow-spec-serial (agent-shell-workflow-get 'group-create-commit)))
  (should (agent-shell-workflow-spec-serial (agent-shell-workflow-get 'group-create-commit-series)))
  (asw-test/isolate
   (agent-shell-workflow-define test-together-spec
     :template "{{repos}}"
     :together t
     :variants ((sub :id test-together-spec-sub)))
   (let (calls)
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (_id &rest keys) (push keys calls) 'ok)))
       (agent-shell-workflow-dispatch-group 'test-together-spec-sub '("/tmp/a" "/tmp/b"))
       (should (= 1 (length calls)))
       (should (equal (plist-get (car calls) :repos) '("/tmp/a" "/tmp/b")))
       (setq calls nil)
       (agent-shell-workflow-dispatch-group 'test-together-spec '("/tmp/a" "/tmp/b") :together nil)
       (should (= 2 (length calls)))))))

(ert-deftest agent-shell-workflow/group-create-commit-skips-clean-repos ()
  "group-create-commit formats dirty repos and skips clean ones."
  (let* ((tmp (make-temp-file "asw-group-commit-" t))
         (repo-a (file-name-as-directory (expand-file-name "repo-a" tmp)))
         (repo-b (file-name-as-directory (expand-file-name "repo-b" tmp)))
         (agent-shell-workflow-repo-groups `((demo . (,repo-a ,repo-b)))))
    (make-directory repo-a t)
    (make-directory repo-b t)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
                   (lambda (&rest args)
                     (if (equal (file-truename default-directory) (file-truename repo-a))
                         (cond
                          ((member "status" args) " M a.el")
                          ((member "diff" args) "+change in a")
                          ((member "--oneline" args) "abc1234 feat: initial")
                          ((member "--abbrev-ref" args) "main")
                          (t ""))
                       ""))))
          (let* ((spec (agent-shell-workflow-get 'group-create-commit))
                 (series (agent-shell-workflow-get 'group-create-commit-series))
                 (ctx (agent-shell-workflow-library--group-create-commit-pre-op
                       '(:args (:group demo))))
                 (rendered-one (agent-shell-workflow-render
                                (agent-shell-workflow-spec-template spec) ctx))
                 (rendered-series (agent-shell-workflow-render
                                   (agent-shell-workflow-spec-template series) ctx)))
            (should-not (agent-shell-workflow-spec-pre-op spec))
            (should (= (plist-get ctx :commit-group-dirty-count) 1))
            (should (= (plist-get ctx :commit-group-clean-count) 1))
            (should (string-match-p "repo-a" (plist-get ctx :commit-group-report)))
            (should (string-match-p "\\+change in a" (plist-get ctx :commit-group-report)))
            (should (string-match-p "repo-b" (plist-get ctx :commit-group-clean)))
            (should (string-match-p "magit_dash_git_context" rendered-one))
            (should (string-match-p "magit_dash_git_context" rendered-series))
            (should (string-match-p "Create one git commit in each dirty repository" rendered-one))
            (should (string-match-p "logical series of commits" rendered-series))))
      (delete-directory tmp t))))

(ert-deftest agent-shell-workflow/group-create-commit-skips-when-all-clean ()
  "group-create-commit signals `agent-shell-workflow-skip' when all repos are clean."
  (let* ((tmp (make-temp-file "asw-group-commit-ok-" t))
         (repo-a (file-name-as-directory (expand-file-name "repo-a" tmp))))
    (make-directory repo-a t)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow-library--git-output)
                   (lambda (&rest _) "")))
          (should-error
           (agent-shell-workflow-library--group-create-commit-pre-op
            (list :repos (list repo-a)))
           :type 'agent-shell-workflow-skip))
      (delete-directory tmp t))))

(ert-deftest agent-shell-workflow/group-create-commit-async-two-waves ()
  "group-create-commit async path runs status/diff first, then log/branch only for dirty repos."
  (let* ((tmp (make-temp-file "asw-group-commit-async-" t))
         (repo-a (file-name-as-directory (expand-file-name "repo-a" tmp)))
         (repo-b (file-name-as-directory (expand-file-name "repo-b" tmp)))
         (waves 0)
         (wave2-keys nil)
         (result-ctx nil))
    (make-directory repo-a t)
    (make-directory repo-b t)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-workflow--gather-async)
                   (lambda (pairs cb &optional _dir)
                     (setq waves (1+ waves))
                     (when (= waves 2)
                       (setq wave2-keys (mapcar #'car pairs)))
                     (funcall
                      cb
                      (seq-map
                       (lambda (p)
                         (let* ((key (car p))
                                (root (car key))
                                (kind (cdr key)))
                           (cons key
                                 (cond
                                  ((and (equal root repo-a) (eq kind :status)) " M a.el")
                                  ((and (equal root repo-a) (eq kind :diff)) "+diff")
                                  ((and (equal root repo-a) (eq kind :log)) "abc fix: one")
                                  ((and (equal root repo-a) (eq kind :branch)) "feat/x")
                                  (t "")))))
                       pairs)))))
          (agent-shell-workflow-library--group-create-commit-pre-op
           (list :repos (list repo-a repo-b))
           (lambda (ctx) (setq result-ctx ctx)))
          (should (= waves 2))
          (should (= (plist-get result-ctx :commit-group-dirty-count) 1))
          (should (= (plist-get result-ctx :commit-group-clean-count) 1))
          (should-not (seq-some (lambda (k) (equal (car k) repo-b)) wave2-keys))
          (should (string-match-p "feat/x" (plist-get result-ctx :commit-group-report))))
      (delete-directory tmp t))))

(ert-deftest agent-shell-workflow/select-dispatches-together-workflow-across-repos ()
  "Selecting a `:together t' workflow from `agent-shell-workflow-select' reads repos."
  (let ((spec (agent-shell-workflow-get 'group-create-commit-series)))
    (asw-test/isolate
     (let ((agent-shell-workflow-repo-groups '((elisp . ("/tmp/r1" "/tmp/r2"))))
           dispatched)
       (cl-letf (((symbol-function 'agent-shell-workflow-read) (lambda (&rest _) spec))
                 ((symbol-function 'completing-read-multiple)
                  (lambda (&rest _) '("@elisp" "/tmp/r3")))
                 ((symbol-function 'agent-shell-workflow-dispatch-group)
                  (lambda (id repos &rest keys)
                    (setq dispatched (list id repos keys)))))
         (agent-shell-workflow-select)
         (should (equal dispatched
                        (list 'group-create-commit-series
                              (list (expand-file-name "/tmp/r1")
                                    (expand-file-name "/tmp/r2")
                                    (expand-file-name "/tmp/r3"))
                              nil))))))))

(ert-deftest agent-shell-workflow/dispatch-group-serial-chains-via-queue ()
  "Serial group dispatch queues per-repo shells, skips clean ones, and unblocks on done."
  (let ((spec (copy-sequence
               (agent-shell-workflow-get 'group-create-commit-series))))
    (setf (agent-shell-workflow-spec-pre-op spec)
          #'agent-shell-workflow-library--group-create-commit-pre-op)
    (asw-test/with-repo-dirs (dir-a dir-clean dir-b)
      (asw-test/isolate
       (setf (map-elt agent-shell-workflow-registry 'group-create-commit-series) spec)
       (let* ((buf-a (generate-new-buffer "asw-serial-a"))
            (buf-b (generate-new-buffer "asw-serial-b"))
            (items (make-hash-table :test #'equal))
            (counter 0)
            (dispatched-bufs nil))
       (unwind-protect
           (cl-letf (((symbol-function 'agent-shell-workflow--shell-buffers)
                      (lambda (dir &rest _)
                        (let ((c (file-truename dir)))
                          (cond
                           ((equal c (file-truename dir-a)) (list buf-a))
                           ((equal c (file-truename dir-b)) (list buf-b))
                           (t nil)))))
                     ((symbol-function 'agent-shell-workflow-library--git-output)
                      (lambda (&rest args)
                        (if (equal (file-truename default-directory) (file-truename dir-clean))
                            ""
                          (cond
                           ((member "status" args) " M x.el")
                           ((member "diff" args) "+change")
                           ((member "--oneline" args) "abc feat: x")
                           ((member "--abbrev-ref" args) "main")
                           (t "")))))
                     ((symbol-function 'agent-shell-workflow--gather-async)
                      (lambda (pairs cb &optional _dir)
                        (funcall
                         cb
                         (seq-map
                          (lambda (p)
                            (let* ((key (car p))
                                   (root (car key))
                                   (kind (cdr key)))
                              (cons key
                                    (if (equal (file-truename root) (file-truename dir-clean))
                                        ""
                                      (pcase kind
                                        (:status " M x.el")
                                        (:diff "+change")
                                        (:log "abc feat: x")
                                        (:branch "main")
                                        (_ ""))))))
                          pairs))))
                     ((symbol-function 'agent-shell-queue-enqueue-with-spec)
                      (lambda (&rest kargs)
                        (setq counter (1+ counter))
                        (let ((item (agent-shell-queue--make-item
                                     (plist-get kargs :args) nil
                                     (plist-get kargs :kind)))
                              (buf (plist-get kargs :buffer)))
                          (setf (agent-shell-queue-item-id item) (format "q%d" counter))
                          (when (plist-get kargs :dependencies)
                            (setf (agent-shell-queue-item-status item) 'blocked.dep))
                          (puthash (agent-shell-queue-item-id item) (cons (buffer-name buf) item) items)
                          item)))
                     ((symbol-function 'agent-shell-queue--enqueue-args)
                      (lambda (args kind buf)
                        (setq counter (1+ counter))
                        (let ((item (agent-shell-queue--make-item args nil kind)))
                          (setf (agent-shell-queue-item-id item) (format "q%d" counter))
                          (puthash (agent-shell-queue-item-id item) (cons (buffer-name buf) item) items)
                          item)))
                     ((symbol-function 'agent-shell-queue--item-by-id)
                      (lambda (id) (gethash id items)))
                     ((symbol-function 'agent-shell-queue-set-item-status)
                      (lambda (item status)
                        (setf (agent-shell-queue-item-status item) status)))
                     ((symbol-function 'agent-shell-queue--save) #'ignore)
                     ((symbol-function 'agent-shell-queue--refresh-buffer) #'ignore)
                     ((symbol-function 'agent-shell-queue--send-next-for-buffer)
                      (lambda (buf) (push (buffer-name buf) dispatched-bufs))))
             (let ((res (agent-shell-workflow-dispatch-group
                         'group-create-commit-series (list dir-a dir-clean dir-b))))
               (should (= (length res) 3))
               (should (equal (cdr (assoc dir-a res)) "q1"))
               (should (null (cdr (assoc dir-clean res))))
               (should (equal (cdr (assoc dir-b res)) "q2"))
               ;; Item 1 is active and immediately scheduled for buf-a.
               (let* ((item1 (cdr (gethash "q1" items)))
                      (parsed (read (agent-shell-queue-item-args item1))))
                 (should (eq (agent-shell-queue-item-status item1) 'active))
                 (should (eq (plist-get parsed :workflow-id) 'group-create-commit-series))
                 (should-not (plist-member (plist-get parsed :ctx) :on-skip)))
               (should (equal dispatched-bufs (list (buffer-name buf-a))))
               ;; Item 2 is blocked.dep with durable :dependencies on Item 1.
               (let* ((item2 (cdr (gethash "q2" items)))
                      (parsed2 (read (agent-shell-queue-item-args item2)))
                      (deps (plist-get (plist-get parsed2 :ctx) :dependencies)))
                 (should (eq (agent-shell-queue-item-status item2) 'blocked.dep))
                 (should (equal deps '((:id "q1" :on :success)))))))
         (kill-buffer buf-a)
         (kill-buffer buf-b)))))))

(ert-deftest agent-shell-workflow/queue-target-bypasses-debounce-and-dispatches-idle ()
  "Explicit :queue target does not drop rapid repeats and triggers idle dispatch."
  (asw-test/isolate
   (let* ((buf (generate-new-buffer "asw-queue-idle"))
          (enqueued 0)
          (sent 0)
          (agent-shell-workflow-debounce-interval 60.0))
     (agent-shell-workflow-define test-queue-rapid
       :template "run {{args.n}}"
       :target :queue)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-workflow--shell-buffers)
                    (lambda (&rest _) (list buf)))
                   ((symbol-function 'agent-shell-workflow--buffer-busy-p)
                    (lambda (_) nil))
                   ((symbol-function 'agent-shell-queue--enqueue-args)
                    (lambda (_args _kind target-buf)
                      (should (eq target-buf buf))
                      (setq enqueued (1+ enqueued))
                      (agent-shell-queue--make-item "x" nil 'workflow)))
                   ((symbol-function 'agent-shell-queue--send-next-for-buffer)
                    (lambda (b)
                      (should (eq b buf))
                      (setq sent (1+ sent)))))
           (agent-shell-workflow-dispatch 'test-queue-rapid :args '(:n "1") :context-dir "/tmp")
           (agent-shell-workflow-dispatch 'test-queue-rapid :args '(:n "2") :context-dir "/tmp")
           (should (= enqueued 2))
           (should (= sent 2)))
       (kill-buffer buf)))))

(ert-deftest agent-shell-workflow/dispatch-group-iterate-continues-on-skip-or-error ()
  "Iterate group dispatch does not drop remaining repos when one skips or errors."
  (asw-test/isolate
   (let (seen)
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (_id &rest keys)
                  (let ((dir (plist-get keys :context-dir)))
                    (push dir seen)
                    (cond
                     ((equal dir "/tmp/skip") (agent-shell-workflow-skip "clean"))
                     ((equal dir "/tmp/err") (user-error "boom"))
                     (t 'ok))))))
       (let ((res (agent-shell-workflow-dispatch-group
                   'x '("/tmp/skip" "/tmp/err" "/tmp/ok") :together nil :serial nil)))
         (should (equal (nreverse seen) '("/tmp/skip" "/tmp/err" "/tmp/ok")))
         (should (equal res '(("/tmp/skip" . nil) ("/tmp/err" . nil) ("/tmp/ok" . ok)))))))))

(ert-deftest agent-shell-workflow/sanitize-for-serialization-strips-closures-and-cycles ()
  "Serialization sanitizer strips closures/cycles while keeping symbols and DAGs."
  (let* ((rec-fn (letrec ((self (lambda () (funcall self)))) self))
         (compiled-fn (byte-compile (lambda (x) x)))
         (emacs29-env (list (cons 'x 1)))
         (emacs29-closure (list 'closure emacs29-env '(_reason) 'x))
         (shared (list 'a 'b))
         (cyclic-list (list 1 2))
         (cyclic-vec (vector 'v nil)))
    (setcdr emacs29-env (list (cons 'step emacs29-closure)))
    (setcdr (cdr cyclic-list) cyclic-list)
    (aset cyclic-vec 1 cyclic-vec)
    (let* ((input (list :shell-reuse 'always
                        :rec-fn rec-fn
                        :compiled-fn compiled-fn
                        :e29-fn emacs29-closure
                        :shared (list shared shared)
                        :cyclic-list cyclic-list
                        :cyclic-vec cyclic-vec))
           (sanitized (agent-shell-workflow--sanitize-for-serialization input))
           (roundtrip (read (prin1-to-string sanitized))))
      (should (eq (plist-get roundtrip :shell-reuse) 'always))
      (should (null (plist-get roundtrip :rec-fn)))
      (should (null (plist-get roundtrip :compiled-fn)))
      (if (functionp emacs29-closure)
          (should (null (plist-get roundtrip :e29-fn)))
        (should (listp (plist-get roundtrip :e29-fn))))
      (should (equal (plist-get roundtrip :shared) '((a b) (a b))))
      (should (equal (plist-get roundtrip :cyclic-list) '(1 2)))
      (should (equal (plist-get roundtrip :cyclic-vec) [v []])))))

(ert-deftest agent-shell-workflow/merge-ctx-strips-transient-on-skip ()
  "Merging workflow contexts drops transient `:on-skip' callbacks."
  (let* ((base (list :a 1 :on-skip #'ignore))
         (updates (list :b 2 :on-skip #'ignore))
         (merged (agent-shell-workflow--merge-ctx base updates)))
    (should (equal merged '(:a 1 :b 2)))
    (should (plist-member base :on-skip))
    (should (plist-member updates :on-skip))))

(ert-deftest agent-shell-workflow/unified-asq-history-and-submit-nil ()
  "Idle dispatch and :submit nil record ASQ items when real ASQ is loaded."
  (skip-unless (fboundp 'agent-shell-queue-enqueue-with-spec))
  (asw-test/isolate
    (let* ((buf (generate-new-buffer "*asw-unified-buf*"))
           (inserted nil))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-insert)
                     (lambda (&rest args) (push args inserted))))
            (agent-shell-workflow-define unified-wf
              :template "Task: {{args.name}}"
              :target :session-reuse)
            ;; 1. Idle synchronous dispatch creates running ASQ item & inserts in same turn
            (agent-shell-workflow-dispatch 'unified-wf
                                           :args '(:name "sync")
                                           :target buf
                                           :submit t)
            (let ((items (cdr (assoc (buffer-name buf)
                                     (agent-shell-queue-store-items agent-shell-queue--store)))))
              (should (= 1 (length items)))
              (should (eq 'running (agent-shell-queue-item-status (car items))))
              (should (equal "Task: sync" (plist-get (car inserted) :text))))
            ;; 2. :submit nil inserts without submitting and marks item done with outcome 'inserted
            (agent-shell-workflow-dispatch 'unified-wf
                                           :args '(:name "draft")
                                           :target buf
                                           :submit nil
                                           :no-debounce t)
            (let ((items (cdr (assoc (buffer-name buf)
                                     (agent-shell-queue-store-items agent-shell-queue--store)))))
              (should (= 2 (length items)))
              (let ((second (nth 1 items)))
                (should (eq 'done (agent-shell-queue-item-status second)))
                (should (eq 'inserted (agent-shell-queue-item-outcome second))))))
        (kill-buffer buf)))))

(ert-deftest agent-shell-workflow/target-candidates-flat-acr-options ()
  "Flattened ACR target list includes foreground, background, and queue+dep."
  (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () nil))
            ((symbol-function 'agent-shell-workflow--project-buffers) (lambda (_) nil)))
    (let ((candidates (agent-shell-workflow--target-candidates "/mock/repo" t)))
      (should (seq-some (lambda (c) (equal (cddr c) '(:session-new :display :foreground)))
                        candidates))
      (should (seq-some (lambda (c) (equal (cddr c) '(:session-new :display :background)))
                        candidates))
      (should (seq-some (lambda (c) (eq (cddr c) :queue)) candidates)))))

(ert-deftest agent-shell-workflow/diff-review-remediate-post-op-arity-and-tools ()
  "Review workflows use MCP tools and post-op accepts the 3-arg signature."
  (let ((remediate (agent-shell-workflow-get 'diff-review-remediate))
        (draft (agent-shell-workflow-get 'review-draft-pass))
        (mp-commit (agent-shell-workflow-get 'multi-package-commit))
        (mp-ci (agent-shell-workflow-get 'multi-package-fix-ci)))
    (should-not (agent-shell-workflow-spec-pre-op remediate))
    (should-not (agent-shell-workflow-spec-pre-op draft))
    (should-not (agent-shell-workflow-spec-pre-op mp-commit))
    (should-not (agent-shell-workflow-spec-pre-op mp-ci))
    (should (string-match-p "magit_dash_review_context"
                            (agent-shell-workflow-spec-template remediate)))
    (should (string-match-p "magit_dash_review_reply"
                            (agent-shell-workflow-spec-template remediate)))
    (should-not (string-match-p "emacsclient"
                                (agent-shell-workflow-spec-template remediate)))
    (should (string-match-p "magit_dash_review_context"
                            (agent-shell-workflow-spec-template draft)))
    (should (string-match-p "magit_dash_git_context"
                            (agent-shell-workflow-spec-template mp-commit)))
    (should (string-match-p "magit_dash_ci_fetch_artifacts"
                            (agent-shell-workflow-spec-template mp-ci)))
    (should (eq :done
                (agent-shell-workflow-library--diff-review-remediate-post-op
                 nil '(:args (:review-file "/nonexistent/review.json")) "ok")))))

(ert-deftest agent-shell-workflow/dispatch-group-serial-cancel-aborts-before-enqueue ()
  "Cancelling target selection in serial mode aborts before any side effects."
  (asw-test/with-repo-dirs (dir-a dir-b)
    (asw-test/isolate
     (let ((pre-ran nil)
           (args-ran nil)
           (enqueued nil)
           (created nil)
           (prompts 0))
       (agent-shell-workflow-define test-serial-cancel
         :template "{{repos}}"
         :serial t
         :target :session-reuse
         :pre-op (lambda (ctx) (setq pre-ran t) ctx))
       (cl-letf (((symbol-function 'agent-shell-workflow--shell-buffers)
                  (lambda (&rest _) nil))
                 ((symbol-function 'y-or-n-p)
                  (lambda (&rest _)
                    (setq prompts (1+ prompts))
                    (= prompts 1)))
                 ((symbol-function 'agent-shell-workflow--collect-args)
                  (lambda (&rest _) (setq args-ran t) nil))
                 ((symbol-function 'agent-shell-workflow--call-create-shell)
                  (lambda (&rest _) (setq created t) nil))
                 ((symbol-function 'agent-shell-workflow--enqueue-for-buffer)
                  (lambda (&rest _) (setq enqueued t) nil)))
         (should-error
          (agent-shell-workflow-dispatch-group
           'test-serial-cancel (list dir-a dir-b))
          :type 'agent-shell-workflow-cancel)
         (should (= prompts 2))
         (should-not args-ran)
         (should-not pre-ran)
         (should-not created)
         (should-not enqueued))))))

(ert-deftest agent-shell-workflow/dispatch-group-serial-honors-target-ask ()
  "Serial group dispatch honors `:target :ask' instead of ignoring `:target'."
  (asw-test/with-repo-dirs (dir-a dir-b)
    (asw-test/isolate
     (let* ((buf-a (generate-new-buffer "asw-ask-a"))
            (buf-b (generate-new-buffer "asw-ask-b"))
            (picked nil)
            (enqueued nil))
       (agent-shell-workflow-define test-serial-ask
         :template "{{repos}}"
         :serial t
         :shell-reuse always
         :target :session-reuse)
       (unwind-protect
           (cl-letf (((symbol-function 'agent-shell-workflow--pick-dispatch-target)
                      (lambda (dir &rest _)
                        (push dir picked)
                        (if (equal (file-truename dir) (file-truename dir-a))
                            buf-a
                          buf-b)))
                     ((symbol-function 'agent-shell-workflow--enqueue-for-buffer)
                      (lambda (_spec ctx buf _submit _status)
                        (push (cons (plist-get ctx :context-dir) buf) enqueued)
                        'ok)))
             (agent-shell-workflow-dispatch-group
              'test-serial-ask (list dir-a dir-b) :target :ask)
             (should (equal (nreverse picked) (list dir-a dir-b)))
             (should (equal (nreverse enqueued)
                            (list (cons dir-a buf-a) (cons dir-b buf-b)))))
         (kill-buffer buf-a)
         (kill-buffer buf-b))))))

(ert-deftest agent-shell-workflow/dispatch-group-serial-clears-idle-first-repo-only ()
  "Serial dispatch clears an idle reused shell only when unblocked by deps."
  (asw-test/with-repo-dirs (dir-a dir-b)
    (asw-test/isolate
     (let* ((buf-a (generate-new-buffer "asw-clr-a"))
            (buf-b (generate-new-buffer "asw-clr-b"))
            (cleared nil)
            (counter 0))
       (agent-shell-workflow-define test-serial-clear
         :template "{{repos}}"
         :serial t
         :shell-reuse always
         :clear t
         :target :session-reuse)
       (unwind-protect
           (cl-letf (((symbol-function 'agent-shell-workflow--shell-buffers)
                      (lambda (dir &rest _)
                        (if (equal (file-truename dir) (file-truename dir-a))
                            (list buf-a)
                          (list buf-b))))
                     ((symbol-function 'agent-shell-workflow--fresh-shell-p)
                      (lambda (_) nil))
                     ((symbol-function 'agent-shell-workflow--buffer-busy-p)
                      (lambda (_) nil))
                     ((symbol-function 'agent-shell-workflow--maybe-clear-reused-buffer)
                      (lambda (buf _spec) (push buf cleared) t))
                     ((symbol-function 'agent-shell-queue-enqueue-with-spec)
                      (lambda (&rest kargs)
                        (setq counter (1+ counter))
                        (let ((item (agent-shell-queue--make-item
                                     (plist-get kargs :args) nil
                                     (plist-get kargs :kind))))
                          (setf (agent-shell-queue-item-id item) (format "c%d" counter))
                          item)))
                     ((symbol-function 'agent-shell-queue--save) #'ignore)
                     ((symbol-function 'agent-shell-queue--refresh-buffer) #'ignore)
                     ((symbol-function 'agent-shell-queue--send-next-for-buffer) #'ignore))
             (agent-shell-workflow-dispatch-group 'test-serial-clear (list dir-a dir-b))
             (should (equal cleared (list buf-a))))
         (kill-buffer buf-a)
         (kill-buffer buf-b))))))

(ert-deftest agent-shell-workflow/dispatch-group-iterate-propagates-cancel ()
  "Iterate group dispatch stops immediately on `agent-shell-workflow-cancel'."
  (asw-test/isolate
   (let (seen)
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (_id &rest keys)
                  (let ((dir (plist-get keys :context-dir)))
                    (push dir seen)
                    (signal 'agent-shell-workflow-cancel
                            '("Aborted: cancelled shell selection"))))))
       (should-error
        (agent-shell-workflow-dispatch-group
         'x '("/tmp/first" "/tmp/second") :together nil :serial nil)
        :type 'agent-shell-workflow-cancel)
       (should (equal seen '("/tmp/first")))))))

(ert-deftest agent-shell-workflow/dispatch-group-empty-and-group-arg ()
  "Empty group returns nil; symbol group forwards `:group' when declared."
  (asw-test/isolate
   (agent-shell-workflow-define test-grp-arg
     :args ((group :prompt "Group: " :type symbol :optional t))
     :template "{{args.group}}: {{repos}}"
     :together t)
   (let (captured)
     (cl-letf (((symbol-function 'agent-shell-workflow-dispatch)
                (lambda (_id &rest keys)
                  (setq captured keys)
                  'ok)))
       (let ((agent-shell-workflow-repo-groups '((empty) (demo . ("/tmp/r1")))))
         (should (null (agent-shell-workflow-dispatch-group 'test-grp-arg '())))
         (should-not captured)
         (agent-shell-workflow-dispatch-group 'test-grp-arg 'demo)
         (should (eq (plist-get (plist-get captured :args) :group) 'demo))
         (agent-shell-workflow-dispatch-group 'test-grp-arg 'demo :args '(:group custom))
         (should (eq (plist-get (plist-get captured :args) :group) 'custom)))))))

(ert-deftest agent-shell-workflow/group-templates-render-repos ()
  "group-create-commit, its series variant, and group-fix-ci render `{{repos}}'."
  (let* ((ctx '(:repos ("/tmp/repo-a/" "/tmp/repo-b/") :args (:branch "main")))
         (commit (agent-shell-workflow-render
                  (agent-shell-workflow-spec-template
                   (agent-shell-workflow-get 'group-create-commit))
                  ctx))
         (series (agent-shell-workflow-render
                  (agent-shell-workflow-spec-template
                   (agent-shell-workflow-get 'group-create-commit-series))
                  ctx))
         (fix-ci (agent-shell-workflow-render
                  (agent-shell-workflow-spec-template
                   (agent-shell-workflow-get 'group-fix-ci))
                  ctx)))
    (dolist (text (list commit series fix-ci))
      (should (string-match-p "/tmp/repo-a/" text))
      (should (string-match-p "/tmp/repo-b/" text)))
    (should (string-match-p "logical series of commits" series))))

(ert-deftest agent-shell-workflow/fix-ci-group-passes-group-arg ()
  "`agent-shell-workflow-fix-ci-group' forwards `:group' in `:args'."
  (let (captured)
    (cl-letf (((symbol-function 'agent-shell-workflow-dispatch-group)
               (lambda (id group &rest keys)
                 (setq captured (list id group keys)))))
      (agent-shell-workflow-fix-ci-group 'elisp "feat/x")
      (should (eq (car captured) 'group-fix-ci))
      (should (eq (cadr captured) 'elisp))
      (should (equal (plist-get (caddr captured) :args)
                     '(:group elisp :branch "feat/x"))))))

(ert-deftest agent-shell-workflow/pick-dispatch-target-quit-aborts ()
  "C-g during shell selection signals `quit' instead of picking default."
  (let ((buf (generate-new-buffer "*asw-quit-target*")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list buf)))
                  ((symbol-function 'agent-shell-workflow--project-buffers)
                   (lambda (_dir) (list buf)))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) (signal 'quit nil))))
          (should (eq 'quit
                      (condition-case nil
                          (progn
                            (agent-shell-workflow--pick-dispatch-target "/mock/dir")
                            nil)
                        (quit 'quit)))))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/pick-dispatch-target-empty-input-cancels ()
  "Empty input from shell selection signals `agent-shell-workflow-cancel'."
  (let ((buf (generate-new-buffer "*asw-empty-target*")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list buf)))
                  ((symbol-function 'agent-shell-workflow--project-buffers)
                   (lambda (_dir) (list buf)))
                  ((symbol-function 'annotated-completing-read)
                   (lambda (&rest _) "")))
          (should-error
           (agent-shell-workflow--pick-dispatch-target "/mock/dir")
           :type 'agent-shell-workflow-cancel))
      (kill-buffer buf))))

(ert-deftest agent-shell-workflow/dispatch-quit-during-shell-selection-aborts ()
  "Quit during shell selection aborts dispatch before side effects or debounce."
  (asw-test/isolate
   (let ((buf (generate-new-buffer "*asw-dispatch-quit*"))
         (args-ran nil)
         (pre-ran nil)
         (created nil)
         (inserted nil)
         (agent-shell-workflow-debounce-interval 60.0))
     (agent-shell-workflow-define test-quit-abort
       :template "Hello"
       :target :ask
       :pre-op (lambda (ctx) (setq pre-ran t) ctx))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-buffers)
                    (lambda () (list buf)))
                   ((symbol-function 'agent-shell-workflow--project-buffers)
                    (lambda (_dir) (list buf)))
                   ((symbol-function 'completing-read)
                    (lambda (&rest _) (signal 'quit nil)))
                   ((symbol-function 'agent-shell-workflow--collect-args)
                    (lambda (&rest _) (setq args-ran t) nil))
                   ((symbol-function 'agent-shell-workflow--call-create-shell)
                    (lambda (&rest _) (setq created t) nil))
                   ((symbol-function 'agent-shell-insert)
                    (lambda (&rest _) (setq inserted t) nil)))
           (should (eq 'quit
                       (condition-case nil
                           (progn
                             (agent-shell-workflow-dispatch 'test-quit-abort
                                                            :context-dir "/mock/dir")
                             nil)
                         (quit 'quit))))
           (should-not args-ran)
           (should-not pre-ran)
           (should-not created)
           (should-not inserted)
           (should (zerop (map-length
                           agent-shell-workflow--in-flight-dispatches))))
       (kill-buffer buf)))))

(ert-deftest agent-shell-workflow/dispatch-group-quit-aborts-all-modes ()
  "Quit during shell selection aborts both iterate and serial group dispatch."
  (asw-test/with-repo-dirs (dir-a dir-b)
    (asw-test/isolate
     (let ((seen-iter nil)
           (seen-serial nil)
           (buf (generate-new-buffer "*asw-group-quit*")))
       (agent-shell-workflow-define test-grp-quit
         :template "{{repos}}"
         :target :ask)
       (unwind-protect
           (progn
             (cl-letf (((symbol-function 'agent-shell-buffers)
                        (lambda () (list buf)))
                       ((symbol-function 'agent-shell-workflow--project-buffers)
                        (lambda (_dir) (list buf)))
                       ((symbol-function 'completing-read)
                        (lambda (&rest _)
                          (push 'prompt seen-iter)
                          (signal 'quit nil))))
               (should (eq 'quit
                           (condition-case nil
                               (progn
                                 (agent-shell-workflow-dispatch-group
                                  'test-grp-quit (list dir-a dir-b)
                                  :serial nil :together nil)
                                 nil)
                             (quit 'quit))))
               (should (= (length seen-iter) 1)))
             (cl-letf (((symbol-function 'agent-shell-buffers)
                        (lambda () (list buf)))
                       ((symbol-function 'agent-shell-workflow--project-buffers)
                        (lambda (_dir) (list buf)))
                       ((symbol-function 'completing-read)
                        (lambda (&rest _)
                          (push 'prompt seen-serial)
                          (signal 'quit nil))))
               (should (eq 'quit
                           (condition-case nil
                               (progn
                                 (agent-shell-workflow-dispatch-group
                                  'test-grp-quit (list dir-a dir-b)
                                  :serial t :together nil)
                                 nil)
                             (quit 'quit))))
               (should (= (length seen-serial) 1))))
         (kill-buffer buf))))))

(provide 'test-agent-shell-workflow)

;;; test-agent-shell-workflow.el ends here
