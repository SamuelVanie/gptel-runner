;;; gptel-runner-flow.el --- Workflow AST and interpreter -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Constructors, validation, and continuation-based execution for runner
;; workflow nodes.

;;; Code:

(require 'cl-lib)
(require 'gptel-runner-core)
(require 'gptel-runner-discussion)
(require 'gptel-runner-output)

(declare-function gptel-runner-gptel-manual-feedback-p "gptel-runner-gptel")

(defvar gptel-runner--defer-run-start nil
  "Optional predicate taking a run and deferring its initial dispatch.
The caller must invoke `gptel-runner--start-execution' after the deferral
ends if the run is still running.")

(defun gptel-runner--make-node (kind properties &optional children)
  "Create a KIND node with PROPERTIES and CHILDREN, allocating an ID if needed."
  (let ((id (plist-get properties :id)))
    (gptel-runner-node-create
     :kind kind :properties properties :children children :generated-id-p (null id)
     :id (or id (intern (gptel-runner--id (symbol-name kind)))))))

(defun gptel-runner-agent-step (&rest properties)
  "Return an agent node described by PROPERTIES.
Required keys are `:agent' and `:prompt'.  Optional `:id', `:save-as',
`:retries', `:parser', `:validator', `:repair-invalid', `:pause-after',
`:workspace', `:completion', and `:context' customize its execution.
Completion defaults to `handoff'; use `response' for a plain-text result.
A non-nil `:pause-after'
holds a successful response for human feedback before completing the node.
`:workspace' selects an existing directory, relative to the run workspace
or absolute.  Omitted or
nil values inherit the workspace passed to `gptel-runner-start'."
  (gptel-runner--make-node 'agent properties))

(defun gptel-runner-elisp-step (&rest properties)
  "Return an Elisp node described by PROPERTIES.
`:function' is required and receives (RUN NODE).  Its return value, including
nil, is the node output; `:save-as' stores it on the run blackboard.
With `:async t', the function instead receives (RUN NODE RESOLVE REJECT).
Call RESOLVE with the output or REJECT with error data.  Return nil or a
cleanup function accepting a reason: succeeded, failed, cancelled, paused,
or timeout.  Cleanup runs once; late or duplicate callbacks are ignored.
Inline completion is deferred until the function returns its cleanup.
Optional `:timeout' is a positive number of seconds per attempt, starting
at admission.  Expiry fails the step with `:type' elisp-timeout.
Optional `:id', `:workspace', `:workspace-mode' (read or write), and `:retries'
customize execution.  Startup and cleanup run in temporary buffers with
`default-directory' set to the node workspace.  Write steps require
`:allow-writes t' and share workspace locks with agent steps.
Errors and rejections fail the step; `:retries' permits additional attempts,
including after timeout.  Pause stops work; resume starts a fresh attempt.
Timers cannot preempt Lisp that does not yield to Emacs.
Elisp steps consume concurrency slots but no agent-call or request budget."
  (gptel-runner--make-node 'elisp properties))

(defun gptel-runner-sequence (&rest arguments)
  "Return a fail-fast sequence described by ARGUMENTS.
Leading keyword/value pairs set properties such as `:id' and inherited
`:context'; the remaining arguments are child nodes."
  (let (properties)
    (while (keywordp (car arguments))
      (let ((key (pop arguments)))
        (unless arguments (error "Missing value for %S" key))
        (setq properties (plist-put properties key (pop arguments)))))
    (when (and (plist-member properties :id)
               (null (plist-get properties :id)))
      (user-error "Sequence :id cannot be nil"))
    (gptel-runner--make-node 'sequence properties arguments)))

(defun gptel-runner-branch (&rest properties)
  "Return a predicate branch described by PROPERTIES.
Use `:predicate' (or `:if'), `:then', `:else', and optional `:id'.  A
`:context' value is inherited by the selected subtree.  Once selected, the
arm is retained across pause/resume and checkpoint retries.  Starting a fresh
execution of the subtree evaluates the predicate again."
  (gptel-runner--make-node
   'branch properties (delq nil (list (plist-get properties :then)
                                      (plist-get properties :else)))))

(defun gptel-runner-repeat-until (&rest properties)
  "Return a bounded repeat node described by PROPERTIES.
The node requires `:body' and a positive `:max'.  `:until', `:stop-when', and
`:progress-key' are functions accepting the current run.  Check `:until' on
fresh entry and after completed iterations.  An interrupted iteration resumes
its body before checking `:until' again.  `:collect-keys' and
`:save-history-as' retain ordered per-iteration blackboard snapshots.
`:context' is inherited by every agent call in the body."
  (gptel-runner--make-node 'repeat properties (list (plist-get properties :body))))

(defun gptel-runner-try (&rest properties)
  "Return a recovery node described by PROPERTIES.
`:body' is required; provide at least one of `:catch' and `:finally'.
All three are workflow nodes.  `:catch' runs when the body fails, after its
own retries are exhausted.  `:catch-states' defaults to (failed) and may
also include blocked and stalled.  A successful handler recovers the try.
`:error-as' saves the body outcome as (:node ID :state STATE :value VALUE)
before recovery or cleanup.  It is nil when the body succeeds.
`:finally' runs after the body and any handler.  Successful cleanup preserves
their outcome; unsuccessful cleanup replaces it.  `:save-as' saves the
successful body or handler value, never the cleanup value.
Cancellation and run duration expiry stop execution immediately, including
cleanup.  Pausing checkpoints the current phase for later resumption.
Optional `:id' and inherited `:context' work as on other composite nodes."
  (gptel-runner--make-node
   'try properties (delq nil (list (plist-get properties :body)
                                   (plist-get properties :catch)
                                   (plist-get properties :finally)))))

(defun gptel-runner-finalize (&rest properties)
  "Return a run finalization wrapper described by PROPERTIES.
This node must be the workflow root.  `:body' and `:finally' are required
workflow nodes.  The finalizer runs after success, ordinary failure, and
blocked or stalled outcomes.  `:on-budget-exhausted' defaults to `defer':
when the body needs a run or repeat limit extended, fail the run immediately
and skip the finalizer.  Extending the run makes the finalizer eligible again
for the next body outcome.  Use `finalize' to publish partial results even
when the body exhausts a limit.
The finalizer shares the same run and blackboard.
It has its own required positive finite `:max-duration', plus finite
`:max-calls' and `:max-requests' allowances, each defaulting to 1 (0 is valid).
`:on-cancel' is `skip' by default; `finalize' explicitly enables finalization
after cancellation.  Cancelling during finalization always stops it.
The run retains the body's terminal outcome, even if finalization fails.
Inspect `gptel-runner-finalization-outcome' for both outcomes and accounting.
The terminal callback runs after finalization.  Pause/resume checkpoints the
current phase.  Timers cannot preempt Lisp that does not yield to Emacs."
  (gptel-runner--make-node
   'finalize properties (list (plist-get properties :body)
                              (plist-get properties :finally))))

(defun gptel-runner-finalization-outcome (run)
  "Return RUN's finalization record, or nil before its body finishes.
The fresh plist has `:phase' (finalizing or complete), `:body' containing
a (:state STATE :value VALUE) plist, and, after finalization, `:result' in
the same format.  `:body-budget' and `:body-duration' retain the main allowance;
`:budget' and `:duration-remaining' record finalizer accounting on completion.
Values are shared with RUN and should be treated as read-only."
  (copy-sequence (gptel-runner-run-finalization run)))

(defun gptel-runner-parallel (&rest arguments)
  "Return a parallel node from ARGUMENTS.
Leading keyword/value pairs set `:id', `:policy', `:minimum-successes', and
`:save-as'.  A `:context' property is inherited by every child.  Remaining
arguments are child nodes."
  (let (properties)
    (while (keywordp (car arguments))
      (let ((key (pop arguments)))
        (unless arguments (error "Missing value for %S" key))
        (setq properties (plist-put properties key (pop arguments)))))
    (gptel-runner--make-node 'parallel properties arguments)))

(defun gptel-runner--generated-node-ids (workflow)
  "Return WORKFLOW's generated IDs and a digest of their layout, or nil."
  (let (ids layout)
    (dolist (node (gptel-runner-list-nodes workflow))
      (let ((props (gptel-runner-node-properties node))
            (generated (gptel-runner-node-generated-id-p node)))
        (when generated (push (gptel-runner-node-id node) ids))
        ;; Child counts delimit subtrees in preorder.  Named IDs and the
        ;; presence of a catch distinguish otherwise identical subtree layouts.
        (push (list (gptel-runner-node-kind node)
                    (unless generated (gptel-runner-node-id node))
                    (length (gptel-runner-node-children node))
                    (and (plist-get props :catch) t)
                    (plist-get props :agent) (plist-get props :save-as))
              layout)))
    (when ids
      (let ((print-level nil) (print-length nil) (print-circle t))
        (cons (secure-hash 'sha256 (prin1-to-string (nreverse layout)))
              (nreverse ids))))))

(defun gptel-runner--restore-node-ids (workflow saved)
  "Resolve SAVED generated node IDs against WORKFLOW for this run only."
  (if (null saved) workflow
    (let ((current (gptel-runner--generated-node-ids workflow)))
      (unless (and (proper-list-p saved) (equal (car saved) (car current))
                   (= (length saved) (length current))
                   (cl-every (lambda (id) (and id (symbolp id))) (cdr saved)))
        (user-error "Generated nodes no longer match workflow %S"
                    (gptel-runner-workflow-name workflow)))
      (if (equal current saved) workflow
        (let ((copy (copy-gptel-runner-workflow workflow))
              (copies (make-hash-table :test #'eq))
              (ids (cdr saved)))
          (cl-labels
              ((clone (node)
                 (let ((new (copy-gptel-runner-node node)))
                   (when (gptel-runner-node-generated-id-p node)
                     (setf (gptel-runner-node-id new) (pop ids)))
                   (setf (gptel-runner-node-children new)
                         (mapcar #'clone (gptel-runner-node-children node)))
                   ;; Composite nodes execute child references in their
                   ;; plist as well as the public children list.
                   (setf (gptel-runner-node-properties new)
                         (cl-loop for (key value) on (gptel-runner-node-properties node)
                                  by #'cddr append (list key (gethash value copies value))))
                   (puthash node new copies))))
            (setf (gptel-runner-workflow-root copy)
                  (clone (gptel-runner-workflow-root workflow))))
          copy)))))

(defmacro gptel-runner-defworkflow (name options &rest body)
  "Define workflow NAME with OPTIONS and one node in BODY."
  (declare (indent 2) (debug (symbolp form body)))
  (unless (= (length body) 1)
    (error "A workflow definition needs exactly one root node"))
  `(puthash ',name
            (gptel-runner-workflow-create
             :name ',name :options ',options :root ,(car body))
            gptel-runner--workflows))

(defun gptel-runner-context-file (file)
  "Return a context source that reads FILE from an agent node's workspace.
Absolute names are used as given.  Relative names are expanded from the
effective workspace of the agent node receiving the context."
  (unless (stringp file)
    (user-error "Context file must be a string: %S" file))
  (list :file file))

(defun gptel-runner-context-artifact (key)
  "Return a context source reading the artifact saved at blackboard KEY.
Resolve KEY before each agent call, so a preceding pipeline step can publish
the file with either artifact API and `:save-as'.  Missing values and
unreadable artifacts are context errors, just like missing context files."
  (list :artifact key))

(defun gptel-runner--context-artifact-p (source)
  "Return non-nil when SOURCE is a named artifact context descriptor."
  (and (proper-list-p source)
       (= (length source) 2)
       (eq (car source) :artifact)))

(defun gptel-runner--context-function (source)
  "Return the callable represented by context SOURCE, or nil."
  (cond
   ((functionp source) source)
   ((and (consp source)
         (eq (car source) 'function)
         (null (cddr source))
         (functionp (cadr source)))
    (cadr source))))

(defun gptel-runner--context-file-p (source)
  "Return non-nil when SOURCE is a context file descriptor."
  (and (proper-list-p source)
       (= (length source) 2)
       (eq (car source) :file)))

(defun gptel-runner--context-sources (context)
  "Normalize CONTEXT into an ordered list of individual sources."
  (cond
   ((null context) nil)
   ((or (stringp context)
        (gptel-runner--context-function context)
        (gptel-runner--context-artifact-p context)
        (gptel-runner--context-file-p context))
    (list context))
   ((proper-list-p context) context)
   (t (user-error "Invalid context value: %S" context))))

(defun gptel-runner--validate-context (context owner &optional workspace)
  "Validate CONTEXT associated with OWNER.
When WORKSPACE is non-nil, also require every declared file to be readable."
  (dolist (source (gptel-runner--context-sources context))
    (cond
     ((or (null source) (stringp source)
          (gptel-runner--context-function source)
          (gptel-runner--context-artifact-p source)))
     ((gptel-runner--context-file-p source)
      (unless (stringp (cadr source))
        (user-error "Invalid context source for %s: %S" owner source))
      (when workspace
        (let ((path (expand-file-name (cadr source) workspace)))
          (unless (and (file-regular-p path) (file-readable-p path))
            (user-error
             "Context file for %s is not a readable regular file: %s"
             owner path)))))
     (t (user-error "Invalid context source for %s: %S" owner source)))))

(defun gptel-runner--node-path (root target)
  "Return the path from ROOT to TARGET, including both nodes."
  (gptel-runner-node-path root target))

(defun gptel-runner--read-context-file (run node file)
  "Return FILE's contents, resolving it from NODE's workspace in RUN."
  (let ((path (expand-file-name file (gptel-runner-node-workspace run node))))
    (unless (and (file-regular-p path) (file-readable-p path))
      (user-error "Context file is not a readable regular file: %s" path))
    (with-temp-buffer
      (insert-file-contents path)
      (buffer-string))))

(defun gptel-runner--resolve-context-source (run node source owner)
  "Resolve SOURCE for RUN and agent NODE, labeling it with OWNER.
Return (LABEL . TEXT), or nil when SOURCE adds no user message text."
  (cond
   ((null source) nil)
   ((stringp source) (cons owner source))
   ((gptel-runner--context-artifact-p source)
    (cons (format "%s (artifact %s)" owner (cadr source))
          (gptel-runner-read-artifact
           run (gptel-runner-get run (cadr source)))))
   ((gptel-runner--context-file-p source)
    (let ((file (cadr source)))
      (unless (gptel-runner-driver-manages-context-file-p
               (gptel-runner-run-driver run) file)
        (cons (format "%s (file %s)" owner file)
              (gptel-runner--read-context-file run node file)))))
   ((gptel-runner--context-function source)
    (let ((value (funcall (gptel-runner--context-function source) run node)))
      (unless (or (null value) (stringp value))
        (user-error "Context function for %s returned non-string value: %S"
                    owner value))
      (and value (cons owner value))))
   (t (user-error "Invalid context source for %s: %S" owner source))))

(defun gptel-runner--node-context-sources (run node agent)
  "Return labeled context sources for AGENT at NODE in RUN, in prompt order."
  (let* ((workflow (gptel-runner-run-workflow run))
         (root (gptel-runner-workflow-root workflow))
         (workflow-context
          (plist-get (gptel-runner-workflow-options workflow) :context))
         (run-context (plist-get (gptel-runner-run-options run) :context))
         (layers
          (append
           (list (cons "Workflow" workflow-context)
                 (cons "Run" run-context)
                 (cons (format "Agent %s" (gptel-runner-agent-name agent))
                       (gptel-runner-agent-context agent)))
           (mapcar
            (lambda (ancestor)
              (cons (format "Node %s" (gptel-runner-node-id ancestor))
                    (plist-get (gptel-runner-node-properties ancestor)
                               :context)))
            (gptel-runner--node-path root node))))
         entries)
    (dolist (layer layers (nreverse entries))
      (dolist (source (gptel-runner--context-sources (cdr layer)))
        (push (cons (car layer) source) entries)))))

(defun gptel-runner--resolve-context (run node check &optional run-only)
  "Resolve context for agent NODE in RUN, calling CHECK after each source.
With RUN-ONLY, include just run-wide context for a resumed discussion."
  (let ((sources
         (if run-only
             (cl-loop for source in (gptel-runner--context-sources
                                    (plist-get (gptel-runner-run-options run) :context))
                      collect (cons "Run" source))
           (gptel-runner--node-context-sources
            run node (gptel-runner--agent
                      (plist-get (gptel-runner-node-properties node) :agent))))))
    (cl-loop for (owner . source) in sources
             for entry = (gptel-runner--resolve-context-source run node source owner)
             do (funcall check)
             when entry collect entry)))

(defun gptel-runner--context-file-paths (call)
  "Return the declared file paths for CALL without reading or evaluating context."
  (let ((run (gptel-runner-call-run call)))
    (when (gptel-runner-run-workflow run)
      (cl-loop for (_owner . source) in
               (gptel-runner--node-context-sources
                run (gptel-runner-call-node call) (gptel-runner-call-agent call))
               when (gptel-runner--context-file-p source)
               collect (expand-file-name (cadr source) (gptel-runner-call-workspace call))))))

(defun gptel-runner--prepend-context (prompt entries)
  "Prepend resolved context ENTRIES to PROMPT."
  (if (null entries)
      prompt
    (concat
     "Starting context\n================\n\n"
     (mapconcat
      (lambda (entry)
        (format "%s context\n%s\n%s"
                (car entry)
                (make-string (+ (length (car entry)) 8) ?-)
                (cdr entry)))
      entries "\n\n")
     "\n\nTask\n====\n\n"
     prompt)))

(defun gptel-runner--node-save-key (node)
  "Return NODE's own blackboard destination key, if any."
  (let* ((kind (gptel-runner-node-kind node))
         (props (gptel-runner-node-properties node)))
    (pcase kind
      ((or 'agent 'elisp 'parallel 'try) (plist-get props :save-as))
      ('repeat (plist-get props :save-history-as)))))

(defun gptel-runner--find-node (root id)
  "Return the node named ID below ROOT, or nil when it is absent."
  (gptel-runner-find-node root id))

(defun gptel-runner--workflow-repeat-limits (root)
  "Return a table containing every repeat limit below ROOT."
  (let ((limits (make-hash-table :test #'equal)))
    (cl-labels
        ((walk
          (node)
          (when (eq (gptel-runner-node-kind node) 'repeat)
            (puthash (gptel-runner-node-id node)
                     (plist-get (gptel-runner-node-properties node) :max)
                     limits))
          (mapc #'walk (gptel-runner-node-children node))))
      (walk root))
    limits))

(defun gptel-runner--node-save-keys (node)
  "Return all blackboard keys written by NODE and its descendants."
  (let ((own (gptel-runner--node-save-key node)))
    (append (and own (list own))
            (when (eq (gptel-runner-node-kind node) 'try)
              (when-let* ((key (plist-get (gptel-runner-node-properties node)
                                          :error-as)))
                (list key)))
            (apply #'append
                   (mapcar #'gptel-runner--node-save-keys
                           (gptel-runner-node-children node))))))

(defun gptel-runner--node-writable-p (node)
  "Return non-nil when NODE or a descendant declares workspace writes."
  (or (and (eq (gptel-runner-node-kind node) 'elisp)
           (eq (plist-get (gptel-runner-node-properties node) :workspace-mode)
               'write))
      (and (eq (gptel-runner-node-kind node) 'agent)
           (let ((agent (gethash
                         (plist-get (gptel-runner-node-properties node) :agent)
                         gptel-runner--agents)))
             (and agent
                  (eq (gptel-runner-agent-workspace-mode agent) 'write))))
      (cl-some #'gptel-runner--node-writable-p
               (gptel-runner-node-children node))))

(defun gptel-runner--needs-driver-p (node)
  "Return non-nil when NODE or a descendant invokes an agent."
  (or (eq (gptel-runner-node-kind node) 'agent)
      (cl-some #'gptel-runner--needs-driver-p
               (gptel-runner-node-children node))))

(defun gptel-runner--resolve-driver (root driver)
  "Return DRIVER or the default for ROOT, loading the adapter for agent nodes."
  (gptel-runner-driver-for-run
   (or driver gptel-runner-default-driver
       (when (gptel-runner--needs-driver-p root)
         (require 'gptel-runner-gptel)
         (or gptel-runner-default-driver
             (user-error "No gptel-runner driver configured"))))))

(defun gptel-runner--validate-workflow
    (root &optional allow-writes workspace contexts history-only)
  "Validate ROOT, including write opt-in ALLOW-WRITES, or signal an error.
When WORKSPACE is non-nil, validate context files in each agent's workspace.
CONTEXTS is an alist of labels and context sources inherited by every agent.
HISTORY-ONLY retains structural validation without requiring original files
or directories to remain available.  New execution checks its own inputs."
  (let ((ids (make-hash-table :test #'equal)))
    (dolist (entry contexts)
      (gptel-runner--validate-context (cdr entry) (car entry)))
    (cl-labels
        ((walk
          (node inherited-contexts)
          (unless (gptel-runner-node-p node)
            (user-error "Workflow child is not a runner node: %S" node))
          (let* ((id (gptel-runner-node-id node))
                 (kind (gptel-runner-node-kind node))
                 (props (gptel-runner-node-properties node))
                 (contexts (cons (cons (format "node %S" id)
                                       (plist-get props :context))
                                 inherited-contexts)))
            (when (gethash id ids)
              (user-error "Duplicate workflow node ID: %S" id))
            (puthash id t ids)
            (when (plist-member props :context)
              (gptel-runner--validate-context
               (plist-get props :context) (format "node %S" id)))
            (when (and (plist-get props :workspace)
                       (not (memq kind '(agent elisp))))
              (user-error
               "Only agent and Elisp nodes support :workspace (node %S)" id))
            (when (memq kind '(agent elisp))
              (let ((retries (or (plist-get props :retries) 0)))
                (unless (and (integerp retries) (>= retries 0))
                  (user-error "Node %S has invalid :retries" id))))
            (pcase kind
              ('finalize
               (unless (eq node root)
                 (user-error "Finalization node %S must be the workflow root" id))
               (dolist (key '(:body :finally))
                 (unless (gptel-runner-node-p (plist-get props key))
                   (user-error "Finalization node %S needs a %S node" id key)))
               (let ((duration (plist-get props :max-duration)))
                 (unless (and (numberp duration) (> duration 0)
                              (< duration 1.0e+INF))
                   (user-error "Finalization node %S needs a positive finite :max-duration" id)))
               (dolist (key '(:max-calls :max-requests))
                 (let ((limit (if (plist-member props key)
                                  (plist-get props key) 1)))
                   (unless (and (integerp limit) (>= limit 0))
                     (user-error "Finalization node %S needs a finite nonnegative %S" id key))))
               (unless (memq (or (plist-get props :on-cancel) 'skip)
                             '(skip finalize))
                 (user-error "Finalization node %S has invalid :on-cancel" id))
               (when (and (plist-member props :on-budget-exhausted)
                          (not (memq (plist-get props :on-budget-exhausted)
                                     '(defer finalize))))
                 (user-error "Finalization node %S has invalid :on-budget-exhausted" id)))
              ('elisp
               (unless (functionp (plist-get props :function))
                 (user-error "Elisp node %S needs a :function" id))
               (unless (memq (plist-get props :async) '(nil t))
                 (user-error "Elisp node %S has invalid :async" id))
               (when-let* ((timeout (plist-get props :timeout)))
                 (unless (and (numberp timeout) (> timeout 0)
                              (< timeout 1.0e+INF))
                   (user-error "Elisp node %S needs a positive finite :timeout" id)))
               (unless (memq (or (plist-get props :workspace-mode) 'read)
                             '(read write))
                 (user-error "Elisp node %S has invalid :workspace-mode" id))
               (gptel-runner--node-workspace node workspace history-only)
               (dolist (key '(:agent :prompt :parser :validator :repair-invalid
                             :pause-after :context))
                 (when (plist-member props key)
                   (user-error "Elisp node %S does not support %S" id key))))
              ('agent
               (when (and (plist-member props :completion)
                          (not (memq (plist-get props :completion) '(handoff response))))
                 (user-error "Agent node %S has invalid :completion" id))
               (let ((agent (gptel-runner--agent (plist-get props :agent)))
                     (directory (gptel-runner--node-workspace
                                 node workspace history-only)))
                 (dolist (entry contexts)
                   (gptel-runner--validate-context
                    (cdr entry) (car entry) (unless history-only directory)))
                 (gptel-runner--validate-context
                  (gptel-runner-agent-context agent)
                  (format "agent %S" (gptel-runner-agent-name agent))
                  (unless history-only directory)))
               (unless (plist-member props :prompt)
                 (user-error "Agent node %S has no :prompt" id)))
              ('try
               (unless (gptel-runner-node-p (plist-get props :body))
                 (user-error "Try node %S needs a :body node" id))
               (unless (or (plist-get props :catch) (plist-get props :finally))
                 (user-error "Try node %S needs :catch or :finally" id))
               (dolist (key '(:catch :finally))
                 (when (and (plist-get props key)
                            (not (gptel-runner-node-p (plist-get props key))))
                   (user-error "Try node %S needs a node for %S" id key)))
               (when (plist-member props :catch-states)
                 (unless (and (plist-get props :catch)
                              (proper-list-p (plist-get props :catch-states))
                              (cl-every (lambda (state)
                                          (memq state '(failed blocked stalled)))
                                        (plist-get props :catch-states)))
                   (user-error "Try node %S has invalid :catch-states" id)))
               (when (and (plist-get props :error-as)
                          (equal (plist-get props :error-as)
                                 (plist-get props :save-as)))
                 (user-error "Try node %S needs distinct result and error keys" id)))
              ('repeat
               (let ((max (plist-get props :max)))
                 (unless (and (integerp max) (> max 0))
                   (user-error "Repeat node %S needs a positive :max" id)))
               (unless (gptel-runner-node-p (plist-get props :body))
                 (user-error "Repeat node %S needs a :body" id))
               (let ((collect-present (plist-member props :collect-keys))
                     (history-present (plist-member props :save-history-as))
                     (collect-keys (plist-get props :collect-keys))
                     (history-key (plist-get props :save-history-as)))
                 (unless (eq (not (null collect-present))
                             (not (null history-present)))
                   (user-error
                    (concat "Repeat node %S must use :collect-keys and "
                            ":save-history-as together")
                    id))
                 (when collect-present
                   (unless (and (proper-list-p collect-keys) collect-keys)
                     (user-error
                      "Repeat node %S needs non-empty :collect-keys" id))
                   (unless history-key
                     (user-error
                      "Repeat node %S needs non-nil :save-history-as" id))
                   (when (cl-some #'null collect-keys)
                     (user-error
                      "Repeat node %S has nil in :collect-keys" id))
                   (unless (= (length collect-keys)
                              (length (delete-dups
                                       (copy-sequence collect-keys))))
                     (user-error
                      "Repeat node %S has duplicate :collect-keys" id))
                   (let ((body-keys
                          (gptel-runner--node-save-keys
                           (plist-get props :body))))
                     (when (member history-key body-keys)
                       (user-error
                        (concat "Repeat node %S history key %S is also "
                                "written by its body")
                        id history-key))
                     (dolist (key collect-keys)
                       (unless (member key body-keys)
                         (user-error
                          (concat "Repeat node %S collects key %S, which is "
                                  "not written by its body")
                          id key)))))))
              ('branch
               (unless (functionp (or (plist-get props :predicate)
                                      (plist-get props :if)))
                 (user-error "Branch node %S needs a predicate" id))
               (unless (gptel-runner-node-p (plist-get props :then))
                 (user-error "Branch node %S needs a :then node" id)))
              ('parallel
               (unless (gptel-runner-node-children node)
                 (user-error "Parallel node %S has no children" id))
               (let ((policy (or (plist-get props :policy) 'fail-fast)))
                 (unless (memq policy '(fail-fast collect minimum-successes))
                   (user-error "Parallel node %S has bad policy %S" id policy))
                 (when (eq policy 'minimum-successes)
                   (let ((minimum (plist-get props :minimum-successes)))
                     (unless (and (integerp minimum) (> minimum 0)
                                  (<= minimum
                                      (length (gptel-runner-node-children node))))
                       (user-error "Parallel node %S has invalid minimum" id)))))
               (let ((seen (make-hash-table :test #'equal)))
                 (dolist (child (gptel-runner-node-children node))
                   ;; A child may reuse keys in sequential or alternative paths.
                   (dolist (key (delete-dups (gptel-runner--node-save-keys child)))
                     (when (gethash key seen)
                       (user-error
                        "Parallel children of %S both write blackboard key %S"
                        id key))
                     (puthash key t seen)))))
              ((or 'sequence) nil)
              (_ (user-error "Unknown node kind %S at %S" kind id)))
            (dolist (child (gptel-runner-node-children node))
              (walk child contexts)))))
      (walk root contexts))
    (when (and (gptel-runner--node-writable-p root) (not allow-writes))
      (user-error "Writable workflow requires explicit :allow-writes t"))
    t))

(defun gptel-runner--reset-subtree (run node)
  "Reset NODE and descendants for fresh execution in RUN.
Repeat-local progress is cleared; collected histories and limits are kept."
  (remhash (gptel-runner-node-id node) (gptel-runner-run-output-undo run))
  (remhash (gptel-runner-node-id node) (gptel-runner-run-discussions run))
  (gptel-runner--clear-repeat-progress run node t)
  (when (eq (gptel-runner-node-kind node) 'branch)
    (remhash (list 'gptel-runner-branch (gptel-runner-node-id node))
             (gptel-runner-run-blackboard run)))
  (when (eq (gptel-runner-node-kind node) 'try)
    (remhash (list 'gptel-runner-try (gptel-runner-node-id node))
             (gptel-runner-run-blackboard run)))
  (gptel-runner--reset-node-state run (gptel-runner-node-id node))
  (mapc (lambda (child) (gptel-runner--reset-subtree run child))
        (gptel-runner-node-children node)))

(defun gptel-runner--skip-subtree (run node &optional reason)
  "Mark pending NODE and descendants skipped in RUN because of REASON."
  (gptel-runner--set-node-state run node 'skipped reason)
  (mapc (lambda (child) (gptel-runner--skip-subtree run child reason))
        (gptel-runner-node-children node)))

(defun gptel-runner--cancel-subtree-calls (run nodes reason)
  "Cancel unfinished work in RUN below NODES for REASON.
NODES is one node or a list of sibling subtrees to cancel together.
The caller must defer dispatch through cancellation and failure propagation."
  (let* ((roots (if (gptel-runner-node-p nodes) (list nodes) nodes))
         (descendants (apply #'append (mapcar #'gptel-runner-list-nodes roots)))
         (ids (mapcar #'gptel-runner-node-id descendants))
         (calls
          (cl-remove-if-not
           (lambda (call)
             (and (member (or (gptel-runner-call-discussion-owner call)
                              (gptel-runner-node-id (gptel-runner-call-node call)))
                          ids)
                  (not (gptel-runner--call-terminal-p call))))
           (gptel-runner-run-calls run))))
    ;; Completed calls may already have queued their node continuations.
    ;; Invalidate those too, including ancestors still awaiting a queued join.
    (dolist (id ids)
      (cl-incf (gethash id (gptel-runner-run-continuation-epochs run) 0)))
    ;; Invalidate the entire batch before cleanup or event hooks can deliver
    ;; another sibling's result.  Detach continuations too: a nested collect
    ;; group would otherwise succeed on cancellation and advance its sequence.
    (dolist (call calls)
      (cl-incf (gptel-runner-call-generation call))
      (setf (gptel-runner-call-on-complete call) nil))
    (setf (gptel-runner-run-queue run)
          (cl-remove-if (lambda (call) (memq call calls))
                        (gptel-runner-run-queue run)))
    ;; Detached continuations cannot finish entered nodes.  Preserve terminal
    ;; outcomes and leave unentered descendants for `gptel-runner--skip-subtree'.
    (dolist (node descendants)
      (when (eq (gptel-runner-node-state run (gptel-runner-node-id node)) 'running)
        (gptel-runner--set-node-state run node 'cancelled reason)))
    (dolist (call calls)
      (gptel-runner-abort-call call reason))))

(defun gptel-runner--evaluate-agent-input (run node function)
  "Evaluate FUNCTION for agent NODE within RUN's current phase.
FUNCTION receives a checkpoint to call between user functions and returns
a cons describing success or failure.  Return nil for obsolete work.  A
paused run accepting a manual response has no active duration clock."
  (let* ((state (gptel-runner-run-state run))
         (generation (gptel-runner-run-generation run))
         (epochs (gptel-runner-run-continuation-epochs run))
         (id (gptel-runner-node-id node))
         (epoch (gethash id epochs 0))
         (outcome
          (catch 'gptel-runner-interrupted-input
            (cl-flet ((check ()
                        (unless (and (= generation (gptel-runner-run-generation run))
                                     (eq state (gptel-runner-run-state run))
                                     (= epoch (gethash id epochs 0)))
                          (throw 'gptel-runner-interrupted-input nil))
                        (when (gptel-runner--duration-due-p run)
                          (throw 'gptel-runner-interrupted-input 'expired))))
              (check)
              ;; A non-yielding function may return, signal, or quit after
              ;; expiry.  Check before its outcome reaches any continuation.
              (unwind-protect (funcall function #'check)
                (check))))))
    (if (eq outcome 'expired)
        (progn (gptel-runner--duration-expired run generation) nil)
      outcome)))

(defun gptel-runner--prompt (run node check)
  "Resolve NODE's prompt for RUN, calling CHECK between user functions."
  (let* ((turn (gethash (gptel-runner-node-id node) (gptel-runner-run-discussions run)))
         (prompt (plist-get (gptel-runner-node-properties node) :prompt))
         (continuation (gptel-runner--latest-continuation run))
         (resolved
          (if-let* ((question (plist-get turn :prompt)))
              ;; A pending question may go to a different agent.  Preserve
              ;; the question and share the user's run-wide context only.
              (gptel-runner--prepend-context
               question
               (when (plist-get continuation :observation)
                 (gptel-runner--resolve-context
                  run (gptel-runner--resolve-node run (car (plist-get turn :stack))) check t)))
            (let ((text (if (functionp prompt) (funcall prompt run node) prompt)))
              (funcall check)
              (gptel-runner--prepend-context text (gptel-runner--resolve-context run node check)))))
         (message (unless turn (gptel-runner--incoming-handoff run node)))
         (decisions (and (gptel-runner-decision-memory-p run)
                         (gptel-runner-decisions run)))
         (retry-feedback (gptel-runner-get run 'gptel-runner-retry-feedback))
         (feedback (gethash 'gptel-runner-resume-feedback
                            (gptel-runner-run-blackboard run))))
    (when message (setq resolved (concat resolved "\n\n" message)))
    (when decisions
      (setq resolved
            (concat
             resolved
             "\n\nWorkflow decisions recorded by earlier stages\n"
             "===============================================\n\n"
             (gptel-runner-format-decisions run)
             "\n\nTreat these decisions as constraints for this stage.")))
    (when (plist-get continuation :observation)
      (setq resolved
            (concat
             resolved
             "\n\nHuman follow-up after an earlier workflow cycle"
             "\n================================================\n\n"
             (format "Previous goal:\n%s\n\n"
                     (plist-get continuation :previous-goal))
             (format "Current observation and goal:\n%s\n\n"
                     (plist-get continuation :observation))
             "Continue from the current workspace and take this observation "
             "into account.  Inspect the actual current state before making "
             "the changes needed for the current goal.")))
    (when (and retry-feedback
               (or (null (plist-get retry-feedback :node))
                   (equal (plist-get retry-feedback :node)
                          (gptel-runner-node-id node))))
      (remhash 'gptel-runner-retry-feedback (gptel-runner-run-blackboard run))
      (setq resolved
            (concat resolved
                    "\n\nHuman feedback supplied when retrying this node:\n\n"
                    (plist-get retry-feedback :text))))
    (if feedback
        (progn
          (remhash 'gptel-runner-resume-feedback
                   (gptel-runner-run-blackboard run))
          (concat resolved
                  "\n\nHuman feedback supplied when resuming this workflow:\n\n"
                  (format "%s" feedback)))
      resolved)))

(defun gptel-runner--subtree-state-p (run node state)
  "Return non-nil when NODE or a descendant has STATE in RUN."
  (or (eq (gethash (gptel-runner-node-id node)
                   (gptel-runner-run-node-states run) 'pending)
          state)
      (cl-some (lambda (child)
                 (gptel-runner--subtree-state-p run child state))
               (gptel-runner-node-children node))))

(defun gptel-runner--parse-agent-result (call value)
  "Parse and validate VALUE for CALL.
Return (t . VALUE) on success, (nil . ERROR) on invalid output, or nil
if CALL's phase expired or changed while processing the response."
  (let* ((node (gptel-runner-call-node call))
         (agent (gptel-runner-call-agent call))
         (props (gptel-runner-node-properties node))
         (parser (or (plist-get props :parser) (gptel-runner-agent-parser agent)))
         (validator (or (plist-get props :validator)
                        (gptel-runner-agent-validator agent))))
    (gptel-runner--evaluate-agent-input
     (gptel-runner-call-run call) node
     (lambda (check)
       (if (gptel-runner--empty-output-p value)
           (cons nil (gptel-runner--empty-output-error))
         (condition-case err
             (let ((parsed (if parser (funcall parser value) value)))
               (funcall check)
               (cond
                ((and parser (null parsed))
                 (cons nil (list :type 'invalid-output :reason 'empty-parse)))
                ((and validator (not (funcall validator parsed)))
                 (cons nil (list :type 'invalid-output :reason 'validation)))
                (t (cons t parsed))))
           (error (cons nil (list :type 'invalid-output :error err)))))))))

(defun gptel-runner--repair-prompt (run node value error-data)
  "Build an output repair prompt for RUN, NODE, VALUE, ERROR-DATA."
  (format
   (concat "Return only a corrected structured result for the previous call.\n"
           "Original goal: %s\nWorkspace: %s\nNode: %S\n"
           "Invalid output:\n%s\nValidation error: %S\n"
           "Do not perform the task again; repair only the output format.")
   (gptel-runner-run-goal run) (gptel-runner-node-workspace run node)
   (gptel-runner-node-id node) value error-data))

(defun gptel-runner--empty-output-repair-prompt (run node original-prompt)
  "Build a one-shot repair prompt for an empty result from NODE in RUN.
Include ORIGINAL-PROMPT so the repair instructions identify the task."
  (format
   (concat "The previous call completed without a non-empty final answer, "
           "possibly after a tool call.\n"
           "Complete the original task now and return its full final answer.\n"
           (if (gptel-runner-handoff-p run node)
               "Submit the full answer as the message in RunnerHandoff.\n"
             "After using tools, provide a non-empty final response.\n")
           "Original goal: %s\nWorkspace: %s\nNode: %S\n"
           "Original task:\n%s")
   (gptel-runner-run-goal run) (gptel-runner-node-workspace run node)
   (gptel-runner-node-id node) original-prompt))

(defun gptel-runner--execute-agent (run node done)
  "Execute agent NODE in RUN and invoke DONE with state and result."
  (let* ((props (gptel-runner-node-properties node))
         (agent (gptel-runner--agent (plist-get props :agent)))
         (semantic-left (or (plist-get props :retries) 0))
         (repair-allowed (or (plist-get props :repair-invalid)
                             (gptel-runner-agent-schema agent)))
         (repaired nil))
    (cl-labels
        ((finish (state value)
           (gptel-runner--set-node-state run node state value)
           (funcall done state value))
         (resolve-and-launch
          ()
          (when-let* ((resolved
                       (gptel-runner--evaluate-agent-input
                        run node
                        (lambda (check)
                          (condition-case err
                              (cons t
                                    (if-let* ((parked (gptel-runner--resuming-chat run node)))
                                        (gptel-runner-call-prompt parked)
                                      (gptel-runner--prompt run node check)))
                            (error (cons nil (list :type 'prompt :error err))))))))
            (if (car resolved)
                (launch (cdr resolved)
                        (plist-get (gethash (gptel-runner-node-id node)
                                            (gptel-runner-run-discussions run))
                                   :repair))
              (finish 'failed (cdr resolved)))))
         (repair-empty
          (call error-data)
          (setq repaired t)
          (gptel-runner--emit run 'output-repair-started
                              node nil error-data)
          (launch (gptel-runner--empty-output-repair-prompt
                   run (gptel-runner-call-node call) (gptel-runner-call-prompt call)) t))
         (repair-invalid
          (value error-data)
          (setq repaired t)
          (gptel-runner--emit run 'output-repair-started
                              node nil error-data)
          (launch (gptel-runner--repair-prompt
                   run node value error-data) t))
         (launch
          (prompt repair-p)
          (unless (gptel-runner--run-terminal-p run)
            (gptel-runner--submit-discussion
             run node agent prompt
             (lambda (call state value)
               (pcase state
                 ('succeeded
                  (when-let* ((parsed (gptel-runner--parse-agent-result call value)))
                    (if (car parsed)
                        (progn
                          (gptel-runner--accept-agent-result call (cdr parsed) value)
                          (funcall done 'succeeded (cdr parsed)))
                      (cond
                       ((and (gptel-runner--empty-output-error-p (cdr parsed))
                             (not repaired))
                        (repair-empty call (cdr parsed)))
                       ((and repair-allowed (not repaired))
                        (repair-invalid value (cdr parsed)))
                       (t (finish 'failed (cdr parsed)))))))
                 ('blocked (finish 'blocked value))
                 ('cancelled (finish 'cancelled value))
                 (_
                  (cond
                   ((gptel-runner--empty-output-error-p value)
                    (if repaired
                        (finish 'failed value)
                      (repair-empty call value)))
                   ((and (> semantic-left 0)
                         (not (gptel-runner--run-terminal-p run)))
                    (cl-decf semantic-left)
                    (gptel-runner--emit run 'agent-step-retry
                                        node nil value)
                    (resolve-and-launch))
                   (t (finish 'failed value))))))
             repair-p))))
      (gptel-runner--set-node-state run node 'running)
      (resolve-and-launch))))

(defun gptel-runner--execute-elisp (run node done)
  "Execute Elisp NODE in RUN and invoke DONE with state and result."
  (let* ((props (gptel-runner-node-properties node))
         (generation (gptel-runner-run-generation run))
         (retries (or (plist-get props :retries) 0)))
    (cl-labels
        ((launch ()
           (when (and (= generation (gptel-runner-run-generation run))
                      (eq (gptel-runner-run-state run) 'running))
             (gptel-runner--submit-call
              run node nil nil
              (lambda (_call state value)
                (when (or (not (eq state 'succeeded))
                          (= generation (gptel-runner-run-generation run)))
                  (if (and (eq state 'failed) (> retries 0)
                           (eq (gptel-runner-run-state run) 'running))
                      (progn
                        (cl-decf retries)
                        (gptel-runner--emit run 'elisp-step-retry node nil value)
                        (launch))
                    (when (eq state 'succeeded)
                      (when-let* ((key (plist-get props :save-as)))
                        (gptel-runner--put-node-output run node key value)))
                    (gptel-runner--set-node-state run node state value)
                    (funcall done state value))))))))
      (gptel-runner--set-node-state run node 'running)
      (launch))))

(defun gptel-runner--execute-sequence (run node done)
  "Execute sequence NODE in RUN and invoke DONE."
  (let ((remaining (copy-sequence (gptel-runner-node-children node))))
    (cl-labels
        ((next
          ()
          (if (null remaining)
              (progn
                (gptel-runner--set-node-state run node 'succeeded)
                (funcall done 'succeeded nil))
            (let ((child (pop remaining)))
              (gptel-runner--execute-node
               run child
               (lambda (state value)
                 (if (eq state 'succeeded)
                     (next)
                   (dolist (rest remaining)
                     (gptel-runner--skip-subtree run rest 'sequence-failed))
                   (gptel-runner--set-node-state run node state value)
                   (funcall done state value))))))))
      (gptel-runner--set-node-state run node 'running)
      (next))))

(defun gptel-runner--evaluate-flow-function (run node function next done)
  "Evaluate FUNCTION on RUN for NODE, then invoke NEXT or DONE.
NEXT receives a successful value.  Lisp errors and quits become terminal
node outcomes passed to DONE.  Discard outcomes if FUNCTION yields across
a generation change or NODE's cancellation.  Invoke continuations outside
the error handler so errors in later nodes are not attributed to this function."
  (let* ((generation (gptel-runner-run-generation run))
         (id (gptel-runner-node-id node))
         (owner (cons id (gethash id (gptel-runner-run-continuation-epochs run) 0)))
         (outcome
          (condition-case err
              (cons 'succeeded (funcall function run))
            (error (cons 'failed (list :type 'flow-error :error err)))
            (quit (cons 'cancelled (list :type 'flow-quit :error err))))))
    (when (gptel-runner--continuation-current-p run generation owner)
      ;; CPU-bound functions cannot service timers.  Check elapsed time before
      ;; accepting an outcome, while retaining the generation/owner guard above.
      (cond
       ((gptel-runner--duration-due-p run)
        (gptel-runner--duration-expired run generation))
       ((eq (car outcome) 'succeeded)
        (funcall next (cdr outcome)))
       (t
        (gptel-runner--set-node-state run node (car outcome) (cdr outcome))
        (funcall done (car outcome) (cdr outcome)))))))

(defun gptel-runner--execute-branch (run node done)
  "Execute branch NODE in RUN and invoke DONE."
  (let* ((props (gptel-runner-node-properties node))
         (predicate (or (plist-get props :predicate) (plist-get props :if)))
         (slot (list 'gptel-runner-branch (gptel-runner-node-id node)))
         (saved (gptel-runner-get run slot)))
    (gptel-runner--set-node-state run node 'running)
    (cl-labels
        ((follow (arm)
           (let ((choice (plist-get props arm))
                 (unused (plist-get props (if (eq arm :then) :else :then))))
             (when unused
               (gptel-runner--skip-subtree run unused 'branch-not-selected))
             (if choice
                 (gptel-runner--execute-node
                  run choice
                  (lambda (state value)
                    (gptel-runner--set-node-state run node state value)
                    (funcall done state value)))
               (gptel-runner--set-node-state run node 'succeeded)
               (funcall done 'succeeded nil)))))
      (if saved
          (follow saved)
        (gptel-runner--evaluate-flow-function
         run node predicate
         (lambda (selected)
           (let ((arm (if selected :then :else)))
             ;; Record the decision before any child changes predicate inputs.
             ;; An explicit :else distinguishes a false answer from no decision.
             (gptel-runner-put run slot arm)
             (follow arm)))
         done)))))

(defun gptel-runner--collect-repeat-history (run node iteration)
  "Append NODE's configured blackboard snapshot for ITERATION in RUN.
Return the new history entry, or nil when NODE does not collect history."
  (let* ((props (gptel-runner-node-properties node))
         (keys (plist-get props :collect-keys))
         (history-key (plist-get props :save-history-as))
         (writes (gptel-runner-run-repeat-writes run))
         (id (gptel-runner-node-id node)))
    (when keys
      (let ((missing (make-symbol "missing"))
            values)
        (dolist (key keys)
          (let ((value (gethash key (gptel-runner-run-blackboard run)
                                missing)))
            (when (and (not (eq value missing))
                       (member key (gethash id writes)))
              (push (cons key (copy-tree value t)) values))))
        (let ((entry (list :iteration iteration :values (nreverse values))))
          (remhash id writes)
          (gptel-runner--put-node-output
           run node history-key
           (append (gptel-runner-get run history-key) (list entry)))
          entry)))))

(defun gptel-runner--repeat-limit (run node)
  "Return RUN's effective iteration limit for repeat NODE."
  (or (and (hash-table-p (gptel-runner-run-repeat-limits run))
           (gethash (gptel-runner-node-id node)
                    (gptel-runner-run-repeat-limits run)))
      (plist-get (gptel-runner-node-properties node) :max)))

(defun gptel-runner--execute-repeat (run node done)
  "Execute bounded repeat NODE in RUN and invoke DONE."
  (let* ((props (gptel-runner-node-properties node))
         (body (plist-get props :body))
         (maximum (gptel-runner--repeat-limit run node))
         (until (plist-get props :until))
         (stop (plist-get props :stop-when))
         (progress-fn (plist-get props :progress-key))
         (progress-slot (list 'gptel-runner-progress
                              (gptel-runner-node-id node)))
         (body-slot (list 'gptel-runner-retry-repeat
                          (gptel-runner-node-id node)))
         (body-started (gptel-runner-get run body-slot))
         (previous-key (gptel-runner-get run progress-slot)))
    (cl-labels
        ((finish (state value)
           (gptel-runner--set-node-state run node state value)
           (funcall done state value))
         (evaluate (function next)
           (gptel-runner--evaluate-flow-function run node function next done))
         (after-iteration (value key)
           (let* ((id (gptel-runner-node-id node))
                  (iteration (1+ (gptel-runner-iteration run id))))
             (puthash id iteration (gptel-runner-run-iterations run))
             (remhash body-slot (gptel-runner-run-blackboard run))
             (gptel-runner--collect-repeat-history run node iteration)
             (gptel-runner--emit run 'iteration-completed node nil
                                 (list :iteration iteration :progress key))
             (evaluate
              (or stop #'ignore)
              (lambda (stopped)
                (if stopped
                    (finish 'blocked value)
                  ;; STOP may yield into a new execution phase.  Check its
                  ;; ownership before invoking the next user predicate.
                  (evaluate
                   (or until #'ignore)
                   (lambda (finished)
                     (cond
                      (finished (finish 'succeeded value))
                      ((and key previous-key (equal key previous-key))
                       (finish 'stalled (list :type 'stalled :progress-key key)))
                      (t
                       (setq previous-key key)
                       (puthash progress-slot key (gptel-runner-run-blackboard run))
                       (gptel-runner--checkpoint run)
                       (iterate nil))))))))))
         (after-body (state value)
           (if (not (eq state 'succeeded))
               (finish state value)
             (evaluate (or progress-fn #'ignore)
                       (lambda (key) (after-iteration value key)))))
         (iterate (resume-body)
           (if (>= (gptel-runner-iteration run (gptel-runner-node-id node))
                   maximum)
               (finish 'failed (list :type 'iteration-budget :max maximum
                                     :node-id (gptel-runner-node-id node)))
             (unless resume-body (gptel-runner--reset-subtree run body))
             ;; Partial outputs can already satisfy :until.  Keep the same
             ;; checkpoint as a targeted retry until the iteration commits.
             (puthash body-slot t (gptel-runner-run-blackboard run))
             (gptel-runner--execute-node run body #'after-body))))
      (gptel-runner--set-node-state run node 'running)
      (evaluate
       (lambda (run) (and (not body-started) until (funcall until run)))
       (lambda (finished)
         (if finished
             (finish 'succeeded nil)
           ;; Entry uses fresh or prepared recovery states.  A nested repeat
           ;; may have completed iterations even with no succeeded descendants
           ;; left in its current body.  Only new iterations reset that body.
           (iterate t)))))))

(defun gptel-runner--execute-parallel (run node done)
  "Execute parallel NODE in RUN and invoke DONE according to its join policy."
  (let* ((children (gptel-runner-node-children node))
         (props (gptel-runner-node-properties node))
         (policy (or (plist-get props :policy) 'fail-fast))
         (minimum (or (plist-get props :minimum-successes) (length children)))
         (remaining (length children)) (successes 0) (failures 0)
         results finalized)
    (cl-labels
        ((finish
          (state value)
          (unless finalized
            (setq finalized t)
            (when-let* ((key (plist-get props :save-as)))
              (gptel-runner--put-node-output run node key value))
            (gptel-runner--set-node-state run node state value)
            (funcall done state value)))
         (cancel-others
          (except reason)
          (let ((others (remq except children)))
            (gptel-runner--cancel-subtree-calls run others reason)
            (dolist (child others)
              (gptel-runner--skip-subtree run child reason))))
         (joined
          (child state value)
          (unless finalized
            (cl-decf remaining)
            (push (list :node (gptel-runner-node-id child)
                        :state state :value value)
                  results)
            (if (eq state 'succeeded) (cl-incf successes) (cl-incf failures))
            (pcase policy
              ('fail-fast
               (cond
                ((not (eq state 'succeeded))
                 (gptel-runner--with-deferred-dispatch run
                   (setq finalized t)
                   (cancel-others child 'parallel-fail-fast)
                   (gptel-runner--set-node-state run node state value)
                   (funcall done state value)))
                ((zerop remaining) (finish 'succeeded (nreverse results)))))
              ('collect
               (when (zerop remaining)
                 (finish 'succeeded (nreverse results))))
              ('minimum-successes
               (cond
                ((and (>= successes minimum) (zerop remaining))
                 (finish 'succeeded (nreverse results)))
                ((< (+ successes remaining) minimum)
                 (gptel-runner--with-deferred-dispatch run
                   (setq finalized t)
                   (cancel-others child 'minimum-impossible)
                   (let ((failure (list :type 'minimum-successes
                                        :required minimum
                                        :successes successes
                                        :failures failures)))
                     (gptel-runner--set-node-state run node 'failed failure)
                     (funcall done 'failed failure))))))))))
      (gptel-runner--set-node-state run node 'running)
      (dolist (child children)
        (if finalized
            (gptel-runner--skip-subtree run child 'parallel-finished)
          (gptel-runner--execute-node
           run child (lambda (state value) (joined child state value))))))))

(defun gptel-runner--execute-try (run node done)
  "Execute recovery NODE in RUN, checkpointing phases before invoking DONE."
  (let* ((props (gptel-runner-node-properties node))
         (body (plist-get props :body))
         (handler (plist-get props :catch))
         (cleanup (plist-get props :finally))
         (states (if (plist-member props :catch-states)
                     (plist-get props :catch-states) '(failed)))
         (slot (list 'gptel-runner-try (gptel-runner-node-id node)))
         (checkpoint (or (gptel-runner-get run slot) '(:phase body)))
         (generation (gptel-runner-run-generation run))
         finalized)
    (cl-labels
        ((live-p ()
           (and (not finalized)
                (= generation (gptel-runner-run-generation run))
                (eq (gptel-runner-run-state run) 'running)))
         (remember (data)
           (setq checkpoint data)
           (puthash slot data (gptel-runner-run-blackboard run))
           (gptel-runner--checkpoint run))
         (reset (child)
           (when child
             (gptel-runner--rewind-subtree run child)))
         (finish (state value)
           (when (live-p)
             (setq finalized t)
             (when (eq state 'succeeded)
               (remember (list :phase 'complete :state state :value value))
               (when-let* ((key (plist-get props :save-as)))
                 (gptel-runner--put-node-output run node key value)))
             (gptel-runner--set-node-state run node state value)
             (funcall done state value)))
         (cancel (state value)
           ;; In particular, aborting a sibling in a fail-fast parallel must
           ;; not enqueue a new cleanup call in the cancelled subtree.
           (dolist (child (list handler cleanup))
             (when child (gptel-runner--skip-subtree run child 'try-cancelled)))
           (finish state value))
         (after-cleanup (state value)
           (when (live-p)
             (if (eq state 'succeeded)
                 (let ((outcome-state (plist-get checkpoint :state))
                       (outcome-value (plist-get checkpoint :value)))
                   ;; A later retry targets the phase whose outcome cleanup
                   ;; preserved.  A cleanup failure instead resumes cleanup.
                   (remember (plist-put checkpoint :phase
                                        (plist-get checkpoint :source)))
                   (finish outcome-state outcome-value))
               (finish state value))))
         (finalize (source state value)
           (remember (list :phase 'finally :source source
                           :state state :value value))
           (if cleanup
               (gptel-runner--execute-node run cleanup #'after-cleanup)
             (after-cleanup 'succeeded nil)))
         (after-handler (state value)
           (when (live-p)
             (if (eq state 'cancelled)
                 (cancel state value)
               (finalize 'catch state value))))
         (recover ()
           (reset cleanup)
           (gptel-runner--execute-node run handler #'after-handler))
         (after-body (state value)
           (when (live-p)
             (when-let* ((key (plist-get props :error-as)))
               (gptel-runner--put-node-output
                run node key (unless (eq state 'succeeded)
                               (list :node (gptel-runner-node-id body)
                                     :state state :value value))))
             (cond
              ((eq state 'cancelled) (cancel state value))
              ((and handler (memq state states))
               (remember (list :phase 'catch))
               (recover))
              (t
               (when handler
                 (gptel-runner--skip-subtree run handler 'try-not-caught))
               (finalize 'body state value))))))
      (gptel-runner--set-node-state run node 'running)
      (pcase (plist-get checkpoint :phase)
        ('catch (recover))
        ('finally
         (if cleanup
             (gptel-runner--execute-node run cleanup #'after-cleanup)
           (after-cleanup 'succeeded nil)))
        (_
         (reset cleanup)
         (reset handler)
         (when-let* ((key (plist-get props :error-as)))
           (if (gptel-runner-get run slot)
               (gptel-runner--rewind-outputs run node key)
             (gptel-runner--remember-output-write run node key t)
             (remhash key (gptel-runner-run-blackboard run))))
         (remember (list :phase 'body))
         (gptel-runner--execute-node run body #'after-body))))))

(defun gptel-runner--quiesce-finalization (run subtree state value)
  "Stop RUN's current work and finish entered SUBTREE nodes as STATE/VALUE."
  (setf (gptel-runner-run-state run) 'finishing)
  (cl-incf (gptel-runner-run-generation run))
  (gptel-runner--stop-duration-clock run)
  (dolist (call (copy-sequence (gptel-runner-run-calls run)))
    (unless (gptel-runner--call-terminal-p call)
      ;; Teardown may invoke driver callbacks or Elisp process sentinels.
      ;; They must never schedule more work in the phase being left.
      (setf (gptel-runner-call-on-complete call) nil)
      (gptel-runner-abort-call call 'run-finalization)))
  (gptel-runner-map-nodes
   (lambda (node)
     (when (eq (gethash (gptel-runner-node-id node)
                        (gptel-runner-run-node-states run)) 'running)
       (gptel-runner--set-node-state run node state value)))
   subtree))

(defun gptel-runner--complete-finalization (run state value)
  "Record finalizer STATE and VALUE, then publish RUN's original outcome."
  ;; Quiescence deliberately advances the generation.  Errors raised by this
  ;; transition belong to that new generation, unlike an obsolete caller's
  ;; later errors after a reentrant pause, resume, or cancellation.
  (let ((generation (1+ (gptel-runner-run-generation run))))
    (condition-case err
        (gptel-runner--complete-finalization-1 run state value)
      ((error quit) (gptel-runner--execution-error run generation err)))))

(defun gptel-runner--complete-finalization-1 (run state value)
  "Complete RUN's finalization transition with finalizer STATE and VALUE."
  (let* ((root (gptel-runner--source-root run))
         (finalizer (plist-get (gptel-runner-node-properties root) :finally))
         (record (gptel-runner-run-finalization run))
         (body (plist-get record :body)))
    (gptel-runner--quiesce-finalization run finalizer state value)
    (setq record (plist-put record :phase 'complete)
          record (plist-put record :result (list :state state :value value))
          record (plist-put record :budget
                            (copy-gptel-runner-budget (gptel-runner-run-budget run)))
          record (plist-put record :duration-remaining
                            (gptel-runner-run-duration-remaining run)))
    (setf (gptel-runner-run-finalization run) record
          (gptel-runner-run-budget run) (plist-get record :body-budget)
          (gptel-runner-run-duration-remaining run) (plist-get record :body-duration))
    (gptel-runner--set-node-state run root (plist-get body :state)
                                (plist-get body :value))
    (gptel-runner--emit run 'finalization-completed root nil
                        (plist-get record :result))
    (gptel-runner--terminalize-run run (plist-get body :state)
                                 (plist-get body :value))))

(defun gptel-runner--execute-finalizer (run)
  "Execute or resume RUN's finalizer using its remaining private allowance."
  (let ((generation (gptel-runner-run-generation run))
        (finalizer (plist-get (gptel-runner-node-properties
                              (gptel-runner--source-root run)) :finally)))
    (gptel-runner--execute-node
     run finalizer
     (lambda (state value)
       (when (and (= generation (gptel-runner-run-generation run))
                  (eq (gptel-runner-run-state run) 'running))
         (gptel-runner--complete-finalization run state value))))))

(defun gptel-runner--finalize-run (run state value)
  "Handle terminal STATE and VALUE for RUN's explicit finalization wrapper."
  (let ((generation (1+ (gptel-runner-run-generation run)))
        (body-budget (gptel-runner-run-budget run)))
    (condition-case err
        (gptel-runner--finalize-run-1 run state value)
      ((error quit)
       (when (and (= generation (gptel-runner-run-generation run))
                  (eq (gptel-runner-run-state run) 'finishing)
                  (not (gptel-runner-run-finalization run)))
         ;; A cleanup or observer may have interrupted initial quiescence
         ;; before the body outcome was recorded.  Preserve it for recovery.
         (setf (gptel-runner-run-finalization run)
               (list :phase 'finalizing :body (list :state state :value value)
                     :body-budget body-budget
                     :body-duration (gptel-runner-run-duration-remaining run))))
       (gptel-runner--execution-error run generation err)))))

(defun gptel-runner--finalize-run-1 (run state value)
  "Perform RUN's finalization transition for body STATE and VALUE."
  (pcase (plist-get (gptel-runner-run-finalization run) :phase)
    ('complete nil)
    ('finalizing (gptel-runner--complete-finalization run state value))
    (_
     (let* ((root (gptel-runner--source-root run))
            (props (gptel-runner-node-properties root))
            (finalizer (plist-get props :finally))
            (skip (cond
                   ((and (eq state 'cancelled)
                         (not (eq (plist-get props :on-cancel) 'finalize)))
                    'run-cancelled)
                   ((and (eq state 'failed)
                         (eq (gptel-runner--option :on-budget-exhausted props nil 'defer)
                             'defer)
                         (or (and (listp value)
                                  (eq (plist-get value :type) 'iteration-budget))
                             (gptel-runner--failure-budget-kinds
                              run (plist-get props :body) value)))
                    'budget-exhausted))))
       (gptel-runner--quiesce-finalization run (plist-get props :body) state value)
       (setf (gptel-runner-run-finalization run)
             (list :phase (if skip 'complete 'finalizing)
                   :body (list :state state :value value)
                   :body-budget (gptel-runner-run-budget run)
                   :body-duration (gptel-runner-run-duration-remaining run)))
       (if skip
           (progn
             (gptel-runner--skip-subtree run finalizer skip)
             (setf (gptel-runner-run-finalization run)
                   (plist-put (gptel-runner-run-finalization run) :result
                              (list :state 'skipped :value skip)))
             (gptel-runner--set-node-state run root state value)
             (gptel-runner--emit run 'finalization-skipped root nil skip)
             (gptel-runner--terminalize-run run state value))
         (setf (gptel-runner-run-budget run)
               (gptel-runner-budget-create
                :max-duration (plist-get props :max-duration)
                :max-calls (gptel-runner--option :max-calls props nil 1)
                :max-requests (gptel-runner--option :max-requests props nil 1))
               (gptel-runner-run-duration-remaining run) (plist-get props :max-duration)
               (gptel-runner-run-state run) 'running)
         (let ((generation (gptel-runner-run-generation run)))
           (gptel-runner--emit run 'finalization-started root nil
                               (plist-get (gptel-runner-run-finalization run) :body))
           (when (and (= generation (gptel-runner-run-generation run))
                      (eq (gptel-runner-run-state run) 'running))
             (gptel-runner--start-execution run))))))))

(defun gptel-runner--execute-finalize (run node done)
  "Execute the body of finalization NODE in RUN, forwarding its result to DONE."
  (let ((generation (gptel-runner-run-generation run)))
    (gptel-runner--set-node-state run node 'running)
    (gptel-runner--execute-node
     run (plist-get (gptel-runner-node-properties node) :body)
     (lambda (state value)
       (when (and (= generation (gptel-runner-run-generation run))
                  (eq (gptel-runner-run-state run) 'running))
         (funcall done state value))))))

(defun gptel-runner--execute-node (run node done)
  "Execute NODE in RUN, then call DONE with terminal state and value."
  (let ((generation (gptel-runner-run-generation run)))
    (condition-case err
        (gptel-runner--execute-node-1
         run node (gptel-runner--continuation run done node))
      ((error quit) (gptel-runner--execution-error run generation err)))))

(defun gptel-runner--execute-node-1 (run node done)
  "Execute NODE in RUN with the scheduler-wrapped completion DONE."
  (let ((saved-state
         (gethash (gptel-runner-node-id node)
                  (gptel-runner-run-node-states run) 'pending)))
    (cond
     ((eq saved-state 'succeeded)
      (let ((outcome (gethash (gptel-runner-node-id node)
                              (gptel-runner-run-node-outcomes run))))
        (funcall done 'succeeded
                 (if (plist-member outcome :value)
                     (plist-get outcome :value)
                   ;; Older v2 snapshots have no node outcomes.  Retain their
                   ;; previous resume behavior without inventing public data.
                   (if (eq (gptel-runner-node-kind node) 'try)
                       (plist-get (gptel-runner-get
                                   run (list 'gptel-runner-try
                                             (gptel-runner-node-id node))) :value)
                     (when (memq (gptel-runner-node-kind node) '(agent elisp))
                       (when-let* ((key (plist-get
                                        (gptel-runner-node-properties node)
                                        :save-as)))
                         (gptel-runner-get run key))))))))
     ((not (eq (gptel-runner-run-state run) 'running)) nil)
     (t
      (when (eq saved-state 'skipped)
        (gptel-runner--reset-node-state run (gptel-runner-node-id node)))
      (pcase (gptel-runner-node-kind node)
        ('agent (gptel-runner--execute-agent run node done))
        ('elisp (gptel-runner--execute-elisp run node done))
        ('sequence (gptel-runner--execute-sequence run node done))
        ('branch (gptel-runner--execute-branch run node done))
        ('repeat (gptel-runner--execute-repeat run node done))
        ('parallel (gptel-runner--execute-parallel run node done))
        ('try (gptel-runner--execute-try run node done))
        ('finalize (gptel-runner--execute-finalize run node done))
        (_ (funcall done 'failed
                    (list :type 'invalid-node
                          :kind (gptel-runner-node-kind node)))))))))

(defun gptel-runner--option (key explicit defaults fallback)
  "Select KEY from EXPLICIT, DEFAULTS, or FALLBACK."
  (cond ((plist-member explicit key) (plist-get explicit key))
        ((plist-member defaults key) (plist-get defaults key))
        (t fallback)))

(defun gptel-runner--input-blackboard (inputs)
  "Validate INPUTS and return a fresh blackboard containing their values.
INPUTS is an alist or hash table.  Runner-owned history keys are reserved."
  (let ((table (make-hash-table :test #'equal)))
    (cl-labels
        ((add (key value)
           (when (memq key (list gptel-runner-decisions-key
                                gptel-runner-continuations-key))
             (user-error "Input key %S is reserved by gptel-runner" key))
           (puthash (copy-tree key t) (copy-tree value t) table)))
      (cond
       ((hash-table-p inputs) (maphash #'add inputs))
       ((and (proper-list-p inputs) (cl-every #'consp inputs))
        (dolist (entry inputs) (add (car entry) (cdr entry))))
       (t (user-error ":inputs must be an alist or hash table"))))
    table))

(defun gptel-runner--start-execution (run)
  "Start RUN's active clock and enter its workflow or pending finalizer."
  (unless (and gptel-runner--defer-run-start
               (funcall gptel-runner--defer-run-start run))
    (let ((generation (gptel-runner-run-generation run)))
      (gptel-runner--start-duration-clock run)
      ;; Expiry can start finalization itself, invalidating this generation.
      (when (and (= generation (gptel-runner-run-generation run))
                 (eq (gptel-runner-run-state run) 'running))
        (if (eq (plist-get (gptel-runner-run-finalization run) :phase) 'finalizing)
            (gptel-runner--execute-finalizer run)
          (gptel-runner--execute-node
           run (gptel-runner-workflow-root (gptel-runner-run-workflow run))
           (lambda (state value)
             (when (eq (gptel-runner-run-state run) 'running)
               (gptel-runner--finish-run run state value)))))))))

(cl-defun gptel-runner-start
    (workflow &rest arguments
              &key goal workspace inputs driver max-requests max-calls
              max-concurrency max-duration allow-writes completion
              allow-unconfirmed-tools auto-approve-tools decision-memory persist context callback
              &allow-other-keys)
  "Start WORKFLOW with keyword ARGUMENTS and return its run.
Agent calls are asynchronous; admitted Elisp steps run synchronously.
GOAL and WORKSPACE describe the task.  Agent and Elisp nodes may override
WORKSPACE with their own `:workspace' property.  An omitted WORKSPACE uses
the workflow's `:workspace' default, or `default-directory'.  INPUTS is an
alist or hash table copied into the run blackboard before any node starts.
DRIVER defaults to `gptel-runner-default-driver'.  Agent workflows load
the gptel adapter when no driver is configured.  Elisp-only workflows
need no driver.
MAX-REQUESTS, MAX-CALLS, MAX-CONCURRENCY, and
MAX-DURATION override workflow defaults.  MAX-DURATION is a positive finite
number of seconds or nil for unlimited duration.  ALLOW-WRITES must be
explicitly non-nil for any workflow containing a write step.
Non-nil ALLOW-UNCONFIRMED-TOOLS skips gptel tool confirmations, including
approval for reads outside the working directory.  It defaults to the
workflow's setting.  Pass nil to restore the usual policy for this run.
AUTO-APPROVE-TOOLS set to t automatically accepts all tool confirmations,
including outside edits and tools in subagents and child discussions.
It defaults to the workflow's setting, normally nil.  Tool policies,
questions, and explicit workflow pauses still apply.
DECISION-MEMORY controls automatic propagation of recorded decisions and
defaults to non-nil.
CONTEXT adds run-wide starting context to the workflow's own context.
COMPLETION defaults to `handoff'.  Set it to `response' to use a model's
ordinary final reply as its output.  Agent steps may override this option.
PERSIST enables versioned snapshots at workflow checkpoints.
CALLBACK runs exactly once with the terminal run."
  (ignore workspace max-requests max-calls max-concurrency max-duration
          allow-unconfirmed-tools auto-approve-tools decision-memory completion)
  (let* ((definition
          (cond ((gptel-runner-workflow-p workflow) workflow)
                ((symbolp workflow)
                 (or (gethash workflow gptel-runner--workflows)
                     (user-error "Unknown gptel-runner workflow: %S" workflow)))
                ((gptel-runner-node-p workflow)
                 (gptel-runner-workflow-create :name nil :options nil
                                               :root workflow))
                (t (user-error "Invalid workflow: %S" workflow))))
         (defaults (gptel-runner-workflow-options definition))
         (root (gptel-runner-workflow-root definition))
         (selected-workspace
          (gptel-runner--option :workspace arguments defaults default-directory))
         (directory
          (progn
            (unless (or (null selected-workspace)
                        (and (stringp selected-workspace)
                             (not (string-empty-p selected-workspace))))
              (user-error ":workspace must be a non-empty directory name"))
            (file-name-as-directory
             (file-truename (or selected-workspace default-directory)))))
         (blackboard (gptel-runner--input-blackboard inputs))
         (options
          (list :max-requests
                (gptel-runner--option :max-requests arguments defaults nil)
                :max-calls
                (gptel-runner--option :max-calls arguments defaults nil)
                :max-concurrency
                (gptel-runner--option :max-concurrency arguments defaults 1)
                :max-duration
                (gptel-runner--option :max-duration arguments defaults nil)
                :allow-writes allow-writes
                :allow-unconfirmed-tools
                (gptel-runner--option :allow-unconfirmed-tools arguments defaults nil)
                :auto-approve-tools
                (gptel-runner--option :auto-approve-tools arguments defaults nil)
                :completion (gptel-runner--option :completion arguments defaults 'handoff)
                :decision-memory (gptel-runner--option
                                  :decision-memory arguments defaults t)
                ;; Keep the launch inputs separate from mutable outputs.
                ;; A workflow can overwrite even its own input keys.
                :inputs (let (entries)
                          (maphash (lambda (key value) (push (cons key value) entries))
                                   blackboard)
                          (copy-tree (nreverse entries) t))
                :context context
                :persist (gptel-runner--option
                          :persist arguments defaults persist))))
    (unless (file-directory-p directory)
      (user-error "Run workspace is not a directory: %s" directory))
    (unless (memq (plist-get options :completion) '(handoff response))
      (user-error ":completion must be handoff or response"))
    (unless (booleanp (plist-get options :auto-approve-tools))
      (user-error ":auto-approve-tools must be t or nil"))
    (when (and (plist-get options :persist)
               (null (gptel-runner-workflow-name definition)))
      (user-error "Persistent runs require a named workflow"))
    (unless (and (integerp (plist-get options :max-concurrency))
                 (> (plist-get options :max-concurrency) 0))
      (user-error ":max-concurrency must be positive"))
    (when-let* ((duration (plist-get options :max-duration)))
      (unless (and (numberp duration) (> duration 0) (< duration 1.0e+INF))
        (user-error ":max-duration must be positive and finite")))
    (gptel-runner--validate-workflow
     root allow-writes directory
     (list (cons "workflow" (plist-get defaults :context))
           (cons "run" (plist-get options :context))))
    (let* ((budget (gptel-runner-budget-create
                    :max-requests (plist-get options :max-requests)
                    :max-calls (plist-get options :max-calls)
                    :max-duration (plist-get options :max-duration)))
           (run (gptel-runner-run-create
                 :id (gptel-runner--id "run") :workflow definition
                 :goal goal :workspace directory :state 'running
                 :blackboard blackboard
                 :node-states (make-hash-table :test #'equal)
                 :iterations (make-hash-table :test #'equal)
                 :repeat-limits (gptel-runner--workflow-repeat-limits root)
                 :events nil :budget budget :driver (gptel-runner--resolve-driver root driver)
                 :queue nil :active-calls nil :calls nil
                 :started-at (float-time) :callback callback :options options
                 :duration-remaining
                 (gptel-runner-budget-max-duration budget))))
      (puthash (gptel-runner-run-id run) run gptel-runner--runs)
      (gptel-runner--emit run 'run-started nil nil
                          (list :goal goal :workspace directory))
      (gptel-runner--start-execution run)
      (gptel-runner--checkpoint run)
      run)))

(defun gptel-runner--try-completed-children (run node)
  "Return children of try NODE whose outcomes are already checkpointed in RUN."
  (when (eq (gptel-runner-node-kind node) 'try)
    (let* ((props (gptel-runner-node-properties node))
           (phase (plist-get
                   (gptel-runner-get
                    run (list 'gptel-runner-try (gptel-runner-node-id node)))
                   :phase)))
      (delq nil
            (mapcar (lambda (key) (plist-get props key))
                    (pcase phase
                      ('catch '(:body))
                      ('finally '(:body :catch))
                      ('complete '(:body :catch :finally))))))))

(defun gptel-runner--prepare-repeat-for-resume (run node state)
  "Prepare the body of repeat NODE in RUN for recovery from STATE."
  (let* ((body (plist-get (gptel-runner-node-properties node) :body))
         (body-state (gethash (gptel-runner-node-id body)
                              (gptel-runner-run-node-states run))))
    (cond
     ((and (memq state '(blocked stalled)) (eq body-state 'succeeded))
      (gptel-runner--reset-subtree run body))
     ;; Older checkpoints only marked targeted retries.  Recover the
     ;; interrupted iteration before resetting the body's node state.
     ((memq body-state '(running failed blocked stalled cancelled))
      (puthash (list 'gptel-runner-retry-repeat (gptel-runner-node-id node))
               t (gptel-runner-run-blackboard run))))))

(defun gptel-runner--prepare-node-states-for-resume (run &optional subtree)
  "Reset unfinished node states in RUN, retaining completed work in SUBTREE.
SUBTREE defaults to the workflow root.  A completed but blocked or stalled
repeat starts a new body.  An interrupted body keeps its checkpoints."
  (let ((states (gptel-runner-run-node-states run)))
    (cl-labels
        ((walk (node)
           (let* ((id (gptel-runner-node-id node))
                  (state (gethash id states)))
             ;; Execution reuses a succeeded node as a whole, including
             ;; any failed children retained by a parallel join.
             (unless (memq state '(succeeded skipped))
               (when (eq (gptel-runner-node-kind node) 'repeat)
                 (gptel-runner--prepare-repeat-for-resume run node state))
               (when state (gptel-runner--reset-node-state run id))
               (let ((completed (gptel-runner--try-completed-children run node)))
                 (dolist (child (gptel-runner-node-children node))
                   (unless (memq child completed) (walk child))))))))
      (walk (or subtree (gptel-runner--source-root run))))))

(defun gptel-runner--supersede-paused-calls (run)
  "Retire unfinished calls in RUN except chats being reattached."
  (let (skipped cancel)
    ;; Invalidate the whole batch before teardown or a call-skipped observer
    ;; can deliver a result or start another turn on a sibling's old chat.
    (dolist (call (gptel-runner-run-calls run))
      (unless (or (gptel-runner--call-terminal-p call)
                  (memq call gptel-runner--resuming-chats))
        (cl-incf (gptel-runner-call-generation call))
        (setf (gptel-runner-call-on-complete call) nil)
        (if (memq (gptel-runner-call-state call) '(paused waiting-feedback))
            (progn
              (setf (gptel-runner-call-state call) 'skipped
                    (gptel-runner-call-finished-at call) (float-time))
              (push call skipped))
          ;; A live attempt needs driver cancellation, timer and slot release.
          (push call cancel))))
    (dolist (call (nreverse cancel))
      (gptel-runner-abort-call call 'superseded-by-resume))
    (dolist (call (nreverse skipped))
      (gptel-runner--emit run 'call-skipped
                          (gptel-runner-call-node call) call
                          'superseded-by-resume))))

(cl-defun gptel-runner--restart-run (run event data &optional callback)
  "Restart RUN from a safe checkpoint and emit EVENT containing DATA.
When CALLBACK is non-nil, replace the previous terminal callback with it."
  (when callback
    (setf (gptel-runner-run-callback run) callback
          (gptel-runner-run-callback-called run) nil))
  (let ((generation (gptel-runner-run-generation run)))
    (gptel-runner--supersede-paused-calls run)
    ;; An observer may have cancelled or resumed RUN, or started a revision
    ;; in one of the chats reserved for discussion.
    (when (or (/= generation (gptel-runner-run-generation run))
              (gptel-runner-run-active-calls run))
      (cl-return-from gptel-runner--restart-run run)))
  (let* ((root (gptel-runner--source-root run))
         (phase (plist-get (gptel-runner-run-finalization run) :phase))
         (finalizer (and (eq (gptel-runner-node-kind root) 'finalize)
                         (plist-get (gptel-runner-node-properties root) :finally)))
         (subtree (if (eq phase 'finalizing) finalizer root)))
    (when (eq phase 'complete)
      (gptel-runner--rewind-subtree run finalizer)
      (setf (gptel-runner-run-finalization run) nil))
    (gptel-runner--prepare-node-states-for-resume run subtree))
  (setf (gptel-runner-run-state run) 'running
        (gptel-runner-run-paused-at run) nil
        (gptel-runner-run-finished-at run) nil
        (gptel-runner-run-terminal-data run) nil
        (gptel-runner-run-queue run) nil)
  (let ((generation (cl-incf (gptel-runner-run-generation run))))
    (gptel-runner--emit run event nil nil data)
    (when (gptel-runner--continuation-current-p run generation nil)
      (gptel-runner--start-execution run)
      (gptel-runner--checkpoint run)))
  run)

(defun gptel-runner--feedback-in-progress-p (run)
  "Return non-nil if paused RUN has active or queued feedback work."
  ;; Pausing clears ordinary work, but a review can still acquire a slot.
  (or (gptel-runner-run-active-calls run)
      (gptel-runner-run-queue run)
      ;; Ordinary sends in a review chat use no scheduler slot.
      (and (fboundp 'gptel-runner-gptel-manual-feedback-p)
           (cl-some #'gptel-runner-gptel-manual-feedback-p
                    (gptel-runner-run-calls run)))))

(defun gptel-runner-resume-run (run &optional feedback callback)
  "Resume paused RUN with optional human FEEDBACK and CALLBACK.
Completed nodes remain complete.  The first unfinished agent prompt receives
FEEDBACK, and execution restarts from the workflow AST's safe checkpoint.
Wait for any active review requests to finish before resuming."
  (unless (eq (gptel-runner-run-state run) 'paused)
    (user-error "Run %s is not paused" (gptel-runner-run-id run)))
  (when (gptel-runner--feedback-in-progress-p run)
    (user-error "Wait for pending feedback before resuming the run"))
  (when feedback
    (puthash 'gptel-runner-resume-feedback feedback
             (gptel-runner-run-blackboard run)))
  (gptel-runner--restart-run
   run 'run-resumed (and feedback (list :feedback feedback)) callback))

(defun gptel-runner--resume-discussions (run)
  "Resume paused RUN with all its waiting chats held at their current turns.
Rebuild their continuations before sending feedback to a specific chat."
  (let ((gptel-runner--resuming-chats
         (cl-remove-if-not (lambda (call)
                             (eq (gptel-runner-call-state call) 'waiting-feedback))
                           (gptel-runner-run-calls run))))
    (gptel-runner-resume-run run)))

(defun gptel-runner--validate-extension-amount (value name integer-only)
  "Validate extension VALUE named NAME.
Require an integer when INTEGER-ONLY is non-nil."
  (when (and value
             (not (and (numberp value) (> value 0)
                       (or (not integer-only) (integerp value)))))
    (user-error "%s must be %s"
                name (if integer-only "a positive integer" "positive"))))

(defun gptel-runner--terminal-failure-data (run)
  "Return RUN's retained or session-local terminal failure data."
  (or (gptel-runner-run-terminal-data run)
      (when-let* ((event
                  (cl-find-if
                   (lambda (candidate)
                     (eq (gptel-runner-event-type candidate) 'run-failed))
                   (gptel-runner-run-events run) :from-end t)))
        (gptel-runner-event-data event))))

(defun gptel-runner--budget-kinds-at-limit (run)
  "Return finite run-level budget kinds with no capacity left in RUN."
  (let ((budget (gptel-runner-run-budget run)))
    (delq
     nil
     (list
      (and (gptel-runner-budget-max-requests budget)
           (>= (gptel-runner-budget-requests budget)
               (gptel-runner-budget-max-requests budget))
           'requests)
      (and (gptel-runner-budget-max-calls budget)
           (>= (gptel-runner-budget-calls budget)
               (gptel-runner-budget-max-calls budget))
           'calls)
      (and (gptel-runner-budget-max-duration budget)
           (numberp (gptel-runner-run-duration-remaining run))
           (<= (gptel-runner-run-duration-remaining run) 0)
           'duration)))))

(defun gptel-runner--provider-failure-p (run node)
  "Whether retrying failed NODE in RUN requires another provider attempt.
Parallel minimums replace their children's errors with counts.  Follow
only failed branches that recovery will revisit, excluding handled errors
and finalizers with a separate budget."
  (let* ((outcome (gethash (gptel-runner-node-id node)
                           (gptel-runner-run-node-outcomes run)))
         (failure (plist-get outcome :value)))
    (when (and (eq (plist-get outcome :state) 'failed) (listp failure))
      (pcase (plist-get failure :type)
        ((or 'permanent 'request-error 'driver-error) t)
        ('budget (memq (plist-get failure :kind) '(calls requests)))
        ('minimum-successes
         (let ((completed (gptel-runner--try-completed-children run node))
               (finalizer (and (eq (gptel-runner-node-kind node) 'finalize)
                               (plist-get (gptel-runner-node-properties node) :finally))))
           (cl-some (lambda (child)
                      (and (not (eq child finalizer))
                           (not (memq child completed))
                           (gptel-runner--provider-failure-p run child)))
                    (gptel-runner-node-children node))))))))

(defun gptel-runner--failure-budget-kinds (run node failure)
  "Return the limits requiring extension for NODE's FAILURE in RUN."
  (let ((type (and (listp failure) (plist-get failure :type)))
        (at-limit (gptel-runner--budget-kinds-at-limit run)))
    (cond
     ((eq type 'budget)
      (delete-dups (cons (plist-get failure :kind) at-limit)))
     ;; The compact snapshot classification can be just `other'.  Node
     ;; outcomes preserve the provider diagnosis even after a worker exits.
     ((and (or (memq 'calls at-limit) (memq 'requests at-limit))
           node (gptel-runner--provider-failure-p run node))
      at-limit))))

(defun gptel-runner--exhausted-budget-kinds (run)
  "Return run-level budget kinds exhausted by failed RUN.
For snapshots written before terminal data was retained, infer exhaustion from
finite limits whose accounting has reached the limit."
  (if-let* ((failure (gptel-runner--terminal-failure-data run)))
      (gptel-runner--failure-budget-kinds
       run (and (gptel-runner-run-workflow run) (gptel-runner--source-root run))
       failure)
    (gptel-runner--budget-kinds-at-limit run)))

(defun gptel-runner--extension-for-kind
    (kind additional-requests additional-calls additional-duration)
  "Return the requested extension for budget KIND.
ADDITIONAL-REQUESTS, ADDITIONAL-CALLS, and ADDITIONAL-DURATION are the
candidate increments."
  (pcase kind
    ('requests additional-requests)
    ('calls additional-calls)
    ('duration additional-duration)))

(defun gptel-runner--extend-budget (run slot amount)
  "Increase RUN's finite budget SLOT by AMOUNT when AMOUNT is non-nil."
  (when amount
    (let* ((budget (gptel-runner-run-budget run))
           (current
            (pcase slot
              ('requests (gptel-runner-budget-max-requests budget))
              ('calls (gptel-runner-budget-max-calls budget))
              ('duration (gptel-runner-budget-max-duration budget))))
           (new (and current (+ current amount))))
      (when new
        (pcase slot
          ('requests
           (setf (gptel-runner-budget-max-requests budget) new))
          ('calls
           (setf (gptel-runner-budget-max-calls budget) new))
          ('duration
           (setf (gptel-runner-budget-max-duration budget) new
                 (gptel-runner-run-duration-remaining run)
                 (+ (or (gptel-runner-run-duration-remaining run) 0)
                    amount))))
        (setf (gptel-runner-run-options run)
              (plist-put (gptel-runner-run-options run)
                         (intern (format ":max-%s" slot)) new))))))

(defun gptel-runner--record-live-extension
    (run additional-requests additional-calls additional-duration)
  "Record live budget increments in RUN's retained extension context.
ADDITIONAL-REQUESTS, ADDITIONAL-CALLS, and ADDITIONAL-DURATION are the
increments to accumulate."
  (let ((context (copy-sequence
                  (or (gptel-runner-run-extension-context run)
                      '(:kind run)))))
    (dolist (entry `((:additional-requests . ,additional-requests)
                     (:additional-calls . ,additional-calls)
                     (:additional-duration . ,additional-duration)))
      (when (cdr entry)
        (setq context
              (plist-put context (car entry)
                         (+ (or (plist-get context (car entry)) 0)
                            (cdr entry))))))
    (setf (gptel-runner-run-extension-context run) context)))

(defun gptel-runner--extend-live-budgets
    (run state additional-requests additional-calls additional-duration
         callback)
  "Extend finite budgets for RUN without restarting it from STATE.
ADDITIONAL-REQUESTS, ADDITIONAL-CALLS, and ADDITIONAL-DURATION are the
validated requested increments.
CALLBACK, when non-nil, replaces the callback for the next terminal state."
  (when (eq (plist-get (gptel-runner-run-finalization run) :phase) 'finalizing)
    (user-error "Run finalization has its own fixed allowance"))
  (let* ((budget (gptel-runner-run-budget run))
         (requests (and (gptel-runner-budget-max-requests budget)
                        additional-requests))
         (calls (and (gptel-runner-budget-max-calls budget)
                     additional-calls))
         (duration (and (gptel-runner-budget-max-duration budget)
                        additional-duration))
         (clock-running (and duration (gptel-runner-run-active-started-at run))))
    (unless (or requests calls duration)
      (user-error "None of the requested budgets has a finite limit"))
    ;; Account for elapsed active time before replacing the duration timer.
    (when clock-running
      (gptel-runner--stop-duration-clock run))
    (gptel-runner--extend-budget run 'requests requests)
    (gptel-runner--extend-budget run 'calls calls)
    (gptel-runner--extend-budget run 'duration duration)
    (when clock-running
      (gptel-runner--start-duration-clock run))
    (gptel-runner--record-live-extension run requests calls duration)
    (when callback
      (setf (gptel-runner-run-callback run) callback
            (gptel-runner-run-callback-called run) nil))
    (gptel-runner--emit
     run 'run-extended nil nil
     (list :previous-state state :restarted nil
           :additional-requests requests
           :additional-calls calls
           :additional-duration duration))
    (gptel-runner--checkpoint run)
    run))

(defun gptel-runner--context-extension-for-kind (context kind)
  "Return CONTEXT's previously authorized extension for budget KIND."
  (plist-get context (intern (format ":additional-%s" kind))))

(defun gptel-runner--reapply-extension-budgets (run context kinds)
  "Reapply CONTEXT's budget increments for exhausted KINDS in RUN.
Return an ordered plist describing the increments that were reapplied."
  (let (reapplied)
    (dolist (kind kinds)
      (let ((amount (gptel-runner--context-extension-for-kind context kind)))
        (gptel-runner--extend-budget run kind amount)
        (setq reapplied
              (plist-put reapplied
                         (intern (format ":additional-%s" kind)) amount))))
    reapplied))

(defun gptel-runner--repeat-context-node (run context failure)
  "Return the repeat node in CONTEXT when FAILURE exhausted it in RUN."
  (when (and (eq (plist-get failure :type) 'iteration-budget)
             (eq (plist-get context :kind) 'repeat))
    (let* ((root (gptel-runner-workflow-root
                  (gptel-runner-run-workflow run)))
           (node-id (plist-get context :node-id))
           (node (gptel-runner--find-node root node-id)))
      (when (and node
                 (eq (gptel-runner-node-kind node) 'repeat)
                 (eq (gethash node-id (gptel-runner-run-node-states run))
                     'failed)
                 (>= (gptel-runner-iteration run node-id)
                     (gptel-runner--repeat-limit run node)))
        node))))

(defun gptel-runner--retry-node-path (run node-id)
  "Return the path to an executed step NODE-ID in RUN, or signal an error."
  (let ((root (gptel-runner-workflow-root (gptel-runner-run-workflow run))))
    (cl-labels
        ((walk (node)
           (if (equal (gptel-runner-node-id node) node-id)
               (list node)
             (when-let* ((path (cl-some #'walk
                                       (gptel-runner-node-children node))))
               (cons node path)))))
      (let* ((path (walk root))
             (target (car (last path))))
        (when (and (eq (gptel-runner-node-kind root) 'finalize)
                   (memq (plist-get (gptel-runner-node-properties root) :finally) path))
          (user-error "Retry targets must be in the workflow body"))
        (unless (and target (memq (gptel-runner-node-kind target) '(agent elisp)))
          (user-error "No agent or Elisp node %S in this workflow" node-id))
        (dolist (node path)
          (unless (memq (gethash (gptel-runner-node-id node)
                                (gptel-runner-run-node-states run))
                        '(succeeded failed blocked stalled cancelled running))
            (user-error "Node %S is not on an executed workflow path" node-id)))
        path))))

(defun gptel-runner--rewind-entries (run node &optional key)
  "Return undo entries for NODE in RUN, or only its own write to KEY."
  (let ((record (gethash (gptel-runner-node-id node)
                         (gptel-runner-run-output-undo run))))
    (if key (when-let* ((entry (assoc key (plist-get record :own)))) (list entry))
      (plist-get record :subtree))))

(defun gptel-runner--rewind-outputs (run node &optional key)
  "Undo writes from NODE's current execution in RUN.
With KEY, undo only NODE's own write to KEY and leave its children alone."
  (let* ((table (gptel-runner-run-output-undo run))
         (id (gptel-runner-node-id node))
         (record (gethash id table))
         (own (plist-get record :own))
         (entries (gptel-runner--rewind-entries run node key))
         (board (gptel-runner-run-blackboard run)))
    (dolist (entry entries)
      (let ((key (car entry))
            (previous (cadr entry)))
        (if (consp previous) (puthash key (car previous) board) (remhash key board))
        ;; A restored value from outside this iteration was never collected.
        (dolist (repeat (nth 2 entry))
          (when (= (cdr repeat) (gptel-runner-iteration run (car repeat)))
            (let ((writes (gptel-runner-run-repeat-writes run)))
              (puthash (car repeat) (remove key (gethash (car repeat) writes))
                       writes))))))
    (when (and key entries)
      (puthash id (plist-put (copy-sequence record) :own (remq (car entries) own)) table))))

(defun gptel-runner--rewind-subtree (run node)
  "Restore the values displaced by NODE, then reset its execution in RUN."
  (gptel-runner--rewind-outputs run node)
  (gptel-runner--reset-subtree run node))

(defun gptel-runner--retry-rewinds (run path)
  "List whole subtrees and individual node writes to undo along PATH in RUN.
Undo later writers first so each restores its immediate predecessor."
  (let (operations)
    (while (cdr path)
      (let* ((node (pop path))
             (child (car path))
             (kind (gptel-runner-node-kind node))
             (props (gptel-runner-node-properties node)))
        (when (memq kind '(parallel try))
          (when-let* ((key (plist-get props :save-as)))
            (push (list node key) operations)))
        (when (memq kind '(sequence try))
          (dolist (later (reverse (cdr (memq child (gptel-runner-node-children node)))))
            (push (list later) operations)))
        (when (and (eq kind 'try) (eq child (plist-get props :body)))
          (when-let* ((key (plist-get props :error-as)))
            (push (list node key) operations)))
        (when (and (eq kind 'finalize)
                   (eq (plist-get (gptel-runner-run-finalization run) :phase) 'complete))
          (push (list (plist-get props :finally)) operations))))
    (nreverse (cons (list (car path)) operations))))

(defun gptel-runner--validate-rewinds (run operations)
  "Check that OPERATIONS in RUN can restore every displaced value.
Snapshots that predate write tracking may omit an overwritten value."
  (let ((old-values (make-hash-table :test #'equal)))
    (dolist (operation operations)
      (dolist (entry (apply #'gptel-runner--rewind-entries run operation))
        (puthash (car entry) (cadr entry) old-values)))
    (maphash (lambda (key previous)
               (when (eq previous 'unavailable)
                 (user-error (concat "Snapshot lacks the earlier value of %S. "
                                     "Retry from a known writer or start a new run with its inputs")
                             key)))
             old-values)))

(defun gptel-runner--prepare-retry-path (run path operations)
  "Undo OPERATIONS and reset ancestors on PATH for a targeted retry of RUN."
  (dolist (operation operations)
    (if (cdr operation)
        (apply #'gptel-runner--rewind-outputs run operation)
      (gptel-runner--rewind-subtree run (car operation))))
  (while (cdr path)
    (let* ((node (pop path))
           (child (car path))
           (id (gptel-runner-node-id node))
           (props (gptel-runner-node-properties node)))
      (pcase (gptel-runner-node-kind node)
        ('finalize (setf (gptel-runner-run-finalization run) nil))
        ('try
         (let ((phase (cond ((eq child (plist-get props :body)) 'body)
                            ((eq child (plist-get props :catch)) 'catch)
                            (t 'finally)))
               (slot (list 'gptel-runner-try id)))
           (puthash slot (plist-put (copy-sequence (gptel-runner-get run slot)) :phase phase)
                    (gptel-runner-run-blackboard run))))
        ('repeat
         (puthash (list 'gptel-runner-retry-repeat id) t (gptel-runner-run-blackboard run))))
      (gptel-runner--reset-node-state run id))))

(cl-defun gptel-runner-retry (run &key from-node feedback callback)
  "Retry unsuccessful RUN from its safe checkpoint without changing its goal.
RUN may be a run object or its displayed string identifier.  By default,
completed work is kept except in completed blocked or stalled repeat bodies,
which restart as a whole.  The failed, blocked, stalled, or cancelled
checkpoint is reset and retried; later skipped nodes remain gated until it
succeeds.

FROM-NODE explicitly selects an executed agent or Elisp node by ID, even if it
succeeded but its verdict blocked a surrounding loop.  Rerun that node and
later sequence nodes, retaining earlier results and independent parallel
siblings.  Shared output keys regain their displaced values before retry.
Older snapshots can lack those values, in which case retry signals an error.
Enclosing repeats retain their history and consume another
iteration on completion.  FEEDBACK is an optional string added to the selected
agent's next prompt, or the next dispatched agent prompt when FROM-NODE is nil
or selects an Elisp step.

Budget-exhaustion failures must normally use `gptel-runner-extend', and repeat
limits must normally use `gptel-runner-extend-repeat'.  When the failed work
was started by either extension command, retry reuses that command's increment
for any capacity that the failed attempt exhausted.  When CALLBACK is non-nil,
use it for the retried run's next terminal transition."
  (setq run (gptel-runner--resolve-run run))
  (unless (or (null feedback) (stringp feedback))
    (user-error "FEEDBACK must be a string"))
  (when feedback
    (setq feedback (string-trim feedback))
    (when (string-empty-p feedback) (setq feedback nil)))
  (let ((state (gptel-runner-run-state run)))
    (unless (memq state '(failed blocked stalled cancelled))
      (user-error "Run %s is not retryable from state %s"
                  (gptel-runner-run-id run) state))
    (let* ((path (and from-node (gptel-runner--retry-node-path run from-node)))
           (rewinds (and path (gptel-runner--retry-rewinds run path)))
           (failure (and (eq state 'failed)
                         (gptel-runner--terminal-failure-data run)))
           (budgets (and (eq state 'failed)
                         (gptel-runner--budget-kinds-at-limit run)))
           ;; Retrying a local error needs no provider capacity.  If a later
           ;; agent needs more, its ordinary dispatch enforces that budget.
           (budgets (if (and (memq (plist-get failure :type)
                                  '(elisp-error elisp-timeout))
                             (or (null path)
                                 (eq (gptel-runner-node-kind (car (last path)))
                                     'elisp)))
                        (remq 'calls (remq 'requests budgets))
                      budgets))
           (context (gptel-runner-run-extension-context run))
           (missing
            (cl-remove-if
             (lambda (kind)
               (gptel-runner--context-extension-for-kind context kind))
             budgets))
           (repeat-node
            (and failure
                 (gptel-runner--repeat-context-node run context failure)))
           (repeat-failure
            (and (listp failure)
                 (eq (plist-get failure :type) 'iteration-budget))))
      (gptel-runner--validate-rewinds run rewinds)
      ;; Validate every needed increment before mutating any limit.
      (when (and budgets missing)
        (user-error
         (concat "Run exhausted budget %S; use gptel-runner-extend "
                 "with the corresponding :additional-* value")
         budgets))
      (when (and repeat-failure (not repeat-node))
        (user-error
         (concat "Run exhausted a repeat limit; use "
                 "gptel-runner-extend-repeat")))
      (let ((reapplied
             (and budgets
                  (gptel-runner--reapply-extension-budgets
                   run context budgets)))
            repeat-data)
        (when repeat-node
          (let* ((node-id (gptel-runner-node-id repeat-node))
                 (old-limit (gptel-runner--repeat-limit run repeat-node))
                 (additional (plist-get context :additional-iterations))
                 (new-limit (+ old-limit additional)))
            (puthash node-id new-limit (gptel-runner-run-repeat-limits run))
            (unless path
              (gptel-runner--reset-subtree
               run (plist-get (gptel-runner-node-properties repeat-node) :body)))
            (setq repeat-data
                  (list :node-id node-id :additional additional
                        :old-limit old-limit :new-limit new-limit))))
        (when path (gptel-runner--prepare-retry-path run path rewinds))
        (remhash 'gptel-runner-retry-feedback (gptel-runner-run-blackboard run))
        (when feedback
          (puthash 'gptel-runner-retry-feedback
                   (list :node (and path
                                    (eq (gptel-runner-node-kind (car (last path)))
                                        'agent)
                                    from-node)
                         :text feedback)
                   (gptel-runner-run-blackboard run)))
        (gptel-runner--restart-run
         run 'run-retried
         (append
          (list :previous-state state
                :goal (gptel-runner-run-goal run))
          (and from-node (list :from-node from-node))
          (and feedback (list :feedback feedback))
          (and reapplied (list :reapplied-extension reapplied))
          (and repeat-data (list :reapplied-repeat-extension repeat-data)))
         callback)))))

(defun gptel-runner--reset-budget-accounting (run)
  "Reset RUN's consumed budget while retaining its configured limits."
  (let ((budget (gptel-runner-run-budget run)))
    (setf (gptel-runner-budget-requests budget) 0
          (gptel-runner-budget-calls budget) 0
          (gptel-runner-run-duration-remaining run)
          (gptel-runner-budget-max-duration budget))))

(defun gptel-runner--workflow-results (run root)
  "Return an ordered snapshot of saved results below ROOT in RUN."
  (let ((missing (make-symbol "missing")) results)
    (dolist (key (delete-dups (gptel-runner--node-save-keys root)))
      (let ((value (gethash key (gptel-runner-run-blackboard run) missing)))
        (unless (eq value missing)
          (push (cons key (copy-tree value t)) results))))
    (nreverse results)))

(defun gptel-runner--clear-workflow-results (run root)
  "Clear values written below ROOT before RUN reruns those nodes."
  (dolist (key (delete-dups (gptel-runner--node-save-keys root)))
    (unless (memq key (list gptel-runner-decisions-key
                            gptel-runner-continuations-key))
      (remhash key (gptel-runner-run-blackboard run)))))

(defun gptel-runner--clear-repeat-progress (run root &optional node-only)
  "Reset repeat counters and internal progress at ROOT in RUN.
Include descendants unless NODE-ONLY is non-nil.  Keep histories and limits."
  (cl-labels
      ((walk
        (node)
        (when (eq (gptel-runner-node-kind node) 'repeat)
          (remhash (gptel-runner-node-id node) (gptel-runner-run-iterations run))
          (remhash (gptel-runner-node-id node) (gptel-runner-run-repeat-writes run))
          (remhash (list 'gptel-runner-retry-repeat
                         (gptel-runner-node-id node))
                   (gptel-runner-run-blackboard run))
          (remhash (list 'gptel-runner-progress
                         (gptel-runner-node-id node))
                   (gptel-runner-run-blackboard run)))
        (unless node-only
          (mapc #'walk (gptel-runner-node-children node)))))
    (walk root)))

(cl-defun gptel-runner-continue
    (run observation
         &key reset-budget additional-requests additional-calls
         additional-duration context callback)
  "Continue terminal RUN with OBSERVATION as a new goal.
RUN may be a run object or its displayed string identifier.  OBSERVATION must
be a non-empty string.  The workspace, decisions, calls, events, and other
run-local context are retained.  Results written by workflow nodes are
archived in `gptel-runner-continuations'.  A succeeded run begins a fresh
cycle: saved workflow results are cleared and all nodes and repeat counters
restart from the beginning.  An unsuccessful run instead restarts at its safe
checkpoint: succeeded nodes and their results remain complete, the failed or
unfinished node is retried, and later skipped nodes cannot run until that retry
succeeds.  CONTEXT adds further run-wide sources in the same format as
the :context argument to `gptel-runner-start'.

By default, existing budget accounting and limits remain in effect.  When
RESET-BUDGET is non-nil, consumed request, call, and duration accounting is
reset while the configured limits are retained.  Positive
ADDITIONAL-REQUESTS, ADDITIONAL-CALLS, and ADDITIONAL-DURATION values increase
the corresponding finite limits and may be combined with RESET-BUDGET.
Unlimited limits remain unlimited.  When CALLBACK is non-nil, use it for the
continued run's next terminal transition."
  (unless (stringp observation)
    (user-error "OBSERVATION must be a string"))
  (setq observation (string-trim observation))
  (when (string-empty-p observation)
    (user-error "OBSERVATION cannot be empty"))
  (gptel-runner--start-cycle run observation reset-budget callback
                             additional-requests additional-calls additional-duration
                             context))

(defun gptel-runner--legacy-inputs (run)
  "Recover likely inputs for RUN saved before launch inputs were recorded.
Exclude declared outputs and internal state.  An old checkpoint cannot
distinguish manual blackboard entries from original inputs."
  (let ((keys (gptel-runner--node-save-keys (gptel-runner--source-root run))))
    (cl-remove-if
     (lambda (entry)
       (let* ((key (car entry))
              (tag (if (consp key) (car key) key)))
         (or (member key keys)
             (and (symbolp tag) (string-prefix-p "gptel-runner-" (symbol-name tag))))))
     (gptel-runner-outputs run))))

(cl-defun gptel-runner-rerun (run &key in-place (reset-budget t) callback)
  "Start a new run from the beginning of finished RUN and return it.
Reuse its workflow, goal, workspace, launch inputs, context, driver and
configured limits.  Chats, decisions, outputs, counters and the snapshot
belong to the new run.  RUN may also be a displayed run ID.

For the previous behavior, IN-PLACE starts another cycle of RUN with
its existing chats and decisions.  Only that mode supports passing nil
for RESET-BUDGET to preserve consumed counters.  CALLBACK, if supplied,
receives the terminal run."
  (setq run (gptel-runner--resolve-run run))
  (unless (gptel-runner--run-terminal-p run)
    (user-error "Run %s is not finished" (gptel-runner-run-id run)))
  (if in-place
      (gptel-runner--start-cycle run nil reset-budget callback)
    (unless reset-budget
      (user-error "Keeping consumed counters requires :in-place t"))
    (let ((options (copy-tree (gptel-runner-run-options run) t)))
      (unless (plist-member options :inputs)
        (setq options (plist-put options :inputs (gptel-runner--legacy-inputs run))))
      (apply #'gptel-runner-start (gptel-runner-run-workflow run)
             :goal (copy-tree (gptel-runner-run-goal run) t)
             :workspace (gptel-runner-run-workspace run)
             :driver (gptel-runner-run-driver run) :callback callback options))))

(defun gptel-runner--start-cycle (run observation reset-budget callback
                                     &optional additional-requests additional-calls
                                     additional-duration context)
  "Restart terminal RUN and archive its previous workflow outputs.
With OBSERVATION, continue with that goal from a failed checkpoint or
begin a successful run again.  With nil OBSERVATION, rerun the whole
workflow with its existing goal.  RESET-BUDGET starts fresh accounting.
Apply ADDITIONAL-REQUESTS, ADDITIONAL-CALLS and ADDITIONAL-DURATION to
the limits.  CONTEXT adds run-wide sources.  CALLBACK optionally replaces
the terminal callback."
  (setq run (gptel-runner--resolve-run run))
  (gptel-runner--validate-extension-amount
   additional-requests "ADDITIONAL-REQUESTS" t)
  (gptel-runner--validate-extension-amount
   additional-calls "ADDITIONAL-CALLS" t)
  (gptel-runner--validate-extension-amount
   additional-duration "ADDITIONAL-DURATION" nil)
  (unless (gptel-runner--run-terminal-p run)
    (user-error "Run %s is not finished" (gptel-runner-run-id run)))
  (gptel-runner--validate-context context "continuation")
  (let* ((root (gptel-runner-workflow-root
                (gptel-runner-run-workflow run)))
         (previous-goal (gptel-runner-run-goal run))
         (previous-state (gptel-runner-run-state run))
         (restart-mode (if (or (null observation) (eq previous-state 'succeeded))
                           'new-cycle
                         'checkpoint))
         (history (gptel-runner-get run gptel-runner-continuations-key))
         (entry
          (list :cycle (1+ (length history))
                :continued-at (float-time)
                :previous-goal (copy-tree previous-goal t)
                :previous-state previous-state
                :restart-mode restart-mode
                :terminal-data
                (copy-tree (gptel-runner-run-terminal-data run) t)
                :observation observation
                :node-outcomes (gptel-runner-map-nodes
                                (lambda (node)
                                  (copy-tree (gptel-runner-node-outcome run node) t))
                                root)
                :results (gptel-runner--workflow-results run root))))
    (when context
      (let ((options (gptel-runner-run-options run)))
        (setf (gptel-runner-run-options run)
              (plist-put options :context
                         (append (gptel-runner--context-sources (plist-get options :context))
                                 (gptel-runner--context-sources context))))))
    (when (eq restart-mode 'new-cycle)
      (gptel-runner--clear-workflow-results run root))
    (puthash gptel-runner-continuations-key
             (append history (list entry))
             (gptel-runner-run-blackboard run))
    (remhash 'gptel-runner-resume-feedback
             (gptel-runner-run-blackboard run))
    (remhash 'gptel-runner-retry-feedback
             (gptel-runner-run-blackboard run))
    (when observation (setf (gptel-runner-run-goal run) observation))
    (setf (gptel-runner-run-extension-context run) nil)
    (when (eq restart-mode 'new-cycle)
      (gptel-runner--reset-subtree run root)
      (gptel-runner--clear-repeat-progress run root))
    (when reset-budget
      (gptel-runner--reset-budget-accounting run))
    (gptel-runner--extend-budget run 'requests additional-requests)
    (gptel-runner--extend-budget run 'calls additional-calls)
    (gptel-runner--extend-budget run 'duration additional-duration)
    (gptel-runner--restart-run
     run (if observation 'run-continued 'run-rerun)
     (list :cycle (plist-get entry :cycle)
           :restart-mode restart-mode
           :previous-state previous-state
           :previous-goal previous-goal
           :observation observation
           :reset-budget (and reset-budget t)
           :additional-requests additional-requests
           :additional-calls additional-calls
           :additional-duration additional-duration)
     callback)))

(cl-defun gptel-runner-extend
    (run &key additional-requests additional-calls additional-duration callback)
  "Increase finite run-level budgets for RUN.
RUN may be a run object or its displayed string identifier.  Positive
ADDITIONAL-REQUESTS, ADDITIONAL-CALLS, and ADDITIONAL-DURATION values add to
the corresponding finite limits.  A running or paused run is updated in place
without restarting calls or workflow nodes.  Extending active duration stops
and replaces its deadline timer so the added time takes effect immediately.

For a failed run, every exhausted limit must be extended, including when a
provider failure used the last allowed call or request.  Completed nodes and
blackboard values remain intact; unfinished nodes restart from their safe
workflow checkpoint.  When CALLBACK is non-nil, use it for the run's next
terminal transition.

This function handles request, call, and duration budget exhaustion.  Use
`gptel-runner-extend-repeat' when a repeat node exhausted its `:max'."
  (setq run (gptel-runner--resolve-run run))
  (gptel-runner--validate-extension-amount
   additional-requests "ADDITIONAL-REQUESTS" t)
  (gptel-runner--validate-extension-amount
   additional-calls "ADDITIONAL-CALLS" t)
  (gptel-runner--validate-extension-amount
   additional-duration "ADDITIONAL-DURATION" nil)
  (unless (or additional-requests additional-calls additional-duration)
    (user-error "Provide at least one positive budget extension"))
  (let ((state (gptel-runner-run-state run)))
    (if (memq state '(running paused))
        (gptel-runner--extend-live-budgets
         run state additional-requests additional-calls additional-duration
         callback)
      (unless (eq state 'failed)
        (user-error "Run %s cannot be extended from state %s"
                    (gptel-runner-run-id run) state))
      (let ((exhausted (gptel-runner--exhausted-budget-kinds run)))
        (unless exhausted
          (if (let ((failure (gptel-runner--terminal-failure-data run)))
                (and (listp failure)
                     (eq (plist-get failure :type) 'iteration-budget)))
              (user-error
               "Run exhausted a repeat limit; use gptel-runner-extend-repeat")
            (user-error "Run %s did not exhaust a run-level budget"
                        (gptel-runner-run-id run))))
        (dolist (kind exhausted)
          (unless (gptel-runner--extension-for-kind
                   kind additional-requests additional-calls
                   additional-duration)
            (user-error "Run exhausted %s; provide :additional-%s"
                        kind kind)))
        (setf (gptel-runner-run-extension-context run)
              (list :kind 'run
                    :additional-requests additional-requests
                    :additional-calls additional-calls
                    :additional-duration additional-duration))
        (gptel-runner--extend-budget run 'requests additional-requests)
        (gptel-runner--extend-budget run 'calls additional-calls)
        (gptel-runner--extend-budget run 'duration additional-duration)
        (gptel-runner--restart-run
         run 'run-extended
         (list :exhausted exhausted
               :additional-requests additional-requests
               :additional-calls additional-calls
               :additional-duration additional-duration)
         callback)))))

(cl-defun gptel-runner-extend-repeat
    (run node-id additional-iterations
         &key additional-requests additional-calls additional-duration callback)
  "Continue a repeat in failed RUN for ADDITIONAL-ITERATIONS.
RUN may be a run object or its displayed string identifier.  NODE-ID must name
a repeat that exhausted its effective iteration limit.  The run-local
blackboard, saved repeat history, completed iteration count, calls, and events
are retained.  The repeat body is reset before execution so the last
successful iteration is not collected twice.

The registered workflow is not modified.  ADDITIONAL-REQUESTS,
ADDITIONAL-CALLS, and ADDITIONAL-DURATION increase corresponding finite run
budgets; unlimited budgets remain unlimited.  When CALLBACK is non-nil, use it
for the extended run's next terminal transition."
  (setq run (gptel-runner--resolve-run run))
  (unless additional-iterations
    (user-error "ADDITIONAL-ITERATIONS must be a positive integer"))
  (gptel-runner--validate-extension-amount
   additional-iterations "ADDITIONAL-ITERATIONS" t)
  (gptel-runner--validate-extension-amount
   additional-requests "ADDITIONAL-REQUESTS" t)
  (gptel-runner--validate-extension-amount
   additional-calls "ADDITIONAL-CALLS" t)
  (gptel-runner--validate-extension-amount
   additional-duration "ADDITIONAL-DURATION" nil)
  (unless (eq (gptel-runner-run-state run) 'failed)
    (user-error "Run %s did not fail at a repeat limit"
                (gptel-runner-run-id run)))
  (let* ((root (gptel-runner-workflow-root
                (gptel-runner-run-workflow run)))
         (node (gptel-runner--find-node root node-id)))
    (unless node
      (user-error "Workflow has no node %S" node-id))
    (unless (eq (gptel-runner-node-kind node) 'repeat)
      (user-error "Node %S is not a repeat" node-id))
    (let* ((old-limit (gptel-runner--repeat-limit run node))
           (iterations (gptel-runner-iteration run node-id))
           (state (gethash node-id (gptel-runner-run-node-states run)
                           'pending))
           (new-limit (+ old-limit additional-iterations))
           (limits (or (gptel-runner-run-repeat-limits run)
                       (setf (gptel-runner-run-repeat-limits run)
                             (make-hash-table :test #'equal)))))
      (unless (and (eq state 'failed) (>= iterations old-limit))
        (let ((budgets (gptel-runner--exhausted-budget-kinds run)))
          (if budgets
              (user-error
               (concat "Run exhausted run-level budget %S; use "
                       "gptel-runner-extend with :additional-%s")
               budgets (car budgets))
            (user-error
             "Repeat %S is %S at iteration %d; its effective limit is %d"
             node-id state iterations old-limit))))
      (setf (gptel-runner-run-extension-context run)
            (list :kind 'repeat :node-id node-id
                  :additional-iterations additional-iterations
                  :additional-requests additional-requests
                  :additional-calls additional-calls
                  :additional-duration additional-duration))
      (puthash node-id new-limit limits)
      (gptel-runner--extend-budget run 'requests additional-requests)
      (gptel-runner--extend-budget run 'calls additional-calls)
      (gptel-runner--extend-budget run 'duration additional-duration)
      (gptel-runner--reset-subtree
       run (plist-get (gptel-runner-node-properties node) :body))
      (gptel-runner--restart-run
       run 'repeat-extended
       (list :node-id node-id :additional additional-iterations
             :old-limit old-limit :new-limit new-limit
             :additional-requests additional-requests
             :additional-calls additional-calls
             :additional-duration additional-duration)
       callback))))

(defun gptel-runner--complete-restored-call (call value)
  "Complete restored CALL with VALUE and resume its reconstructed workflow."
  (let* ((run (gptel-runner-call-run call))
         (node (gptel-runner-call-node call))
         (owner (gptel-runner-call-discussion-owner call))
         (turns (gptel-runner-run-discussions run))
         (parsed (unless owner (gptel-runner--parse-agent-result call value))))
    (when (or owner parsed)
      (if owner
          (let ((stack (plist-get (gethash owner turns) :stack)))
            (unless (and (cdr stack) (equal (car stack) (gptel-runner-node-id node)))
              (user-error "No pending question for this call"))
            (gptel-runner--route-discussion run owner stack call value))
        (unless (car parsed)
          (user-error "Manual response is invalid: %S" (cdr parsed)))
        (remhash (gptel-runner-node-id node) turns)
        (gptel-runner--accept-agent-result call (cdr parsed) value))
      (setf (gptel-runner-call-on-complete call) nil)
      (gptel-runner--finish-call call 'succeeded value)
      ;; A reviewer revising an answer holds an active slot even while the
      ;; run is paused.  It returns to waiting-feedback after its last tool
      ;; or provider round.  Only the last acceptance may resume the run.
      (if (and (eq (gptel-runner-run-state run) 'paused)
               (not (gptel-runner--feedback-in-progress-p run))
               (not (cl-find 'waiting-feedback (gptel-runner-run-calls run)
                             :key #'gptel-runner-call-state)))
          (gptel-runner-resume-run run)
        (gptel-runner--checkpoint run t)))))

(provide 'gptel-runner-flow)
;;; gptel-runner-flow.el ends here
