;;; gptel-runner-canvas.el --- Browser dashboard for Runner -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; The browser and authorized agents use the same operations.  Local runs
;; stay in this Emacs.  Background jobs are inspected through their public
;; records and controlled through the owning worker's command inbox.

;;; Code:

(require 'gptel-runner)
(require 'gptel-runner-canvas-session)

(declare-function gptel-canvas-available-p "gptel-canvas")
(declare-function gptel-canvas-get "gptel-canvas")
(declare-function gptel-canvas-create "gptel-canvas")
(declare-function gptel-canvas-open "gptel-canvas")

(defcustom gptel-runner-canvas-workflows nil
  "Registered workflows that a canvas may request to launch.
Each entry lists a workflow symbol followed by allowed string input keys
as symbols.  For example, ((implement-ticket ticket title)).  All launches
require confirmation in Emacs.  Only include trusted workflows that handle
untrusted data as inputs.  Workflows use their configured workspace or the
directory selected in Emacs when the dashboard was opened.  Generated
apps use the directory in effect when the actions were attached."
  :group 'gptel-runner
  :type '(repeat (cons (symbol :tag "Workflow") (repeat (symbol :tag "Input")))))

(defconst gptel-runner-canvas--html
  (expand-file-name "gptel-runner-canvas.html"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defvar gptel-runner-canvas--app nil
  "Trusted dashboard returned by the canvas host.")

(defvar gptel-runner-canvas--directories nil
  "Opaque IDs and launch directories opened in this dashboard, newest first.")

(defun gptel-runner-canvas--text (value &optional max)
  "Format VALUE as plain text up to MAX characters."
  (let* ((print-circle t) (print-length 100) (print-level 8)
         (text (if (stringp value) value
                 (prin1-to-string (gptel-runner-jobs--safe-value value))))
         (limit (or max 16384)))
    (replace-regexp-in-string
     "[^\x00-\U0010ffff]+" "�"
     (if (> (length text) limit)
         (concat (substring-no-properties text 0 limit) "…")
       (substring-no-properties text)))))

(defun gptel-runner-canvas--local-call (call)
  "Project a live CALL to the same fields as a worker call record."
  (list :local call :id (gptel-runner-call-id call)
        :node (gptel-runner-node-id (gptel-runner-call-node call))
        :state (gptel-runner-call-state call)
        :feedback-active (plist-get (gptel-runner-call-driver-data call) :feedback-active)
        :started-at (gptel-runner-call-started-at call)
        :finished-at (gptel-runner-call-finished-at call)
        :attempts (gptel-runner-call-request-attempt call)
        :iteration (gptel-runner-call-iteration call)
        :chat (gptel-runner-ui--chat-available-p call)))

(defun gptel-runner-canvas--local-run (run &optional detail)
  "Project live RUN for inspection, including the tree only for DETAIL."
  (list :local run :id (gptel-runner-run-id run)
        :workflow (gptel-runner-workflow-name (gptel-runner-run-workflow run))
        :state (gptel-runner-run-state run)
        :generation (gptel-runner-run-generation run)
        :goal (gptel-runner-run-goal run)
        :started-at (gptel-runner-run-started-at run)
        :finished-at (gptel-runner-run-finished-at run)
        :calls (mapcar #'gptel-runner-canvas--local-call
                       (if detail (gptel-runner-run-calls run)
                         (gptel-runner-run-active-calls run)))
        :tree (and detail (gptel-runner-jobs--node-tree
                           run (gptel-runner--source-root run)))))

(defun gptel-runner-canvas--id (run)
  "Return the namespaced identifier of RUN."
  (concat (if (plist-get run :local) "local:" "background:") (plist-get run :id)))

(defun gptel-runner-canvas--resolve (args)
  "Look up a fresh run or invocation from ARGS without loading checkpoints."
  (let* ((id (alist-get 'id args))
         (run
          (cond
           ((and (stringp id) (string-prefix-p "local:" id))
            (when-let* ((live (gptel-runner-find-run (substring id 6))))
              (gptel-runner-canvas--local-run live t)))
           ((and (stringp id) (string-prefix-p "background:" id))
            (let ((record (gptel-runner-invocation-get (substring id 11))))
              (unless (gptel-runner-invocation-forgotten-p record)
                (gptel-runner-jobs--observed record)))))))
    (unless (and run (equal (gptel-runner-canvas--id run) id))
      (user-error "Run unavailable, refresh the dashboard"))
    run))

(defun gptel-runner-canvas--revision (run)
  "Describe the control state and ownership of RUN."
  (format "%s/%s/%s" (plist-get run :epoch) (plist-get run :generation)
          (plist-get run :state)))

(defun gptel-runner-canvas--attention (run call)
  "Count pending interactions on CALL belonging to RUN."
  (if (and call (eq (plist-get run :state) 'running)
           (equal (plist-get run :epoch) (plist-get call :epoch))
           (not (gptel-runner--terminal-p (plist-get call :state))))
      (max (if (or (eq (plist-get call :state) 'waiting-confirmation)
                   (and (eq (plist-get call :state) 'waiting-feedback)
                        (not (plist-get call :feedback-active))))
               1 0)
           (length (if-let* ((local (plist-get call :local)))
                       (gptel-runner-gptel-pending-interactions local)
                     (gptel-runner-jobs-ui--call-interactions run call))))
    0))

(defun gptel-runner-canvas--controls (run)
  "List available run-level actions for RUN."
  (pcase (plist-get run :state)
    ('running (if (plist-get run :workflow) ["open" "pause"] ["open"]))
    ('paused ["open" "resume"])
    ((or 'failed 'blocked 'stalled 'cancelled) ["open" "retry"])
    (_ ["open"])))

(defun gptel-runner-canvas--summary (run)
  "Return JSON-ready metadata for RUN without prompt or output data."
  (let ((goal (or (plist-get run :goal)
                  (plist-get (plist-get (plist-get run :job) :arguments) :goal))))
    `((id . ,(gptel-runner-canvas--id run))
      (source . ,(if (plist-get run :local) "local" "background"))
      (workflow . ,(format "%s" (or (plist-get run :workflow) "Anonymous")))
      (job . ,(or (plist-get run :job-id) :null))
      (goal . ,(if goal (gptel-runner-canvas--text goal 500) ""))
      (state . ,(symbol-name (plist-get run :state)))
      (closed . ,(if (eq (plist-get run :phase) 'closed) t :false))
      (started . ,(or (plist-get run :started-at) (plist-get run :created-at) :null))
      (finished . ,(or (plist-get run :finished-at) :null))
      (attention . ,(cl-loop for call in (plist-get run :calls)
                             sum (gptel-runner-canvas--attention run call)))
      (revision . ,(gptel-runner-canvas--revision run))
      (actions . ,(gptel-runner-canvas--controls run)))))

(defun gptel-runner-canvas--job (job)
  "Project JOB without its worker paths, credentials or command arguments."
  `((id . ,(plist-get job :id))
    (name . ,(or (plist-get job :name) (plist-get job :id)))
    (workflow . ,(format "%s" (plist-get job :workflow)))
    (schedule . ,(gptel-runner-jobs-ui--schedule job))
    (scheduler . ,(format "%s" (or (plist-get (plist-get job :scheduler) :state)
                                    'uninstalled)))
    (revision . ,(or (plist-get job :revision) 1))
    (actions . ["run"])))

(defun gptel-runner-canvas--snapshot (cache _app _args)
  "List visible runs and jobs, reusing unchanged records in CACHE."
  (let* ((local (mapcar #'gptel-runner-canvas--local-run (gptel-runner-list-runs)))
         (history (cl-remove-if #'gptel-runner-invocation-forgotten-p
                                (gptel-runner-invocation-list cache)))
         (runs (sort (append local history nil)
                     (lambda (a b)
                       (> (or (plist-get a :started-at) (plist-get a :created-at))
                          (or (plist-get b :started-at) (plist-get b :created-at)))))))
    `((runs . ,(vconcat (mapcar #'gptel-runner-canvas--summary runs)))
      (jobs . ,(vconcat (mapcar #'gptel-runner-canvas--job (gptel-runner-job-list)))))))

(defun gptel-runner-canvas--tree (run)
  "Return the workflow tree of RUN, or observed calls for legacy workers."
  (or (plist-get run :tree)
      (list :kind 'observed :state (plist-get run :state) :node "Observed calls"
            :children (mapcar (lambda (call)
                                (list :observed call :node (plist-get call :node)
                                      :kind (plist-get call :kind)
                                      :state (plist-get call :state)))
                              (plist-get run :calls)))))

(defun gptel-runner-canvas--node-key (node)
  "Get a stable opaque key for NODE, distinguishing strings from symbols."
  (if-let* ((observed (plist-get node :observed)))
      (format "call:%s:%s" (plist-get observed :epoch) (plist-get observed :id))
    (concat "node:" (prin1-to-string (plist-get node :node)))))

(defun gptel-runner-canvas--find (tree key)
  "Find the node in TREE identified by KEY."
  (if (equal key (gptel-runner-canvas--node-key tree)) tree
    (cl-some (lambda (child) (gptel-runner-canvas--find child key))
             (plist-get tree :children))))

(defun gptel-runner-canvas--calls (run)
  "Index the latest call at each node in RUN."
  (let ((calls (make-hash-table :test #'equal)))
    (dolist (call (plist-get run :calls) calls)
      (puthash (plist-get call :node) call calls))))

(defun gptel-runner-canvas--node-call (node calls)
  "Return the execution of NODE in CALLS, excluding previous attempts."
  (or (plist-get node :observed)
      (unless (or (eq (plist-get node :kind) 'observed)
                  (memq (plist-get node :state) '(pending skipped)))
        (gethash (plist-get node :node) calls))))

(defun gptel-runner-canvas--call (run key)
  "Find the latest call on RUN for node KEY, or the last call if nil."
  (let ((calls (plist-get run :calls)))
    (if (memq key '(nil :null)) (car (last calls))
      (let ((node (or (gptel-runner-canvas--find (gptel-runner-canvas--tree run) key)
                      (user-error "Unknown node"))))
        (gptel-runner-canvas--node-call node (gptel-runner-canvas--calls run))))))

(defun gptel-runner-canvas--node (run calls node)
  "Describe NODE of RUN with current execution metadata from CALLS."
  (let* ((id (plist-get node :node))
         (call (gptel-runner-canvas--node-call node calls))
         (state (plist-get node :state))
         (agent (or (plist-get node :agent) (plist-get call :agent)))
         (role (plist-get node :role)))
    `((id . ,(gptel-runner-canvas--node-key node))
      (label . ,(format "%s" id))
      (kind . ,(symbol-name (or (plist-get node :kind) 'agent)))
      (role . ,(if role (substring (symbol-name role) 1) :null))
      (state . ,(symbol-name
                 (cond ((and (plist-get call :feedback-active)
                             (eq (plist-get call :state) 'waiting-feedback)) 'revising)
                       ((and (eq state 'running) call
                             (not (gptel-runner--terminal-p (plist-get call :state))))
                        (plist-get call :state))
                       (t state))))
      (agent . ,(if agent (format "%s" agent) :null))
      (attention . ,(gptel-runner-canvas--attention run call))
      (started . ,(or (plist-get call :started-at) :null))
      (finished . ,(or (plist-get call :finished-at) :null))
      (attempts . ,(or (plist-get call :attempts) 0))
      (iteration . ,(or (plist-get call :iteration) :null))
      (actions . ,(cond ((or (plist-get call :chat) (plist-get call :transcript))
                         ["open" "chat"])
                        (call ["open"]) (t [])))
      (children . ,(vconcat (mapcar (lambda (child)
                                      (gptel-runner-canvas--node run calls child))
                                    (plist-get node :children)))))))

(defun gptel-runner-canvas--artifact-id (item)
  "Identify retained ITEM without disclosing or accepting a file name."
  (secure-hash 'sha256 (plist-get item :file)))

(defun gptel-runner-canvas--artifacts (run)
  "Describe the distinct published artifact versions for RUN."
  (vconcat
   (cl-loop for item in (gptel-runner-artifacts (or (plist-get run :local) run))
            collect `((id . ,(gptel-runner-canvas--artifact-id item))
                      (name . ,(or (plist-get item :name)
                                   (file-name-nondirectory (plist-get item :file))))
                      (mediaType . ,(or (plist-get item :media-type) :null))
                      (epoch . ,(or (plist-get item :epoch) :null))
                      (published . ,(or (plist-get item :published-at) :null))))))

(defun gptel-runner-canvas--list-artifacts (_app args)
  "List only retained publications for the run selected by ARGS."
  `((artifacts . ,(gptel-runner-canvas--artifacts (gptel-runner-canvas--resolve args)))))

(defun gptel-runner-canvas--detail (_app args)
  "Describe a single workflow tree selected by ARGS."
  (let* ((run (gptel-runner-canvas--resolve args))
         (tree (gptel-runner-canvas--tree run))
         (calls (gptel-runner-canvas--calls run)))
    `((root . ,(gptel-runner-canvas--node run calls tree))
      (error . ,(if-let* ((failure (plist-get run :error)))
                    (gptel-runner-canvas--text failure 2048) ""))
      (artifacts . ,(gptel-runner-canvas--artifacts run))
      ,@(gptel-runner-canvas--summary run))))

(defun gptel-runner-canvas--inspect (_app args)
  "Read bounded text from the exact selected call in ARGS on demand."
  (let* ((run (gptel-runner-canvas--resolve args))
         (call (gptel-runner-canvas--call run (alist-get 'node args)))
         (local (plist-get call :local))
         (record (cond (local (list :result (gptel-runner-call-result local)
                                    :error (gptel-runner-call-error local)
                                    :prompt (gptel-runner-call-prompt local)))
                       ((null call) nil)
                       ((gptel-runner-jobs-ui--large-record run (plist-get call :record))
                        '(:result "Large record. Inspect the full result in Emacs."))
                       (t (gptel-runner-invocation-call run call)))))
    `((result . ,(gptel-runner-canvas--text (or (plist-get record :result) "")))
      (error . ,(gptel-runner-canvas--text
                 (or (plist-get record :error)
                     (and (memq (alist-get 'node args) '(nil :null)) (plist-get run :error))
                     "")))
      (prompt . ,(gptel-runner-canvas--text (or (plist-get record :prompt) ""))))))

(defun gptel-runner-canvas--open (run call chat)
  "Visit RUN or CALL in Emacs, preferring CHAT when requested."
  (if-let* ((live (plist-get run :local)))
      (let ((selected (or (plist-get call :local)
                          (cl-find-if #'gptel-runner-ui--pending-approvals
                                      (gptel-runner-run-active-calls live)))))
        (cond
         ((and (not chat) (gptel-runner-ui--pending-approvals selected))
          (gptel-runner-review-tools selected))
         ((or chat (and selected (gptel-runner-ui--chat-available-p selected)))
          (pop-to-buffer (or (and selected (gptel-runner-call-chat-buffer selected))
                             (user-error "No chat for this node"))))
         (t
          (gptel-runner-show-dashboard)
          (gptel-runner-ui--select-new-run
           (if selected (list 'call (gptel-runner-call-id selected))
             (list 'run (gptel-runner-run-id live)))))))
    (let ((target (if call (list 'background-call (plist-get run :id)
                                 (plist-get call :epoch) (plist-get call :id))
                    (list 'background-run (plist-get run :id)))))
      (cond
       (chat (gptel-runner-background-transcript (gptel-runner-jobs-ui--selection target)))
       (call (gptel-runner-background-open target))
       (t (gptel-runner-background-visit target t)))))
  '((message . "Opened in Emacs")))

(defun gptel-runner-canvas--confirm (prompt)
  "Require a human answer to PROMPT in the owning Emacs."
  (unless (yes-or-no-p (concat "Runner canvas — " prompt " "))
    (user-error "Runner action declined")))

(defun gptel-runner-canvas--preview (file media)
  "Read up to 32 KiB of FILE for a plain text preview of type MEDIA."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 32768)
    (let* ((truncated (> (file-attribute-size (file-attributes file)) (buffer-size)))
           (binary (or (and media
                            (string-match-p
                             (rx bos (or "audio/" "video/" "image/" "application/pdf"
                                         "application/octet-stream"))
                             media))
                       (re-search-forward "[\x00-\x08\x0e-\x1f]" nil t))))
      `((binary . ,(if binary t :false))
        (truncated . ,(if truncated t :false))
        (text . ,(if binary "" (gptel-runner-canvas--text
                                (decode-coding-string (buffer-string) 'utf-8) 32768)))))))

(defun gptel-runner-canvas--read-artifact (_app args)
  "Preview the publication identified by ARGS or request a native visit."
  (let* ((run (gptel-runner-canvas--resolve args))
         (source (or (plist-get run :local) run))
         (item (cl-find (alist-get 'artifact args) (gptel-runner-artifacts source)
                        :key #'gptel-runner-canvas--artifact-id :test #'equal)))
    (unless item (user-error "Unknown publication for this run"))
    (if (eq (alist-get 'open args) t)
        (progn
          (gptel-runner-canvas--confirm
           (format "Open artifact %S from run %s?" (plist-get item :name) (plist-get run :id)))
          (let* ((current (gptel-runner-canvas--resolve args))
                 (file (gptel-runner-artifact-file (or (plist-get current :local) current)
                                                   item))
                 (enable-local-variables nil) (enable-local-eval nil))
            (pop-to-buffer (find-file-noselect file))
            (read-only-mode 1)
            '((message . "Opened in Emacs"))))
      (gptel-runner-canvas--preview (gptel-runner-artifact-file source item)
                                    (plist-get item :media-type)))))

(defun gptel-runner-canvas--launch-job (args)
  "Launch the saved job selected by ARGS after checking its revision."
  (let* ((id (alist-get 'job args))
         (job (gptel-runner-job-get id)))
    (unless (and (equal (plist-get job :id) id)
                 (equal (alist-get 'revision args) (or (plist-get job :revision) 1)))
      (user-error "Job changed, refresh before launching"))
    (gptel-runner-canvas--confirm
     (format "Start saved job %s (%s) with its configured permissions?"
             id (plist-get job :workflow)))
    (unless (equal job (gptel-runner-job-get id)) (user-error "Job changed"))
    (let ((run (gptel-runner-job-run job 'manual)))
      `((id . ,(gptel-runner-canvas--id run))
        (message . ,(format "Job %s: %s" id (plist-get run :state)))))))

(defun gptel-runner-canvas--control (run action)
  "Send an approved ACTION to RUN, reporting worker receipts as queued."
  (if-let* ((live (plist-get run :local)))
      (progn
        (pcase action
          ("pause" (gptel-runner-pause-run live 'canvas))
          ("resume" (gptel-runner-resume-run live))
          ("retry" (gptel-runner-retry live))
          (_ (user-error "Invalid command")))
        `((message . ,(format "Run %s" (gptel-runner-run-state live)))))
    (let* ((operation (pcase action ("pause" 'pause) ("resume" 'resume) ("retry" 'retry)
                            (_ (user-error "Invalid command"))))
           (receipt (gptel-runner-job-command run operation nil t)))
      `((message . ,(format "Worker command %s: %s" action (plist-get receipt :status)))
        (operation . ,action)
        (receipt . ,(plist-get receipt :id))))))

(defun gptel-runner-canvas--receipt (_app args)
  "Read one worker receipt for the visible background run in ARGS."
  (let* ((run (gptel-runner-canvas--resolve args))
         (id (alist-get 'receipt args))
         (item (and (not (plist-get run :local))
                    (stringp id)
                    (ignore-errors (gptel-runner-job-command-status run id)))))
    (unless (and item (equal id (plist-get item :id))
                 (equal (plist-get run :id) (plist-get item :invocation)))
      (user-error "Command receipt unavailable for this run"))
    `((operation . ,(symbol-name (plist-get item :operation)))
      (status . ,(symbol-name (plist-get item :status)))
      (error . ,(if-let* ((reason (plist-get item :error)))
                    (gptel-runner-canvas--text reason 1024) "")))))

(defun gptel-runner-canvas--action (_app args)
  "Dispatch the named operation in ARGS after checking state and permissions."
  (let ((action (alist-get 'action args))
        (key (unless (eq (alist-get 'node args) :null) (alist-get 'node args))))
    (if (alist-get 'job args)
        (if (and (equal action "run") (not key) (not (alist-get 'id args)))
            (gptel-runner-canvas--launch-job args)
          (user-error "Invalid job command"))
      (let* ((run (gptel-runner-canvas--resolve args))
             (revision (alist-get 'revision args)))
        (unless (equal revision (gptel-runner-canvas--revision run))
          (user-error "Run changed, refresh before acting"))
        (cond
         ((member action '("open" "chat"))
          (let ((call (and key (gptel-runner-canvas--call run key))))
            (when (and (or key (equal action "chat")) (not call))
              (user-error "No call selected"))
            (gptel-runner-canvas--open run call (equal action "chat"))))
         ((and (not key) (seq-contains-p (gptel-runner-canvas--controls run) action))
          (gptel-runner-canvas--confirm
           (format "%s %s run %s?" (capitalize action)
                   (or (plist-get run :workflow) "anonymous") (plist-get run :id)))
          (setq run (gptel-runner-canvas--resolve args))
          (unless (equal revision (gptel-runner-canvas--revision run))
            (user-error "Run changed while awaiting confirmation"))
          (gptel-runner-canvas--control run action))
         (t (user-error "Unavailable Runner action")))))))

(defun gptel-runner-canvas--workspace (definition directory)
  "Resolve DEFINITION's workspace relative to the selected DIRECTORY."
  (let ((workspace (plist-get (gptel-runner-workflow-options definition) :workspace)))
    (file-name-as-directory (expand-file-name (or workspace directory) directory))))

(defun gptel-runner-canvas--launch-options (definition targets)
  "Describe effective workspaces for DEFINITION at dashboard TARGETS."
  (when targets
    (let ((writes (gptel-runner--node-writable-p (gptel-runner-workflow-root definition)))
          (choices (cl-loop for (id . dir) in targets
                            collect `((id . ,id)
                                      (workspace . ,(gptel-runner-canvas--workspace
                                                     definition dir))))))
      `((writes . ,(if writes t :false)) (targets . ,(vconcat choices))))))

(defun gptel-runner-canvas--workflows (app _args)
  "List the explicitly permitted workflows and launch choices for APP."
  (let ((targets (and (gptel-runner-canvas-app-p app) gptel-runner-canvas--directories)))
    `((workflows .
       ,(vconcat
         (cl-loop for (name . keys) in gptel-runner-canvas-workflows
                  for definition = (gethash name gptel-runner--workflows)
                  when definition
                  collect
                  `((name . ,(symbol-name name))
                    (inputs . ,(vconcat (mapcar #'symbol-name keys)))
                    ,@(gptel-runner-canvas--launch-options definition targets)))))
      ,@(when targets `((defaultTarget . ,(caar targets)))))))

(defun gptel-runner-canvas--start (directory app args)
  "Launch a registered workflow for APP from DIRECTORY and validated ARGS.
Only the built-in dashboard can select among Emacs-provided launch targets."
  (let* ((targets (and (gptel-runner-canvas-app-p app) gptel-runner-canvas--directories))
         (directory (cond ((assq 'target args)
                           (or (cdr (assoc (alist-get 'target args) targets))
                               (user-error "Unknown launch target, reopen the form")))
                          (targets (cdar targets))
                          (t directory)))
         (default-directory directory)
         (requested (alist-get 'workflow args))
         (entry (cl-find requested gptel-runner-canvas-workflows
                         :key (lambda (item) (symbol-name (car item))) :test #'equal))
         (name (car entry))
         (definition (and name (gethash name gptel-runner--workflows)))
         (inputs (unless (eq (alist-get 'inputs args) :null) (alist-get 'inputs args)))
         (goal (alist-get 'goal args)))
    (unless definition (user-error "Workflow unavailable to this canvas"))
    (unless (and (stringp goal) (not (string-blank-p goal))
                 (cl-every (lambda (arg) (memq (car arg) '(workflow goal inputs target))) args)
                 (proper-list-p inputs)
                 (cl-every (lambda (item) (and (consp item) (memq (car item) (cdr entry))
                                               (stringp (cdr item))))
                           inputs))
      (user-error "Expected a goal and named string inputs from runner.workflows"))
    (let* ((writes (gptel-runner--node-writable-p (gptel-runner-workflow-root definition)))
           (workspace (gptel-runner-canvas--workspace definition directory))
           (print-length nil) (print-level nil) (print-escape-newlines t)
           (print-escape-control-characters t))
      (gptel-runner-canvas--confirm
       (format "Start %s%s in %S with goal %S and inputs %S?"
               name (if writes " with writes enabled" "") workspace goal inputs))
      (unless (and (equal entry (assq name gptel-runner-canvas-workflows))
                   (or (not targets) (gptel-runner-canvas-app-p app))
                   (eq definition (gethash name gptel-runner--workflows)))
        (user-error "Workflow changed while awaiting confirmation"))
      (let ((run (gptel-runner-start definition :goal goal :inputs inputs :workspace workspace
                                     :allow-writes writes :allow-unconfirmed-tools nil
                                     :auto-approve-tools nil)))
        `((id . ,(concat "local:" (gptel-runner-run-id run)))
          (message . ,(format "Started %s" name)))))))

(defun gptel-runner-canvas-actions ()
  "Return Runner operations for a trusted dashboard or authorized canvas.
This grants access to visible run metadata, prompts, results and artifacts in
this session and its background history.  Launches and changes require
confirmation in Emacs.  No operation grants tool approvals."
  (let ((cache (make-hash-table :test #'equal))
        (workspace default-directory))
    `(("runner.snapshot" . ,(apply-partially #'gptel-runner-canvas--snapshot cache))
      ("runner.detail" . gptel-runner-canvas--detail)
      ("runner.inspect" . gptel-runner-canvas--inspect)
      ("runner.artifacts" . gptel-runner-canvas--list-artifacts)
      ("runner.readArtifact" . gptel-runner-canvas--read-artifact)
      ("runner.action" . gptel-runner-canvas--action)
      ("runner.workflows" . gptel-runner-canvas--workflows)
      ("runner.start" . ,(apply-partially #'gptel-runner-canvas--start workspace)))))

(defun gptel-runner-canvas-app-p (app)
  "Return non-nil if APP is the currently registered Runner dashboard."
  (and app (eq app gptel-runner-canvas--app)
       (eq app (gptel-canvas-get "runner"))))

(defun gptel-runner-canvas-app (&optional directory)
  "Return the dedicated browser dashboard, registering DIRECTORY for launches.
DIRECTORY defaults to the current buffer's directory."
  (unless (and (require 'gptel-canvas nil t) (gptel-canvas-available-p))
    (user-error "Install and enable gptel-canvas to use the browser dashboard"))
  (let ((app (gptel-canvas-get "runner"))
        (directory (file-name-as-directory (expand-file-name (or directory default-directory)))))
    (when (and app (not (gptel-runner-canvas-app-p app)))
      (user-error "A different canvas already uses the reserved Runner identifier"))
    (unless app
      (setq gptel-runner-canvas--app
            (gptel-canvas-create
             :id "runner" :title "Runner"
             :html (with-temp-buffer
                     (insert-file-contents gptel-runner-canvas--html)
                     (buffer-string))
             :actions (append (gptel-runner-canvas-actions)
                              '(("runner.receipt" . gptel-runner-canvas--receipt))
                              (gptel-runner-canvas-session-actions)))
            gptel-runner-canvas--directories nil))
    (let ((target (or (rassoc directory gptel-runner-canvas--directories)
                      (cons (gptel-runner-jobs--id) directory))))
      (setq gptel-runner-canvas--directories
            (cons target (delq target gptel-runner-canvas--directories))))
    gptel-runner-canvas--app))

;;;###autoload
(defun gptel-runner-show-canvas (&optional directory)
  "Open the Runner dashboard with DIRECTORY as the default launch target.
Use the current directory or, with a prefix argument, prompt for one."
  (interactive (list (and current-prefix-arg
                          (read-directory-name "Runner workspace: " nil nil t))))
  (let ((app (gptel-runner-canvas-app directory)))
    (gptel-canvas-open app)))

(provide 'gptel-runner-canvas)
;;; gptel-runner-canvas.el ends here
