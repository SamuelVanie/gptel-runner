;;; gptel-runner-gptel.el --- gptel compatibility driver -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (gptel "0.9.9.6"))

;;; Commentary:

;; The only compatibility boundary allowed to mention private gptel symbols.
;; Loading this file does not require gptel; compatibility is checked before a
;; live dispatch so the rest of gptel-runner remains usable with fake drivers.

;;; Code:

(require 'cl-lib)
(require 'cl-macs)
(require 'json)
(require 'text-property-search)
(require 'gptel-runner-core)
(require 'gptel-runner-discussion)

;; A batch worker can load gptel from a checkout without package autoloads.
;; gptel uses this constructor when opening a chat with its default backend.
(autoload 'gptel-make-openai "gptel-openai")

(declare-function gptel "gptel")
(declare-function org-in-block-p "org")
(declare-function gptel-prompt-prefix-string "gptel-request")
(declare-function gptel--save-state "gptel")
(declare-function gptel--restore-state "gptel")
(declare-function gptel--get-buffer-bounds "gptel")
(declare-function gptel--restore-props "gptel")
(declare-function gptel-markdown-cycle-block "gptel")
(defvar gptel--markdown-block-map)
(declare-function gptel-backend-name "gptel-request")
(declare-function gptel--make-backend "gptel-request")
(declare-function org-entry-get "org")
(defvar gptel--backend-name)
(defvar gptel--preset)
(declare-function gptel-get-tool "gptel-request")
(declare-function gptel-tool-p "gptel-request")
(defvar gptel--known-backends)
(defvar gptel-backend)
(declare-function gptel--handle-post-insert "gptel")
(autoload 'gptel-runner-node-buffer "gptel-runner-store")
(autoload 'gptel-runner-call-chat-buffer "gptel-runner-store")
(autoload 'gptel-runner-store-track-chat "gptel-runner-store")
(autoload 'gptel-runner-store-track-child "gptel-runner-store")
(declare-function gptel-runner-store--child-owner "gptel-runner-store")
(declare-function gptel-request "gptel-request")
(declare-function gptel-abort "gptel-request")
(declare-function gptel-make-fsm "gptel-request")
(declare-function gptel-fsm-p "gptel-request")
(declare-function gptel-fsm-info "gptel-request")
(declare-function gptel-fsm-state "gptel-request")
(declare-function gptel-fsm-handlers "gptel-request")
(declare-function gptel--fsm-live-p "gptel")
(declare-function gptel--fsm-transition "gptel-request")
(declare-function gptel--inject-prompt "gptel-request")
(declare-function gptel--parse-list "gptel-request")
(declare-function gptel--trim-prefixes "gptel-request")
(declare-function gptel--handle-post "gptel-request")
(declare-function gptel--apply-preset "gptel")
(declare-function gptel--insert-response "gptel")
(declare-function gptel-curl--stream-insert-response "gptel")
(declare-function gptel--stream-convert-markdown->org "gptel-org")
(declare-function gptel--update-tool-ask "gptel")
(declare-function gptel--update-tool-call "gptel")
(declare-function gptel--update-status "gptel")
(declare-function gptel--update-wait "gptel")
(declare-function gptel-tool-name "gptel-request")
(declare-function gptel-tool-category "gptel-request")
(declare-function gptel-tool-function "gptel-request")
(declare-function gptel-tool-async "gptel-request")
(declare-function gptel--copy-tool "gptel-request")
(declare-function gptel--make-tool "gptel-request")
(declare-function gptel--parse-directive "gptel-request")
(declare-function gptel--accept-tool-calls "gptel")
(declare-function gptel--cleanup-tool-call-overlay "gptel")
(declare-function gptel-runner--complete-restored-call "gptel-runner-flow")
(declare-function gptel-runner--resume-discussions "gptel-runner-flow")
(declare-function gptel-agent-session--track "gptel-agent-session")
(declare-function gptel-agent-session-buffer-from-record "gptel-agent-session")

(defvar gptel-request--handlers)
(defvar gptel--request-alist)
(defvar gptel-send--transitions)
(defvar gptel-send--handlers)
(defvar gptel-confirm-tool-calls)
(defvar gptel-default-mode)
(defvar gptel-stream)
(defvar gptel-tools)
(defvar gptel--tool-names)
(defvar gptel-use-tools)
(defvar gptel-system-prompt)
(defvar gptel--known-presets)
(defvar gptel-directives)
(defvar gptel--schema)
(defvar gptel-agent-preset)
(defvar gptel-agent-child-buffer-functions)
(defvar gptel-agent-session-managed-externally)
(defvar gptel-agent-session--excluded)
(defvar gptel-agent-instructions-context-paths)
(defvar gptel-agent-policy--inherited)
;; gptel ignores unknown preset keys.  Retain an explicitly selected policy
;; even in a plain runner process so it cannot dispatch without enforcement.
(defvar gptel-agent-tool-policy nil)
;; Set before gptel enables its major and minor modes, including when
;; gptel-agent is loaded later during an existing workflow.
(put 'gptel-agent-session-managed-externally 'permanent-local t)
(put 'gptel-agent-session--excluded 'permanent-local t)
(defvar gptel--fsm-last)
(defvar gptel-response-separator)
(defvar-local gptel-runner-gptel--submitted-end nil
  "End of the last workflow prompt submitted in this node chat.")
(defvar-local gptel-runner-gptel--rendered-end nil
  "End of rendered request output, including text without a gptel property.")
(defvar-local gptel-runner-gptel--manual-requests nil
  "Ordinary gptel sends still using this node chat.")
(defvar-local gptel-runner-gptel--warned-context nil
  "Whether this chat has warned about context lost across checkpoints.")
(defvar-local gptel-runner-gptel--workflow-turns nil
  "Newest first (MARKER PROMPT BOUNDS) for generated turns in this chat.
BOUNDS is a context prefix length, a pair of repair offsets or `plain'
for an intervening task without starting context.")
;; These belong to the conversation and its in-flight requests.  Preserve the
;; marker objects shared with the renderer, including their insertion behavior.
(dolist (symbol '(gptel-runner-gptel--submitted-end
                  gptel-runner-gptel--rendered-end
                  gptel-runner-gptel--manual-requests))
  (put symbol 'permanent-local t))
(defvar gptel-prompt-transform-functions)

;; Optional integration uses only public gptel-agent APIs.  Agent lifecycle
;; objects and callbacks stay out of scheduler records and persisted jobs.
(declare-function gptel-agent-supervise "gptel-agent-tools")
(declare-function gptel-agent-supervision-allow-outside-reads "gptel-agent-tools" (scope fsm))
(declare-function gptel-agent-supervision-set-auto-approve-tools "gptel-agent-tools"
                  (scope enabled &optional fsm))
(declare-function gptel-agent-supervision-stop "gptel-agent-tools")
(declare-function gptel-agent-supervision-retry "gptel-agent-tools")
(declare-function gptel-agent-supervision-request-live-p "gptel-agent-tools")
(declare-function gptel-agent-supervision-question-live-p "gptel-agent-tools" (scope batch))
(declare-function gptel-agent-waiting-question-buffers "gptel-agent-tools" ())
(declare-function gptel-agent-supervision-answer-questions "gptel-agent-tools" (scope batch answers))
(declare-function gptel-agent-allow-outside-access "gptel-agent-access")
(declare-function gptel-agent-outside-folders "gptel-agent-access" (calls info))
(declare-function gptel-agent-allow-outside-folder "gptel-agent-access" (folder calls &optional ov))
(declare-function gptel-agent-revoke-outside-access "gptel-agent-access")
(declare-function gptel-agent-policy-request-trust-tool "gptel-agent-policy-request" (fsm tool))
(declare-function gptel-agent-policy-buffer-ceiling "gptel-agent-policy" (&optional buffer))
(declare-function gptel-agent-policy-inherit "gptel-agent-policy" (ceiling))
(declare-function gptel-agent-policy-request-ceiling "gptel-agent-policy-request" (fsm))

(cl-defstruct (gptel-runner-gptel-driver
               (:constructor gptel-runner-gptel-driver-create))
  "Driver backed by `gptel-request'.
SUBAGENT-PRESET is (VALUE) at launch, or nil if the option was unbound."
  subagent-preset)

(cl-defmethod gptel-runner-driver-for-run ((driver gptel-runner-gptel-driver))
  "Capture the launching buffer's worker defaults on a copy of DRIVER.
Presets may contain functions and backend objects.  Keep them out of
checkpoints and use the loading Emacs's configuration on restore."
  (let ((local (copy-gptel-runner-gptel-driver driver)))
    (setf (gptel-runner-gptel-driver-subagent-preset local)
          (when (boundp 'gptel-agent-preset) (list (copy-tree gptel-agent-preset))))
    local))

(defun gptel-runner-gptel--inherit-subagent-preset (call)
  "Give CALL's chat its run's worker preset unless the chat has its own."
  (when-let* (((not (local-variable-p 'gptel-agent-preset)))
              (driver (gptel-runner-run-driver (gptel-runner-call-run call)))
              ((gptel-runner-gptel-driver-p driver))
              (preset (gptel-runner-gptel-driver-subagent-preset driver)))
    (setq-local gptel-agent-preset (copy-tree (car preset)))))

(defvar gptel-runner-gptel--starting nil
  "FSM whose synchronous setup is still protected by its caller.")

(defvar gptel-runner-gptel--approval-owner nil
  "Call, FSM, optional supervisor and guarded tools currently being drawn.")

(defvar gptel-runner-gptel--dispatch-owner nil
  "Call and pending entry during dispatch of a consumed dashboard approval.")

(defvar gptel-runner-gptel--approval-callbacks
  (make-hash-table :test #'eq :weakness 'key)
  "Map each retained tool callback to its originating call and interaction ID.
Native inspection or extension code can pass the edited calls without the
overlay.  Keep the ownership check as long as that callback is reachable.")

(defvar gptel-runner-headless nil
  "Non-nil when runner interactions are handled without local UI.")

(defvar gptel-runner-interaction-hook nil
  "Hook receiving a call and a serializable pending interaction plist.
Live tool callbacks remain private to the driver's call data.  Consumers
must route replies back to that owning process.")

(defun gptel-runner-gptel--tool-data (tools &optional results)
  "Return data-only descriptions of TOOLS, optionally including RESULTS."
  (mapcar
   (lambda (entry)
     ;; An unavailable tool can still return an error with no tool object.
     (append (list :name (if (car entry) (gptel-tool-name (car entry)) "Unknown tool")
                   :args (copy-tree (cadr entry) t))
             (when results (list :result (copy-tree (nth 2 entry) t)))))
   tools))

(defun gptel-runner-gptel--interactions (call)
  "Return CALL's private pending interactions in display order."
  (plist-get (gptel-runner-call-driver-data call) :pending-interactions))

(defun gptel-runner-gptel--set-interactions (call pending)
  "Store PENDING interactions for CALL."
  (setf (gptel-runner-call-driver-data call)
        (plist-put (gptel-runner-call-driver-data call) :pending-interactions pending)))

(defun gptel-runner-gptel--interaction-overlay (pending)
  "Return the live native preview that still belongs to PENDING."
  (when-let* ((overlay (plist-get pending :overlay))
              ((overlay-buffer overlay))
              ((equal (cdr (overlay-get overlay 'gptel-runner-interaction))
                      (plist-get (plist-get pending :description) :id))))
    overlay))

(defmacro gptel-runner-gptel--cleanup (&rest body)
  "Run cleanup BODY without letting one failure block other teardown."
  (declare (indent 0))
  `(condition-case err
       (progn ,@body)
     ((error quit) (message "Runner request cleanup failed: %S" err))))

(defun gptel-runner-gptel--dismiss-preview (pending)
  "Remove PENDING's native prompt and release its tool-specific previews."
  (when-let* ((overlay (gptel-runner-gptel--interaction-overlay pending)))
    (with-current-buffer (overlay-buffer overlay)
      (save-restriction
        (widen)
        (unwind-protect
            (if (fboundp 'gptel--cleanup-tool-call-overlay)
                (gptel--cleanup-tool-call-overlay overlay)
              ;; Older gptel releases expose preview teardown on the overlay.
              (dolist (teardown (overlay-get overlay 'previews))
                (when (car teardown)
                  (gptel-runner-gptel--cleanup (apply teardown))))
              (let ((inhibit-read-only t))
                (dolist (prompt (overlay-get overlay 'prompt))
                  (when (overlay-buffer prompt)
                    (delete-region (overlay-start prompt) (overlay-end prompt))))))
          (delete-overlay overlay))))))

(defun gptel-runner-gptel--interaction-live-p (call pending)
  "Whether PENDING still belongs to a live request in CALL's generation."
  (let ((description (plist-get pending :description))
        (fsm (plist-get pending :fsm)))
    (and (not (gptel-runner--call-terminal-p call))
         (not (plist-get (plist-get pending :info) :runner-retired))
         (= (gptel-runner-call-generation call)
            (plist-get description :generation))
         (buffer-live-p (or (plist-get pending :buffer)
                            (gptel-runner-call-buffer call)))
         (or (null (plist-get pending :overlay))
             (gptel-runner-gptel--interaction-overlay pending))
         (if-let* ((batch (plist-get pending :question-batch)))
             ;; An implicit wait at turn completion can also hold a batch.
             (gptel-agent-supervision-question-live-p
              (plist-get pending :agent-supervision) batch)
           (and (or (null (plist-get pending :agent-supervision))
                    (gptel-agent-supervision-request-live-p
                     (plist-get pending :agent-supervision) fsm))
                (or (null fsm)
                    (and (eq (gptel-fsm-state fsm) 'TOOL)
                         (eq (plist-get pending :info) (gptel-fsm-info fsm)))))))))

(defun gptel-runner-gptel-pending-interactions (call)
  "Return data-only descriptions of the currently actionable requests on CALL."
  (cl-loop for entry in (gptel-runner-gptel--interactions call)
           when (gptel-runner-gptel--interaction-live-p call entry)
           collect (copy-tree (plist-get entry :description) t)))

(defun gptel-runner-gptel--live-interaction (call id)
  "Find the pending interaction with ID on CALL."
  (cl-find-if (lambda (pending)
                (and (equal id (plist-get (plist-get pending :description) :id))
                     (gptel-runner-gptel--interaction-live-p call pending)))
              (gptel-runner-gptel--interactions call)))

(defun gptel-runner-gptel-interaction-pending-p (call id)
  "Whether interaction ID is still pending on CALL."
  (and (gptel-runner-gptel--live-interaction call id) t))

(defun gptel-runner-gptel-interaction-target (call id)
  "Return the native approval overlay or question buffer for CALL and ID.
Return nil when this interaction has no live native surface.  A buffer
name in the serializable description is never used for navigation."
  (when-let* ((entry (gptel-runner-gptel--live-interaction call id)))
    (or (gptel-runner-gptel--interaction-overlay entry)
        (when-let* ((batch (plist-get entry :question-batch))
                    ((fboundp 'gptel-agent-waiting-question-buffers))
                    ((boundp 'gptel-agent--question-queue)))
          (cl-find batch (gptel-agent-waiting-question-buffers)
                   :key (lambda (buffer)
                          (buffer-local-value 'gptel-agent--question-queue buffer))
                   :test #'eq)))))

(defun gptel-runner-gptel-check-interaction (call id kind &optional answers folder)
  "Check that ID on CALL is live and accepts KIND and optional ANSWERS.
Return the private pending entry.  For a question batch, ANSWERS must
be nil for cancellation or a list with one nonblank string per question.
FOLDER must be one of the directories offered by this exact tool request."
  (let* ((pending (gptel-runner-gptel--live-interaction call id))
         (description (plist-get pending :description)))
    (unless pending (user-error "Interaction %s is no longer pending" id))
    (unless (eq kind (or (plist-get description :kind) 'tool-approval))
      (user-error "Interaction %s does not accept this action" id))
    (when (and folder
               (not (and (eq kind 'tool-approval)
                         (member folder (plist-get description :outside-folders))
                         (fboundp 'gptel-agent-allow-outside-folder))))
      (user-error "This request does not offer access to that folder"))
    (when (and answers (eq kind 'question)
               (not (and (proper-list-p answers)
                         (= (length answers) (length (plist-get description :questions)))
                         (cl-every (lambda (s) (and (stringp s) (not (string-blank-p s))))
                                   answers))))
      (user-error "Supply one nonblank answer per question"))
    pending))

(defun gptel-runner-gptel--sync-interactions (call)
  "Discard stale interactions and retain CALL's waiting state for live ones."
  (let* ((previous (gptel-runner-gptel--interactions call))
         (pending
          (cl-loop for entry in previous
                   if (gptel-runner-gptel--interaction-live-p call entry) collect entry
                   else do (gptel-runner-gptel--dismiss-preview entry))))
    (gptel-runner-gptel--set-interactions call pending)
    (cond
     ((and pending
           (not (eq (gptel-runner-call-state call) 'waiting-confirmation)))
      (gptel-runner-gptel--observe call 'waiting-confirmation))
     ;; A background worker can finish, or lose its approval, while the
     ;; parent is already receiving a reply.  Resuming a parked parent also
     ;; goes straight to WAIT without another parent tool-result callback.
     ((and (not pending)
           (memq (gptel-runner-call-state call) '(waiting-tool waiting-confirmation))
           (gptel-runner-call-fsm call)
           (memq (gptel-fsm-state (gptel-runner-call-fsm call)) '(WAIT TYPE)))
      (gptel-runner-gptel--observe call 'tool-wait-ended))
     ((and previous (null pending)
           (eq (gptel-runner-call-state call) 'waiting-confirmation))
      (gptel-runner-gptel--observe
       call 'waiting-tool (gptel-runner-call-tool-names call))))))

(defun gptel-runner-gptel--publish-interaction (call fsm scope description private)
  "Publish DESCRIPTION for CALL and retain PRIVATE handles from FSM and SCOPE."
  (let* ((info (and fsm (gptel-fsm-info fsm)))
         (buffer (if info (plist-get info :buffer) (gptel-runner-call-buffer call)))
         (interaction (append (list :id (gptel-runner--id "interaction")
                                    :call-id (gptel-runner-call-id call)
                                    :generation (gptel-runner-call-generation call)
                                    :requested-at (float-time)
                                    :source-buffer (buffer-name buffer))
                              description)))
    (when-let* ((overlay (plist-get private :overlay)))
      (overlay-put overlay 'gptel-runner-interaction
                   (cons call (plist-get interaction :id))))
    (dolist (tool (plist-get private :tools))
      (puthash (nth 2 tool) (cons call (plist-get interaction :id))
               gptel-runner-gptel--approval-callbacks))
    (gptel-runner-gptel--set-interactions
     call (append (gptel-runner-gptel--interactions call)
                  (list (append (list :description interaction :fsm fsm
                                      :agent-supervision scope :info info :buffer buffer)
                                private))))
    (if (and (eq (plist-get interaction :kind) 'tool-approval)
             (gptel-runner-auto-approve-tools-p (gptel-runner-call-run call)))
        ;; Consume through the normal single-use path without advertising a
        ;; pending request, or leaving a stale "Run tools?" in the mode line.
        (progn
          (plist-put info :tool-pending nil)
          (gptel-runner-gptel-answer-interaction call (plist-get interaction :id) t))
      (gptel-runner-gptel--sync-interactions call)
      (run-hook-with-args 'gptel-runner-interaction-hook call
                          (copy-tree interaction t)))
    interaction))

(defun gptel-runner-gptel--pending-interaction (call tools &optional fsm scope overlay)
  "Publish CALL's TOOLS from FSM with optional supervisor SCOPE and OVERLAY."
  (gptel-runner-gptel--publish-interaction
   call fsm scope
   (list :kind 'tool-approval :tools (gptel-runner-gptel--tool-data tools)
         :outside-access
         (and (fboundp 'gptel-agent-allow-outside-access)
              fsm
              (cl-some
               (lambda (item)
                 (and (plist-get item :agent-access-pending)
                      (not (plist-get item :result))
                      (cl-some
                       (lambda (tool)
                         (and (equal (gptel-tool-name (car tool)) (plist-get item :name))
                              (eq (cadr tool) (plist-get item :args))))
                       tools)))
               (plist-get (gptel-fsm-info fsm) :tool-use))
              t)
         :outside-folders
         (and fsm (fboundp 'gptel-agent-outside-folders)
              (fboundp 'gptel-agent-allow-outside-folder)
              (gptel-agent-outside-folders tools (gptel-fsm-info fsm))))
   (list :tools tools :overlay overlay)))

(defun gptel-runner-gptel-answer-questions (call id answers)
  "Return ANSWERS to the question batch with ID on CALL, or cancel it with nil."
  (let ((pending (gptel-runner-gptel-check-interaction call id 'question answers)))
    ;; The callback can immediately start another batch or finish this call.
    (gptel-runner-gptel--set-interactions
     call (remq pending (gptel-runner-gptel--interactions call)))
    (gptel-runner--emit (gptel-runner-call-run call) 'interaction-answered
                        (gptel-runner-call-node call) call
                        (list :id id :decision (if answers 'answer 'cancel-questions)))
    (gptel-runner-gptel--observe call 'waiting-tool '("AskUserQuestion"))
    (unwind-protect
        (gptel-agent-supervision-answer-questions
         (plist-get pending :agent-supervision) (plist-get pending :question-batch) answers)
      (gptel-runner-gptel--sync-interactions call))))

(defun gptel-runner-gptel--skip-tool-display-p (call info)
  "Whether CALL should handle INFO's approval without a native preview."
  (or gptel-runner-headless
      (gptel-runner-auto-approve-tools-p (gptel-runner-call-run call))
      ;; Native display falls back to a blocking minibuffer prompt here.
      ;; Keep the request on the dashboard even when the chat is read-only.
      (when-let* ((position (or (plist-get info :tracking-marker)
                                (plist-get info :position)))
                  ((markerp position))
                  (buffer (marker-buffer position)))
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (or buffer-read-only
                (get-char-property (max (point-min) (1- position)) 'read-only)))))))

(defun gptel-runner-gptel--approval-overlay (prompt info tools)
  "Find the native overlay for INFO and TOOLS, with optional PROMPT."
  (when-let* ((buffer (or (and (overlayp prompt) (overlay-buffer prompt))
                          (and (markerp (plist-get info :position))
                               (marker-buffer (plist-get info :position))))))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        ;; Display advice can discard the return value.  In that case match
        ;; the exact guarded callback, never just a tool name or a position.
        (cl-find-if
         (lambda (ov)
           (and (eq (overlay-get ov 'info) info)
                (or (and prompt (memq prompt (overlay-get ov 'prompt)))
                    (cl-find (nth 2 (car tools)) (overlay-get ov 'gptel-tool)
                             :key #'caddr :test #'eq))))
         (if (and (overlayp prompt) (overlay-buffer prompt))
             (overlays-in (max (point-min) (1- (overlay-start prompt)))
                          (min (point-max) (1+ (overlay-end prompt))))
           (overlays-in (point-min) (point-max))))))))

(defun gptel-runner-gptel--display-tool-calls (original tools info &rest args)
  "Register the native approval drawn by ORIGINAL for TOOLS, INFO and ARGS."
  (let* ((call (plist-get info :context))
         (gptel-runner-gptel--approval-owner
          (and (gptel-runner-call-p call)
               (list call (gptel-runner-call-fsm call) nil tools)))
         ;; Supervision supplies the owner of a descendant during display.
         (prompt (apply original tools info args)))
    (when gptel-runner-gptel--approval-owner
      (pcase-let ((`(,owner ,fsm ,scope ,guarded) gptel-runner-gptel--approval-owner))
        (when-let* ((fsm)
                    ((eq (gptel-fsm-info fsm) info))
                    (overlay (gptel-runner-gptel--approval-overlay prompt info guarded)))
          ;; The overlay contains the guarded tool functions and editable
          ;; callbacks that gptel will use when accepted in the conversation.
          (gptel-runner-gptel--pending-interaction
           owner (overlay-get overlay 'gptel-tool) fsm scope overlay))))
    prompt))

(defun gptel-runner-gptel--tool-live-p (call fsm generation scope)
  "Whether CALL can execute a tool for FSM in GENERATION and optional SCOPE."
  (and (= generation (gptel-runner-call-generation call))
       (let ((state (gptel-runner-run-state (gptel-runner-call-run call))))
         (or (eq state 'running)
             (and (eq state 'paused)
                  (plist-get (gptel-runner-call-driver-data call) :feedback-active))))
       (gptel-runner-call-fsm call)
       (gptel-runner-gptel--request-live-p call (gptel-runner-call-fsm call))
       (eq (gptel-fsm-state fsm) 'TOOL)
       (not (plist-get (gptel-fsm-info fsm) :runner-retired))
       (if scope
           (gptel-agent-supervision-request-live-p scope fsm)
         (eq fsm (gptel-runner-call-fsm call)))))

(defvar gptel-runner-gptel--tool-owner nil
  "Current dispatch's (CALL FSM GENERATION SCOPE), or `external' for other chats.
A discussion can inherit copies of its parent's tools.  Bind ownership at
invocation so it never inherits the parent's callbacks or lifetime.")

(defun gptel-runner-gptel--invoke-tool (tool &rest args)
  "Invoke TOOL with ARGS once, delivering at most one asynchronous result."
  (let ((owner gptel-runner-gptel--tool-owner)
        ;; An edited or inherited tool can already contain a dispatch guard.
        (gptel-runner-gptel--tool-owner 'external))
    (cond
     ((eq owner 'external) (apply (gptel-tool-function tool) args))
     ((and owner (apply #'gptel-runner-gptel--tool-live-p owner))
      (if (not (gptel-tool-async tool))
          (apply (gptel-tool-function tool) args)
        (let* ((root (gptel-runner-call-fsm (car owner)))
               (info (gptel-fsm-info (cadr owner)))
               (batch (plist-get info :runner-tool-batch))
               (callback (pop args))
               finished
               (finish
                (lambda (value)
                  (when (and (not finished) (apply #'gptel-runner-gptel--tool-live-p owner)
                             (eq batch (plist-get info :runner-tool-batch)))
                    (setq finished t)
                    ;; A broken result processor cannot safely be retried.
                    (condition-case err
                        (funcall callback value)
                      ((error quit) (gptel-runner-gptel--fail-request root err)))))))
          (condition-case err
              (apply (gptel-tool-function tool) finish args)
            (error
             (unless finished
               (funcall finish
                        (format "Error starting %s: %s. Check for side effects before retrying."
                                (gptel-tool-name tool) (error-message-string err))))))))))))

(defun gptel-runner-gptel--guard-tool (tool)
  "Make a request-local copy of TOOL with a dispatch guard."
  (let ((copy (gptel--copy-tool tool)))
    ;; Resolve the slot at runtime.  Runner also compiles without gptel.
    (setf (cl-struct-slot-value (type-of copy) 'function copy)
          (apply-partially #'gptel-runner-gptel--invoke-tool tool))
    copy))

(defun gptel-runner-gptel--dispatch-tools (original fsm)
  "Run ORIGINAL once per live runner tool batch in FSM.
Guard the actual invocations as well, since the first tool or a
confirmation predicate can cancel the call while dispatch is on stack."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context))
         (batch (plist-get info :tool-use))
         (gptel-runner-gptel--tool-owner
          (if (gptel-runner-call-p call)
              (list call fsm (gptel-runner-call-generation call) nil)
            'external)))
    (cond
     ((eq gptel-runner-gptel--tool-owner 'external) (funcall original fsm))
     ((and (apply #'gptel-runner-gptel--tool-live-p gptel-runner-gptel--tool-owner)
           (not (eq batch (plist-get info :runner-tool-batch))))
      (plist-put info :runner-tool-batch batch)
      (let ((guarded (plist-get info :runner-guarded-tools))
            (names (mapcar (lambda (item) (plist-get item :name)) batch)))
        ;; A skill may add or replace tools between rounds.  Guard only
        ;; selected instances, preserving private handoff policy grants.
        (plist-put info :tools
                   (mapcar (lambda (tool)
                             (if (or (memq tool guarded)
                                     (not (member (gptel-tool-name tool) names))
                                     (and (equal (gptel-tool-category tool) "gptel-runner")
                                          (gptel-runner-gptel--routing-tool-p tool)))
                                 tool
                               (gptel-runner-gptel--guard-tool tool)))
                           (plist-get info :tools)))
        (prog1 (funcall original fsm)
          ;; Remember the final decorated instances, including any wrappers
          ;; installed by the tool's own package during dispatch.
          (plist-put info :runner-guarded-tools
                     (cl-loop for tool in (plist-get info :tools)
                              when (or (memq tool guarded)
                                       (member (gptel-tool-name tool) names))
                              collect tool))))))))

(defun gptel-runner-gptel--dispatch-interaction (call pending decision allow-outside folder)
  "Apply CALL's DECISION for PENDING with optional ALLOW-OUTSIDE or FOLDER."
  (let* ((description (plist-get pending :description))
         (tools (plist-get pending :tools))
         (live (lambda ()
                 (gptel-runner-gptel--tool-live-p
                  call (plist-get pending :fsm) (plist-get description :generation)
                  (plist-get pending :agent-supervision)))))
    (when (funcall live)
      (with-current-buffer (plist-get pending :buffer)
        (gptel-runner-gptel--observe
         call 'waiting-tool (mapcar (lambda (item) (plist-get item :name))
                                     (plist-get description :tools)))
        (when (funcall live)
          (let ((gptel-runner-gptel--dispatch-owner
                 (and (eq decision 'approve) (cons call pending))))
            (cond
             ((eq decision 'deny)
              (dolist (tool tools)
                (when (funcall live)
                  (funcall (nth 2 tool) "Tool call rejected by user."))))
             ((or allow-outside folder)
              ;; Retain owners for revocation, never for persistence or
              ;; inheritance by another call or child conversation.
              (setf (gptel-runner-call-driver-data call)
                    (plist-put
                     (gptel-runner-call-driver-data call) :outside-access-buffers
                     (cl-adjoin (current-buffer)
                                (plist-get (gptel-runner-call-driver-data call)
                                           :outside-access-buffers))))
              (if folder
                  (gptel-agent-allow-outside-folder folder tools)
                (gptel-agent-allow-outside-access tools)))
             (t (gptel--accept-tool-calls tools)))))))))

(defun gptel-runner-gptel--answer-interaction (call interaction-id decision
                                                  &optional allow-outside folder)
  "Apply DECISION to CALL's live INTERACTION-ID once.
DECISION is `approve', `deny', or `cancel'.  ALLOW-OUTSIDE grants access to
all outside paths, while FOLDER grants access only to that directory tree."
  (unless (gptel-runner-call-p call)
    (user-error "Unknown runner call"))
  (let* ((pending (gptel-runner-gptel-check-interaction
                   call interaction-id 'tool-approval nil folder))
         (description (plist-get pending :description)))
    (when (and folder (or allow-outside (not (eq decision 'approve))))
      (user-error "Folder access requires a separate approval"))
    (when (and allow-outside
               (not (and (eq decision 'approve) (plist-get description :outside-access)
                         (fboundp 'gptel-agent-allow-outside-access))))
      (user-error "This request cannot grant outside file access"))
    ;; Consume before executing: synchronous tools may create a new gate.
    (gptel-runner-gptel--set-interactions
     call (remq pending (gptel-runner-gptel--interactions call)))
    (let ((root (gptel-runner-call-fsm call))
          (generation (plist-get description :generation)))
      (condition-case err
          (unwind-protect
              (progn
                (gptel-runner-gptel--dismiss-preview pending)
                (gptel-runner--emit
                 (gptel-runner-call-run call) 'interaction-answered
                 (gptel-runner-call-node call) call
                 (list :id interaction-id :approved (eq decision 'approve) :decision decision
                       :allow-outside (and allow-outside t) :allow-folder folder))
                (unless (eq decision 'cancel)
                  (gptel-runner-gptel--dispatch-interaction
                   call pending decision allow-outside folder)))
            (when (= generation (gptel-runner-call-generation call))
              (if (eq decision 'cancel)
                  (gptel-runner-abort-call call 'tool-rejected)
                (gptel-runner-gptel--sync-interactions call))))
        ((error quit)
         ;; A consumed approval must never leave the owner waiting for it.
         (when root (gptel-runner-gptel--fail-request root err))
         (signal (car err) (cdr err)))))
    call))

(defun gptel-runner-gptel-answer-interaction (call interaction-id approve
                                                &optional allow-outside folder)
  "Answer CALL's pending INTERACTION-ID, running tools when APPROVE is non-nil.
Rejecting cancels the call.  Replies are accepted once and only while the
interaction's generation is current.  ALLOW-OUTSIDE uses gptel-agent's public
approval action to remember all outside file access in this conversation.
Alternatively, FOLDER remembers just that displayed directory and its subtree.
Ordinary confirmations and file reviews remain enabled."
  (gptel-runner-gptel--answer-interaction
   call interaction-id (if approve 'approve 'cancel) allow-outside folder))

(defun gptel-runner-gptel--check-interaction-ids (call ids)
  "Check that every displayed interaction in IDS is distinct and live on CALL."
  (unless (and ids (equal ids (delete-dups (copy-sequence ids))))
    (user-error "Supply a nonempty set of distinct interaction IDs"))
  (dolist (id ids)
    (gptel-runner-gptel-check-interaction call id 'tool-approval)))

(defun gptel-runner-gptel-deny-interactions (call ids)
  "Decline exactly the pending request IDS on CALL and let their agents continue."
  (gptel-runner-gptel--check-interaction-ids call ids)
  (dolist (id ids)
    (gptel-runner-gptel--answer-interaction call id 'deny)))

(defun gptel-runner-gptel-approve-interactions (call ids &optional allow-outside)
  "Approve exactly IDS on CALL, optionally remembering ALLOW-OUTSIDE access.
Validate the complete displayed set before executing any tools.  New requests
created by these tools are never included.  Every execution rechecks liveness."
  (gptel-runner-gptel--check-interaction-ids call ids)
  (let ((outside-ids
         (cl-loop for pending in (gptel-runner-gptel--interactions call)
                  for description = (plist-get pending :description)
                  when (and (member (plist-get description :id) ids)
                            (plist-get description :outside-access))
                  collect (plist-get description :id))))
    (when (and allow-outside
               (not (and outside-ids (fboundp 'gptel-agent-allow-outside-access))))
      (user-error "No displayed request can grant outside file access"))
    (dolist (id ids)
      (gptel-runner-gptel-answer-interaction
       call id t (and allow-outside (member id outside-ids))))))

(defun gptel-runner-gptel--configure-auto-approval (call)
  "Apply CALL's run setting to file reviews in its live supervision scope."
  (when-let* (((fboundp 'gptel-agent-supervision-set-auto-approve-tools))
              (scope (plist-get (gptel-runner-call-driver-data call) :agent-supervision)))
    (let ((enabled (gptel-runner-auto-approve-tools-p (gptel-runner-call-run call)))
          (fsm (gptel-runner-call-fsm call)))
      (gptel-agent-supervision-set-auto-approve-tools
       scope enabled
       (and enabled fsm (not (memq (gptel-fsm-state fsm) '(DONE ABRT ERRS)))
            (buffer-live-p (plist-get (gptel-fsm-info fsm) :buffer)) fsm)))))

(cl-defmethod gptel-runner-driver-update-tool-approvals
  ((_driver gptel-runner-gptel-driver) run)
  "Update supervised edits and process outstanding tool approvals in RUN."
  ;; A request in retry backoff keeps its supervisor while releasing its
  ;; concurrency slot.  Update it too, before any pending tool can run.
  (let ((calls (cl-loop for call in (gptel-runner-run-calls run)
                        unless (gptel-runner--call-terminal-p call) collect call)))
    (mapc #'gptel-runner-gptel--configure-auto-approval calls)
    (dolist (call calls)
      (dolist (pending (gptel-runner-gptel--interactions call))
        ;; Earlier tools can finish a call, cancel a sibling or change the
        ;; setting.  Recheck each ID and never answer a question batch.
        (let* ((item (plist-get pending :description))
               (id (plist-get item :id)))
          (when (and (gptel-runner-auto-approve-tools-p run)
                     (eq (or (plist-get item :kind) 'tool-approval) 'tool-approval)
                     (gptel-runner-gptel-interaction-pending-p call id))
            (gptel-runner-gptel-answer-interaction call id t)))))))

(defun gptel-runner-gptel-revoke-outside-access (call)
  "Revoke outside file access granted through CALL's runner controls."
  (dolist (buffer (plist-get (gptel-runner-call-driver-data call)
                             :outside-access-buffers))
    (when (and (buffer-live-p buffer)
               (fboundp 'gptel-agent-revoke-outside-access))
      (gptel-runner-gptel--cleanup
        (with-current-buffer buffer (gptel-agent-revoke-outside-access)))))
  (setf (gptel-runner-call-driver-data call)
        (plist-put (gptel-runner-call-driver-data call) :outside-access-buffers nil)))

(defun gptel-runner-gptel--compatibility-error (&rest missing)
  "Signal an actionable compatibility error listing MISSING API pieces."
  (error (concat "gptel-runner compatibility failure: missing or unsupported "
                 "%S.  Install gptel >= 0.9.9.6 or update "
                 "gptel-runner-gptel.el for this gptel version")
         missing))

(defun gptel-runner-gptel-supervised-tool-p (tool)
  "Whether TOOL needs agent supervision in a workflow request.
Accept a live gptel tool, a (CATEGORY NAME) reference or a legacy NAME."
  (let ((name (cond
               ((stringp tool) tool)
               ((consp tool) (and (equal (car tool) "gptel-agent") (cadr tool)))
               ((equal (gptel-tool-category tool) "gptel-agent")
                (gptel-tool-name tool)))))
    (member name '("Agent" "AgentControl" "Discussion" "DiscussionControl"
                   "DiscussionReport" "MainChat" "AskUserQuestion"))))

(defun gptel-runner-gptel-require-policy ()
  "Load agent policy enforcement or signal an actionable error."
  (unless (and (require 'gptel-agent-policy-request nil t)
               (cl-every #'fboundp '(gptel-agent-policy-buffer-ceiling
                                     gptel-agent-policy-inherit
                                     gptel-agent-policy-request-ceiling
                                     gptel-agent-policy-request-trust-tool)))
    (user-error "Install gptel-agent with tool policy support for this protected chat"))
  t)

(defun gptel-runner-gptel--check-request-policy (fsm buffer)
  "Check that FSM captured the constraints selected or inherited by BUFFER."
  (with-current-buffer buffer
    (let ((inherited (bound-and-true-p gptel-agent-policy--inherited)))
      (when (or gptel-agent-tool-policy inherited)
        (gptel-runner-gptel-require-policy)
        ;; Loading enforcement during realization is too late to capture a
        ;; policy introduced by a prompt transform.  Verify its actual ceiling.
        (let ((captured (gptel-agent-policy-request-ceiling fsm)))
          (unless (and (cl-subsetp inherited captured :test #'equal)
                       (or (null gptel-agent-tool-policy)
                           (assq gptel-agent-tool-policy captured)))
            (user-error "Tool policy was not captured for this request")))))))

(defun gptel-runner-gptel--start-supervision (call)
  "Return the gptel-agent supervisor for CALL, attaching one if available."
  ;; Attach early so transforms can register descendants with the supervisor.
  ;; Some hosts load older tools for unrelated chats.  Check whether this
  ;; request actually needs supervision once its transforms have run.
  (when (and (featurep 'gptel-agent-tools)
             (cl-every #'fboundp '(gptel-agent-supervise gptel-agent-supervision-stop
                                   gptel-agent-supervision-retry
                                   gptel-agent-supervision-request-live-p)))
    (unless (plist-get (gptel-runner-call-driver-data call) :agent-supervision)
      (let* ((generation (gptel-runner-call-generation call))
             (questions
              ;; Native question forms remain usable under supervision.
              ;; Publish the batch in both modes so a hidden child also
              ;; appears in its owning run's decision count.
              (when (and (fboundp 'gptel-agent-supervision-answer-questions)
                         (fboundp 'gptel-agent-supervision-question-live-p))
                (lambda (scope fsm items batch)
                  (when (and (= generation (gptel-runner-call-generation call))
                             (not (gptel-runner--call-terminal-p call)))
                    (gptel-runner-gptel--publish-interaction
                     call fsm scope (list :kind 'question :questions items)
                     (list :question-batch batch)))))))
        (setf (gptel-runner-call-driver-data call)
              (plist-put
               (gptel-runner-call-driver-data call) :agent-supervision
               (apply #'gptel-agent-supervise
                (gptel-runner-call-buffer call)
                :on-state-change
                (lambda (_scope _fsm event)
                  (when (and (= generation (gptel-runner-call-generation call))
                             (not (gptel-runner--call-terminal-p call)))
                    (when (eq event 'waiting-discussions)
                      (gptel-runner-gptel--observe call 'waiting-tool '("Discussion")))
                    (gptel-runner-gptel--sync-interactions call)))
                :on-tool-approval
                (lambda (scope fsm calls)
                  (cond
                   ((or (/= generation (gptel-runner-call-generation call))
                        (gptel-runner--call-terminal-p call)) t)
                   ((gptel-runner-gptel--skip-tool-display-p call (gptel-fsm-info fsm))
                    (gptel-runner-gptel--pending-interaction call calls fsm scope)
                    t)
                   (t
                    (setq gptel-runner-gptel--approval-owner (list call fsm scope calls))
                    nil)))
                (when questions (list :on-question questions)))))))
    (plist-get (gptel-runner-call-driver-data call) :agent-supervision)))

(defun gptel-runner-gptel--stop-supervision (call)
  "Release CALL's optional agent supervisor and pending approvals."
  (let ((pending (gptel-runner-gptel--interactions call))
        (scope (plist-get (gptel-runner-call-driver-data call) :agent-supervision)))
    ;; Revoke every approval before a teardown callback can reenter Emacs.
    (gptel-runner-gptel--set-interactions call nil)
    (setf (gptel-runner-call-driver-data call)
          (plist-put (gptel-runner-call-driver-data call) :agent-supervision nil))
    (dolist (entry pending)
      (gptel-runner-gptel--cleanup (gptel-runner-gptel--dismiss-preview entry)))
    (gptel-runner-gptel--cleanup (gptel-runner-gptel-revoke-outside-access call))
    (when scope
      (gptel-runner-gptel--cleanup (gptel-agent-supervision-stop scope)))))

(defun gptel-runner-gptel--check-api ()
  "Load gptel and validate the supported request API shape."
  (unless (require 'gptel nil t)
    (gptel-runner-gptel--compatibility-error 'gptel))
  (unless (require 'gptel-request nil t)
    (gptel-runner-gptel--compatibility-error 'gptel-request-library))
  (dolist (function '(gptel-request gptel-abort gptel-make-fsm gptel--realize-query
                      gptel--fsm-transition gptel--handle-post
                      gptel--apply-preset gptel--insert-response
                      gptel-curl--stream-insert-response
                      gptel--update-tool-ask gptel--update-tool-call
                      gptel--update-status gptel--update-wait
                      gptel--accept-tool-calls gptel--display-tool-calls
                      gptel--reject-tool-calls gptel--steer-tool-calls
                      gptel--inspect-accept-tool-calls gptel--process-tool-call
                      gptel--copy-tool gptel--make-tool gptel--handle-tool-use
                      gptel--handle-pre-tool
                      gptel--handle-post-tool gptel--handle-tool-steer
                      gptel--tool-steer-p))
    (unless (fboundp function)
      (gptel-runner-gptel--compatibility-error function)))
  t)

(defun gptel-runner-gptel-submitted-end (buffer)
  "Return the position after BUFFER's latest submitted workflow prompt."
  (when-let* ((marker (buffer-local-value 'gptel-runner-gptel--submitted-end buffer)))
    (marker-position marker)))

(defun gptel-runner-gptel-rendered-end (buffer)
  "Return the position after the latest rendered output in BUFFER."
  (when-let* ((marker (buffer-local-value 'gptel-runner-gptel--rendered-end buffer)))
    (marker-position marker)))

(defun gptel-runner-gptel-restore-submitted-end (buffer position &optional rendered)
  "Restore BUFFER's submitted prompt POSITION and optional RENDERED output end."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (when (and (integerp position) (<= (point-min) position (point-max)))
        (setq gptel-runner-gptel--submitted-end (copy-marker position)))
      (when (and (integerp rendered) (<= (point-min) rendered (point-max)))
        (setq gptel-runner-gptel--rendered-end (copy-marker rendered))))))

(defun gptel-runner-gptel--history-end ()
  "Return the end of the submitted conversation in this widened node chat."
  (save-excursion
    (goto-char (point-max))
    (let ((role (text-property-search-backward 'gptel)))
      (when role
        (goto-char (prop-match-end role))
        ;; Old Org snapshots have no output marker.  gptel marks a block's
        ;; payload but leaves its closing delimiter outside that region.
        (when (and (derived-mode-p 'org-mode)
                   (>= (point) (or gptel-runner-gptel--rendered-end (point-min)))
                   (looking-at "[ \t\n]*#\\+end_\\(tool\\|reasoning\\)[ \t]*\\(?:\n\\|\\'\\)"))
          (let ((end (match-end 0)))
            (when (org-in-block-p (list (match-string 1)))
              (goto-char end)))))
      (max (or gptel-runner-gptel--submitted-end (point-min))
           (or gptel-runner-gptel--rendered-end (point-min))
           (if role (point) (point-min))))))

(defun gptel-runner-gptel-skip-interrupted-feedback (buffer)
  "Exclude unfinished feedback in restored BUFFER from default acceptance.
Keep the transcript and any unsent draft intact for the next turn."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (setq gptel-runner-gptel--submitted-end
            (copy-marker (gptel-runner-gptel--history-end))))))

(defun gptel-runner-gptel--mark-submitted ()
  "Remember point as the end of this turn, separating a trailing draft."
  (setq gptel-runner-gptel--submitted-end (point-marker))
  ;; The request parser rounds point to a word end.  Separate a pending
  ;; draft so even a draft starting with a word never enters this request.
  (unless (eobp) (save-excursion (insert "\n"))))

(defun gptel-runner-gptel--insert-turn (text &optional kind)
  "Insert TEXT before any unsent draft and mark its end.
Track a generated KIND of `task' or `repair', never manual feedback."
  (save-restriction
    (widen)
    (goto-char (gptel-runner-gptel--history-end))
    (let ((prefix (gptel-prompt-prefix-string)))
      (unless (bobp)
        (if (looking-at (regexp-quote gptel-response-separator))
            (goto-char (match-end 0))
          (insert gptel-response-separator)))
      (if (looking-at (regexp-quote prefix))
          (goto-char (match-end 0))
        (insert prefix))
      (if-let* (((length> text 0))
                (bounds (pcase kind
                          ('task (or (get-text-property 0 'gptel-runner-context-length text)
                                     (and gptel-runner-gptel--workflow-turns 'plain)))
                          ('repair (get-text-property 0 'gptel-runner-repair-offsets text)))))
          (push (list (point-marker) text bounds) gptel-runner-gptel--workflow-turns)
        (setq gptel-runner-gptel--workflow-turns nil))
      (insert (substring-no-properties (or text "")))
      (gptel-runner-gptel--mark-submitted))))

(defun gptel-runner-gptel--node-chat-name (call)
  "Return a human-readable buffer name for CALL's node conversation."
  (let* ((workflow (gptel-runner-run-workflow (gptel-runner-call-run call)))
         (name (and workflow (gptel-runner-workflow-name workflow)))
         (id (gptel-runner-node-id (gptel-runner-call-node call))))
    (format "*gptel:%s%s*" (if name (format "%s/" name) "") id)))

(defun gptel-runner-gptel-release-chat-ownership ()
  "Release the current chat for independent gptel-agent session tracking."
  (setq-local gptel-agent-session-managed-externally nil)
  (when (eq (bound-and-true-p gptel-agent-session--excluded) 'gptel-runner)
    (kill-local-variable 'gptel-agent-session--excluded)))

(defun gptel-runner-gptel-detach-clone ()
  "Detach the current clone after the store has copied its local hooks.
Leave the source chat's request and markers intact."
  (gptel-runner-gptel-release-chat-ownership)
  (dolist (variable '(gptel-runner-gptel--submitted-end
                      gptel-runner-gptel--rendered-end
                      gptel-runner-gptel--manual-requests
                      gptel--fsm-last gptel-agent--child-chat-p))
    (when (local-variable-p variable)
      (set variable nil)))
  (remove-hook 'kill-buffer-hook #'gptel-runner-gptel--wake-chat-queue t))

(defun gptel-runner-gptel--discard-chat (buffer)
  "Discard incomplete BUFFER without prompting or saving an Agent session."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local gptel-agent-session-managed-externally t)
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buffer)))))

(defun gptel-runner-gptel--new-chat (name &optional text call directory)
  "Create a workflow-owned gptel chat with base NAME and initial TEXT.
Initialize gptel in DIRECTORY.  CALL supplies its own workspace and preset."
  (let* ((workspace (if call (gptel-runner-call-workspace call) directory))
         (buffer (let ((default-directory (or workspace default-directory)))
                   (generate-new-buffer name)))
         initialized)
    (unwind-protect
        (with-current-buffer buffer
          (setq-local gptel-agent-session-managed-externally t)
          ;; Older session catalogs honor this exclusion, including when
          ;; session mode discovers existing chats long after their creation.
          (unless (default-boundp 'gptel-agent-session-managed-externally)
            (setq-local gptel-agent-session--excluded 'gptel-runner))
          (gptel (buffer-name buffer) nil text)
          (when workspace (setq-local default-directory workspace))
          (when call
            (gptel-runner-gptel--inherit-subagent-preset call)
            (gptel-runner-gptel--apply-preset-locally
             (gptel-runner-agent-preset (gptel-runner-call-agent call))))
          (setq initialized buffer))
      (unless initialized (gptel-runner-gptel--discard-chat buffer)))))

(defconst gptel-runner-gptel--synthesis-prompt
  (concat "Provide the missing final answer now, using only the conversation and "
          "existing tool results. Do not call tools, repeat actions or claim "
          "unfinished work is complete. Explain any remaining gaps explicitly.")
  "One corrective turn when the provider returned no final answer.")

(defun gptel-runner-gptel--synthesis-source (call)
  "Return the empty turn being repaired by CALL, excluding format repairs."
  (when (and (gptel-runner-call-repair-p call) (not (gptel-runner-call-buffer call)))
    (let ((previous
           (cl-find-if (lambda (other)
                         (and (not (eq other call))
                              (eq (gptel-runner-call-node other) (gptel-runner-call-node call))))
                       (gptel-runner-run-calls (gptel-runner-call-run call)) :from-end t)))
      (and previous (gptel-runner--empty-output-error-p (gptel-runner-call-error previous))
           previous))))

(defun gptel-runner-gptel--prepare-synthesis (call info)
  "Recover the exact conversation for CALL's tool-free synthesis in INFO.
Use the last send even when tool results were hidden from the transcript.
A transport retry already includes the corrective prompt."
  (when-let* ((source (plist-get (gptel-runner-call-driver-data call) :synthesis-source))
              ((eq (car (plist-get info :history)) 'INIT))
              ((not (plist-get (gptel-runner-call-driver-data call) :feedback-active))))
    (let* ((original (gptel-fsm-info (gptel-runner-call-fsm source)))
           (backend (plist-get info :backend))
           (data (plist-get info :data))
           (old (plist-get original :data))
           (key (cl-find-if (lambda (k) (vectorp (plist-get old k)))
                            '(:input :messages :contents))))
      (unless (and key (vectorp (plist-get data key))
                   (equal backend (plist-get original :backend)))
        (error "Cannot recover the original provider conversation for synthesis"))
      (plist-put info :runner-synthesis t)
      (plist-put data key (copy-tree (plist-get old key) t))
      (gptel--inject-prompt
       backend data (gptel--parse-list backend (list gptel-runner-gptel--synthesis-prompt))))))

(defun gptel-runner-gptel--disable-tools (info)
  "Remove executable tools and provider-specific tool controls from INFO."
  (let ((data (plist-get info :data)))
    (dolist (key '(:tools :tool_choice :parallel_tool_calls :toolConfig :toolChoice
                   :tool_config :functions :function_call))
      (cl-remf data key))
    (plist-put info :tools nil)
    (plist-put info :data data)))

(defun gptel-runner-gptel--worker-buffer (call)
  "Prepare CALL's turn in its node's ordinary gptel chat."
  (or (and (plist-get (gptel-runner-call-driver-data call) :turn-started)
           (buffer-live-p (gptel-runner-call-buffer call))
           (gptel-runner-call-buffer call))
      (let* ((run (gptel-runner-call-run call))
             (node (gptel-runner-call-node call))
             (source (gptel-runner-gptel--synthesis-source call))
             (existing (or (and source (buffer-live-p (gptel-runner-call-buffer source))
                                (gptel-runner-call-buffer source))
                           (and (gptel-runner-run-workflow run)
                                (gptel-runner-node-buffer run node))))
             (buffer (or existing
                         (gptel-runner-gptel--new-chat
                          (gptel-runner-gptel--node-chat-name call) nil call))))
        (with-current-buffer buffer
          (when existing
            (setq-local default-directory (gptel-runner-call-workspace call)))
          (when source
            (setf (gptel-runner-call-driver-data call)
                  (plist-put (gptel-runner-call-driver-data call) :synthesis-source source)
                  (gptel-runner-call-prompt call) gptel-runner-gptel--synthesis-prompt))
          (gptel-runner-store-track-chat call buffer)
          (gptel-runner-gptel--insert-turn
           (gptel-runner-call-prompt call) (if (gptel-runner-call-repair-p call) 'repair 'task))
          (setf (gptel-runner-call-driver-data call)
                (plist-put (gptel-runner-call-driver-data call) :turn-started t)))
        buffer)))

(defun gptel-runner-gptel-restore-worker-buffer (call transcript)
  "Open legacy plain-text TRANSCRIPT as CALL's gptel chat."
  (gptel-runner-gptel--check-api)
  (gptel-runner-store-track-chat
   call (gptel-runner-gptel--new-chat
         (gptel-runner-gptel--node-chat-name call) transcript call)))

(defun gptel-runner-gptel-protected-request (buffer)
  "Return the protected workflow request owned by BUFFER, if any."
  (when-let* (((fboundp 'gptel-agent-policy-request-ceiling))
              (call (gptel-runner--buffer-call buffer))
              (fsm (gptel-runner-call-fsm call))
              ((gptel-agent-policy-request-ceiling fsm)))
    fsm))

(defconst gptel-runner-gptel--chat-settings
  '(gptel--preset gptel-model gptel-system-prompt gptel-stream gptel-use-tools
    gptel-temperature gptel-max-tokens gptel--num-messages-to-send
    gptel-include-reasoning gptel-cache gptel-use-curl gptel-confirm-tool-calls
    gptel-org-convert-response gptel-track-media gptel-context gptel-use-context
    gptel--request-params
    gptel-prompt-prefix-alist gptel-response-prefix-alist gptel-response-separator
    gptel-agent-use-project-instructions gptel-agent-instructions-context-paths)
  "Conversation settings that can be transported as data between hosts.")

(defun gptel-runner-gptel--chat-data (value &optional depth)
  "Copy portable VALUE without runtime objects or text properties.
DEPTH limits recursion in malformed data."
  (when (> (or depth 0) 100) (error "Chat data is too deeply nested"))
  (let ((next (1+ (or depth 0))))
    (cond
     ((stringp value) (substring-no-properties value))
     ((or (symbolp value) (numberp value)) value)
     ((and (consp value) (not (memq (car value) '(lambda closure))))
      (if (proper-list-p value)
          (mapcar (lambda (item) (gptel-runner-gptel--chat-data item next)) value)
        (cons (gptel-runner-gptel--chat-data (car value) next)
              (gptel-runner-gptel--chat-data (cdr value) next))))
     ((and (vectorp value) (not (recordp value)) (not (byte-code-function-p value)))
      (vconcat (mapcar (lambda (item) (gptel-runner-gptel--chat-data item next)) value)))
     (t (error "Unsupported value in saved chat")))))

(defun gptel-runner-gptel--context-range-p (range)
  "Whether RANGE is a portable pair of line numbers or buffer positions."
  (and (consp range) (integerp (car range)) (integerp (cdr range))
       (<= 1 (car range) (cdr range))))

(defun gptel-runner-gptel--file-context-p (source)
  "Whether SOURCE describes a gptel file attachment entirely as data."
  (or (stringp source)
      (and (consp source) (stringp (car source)) (plistp (cdr source))
           (cl-loop for (key value) on (cdr source) by #'cddr
                    always (pcase key
                             (:mime (string-or-null-p value))
                             ((or :bounds :lines)
                              (or (gptel-runner-gptel--context-range-p value)
                                  (and (proper-list-p value)
                                       (cl-every #'gptel-runner-gptel--context-range-p value)))))))))

(defun gptel-runner-gptel--setting-p (key value)
  "Whether VALUE is a supported data value for saved setting KEY."
  (pcase key
    ('gptel--preset (or (symbolp value) (stringp value)))
    ('gptel-model (symbolp value))
    ('gptel-system-prompt (or (string-or-null-p value)
                              (and (proper-list-p value) (cl-every #'string-or-null-p value))))
    ((or 'gptel-use-curl 'gptel-stream 'gptel-track-media 'gptel-org-convert-response
         'gptel-agent-use-project-instructions) (booleanp value))
    ('gptel-use-tools (memq value '(nil t force)))
    ('gptel-use-context (memq value '(nil system user t)))
    ('gptel-context (and (proper-list-p value)
                         (cl-every #'gptel-runner-gptel--file-context-p value)))
    ('gptel-confirm-tool-calls (memq value '(nil t auto)))
    ('gptel-include-reasoning (or (memq value '(t nil ignore)) (stringp value)))
    ('gptel-cache (or (booleanp value) (and (proper-list-p value) (cl-every #'symbolp value))))
    ('gptel-temperature (or (null value) (numberp value)))
    ((or 'gptel-max-tokens 'gptel--num-messages-to-send) (or (null value) (natnump value)))
    ('gptel--request-params (plistp value))
    ((or 'gptel-prompt-prefix-alist 'gptel-response-prefix-alist)
     (and (proper-list-p value)
          (cl-every (lambda (x) (and (consp x) (symbolp (car x)) (stringp (cdr x)))) value)))
    ('gptel-response-separator (stringp value))
    ('gptel-agent-instructions-context-paths (and (proper-list-p value) (cl-every #'stringp value)))
    ;; Earlier agent versions also recorded their unused optional features.
    ((or 'gptel-agent-tool-policy 'gptel-agent-policy--inherited 'gptel-agent--current-agent
         'gptel-agent--enabled-agents 'gptel-agent--enabled-skills 'gptel-agent--todos)
     (null value))))

(defun gptel-runner-gptel--copy-schema (schema)
  "Return a data-only copy of SCHEMA for a chat checkpoint."
  (unless (or (stringp schema) (plistp schema))
    (user-error "Invalid saved gptel schema"))
  (gptel-runner-gptel--chat-data schema))

(defun gptel-runner-gptel-record-schema (buffer record)
  "Add BUFFER's current schema to the checkpoint RECORD and return it."
  ;; Both native readers ignore extra record fields but reject unknown settings.
  (plist-put record :runner-schema
             (gptel-runner-gptel--copy-schema (buffer-local-value 'gptel--schema buffer))))

(defun gptel-runner-gptel--saved-schema (record)
  "Return (SCHEMA) for RECORD, or nil if the older record omitted it."
  (when-let* ((entry (plist-member record :runner-schema)))
    (list (gptel-runner-gptel--copy-schema (cadr entry)))))

(defun gptel-runner-gptel-agent-chat-from-record (record external)
  "Open an agent session RECORD with its saved schema and EXTERNAL ownership."
  (let* ((saved (gptel-runner-gptel--saved-schema record))
         (buffer (gptel-agent-session-buffer-from-record record external)))
    (when saved (with-current-buffer buffer (setq-local gptel--schema (car saved))))
    buffer))

(defun gptel-runner-gptel--portable-context-setting (key value)
  "Keep the portable part of context setting KEY's VALUE for this chat."
  (if (gptel-runner-gptel--setting-p key value) value
    ;; Automatic checkpoints can capture the same live overlays many times.
    (unless gptel-runner-gptel--warned-context
      (setq gptel-runner-gptel--warned-context t)
      (display-warning 'gptel-runner
                       (format "%s has nonportable gptel context. Reattach it after reopening."
                               (buffer-name))))
    ;; Omit the entire source if its selector cannot be restored.  A legacy
    ;; preset modifier such as (:eval FORM) is also not a list of sources.
    (when (and (eq key 'gptel-context) (proper-list-p value)
               (not (keywordp (car value))))
      (cl-remove-if-not #'gptel-runner-gptel--file-context-p value))))

(defun gptel-runner-gptel--chat-bounds ()
  "Capture role boundaries, including a tool block with a nil call ID."
  (let ((bounds (gptel--get-buffer-bounds)))
    (save-restriction
      (widen)
      (dolist (role bounds)
        (dolist (range (cdr role))
          ;; gptel's reader distinguishes (BEG END nil) from (BEG END).
          (when (and (null (cddr range)) (consp (get-char-property (car range) 'gptel)))
            (setcdr (cdr range) (list nil))))))
    bounds))

(defun gptel-runner-gptel--chat-tool-names ()
  "Return the current tool selection without retaining its functions."
  (mapcar (lambda (tool)
            (list (or (gptel-tool-category tool) "misc") (gptel-tool-name tool)))
          gptel-tools))

(defun gptel-runner-gptel-chat-state (extra-settings)
  "Return export state for the current chat, including EXTRA-SETTINGS.
The caller snapshots this data for comparison.  Do not scan the transcript
or invoke function-valued prompts on every worker heartbeat."
  (let* ((buffer (current-buffer))
         (fsm (gptel-runner-gptel-protected-request buffer)))
    (list (if gptel-backend (gptel-backend-name gptel-backend) gptel--backend-name)
          (gptel-runner-gptel--chat-tool-names)
          gptel--schema
          (gptel-runner-gptel-submitted-end buffer)
          (gptel-runner-gptel-rendered-end buffer)
          (and fsm (gptel-agent-policy-request-ceiling fsm))
          (cl-loop for key in (append gptel-runner-gptel--chat-settings extra-settings)
                   when (boundp key)
                   collect (let ((value (symbol-value key)))
                             (cons key (if (markerp value) (marker-position value) value)))))))

(defun gptel-runner-gptel--chat-metadata ()
  "Capture the current conversation's settings, view and role boundaries."
  (let ((settings
         (cl-loop for key in gptel-runner-gptel--chat-settings
                  for value = (and (boundp key) (symbol-value key))
                  ;; Executable paths are installation-specific.
                  when (and (boundp key) (not (and (eq key 'gptel-use-curl) (stringp value))))
                  collect (cons key
                                (cond
                                 ((memq key '(gptel-context gptel-use-context))
                                  (gptel-runner-gptel--portable-context-setting key value))
                                 ((and (eq key 'gptel-system-prompt) (functionp value))
                                  (let ((parts (gptel--parse-directive value 'raw)))
                                    (if (cdr parts) parts (car parts))))
                                 (t value))))))
    (gptel-runner-gptel--chat-data
     (list :version 1 :name (buffer-name)
           :mode (cond ((derived-mode-p 'org-mode) 'org-mode)
                       ((derived-mode-p 'markdown-mode) 'markdown-mode)
                       (t 'text-mode))
           :point (point) :narrow (and (buffer-narrowed-p) (cons (point-min) (point-max)))
           :directory default-directory :bounds (gptel-runner-gptel--chat-bounds)
           :backend (if gptel-backend (gptel-backend-name gptel-backend) gptel--backend-name)
           :tools (gptel-runner-gptel--chat-tool-names)
           :settings settings))))

(defun gptel-runner-gptel-chat-text (buffer)
  "Return BUFFER as a native gptel chat file, leaving its live text untouched."
  (with-current-buffer buffer
    (let* ((record (gptel-runner-gptel-record-schema buffer (gptel-runner-gptel--chat-metadata)))
           (mode (plist-get record :mode))
           (submitted (gptel-runner-gptel-submitted-end buffer))
           (rendered (gptel-runner-gptel-rendered-end buffer))
           (settings (plist-get record :settings))
           (fsm (gptel-runner-gptel-protected-request buffer))
           (ceiling
            (when (or fsm gptel-agent-tool-policy (bound-and-true-p gptel-agent-policy--inherited))
              (gptel-runner-gptel-require-policy)
              (cl-union (gptel-agent-policy-buffer-ceiling buffer)
                        (and fsm (gptel-agent-policy-request-ceiling fsm))
                        :test #'equal))))
      (save-restriction
        (widen)
        (with-temp-buffer
          (if (eq mode 'org-mode) (org-mode) (text-mode))
          (dolist (entry settings) (set (make-local-variable (car entry)) (cdr entry)))
          ;; Keep known local presets in the native representation.  Project
          ;; markers are discovered from disk by agent advice and never needed
          ;; to capture effective settings in the portable record.
          (setq-local gptel--known-presets (buffer-local-value 'gptel--known-presets buffer))
          (let ((spec (cdr (assoc gptel--preset gptel--known-presets))))
            (unless (and spec (not (plist-get spec :gptel-agent-project-preset))
                         (buffer-local-value 'gptel-backend buffer))
              (setq-local gptel--preset nil)))
          (setq-local gptel-tools (buffer-local-value 'gptel-tools buffer)
                      gptel-backend (or (buffer-local-value 'gptel-backend buffer)
                                        ;; The native writer needs a backend name even
                                        ;; before this host has configured the provider.
                                        (gptel--make-backend :name (or (plist-get record :backend) ""))))
          ;; Native files store only the first string of a directive.  Keep
          ;; the full example conversation in the portable record below.
          (when (consp gptel-system-prompt) (setq-local gptel-system-prompt (car gptel-system-prompt)))
          ;; Keep the generated Org property drawer separate from the user's
          ;; own text.  Its length can change when gptel writes role offsets.
          (when (eq mode 'org-mode) (insert "#\n"))
          (let ((body-start (point-marker))
                (print-length nil) (print-level nil) (print-escape-newlines t))
            (insert-buffer-substring buffer)
            (when (eq mode 'org-mode) (gptel--save-state))
            (goto-char (point-max))
            (let ((footer (point)))
              (insert "\n;; Local Variables:\n;; mode: "
                      (pcase mode ('org-mode "org") ('markdown-mode "markdown") (_ "text"))
                      "\n;; End:\n")
              (unless (eq mode 'org-mode)
                (save-restriction
                  (narrow-to-region footer (point-max))
                  (gptel--save-state))))
            ;; Native gptel saves a subset of settings, and Org inserts a
            ;; drawer before the conversation.  Runner restores the original
            ;; text coordinates and effective settings without applying presets.
            (goto-char (point-max))
            (search-backward ";; End:")
            ;; Earlier runner readers operate on the native body, which in
            ;; Org includes the generated drawer before the original text.
            (let ((offset (1- (marker-position body-start))))
              (dolist (entry (append
                              (list (cons 'gptel-runner-directory (plist-get record :directory)))
                              (cl-loop for key in '(gptel-confirm-tool-calls
                                                    gptel-agent-instructions-context-paths
                                                    gptel-agent-use-project-instructions)
                                       for value = (assq key settings) when value collect value)
                              (when ceiling (list (cons 'gptel-runner-tool-policy-ceiling ceiling)))
                              (when submitted (list (cons 'gptel-runner-submitted-end (+ submitted offset))))
                              (when rendered (list (cons 'gptel-runner-rendered-end (+ rendered offset))))))
                (insert ";; " (symbol-name (car entry)) ": " (prin1-to-string (cdr entry)) "\n")))
            (insert ";; gptel-runner-chat: "
                    (prin1-to-string
                     (append record (list :body-start (marker-position body-start)
                                          :submitted-end submitted :rendered-end rendered)))
                    "\n")
            (buffer-substring-no-properties (point-min) (point-max))))))))

(defun gptel-runner-gptel--lookup-chat-tool (path)
  "Look up saved tool PATH, loading the optional agent registry on demand.
Legacy names have no category, so prefer an existing registration.  For
qualified paths, never substitute a tool from a different category."
  (or (ignore-errors (gptel-get-tool path))
      (and (or (stringp path) (equal (car path) "gptel-agent"))
           (require 'gptel-agent nil t)
           (ignore-errors (gptel-get-tool path)))))

(defun gptel-runner-gptel--resolve-chat-tool (reference enabled)
  "Resolve saved REFERENCE in the local registry.
When ENABLED, require an explicitly selected supervision tool to be available."
  (let* ((supervised (and enabled (gptel-runner-gptel-supervised-tool-p reference)))
         (path (if (and supervised (stringp reference)) (list "gptel-agent" reference) reference))
         (tool (gptel-runner-gptel--lookup-chat-tool path)))
    (when (and supervised (not (gptel-tool-p tool)))
      (user-error "Install gptel-agent with the saved workflow tool %S" reference))
    (if (gptel-tool-p tool) tool
      (display-warning 'gptel-runner (format "Missing saved tool %S" reference))
      nil)))

(defun gptel-runner-gptel--tool-fences (start end)
  "Return the outer fence positions of the tool role from START to END."
  (save-excursion
    (goto-char start)
    (beginning-of-line)
    (when (and (= start (line-end-position))
               (looking-at "\\(`\\{3,\\}\\) ?tool\\_>"))
      (let ((open (point)) (fence (match-string-no-properties 1)))
        (goto-char end)
        (when (looking-at (concat "\n" fence "[ \t]*$"))
          (cons open (match-end 0)))))))

(defun gptel-runner-gptel--cycle-saved-tool ()
  "Toggle a saved tool block whose fences this gptel cannot parse."
  (interactive)
  (save-excursion
    (beginning-of-line)
    (let* ((closing (looking-at-p "`\\{3,\\}[ \t]*$"))
           (start (if closing
                      (and (not (bobp)) (previous-single-property-change (1- (point)) 'gptel))
                    (line-end-position)))
           (end (and start (next-single-property-change start 'gptel)))
           (role (and start (get-text-property start 'gptel))))
      (when (and start (or (not closing) (equal end (1- (point)))))
        (if-let* ((fold (cl-find-if (lambda (ov) (overlay-get ov 'gptel-runner-tool-fold))
                                    (overlays-at start))))
            (delete-overlay fold)
          ;; Recheck edited fences before hiding anything.  Legacy tool
          ;; results without a call ID can have a plain symbol as their role.
          (when-let* ((end)
                      ((eq (if (consp role) (car role) role) 'tool))
                      (fences (gptel-runner-gptel--tool-fences start end))
                      (fold (make-overlay start (cdr fences))))
            (overlay-put fold 'gptel-runner-tool-fold t)
            (overlay-put fold 'evaporate t)
            (overlay-put fold 'invisible t)
            (overlay-put fold 'before-string (propertize "..." 'face 'shadow))))))))

(defvar gptel-runner-gptel--saved-tool-map
  (define-keymap "TAB" #'gptel-runner-gptel--cycle-saved-tool
                 "<tab>" #'gptel-runner-gptel--cycle-saved-tool)
  "Fallback bindings for tool fences unsupported by the local gptel.")

(defun gptel-runner-gptel--fold-saved-tool (start close)
  "Fold a tool from START to CLOSE at the current header and return its map."
  (if (get-char-property start 'invisible)
      gptel--markdown-block-map
    ;; Never let gptel's fence search run into another turn.
    (save-restriction
      (narrow-to-region (point) (min (point-max) (1+ close)))
      (gptel-markdown-cycle-block))
    (let ((fold (cdr (get-char-property-and-overlay start 'invisible))))
      (if (and fold (= (overlay-end fold) close))
          gptel--markdown-block-map
        ;; gptel 0.9.9.6 only understands triple backticks, and an
        ;; embedded fence can also make it fold only part of a result.
        (when fold (delete-overlay fold))
        (gptel-runner-gptel--cycle-saved-tool)
        gptel-runner-gptel--saved-tool-map))))

(defun gptel-runner-gptel--restore-tool-folds ()
  "Restore native folds and fence keymaps around saved tool roles."
  (unless (derived-mode-p 'org-mode)
    (save-excursion
      (with-silent-modifications
        (dolist (range (alist-get 'tool (gptel--get-buffer-bounds)))
          (when-let* ((start (car range)) (end (cadr range))
                      (fences (gptel-runner-gptel--tool-fences start end)))
            (goto-char (car fences))
            (let ((map (gptel-runner-gptel--fold-saved-tool start (cdr fences))))
              (put-text-property (point) start 'keymap map)
              (put-text-property (1+ end) (cdr fences) 'keymap map))))))))

(defun gptel-runner-gptel--restore-chat (buffer external restore)
  "Run RESTORE in BUFFER before releasing it for Agent session tracking.
Keep EXTERNAL chats under caller ownership.  Discard incomplete imports
on any nonlocal exit, including a throw from a mode or session hook."
  (let (restored)
    (unwind-protect
        (with-current-buffer buffer
          (funcall restore)
          (unless external
            (gptel-runner-gptel-release-chat-ownership)
            (when (fboundp 'gptel-agent-session--track)
              (gptel-agent-session--track buffer)))
          (setq restored buffer))
      (unless restored (gptel-runner-gptel--discard-chat buffer)))))

(defun gptel-runner-gptel-chat-from-record (record &optional external submitted rendered
                                                   preset workspace)
  "Open an ordinary v1 chat RECORD as editable gptel text.
EXTERNAL assigns persistence to the caller.  SUBMITTED and RENDERED are
runner turn boundaries.  PRESET supplies settings missing in older records.
WORKSPACE is the owning node's directory and overrides the saved directory."
  (gptel-runner-gptel--check-api)
  (let* ((text (plist-get record :text))
         (end (and (stringp text) (1+ (length text))))
         (settings (gptel-runner-gptel--chat-data (plist-get record :settings)))
         (saved-schema (gptel-runner-gptel--saved-schema record))
         (bounds (gptel-runner-gptel--chat-data (plist-get record :bounds)))
         (mode (plist-get record :mode))
         (tools (plist-get record :tools))
         (directory (plist-get record :directory))
         (narrow (plist-get record :narrow))
         (position (plist-get record :point))
         (ceiling (plist-get record :policy-ceiling)))
    (cl-flet ((posp (x) (and (integerp x) (<= 1 x end))))
      (unless (and (equal (plist-get record :version) 1) end
                   (memq mode '(text-mode markdown-mode org-mode))
                   (stringp directory) (file-name-absolute-p directory)
                   (stringp (plist-get record :name))
                   (string-or-null-p (plist-get record :backend))
                   (posp position)
                   (or (null narrow) (and (consp narrow) (posp (car narrow))
                                          (posp (cdr narrow)) (<= (car narrow) (cdr narrow))))
                   (cl-every (lambda (x) (or (null x) (posp x)))
                             (list submitted rendered (plist-get record :sent-end)))
                   (proper-list-p tools)
                   (cl-every (lambda (ref)
                               (or (stringp ref) (and (equal (proper-list-p ref) 2)
                                                      (cl-every #'stringp ref)))) tools)
                   (proper-list-p settings)
                   (cl-every (lambda (entry) (and (consp entry)
                                                  (gptel-runner-gptel--setting-p
                                                   (car entry) (cdr entry)))) settings)
                   (proper-list-p bounds)
                   (cl-every (lambda (role)
                               (and (consp role) (symbolp (car role)) (proper-list-p (cdr role))
                                    (cl-every
                                     (lambda (range)
                                       (and (memq (proper-list-p range) '(2 3))
                                            (posp (car range)) (posp (cadr range))
                                            (<= (car range) (cadr range)))) (cdr role))))
                             bounds))
        (user-error "Invalid or unsupported ordinary gptel chat record")))
    (when ceiling (gptel-runner-gptel-require-policy))
    (let* ((gptel-default-mode (if (and (eq mode 'markdown-mode)
                                        (not (require 'markdown-mode nil t))) 'text-mode mode))
           (buffer (gptel-runner-gptel--new-chat
                    (plist-get record :name) (substring-no-properties text) nil
                    (file-name-as-directory (or workspace directory)))))
      (gptel-runner-gptel--restore-chat
       buffer external
       (lambda ()
         (when saved-schema (setq-local gptel--schema (car saved-schema)))
         (dolist (entry settings)
           (when (memq (car entry) gptel-runner-gptel--chat-settings)
             (set (make-local-variable (car entry)) (cdr entry))))
         (setq-local gptel--backend-name (plist-get record :backend)
                     gptel-backend (cdr (assoc gptel--backend-name gptel--known-backends))
                     gptel-tools (delq nil (mapcar (lambda (ref)
                                                     (gptel-runner-gptel--resolve-chat-tool
                                                      ref gptel-use-tools))
                                                   tools)))
         (when (and gptel--backend-name (not gptel-backend))
           (display-warning 'gptel-runner (format "Configure the saved backend %S before sending"
                                                  gptel--backend-name)))
         (when ceiling (gptel-agent-policy-inherit ceiling))
         (gptel--restore-props bounds)
         (gptel-runner-gptel--restore-tool-folds)
         (gptel-runner-gptel-restore-submitted-end
          buffer (or submitted (plist-get record :sent-end)) rendered)
         (gptel-runner-gptel--restore-preset-context preset settings)
         (gptel-runner-gptel-restore-preset-directive buffer preset settings)
         (when narrow (narrow-to-region (car narrow) (cdr narrow)))
         (goto-char position))))))

(defun gptel-runner-gptel-chat-from-text (text &optional external preset workspace)
  "Open native chat TEXT in an independent, editable gptel buffer.
When EXTERNAL is non-nil, the caller owns the restored chat's persistence.
PRESET supplies settings missing in older records.
WORKSPACE supplies the owning node's directory when reopening a node chat."
  (gptel-runner-gptel--check-api)
  (let (settings body)
    (with-temp-buffer
      (insert (substring-no-properties text))
      (goto-char (point-max))
      (unless (search-backward "\n;; Local Variables:\n" nil t)
        (user-error "Missing gptel chat settings"))
      (setq body (buffer-substring-no-properties (point-min) (point)))
      (narrow-to-region (point) (point-max))
      ;; Read the generated footer as data.  Never activate file/dir locals,
      ;; modes, or eval forms supplied by the transcript.
      ;; Emacs' file-locals scanner limits its search near the end of the
      ;; file.  A long tool conversation can have many kilobytes of bounds.
      (let ((read-circle nil))
        (while (re-search-forward "^;; \\([^ :\n]+\\):[ \t]*" nil t)
          (let ((key (intern-soft (match-string 1))))
            (when (memq key '(mode gptel-runner-chat gptel-runner-submitted-end gptel-runner-rendered-end
                              gptel-runner-directory gptel-runner-tool-policy-ceiling
                              gptel-agent-instructions-context-paths
                              gptel-agent-use-project-instructions
                              gptel-confirm-tool-calls gptel-model gptel-context gptel-use-context
                              gptel--preset gptel--backend-name gptel-system-prompt
                              gptel--tool-names gptel--bounds gptel-max-tokens
                              gptel--num-messages-to-send gptel-temperature))
              (push (cons key (read (current-buffer))) settings))))))
    (if-let* ((entry (assq 'gptel-runner-chat settings)))
        (let* ((record (cdr entry)) (start (plist-get record :body-start)))
          (unless (and (integerp start) (<= 1 start (1+ (length body))))
            (user-error "Invalid saved gptel conversation start"))
          (gptel-runner-gptel-chat-from-record
           (append (list :text (substring body (1- start))
                         :policy-ceiling (alist-get 'gptel-runner-tool-policy-ceiling settings))
                   record)
           external
           (plist-get record :submitted-end) (plist-get record :rendered-end) preset workspace))
      (gptel-runner-gptel--legacy-chat-from-text settings body external preset workspace))))

(defun gptel-runner-gptel--legacy-chat-from-text (settings body external &optional preset workspace)
  "Open a legacy chat with SETTINGS and BODY.
Use EXTERNAL ownership, PRESET and the node WORKSPACE."
  (let* ((gptel-default-mode
          (pcase (alist-get 'mode settings)
            ('org 'org-mode)
            ('markdown (if (fboundp 'markdown-mode) 'markdown-mode 'text-mode))
            (_ 'text-mode)))
         (target (or workspace (alist-get 'gptel-runner-directory settings)))
         (directory (and (stringp target) (file-name-absolute-p target)
                         (file-name-as-directory target)))
         tool-names
         ;; Keep even independent imports externally owned while restoring:
         ;; mode hooks and failed-import cleanup must not autosave partial
         ;; settings or a transcript whose tool policy was rejected.
         (buffer (gptel-runner-gptel--new-chat "*gptel-runner chat*" body nil directory)))
    (gptel-runner-gptel--restore-chat
     buffer external
     (lambda ()
       (dolist (entry settings)
         (when (pcase (car entry)
                 ((or 'gptel-model 'gptel--preset) (symbolp (cdr entry)))
                 ((or 'gptel--backend-name 'gptel-system-prompt) (stringp (cdr entry)))
                 ('gptel--tool-names (and (proper-list-p (cdr entry))
                                          (cl-every #'stringp (cdr entry))))
                 ('gptel-agent-instructions-context-paths
                  (and (proper-list-p (cdr entry)) (cl-every #'stringp (cdr entry))))
                 ('gptel-agent-use-project-instructions (booleanp (cdr entry)))
                 ('gptel--bounds (proper-list-p (cdr entry)))
                 ((or 'gptel-max-tokens 'gptel--num-messages-to-send) (natnump (cdr entry)))
                 ('gptel-temperature (numberp (cdr entry))))
           (set (make-local-variable (car entry)) (cdr entry))))
       ;; Native gptel skips missing names.  Give it the chance to find
       ;; optional tools before it applies the saved selection.
       (setq tool-names (if (derived-mode-p 'org-mode)
                            (split-string (or (org-entry-get (point-min) "GPTEL_TOOLS") ""))
                          gptel--tool-names))
       (mapc #'gptel-runner-gptel--lookup-chat-tool tool-names)
       ;; The native restorer checks for a visited file.  This chat
       ;; stays independent of the snapshot after restoration.
       (let ((buffer-file-name "gptel chat")) (gptel--restore-state))
       (gptel-runner-gptel--restore-tool-folds)
       ;; The native reader already applied any saved named preset.
       ;; An inline workflow preset has no name in this format.
       (when (and (consp preset) (not gptel--preset))
         (gptel-runner-gptel--restore-preset-context preset settings))
       (dolist (key '(gptel-context gptel-use-context))
         (when-let* ((entry (assq key settings)))
           (unless (gptel-runner-gptel--setting-p key (cdr entry))
             (user-error "Invalid saved %s" key))
           (set (make-local-variable key) (gptel-runner-gptel--chat-data (cdr entry)))))
       (when gptel-use-tools
         ;; Native gptel skips missing tools.  An enabled delegated tool
         ;; still needs its original implementation when a chat reopens.
         (dolist (ref tool-names)
           (when (gptel-runner-gptel-supervised-tool-p ref)
             (let ((tool (gptel-runner-gptel--resolve-chat-tool ref t)))
               (setq-local gptel-tools (cons tool (cl-remove ref gptel-tools
                                                           :key #'gptel-tool-name
                                                           :test #'equal)))))))
       (when directory (setq-local default-directory directory))
       (when-let* ((ceiling (alist-get 'gptel-runner-tool-policy-ceiling settings)))
         (gptel-runner-gptel-require-policy)
         (gptel-agent-policy-inherit ceiling))
       (when-let* ((entry (assq 'gptel-confirm-tool-calls settings))
                   ((memq (cdr entry) '(auto t nil))))
         (setq-local gptel-confirm-tool-calls (cdr entry)))
       (gptel-runner-gptel-restore-submitted-end
        buffer (alist-get 'gptel-runner-submitted-end settings)
        (alist-get 'gptel-runner-rendered-end settings))
       (goto-char (point-max))))))

(defun gptel-runner-gptel-save-chat (source file)
  "Atomically save a native gptel chat from SOURCE to FILE.
SOURCE is a live buffer or text returned by `gptel-runner-gptel-chat-text'."
  (let ((temporary (make-temp-file
                    (expand-file-name ".chat-" (file-name-directory
                                                (expand-file-name file)))))
        (coding-system-for-write 'utf-8-unix))
    (unwind-protect
        (progn
          (write-region (if (stringp source) source (gptel-runner-gptel-chat-text source))
                        nil temporary nil 'silent)
          (rename-file temporary file t)
          file)
      (when (file-exists-p temporary) (delete-file temporary)))))

(defun gptel-runner-gptel-open-chat (file)
  "Open native gptel chat FILE in an independent editable buffer."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents file))
    (gptel-runner-gptel-chat-from-text (buffer-string))))

(defun gptel-runner-gptel--registered-setting (preset keys &optional parents)
  "Return (VALUE) for PRESET's last setting matching KEYS, following its PARENTS.
Use only the host registry, without activating hooks or computed settings."
  (unless (member preset parents)
    ;; gptel-agent can advise gptel-get-preset to read definitions from
    ;; the workspace.  A checkpoint must not select code through such files.
    (let ((spec (if (consp preset) preset
                  (alist-get preset gptel--known-presets nil nil #'equal)))
          setting)
      (cl-loop for (key value) on spec by #'cddr
               when (memq key keys)
               do (setq setting (list value)))
      (or setting
          ;; gptel applies parents in order, then the preset itself.
          (cl-loop for parent in (reverse (ensure-list (plist-get spec :parents)))
                   thereis (gptel-runner-gptel--registered-setting
                            parent keys (cons preset parents)))))))

(defun gptel-runner-gptel--restore-preset-context (preset settings)
  "Recover context omitted from legacy SETTINGS using the node's local PRESET."
  (let ((name (alist-get 'gptel--preset settings)))
    ;; gptel records a named preset, but leaves no name for an inline plist.
    (when (if name (equal name preset) (consp preset))
      (pcase-dolist (`(,key . ,keys) '((gptel-context :context) (gptel-use-context :use-context)))
        (when-let* (((not (assq key settings)))
                    (setting (gptel-runner-gptel--registered-setting preset keys)))
          (set (make-local-variable key)
               (gptel-runner-gptel--chat-data
                (gptel-runner-gptel--portable-context-setting key (car setting)))))))))

(defun gptel-runner-gptel-restore-preset-directive (buffer preset settings)
  "Recover an omitted legacy directive in BUFFER from the node's local PRESET.
SETTINGS is the imported chat's alist.  Explicit values, including nil,
take precedence.  Install only a locally configured directive function."
  (with-current-buffer buffer
    (when-let* ((preset) ((symbolp preset))
                ((eq preset (alist-get 'gptel--preset settings)))
                ((not (assq 'gptel-system-prompt settings)))
                (value (car (gptel-runner-gptel--registered-setting
                             preset '(:system :system-prompt :system-message))))
                (directive (if (and (symbolp value) (not (functionp value)))
                               (alist-get value gptel-directives)
                             value))
                ((functionp directive)))
      (setq-local gptel-system-prompt directive))))

(defun gptel-runner-gptel--apply-preset-locally (preset)
  "Apply symbol or plist PRESET in the current worker buffer.
The symbol path is intentionally isolated here because gptel's buffer-local
preset setter is private and has changed across releases."
  (cond
   ((null preset) nil)
   ((or (listp preset) (symbolp preset))
    (unless (fboundp 'gptel--apply-preset)
      (gptel-runner-gptel--compatibility-error 'gptel--apply-preset))
    (gptel--apply-preset
     preset (lambda (symbol value)
              (when (and (eq symbol 'gptel-agent-tool-policy) value)
                (gptel-runner-gptel-require-policy))
              (set (make-local-variable symbol) value))))
   (t (gptel-runner-gptel--compatibility-error 'preset-shape))))

(defconst gptel-runner-gptel--transient-curl-exits
  '(5 6 7 16 18 28 52 55 56 92 95 96)
  "Curl DNS, connection, timeout, partial transfer and stream failures.")

(defun gptel-runner-gptel--response-kind (backend key)
  "Identify the wire protocol of BACKEND with history KEY.
Some OpenAI subtypes select the Responses API on a per-model basis."
  (cond ((eq key :input) 'responses)
        ((eq key :contents) 'gemini)
        ((and (fboundp 'gptel-openai-p) (gptel-openai-p backend)) 'chat)
        ((and (fboundp 'gptel-anthropic-p) (gptel-anthropic-p backend)) 'anthropic)
        ((and (fboundp 'gptel-ollama-p) (gptel-ollama-p backend)) 'ollama)))

(defun gptel-runner-gptel--check-proposal (reply item)
  "Check the original function ITEM in REPLY before argument decoding.
An invalid JSON string and a valid empty object both become nil in gptel."
  (let ((name (plist-get item :name))
        (args (plist-get item :arguments)))
    (unless (and (stringp name) (not (string-blank-p name))
                 (stringp args) (hash-table-p (ignore-errors (json-parse-string args))))
      (plist-put reply :invalid "Incomplete tool name or JSON arguments"))))

(defun gptel-runner-gptel--output-item (reply item)
  "Inspect a Responses API output ITEM in REPLY."
  (when (member (plist-get item :status) '("in_progress" "incomplete" "failed"))
    (plist-put reply :invalid "Incomplete Responses output item"))
  (pcase (plist-get item :type)
    ("function_call"
     (gptel-runner-gptel--check-proposal reply item)
     (plist-put reply :proposals (cons item (plist-get reply :proposals))))
    ("message"
     (let ((phase (or (plist-get item :phase) (plist-get reply :phase))))
       ;; Phase can first appear on item.done, after its text deltas.
       (plist-put reply :deltas nil)
       (if (equal phase "commentary")
           (plist-put reply :filter t)
         (seq-doseq (part (plist-get item :content))
           (pcase (plist-get part :type)
             ("refusal" (plist-put reply :error "Provider refused the request"))
             ("output_text"
              (if (stringp (plist-get part :text))
                  (plist-put reply :final (cons (plist-get part :text) (plist-get reply :final)))
                (plist-put reply :invalid "Incomplete response text"))))))
       (plist-put reply :phase nil)))
    ;; gptel can render these as text.  They are never a final answer.
    ((or "web_search_call" "file_search_call" "code_interpreter_call")
     (plist-put reply :filter t))))

(defun gptel-runner-gptel--responses-status (reply data &optional event)
  "Record the Responses API outcome of DATA and optional EVENT in REPLY."
  (let ((status (plist-get data :status))
        (failure (plist-get data :error))
        (output (plist-get data :output)))
    (cond
     ((or (equal status "incomplete") (equal event "response.incomplete"))
      (plist-put reply :error
                 (format "Incomplete response (%s)"
                         (or (map-nested-elt data '(:incomplete_details :reason)) "incomplete"))))
     ((or (and failure (not (eq failure :null)))
          (equal status "failed") (equal event "response.failed"))
      (plist-put reply :error (if (or (stringp failure) (consp failure)) failure
                                "Provider reported response.failed")))
     ((and status (not (equal status "completed")))
      (plist-put reply :error (format "Incomplete response (%s)" status))))
    ;; A terminal snapshot is authoritative for message phases.  Some
    ;; transports send only output_item.done, others include both copies.
    (when (vectorp output)
      (plist-put reply :final nil)
      (plist-put reply :proposals nil)
      (plist-put reply :deltas nil)
      (when (plist-get reply :stream) (plist-put reply :filter t))
      (seq-doseq (item output) (gptel-runner-gptel--output-item reply item)))))

(defun gptel-runner-gptel--inspect-response (body reply)
  "Record provider details from BODY that gptel drops while parsing REPLY.
Gemini uses the same parser for individual streamed chunks."
  (cond
   ((eq body 'json-read-error)
    (plist-put reply :invalid "Interrupted or malformed JSON response"))
   ((and (plist-get body :error) (not (eq (plist-get body :error) :null)))
    (plist-put reply :error (plist-get body :error)))
   ((eq (plist-get reply :kind) 'responses)
    (gptel-runner-gptel--responses-status reply body))
   ((eq (plist-get reply :kind) 'anthropic)
    (seq-doseq (block (plist-get body :content))
      (when (and (equal (plist-get block :type) "tool_use")
                 (not (and (plist-member block :input) (listp (plist-get block :input)))))
        (plist-put reply :invalid "Incomplete tool input"))))
   ((eq (plist-get reply :kind) 'gemini)
    (when-let* ((blocked (map-nested-elt body '(:promptFeedback :blockReason))))
      (plist-put reply :error (format "Provider blocked the request (%s)" blocked))))
   ((eq (plist-get reply :kind) 'chat)
    (let ((message (map-nested-elt body '(:choices 0 :message))))
      (unless (and-let* ((stop (map-nested-elt body '(:choices 0 :finish_reason))))
                (and (stringp stop) (not (string-blank-p stop))))
        (plist-put reply :invalid "Chat response ended without a finish reason"))
      (when (equal (plist-get message :phase) "commentary")
        (plist-put reply :filter t))
      (when-let* ((refusal (plist-get message :refusal))
                  ((stringp refusal)) ((not (string-blank-p refusal))))
        (plist-put reply :error refusal))))))

(defun gptel-runner-gptel--parse-response (parse backend body info &rest args)
  "Protect PARSE of a runner BACKEND response BODY, INFO and ARGS.
A failed request may contain null output where a successful response
would contain an array.  Return control to the terminal validation gate."
  (if-let* ((reply (plist-get info :runner-reply)) ((plist-get reply :kind)))
      (condition-case nil
          (progn
            (gptel-runner-gptel--inspect-response body reply)
            (unless (or (plist-get reply :error) (plist-get reply :invalid))
              (apply parse backend body info args)))
        (error
         (plist-put reply :invalid "Malformed or interrupted provider response")
         nil))
    (apply parse backend body info args)))

(defun gptel-runner-gptel--stream-event (reply event data)
  "Keep completion evidence in REPLY for one streamed EVENT with DATA."
  (cond
   ((or (equal event "error")
        (and (plist-get data :error) (not (eq (plist-get data :error) :null))))
    (plist-put reply :error (or (plist-get data :error) data)))
   ((eq (plist-get reply :kind) 'chat)
    (let* ((choice (map-nested-elt data '(:choices 0)))
           (delta (plist-get choice :delta))
           (stop (plist-get choice :finish_reason)))
      (when (and (stringp stop) (not (string-blank-p stop)))
        (plist-put reply :stop stop))
      (when-let* ((refusal (plist-get delta :refusal))
                  ((stringp refusal)) ((not (string-blank-p refusal))))
        (plist-put reply :error "Provider refused the request"))
      (when-let* ((phase (plist-get delta :phase))
                  ((member phase '("commentary" "final_answer"))))
        (plist-put reply :phase phase)
        (plist-put reply :filter t))
      (when (and (equal (plist-get reply :phase) "final_answer")
                 (stringp (plist-get delta :content)))
        (plist-put reply :final (cons (plist-get delta :content) (plist-get reply :final))))
      (when-let* ((calls (plist-get delta :tool_calls)) ((vectorp calls)))
        (seq-doseq (call calls)
          ;; LiteLLM can use the string "null" on continuation chunks.
          (if-let* ((name (map-nested-elt call '(:function :name)))
                    ((stringp name)) ((not (equal name "null"))))
              (progn
                (plist-put reply :index (plist-get call :index))
                (plist-put reply :calls (1+ (or (plist-get reply :calls) 0))))
            ;; The native parser appends fragments to the most recent call.
            ;; Never dispatch a batch if a fragment belongs elsewhere.
            (when (or (not (plist-get reply :calls))
                      (and (plist-get call :index) (plist-get reply :index)
                           (not (equal (plist-get call :index) (plist-get reply :index)))))
              (plist-put reply :invalid "Unmatched tool argument fragment")))))))
   ((eq (plist-get reply :kind) 'responses)
    (pcase event
      ("response.output_item.added"
       (let ((item (plist-get data :item)))
         (when (equal (plist-get item :type) "function_call")
           (plist-put reply :started (cons (plist-get item :call_id) (plist-get reply :started))))
         (plist-put reply :phase (plist-get item :phase))
         (when (equal (plist-get item :phase) "commentary")
           (plist-put reply :filter t))))
      ("response.output_text.delta"
       (when (and (plist-get reply :filter)
                  (not (equal (plist-get reply :phase) "commentary"))
                  (stringp (plist-get data :delta)))
         (plist-put reply :deltas (cons (plist-get data :delta) (plist-get reply :deltas)))))
      ((or "response.refusal.delta" "response.refusal.done")
       (plist-put reply :error "Provider refused the request"))
      ((or "response.web_search_call.completed" "response.code_interpreter_call.completed")
       (plist-put reply :filter t))
      ("response.output_item.done"
       (gptel-runner-gptel--output-item reply (plist-get data :item)))
      ((or "response.completed" "response.failed" "response.incomplete")
       (gptel-runner-gptel--responses-status reply (or (plist-get data :response) data) event))))
   ((eq (plist-get reply :kind) 'anthropic)
    (pcase event
      ("content_block_start"
       (when (plist-get reply :tool-block)
         (plist-put reply :invalid "Unfinished tool block"))
       (when (equal (map-nested-elt data '(:content_block :type)) "tool_use")
         ;; gptel can silently drop a malformed proposal from a batch.
         (plist-put reply :tool-block (plist-get data :content_block))
         (plist-put reply :calls (1+ (or (plist-get reply :calls) 0)))))
      ("content_block_delta"
       (when-let* (((plist-get reply :tool-block))
                   (part (map-nested-elt data '(:delta :partial_json))))
         (plist-put reply :fragments (cons part (plist-get reply :fragments)))))
      ("content_block_stop"
       (when-let* ((block (plist-get reply :tool-block)))
         (let ((json (apply #'concat (nreverse (plist-get reply :fragments)))))
           (gptel-runner-gptel--check-proposal
            reply (list :name (plist-get block :name)
                        :arguments (if (string-empty-p json) "{}" json))))
         (plist-put reply :fragments nil)
         (plist-put reply :tool-block nil)))
      ("message_stop" (plist-put reply :done t))))
   ((eq (plist-get reply :kind) 'ollama)
    (when (eq (plist-get data :done) t)
      (plist-put reply :done t)
      (plist-put reply :stop (plist-get data :done_reason))))))

(defvar-local gptel-runner-gptel--stream-offset nil
  "First unread event line in this transport buffer.")

(defun gptel-runner-gptel--inspect-stream (_backend info)
  "Read complete provider event lines ahead of gptel's parser for INFO.
Use a separate cursor as gptel can rewind and parse the same chunk again."
  (when-let* ((reply (plist-get info :runner-reply))
              (kind (plist-get reply :kind))
              ((memq kind '(chat responses anthropic ollama))))
    (plist-put reply :stream t)
    (save-match-data
      (save-excursion
        (goto-char (or gptel-runner-gptel--stream-offset (point-min)))
        (let ((case-fold-search nil))
          (while (search-forward "\n" nil t)
            (let ((end (point)))
              (goto-char (or gptel-runner-gptel--stream-offset (point-min)))
              (cond
               ((looking-at "event: *\\([^\r\n]+\\)")
                (plist-put reply :event (match-string-no-properties 1)))
               ((looking-at "data: *\\[DONE\\][ \t]*\r?$")
                (plist-put reply :done t))
               ((if (eq kind 'ollama) (looking-at "{") (looking-at "data: *"))
                (let* ((event (plist-get reply :event))
                       (start (if (eq kind 'ollama) (point) (match-end 0)))
                       (line (buffer-substring-no-properties start (1- end))))
                  (plist-put reply :event nil)
                  (condition-case nil
                      (let ((data (json-parse-string line :object-type 'plist)))
                        (gptel-runner-gptel--stream-event
                         reply (or event (plist-get data :type)) data))
                    (error (plist-put reply :invalid "Interrupted or malformed stream event"))))))
              (setq gptel-runner-gptel--stream-offset end)
              (goto-char end))))))))

(defun gptel-runner-gptel--before-stream-cleanup (process &rest _)
  "Record a failed PROCESS before gptel decides whether to execute tools."
  (when-let* ((fsm (car (alist-get process gptel--request-alist)))
              (info (gptel-fsm-info fsm))
              ((plist-get info :runner-request-managed))
              (exit (process-exit-status process)))
    ;; A clean EOF before any headers otherwise leaves the FSM in TYPE.
    (when (and (zerop exit) (eq (gptel-fsm-state fsm) 'WAIT))
      (plist-put info :runner-incomplete-response t)
      (gptel--fsm-transition fsm))
    (when (and (eq (gptel-fsm-state fsm) 'TYPE) (not (zerop exit)))
      ;; Some versions advance from TYPE before reporting a curl error.
      (when (and (plist-get info :error)
                 (not (gptel-runner-gptel--transient-provider-error-p (plist-get info :error))))
        (plist-put info :runner-provider-error (plist-get info :error)))
      (plist-put info :runner-curl-exit-code exit)
      (plist-put info :status "Curl failure")
      (plist-put info :error (format "Curl failed with exit code %d" exit)))))

(defun gptel-runner-gptel--curl-exit (info)
  "Return the curl exit code reported by the transport in INFO."
  (or (plist-get info :runner-curl-exit-code)
      ;; Non-streaming and pre-header errors have only a diagnostic string.
      (let ((error-text (plist-get info :error)))
        (and (equal (plist-get info :status) "Curl failure")
             (stringp error-text)
             (string-match "\\`Curl failed with exit code \\([0-9]+\\)\\b" error-text)
             (string-to-number (match-string 1 error-text))))))

(defun gptel-runner-gptel--retry-after-seconds (value)
  "Return the delay specified by Retry-After VALUE, or nil if malformed."
  (when (stringp value) (setq value (string-trim value)))
  (cond
   ((numberp value) (and (<= 0 value) (< value 1.0e+INF) value))
   ((not (stringp value)) nil)
   ((string-match-p "\\`[0-9]+\\'" value) (string-to-number value))
   ;; Avoid interpreting arbitrary text or partially numeric strings as dates.
   ((string-match-p "\\`[A-Za-z]+,? .+ [0-9]+:[0-9]+:[0-9]+ " value)
    (ignore-errors
      (max 0 (- (float-time (date-to-time value)) (float-time)))))))

(defun gptel-runner-gptel--retry-after-header ()
  "Read Retry-After from the final HTTP header block in this buffer."
  (goto-char (point-min))
  (let ((case-fold-search t))
    ;; Curl can include proxy, informational and redirect responses.  Only
    ;; skip complete preliminary blocks directly followed by a status line.
    (while (and (looking-at-p
                 "HTTP/[0-9.]+ +\\(?:[13][0-9][0-9]\\|200 Connection established\\)")
                (re-search-forward "\r?\n\r?\n" nil t)
                (looking-at-p "HTTP/")))
    (when-let* (((looking-at-p "HTTP/[0-9.]+ +[0-9][0-9][0-9]"))
                (end (save-excursion (re-search-forward "\r?\n\r?\n" nil t)))
                ((re-search-forward "^Retry-After:[ \t]*\\([^\r\n]+\\)" end t)))
      (gptel-runner-gptel--retry-after-seconds (match-string-no-properties 1)))))

(defun gptel-runner-gptel--transport-retry-after (fsm)
  "Read Retry-After from FSM's registered curl or URL response headers.
Both transports still own their response buffers when entering ERRS."
  (when-let* ((entry (cl-find fsm gptel--request-alist :key #'cadr))
              (handle (car entry))
              (buffer (if (processp handle) (process-buffer handle) handle))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (save-match-data
        (save-excursion
          (save-restriction
            (widen)
            (gptel-runner-gptel--retry-after-header)))))))

(defun gptel-runner-gptel--status-metadata (info &optional fsm)
  "Extract stable retry metadata from gptel callback INFO and its FSM."
  (let* ((raw (plist-get info :http-status))
         ;; URL can return a diagnostic instead of a status if no headers
         ;; arrived.  Treat this and curl's 000 as a missing response.
         (code (if (stringp raw) (string-to-number raw) raw))
         (status (and (integerp code) (<= 100 code 999) code))
         (exit (gptel-runner-gptel--curl-exit info))
         (provider-error (plist-get info :runner-provider-error))
         (transient (memq exit gptel-runner-gptel--transient-curl-exits))
         (retry-after (or (plist-get info :retry-after)
                          (plist-get info :retry_after))))
    (list :http-status status
          :network-timeout (plist-get info :runner-network-timeout)
          :curl-exit-code exit
          :stream-stalled (plist-get info :runner-stream-stalled)
          :retry-after (or (and fsm (gptel-runner-gptel--transport-retry-after fsm))
                           (gptel-runner-gptel--retry-after-seconds retry-after))
          ;; HTTP rejections still follow the configured status list.
          :retryable (and (not provider-error)
                          (or (null status) (<= 200 status 299))
                          (or transient (plist-get info :runner-stream-stalled)
                              (plist-get info :runner-network-timeout)
                              (plist-get info :runner-incomplete-response))
                          t)
          :permanent (or (plist-get info :runner-setup-error)
                         (and provider-error status (<= 200 status 299) t)
                         (and exit (not transient)))
          :stop-reason (plist-get info :stop-reason)
          :status (plist-get info :status)
          :error (or provider-error (plist-get info :error)))))

(defun gptel-runner-gptel-steerable-p (call)
  "Whether CALL is currently able to receive a steering message."
  (and (gptel-runner-call-p call)
       (memq (gptel-runner-call-state call) gptel-runner--interruptible-agent-states)
       (gptel-runner-gptel-driver-p
        (gptel-runner-run-driver (gptel-runner-call-run call)))
       (buffer-live-p (gptel-runner-call-buffer call))
       (let ((fsm (gptel-runner-call-fsm call)))
         (and fsm (eq call (plist-get (gptel-fsm-info fsm) :context))
              (not (plist-get (gptel-fsm-info fsm) :runner-retired))
              (not (plist-get (gptel-fsm-info fsm) :runner-finishing))
              (not (memq (gptel-fsm-state fsm) '(DONE ABRT)))
              (or (not (eq (gptel-fsm-state fsm) 'ERRS))
                  (eq (gptel-runner-call-state call) 'retry-wait))))))

(defun gptel-runner-gptel--steering-entry (call text)
  "Make an editable instruction for the current generation of CALL from TEXT."
  (unless (and (stringp text) (not (string-blank-p text)))
    (user-error "Steering message cannot be empty"))
  (list :id (gptel-runner--id "steer")
        :generation (gptel-runner-call-generation call)
        :run-generation (gptel-runner-run-generation (gptel-runner-call-run call))
        :text (substring-no-properties text)))

(defun gptel-runner-gptel--current-steering-p (call entry)
  "Whether ENTRY is a user instruction for CALL's current generation."
  (and (consp entry)
       (equal (plist-get entry :generation) (gptel-runner-call-generation call))
       (equal (plist-get entry :run-generation)
              (gptel-runner-run-generation (gptel-runner-call-run call)))))

(defun gptel-runner-steer (call text)
  "Queue TEXT for active agent CALL's next model request.
Finish any pending tools and approvals first.  A reply or handoff that
arrives while TEXT is pending stays provisional until the agent responds
to the new instructions.  This does not start a parallel request."
  (unless (gptel-runner-gptel-steerable-p call)
    (user-error "Select a running gptel agent to steer"))
  (let* ((info (gptel-fsm-info (gptel-runner-call-fsm call)))
         (entry (gptel-runner-gptel--steering-entry call text)))
    ;; Tool rejection and in-buffer steering own :steering-message.
    (plist-put info :runner-steering
               (append (plist-get info :runner-steering) (list entry)))
    (gptel-runner--emit (gptel-runner-call-run call) 'steering-queued
                        (gptel-runner-call-node call) call (plist-get entry :text))
    call))

(defun gptel-runner-steering-pending (call)
  "Return CALL's queued user instructions as (ID . TEXT) pairs in order.
IDs expire on edit, cancellation, delivery or retirement of the request."
  (when (gptel-runner-gptel-steerable-p call)
    (cl-loop for entry in (plist-get (gptel-fsm-info (gptel-runner-call-fsm call))
                                     :runner-steering)
             when (gptel-runner-gptel--current-steering-p call entry)
             collect (cons (copy-sequence (plist-get entry :id))
                           (copy-sequence (plist-get entry :text))))))

(defun gptel-runner-steering-edit (call id text)
  "Replace CALL's pending instruction ID with TEXT, or cancel it for nil.
Return CALL.  Reject stale edits, including edits to an earlier replacement."
  (unless (assoc id (gptel-runner-steering-pending call))
    (user-error "Instruction already sent, changed or no longer pending"))
  (let* ((info (gptel-fsm-info (gptel-runner-call-fsm call)))
         (queue (plist-get info :runner-steering))
         (replacement (and text (gptel-runner-gptel--steering-entry call text))))
    (plist-put info :runner-steering
               (cl-loop for entry in queue
                        if (and (consp entry) (equal (plist-get entry :id) id))
                        append (and replacement (list replacement))
                        else collect entry))
    (gptel-runner--emit (gptel-runner-call-run call)
                        (if text 'steering-edited 'steering-cancelled)
                        (gptel-runner-call-node call) call
                        (list :id id :text (plist-get replacement :text)))
    call))

(defun gptel-runner-gptel--steering-p (info)
  "Return pending runner steering in request INFO."
  ;; Internal synthesis prompts are plain strings and are never editable.
  (cl-loop for entry in (plist-get info :runner-steering)
           if (stringp entry) collect entry
           else if (gptel-runner-gptel--current-steering-p (plist-get info :context) entry)
           collect (plist-get entry :text)))

(defun gptel-runner-gptel--deliver-steering (call info)
  "Deliver CALL's queued instructions to request INFO at the send boundary."
  (when-let* ((messages (gptel-runner-gptel--steering-p info)))
    (with-current-buffer (gptel-runner-call-buffer call)
      (let* ((backend (plist-get info :backend))
             (data (plist-get info :data))
             (text (string-join messages "\n\n"))
             (history (or (plist-get data :messages) (plist-get data :contents)
                          (plist-get data :input)))
             (last (and (length> history 0) (elt history (1- (length history)))))
             ;; Some backends already retained the plain reply.  Tool
             ;; exchanges have their own provider-specific result handling.
             (answer (and (eq (car (plist-get info :history)) 'TYPE)
                          (not (member (plist-get last :role) '("assistant" "model")))
                          (gptel-runner-call-response-parts call)
                          (string-join (reverse (gptel-runner-call-response-parts call)) ""))))
        (gptel--inject-prompt
         backend data
         (gptel--parse-list backend
                            (append (when answer (list (cons 'response answer)))
                                    (list (cons 'prompt text)))))
        (plist-put info :runner-steering nil)
        (when (eq (plist-get info :reasoning-block) 'in)
          (funcall (plist-get info :callback) '(reasoning . t) info))
        (funcall (plist-get info :callback) (concat "\n" text "\n") info 'raw)))))

(defun gptel-runner-gptel--message-text (message)
  "Return the text of a single plain text MESSAGE, or nil for other shapes."
  (when (and (plistp message)
             (not (and (plist-get message :content) (plist-get message :parts))))
    (let ((content (or (plist-get message :content) (plist-get message :parts))))
      (cond
       ((stringp content) content)
       ((and (vectorp content) (= (length content) 1))
        (let ((part (aref content 0)))
          (when (and (plistp part)
                     (or (member (plist-get part :type) '("text" "input_text" "output_text"))
                         (and (eq (car part) :text) (null (cddr part))))
                     (stringp (plist-get part :text)))
            (plist-get part :text))))))))

(defun gptel-runner-gptel--message-with-text (message text)
  "Return a copy of MESSAGE with its single plain text field replaced by TEXT.
Only use after checking `gptel-runner-gptel--message-text'."
  (let* ((copy (copy-tree message t))
         (key (if (plist-get copy :content) :content :parts))
         (content (plist-get copy key)))
    (if (stringp content)
        (plist-put copy key text)
      (plist-put (aref content 0) :text text))
    copy))

(defun gptel-runner-gptel--tool-results-p (message)
  "Whether user MESSAGE consists entirely of provider tool results."
  ;; Anthropic, Bedrock and Gemini encode tool results with role user.
  (let ((parts (or (plist-get message :content) (plist-get message :parts))))
    (and (vectorp parts) (length> parts 0)
         (cl-every (lambda (part)
                     (and (plistp part)
                          (or (equal (plist-get part :type) "tool_result")
                              (plist-get part :toolResult)
                              (plist-get part :functionResponse))))
                   parts))))

(defun gptel-runner-gptel--previous-user-turn ()
  "Move backward over native responses and tools to the previous user text.
Return its trimmed text, or nil at the start of the chat."
  (let (text)
    (while (and (not text) (not (bobp)))
      (let ((end (point)))
        (goto-char (previous-single-property-change (point) 'gptel nil (point-min)))
        (unless (get-char-property (point) 'gptel)
          (setq text (gptel--trim-prefixes
                      (buffer-substring-no-properties (point) end))))))
    text))

(defun gptel-runner-gptel--matching-bounds (turn text)
  "Match TURN against outgoing TEXT and the previous user text in this chat.
Return its bounds only if all three agree at the original marker."
  (let ((position (car turn))
        (prompt (cadr turn))
        (bounds (nth 2 turn))
        (end (point)))
    (and text (equal text (if (consp bounds) prompt (string-trim-right prompt)))
         (equal text (gptel-runner-gptel--previous-user-turn))
         (eq (marker-buffer position) (current-buffer))
         (<= (point) position (- end (length text)))
         bounds)))

(defun gptel-runner-gptel--previous-output (history index)
  "Return the answer immediately before user turn INDEX in HISTORY.
Recognize plain responses and paired OpenAI Chat or Responses handoffs.
Unknown, missing or malformed messages leave the full repair intact."
  (let* ((prior (and (> index 0) (aref history (1- index))))
         (proposal (and (> index 1) (aref history (- index 2))))
         (calls (plist-get proposal :tool_calls)))
    (if (member (plist-get prior :role) '("assistant" "model"))
        (gptel-runner-gptel--message-text prior)
      (when-let* ((tool
                   (cond
                    ((and (equal (plist-get prior :type) "function_call_output")
                          (equal (plist-get proposal :type) "function_call")
                          (stringp (plist-get proposal :call_id))
                          (equal (plist-get proposal :call_id) (plist-get prior :call_id)))
                     proposal)
                    ((and (equal (plist-get prior :role) "tool")
                          (equal (plist-get proposal :role) "assistant")
                          (vectorp calls) (length= calls 1)
                          (stringp (plist-get prior :tool_call_id))
                          (equal (plist-get prior :tool_call_id) (plist-get (aref calls 0) :id)))
                     (plist-get (aref calls 0) :function))))
                  ((equal (plist-get tool :name) "RunnerHandoff"))
                  (arguments (plist-get tool :arguments))
                  ((stringp arguments)))
        (ignore-errors
          (plist-get (json-parse-string arguments :object-type 'plist) :message))))))

(defun gptel-runner-gptel--deduplicate-history (history)
  "Return HISTORY with verified context and repair duplicates omitted.
Match whole user turns backward from the submitted prompt.  Stop at any
unknown, edited or transformed turn.  Recheck each repair as well as each
context prefix, since gptel rebuilds history from the complete transcript."
  (let ((turns gptel-runner-gptel--workflow-turns) newer prefix result)
    (cl-flet ((replace-text (index text)
                ;; A backend or prompt transform can share messages.  Copy
                ;; only the vector and the entries that actually change.
                (unless result (setq result (copy-sequence history)))
                (aset result index
                      (gptel-runner-gptel--message-with-text (aref history index) text))))
      (when (and (or (cdr turns) (consp (nth 2 (car turns))))
                 (markerp gptel-runner-gptel--submitted-end)
                 (eq (marker-buffer gptel-runner-gptel--submitted-end) (current-buffer))
                 (fboundp 'gptel--trim-prefixes))
        (save-excursion
          (save-restriction
            (widen)
            (goto-char gptel-runner-gptel--submitted-end)
            (cl-loop
             for i downfrom (1- (length history)) to 0
             for message = (aref history i) while turns
             when (and (consp message) (equal (plist-get message :role) "user")
                       (not (gptel-runner-gptel--tool-results-p message)))
             do (let* ((text (gptel-runner-gptel--message-text message))
                       (bounds (gptel-runner-gptel--matching-bounds (pop turns) text)))
                  (cond
                   ((eq bounds 'plain) (setq newer nil prefix nil))
                   ((and (natnump bounds) (< bounds (length text)))
                    (let ((context (substring text 0 bounds)))
                      (when (equal context prefix)
                        (replace-text newer
                                      (substring (gptel-runner-gptel--message-text
                                                  (aref history newer)) bounds)))
                      (setq newer i prefix context)))
                   ((and (consp bounds) (natnump (car bounds)) (natnump (cdr bounds))
                         (<= (car bounds) (cdr bounds) (length text))
                         (equal (gptel-runner-gptel--previous-output history i)
                                (substring text (cdr bounds))))
                    (replace-text i (substring text 0 (car bounds))))
                   (t (cl-return)))))))))
    (or result history)))

(defun gptel-runner-gptel--checkpoint-send (fsm)
  "Keep the outgoing history for FSM after per-send prompt transforms.
Provider parsers can append tool proposals before completion is validated."
  (let ((info (gptel-fsm-info fsm)))
    (when (plist-get info :runner-request-managed)
      ;; Prompt transforms or presets can add tools, even to a repair.
      (when (plist-get info :runner-synthesis) (gptel-runner-gptel--disable-tools info))
      (let* ((data (plist-get info :data))
             (key (cl-find-if (lambda (k) (vectorp (plist-get data k)))
                              '(:input :messages :contents)))
             (history (plist-get data key)))
        (when (and key (eq (car (plist-get info :history)) 'INIT)
                   (not (plist-get info :runner-synthesis))
                   (buffer-live-p (plist-get info :buffer)))
          (with-current-buffer (plist-get info :buffer)
            (setq history (gptel-runner-gptel--deduplicate-history history))
            (plist-put data key history)))
        (plist-put info :runner-reply
                   (list :kind (gptel-runner-gptel--response-kind (plist-get info :backend) key)))
        ;; Responses and chat-completions append by replacing the vector.
        ;; Gemini can also extend the last model message in place.
        (plist-put info :runner-sent-history
                   (and key (cons key (if (eq key :contents)
                                          (copy-tree history t)
                                        history))))))))

(defun gptel-runner-gptel--rollback-stream (info)
  "Discard uncommitted parts of the interrupted response in INFO.
Do this before rearming the supervisor so it can add pending reports
to the restored input on the next WAIT."
  (when-let* ((sent (plist-get info :runner-sent-history)))
    (plist-put (plist-get info :data) (car sent) (cdr sent)))
  (when-let* ((start (plist-get info :runner-output-start))
              (buffer (marker-buffer start))
              (end (plist-get info :tracking-marker))
              ((eq buffer (marker-buffer end))))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        ;; A user can edit the chat or type a draft during a slow stream.
        ;; Only undo the exact text rendered by this attempt.
        (when (and (<= start end)
                   (equal (buffer-substring-no-properties start end)
                          (mapconcat #'identity
                                     (reverse (plist-get info :runner-output-chunks)) "")))
          (let ((inhibit-read-only t)) (delete-region start end))
          (unless (plist-get info :runner-had-tracking-marker)
            (plist-put info :tracking-marker nil))))))
  (dolist (key '(:runner-output-start :runner-output-chunks :runner-open-reasoning
                 :reasoning-marker :reasoning-block :reasoning-chunks :reasoning
                 :partial_reasoning :signature :partial_json :partial_text
                 :tool-use :status :retry-after :retry_after))
    (when (plist-get info key) (plist-put info key nil))))

(defun gptel-runner-gptel--prepare-request (fsm)
  "Prepare FSM's next request, returning nil if prompt preparation fails."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context)))
    ;; Curl initializes the Org converter only for the first send.  Its
    ;; pending Markdown and open code fences belong to the failed stream.
    (when-let* (((eq (car (plist-get info :history)) 'ERRS))
                ((plist-get info :stream)) ((plist-get info :transformer))
                (position (plist-get info :position))
                (buffer (marker-buffer position))
                ((with-current-buffer buffer (derived-mode-p 'org-mode)))
                ((fboundp 'gptel--stream-convert-markdown->org)))
      (plist-put info :transformer (gptel--stream-convert-markdown->org position)))
    (dolist (key '(:runner-curl-exit-code :runner-provider-error :runner-stream-stalled
                   :runner-network-timeout
                   :runner-incomplete-response :runner-output-start :runner-output-chunks
                   :runner-sent-history :runner-result-calls :partial_json :retry-after :retry_after))
      (when (plist-get info key) (plist-put info key nil)))
    (when (or (not (gptel-runner-call-p call))
              (condition-case err
                  (progn
                    (gptel-runner-gptel--prepare-synthesis call info)
                    (gptel-runner-gptel--deliver-steering call info)
                    t)
                (error
                 ;; A backend may reject this prompt shape.  No provider
                 ;; request was made.  Finish instead of stranding WAIT.
                 (cl-decf (gptel-runner-budget-requests
                           (gptel-runner-run-budget (gptel-runner-call-run call))))
                 (plist-put info :runner-setup-error t)
                 (plist-put info :error
                            (format "Could not prepare agent request: %s" (error-message-string err)))
                 (gptel--fsm-transition fsm 'ERRS)
                 nil)))
      ;; Only the final response can transfer control or produce output.
      (when (gptel-runner-call-p call)
        (setf (gptel-runner-call-response-parts call) nil)
        ;; A successful tool or steering round starts another request.
        ;; Its retries still share the run's overall provider-send budget.
        (unless (eq (car (plist-get info :history)) 'ERRS)
          (setf (gptel-runner-call-request-attempt call) 1))
        (plist-put info :runner-request-managed t))
      (plist-put info :runner-transfer nil)
      (plist-put info :stop-reason nil)
      t)))

(defun gptel-runner-gptel--communication-tool (fsm name argument description status)
  "Make FSM's private tool NAME with ARGUMENT, DESCRIPTION and result STATUS."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context))
         (generation (gptel-runner-call-generation call)))
    ;; These closures must never enter gptel's global tool registry.
    (gptel--make-tool
     :name name :category "gptel-runner" :description description :include t
     :args (list (list :name argument :type 'string :description description))
     :function
     (lambda (text)
       (cond
        ((not (and (gptel-runner-gptel--tool-live-p call fsm generation nil)
                   (eq (current-buffer) (gptel-runner-call-buffer call))
                   (eq gptel-runner--call call)))
         "This tool belongs to a different workflow turn.")
        ((not (and (length= (plist-get info :tool-use) 1)
                   (equal name (plist-get (car (plist-get info :tool-use)) :name))))
         "Send this communication as the only tool call in a response.")
        ((not (and (stringp text) (not (string-blank-p text))))
         "Supply a nonempty message.")
        (t
         (plist-put info :runner-transfer (cons status (substring-no-properties text)))
         "Accepted by the workflow."))))))

(defun gptel-runner-gptel--routing-tool-p (tool)
  "Return non-nil when TOOL has a reserved workflow communication name."
  (member (gptel-tool-name tool) '("RunnerHandoff" "RunnerAskPrevious")))

(defun gptel-runner-gptel--install-communication (fsm)
  "Add private pipeline tools and their instructions to FSM's prompt buffer."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context))
         (handoff (gptel-runner-gptel--communication-tool
                   fsm "RunnerHandoff" "message"
                   "Deliver your complete final answer to the workflow." 'success))
         (previous (gptel-runner-previous-agent (gptel-runner-call-run call)
                                                (gptel-runner-call-node call)))
         (directive (gptel--parse-directive gptel-system-prompt 'raw))
         (schema (unless (gptel-runner-call-discussion-owner call)
                   (or (gptel-runner-agent-schema (gptel-runner-call-agent call))
                       gptel--schema)))
         (instructions
          (concat "You are a node in an Emacs workflow. Use your tools and the "
                  "conversation to finish your task. To deliver your final result, "
                  "call RunnerHandoff with the full answer in message. "
                  "If tools are disabled, give the full answer as text for human review. "
                  "Plain conversation leaves this node open for feedback. "
                  "Send each workflow communication as its own tool call."
                  (when previous
                    " To consult the previous agent, call RunnerAskPrevious with your question.")
                  (when schema
                    (concat " Encode the handoff message as JSON with this shape: "
                            (if (stringp schema) schema (json-encode schema)))))))
    ;; Only this turn's private completion closure can deliver its result.
    (when (fboundp 'gptel-agent-policy-request-trust-tool)
      (gptel-agent-policy-request-trust-tool fsm handoff))
    (setq-local gptel-tools
                (append
                 (list handoff)
                 (when previous
                   (list (gptel-runner-gptel--communication-tool
                          fsm "RunnerAskPrevious" "question"
                          "Ask the preceding agent for information needed to finish your task."
                          'follow-up)))
                 (when gptel-use-tools
                   (cl-remove-if #'gptel-runner-gptel--routing-tool-p gptel-tools))))
    (setq-local gptel-use-tools (or gptel-use-tools t)
                gptel--schema nil
                gptel-system-prompt
                (cons (string-join (delq nil (list (car directive) instructions)) "\n\n")
                      (cdr directive)))))

(defun gptel-runner-gptel--admit-agent-request (fsm)
  "Check the agent capabilities required by FSM's final prompt.
Reject an unsupported workflow request through its terminal handler, including
when an asynchronous transform added a policy or a delegated tool."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context))
         (workflow (gptel-runner-call-p call))
         (source (plist-get info :buffer))
         (prompt (plist-get info :data)))
    (or (not (or workflow (gptel-runner--buffer-call source)))
        (condition-case err
            (with-current-buffer prompt
              (gptel-runner-gptel--check-request-policy fsm source)
              (gptel-runner-gptel--check-request-policy fsm prompt)
              (when (and workflow gptel-use-tools)
                (dolist (tool gptel-tools)
                  (when (gptel-runner-gptel-supervised-tool-p tool)
                    (unless (plist-get (gptel-runner-call-driver-data call) :agent-supervision)
                      (user-error "Update gptel-agent with runner supervision support for %s"
                                  (gptel-tool-name tool)))
                    (when (and gptel-runner-headless
                               (equal (gptel-tool-name tool) "AskUserQuestion")
                               (not (and (fboundp 'gptel-agent-supervision-answer-questions)
                                         (fboundp 'gptel-agent-supervision-question-live-p))))
                      (user-error "Update gptel-agent with headless question supervision")))))
              t)
          (error
           (plist-put info :runner-setup-error t)
           (plist-put info :error (error-message-string err))
           ;; Native send terminal handlers expect serialized request data.
           (plist-put info :data nil)
           (unwind-protect (gptel--fsm-transition fsm 'ERRS)
             (when (buffer-live-p prompt) (kill-buffer prompt)))
           (unless workflow (signal (car err) (cdr err)))
           nil)))))

(defun gptel-runner-gptel--before-realize-query (fsm)
  "Apply the workflow's tool policy to FSM after all prompt transforms."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context))
         (source (plist-get info :buffer)))
    ;; Presets can replace the transform that normally registers the request
    ;; with gptel-agent.  Attach the finalized root request in either case.
    (when-let* (((gptel-runner-call-p call))
                ((eq fsm (gptel-runner-call-fsm call)))
                ((eq (gptel-runner-call-state call) 'running))
                (run (gptel-runner-call-run call))
                ((or (gptel-runner-auto-approve-tools-p run)
                     (plist-get (gptel-runner-run-options run) :allow-unconfirmed-tools)))
                (scope (gptel-runner-gptel--start-supervision call)))
      (when (and (plist-get (gptel-runner-run-options run) :allow-unconfirmed-tools)
                 (fboundp 'gptel-agent-supervision-allow-outside-reads))
        (gptel-agent-supervision-allow-outside-reads scope fsm))
      (when (gptel-runner-auto-approve-tools-p run)
        (gptel-runner-gptel--configure-auto-approval call)))
    (cond
     ((and (gptel-runner-call-p call)
           (eq fsm (plist-get (gptel-runner-call-driver-data call) :discussion-fsm)))
      ;; An @preset may replace the transform hook.  Its async transforms
      ;; can also change tools; this is the final request construction point.
      (with-current-buffer (plist-get info :data)
        (unless (plist-get (gptel-runner-call-driver-data call) :synthesis-source)
          (gptel-runner-gptel--install-communication fsm))))
     ((and (buffer-live-p source)
           (with-current-buffer source (bound-and-true-p gptel-agent-session-managed-externally)))
      (with-current-buffer (plist-get info :data)
        ;; A descendant may copy the parent's final request configuration.
        (setq-local gptel-tools
                    (cl-remove-if (lambda (tool)
                                    (equal "gptel-runner" (gptel-tool-category tool)))
                                  gptel-tools)))))))

(defun gptel-runner-gptel--transferred-p (info)
  "Whether INFO contains an executed, accepted communication for this turn."
  (let ((tool (car (plist-get info :tool-use))))
    (and (plist-get info :runner-transfer)
         (not (plist-get info :error))
         (not (plist-get tool :error))
         (not (plist-get info :steering-message))
         (not (gptel-runner-gptel--steering-p info))
         (equal (plist-get tool :result) "Accepted by the workflow."))))

(defun gptel-runner-gptel--provider-failure (reply stop)
  "Return an explicit rejection or incomplete finish from REPLY and STOP."
  (or (plist-get reply :error)
      (when (and (stringp stop)
                 (or (member (downcase stop)
                             '("length" "max_tokens" "max_output_tokens" "content_filter"
                               "content_filtered" "model_context_window_exceeded"
                               "refusal" "pause_turn" "guardrail_intervened"
                               "failed" "incomplete" "cancelled" "error"))
                     (and (eq (plist-get reply :kind) 'gemini) (not (equal stop "STOP")))))
        (format "Incomplete model response (%s)" stop))))

(defun gptel-runner-gptel--transient-provider-error-p (failure)
  "Whether FAILURE reports a temporary provider problem despite HTTP 200."
  (let ((code (and (consp failure) (or (plist-get failure :code) (plist-get failure :type))))
        (case-fold-search t)
        (message (if (consp failure) (plist-get failure :message) failure)))
    (if (and code (not (eq code :null)) (not (equal code "error")))
        (member code '("server_error" "internal_server_error" "overloaded_error"
                       "rate_limit_error" "rate_limit_exceeded" "timeout" "temporarily_unavailable"))
      (and (stringp message)
           (string-match-p "\\b\\(overloaded\\|server error\\|temporarily unavailable\\)\\b"
                           message)))))

(defun gptel-runner-gptel--arguments-equal-p (left right)
  "Compare decoded tool arguments LEFT and RIGHT, ignoring JSON field order.
Compare array elements in order.  Never match the same field twice."
  (or (equal left right)
      (and (vectorp left) (vectorp right) (= (length left) (length right))
           (cl-every #'gptel-runner-gptel--arguments-equal-p left right))
      (and (consp left) (consp right) (= (length left) (length right))
           (cl-loop for (key value . rest) on left by #'cddr
                    for entry = (plist-member right key)
                    always (and entry (not (plist-member rest key))
                                (gptel-runner-gptel--arguments-equal-p
                                 value (cadr entry)))))))

(defun gptel-runner-gptel--proposals-match-p (proposals tools)
  "Check Responses PROPOSALS against the native TOOLS before dispatch.
A terminal snapshot may disagree with the individual streamed items."
  (when (= (length proposals) (length tools))
    (let ((unmatched (make-hash-table :test #'equal)))
      (dolist (tool tools)
        (puthash (plist-get tool :id) tool unmatched))
      (cl-every
       (lambda (item)
         (when-let* ((id (plist-get item :call_id))
                     (tool (gethash id unmatched)))
           ;; A repeated ID cannot stand in for a missing tool.
           (remhash id unmatched)
           (and (equal (plist-get item :name) (plist-get tool :name))
                (gptel-runner-gptel--arguments-equal-p
                 (json-parse-string (plist-get item :arguments)
                                    :object-type 'plist :null-object nil
                                    :false-object :json-false)
                 (plist-get tool :args)))))
       proposals))))

(defun gptel-runner-gptel--interruption (info reply stop tools)
  "Check INFO and REPLY for interrupted output, including STOP and TOOLS."
  (let ((kind (plist-get reply :kind))
        (stream (plist-get reply :stream))
        (ids (mapcar (lambda (tool) (plist-get tool :id)) tools)))
    (when (and tools (eq kind 'chat))
      ;; The Chat parser retains the raw arguments in the appended history,
      ;; including on [DONE], where :partial_json is no longer reliable.
      (let* ((messages (map-nested-elt info '(:data :messages)))
             (last (and (length> messages 0) (elt messages (1- (length messages)))))
             (calls (plist-get last :tool_calls)))
        (when (vectorp calls)
          (seq-doseq (call calls)
            (gptel-runner-gptel--check-proposal reply (plist-get call :function))))))
    (cond
     ((plist-get reply :invalid))
     ((and (memq kind '(chat responses anthropic))
           (or (cl-some (lambda (id) (or (not (stringp id)) (string-blank-p id))) ids)
               (/= (length ids) (length (delete-dups (copy-sequence ids))))))
      "Missing or duplicate tool call identifier")
     ((and (eq kind 'responses)
           (or (plist-get info :partial_json)
               (cl-set-difference (plist-get reply :started) ids :test #'equal)
               (not (gptel-runner-gptel--proposals-match-p
                     (plist-get reply :proposals) tools))))
      "Incomplete or inconsistent Responses tool arguments")
     ((and (eq kind 'responses) (not (equal stop "completed")))
      "Responses request ended without a completion event")
     ((and stream (memq kind '(chat anthropic ollama)) (not (plist-get reply :done)))
      (format "Connection interrupted before %s"
              (pcase kind ('chat "[DONE]") ('anthropic "message_stop") (_ "done"))))
     ((and (or (memq kind '(anthropic gemini)) (and stream (eq kind 'chat)))
           (not (stringp stop)))
      "Provider response ended without a finish reason")
     ((and tools
           (or (and (eq kind 'chat) (not (member stop '("tool_calls" "function_call"))))
               (and (eq kind 'anthropic) (not (equal stop "tool_use")))))
      "Tool proposal did not finish with a tool stop reason")
     ((or (and (plist-get reply :calls) (/= (plist-get reply :calls) (length tools)))
          (plist-get reply :tool-block)
          (and (eq kind 'anthropic) (plist-get info :partial_json))
          (and (eq kind 'chat) (plist-get info :partial_json) (not tools))
          (and (member stop '("tool_calls" "tool_use" "function_call")) (null tools)))
      "Incomplete tool response: missing or unfinished tool calls"))))

(defun gptel-runner-gptel--incomplete-response-p (info)
  "Validate INFO when leaving TYPE, before any tool or answer is accepted."
  (gptel-runner-gptel--stop-watchdog info)
  (let* ((reply (plist-get info :runner-reply))
         (call (plist-get info :context))
         (tools (plist-get info :tool-use))
         (stop (or (plist-get reply :stop) (plist-get info :stop-reason)))
         (failure (or (and tools (plist-get info :runner-synthesis)
                           "A tool was proposed during tool-free synthesis")
                      (gptel-runner-gptel--provider-failure reply stop))))
    (when (plist-get reply :stop) (plist-put info :stop-reason stop))
    ;; Keep commentary in the transcript.  Publish only the final message,
    ;; even when gptel concatenated both phases in one callback.
    (when (plist-get reply :filter)
      (setf (gptel-runner-call-response-parts call)
            (append (plist-get reply :deltas) (plist-get reply :final))))
    (cond
     (failure
      (if (gptel-runner-gptel--transient-provider-error-p failure)
          (plist-put info :runner-incomplete-response t)
        (plist-put info :runner-provider-error failure))
      (plist-put info :error failure))
     ((plist-get info :error) nil)
     (t
      (when-let* ((reason (gptel-runner-gptel--interruption info reply stop tools)))
        (plist-put info :runner-incomplete-response t)
        (plist-put info :error reason))))))

(defun gptel-runner-gptel--review-synthesis-p (info)
  "Correct an empty review turn in INFO once, keeping the review gate open.
Ordinary turns use the scheduler's budgeted output repair call.  Review
feedback has its own terminal handler and no scheduler continuation."
  (let ((call (plist-get info :context)))
    (when (and (gptel-runner-call-p call)
               (plist-get (gptel-runner-call-driver-data call) :feedback-active)
               (not (plist-get info :runner-synthesis))
               (cl-every #'string-blank-p (gptel-runner-call-response-parts call)))
      (plist-put info :runner-synthesis t)
      (plist-put info :runner-steering (list gptel-runner-gptel--synthesis-prompt)))))

(defun gptel-runner-gptel--at-response-marker (info function &rest args)
  "Call FUNCTION with ARGS, making INFO's node chat marker accessible."
  (if-let* ((position (plist-get info :position))
            ((markerp position))
            (chat (marker-buffer position))
            ((with-current-buffer chat (buffer-narrowed-p)))
            ((gptel-runner--buffer-call chat)))
      (let ((caller (current-buffer)))
        (with-current-buffer chat
          (save-restriction
            (widen)
            (with-current-buffer caller (apply function args)))))
    (apply function args)))

(defun gptel-runner-gptel--render-at-marker (render response info &optional raw)
  "Call native RENDER with RESPONSE, INFO and RAW at the chat marker."
  (gptel-runner-gptel--at-response-marker info render response info raw))

(defun gptel-runner-gptel--handle-at-marker (handler fsm)
  "Run the native pre- or post-insert HANDLER at FSM's chat marker."
  (gptel-runner-gptel--at-response-marker (gptel-fsm-info fsm) handler fsm))

(defun gptel-runner-gptel--note-rendered-end (info)
  "Remember the native output marker from request INFO in its source chat."
  (when-let* ((marker (or (plist-get info :tracking-marker) (plist-get info :position)))
              ((markerp marker))
              (buffer (marker-buffer marker))
              ((eq buffer (plist-get info :buffer))))
    (with-current-buffer buffer
      (when (or (null gptel-runner-gptel--rendered-end)
                (>= marker gptel-runner-gptel--rendered-end))
        (setq gptel-runner-gptel--rendered-end marker)))))

(defun gptel-runner-gptel--insert-response (response info &optional raw)
  "Render RESPONSE using the transport described by INFO, honoring RAW."
  (prog1 (funcall (if (plist-get info :stream)
                      #'gptel-curl--stream-insert-response
                    #'gptel--insert-response)
                  response info raw)
    ;; The native renderer advances this marker through raw text and block
    ;; delimiters too.  Typing a draft at the marker leaves it in place.
    (when (and (eq (car-safe response) 'reasoning) (plist-get info :reasoning-marker))
      (plist-put info :runner-open-reasoning (stringp (cdr response))))
    (gptel-runner-gptel--note-rendered-end info)))

(defun gptel-runner-gptel--render-part (response info &optional raw)
  "Render RESPONSE in INFO, tracking uncommitted response text except RAW.
Use the rendered text because a mode can transform the incoming chunks."
  (if (or raw (not (plist-get info :runner-request-managed)))
      (gptel-runner-gptel--insert-response response info raw)
    (let* ((tracking (plist-get info :tracking-marker))
           (start (copy-marker (or tracking (plist-get info :position)))))
      (gptel-runner-gptel--insert-response response info)
      (when-let* ((end (plist-get info :tracking-marker))
                  (buffer (marker-buffer start))
                  ((eq buffer (marker-buffer end)))
                  ((< start end)))
        (unless (plist-get info :runner-output-start)
          (plist-put info :runner-output-start start)
          (plist-put info :runner-had-tracking-marker (and tracking t)))
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (plist-put info :runner-output-chunks
                       (cons (buffer-substring-no-properties start end)
                             (plist-get info :runner-output-chunks)))))))))

(defun gptel-runner-gptel--process-tool-result (original fsm tool item result)
  "Record the identity of FSM's ITEM when ORIGINAL accepts its TOOL RESULT.
The native display callback omits IDs.  Save calls in the same order as
the results, even for identical arguments and out-of-order completions."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context)))
    (if (not (gptel-runner-call-p call))
        (funcall original fsm tool item result)
      ;; A retained callback must not count towards a later batch.
      (when (and (gptel-runner-gptel--request-live-p call fsm)
                 (memq (gptel-fsm-state fsm) '(TPRE TOOL))
                 (memq item (plist-get info :tool-use))
                 (not (plist-get item :result)))
        (plist-put info :runner-result-calls (cons item (plist-get info :runner-result-calls)))
        ;; gptel's unknown-tool error already lists the available tools.
        ;; Give hooks and rendering a descriptor without registering a tool.
        (funcall original fsm
                 (or tool (gptel--make-tool :name (or (plist-get item :name) "Unknown tool")
                                            :include t))
                 item result)))))

(defun gptel-runner-gptel--render-tool-results (response info)
  "Render RESPONSE with the individual tool call IDs saved in INFO."
  (let ((calls (plist-get info :runner-result-calls)))
    (if (not calls)
        (gptel-runner-gptel--insert-response response info)
      (plist-put info :runner-result-calls nil)
      (dolist (entry (cdr response))
        ;; Native lookup uses only the name, including for automatic
        ;; display.  Limit its view to this result, sharing output markers
        ;; and passing the original request back to the insertion callback.
        (let ((display-info
               (cl-list* :tool-use (list (pop calls)) :tools (list (car entry))
                         :callback (lambda (text _info &optional raw)
                                     (funcall (plist-get info :callback) text info raw))
                         info)))
          (gptel-runner-gptel--insert-response (list 'tool-result entry) display-info))))))

(defun gptel-runner-gptel--callback (call observe response info &optional raw)
  "Use OBSERVE to record gptel RESPONSE and INFO for CALL.
RAW is gptel's internal flag for already formatted transcript content."
  (cond
   ((stringp response)
    (unless raw
      (push response (gptel-runner-call-response-parts call))
      (funcall observe 'response response))
    (unless (plist-get info :runner-retired)
      (gptel-runner-gptel--render-part response info raw)))
   ;; Streaming completion ends one HTTP response, not the agent's tool loop.
   ((memq response '(nil abort t)) nil)
   ((consp response)
    (pcase (car response)
      ('reasoning
       (when (stringp (cdr response))
         (funcall observe 'reasoning (cdr response)))
       (unless (plist-get info :runner-retired)
         (gptel-runner-gptel--render-part response info)))
      ('tool-call
       ;; Native tool entries contain callbacks closing over the live FSM
       ;; and sometimes the entire run.  Only the renderer needs them.
       (let ((data (gptel-runner-gptel--tool-data (cdr response))))
         (funcall observe 'tool-calls data)
         (unless (gptel-runner-auto-approve-tools-p (gptel-runner-call-run call))
           (funcall observe 'waiting-confirmation data)))
       ;; An observer may have cancelled the request or started a new turn.
       (unless (plist-get info :runner-retired)
         (if (gptel-runner-gptel--skip-tool-display-p call info)
             (gptel-runner-gptel--pending-interaction
              call (cdr response) (gptel-runner-call-fsm call))
           ;; The normal renderer adds its confirmation UI and callbacks.
           (gptel-runner-gptel--insert-response response info))))
      ('tool-result
       (funcall observe 'tool-results
                (gptel-runner-gptel--tool-data (cdr response) t))
       (unless (plist-get info :runner-retired)
         (gptel-runner-gptel--render-tool-results response info)))
      (_ (funcall observe 'response-part response))))
   (t (funcall observe 'response-part response)))
  (unless (plist-get info :runner-retired)
    (gptel-runner-gptel--sync-interactions call)))

(defun gptel-runner-gptel--prepare-cleanups (info key)
  "Make INFO's cleanup list at KEY single-use and drain it on errors.
Both native post-insert and error cleanup stop at the first signal.  Keep
their normal execution context and re-signal only after all callbacks ran."
  (when-let* ((posts (plist-get info key)))
    (plist-put info key
               (list (lambda (request)
                       (let ((remaining posts) failure)
                         (setq posts nil)
                         (plist-put request key nil)
                         (dolist (post remaining)
                           (condition-case err
                               (funcall post request)
                             ((error quit) (unless failure (setq failure err)))))
                         (when failure (signal (car failure) (cdr failure)))))))))

(defun gptel-runner-gptel--complete-function (call)
  "Return the current scheduler completion closure for CALL."
  (plist-get (gptel-runner-call-driver-data call) :complete))

(defun gptel-runner-gptel--observe (call type &optional data)
  "Report a TYPE observation with DATA for CALL's current attempt."
  (when-let* ((observe
              (plist-get (gptel-runner-call-driver-data call) :observe)))
    (funcall observe type data)))

(defun gptel-runner-gptel--tool-names (info)
  "Return the tool names from gptel request INFO."
  (delq nil
        (mapcar
         (lambda (tool-use)
           (let ((name (and (listp tool-use)
                            (plist-get tool-use :name))))
             (cond
              ((stringp name) name)
              ((symbolp name) (symbol-name name)))))
         (plist-get info :tool-use))))

(defun gptel-runner-gptel--tool-started (fsm)
  "Mark the runner call for FSM as waiting for its tool results."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context))
         (names (gptel-runner-gptel--tool-names info)))
    (when (and (gptel-runner-call-p call) names
               (or (null (gptel-runner-call-fsm call))
                   (eq fsm (gptel-runner-call-fsm call))))
      (gptel-runner-gptel--observe call 'waiting-tool names))))

(defun gptel-runner-gptel--update-status (info message face)
  "Show MESSAGE with FACE in the worker buffer described by INFO."
  (when-let* ((buffer (plist-get info :buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (gptel--update-status message face))))

(defun gptel-runner-gptel--done (fsm)
  "Handle successful terminal state for runner FSM."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context))
         (complete (gptel-runner-gptel--complete-function call))
         (transfer (and (gptel-runner-gptel--transferred-p info)
                        (plist-get info :runner-transfer)))
         (value (or (cdr transfer)
                    (mapconcat #'identity
                               (reverse (gptel-runner-call-response-parts call)) ""))))
    (if (gptel-runner--empty-output-p value)
        (gptel-runner-gptel--update-status
         info (if (plist-get info :runner-synthesis)
                  " Error: still no final answer after tool-free synthesis"
                " No final answer · Requesting tool-free synthesis") 'warning)
      (gptel-runner-gptel--update-status info " Ready" 'success))
    ;; A human may accept a proposed handoff after more manual chat.  Bound
    ;; the lookup to text written after the proposal, excluding its commentary.
    (when-let* (((or transfer (map-nested-elt info '(:runner-reply :filter))))
                (marker (or (plist-get info :tracking-marker) (plist-get info :position))))
      (gptel-runner-gptel-restore-submitted-end
       (plist-get info :buffer) (marker-position marker)))
    (funcall complete
             (or (car transfer)
                 (if (eq fsm (plist-get (gptel-runner-call-driver-data call) :discussion-fsm))
                     'discussion 'success))
             value nil)))

(defun gptel-runner-gptel--failure-summary (metadata)
  "Describe the transport or provider failure in METADATA in one line."
  (let* ((exit (plist-get metadata :curl-exit-code))
         (status (plist-get metadata :http-status))
         (err (plist-get metadata :error))
         (detail (cond ((and (listp err) (or (plist-get err :message)
                                              (plist-get err :code) (plist-get err :type))))
                       ((eq exit 92) "HTTP/2 stream interrupted (curl 92)")
                       (exit (format "Curl failed with exit code %d" exit))
                       ((eq status 429) "Provider rate limit reached")
                       ((and status (<= 500 status 599)) "Provider server error")
                       ((stringp err) err))))
    (concat
     (if (and (stringp detail) (not (string-blank-p detail)))
         (truncate-string-to-width
          (replace-regexp-in-string "[[:cntrl:]]+" " " (substring-no-properties detail))
          140 nil nil "…")
       "Request failed")
     (when status (format " · HTTP %s" status)))))

(defun gptel-runner-gptel--error (fsm)
  "Handle error state for runner FSM, preserving it for transient retries."
  (gptel-runner-gptel--stop-watchdog (gptel-fsm-info fsm))
  ;; A second cleanup transition must not complete the same attempt twice.
  (let ((info (gptel-fsm-info fsm)))
    (unless (or (plist-get info :runner-retired)
                (eq (car (plist-get info :history)) 'ERRS))
      (gptel-runner-gptel--request-error fsm))))

(defun gptel-runner-gptel--request-error (fsm)
  "Report FSM's failed request and retain its context for a possible retry."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context))
         (complete (gptel-runner-gptel--complete-function call))
         (metadata (gptel-runner-gptel--status-metadata info fsm))
         (status (plist-get metadata :http-status))
         (retryable (gptel-runner--retryable-p call status metadata))
         (transient (and (not (plist-get metadata :permanent))
                         (or retryable (plist-get metadata :retryable) (null status)
                             (memq status gptel-runner--retryable-statuses))))
         (summary (gptel-runner-gptel--failure-summary metadata)))
    (cond
     (retryable
      (plist-put metadata :retry-delay (gptel-runner--retry-delay call metadata))
      (when (memq 'TRET (plist-get info :history))
        (setq summary (concat summary " · Previous tool results preserved"))))
     ((and transient (not (gptel-runner--request-budget-available-p
                           (gptel-runner-call-run call))))
      (setq summary (concat summary " · Request budget exhausted")))
     ((and transient (> (gptel-runner-call-request-attempt call) 1))
      (setq summary (concat summary " · No more automatic retries"))))
    (plist-put metadata :summary summary)
    ;; Some supervisors interpose a state between TYPE and ERRS.
    (when (and (plist-get info :runner-sent-history)
               (not (plist-get info :runner-setup-error))
               (or (eq (car (plist-get info :history)) 'TYPE)
                   (plist-get info :runner-provider-error)
                   (plist-get info :runner-incomplete-response)
                   (plist-get info :runner-network-timeout)))
      (gptel-runner-gptel--rollback-stream info)
      (setf (gptel-runner-call-response-parts call) nil))
    (gptel-runner-gptel--update-status
     info
     (if retryable
         (format " Retrying automatically in %.1f s (%d/%d) · %s"
                 (plist-get metadata :retry-delay)
                 (1+ (gptel-runner-call-request-attempt call))
                 (1+ (gptel-runner-retry-policy-max-retries
                      (gptel-runner-agent-retry-policy (gptel-runner-call-agent call))))
                 summary)
       (concat " Error: " summary))
     (if retryable 'warning 'error))
    (funcall complete
             (cond ((and (plist-get info :runner-synthesis) (not retryable))
                    'synthesis-failed)
                   (transient 'transient)
                   (t 'permanent))
             (plist-get metadata :error) metadata)))

(defun gptel-runner-gptel--aborted (fsm)
  "Handle aborted terminal state for runner FSM."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context)))
    ;; Scheduler cancellation and pause already own the terminal decision.
    (unless (plist-get info :runner-retired)
      (funcall (gptel-runner-gptel--complete-function call) 'cancelled nil nil))))

(defun gptel-runner-gptel--fail-request (fsm err)
  "Fail the current runner FSM permanently after a local error ERR.
Hooks and dispatch can fail outside driver startup, even after a tool has
already run.  Never replay such a turn as a transient provider failure."
  (when-let* ((fsm)
              (info (gptel-fsm-info fsm))
              (call (plist-get info :context))
              ((gptel-runner-call-p call))
              ((eq fsm (gptel-runner-call-fsm call)))
              ((memq (gptel-runner-call-state call) gptel-runner--active-request-states))
              ((not (or (plist-get info :runner-retired)
                        (plist-get info :runner-failing)))))
    (plist-put info :runner-failing t)
    (plist-put info :runner-setup-error t)
    (plist-put info :error (error-message-string err))
    ;; Prefer the normal terminal chain, including delegated worker cleanup.
    ;; Fall back to the owner if a handler itself failed or was replaced.
    (unless (eq (gptel-fsm-state fsm) 'ERRS)
      (gptel-runner-gptel--cleanup (gptel--fsm-transition fsm 'ERRS)))
    (when (and (eq fsm (gptel-runner-call-fsm call))
               (not (plist-get info :runner-retired)))
      (if (plist-get (gptel-runner-call-driver-data call) :feedback-active)
          (gptel-runner-gptel--feedback-finished
           call (gptel-runner-call-generation call) 'failed fsm)
        (funcall (gptel-runner-gptel--complete-function call)
                 'permanent err '(:permanent t))))))

(defun gptel-runner-gptel--request-live-p (call fsm)
  "Whether CALL can still process responses or transitions from FSM."
  (let ((info (gptel-fsm-info fsm)))
    (and (eq fsm (gptel-runner-call-fsm call))
         (not (or (plist-get info :runner-retired)
                  (plist-get info :runner-finishing)))
         (memq (gptel-runner-call-state call) gptel-runner--active-request-states))))

(defun gptel-runner-gptel--guard-request-step (original fsm &rest args)
  "Protect asynchronous runner setup and transitions through ORIGINAL.
Pass FSM and ARGS through untouched for ordinary gptel requests."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context)))
    (cond
     ((not (gptel-runner-call-p call)) (apply original fsm args))
     ((plist-get info :runner-retired)
      ;; Only explicit terminal teardown can advance a disarmed machine.
      (when (memq (car args) '(ABRT ERRS)) (apply original fsm args)))
     ((not (gptel-runner-gptel--request-live-p call fsm)) nil)
     ((eq fsm gptel-runner-gptel--starting)
      ;; The scheduler or transactional feedback setup owns rollback.
      (apply original fsm args))
     (t
      (condition-case err
          (apply original fsm args)
        ((error quit)
         (gptel-runner-gptel--fail-request fsm err)
         (signal (car err) (cdr err))))))))

(defun gptel-runner-gptel--request-budget-exhausted (call fsm)
  "Stop CALL and FSM with a request budget failure before another send."
  (let* ((run (gptel-runner-call-run call))
         (failure (gptel-runner--budget-failure
                   run 'requests
                   (gptel-runner-budget-max-requests
                    (gptel-runner-run-budget run)))))
    ;; Feedback has its own terminal handler and may retain a completed
    ;; scheduler closure.  Fail the call directly after retiring this FSM,
    ;; before finalization can synchronously reuse the chat and its budget.
    (cl-incf (gptel-runner-call-generation call))
    (setf (gptel-runner-call-driver-data call)
          (plist-put (gptel-runner-call-driver-data call) :feedback-active nil))
    (plist-put (gptel-fsm-info fsm) :error failure)
    (unwind-protect
        (progn
          (gptel-runner-gptel--retire-request call 'ERRS)
          (gptel-runner-gptel--update-status
           (gptel-fsm-info fsm) " Error: request budget exhausted" 'error))
      (gptel-runner--finish-call call 'failed failure))))

(defun gptel-runner-gptel--send-request (fsm handlers)
  "Charge runner FSM's next provider send before executing HANDLERS."
  (let* ((call (plist-get (gptel-fsm-info fsm) :context))
         (run (and (gptel-runner-call-p call) (gptel-runner-call-run call)))
         (generation (and run (gptel-runner-call-generation call))))
    (when (or (not run)
              (and (eq fsm (gptel-runner-call-fsm call))
                   (memq (gptel-runner-call-state call) gptel-runner--active-request-states)
                   (gptel-runner--check-duration run)))
      (cond
       ((and run (not (gptel-runner--consume-request run)))
        (gptel-runner-gptel--request-budget-exhausted call fsm))
       ((gptel-runner-gptel--prepare-request fsm)
        (when run
          (gptel-runner--emit
           run 'request-started
           (gptel-runner-call-node call) call
           (list :attempt (gptel-runner-call-request-attempt call))))
        ;; An event hook can synchronously cancel or pause this attempt.
        ;; Retiring the FSM does not disarm our captured native handlers.
        (when (or (not run)
                  (and (= generation (gptel-runner-call-generation call))
                       (not (gptel-runner--call-terminal-p call))
                       (eq fsm (gptel-runner-call-fsm call))
                       (gptel-runner--check-duration run t)))
          (unwind-protect
              (condition-case err
                  (dolist (handler handlers)
                    (unless (plist-get (gptel-fsm-info fsm) :runner-retired)
                      (funcall handler fsm)))
                ((error quit)
                 ;; An outer supervisor may catch this signal and enter ERRS.
                 ;; A setup hook is not a transient provider failure.
                 (plist-put (gptel-fsm-info fsm) :runner-setup-error t)
                 (signal (car err) (cdr err))))
            ;; Transport creation can yield before its handle is registered.
            (when (plist-get (gptel-fsm-info fsm) :runner-retired)
              (gptel-runner-gptel--cleanup (gptel-runner-gptel--detach-transport fsm))))
          (unless (plist-get (gptel-fsm-info fsm) :runner-retired)
            (when run
              (gptel-runner-gptel--watch-stream fsm)
              (gptel-runner-gptel--watch-network fsm))
            (when (eq (gptel-fsm-state fsm) 'WAIT)
              (gptel--update-wait fsm)))))))))

(defun gptel-runner-gptel--post-insert (fsm terminal-handler)
  "Run native post-insert for FSM, then its current TERMINAL-HANDLER.
Complete even when post-processing signals, preserving the original condition.
Skip completion when a hook has cancelled, paused or replaced the request."
  (let* ((call (plist-get (gptel-fsm-info fsm) :context))
         (generation (and (gptel-runner-call-p call)
                          (gptel-runner-call-generation call))))
    ;; User hooks can yield to a stale filter or an old tool callback.
    (plist-put (gptel-fsm-info fsm) :runner-finishing t)
    (gptel-runner-gptel--prepare-cleanups (gptel-fsm-info fsm) :post)
    (unwind-protect
        (gptel--handle-post-insert fsm)
      ;; Hooks run before completion and can synchronously start another turn.
      ;; The old terminal must never retire that turn or use its completion.
      (when (and (eq (gptel-fsm-state fsm) 'DONE)
                 (or (not (gptel-runner-call-p call))
                     (and (= generation (gptel-runner-call-generation call))
                          (eq fsm (gptel-runner-call-fsm call)))))
        (funcall terminal-handler fsm)))))

(defun gptel-runner-gptel--make-fsm (&optional terminal-handler)
  "Create a per-call FSM with runner terminals and gptel status handlers.
When supplied, TERMINAL-HANDLER handles all three terminal states."
  (let ((handlers (copy-tree gptel-request--handlers))
        (table (copy-tree gptel-send--transitions)))
    ;; Streaming enters TYPE on the HTTP headers, before tool chunks arrive.
    ;; Validate when leaving TYPE so both transports have parsed the payload.
    (push (cons #'gptel-runner-gptel--incomplete-response-p 'ERRS)
          (alist-get 'TYPE table))
    ;; Curl cleanup may advance twice on failure, even when headers have
    ;; already advanced WAIT to TYPE.  Keep the failed request resumable.
    (setf (alist-get 'ERRS table) '((t . ERRS)))
    ;; The TRET handler has already recorded the tool result in the native
    ;; chat.  A transfer ends this turn without requesting an acknowledgment.
    (push (cons #'gptel-runner-gptel--transferred-p 'DONE) (alist-get 'TRET table))
    ;; Let errors, tools and native steering take priority.  Before an
    ;; ordinary terminal transition, give pending instructions another
    ;; budgeted round on this same request, including for text-only replies.
    (dolist (state '(TYPE TRET TSTR))
      (let ((fallback (last (alist-get state table))))
        (when (equal (car fallback) '(t . DONE))
          (setcdr fallback (list (car fallback)))
          (setcar fallback (cons #'gptel-runner-gptel--steering-p 'WAIT)))))
    (when terminal-handler
      (let ((fallback (last (alist-get 'TYPE table))))
        (when (equal (car fallback) '(t . DONE))
          (setcdr fallback (list (car fallback)))
          (setcar fallback (cons #'gptel-runner-gptel--review-synthesis-p 'WAIT)))))
    ;; `gptel-request--handlers' drive the transport but intentionally omit
    ;; the status handlers used by interactive gptel buffers.  Runner worker
    ;; buffers enable `gptel-mode', so compose those handlers back in.  The
    ;; TOOL state tracking and status must run before tool execution because a
    ;; synchronous tool can transition the FSM recursively before its handler
    ;; returns.
    ;; Use the send transition table and tool handlers so pre/post-tool hooks,
    ;; request-local cleanup and steering retain gptel's normal ordering.
    ;; Response insertion and terminal completion remain owned by the runner.
    (dolist (state '(TYPE TPRE TRET TSTR))
      (setf (alist-get state handlers)
            (copy-sequence (alist-get state gptel-send--handlers))))
    (push (lambda (fsm)
            (gptel-runner-gptel--prepare-cleanups (gptel-fsm-info fsm) :post-tool))
          (alist-get 'TRET handlers))
    (setf (alist-get 'WAIT handlers)
          ;; A separate guard cannot short-circuit gptel's handler list.
          ;; Enclose the entire native send chain in the budget gate.
          (let ((send-handlers (alist-get 'WAIT handlers)))
            (list (lambda (fsm)
                    (gptel-runner-gptel--send-request fsm send-handlers))))
          (alist-get 'TOOL handlers)
          (append (list #'gptel-runner-gptel--tool-started
                        #'gptel--update-tool-call)
                  (alist-get 'TOOL handlers)
                  (list #'gptel--update-tool-ask))
          (alist-get 'DONE handlers)
          (list (lambda (fsm)
                  (gptel-runner-gptel--post-insert
                   fsm (or terminal-handler #'gptel-runner-gptel--done))))
          (alist-get 'ERRS handlers)
          (list (or terminal-handler #'gptel-runner-gptel--error))
          (alist-get 'ABRT handlers)
          (list (or terminal-handler #'gptel-runner-gptel--aborted)))
    (gptel-make-fsm :table table
                    :handlers handlers)))

(defun gptel-runner-gptel--detach-transport (fsm)
  "Remove and stop only the registered transports owned by FSM.
A tool round can start another send before the previous sentinel unwinds."
  (let ((entries (cl-loop for entry in gptel--request-alist
                          when (and (eq (cadr entry) fsm) (functionp (cddr entry)))
                          collect entry)))
    (dolist (entry entries)
      (setq gptel--request-alist (delq entry gptel--request-alist)))
    (dolist (entry entries)
      (let* ((handle (car entry))
             (process (and (processp handle) handle))
             (buffer (if process (process-buffer process) handle)))
        ;; An abort function can signal or run arbitrary buffer hooks.
        (when process
          (gptel-runner-gptel--cleanup (set-process-sentinel process #'ignore))
          (gptel-runner-gptel--cleanup (set-process-filter process #'ignore)))
        (gptel-runner-gptel--cleanup (funcall (cddr entry)))
        (when (and process (process-live-p process))
          (gptel-runner-gptel--cleanup (delete-process process)))
        (when (and (buffer-live-p buffer)
                   (not (eq buffer (plist-get (gptel-fsm-info fsm) :buffer))))
          (gptel-runner-gptel--cleanup
            (let (kill-buffer-query-functions) (kill-buffer buffer))))))))

(defun gptel-runner-gptel--retire-request (call &optional state)
  "Disarm CALL before cleanup and optionally force terminal STATE.
Leave the request data available for inspection.  A failed startup can
have an uninitialized FSM, a temporary prompt, or an active transport."
  (let* ((fsm (gptel-runner-call-fsm call))
         (info (and fsm (gptel-fsm-info fsm)))
         (prompt (plist-get info :data)))
    (unless (plist-get info :runner-retired)
      (when info
        (plist-put info :runner-retired t)
        (plist-put info :runner-reply nil)
        (gptel-runner-gptel--stop-watchdog info)
        (plist-put info :callback #'ignore))
      (when fsm
        ;; Keep only the abort path long enough for an optional supervisor
        ;; to close its request-local gate.  No tool or send may reenter.
        (dolist (entry (gptel-fsm-handlers fsm))
          (unless (and (eq state 'ABRT) (eq (car entry) 'ABRT))
            (setcdr entry nil)))
        (when (and info state (not (eq state (gptel-fsm-state fsm))))
          (gptel-runner-gptel--cleanup (gptel--fsm-transition fsm state)))
        (dolist (entry (gptel-fsm-handlers fsm)) (setcdr entry nil))
        (gptel-runner-gptel--cleanup (gptel-runner-gptel--detach-transport fsm)))
      (gptel-runner-gptel--cleanup (gptel-runner-gptel--stop-supervision call))
      (when info
        (when (eq (gptel-fsm-state fsm) 'ABRT)
          (gptel-runner-gptel--cleanup
            (gptel-runner-gptel--update-status info " Abort" 'error)))
        ;; A paused stream can lose the end-of-reasoning callback.
        (when (and (plist-get info :runner-open-reasoning)
                   (buffer-live-p (plist-get info :buffer)))
          (gptel-runner-gptel--cleanup
            (gptel-runner-gptel--insert-response '(reasoning . t) info)))
        (gptel-runner-gptel--cleanup (gptel-runner-gptel--note-rendered-end info))
        (dolist (key '(:runner-output-start :runner-output-chunks :runner-sent-history
                       :runner-result-calls))
          (plist-put info key nil))
        ;; Cancellation or a failed tool hook can bypass the TRET cleanup.
        (gptel-runner-gptel--prepare-cleanups info :post-tool)
        (dolist (post (plist-get info :post-tool))
          (gptel-runner-gptel--cleanup (funcall post info)))
        (unwind-protect
            (unless (and (eq (gptel-fsm-state fsm) 'DONE) (not (plist-get info :post)))
              (setf (gptel-runner-call-driver-data call)
                    (plist-put (gptel-runner-call-driver-data call) :posted t))
              (gptel-runner-gptel--prepare-cleanups info :post)
              (gptel--handle-post fsm))
          (when (and (buffer-live-p prompt) (not (eq prompt (plist-get info :buffer))))
            (gptel-runner-gptel--cleanup (kill-buffer prompt))))))))

(defun gptel-runner-gptel--release-chats (event)
  "Release node chats after the run's terminal EVENT when retention is disabled."
  (when (and (not gptel-runner-retain-worker-buffers)
             (memq (gptel-runner-event-type event)
                   '(run-completed run-failed run-blocked run-stalled run-cancelled)))
    (when-let* ((run (gptel-runner-find-run (gptel-runner-event-run-id event))))
      (dolist (call (gptel-runner-run-calls run))
        (when-let* ((buffer (gptel-runner-call-buffer call))
                    ((buffer-live-p buffer))
                    ((eq (buffer-local-value 'gptel-runner--call buffer) call)))
          (kill-buffer buffer)))
      (maphash (lambda (_id record)
                 (when-let* ((child (plist-get record :chat)) ((buffer-live-p child)))
                   (kill-buffer child)))
               (gptel-runner-run-child-chats run)))))

(add-hook 'gptel-runner-event-hook #'gptel-runner-gptel--release-chats)

(cl-defmethod gptel-runner-driver-counts-requests-p
  ((_driver gptel-runner-gptel-driver))
  "Charge each gptel transport send, including tool and feedback rounds."
  t)

(cl-defmethod gptel-runner-driver-manages-context-file-p
  ((_driver gptel-runner-gptel-driver) file)
  "Let gptel-agent control delivery when FILE names an AGENTS.md."
  (and (default-boundp 'gptel-agent-instructions-context-paths)
       (equal (file-name-nondirectory file) "AGENTS.md")))

(defun gptel-runner-gptel--request-schema (call &optional review)
  "Copy CALL's effective output schema from its agent or current chat.
Human REVIEW turns for handoff nodes allow ordinary conversation."
  (unless (and review (gptel-runner-handoff-p (gptel-runner-call-run call)
                                              (gptel-runner-call-node call)))
    ;; Backends can destructively normalize the schema for the provider.
    (copy-tree (or (gptel-runner-agent-schema (gptel-runner-call-agent call))
                   gptel--schema) t)))

(defun gptel-runner-gptel--request-turn (call fsm schema)
  "Submit CALL's chat up to its prompt marker using FSM and SCHEMA."
  ;; A restored chat has no process-local delegation settings.
  (gptel-runner-gptel--inherit-subagent-preset call)
  (save-restriction
    (widen)
    (goto-char gptel-runner-gptel--submitted-end)
    (let ((generation (gptel-runner-call-generation call))
          (mark-active nil)
          (gptel-runner-gptel--starting fsm))
      (gptel-request nil
        :buffer (current-buffer) :stream gptel-stream :context call :fsm fsm
        :schema schema :transforms gptel-prompt-transform-functions
        :callback
        (lambda (response info &optional raw)
          (when (and (= generation (gptel-runner-call-generation call))
                     (gptel-runner-gptel--request-live-p call fsm))
            (condition-case err
                ;; A retry reuses this FSM and callback, but has its own
                ;; scheduler observer.  Capture it for this delivery only.
                (gptel-runner-gptel--callback
                 call (plist-get (gptel-runner-call-driver-data call) :observe)
                 response info raw)
              ((error quit)
               (gptel-runner-gptel--fail-request fsm err)
               (signal (car err) (cdr err))))))))))

(cl-defmethod gptel-runner-driver-start
  ((_driver gptel-runner-gptel-driver) call complete observe)
  "Start CALL through gptel and report with COMPLETE and OBSERVE."
  (gptel-runner-gptel--check-api)
  (let* ((generation (gptel-runner-call-generation call))
         (buffer (gptel-runner-gptel--worker-buffer call))
         (discussion (gptel-runner-handoff-p (gptel-runner-call-run call)
                                             (gptel-runner-call-node call)))
         (completed nil)
         (wrapped
          (lambda (status &optional value metadata)
            (when (and (not completed) (= generation (gptel-runner-call-generation call)))
              (setq completed t)
              ;; Completing can synchronously dispatch the same node again.
              ;; Its new turn must be able to claim this conversation.
              (unwind-protect
                  (unless (and (eq status 'transient)
                               (gptel-runner--retryable-p
                                call (plist-get metadata :http-status) metadata))
                    (gptel-runner-gptel--retire-request call))
                (funcall complete status value metadata))))))
    ;; Chat creation can yield to hooks before a request even exists.
    (unless (and (= generation (gptel-runner-call-generation call))
                 (eq (gptel-runner-call-state call) 'running))
      (user-error "The call ended while preparing its chat"))
    (setf (gptel-runner-call-driver-data call)
          (plist-put (gptel-runner-call-driver-data call)
                     :complete wrapped))
    (setf (gptel-runner-call-driver-data call)
          (plist-put (gptel-runner-call-driver-data call)
                     :observe observe))
    (with-current-buffer buffer
      (if (and (gptel-runner-call-fsm call)
               (eq (gptel-fsm-state (gptel-runner-call-fsm call)) 'ERRS))
          ;; A transport retry resumes the exact FSM after its backoff timer.
          (progn
            (when-let* ((scope (plist-get (gptel-runner-call-driver-data call)
                                          :agent-supervision)))
              (gptel-agent-supervision-retry scope (gptel-runner-call-fsm call)))
            (gptel--fsm-transition (gptel-runner-call-fsm call) 'WAIT))
        (if (plist-get (gptel-runner-run-options
                        (gptel-runner-call-run call))
                       :allow-unconfirmed-tools)
            (setq-local gptel-confirm-tool-calls nil)
          (when (gptel-runner--writer-p call)
            ;; A writable preset cannot silently weaken the run safety gate.
            (setq-local gptel-confirm-tool-calls t)))
        (gptel-runner-gptel--start-supervision call)
        (let ((fsm (gptel-runner-gptel--make-fsm)))
          (setf (gptel-runner-call-fsm call) fsm)
          (when discussion
            (setf (gptel-runner-call-driver-data call)
                  (plist-put (gptel-runner-call-driver-data call) :discussion-fsm fsm)))
          (gptel-runner-gptel--request-turn
           call fsm (gptel-runner-gptel--request-schema call)))))))

(cl-defmethod gptel-runner-driver-cancel
  ((_driver gptel-runner-gptel-driver) call)
  "Cancel CALL even if its buffer is gone or its setup was interrupted."
  (when (plist-get (gptel-runner-call-driver-data call) :feedback-active)
    (gptel-runner-gptel--cleanup
      (gptel-runner-gptel--end-feedback call (gptel-runner-call-fsm call) 'cancelled)))
  (gptel-runner-gptel--retire-request call 'ABRT))

(cl-defmethod gptel-runner-driver-pause
  ((driver gptel-runner-gptel-driver) call)
  "Use DRIVER to stop CALL while retaining its transcript for feedback."
  (unwind-protect
      (gptel-runner-driver-cancel driver call)
    (gptel-runner-gptel--show-feedback-status call)))

(defun gptel-runner-gptel--show-feedback-status (call)
  "Show the next action for paused CALL outside its conversation text."
  (when (buffer-live-p (gptel-runner-call-buffer call))
    (with-current-buffer (gptel-runner-call-buffer call)
      (gptel--update-status " Feedback · send a reply or M-x gptel-runner-complete-call-from-buffer"
                            'warning))))

(cl-defmethod gptel-runner-driver-await-feedback
  ((_driver gptel-runner-gptel-driver) call)
  "Make completed CALL's transcript available for human feedback."
  (gptel-runner-gptel--show-feedback-status call))

(defun gptel-runner-gptel--last-response (buffer)
  "Return the last gptel response text found in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-max))
        (when-let* ((match (text-property-search-backward 'gptel 'response t)))
          (when (>= (prop-match-beginning match)
                    (or gptel-runner-gptel--submitted-end (point-min)))
            (buffer-substring-no-properties
             (prop-match-beginning match) (prop-match-end match))))))))

(defun gptel-runner-gptel-manual-feedback-p (call)
  "Whether CALL owns a review chat with a live ordinary gptel send."
  (let ((buffer (gptel-runner-call-buffer call)))
    (and (memq (gptel-runner-call-state call) '(paused waiting-feedback))
         buffer (eq call (gptel-runner--buffer-call buffer))
         (cl-some #'gptel--fsm-live-p
                  (buffer-local-value 'gptel-runner-gptel--manual-requests buffer)))))

(defun gptel-runner-gptel--remember-proposal (call)
  "Keep CALL's latest completed response for the panel and checkpoints."
  (when-let* ((buffer (gptel-runner-call-buffer call))
              ((buffer-live-p buffer))
              (response (gptel-runner-gptel--last-response buffer)))
    (setf (gptel-runner-call-result call) response)))

(defun gptel-runner-gptel--exclude-partial-feedback (call fsm)
  "Keep FSM's partial reply visible in CALL's chat but out of default Accept."
  (when-let* ((marker (plist-get (gptel-fsm-info fsm) :tracking-marker))
              (buffer (gptel-runner-call-buffer call))
              ((eq (marker-buffer marker) buffer)))
    (gptel-runner-gptel-restore-submitted-end buffer (marker-position marker))))

(defun gptel-runner-gptel--end-feedback (call fsm state)
  "Close the feedback turn for CALL and FSM in STATE."
  (setf (gptel-runner-call-driver-data call)
        (plist-put (gptel-runner-call-driver-data call) :feedback-active nil))
  (when (or (not (eq state 'succeeded))
            (plist-get (gptel-fsm-info fsm) :runner-synthesis)
            (map-nested-elt (gptel-fsm-info fsm) '(:runner-reply :filter)))
    (gptel-runner-gptel--exclude-partial-feedback call fsm)))

(defun gptel-runner-gptel--feedback-finished (call generation state fsm)
  "Finish CALL's feedback request at GENERATION in STATE using FSM."
  (when (and (= generation (gptel-runner-call-generation call))
             (eq fsm (gptel-runner-call-fsm call))
             (not (gptel-runner--call-terminal-p call))
             (not (plist-get (gptel-fsm-info fsm) :runner-retired)))
    (when (and (eq state 'succeeded)
               (cl-every #'string-blank-p (gptel-runner-call-response-parts call)))
      (setq state 'failed)
      (plist-put (gptel-fsm-info fsm) :error "No final answer after tool-free synthesis"))
    (when (and (eq state 'failed)
               (eq (car (plist-get (gptel-fsm-info fsm) :history)) 'TYPE))
      (gptel-runner-gptel--cleanup
        (gptel-runner-gptel--rollback-stream (gptel-fsm-info fsm))
        (setf (gptel-runner-call-response-parts call) nil)))
    (gptel-runner-gptel--cleanup (gptel-runner-gptel--end-feedback call fsm state))
    (unwind-protect
        (gptel-runner-gptel--retire-request call)
      ;; A cleanup hook can cancel the call or start another feedback turn.
      (when (and (= generation (gptel-runner-call-generation call))
                 (eq fsm (gptel-runner-call-fsm call))
                 (not (gptel-runner--call-terminal-p call)))
        (setf (gptel-runner-call-state call) 'waiting-feedback
              (gptel-runner-call-tool-names call) nil)
        (gptel-runner-gptel--cleanup
          (when-let* (((eq state 'succeeded))
                      (buffer (gptel-runner-call-buffer call))
                      ((buffer-live-p buffer))
                      (response (or (gptel-runner-gptel--last-response buffer)
                                    (string-join (reverse (gptel-runner-call-response-parts call)) ""))))
            (setf (gptel-runner-call-result call) response))
          (gptel-runner-gptel--show-feedback-status call))
        (gptel-runner--deactivate-call call)
        (unwind-protect
            (gptel-runner--emit
             (gptel-runner-call-run call)
             (if (eq state 'succeeded) 'feedback-completed 'feedback-failed)
             (gptel-runner-call-node call) call
             (list :state state :error (plist-get (gptel-fsm-info fsm) :error)))
          (gptel-runner--checkpoint (gptel-runner-call-run call) t)
          (gptel-runner--drain-queue (gptel-runner-call-run call)))))))

(defun gptel-runner-gptel-feedback (call text)
  "Asynchronously ask paused CALL to respond to feedback TEXT.
An open discussion continues under the workflow's ordinary tool protocol.
At a human approval gate the new response awaits explicit acceptance using
`gptel-runner-complete-call-from-buffer'."
  (unless (and (gptel-runner-call-p call)
               (memq (gptel-runner-call-state call) '(paused waiting-feedback))
               (gptel-runner-call-chat-buffer call))
    (user-error "Call is not available for feedback"))
  (unless (and (stringp text) (not (string-blank-p text)))
    (user-error "Feedback must be a non-empty string"))
  (when (plist-get (gptel-runner-call-driver-data call) :feedback-active)
    (user-error "A feedback request is already active"))
  (gptel-runner-gptel--check-api)
  (if (gptel-runner-gptel--open-discussion-p call)
      (gptel-runner-gptel--continue-discussion call text)
    (gptel-runner-gptel--review-feedback call text)))

(defun gptel-runner-gptel--open-discussion-p (call)
  "Return non-nil when a reply to CALL should reenter the workflow."
  (and (gptel-runner-call-p call)
       (eq (gptel-runner-call-state call) 'waiting-feedback)
       (plist-get (gptel-runner-call-driver-data call) :discussion-wait)
       (pcase (gptel-runner-run-state (gptel-runner-call-run call))
         ('paused t)
         ('running (gptel-runner-call-on-complete call)))))

(defun gptel-runner-gptel--continue-discussion (call text &optional submitted)
  "Queue TEXT on open discussion CALL, optionally already at marker SUBMITTED."
  (let ((run (gptel-runner-call-run call)))
    (when (eq (gptel-runner-run-state run) 'paused)
      (gptel-runner--resume-discussions run))
    (unless (and (eq (gptel-runner-run-state run) 'running)
                 (eq (gptel-runner-call-state call) 'waiting-feedback)
                 (gptel-runner-call-on-complete call))
      (user-error "The workflow could not resume this discussion"))
    (when submitted
      (with-current-buffer (marker-buffer submitted)
        (goto-char submitted)
        (gptel-runner-gptel--mark-submitted)))
    (cl-incf (gptel-runner-call-generation call))
    (setf (gptel-runner-call-state call) 'ready
          (gptel-runner-call-fsm call) nil
          (gptel-runner-call-driver-data call) (list :turn-started (and submitted t))
          (gptel-runner-call-prompt call) text
          (gptel-runner-call-request-attempt call) 0
          (gptel-runner-call-result call) nil
          (gptel-runner-run-queue run)
          (nconc (gptel-runner-run-queue run) (list call)))
    (gptel-runner--emit run 'feedback-started (gptel-runner-call-node call) call
                        (list :text text))
    (gptel-runner--drain-queue run)
    call))

(defun gptel-runner-gptel--undo-feedback (changes original-tick)
  "Undo failed feedback CHANGES and update mode caches after ORIGINAL-TICK."
  (save-restriction
    (widen)
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t)
          (changed (/= original-tick (buffer-modified-tick)))
          (old-size (buffer-size)))
      ;; Notify modes of one replacement.  Hooks can edit anywhere during
      ;; setup, and a failing hook must never interrupt the undo itself.
      (cl-flet ((notify (function &rest args)
                  (ignore-error (error quit) (apply function args))
                  nil))
        (when changed
          (run-hook-wrapped 'before-change-functions #'notify (point-min) (point-max)))
        (unwind-protect (cancel-change-group changes)
          (when changed
            (run-hook-wrapped 'after-change-functions #'notify
                              (point-min) (point-max) old-size)))))))

(defun gptel-runner-gptel--review-feedback (call text)
  "Send TEXT to CALL while keeping its explicit human review gate open."
  (with-current-buffer (gptel-runner-call-buffer call)
    (let* ((run (gptel-runner-call-run call))
           (buffer (current-buffer))
           (generation (1+ (gptel-runner-call-generation call)))
           (fsm (gptel-runner-gptel--make-fsm
                 (lambda (finished-fsm)
                   (gptel-runner-gptel--feedback-finished
                    call generation
                    (pcase (gptel-fsm-state finished-fsm)
                      ('DONE 'succeeded) ('ABRT 'cancelled) (_ 'failed))
                    finished-fsm))))
           (observe (lambda (type &optional data)
                      (gptel-runner--call-observe call generation type data)))
           (current-request-p
            (lambda ()
              (and (= generation (gptel-runner-call-generation call))
                   (eq fsm (gptel-runner-call-fsm call))
                   (plist-get (gptel-runner-call-driver-data call) :feedback-active)
                   (not (gptel-runner--call-terminal-p call)))))
           (previous-state (gptel-runner-call-state call))
           (previous-fsm (gptel-runner-call-fsm call))
           (previous-data (gptel-runner-call-driver-data call))
           (submitted gptel-runner-gptel--submitted-end)
           (rendered gptel-runner-gptel--rendered-end)
           (previous-last gptel--fsm-last)
           (writer (gptel-runner--writer-p call))
           (changes (prepare-change-group))
           (original-tick (buffer-modified-tick))
           (undo-outer-limit nil)
           (undo-limit most-positive-fixnum)
           (undo-strong-limit most-positive-fixnum)
           started)
      (unwind-protect
          (progn
            (activate-change-group changes)
            ;; Admission hooks can acquire an external workspace lock.
            ;; Acquire it only once the FSM and rollback data are ready.
            (let ((inhibit-quit t))
              (unless (gptel-runner--can-start-p run call)
                (user-error "Feedback cannot start while its workspace or concurrency slot is busy"))
              (unless (and (= generation (1+ (gptel-runner-call-generation call)))
                           (eq previous-state (gptel-runner-call-state call)))
                (gptel-runner--release-admission call)
                (user-error "The call changed while admitting feedback"))
              (push call (gptel-runner-run-active-calls run))
              (cl-incf (gptel-runner-run-active-count run))
              (when writer (cl-incf (gptel-runner-run-writer-active run)))
              (setf (gptel-runner-call-generation call) generation
                    (gptel-runner-call-fsm call) fsm
                    (gptel-runner-call-state call) 'running
                    (gptel-runner-call-driver-data call)
                    (plist-put (plist-put (copy-sequence previous-data) :observe observe)
                               :feedback-active t)))
            (gptel-runner-gptel--insert-turn text)
            (gptel-runner--emit run 'feedback-started
                                (gptel-runner-call-node call) call (list :text text))
            (when (funcall current-request-p)
              (gptel-runner-gptel--start-supervision call)
              (gptel-runner-gptel--request-turn
               call fsm (gptel-runner-gptel--request-schema call t)))
            (setq started t))
        ;; A hook may have completed, cancelled or replaced this turn.
        ;; Only the owner can roll back its prompt and release the slot.
        (if (or started (not (funcall current-request-p)))
            (when (buffer-live-p buffer) (accept-change-group changes))
          (cl-incf (gptel-runner-call-generation call))
          ;; Preserve the setup error or quit even if cleanup hooks fail.
          (ignore-error (error quit) (gptel-runner-gptel--retire-request call 'ABRT))
          (if (or (/= (1+ generation) (gptel-runner-call-generation call))
                  (not (eq fsm (gptel-runner-call-fsm call)))
                  (gptel-runner--call-terminal-p call))
              (when (buffer-live-p buffer) (accept-change-group changes))
            (when (buffer-live-p buffer)
              (ignore-error (error quit)
                (gptel-runner-gptel--undo-feedback changes original-tick))
              (setq gptel-runner-gptel--submitted-end submitted
                    gptel-runner-gptel--rendered-end rendered)
              (when (eq gptel--fsm-last fsm) (setq gptel--fsm-last previous-last)))
            (setf (gptel-runner-call-fsm call) previous-fsm
                  (gptel-runner-call-state call) previous-state
                  (gptel-runner-call-driver-data call) previous-data)
            (gptel-runner--deactivate-call call)
            (gptel-runner--checkpoint run t)
            (gptel-runner--drain-queue run))))))
  call)

(defun gptel-runner-complete-call-from-buffer (&optional result call)
  "Complete paused CALL with RESULT from its gptel worker buffer.
Interactively, use the active region when present, otherwise use the last text
marked by gptel as a response.  In the original Emacs session this releases
the preserved workflow continuation.  For a restored snapshot it records the
node result and reconstructs the continuation from the workflow AST."
  (interactive
   (list (and (use-region-p)
              (buffer-substring-no-properties
               (region-beginning) (region-end)))
         nil))
  (setq call (or call (gptel-runner--buffer-call)))
  (unless (gptel-runner-call-p call)
    (user-error "No runner call is associated with this buffer"))
  (unless (memq (gptel-runner-call-state call) '(waiting-feedback paused))
    (user-error "Call %s is not waiting for feedback" (gptel-runner-call-id call)))
  (when (plist-get (gptel-runner-call-driver-data call) :feedback-active)
    (user-error "Wait for the active feedback request before accepting"))
  (when-let* ((buffer (gptel-runner-call-chat-buffer call)))
    (with-current-buffer buffer
      (when (or (cl-some #'gptel--fsm-live-p gptel-runner-gptel--manual-requests)
                (and (not (eq gptel--fsm-last (gptel-runner-call-fsm call)))
                     (gptel--fsm-live-p)))
        (user-error "Wait for your gptel response before accepting"))))
  (setq result
        (or result
            (when-let* ((buffer (gptel-runner-call-chat-buffer call)))
              (gptel-runner-gptel--last-response buffer))
            (gptel-runner-call-result call)))
  (unless (and (stringp result) (not (string-blank-p result)))
    (user-error "Select a response or continue the gptel conversation first"))
  (if (and (gptel-runner-call-on-complete call)
           (not (eq (gptel-runner-run-state (gptel-runner-call-run call)) 'paused)))
      (gptel-runner--finish-call call 'succeeded result)
    (gptel-runner--complete-restored-call call result))
  call)

(defun gptel-runner-gptel--guard-indirect-chat (buffer)
  "Reject requests targeting an indirect view of runner-owned BUFFER text.
BUFFER may be a buffer or its name."
  (when-let* (((or (bufferp buffer) (stringp buffer)))
              (target (get-buffer buffer))
              (base (buffer-base-buffer target))
              ((or (gptel-runner--buffer-call base)
                   (and (fboundp 'gptel-runner-store--child-owner)
                        (gptel-runner-store--child-owner base)))))
    (user-error "Send from base chat %s; indirect views share its transcript"
                (buffer-name base))))

(defun gptel-runner-gptel--before-send (&optional arg)
  "Guard live node chats from duplicate sends, allowing menus and steering ARG."
  (unless (member arg '(0 (4)))
    (gptel-runner-gptel--guard-indirect-chat (current-buffer))
    (when-let* ((call (gptel-runner--buffer-call))
                (state (gptel-runner-call-state call))
                ((or (eq state 'ready) (memq state gptel-runner--interruptible-agent-states))))
      (user-error "This node is running; pause it to send feedback"))))

(defun gptel-runner-gptel--before-inline-send ()
  "Check the backing node before the inline prompt appends its reference."
  (when-let* ((base (buffer-base-buffer)))
    (with-current-buffer base (gptel-runner-gptel--before-send))))

(defun gptel-runner-gptel--around-send (original &optional arg)
  "Resume open node discussions on a normal send through ORIGINAL with ARG."
  (gptel-runner-gptel--before-send arg)
  (if (or arg (use-region-p)
          (not (gptel-runner-gptel--open-discussion-p (gptel-runner--buffer-call))))
      (funcall original arg)
    (save-restriction
      (widen)
      (let* ((end (point))
             (start (save-excursion
                      (goto-char (gptel-runner-gptel--history-end))
                      (dolist (prefix (list gptel-response-separator
                                            (gptel-prompt-prefix-string)))
                        (when (looking-at (regexp-quote prefix))
                          (goto-char (match-end 0))))
                      (point)))
             (text (and (< start end) (buffer-substring-no-properties start end))))
        (unless (and text (not (string-blank-p text)))
          (user-error "Type a reply after the latest response"))
        (gptel-runner-gptel--continue-discussion
         (gptel-runner--buffer-call) text (point-marker))))))

(defun gptel-runner-gptel--wake-chat-queue ()
  "Wake the chat's queued workflow turns after gptel or buffer cleanup."
  (when-let* ((call (gptel-runner--buffer-call))
              (run (gptel-runner-call-run call))
              ((gptel-runner-run-queue run)))
    (run-at-time 0 nil #'gptel-runner--drain-queue run)))

(put 'gptel-runner-gptel--wake-chat-queue 'permanent-local-hook t)

(defun gptel-runner-gptel--release-send (buffer fsm)
  "Release FSM's reservation of BUFFER, then admit waiting workflow turns."
  (when (gptel-runner--buffer-call buffer)
    (with-current-buffer buffer
      (gptel-runner-gptel--note-rendered-end (gptel-fsm-info fsm))
      (setq gptel-runner-gptel--manual-requests (delq fsm gptel-runner-gptel--manual-requests))
      (unless gptel-runner-gptel--manual-requests
        (remove-hook 'kill-buffer-hook #'gptel-runner-gptel--wake-chat-queue t)
        (when-let* ((call (gptel-runner--buffer-call))
                    (run (gptel-runner-call-run call))
                    ((gptel-runner-run-queue run)))
          (gptel-runner--drain-queue run))))))

(defun gptel-runner-gptel--track-send (original &optional prompt &rest args)
  "Track an ordinary send through ORIGINAL with PROMPT and ARGS in a node chat."
  (dolist (target (list (current-buffer) (plist-get args :buffer)
                        (when (markerp (plist-get args :position))
                          (marker-buffer (plist-get args :position)))))
    (gptel-runner-gptel--guard-indirect-chat target))
  (let* ((buffer (or (plist-get args :buffer) (current-buffer)))
         (call (gptel-runner--buffer-call buffer))
         (fsm (plist-get args :fsm)))
    (if (not (and call
                  fsm
                  (let ((handlers (gptel-fsm-handlers fsm)))
                    (or (eq handlers gptel-send--handlers)
                        (and handlers
                             (eq handlers (bound-and-true-p gptel-inline--handlers)))))
                  (not (plist-get args :dry-run))))
        (apply original prompt args)
      (with-current-buffer buffer
        (gptel-runner-gptel--before-send)
        ;; Native gptel-send omits :schema on an ordinary review turn.
        (when-let* (((eq (gptel-fsm-handlers fsm) gptel-send--handlers))
                    ((memq (gptel-runner-call-state call) '(paused waiting-feedback)))
                    ((not (plist-member args :schema)))
                    (schema (gptel-runner-gptel--request-schema call t)))
          (setq args (cons :schema (cons schema args))))
        ;; Reserve the conversation before asynchronous prompt preparation.
        (push fsm gptel-runner-gptel--manual-requests)
        (add-hook 'kill-buffer-hook #'gptel-runner-gptel--wake-chat-queue nil t))
      (condition-case err
          (prog1 (apply original prompt args)
            (if (gptel--fsm-live-p fsm)
                (let* ((info (gptel-fsm-info fsm))
                       ;; Keep the reservation until the terminal handlers unwind.
                       (release
                        (lambda (&rest _)
                          (run-at-time 0 nil #'gptel-runner-gptel--release-send buffer fsm)
                          ;; A new review can start before the release timer.
                          (when (and (eq call (gptel-runner--buffer-call buffer))
                                     (memq (gptel-runner-call-state call) '(paused waiting-feedback))
                                     (not (gptel-runner-gptel-manual-feedback-p call)))
                            (if (eq 'DONE (gptel-fsm-state fsm))
                                (gptel-runner-gptel--remember-proposal call)
                              (gptel-runner-gptel--exclude-partial-feedback call fsm))))))
                  (plist-put info :post (cons release (plist-get info :post))))
              (gptel-runner-gptel--release-send buffer fsm)))
        ((error quit)
         (gptel-runner-gptel--release-send buffer fsm)
         (signal (car err) (cdr err)))))))

(defun gptel-runner-gptel--admit-chat (call)
  "Admit CALL when its node chat is free of ordinary sends."
  (let ((chat (gethash (gptel-runner-node-id (gptel-runner-call-node call))
                       (gptel-runner-run-chats (gptel-runner-call-run call)))))
    (not (and (buffer-live-p chat)
              (buffer-local-value 'gptel-runner-gptel--manual-requests chat)))))

(add-hook 'gptel-runner-call-admission-functions #'gptel-runner-gptel--admit-chat)

(defun gptel-runner-gptel--around-abort (original &optional buffer)
  "Integrate ORIGINAL `gptel-abort' with runner worker BUFFER."
  (let* ((target (or buffer (current-buffer)))
         (call (gptel-runner--buffer-call target))
         (managed (and call (memq (gptel-runner-call-state call)
                                  gptel-runner--interruptible-agent-states))))
    (when managed (gptel-runner-abort-call call 'gptel-abort))
    ;; Never let the native buffer-wide abort pick up a sibling or a new
    ;; request that was started by a synchronous completion callback.
    (unless (and managed
                 (cl-some (lambda (entry)
                            (eq target (plist-get (gptel-fsm-info (cadr entry)) :buffer)))
                          gptel--request-alist))
      (funcall original target))))

(defun gptel-runner-gptel--around-reject-tool-calls (original &optional calls overlay)
  "Resolve a runner dismissal, or pass CALLS and OVERLAY to ORIGINAL."
  (if-let* ((owner (gptel-runner-gptel--approval-interaction calls overlay)))
      ;; Native dismissal only removes the UI.  Resolve the stored batch in
      ;; its own conversation, including when invoked from an inspection UI.
      (gptel-runner-gptel--answer-interaction (car owner) (cdr owner) 'deny)
    (funcall original calls overlay)))

(defun gptel-runner-gptel--around-steer-tool-calls (original &optional calls overlay info)
  "Steer the owner of CALLS and OVERLAY, passing other INFO to ORIGINAL."
  (if-let* ((owner (gptel-runner-gptel--approval-interaction calls overlay)))
      ;; Reading can yield to cancellation or a dashboard decision.  Check
      ;; again before changing the request shared by successive tool rounds.
      (let* ((message (read-string "Reject with instructions: " nil nil
                                   "Tool call rejected by user."))
             (pending (gptel-runner-gptel-check-interaction (car owner) (cdr owner)
                                                            'tool-approval)))
        (plist-put (plist-get pending :info) :steering-message message)
        (gptel-runner-gptel--answer-interaction (car owner) (cdr owner) 'deny))
    (funcall original calls overlay info)))

(defun gptel-runner-gptel--check-inspection (&rest _)
  "Validate edited tools before native inspection modifies the request."
  (when (and (buffer-modified-p) (gptel-fsm-p gptel--fsm-last))
    (let* ((display (plist-get (gptel-fsm-info gptel--fsm-last) :tool-display))
           (edits (cl-loop for overlay in (overlays-in (point-min) (point-max))
                           when (overlay-get overlay 'gptel-overlay)
                           collect (overlay-get overlay 'gptel-tool))))
      (gptel-runner-gptel--approval-interaction (or edits (car display)) (cadr display)))))

(defun gptel-runner-gptel--dispatching-approval (owner)
  "Return OWNER's already claimed dashboard entry during its dispatch."
  (when-let* ((entry gptel-runner-gptel--dispatch-owner)
              ((eq (car owner) (car entry)))
              ((equal (cdr owner) (plist-get (plist-get (cdr entry) :description) :id))))
    (cdr entry)))

(defun gptel-runner-gptel--approval-interaction (calls overlay)
  "Return the runner owner of CALLS and OVERLAY, or nil for another chat.
Reject mixed and repeated callbacks before claiming any of the batch.
Native inspection can replace tool specs and arguments, but preserves the
identity of each result callback."
  (let ((owner (and (overlayp overlay) (overlay-get overlay 'gptel-runner-interaction)))
        seen external)
    (dolist (item calls)
      (let* ((callback (nth 2 item))
             (entry (gethash callback gptel-runner-gptel--approval-callbacks)))
        (cond
         ((not entry) (setq external t))
         ((or (memq callback seen)
              (and owner (not (and (eq (car owner) (car entry))
                                   (equal (cdr owner) (cdr entry))))))
          (user-error "Invalid or mixed runner approvals"))
         (t (setq owner entry) (push callback seen)))))
    (when owner
      (when external (user-error "Cannot mix runner and ordinary approvals"))
      (unless (or (gptel-runner-gptel--dispatching-approval owner)
                  (gptel-runner-gptel-interaction-pending-p (car owner) (cdr owner)))
        (user-error "This tool request is no longer pending")))
    owner))

(defun gptel-runner-gptel--around-accept-tool-calls
    (original &optional response overlay)
  "Mark a confirmed runner tool active before calling ORIGINAL.
RESPONSE and OVERLAY are the arguments accepted by
`gptel--accept-tool-calls'."
  (let* ((owner (gptel-runner-gptel--approval-interaction response overlay))
         (dispatched (gptel-runner-gptel--dispatching-approval owner))
         (interaction (unless dispatched owner))
         (call (or (car owner)
                   (gptel-runner--buffer-call (and (overlayp overlay) (overlay-buffer overlay)))))
         (pending (or dispatched (and interaction
                                      (gptel-runner-gptel--live-interaction call (cdr interaction)))))
         (overlay (or overlay (and interaction (plist-get pending :overlay))))
         (target (or (plist-get pending :buffer)
                     (and (overlayp overlay) (overlay-buffer overlay))
                     (current-buffer)))
         (gptel-runner-gptel--dispatch-owner nil)
         (gptel-runner-gptel--tool-owner
          (if pending
              (list call (plist-get pending :fsm)
                    (plist-get (plist-get pending :description) :generation)
                    (plist-get pending :agent-supervision))
            'external))
         (root (and call (gptel-runner-call-fsm call))))
    ;; A gptel inspection buffer can retain the old overlay after a dashboard
    ;; approval or a pause.  Its edited callbacks must not execute a second time.
    (when (and interaction (not pending))
      (user-error "This tool request is no longer pending"))
    (cond
     ((not call) (funcall original response overlay))
     ((and interaction (null response))
      ;; Inspect has removed every proposal from the request.  No tool
      ;; callback remains to advance TOOL or deliver a rejection result.
      (gptel-runner-gptel--answer-interaction call (cdr interaction) 'cancel))
     (t
      (when interaction
        ;; Claim even before status and preview hooks, which can reenter.
        (gptel-runner-gptel--set-interactions
         call (remq pending (gptel-runner-gptel--interactions call))))
      (condition-case err
          (unwind-protect
              (with-current-buffer target
                (when (eq (gptel-runner-call-state call) 'waiting-confirmation)
                  (gptel-runner-gptel--observe
                   call 'waiting-tool (gptel-runner-call-tool-names call)))
                ;; Inspect can replace a tool, and supervised approvals can
                ;; belong to a descendant with its own native tool table.
                (when pending
                  (setq response
                        (mapcar
                         (lambda (item)
                           (cons (gptel-runner-gptel--guard-tool (car item)) (cdr item)))
                         response)))
                (funcall original response overlay))
            (gptel-runner-gptel--sync-interactions call))
        ((error quit)
         (when (and pending root)
           (gptel-runner-gptel--cleanup (gptel-runner-gptel--dismiss-preview pending))
           (gptel-runner-gptel--fail-request root err))
         (signal (car err) (cdr err))))))))

(defun gptel-runner-gptel-install-abort-advice ()
  "Install conditional runner integration around gptel commands."
  (interactive)
  (gptel-runner-gptel--check-api)
  (dolist (step '(gptel--realize-query gptel--fsm-transition))
    (unless (advice-member-p #'gptel-runner-gptel--guard-request-step step)
      (advice-add step :around #'gptel-runner-gptel--guard-request-step
                  '((depth . -100)))))
  (unless (advice-member-p #'gptel-runner-gptel--process-tool-result 'gptel--process-tool-call)
    (advice-add 'gptel--process-tool-call :around
                #'gptel-runner-gptel--process-tool-result '((depth . 95))))
  (unless (advice-member-p #'gptel-runner-gptel--check-inspection
                           'gptel--inspect-accept-tool-calls)
    (advice-add 'gptel--inspect-accept-tool-calls :before
                #'gptel-runner-gptel--check-inspection '((depth . -100))))
  (unless (advice-member-p #'gptel-runner-gptel--around-steer-tool-calls
                           'gptel--steer-tool-calls)
    (advice-add 'gptel--steer-tool-calls :around
                #'gptel-runner-gptel--around-steer-tool-calls '((depth . -100))))
  (unless (advice-member-p #'gptel-runner-gptel--around-reject-tool-calls
                           'gptel--reject-tool-calls)
    (advice-add 'gptel--reject-tool-calls :around
                #'gptel-runner-gptel--around-reject-tool-calls '((depth . -100))))
  ;; Workflow turns and ordinary sends in a node chat share the native
  ;; renderers.  Keep the native callback and handler identities intact.
  (dolist (renderer '(gptel--insert-response gptel-curl--stream-insert-response))
    (unless (advice-member-p #'gptel-runner-gptel--render-at-marker renderer)
      (advice-add renderer :around #'gptel-runner-gptel--render-at-marker)))
  (dolist (handler '(gptel--handle-pre-insert gptel--handle-post-insert))
    (unless (advice-member-p #'gptel-runner-gptel--handle-at-marker handler)
      (advice-add handler :around #'gptel-runner-gptel--handle-at-marker)))
  (unless (advice-member-p #'gptel-runner-gptel--before-realize-query 'gptel--realize-query)
    (advice-add 'gptel--realize-query :before #'gptel-runner-gptel--before-realize-query))
  ;; Capture history after instruction refresh and tool ID normalization.
  (unless (advice-member-p #'gptel-runner-gptel--checkpoint-send 'gptel--handle-wait)
    (advice-add 'gptel--handle-wait :before #'gptel-runner-gptel--checkpoint-send
                '((depth . 95))))
  (unless (advice-member-p #'gptel-runner-gptel--parse-response 'gptel--parse-response)
    (advice-add 'gptel--parse-response :around #'gptel-runner-gptel--parse-response))
  (unless (advice-member-p #'gptel-runner-gptel--inspect-stream 'gptel-curl--parse-stream)
    (advice-add 'gptel-curl--parse-stream :before #'gptel-runner-gptel--inspect-stream))
  (unless (advice-member-p #'gptel-runner-gptel--before-stream-cleanup
                           'gptel-curl--stream-cleanup)
    (advice-add 'gptel-curl--stream-cleanup :before
                #'gptel-runner-gptel--before-stream-cleanup))
  (unless (advice-member-p #'gptel-runner-gptel--admit-agent-request 'gptel--realize-query)
    ;; After agent policy capture (-90), before runner communication tools.
    (advice-add 'gptel--realize-query :before-while #'gptel-runner-gptel--admit-agent-request
                '((depth . -50))))
  (unless (advice-member-p #'gptel-runner-gptel--around-send 'gptel-send)
    (advice-add 'gptel-send :around #'gptel-runner-gptel--around-send))
  (unless (advice-member-p #'gptel-runner-gptel--track-send 'gptel-request)
    (advice-add 'gptel-request :around #'gptel-runner-gptel--track-send))
  (unless (advice-member-p #'gptel-runner-gptel--around-abort 'gptel-abort)
    ;; Identify the managed call before Agent can abort it and expose a sibling.
    (advice-add 'gptel-abort :around #'gptel-runner-gptel--around-abort
                '((depth . -100))))
  (unless (advice-member-p #'gptel-runner-gptel--dispatch-tools 'gptel--handle-tool-use)
    (advice-add 'gptel--handle-tool-use :around #'gptel-runner-gptel--dispatch-tools
                '((depth . -100))))
  (unless (advice-member-p #'gptel-runner-gptel--around-accept-tool-calls
                           'gptel--accept-tool-calls)
    ;; Preserve any policy and supervision wrappers applied to edited tools.
    (advice-add 'gptel--accept-tool-calls :around
                #'gptel-runner-gptel--around-accept-tool-calls '((depth . 100))))
  ;; Surround gptel-agent's supervision and display handlers.  Registration
  ;; needs both the owner they identify and the finished native preview.
  (unless (advice-member-p #'gptel-runner-gptel--display-tool-calls 'gptel--display-tool-calls)
    (advice-add 'gptel--display-tool-calls :around #'gptel-runner-gptel--display-tool-calls
                '((depth . -100)))))

(with-eval-after-load 'gptel
  (gptel-runner-gptel-install-abort-advice))

(with-eval-after-load 'gptel-inline
  (advice-add 'gptel-inline-send :before #'gptel-runner-gptel--before-inline-send))

(with-eval-after-load 'gptel-agent-tools
  (add-hook 'gptel-agent-child-buffer-functions #'gptel-runner-store-track-child))

(unless gptel-runner-default-driver
  (setq gptel-runner-default-driver (gptel-runner-gptel-driver-create)))

(defcustom gptel-runner-network-inactivity-timeout 180
  "Seconds without incoming provider data before stopping a request.
The timer starts with each runner-owned transport, even before headers
arrive.  Tool execution, approvals and retry delays do not count.
The normal retry policy and request budget still apply.  Set to nil to
disable this check."
  :type '(choice (const :tag "Disabled" nil) (number :tag "Seconds"))
  :group 'gptel-runner)

(defun gptel-runner-gptel--stop-watchdog (info)
  "Disarm the inactivity timer for the current transport in INFO."
  (when-let* ((timer (plist-get info :runner-watchdog)))
    (plist-put info :runner-watchdog nil)
    (cancel-timer timer)))

(defun gptel-runner-gptel--network-stalled (fsm timeout)
  "Stop FSM's transport after TIMEOUT seconds and enter normal error handling."
  (let* ((info (gptel-fsm-info fsm))
         (call (plist-get info :context))
         (generation (gptel-runner-call-generation call))
         (callback (plist-get info :callback)))
    (when-let* ((delay (gptel-runner-gptel--transport-retry-after fsm)))
      (plist-put info :retry-after delay))
    ;; URL cancellation replaces the callback with ignore.  Cleanup hooks
    ;; can also cancel the entire call, in which case leave it disarmed.
    (gptel-runner-gptel--detach-transport fsm)
    (when (and (eq fsm (gptel-runner-call-fsm call))
               (= generation (gptel-runner-call-generation call))
               (not (plist-get info :runner-retired))
               (memq (gptel-fsm-state fsm) '(WAIT TYPE)))
      (plist-put info :callback callback)
      (unless (plist-get info :error)
        (plist-put info :runner-network-timeout timeout)
        (plist-put info :error (format "No provider data for %g seconds" timeout)))
      (gptel--fsm-transition fsm 'ERRS))))

(defun gptel-runner-gptel--watch-network (fsm)
  "Watch FSM's registered curl or URL response buffer for inactivity."
  (when-let* ((timeout gptel-runner-network-inactivity-timeout)
              ((and (numberp timeout) (> timeout 0)))
              (info (gptel-fsm-info fsm))
              ((and (plist-get info :runner-request-managed)
                    (not (plist-get info :runner-retired))
                    (not (plist-get info :runner-watchdog))
                    (memq (gptel-fsm-state fsm) '(WAIT TYPE))))
              (call (plist-get info :context))
              (generation (gptel-runner-call-generation call))
              (entry (cl-find fsm gptel--request-alist :key #'cadr))
              ((functionp (cddr entry)))
              (handle (car entry))
              (buffer (if (processp handle) (process-buffer handle) handle))
              ((buffer-live-p buffer)))
    (let ((last-input (float-time)))
      ;; Both transports insert raw bytes here, including headers and chunks
      ;; that produce no model callback.  Avoid allocating a timer per chunk.
      (with-current-buffer buffer
        (add-hook 'after-change-functions
                  (lambda (&rest _) (setq last-input (float-time))) nil t))
      (cl-labels
          ((arm (delay)
             (let (timer)
               (setq timer (run-at-time delay nil (lambda () (check timer))))
               (plist-put info :runner-watchdog timer)))
           (check (timer)
             (when (eq timer (plist-get info :runner-watchdog))
               (plist-put info :runner-watchdog nil)
               (when (and (eq entry (assq handle gptel--request-alist))
                          (not (plist-get info :runner-retired))
                          (eq fsm (gptel-runner-call-fsm call))
                          (= generation (gptel-runner-call-generation call))
                          (memq (gptel-fsm-state fsm) '(WAIT TYPE)))
                 ;; A supervised child can ask for approval while the
                 ;; parent already has another network request in flight.
                 (when (memq (gptel-runner-call-state call)
                             '(waiting-tool waiting-confirmation))
                   (setq last-input (float-time)))
                 (let ((left (- (+ last-input timeout) (float-time))))
                   (if (> left 0) (arm left)
                     (gptel-runner-gptel--network-stalled fsm timeout)))))))
        (arm timeout)))))

(defcustom gptel-runner-stream-whitespace-limit 4096
  "Stop a streamed tool argument after this many consecutive blanks.
Only JSON whitespace outside strings in unfinished Responses API
arguments counts.  A stopped request uses the normal retry policy.
Set to nil to disable this check."
  :type '(choice (const :tag "Disabled" nil) (integer :tag "Characters"))
  :group 'gptel-runner)

(defun gptel-runner-gptel--stream-whitespace-detector (limit)
  "Return a function checking unfinished tool arguments against LIMIT.
The Responses parser prepends deltas to a list and clears the list
between arguments.  Read only the new prefix in wire order, keeping
quote and escape state across chunks."
  (let (previous quoted escaped (blanks 0))
    (lambda (parts)
      (let ((tail parts) deltas)
        (while (and (consp tail) (not (eq tail previous)))
          (push (pop tail) deltas))
        ;; A call can finish and another start in the same filter pass.
        (unless (eq tail previous)
          (setq quoted nil escaped nil blanks 0))
        (setq previous parts)
        (dolist (delta deltas)
          (when (stringp delta)
            (cl-loop for char across delta do
                     (cond
                      (escaped (setq escaped nil))
                      ((eq char ?\") (setq quoted (not quoted) blanks 0))
                      (quoted (setq escaped (eq char ?\\)))
                      ((memq char '(?\s ?\t ?\n ?\r)) (cl-incf blanks))
                      (t (setq blanks 0))))))
        (>= blanks limit)))))

(defun gptel-runner-gptel--watch-stream (fsm)
  "Watch FSM's own curl filter for stalled Responses tool arguments."
  (when-let* ((limit gptel-runner-stream-whitespace-limit)
              ((and (integerp limit) (> limit 0)))
              (info (gptel-fsm-info fsm))
              ((and (plist-get info :runner-request-managed)
                    (plist-get info :stream)
                    (vectorp (plist-get (plist-get info :data) :input))))
              (call (plist-get info :context))
              ((gptel-runner-call-p call))
              (entry (cl-find fsm gptel--request-alist :key #'cadr))
              (process (car entry))
              ((and (processp process) (functionp (cddr entry))
                    (not (process-get process 'gptel-runner-stream-guard))))
              (filter (process-filter process))
              ((functionp filter)))
    (let ((stalled (gptel-runner-gptel--stream-whitespace-detector limit))
          (generation (gptel-runner-call-generation call))
          (uuid (plist-get info :uuid)))
      (cl-labels ((owned-p ()
                    (and (eq fsm (gptel-runner-call-fsm call))
                         (= generation (gptel-runner-call-generation call))
                         (eq uuid (plist-get (gptel-fsm-info fsm) :uuid))
                         (memq (gptel-fsm-state fsm) '(WAIT TYPE))))
                  (current-p ()
                    (and (owned-p)
                         (eq entry (assq process gptel--request-alist)))))
        (process-put process 'gptel-runner-stream-guard t)
        (set-process-filter
         process
         (lambda (proc output)
           (when (and (eq proc process) (current-p))
             (funcall filter proc output)
             ;; Native callbacks can synchronously cancel or replace this send.
             (when-let* (((current-p)) ((eq (gptel-fsm-state fsm) 'TYPE))
                         (info (gptel-fsm-info fsm))
                         ((not (plist-get info :error)))
                         ((not (plist-get info :stop-reason)))
                         ((funcall stalled (plist-get info :partial_json))))
               ;; Detach this transport before cleanup.  A buffer-wide abort
               ;; would cancel the call and could stop a different request.
               (setq gptel--request-alist (delq entry gptel--request-alist))
               (set-process-sentinel proc #'ignore)
               (set-process-filter proc #'ignore)
               (plist-put info :runner-stream-stalled t)
               (plist-put info :status "Stalled tool arguments")
               (plist-put info :error
                          (format "Tool arguments stalled after %d whitespace characters"
                                  limit))
               (ignore-error (error quit) (funcall (cddr entry)))
               (when (process-live-p proc) (delete-process proc))
               ;; Cleanup can run buffer hooks, including user cancellation.
               (when (owned-p) (gptel--fsm-transition fsm 'ERRS))))))))))

(provide 'gptel-runner-gptel)
;;; gptel-runner-gptel.el ends here
