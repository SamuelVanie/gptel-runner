;;; gptel-runner-store.el --- Durable snapshots for gptel-runner -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Versioned execution checkpoints and node chats for named workflows.  Automatic
;; checkpoints have a bounded debounce.  Serialization and verification run
;; in short timer slices so persistence leaves Emacs responsive.  Snapshots
;; contain the execution cursor and one native session per visited agent node.
;; Archived conversations become ordinary chat buffers on first visit.

;;; Code:

(require 'cl-lib)
(require 'gptel-runner-core)
(require 'gptel-runner-flow)

(autoload 'gptel-runner-gptel-chat-text "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-chat-state "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-chat-from-text "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-chat-from-record "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-record-schema "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-agent-chat-from-record "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-save-chat "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-open-chat "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-protected-request "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-supervised-tool-p "gptel-runner-gptel")
(autoload 'gptel-runner-gptel--resolve-chat-tool "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-require-policy "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-detach-clone "gptel-runner-gptel")
(declare-function gptel-runner-gptel-submitted-end "gptel-runner-gptel")
(declare-function gptel-runner-gptel-rendered-end "gptel-runner-gptel")
(declare-function gptel-runner-gptel-restore-submitted-end "gptel-runner-gptel")
(declare-function gptel-runner-gptel-skip-interrupted-feedback "gptel-runner-gptel")
(declare-function gptel-runner-gptel-manual-feedback-p "gptel-runner-gptel")
(autoload 'gptel-runner-gptel-restore-preset-directive "gptel-runner-gptel")

(declare-function gptel-agent-session-buffer-record "gptel-agent-session")
(declare-function gptel-agent-session-write-record "gptel-agent-session")

(defvar gptel-mode)
(defvar gptel-tools)
(defvar gptel-use-tools)
(defvar gptel-agent--child-chat-p)
(defvar gptel-agent-instructions-context-paths)

(defgroup gptel-runner-store nil
  "Persistent snapshots for gptel-runner."
  :group 'gptel-runner)

(defcustom gptel-runner-snapshot-directory
  (expand-file-name "gptel-runner/snapshots/" user-emacs-directory)
  "Directory in which durable runner snapshots are stored."
  :type 'directory)

(defcustom gptel-runner-checkpoint-delay 5.0
  "Seconds of inactivity before an automatic checkpoint starts.
Edits reset this delay up to `gptel-runner-checkpoint-max-delay'.
Run start, completed nodes, pauses, terminal transitions and explicit
saves bypass the delay, but their writes are still asynchronous."
  :type 'number)

(defcustom gptel-runner-checkpoint-max-delay 30.0
  "Maximum seconds to debounce a checkpoint after the first unsaved edit.
If another write is in progress, the next one waits for it to finish."
  :type 'number)

(defconst gptel-runner-store--retry-delays '(1 2 4 8 16 30)
  "Delays in seconds for consecutive automatic retries of failed file I/O.")

(defconst gptel-runner-snapshot-version 4
  "Current on-disk runner snapshot format version.")

(defconst gptel-runner-store--slice-seconds 0.01
  "Approximate maximum serialization time in one event-loop slice.")

(defconst gptel-runner-store--chunk-bytes (* 256 1024)
  "Approximate maximum buffered output before a snapshot write.")

(cl-defstruct (gptel-runner-store--token
               (:constructor gptel-runner-store--token-create))
  "One snapshot VALUE and the CONTEXT used for serialization errors."
  value context)

(cl-defstruct (gptel-runner-store--writer
               (:constructor gptel-runner-store--writer-create))
  "Incremental writer state for one snapshot generation."
  revision file temporary tokens parts (part-bytes 0) notify
  (bytes 0) checks)

(cl-defstruct (gptel-runner-store--coordinator
               (:constructor gptel-runner-store--coordinator-create))
  "Save coordination state belonging to one runner RUN."
  run file (revision 0) (saved-revision 0) (state 'clean)
  timer writer error deadline due (retries 0) notify)

(defvar gptel-runner-store--coordinators (make-hash-table :test #'eq)
  "Save coordinators indexed by live run object.")

(defvar-local gptel-runner-store--child-run nil
  "Run that owns this delegated chat or worker transcript.")
(defvar-local gptel-runner-store--child-id nil
  "Identifier of this transcript in its owning run.")
(dolist (symbol '(gptel-runner-store--child-run gptel-runner-store--child-id))
  (put symbol 'permanent-local t))

(defun gptel-runner-store--indirect-chat-changed (&rest _)
  "Checkpoint the base chat after an explicitly unlocked indirect view edit."
  (when-let* ((base (buffer-base-buffer)) ((buffer-live-p base)))
    (with-current-buffer base
      (gptel-runner-store--chat-changed)
      (gptel-runner-store--child-changed))))

(put 'gptel-runner-store--indirect-chat-changed 'permanent-local-hook t)

(defun gptel-runner-store--install-indirect-hooks ()
  "Keep shared transcript edits connected to the base chat's persistence."
  (when (buffer-base-buffer)
    (add-hook 'after-change-functions
              #'gptel-runner-store--indirect-chat-changed nil t)
    (add-hook 'after-change-major-mode-hook
              #'gptel-runner-store--install-indirect-hooks nil t)))

(put 'gptel-runner-store--install-indirect-hooks 'permanent-local-hook t)

(defun gptel-runner-store--clone-chat ()
  "Detach a cloned node or child chat from its source's live ownership."
  (when (eq buffer-read-only 'gptel-runner-store-view)
    (setq buffer-read-only t)) ; An inherited lock belongs to the source.
  (when (or gptel-runner--call gptel-runner-store--child-run
            (memq #'gptel-runner-store--indirect-chat-changed after-change-functions))
    ;; Never cancel requests or move shared markers: they still belong to
    ;; the source buffer.  Permanent locals also need explicit detachment.
    (dolist (variable '(gptel-runner--call
                        gptel-runner-store--child-run gptel-runner-store--child-id))
      (when (local-variable-p variable)
        (set variable nil)))
    ;; clone-buffer copies local values shallowly, including hook lists.
    (dolist (entry '((after-change-functions
                     gptel-runner-store--chat-changed gptel-runner-store--child-changed
                     gptel-runner-store--indirect-chat-changed)
                    (after-change-major-mode-hook gptel-runner-store--install-chat-hooks
                                                  gptel-runner-store--install-indirect-hooks)
                    (kill-buffer-query-functions gptel-runner-store--allow-chat-kill-p)
                    (kill-buffer-hook gptel-runner-store--close-chat
                     gptel-runner-store--close-child)))
      (when (local-variable-p (car entry))
        (set (car entry) (copy-sequence (symbol-value (car entry))))
        (dolist (function (cdr entry))
          (remove-hook (car entry) function t))))
    (gptel-runner-gptel-detach-clone)
    (when (buffer-base-buffer)
      ;; A shared transcript has one runtime owner.  Allow deliberate edits
      ;; after unlocking the view, while keeping persistence with that owner.
      (unless buffer-read-only (setq buffer-read-only 'gptel-runner-store-view))
      (gptel-runner-store--install-indirect-hooks))))

;; Run after gptel-agent's request cleanup (-90), before its session hook (0)
;; decides whether this independent clone can be persisted as an ordinary chat.
(add-hook 'clone-buffer-hook #'gptel-runner-store--clone-chat -80)
(add-hook 'clone-indirect-buffer-hook #'gptel-runner-store--clone-chat -80)

(defun gptel-runner-store--inline-prompt (prompt)
  "Release the runner's view lock on the completed inline PROMPT."
  (when (and (buffer-live-p prompt)
             (eq (buffer-local-value 'buffer-read-only prompt) 'gptel-runner-store-view))
    (with-current-buffer prompt (setq buffer-read-only nil)))
  prompt)

;; gptel-inline identifies its prompt after the clone hook has detached
;; ownership.  Editing here still checkpoints the owning base chat.
(with-eval-after-load 'gptel-inline
  (advice-add 'gptel-inline :filter-return #'gptel-runner-store--inline-prompt))

(defun gptel-runner-store--agent-sessions-p ()
  "Whether agent sessions support records under independent host ownership."
  (and (featurep 'gptel-agent-session)
       (default-boundp 'gptel-agent-session-managed-externally)
       (cl-every #'fboundp '(gptel-agent-session-buffer-record
                             gptel-agent-session-buffer-from-record
                             gptel-agent-session-write-record))))

(defun gptel-runner-store--require-agent-sessions ()
  "Load the session support needed by an agent-specific chat."
  (unless (and (require 'gptel-agent nil t)
               (gptel-runner-store--agent-sessions-p))
    (user-error "This chat requires gptel-agent with externally managed session support")))

(defconst gptel-runner-store--agent-settings
  '(gptel-agent--current-agent gptel-agent--enabled-agents
    gptel-agent--enabled-skills gptel-agent--todos)
  "Settings whose non-nil values belong to an agent session.")

(defun gptel-runner-store--agent-record-p (record)
  "Whether legacy RECORD has state that requires the agent reader."
  (let ((settings (plist-get record :settings)))
    (or (plist-get record :family-id)
        (plist-get record :draft)
        (alist-get 'gptel-agent-tool-policy settings)
        (alist-get 'gptel-agent-policy--inherited settings)
        (cl-some (lambda (key) (alist-get key settings)) gptel-runner-store--agent-settings)
        (and (alist-get 'gptel-use-tools settings t)
             (cl-some #'gptel-runner-gptel-supervised-tool-p (plist-get record :tools))))))

(defconst gptel-runner-store--agent-export-settings
  (append gptel-runner-store--agent-settings
          '(gptel-agent-tool-policy gptel-agent-policy--inherited
            gptel-agent--family-id gptel-agent--dedicated-chat-p
            gptel-agent-session--title gptel-agent-session--sent-end
            gptel-agent-discussion--draft-start))
  "Agent settings and markers that can change without a transcript edit.")

(defun gptel-runner-store--chat-stamp (chat child)
  "Return a comparable snapshot of CHAT's export inputs for a node or CHILD."
  (if (not (buffer-live-p chat)) chat
    (with-current-buffer chat
      (list chat (buffer-modified-tick)
            ;; Non-discussion children export only their widened text.
            (when (or (null child) (eq (plist-get child :kind) 'discussion))
              (gptel-runner--copy-data
               (list (point-min) (point-max) (point) (buffer-name) major-mode default-directory
                     (gptel-runner-gptel-chat-state
                      gptel-runner-store--agent-export-settings))))))))

(defun gptel-runner-store--archive (buffer)
  "Capture BUFFER with gptel alone unless it needs agent session state."
  (with-current-buffer buffer
    (let* ((fsm (gptel-runner-gptel-protected-request buffer))
           (policy (or fsm (bound-and-true-p gptel-agent-tool-policy)
                       (bound-and-true-p gptel-agent-policy--inherited)))
           (agent-setting (cl-some (lambda (key) (and (boundp key) (symbol-value key) key))
                                   gptel-runner-store--agent-settings))
           (discussion (eq (plist-get (gptel-runner-store--child-owner) :kind) 'discussion)))
      (when policy (gptel-runner-gptel-require-policy))
      (cond
       ((and (or discussion policy agent-setting (bound-and-true-p gptel-agent--family-id)
                 (bound-and-true-p gptel-agent-discussion--draft-start)
                 (and (bound-and-true-p gptel-use-tools)
                      (cl-some #'gptel-runner-gptel-supervised-tool-p
                               (bound-and-true-p gptel-tools))))
             (gptel-runner-store--agent-sessions-p))
        ;; A major-mode change can disable gptel-mode on an owned chat.
        (let* ((gptel-mode (or (bound-and-true-p gptel-mode) discussion
                               (and (gptel-runner-store--chat-owner) t)))
               (record (if fsm (gptel-agent-session-buffer-record buffer fsm)
                         (gptel-agent-session-buffer-record buffer))))
          (cons 'gptel-agent (gptel-runner-gptel-record-schema buffer record))))
       (agent-setting (user-error "Saving %s requires gptel-agent session support" agent-setting))
       ;; Older hosts can still archive a supervised transcript or policy
       ;; ceiling using the native representation.
       (t (cons 'gptel (gptel-runner-gptel-chat-text buffer)))))))

(defun gptel-runner-store--open-agent-record (record &optional external call)
  "Open RECORD under EXTERNAL ownership for CALL.
An EXTERNAL value of `child' identifies a delegated discussion."
  (let* ((data (and call (gptel-runner-call-driver-data call)))
         (preset (and call (gptel-runner-agent-preset (gptel-runner-call-agent call))))
         (submitted (plist-get data :submitted-end))
         (rendered (plist-get data :rendered-end))
         (settings (plist-get record :settings)))
    (if (or (eq external 'child) (gptel-runner-store--agent-record-p record))
        (progn
          (gptel-runner-store--require-agent-sessions)
          (when (or (alist-get 'gptel-agent-tool-policy settings)
                    (alist-get 'gptel-agent-policy--inherited settings))
            (gptel-runner-gptel-require-policy))
          ;; The agent reader normally warns and drops a missing tool.
          ;; A missing delegation tool changes workflow behavior.
          (when (alist-get 'gptel-use-tools settings t)
            (setq record
                  (plist-put (copy-sequence record) :tools
                             (cl-loop for ref in (plist-get record :tools)
                                      if (gptel-runner-gptel-supervised-tool-p ref)
                                      collect (progn
                                                (gptel-runner-gptel--resolve-chat-tool ref t)
                                                (if (stringp ref) (list "gptel-agent" ref) ref))
                                      else collect ref))))
          (let ((buffer (gptel-runner-gptel-agent-chat-from-record record external)))
            (when call
              (gptel-runner-gptel-restore-preset-directive buffer preset settings)
              (gptel-runner-gptel-restore-submitted-end buffer submitted rendered))
            buffer))
      (gptel-runner-gptel-chat-from-record
       record external submitted rendered preset (and call (gptel-runner-call-workspace call))))))

(defun gptel-runner-store--text-buffer (text name)
  "Open a read-only worker transcript containing TEXT in a new buffer NAME."
  (with-current-buffer (generate-new-buffer name)
    (insert (substring-no-properties text))
    (goto-char (point-min))
    (special-mode)
    (set-buffer-modified-p nil)
    (current-buffer)))

(defun gptel-runner-store--read-agent-export (file)
  "Read the header and standalone v1 agent record in local FILE as data."
  (when (file-remote-p file) (user-error "Session storage must be local"))
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-emacs) (read-circle nil))
      (insert-file-contents file)
      (goto-char (point-min))
      (let ((header (read (current-buffer)))
            (record (read (current-buffer))))
        (unless (and (equal (plist-get header :version) 1)
                     (equal (plist-get record :version) 1)
                     (equal (plist-get header :id) (plist-get record :id))
                     (stringp (plist-get record :name)))
          (user-error "Invalid or unsupported agent chat export %s" file))
        record))))

(defun gptel-runner-store--export-agent-record (record file)
  "Write detached agent RECORD to FILE, retaining its registered tool names."
  (if (gptel-runner-store--agent-record-p record)
      (progn
        (gptel-runner-store--require-agent-sessions)
        (gptel-agent-session-write-record record file))
    ;; Re-publishing a closed ordinary v1 archive needs no agent package.
    ;; Keep the original record even if a saved backend or tool is unavailable.
    (when (file-remote-p file) (user-error "Session storage must be local"))
    (let ((header (list :version 1 :id nil :parent nil
                        :name (truncate-string-to-width (plist-get record :name) 160)
                        :updated (plist-get record :updated)))
          (print-length nil) (print-level nil) (print-circle nil)
          (print-escape-newlines t) (print-escape-control-characters t))
      (gptel-runner-gptel-save-chat
       (concat (prin1-to-string header) "\n" (prin1-to-string record) "\n") file)))
  'gptel-agent)

(defun gptel-runner-store-export-chat (chat file)
  "Save live or archived CHAT to FILE and return its native format."
  (pcase chat
    (`(transcript . ,text) (gptel-runner-gptel-save-chat text file) 'transcript)
    (`(gptel-agent . ,record) (gptel-runner-store--export-agent-record record file))
    (`(gptel . ,text) (gptel-runner-gptel-save-chat text file) 'gptel)
    (_ (gptel-runner-store-export-chat (gptel-runner-store--archive chat) file))))

(defun gptel-runner-store-open-chat (file format)
  "Open FILE in FORMAT as a fresh, independently editable chat."
  (pcase format
    ('gptel-agent (gptel-runner-store--open-agent-record
                   (gptel-runner-store--read-agent-export file)))
    ('transcript (with-temp-buffer
                   (insert-file-contents file)
                   (gptel-runner-store--text-buffer
                    (buffer-string) "*gptel-runner child transcript*")))
    ('gptel (gptel-runner-gptel-open-chat file))
    (_ (user-error "Unknown runner chat format %S" format))))

(defun gptel-runner-store--chat-changed (&rest _)
  "Queue a checkpoint for the current chat when its run is persistent."
  (when-let* ((call (gptel-runner-store--chat-owner)))
    (gptel-runner--checkpoint (gptel-runner-call-run call))))

(defun gptel-runner-store--chat-owner ()
  "Return the call whose run owns the current node chat, if any."
  (when-let* ((call (gptel-runner--buffer-call))
              (run (gptel-runner-call-run call))
              (id (gptel-runner-node-id (gptel-runner-call-node call)))
              ((eq (current-buffer) (gethash id (gptel-runner-run-chats run)))))
    call))

(defun gptel-runner-store--allow-chat-kill-p ()
  "Allow killing this chat once its run has finished or released it."
  (if-let* ((call (gptel-runner-store--chat-owner))
            (run (gptel-runner-call-run call))
            ((eq run (gptel-runner-find-run (gptel-runner-run-id run))))
            ((not (gptel-runner--run-terminal-p run))))
      (progn
        (message "Bury this node chat to hide it. Use ? in the runner dashboard to pause or abort.")
        nil)
    t))

(defun gptel-runner-store--close-chat ()
  "Retain a session record when a node conversation is closed."
  (when-let* ((call (gptel-runner-store--chat-owner))
              (run (gptel-runner-call-run call))
              (id (gptel-runner-node-id (gptel-runner-call-node call))))
    (when (gptel-runner--pausable-call-p call)
      (gptel-runner-pause-call call 'chat-closed))
    (setf (gptel-runner-call-driver-data call)
          (plist-put (plist-put (gptel-runner-call-driver-data call) :submitted-end
                                (gptel-runner-gptel-submitted-end (current-buffer)))
                     :rendered-end (gptel-runner-gptel-rendered-end (current-buffer))))
    (puthash id (gptel-runner-store--archive (current-buffer))
             (gptel-runner-run-chats run))
    (gptel-runner--checkpoint run)))

(defun gptel-runner-store--install-chat-hooks ()
  "Restore instruction paths and lifecycle hooks for the current node chat."
  (when-let* ((call (gptel-runner-store--chat-owner)))
    ;; Opening an archive or switching major mode recreates the buffer locals.
    (when (default-boundp 'gptel-agent-instructions-context-paths)
      (setq-local gptel-agent-instructions-context-paths
                  (gptel-runner--context-file-paths call)))
    ;; Reinstall after changing modes too: Emacs can retain a permanent
    ;; after-change function without activating it until the hook is read.
    (add-hook 'after-change-functions #'gptel-runner-store--chat-changed nil t)
    (add-hook 'kill-buffer-query-functions #'gptel-runner-store--allow-chat-kill-p -90 t)
    (add-hook 'kill-buffer-hook #'gptel-runner-store--close-chat nil t)
    (add-hook 'after-change-major-mode-hook #'gptel-runner-store--install-chat-hooks nil t)))

(dolist (function '(gptel-runner-store--install-chat-hooks
                    gptel-runner-store--chat-changed
                    gptel-runner-store--allow-chat-kill-p
                    gptel-runner-store--close-chat))
  (put function 'permanent-local-hook t))

(defun gptel-runner-store-track-chat (call buffer)
  "Associate CALL with its node's ordinary gptel BUFFER and return BUFFER."
  (setf (gptel-runner-call-buffer call) buffer)
  (puthash (gptel-runner-node-id (gptel-runner-call-node call)) buffer
           (gptel-runner-run-chats (gptel-runner-call-run call)))
  (with-current-buffer buffer
    (setq-local gptel-runner--call call)
    (gptel-runner-store--install-chat-hooks))
  buffer)

(defun gptel-runner-node-buffer (run node)
  "Return the chat for NODE in RUN, restoring it on demand.
NODE is a workflow node or its ID.  Return nil before the first chat turn
and for nodes that execute without a gptel conversation."
  (let* ((id (if (gptel-runner-node-p node) (gptel-runner-node-id node)
               (gptel-runner-node-id (gptel-runner--resolve-node run node))))
         (chat (gethash id (gptel-runner-run-chats run))))
    (cond
     ((buffer-live-p chat) chat)
     ((consp chat)
      (let ((call (cl-find-if
                   (lambda (c)
                     (and (equal id (gptel-runner-node-id (gptel-runner-call-node c)))
                          (or (gptel-runner-call-buffer c)
                              (plist-get (gptel-runner-call-driver-data c) :restored))))
                   (gptel-runner-run-calls run) :from-end t))
            buffer)
        (unless call (error "No call owns chat for node %S" id))
        (pcase (car chat)
          ('gptel-agent
           (setq buffer (gptel-runner-store--open-agent-record (cdr chat) t call)))
          ('gptel (setq buffer (gptel-runner-gptel-chat-from-text
                                (cdr chat) t
                                (gptel-runner-agent-preset (gptel-runner-call-agent call))
                                (gptel-runner-call-workspace call))))
          (_ (user-error "Unknown saved chat format %S" (car chat))))
        ;; Native chats carry their own prompt boundary.  Agent chats take
        ;; it from the call.  Advance it only after the reader has run.
        (when (plist-get (gptel-runner-call-driver-data call) :feedback-interrupted)
          (gptel-runner-gptel-skip-interrupted-feedback buffer)
          (setf (gptel-runner-call-driver-data call)
                (plist-put (gptel-runner-call-driver-data call) :feedback-interrupted nil)))
        (with-current-buffer buffer
          (setq-local default-directory (gptel-runner-call-workspace call)))
        (gptel-runner-store-track-chat call buffer))))))

(defun gptel-runner-call-chat-buffer (call)
  "Return CALL's node conversation, reopening a saved chat if necessary."
  (or (and (buffer-live-p (gptel-runner-call-buffer call))
           (gptel-runner-call-buffer call))
      (gptel-runner-node-buffer (gptel-runner-call-run call)
                                (gptel-runner-call-node call))))

(defun gptel-runner-store--child-archive (record)
  "Return the detached transcript for live or archived child RECORD."
  (let ((chat (plist-get record :chat)))
    (if (not (buffer-live-p chat)) chat
      (with-current-buffer chat
        (if (eq (plist-get record :kind) 'discussion)
            (gptel-runner-store--archive chat)
          (save-restriction
            (widen)
            (cons 'transcript (buffer-substring-no-properties (point-min) (point-max)))))))))

(defun gptel-runner-store--child-owner (&optional buffer)
  "Return the child record owned by BUFFER, defaulting to the current buffer."
  (let ((buffer (or buffer (current-buffer))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when-let* ((run gptel-runner-store--child-run)
                    (record (gethash gptel-runner-store--child-id
                                     (gptel-runner-run-child-chats run)))
                    ((eq (plist-get record :chat) buffer)))
          record)))))

(defun gptel-runner-store--child-changed (&rest _)
  "Queue a runner checkpoint after the child transcript changes."
  (when (gptel-runner-store--child-owner)
    (gptel-runner--checkpoint gptel-runner-store--child-run)))

(defun gptel-runner-store--close-child ()
  "Capture the complete child transcript before its buffer disappears."
  (when-let* ((record (gptel-runner-store--child-owner)))
    (setf (plist-get record :name) (buffer-name)
          (plist-get record :chat) (gptel-runner-store--child-archive record))
    (gptel-runner--checkpoint gptel-runner-store--child-run)))

(dolist (function '(gptel-runner-store--child-changed gptel-runner-store--close-child))
  (put function 'permanent-local-hook t))

(defun gptel-runner-store--attach-child (run record buffer)
  "Attach BUFFER to its RECORD in RUN for runner-only checkpointing."
  (setf (plist-get record :chat) buffer)
  (with-current-buffer buffer
    (setq-local gptel-runner-store--child-run run
                gptel-runner-store--child-id (plist-get record :id))
    ;; Native gptel archives rely on the enclosing run for child identity.
    (when (eq (plist-get record :kind) 'discussion)
      (setq-local gptel-agent--child-chat-p t))
    (add-hook 'after-change-functions #'gptel-runner-store--child-changed nil t)
    (add-hook 'kill-buffer-hook #'gptel-runner-store--close-child 90 t))
  buffer)

(defun gptel-runner-store-track-child (parent child kind)
  "Register CHILD of PARENT as KIND in the parent's runner session, if any."
  (let* ((call (gptel-runner--buffer-call parent))
         (owner (gptel-runner-store--child-owner parent))
         (run (or (and call (gptel-runner-call-run call))
                  (and owner (buffer-local-value 'gptel-runner-store--child-run parent)))))
    (when (and run (not (buffer-local-value 'gptel-runner-store--child-id child)))
      (let* ((children (gptel-runner-run-child-chats run))
             (parent-id (buffer-local-value 'gptel-runner-store--child-id parent))
             (id (gptel-runner--id "child"))
             (record (list :id id :kind kind :name (buffer-name child)
                           :node (if owner (plist-get owner :node)
                                   (gptel-runner-node-id (gptel-runner-call-node call)))
                           :call (if owner (plist-get owner :call) (gptel-runner-call-id call))
                           :parent-id parent-id :chat child)))
        (puthash id record children)
        (gptel-runner-store--attach-child run record child)
        (gptel-runner--checkpoint run)))))

(defun gptel-runner-child-buffer (run id)
  "Return child transcript ID in RUN, restoring its buffer on first visit."
  (let ((record (or (gethash id (gptel-runner-run-child-chats run))
                    (user-error "Unknown child transcript %s" id))))
    (pcase (plist-get record :chat)
      ((and buffer (pred buffer-live-p)) buffer)
      (chat
       (gptel-runner-store--attach-child
        run record
        (pcase chat
          (`(gptel-agent . ,data) (gptel-runner-store--open-agent-record
                                   data (if (eq (plist-get record :kind) 'discussion) 'child t)))
          (`(gptel . ,text) (gptel-runner-gptel-chat-from-text text t))
          (`(transcript . ,text) (gptel-runner-store--text-buffer text (plist-get record :name)))
          (_ (user-error "Unknown child transcript format"))))))))

(defun gptel-runner-store--alist-hash (alist)
  "Return an equal hash table populated from ALIST."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (entry alist table)
      (puthash (car entry) (cdr entry) table))))

(defun gptel-runner-store--default-file (run)
  "Return the default snapshot filename for RUN."
  (expand-file-name
   (concat (replace-regexp-in-string
            "[^[:alnum:]_.-]" "_" (gptel-runner-run-id run))
           ".snapshot.el")
   gptel-runner-snapshot-directory))

(defun gptel-runner-store--validate-run (run)
  "Validate that RUN can be queued for persistent storage."
  (unless (gptel-runner-run-p run)
    (user-error "Not a gptel-runner run: %S" run))
  (unless (gptel-runner-workflow-name (gptel-runner-run-workflow run))
    (user-error "Persistent runs require a named workflow")))

(defun gptel-runner-store--table-entries (table)
  "Return a shallow alist snapshot of hash TABLE."
  (let (entries)
    (maphash (lambda (key value) (push (cons key value) entries)) table)
    (nreverse entries)))

(defun gptel-runner-store--duration-remaining (run)
  "Return RUN's duration remaining at snapshot capture time."
  (let ((remaining (gptel-runner-run-duration-remaining run)))
    (if (and (numberp remaining)
             (numberp (gptel-runner-run-active-started-at run)))
        (max 0 (- remaining
                  (- (float-time)
                     (gptel-runner-run-active-started-at run))))
      remaining)))

(defun gptel-runner-store--terminal-data (run)
  "Return a durable classification of RUN's terminal failure."
  (when (eq (gptel-runner-run-state run) 'failed)
    (let ((data (gptel-runner-run-terminal-data run)))
      (cond
       ((and (listp data)
             (memq (plist-get data :type) '(budget iteration-budget)))
        (copy-tree data t))
       ((and (listp data)
             (memq (plist-get data :type) '(elisp-error elisp-timeout)))
        (list :type (plist-get data :type)))
       (t '(:type other))))))

(defun gptel-runner-store--chat-position (call key accessor)
  "Read CALL's chat position with ACCESSOR, or use its saved value at KEY."
  (let ((buffer (gptel-runner-call-buffer call)))
    (if (and (buffer-live-p buffer)
             (eq (buffer-local-value 'gptel-runner--call buffer) call))
        (funcall accessor buffer)
      (plist-get (gptel-runner-call-driver-data call) key))))

(defun gptel-runner-store--call-record (call)
  "Capture CALL's scheduling metadata for its node's saved chat."
  (list :id (gptel-runner-call-id call)
        :node (gptel-runner-node-id (gptel-runner-call-node call))
        :state (gptel-runner-call-state call)
        :iteration (gptel-runner-call-iteration call)
        :discussion-owner (gptel-runner-call-discussion-owner call)
        :discussion-wait (plist-get (gptel-runner-call-driver-data call) :discussion-wait)
        ;; A restored chat may be checkpointed again before it is opened.
        :feedback-interrupted
        (or (plist-get (gptel-runner-call-driver-data call) :feedback-active)
            (plist-get (gptel-runner-call-driver-data call) :feedback-interrupted)
            (and (fboundp 'gptel-runner-gptel-manual-feedback-p)
                 (gptel-runner-gptel-manual-feedback-p call)))
        :submitted-end (gptel-runner-store--chat-position
                        call :submitted-end #'gptel-runner-gptel-submitted-end)
        :rendered-end (gptel-runner-store--chat-position
                       call :rendered-end #'gptel-runner-gptel-rendered-end)
        :prompt (when-let* ((prompt (gptel-runner-call-prompt call)))
                  (substring-no-properties prompt))
        :result (let ((result (gptel-runner-call-result call)))
                  (if (stringp result) (substring-no-properties result) result))
        :error (gptel-runner-call-error call)
        :started-at (gptel-runner-call-started-at call)
        :finished-at (gptel-runner-call-finished-at call)
        :attempt (gptel-runner-call-request-attempt call)
        :generation (gptel-runner-call-generation call)
        :repair (gptel-runner-call-repair-p call)))

(defun gptel-runner-store--producer-record (call ordinal)
  "Record historical Elisp CALL at ORDINAL among all retained calls.
Only include display metadata.  In particular, do not capture executable
code, arbitrary Elisp return values, timers or pending continuations."
  (list :ordinal ordinal :id (gptel-runner-call-id call)
        :node (gptel-runner-node-id (gptel-runner-call-node call))
        :iteration (gptel-runner-call-iteration call)
        :state (if (gptel-runner--call-terminal-p call)
                   (gptel-runner-call-state call) 'skipped)
        :started-at (gptel-runner-call-started-at call)
        :finished-at (gptel-runner-call-finished-at call)))

(defconst gptel-runner-store--title-prefix ";;; gptel-runner session · "
  "Prefix of the single-line session picker label in saved checkpoints.")

(defun gptel-runner-store-session-title (file)
  "Read FILE's picker label, or return its basename for older checkpoints."
  (or (ignore-errors
        (with-temp-buffer
          (insert-file-contents file nil 0 2048)
          (goto-char (point-min))
          (when (looking-at (regexp-quote gptel-runner-store--title-prefix))
            (buffer-substring-no-properties (match-end 0) (line-end-position)))))
      (file-name-nondirectory file)))

(defun gptel-runner-store--snapshot-tokens (run)
  "Return incremental serialization tokens for a compact snapshot of RUN."
  (let ((budget (gptel-runner-run-budget run)) tokens)
    (cl-labels
        ((literal (text) (push text tokens))
         (value (object context)
           (push (gptel-runner-store--token-create
                  :value object :context context)
                 tokens))
         (table (name object strict)
           (literal (format "\n  :%s (" name))
           (dolist (entry (gptel-runner-store--table-entries object))
             (literal "\n   ")
             (value entry
                    (if strict
                        (format "blackboard entry %S" (car entry))
                      (format "%s entry %S" name (car entry)))))
           (literal ")")))
      (literal (concat
                gptel-runner-store--title-prefix
                (truncate-string-to-width
                 (replace-regexp-in-string
                  "[[:cntrl:][:space:]]+" " "
                  (format "%s · %s · %s  %s"
                          (gptel-runner-workflow-name (gptel-runner-run-workflow run))
                          (gptel-runner-run-state run)
                          (format-time-string "%Y-%m-%d %H:%M")
                          (or (gptel-runner-run-goal run) "")))
                 180 nil nil "…")
                "\n"))
      (literal (format "(:format gptel-runner-snapshot\n :version %d\n :saved-at "
                       gptel-runner-snapshot-version))
      (value (float-time) "save time")
      (literal "\n :run (:id ")
      (value (gptel-runner-run-id run) "run identifier")
      (literal "\n  :workflow ")
      (value (gptel-runner-workflow-name
              (gptel-runner-run-workflow run))
             "workflow name")
      (when-let* ((ids (gptel-runner--generated-node-ids (gptel-runner-run-workflow run))))
        (literal "\n  :generated-node-ids ")
        (value ids "generated workflow node IDs"))
      (literal "\n  :goal ")
      (value (gptel-runner-run-goal run) "run goal")
      (literal "\n  :workspace ")
      (value (gptel-runner-run-workspace run) "workspace")
      (literal "\n  :output-directory ")
      (value (gptel-runner-run-output-directory run) "output directory")
      (literal "\n  :artifacts ")
      (value (copy-tree (gptel-runner-run-artifacts run)) "artifacts")
      (literal "\n  :output-epoch ")
      (value (gptel-runner-run-output-epoch run) "output epoch")
      (literal "\n  :state ")
      (value (gptel-runner-run-state run) "run state")
      (table "blackboard" (gptel-runner-run-blackboard run) t)
      (table "repeat-writes" (gptel-runner-run-repeat-writes run) nil)
      (table "node-states" (gptel-runner-run-node-states run) nil)
      (table "node-outcomes" (gptel-runner-run-node-outcomes run) nil)
      (table "output-undo" (gptel-runner-run-output-undo run) nil)
      (table "discussions" (gptel-runner-run-discussions run) nil)
      (literal "\n  :messages ")
      (value (cl-remove-if-not
              (lambda (event) (memq (gptel-runner-event-type event)
                                    '(node-handoff node-follow-up node-reply)))
              (gptel-runner-run-events run))
             "node messages")
      (literal "\n  :chats (")
      (maphash
       (lambda (id chat)
         (literal "\n   ")
         (value (cons id (if (buffer-live-p chat)
                             (gptel-runner-store--archive chat)
                           chat))
                (format "chat for node %S" id)))
       (gptel-runner-run-chats run))
      (literal ")\n  :child-chats (")
      (maphash
       (lambda (id record)
         (let ((copy (copy-sequence record)))
           (when (buffer-live-p (plist-get record :chat))
             (setf (plist-get copy :name) (buffer-name (plist-get record :chat))))
           (setf (plist-get copy :chat) (gptel-runner-store--child-archive record))
           (literal "\n   ")
           (value (cons id copy) (format "child transcript %s" id))))
       (gptel-runner-run-child-chats run))
      (literal ")\n  :chat-calls (")
      (let ((producers (make-hash-table :test #'equal)) (ordinal 0) records)
        (dolist (item (gptel-runner-run-artifacts run))
          (puthash (plist-get item :call-id) t producers))
        (dolist (call (gptel-runner-run-calls run))
          (cond
           ((and (eq (gptel-runner-node-kind (gptel-runner-call-node call)) 'elisp)
                 (gethash (gptel-runner-call-id call) producers))
            (push (gptel-runner-store--producer-record call ordinal) records)
            (cl-incf ordinal))
           ((and (or (gptel-runner-call-buffer call)
                     (plist-get (gptel-runner-call-driver-data call) :restored))
                 (gethash (gptel-runner-node-id (gptel-runner-call-node call))
                          (gptel-runner-run-chats run)))
            (literal "\n   ")
            (value (gptel-runner-store--call-record call) "chat call")
            (cl-incf ordinal))))
        (literal ")")
        (when records
          (literal "\n  :producer-calls ")
          (value (nreverse records) "publication producers")))
      (table "iterations" (gptel-runner-run-iterations run) nil)
      (table "repeat-limits" (gptel-runner-run-repeat-limits run) nil)
      (literal "\n  :budget ")
      (value
       (list :max-requests (gptel-runner-budget-max-requests budget)
             :max-calls (gptel-runner-budget-max-calls budget)
             :max-duration (gptel-runner-budget-max-duration budget)
             :requests (gptel-runner-budget-requests budget)
             :calls (gptel-runner-budget-calls budget))
       "budget")
      (literal "\n  :started-at ")
      (value (gptel-runner-run-started-at run) "start time")
      (literal "\n  :finished-at ")
      (value (gptel-runner-run-finished-at run) "finish time")
      (literal "\n  :terminal-data ")
      (value (gptel-runner-store--terminal-data run) "terminal result")
      (literal "\n  :extension-context ")
      (value (copy-tree (gptel-runner-run-extension-context run) t)
             "extension context")
      (literal "\n  :finalization ")
      (value (copy-tree (gptel-runner-run-finalization run) t) "finalization")
      (literal "\n  :paused-at ")
      (value (gptel-runner-run-paused-at run) "pause time")
      (literal "\n  :duration-remaining ")
      (value (gptel-runner-store--duration-remaining run)
             "remaining duration")
      (literal "\n  :generation ")
      (value (gptel-runner-run-generation run) "run generation")
      (literal "\n  :options ")
      (value (copy-sequence (gptel-runner-run-options run)) "run options")
      (literal "))\n")
      (nreverse tokens))))

(defun gptel-runner-store--serialize-token (token)
  "Serialize TOKEN and verify that the result can be read back."
  (condition-case err
      (let* ((print-circle t)
             (print-level nil)
             (print-length nil)
             (printed (prin1-to-string
                       (gptel-runner-store--token-value token)))
             (parsed (read-from-string printed)))
        (unless (= (cdr parsed) (length printed))
          (error "Serialized value has trailing unreadable data"))
        printed)
    (error
     (error "Snapshot %s cannot be persisted: %s"
            (gptel-runner-store--token-context token)
            (error-message-string err)))))

(defun gptel-runner-store--coordinator (run)
  "Return RUN's existing or newly allocated save coordinator."
  (or (gethash run gptel-runner-store--coordinators)
      (let ((coordinator
             (gptel-runner-store--coordinator-create :run run)))
        (puthash run coordinator gptel-runner-store--coordinators)
        coordinator)))

(defun gptel-runner-store-save-status (run)
  "Return the persistence status of RUN.
The result is one of `clean', `pending', `writing', or `error'.
File errors remain in `error' during backoff.  When automatic retries
are exhausted, explicit saves and shutdown can still retry immediately."
  (if-let* ((coordinator
            (gethash run gptel-runner-store--coordinators)))
      (gptel-runner-store--coordinator-state coordinator)
    'clean))

(defun gptel-runner-store--cancel-timer (coordinator)
  "Cancel COORDINATOR's outstanding timer, if any."
  (when (timerp (gptel-runner-store--coordinator-timer coordinator))
    (cancel-timer (gptel-runner-store--coordinator-timer coordinator)))
  (setf (gptel-runner-store--coordinator-timer coordinator) nil))

(defun gptel-runner-store--delete-temporary (writer)
  "Delete WRITER's incomplete temporary snapshot."
  (when (and writer
             (gptel-runner-store--writer-temporary writer)
             (file-exists-p
              (gptel-runner-store--writer-temporary writer)))
    (delete-file (gptel-runner-store--writer-temporary writer))))

(defun gptel-runner-store--discard-writer (coordinator)
  "Discard COORDINATOR's partial output without blocking a fresh attempt."
  (condition-case err
      (gptel-runner-store--delete-temporary
       (gptel-runner-store--coordinator-writer coordinator))
    (file-error (message "Cannot remove temporary checkpoint: %s"
                         (error-message-string err))))
  (setf (gptel-runner-store--coordinator-writer coordinator) nil))

(defun gptel-runner-store-cancel-save (run)
  "Cancel pending persistence work for RUN and remove temporary data."
  (when-let* ((coordinator
              (gethash run gptel-runner-store--coordinators)))
    (gptel-runner-store--cancel-timer coordinator)
    (unwind-protect
        (gptel-runner-store--delete-temporary
         (gptel-runner-store--coordinator-writer coordinator))
      (remhash run gptel-runner-store--coordinators))
    t))

(defun gptel-runner-store--fail (coordinator err)
  "Record ERR and retry COORDINATOR's file errors with bounded backoff."
  (let* ((writer (gptel-runner-store--coordinator-writer coordinator))
         (file (if writer (gptel-runner-store--writer-file writer)
                 (gptel-runner-store--coordinator-file coordinator)))
         (io-error (memq 'file-error (get (car err) 'error-conditions)))
         (delay (and io-error
                     (nth (gptel-runner-store--coordinator-retries coordinator)
                          gptel-runner-store--retry-delays)))
         action)
    (gptel-runner-store--cancel-timer coordinator)
    (gptel-runner-store--discard-writer coordinator)
    (setf (gptel-runner-store--coordinator-state coordinator) 'error
          (gptel-runner-store--coordinator-error coordinator) err)
    (cond
     ;; A newer generation may already fix a bad value or request another
     ;; file.  Never drop it on a permanent error or delay a manual save.
     ((and (gptel-runner-store--coordinator-due coordinator)
           (or (not delay) (gptel-runner-store--coordinator-notify coordinator)))
      (gptel-runner-store--schedule-pending coordinator)
      (setq action "A newer checkpoint is queued"))
     (delay
      (setf (gptel-runner-store--coordinator-deadline coordinator) nil
            (gptel-runner-store--coordinator-due coordinator) nil
            ;; Confirm recovery even when the original save was automatic.
            (gptel-runner-store--coordinator-notify coordinator) t)
      (cl-incf (gptel-runner-store--coordinator-retries coordinator))
      (gptel-runner-store--schedule-begin coordinator delay)
      (setq action (format "Retrying automatically in %d s (%d/%d)"
                           delay (gptel-runner-store--coordinator-retries coordinator)
                           (length gptel-runner-store--retry-delays))))
     (t (setq action (concat (when io-error "Automatic retries exhausted. ")
                             "Fix the problem and run M-x gptel-runner-save-session"))))
    (message "Checkpoint failed for %s: %s. Changes remain in memory. %s"
             file (error-message-string err) action)
    (condition-case nil
        (gptel-runner--emit
         (gptel-runner-store--coordinator-run coordinator)
         'snapshot-error nil nil err)
      (error nil))))

(defun gptel-runner-store--flush-parts (writer)
  "Append WRITER's buffered text parts to its temporary file."
  (when (gptel-runner-store--writer-parts writer)
    (let* ((coding-system-for-write 'no-conversion)
           (text (apply #'concat
                        (nreverse (gptel-runner-store--writer-parts writer))))
           (bytes (encode-coding-string text 'utf-8-emacs-unix))
           (start (gptel-runner-store--writer-bytes writer))
           (end (+ start (length bytes))))
      (push (list start end (secure-hash 'sha256 bytes))
            (gptel-runner-store--writer-checks writer))
      (write-region bytes nil (gptel-runner-store--writer-temporary writer) t 'silent)
      (setf (gptel-runner-store--writer-bytes writer) end))
    (setf (gptel-runner-store--writer-parts writer) nil
          (gptel-runner-store--writer-part-bytes writer) 0)))

(defun gptel-runner-store--append-part (writer text)
  "Add TEXT to WRITER's buffered output."
  (push text (gptel-runner-store--writer-parts writer))
  (cl-incf (gptel-runner-store--writer-part-bytes writer)
           (string-bytes text))
  (when (>= (gptel-runner-store--writer-part-bytes writer)
            gptel-runner-store--chunk-bytes)
    (gptel-runner-store--flush-parts writer)))

(defun gptel-runner-store--schedule-slice (coordinator)
  "Arrange another writer slice for COORDINATOR."
  (setf (gptel-runner-store--coordinator-timer coordinator)
        (run-at-time 0 nil #'gptel-runner-store--write-slice coordinator)))

(defun gptel-runner-store--verify-part (writer)
  "Check one range of WRITER's file against the serialized, validated tokens.
Keep this pass incremental too, without retaining a second copy of the run."
  (pcase-let ((`(,start ,end ,digest) (pop (gptel-runner-store--writer-checks writer))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally
       (gptel-runner-store--writer-temporary writer) nil start end)
      (unless (equal digest (secure-hash 'sha256 (current-buffer)))
        (signal 'file-error (list "Checkpoint verification failed at byte" start))))))

(defun gptel-runner-store--commit (coordinator)
  "Commit COORDINATOR's completed temporary snapshot atomically."
  (let* ((writer (gptel-runner-store--coordinator-writer coordinator))
         (run (gptel-runner-store--coordinator-run coordinator))
         (revision (gptel-runner-store--writer-revision writer))
         (file (gptel-runner-store--writer-file writer))
         (notify (gptel-runner-store--writer-notify writer)))
    (unless (and (null (gptel-runner-store--writer-checks writer))
                 (> (gptel-runner-store--writer-bytes writer) 0)
                 (equal (gptel-runner-store--writer-bytes writer)
                        (file-attribute-size
                         (file-attributes (gptel-runner-store--writer-temporary writer)))))
      (signal 'file-error '("Incomplete or oversized checkpoint")))
    (set-file-modes (gptel-runner-store--writer-temporary writer) #o600)
    ;; Publish the verified file and its revision as one operation for C-g.
    (let ((inhibit-quit t))
      (rename-file (gptel-runner-store--writer-temporary writer) file t)
      (setf (gptel-runner-store--coordinator-writer coordinator) nil
            (gptel-runner-store--coordinator-saved-revision coordinator)
            revision
            (gptel-runner-store--coordinator-retries coordinator) 0
            (gptel-runner-store--coordinator-error coordinator) nil)
      (if (< revision (gptel-runner-store--coordinator-revision coordinator))
          (gptel-runner-store--schedule-pending coordinator)
        (setf (gptel-runner-store--coordinator-state coordinator) 'clean)))
    (condition-case nil
        (gptel-runner--emit run 'snapshot-saved nil nil
                            (list :file file :revision revision))
      (error nil))
    (when notify
      (message "Snapshot saved to %s" file))))

(defun gptel-runner-store--current-p (coordinator)
  "Return non-nil if COORDINATOR still owns its run's saves."
  (eq coordinator (gethash (gptel-runner-store--coordinator-run coordinator)
                           gptel-runner-store--coordinators)))

(defun gptel-runner-store--save-step (coordinator function)
  "Run one preparation or writing step for COORDINATOR.
FUNCTION returns non-nil if another slice is needed.  Discard partial
output on any nonlocal exit, letting quits and throws propagate."
  (when (gptel-runner-store--current-p coordinator)
    (let ((failure '(error "Checkpoint interrupted")))
      (unwind-protect
          (condition-case err
              (let ((more (funcall function)))
                ;; An exporter may have cancelled this save or replaced it.
                (when (gptel-runner-store--current-p coordinator)
                  (if more
                      (gptel-runner-store--schedule-slice coordinator)
                    (gptel-runner-store--commit coordinator)))
                (setq failure nil))
            (error (setq failure err)))
        (cond
         ((not (gptel-runner-store--current-p coordinator))
          (gptel-runner-store--discard-writer coordinator))
         ;; A post-commit observer may quit after the save already succeeded.
         ((and failure (eq (gptel-runner-store--coordinator-state coordinator) 'writing))
          (gptel-runner-store--fail coordinator failure)))))))

(defun gptel-runner-store--write-slice (coordinator &optional drain)
  "Write one time slice for COORDINATOR.
When DRAIN is non-nil, finish all remaining work synchronously."
  (gptel-runner-store--save-step
   coordinator
   (lambda ()
     (gptel-runner-store--cancel-timer coordinator)
     (let* ((writer (gptel-runner-store--coordinator-writer coordinator))
            (deadline (+ (float-time) gptel-runner-store--slice-seconds))
            processed)
       (unless writer
         (error "Snapshot writer disappeared"))
       (while (and (gptel-runner-store--writer-tokens writer)
                   (or drain (not processed) (< (float-time) deadline)))
         (let ((token (pop (gptel-runner-store--writer-tokens writer))))
           (gptel-runner-store--append-part
            writer
            (if (stringp token)
                token
              (gptel-runner-store--serialize-token token))))
         (setq processed t))
       (gptel-runner-store--flush-parts writer)
       (while (and (not (gptel-runner-store--writer-tokens writer))
                   (gptel-runner-store--writer-checks writer)
                   (or drain (not processed) (< (float-time) deadline)))
         (gptel-runner-store--verify-part writer)
         (setq processed t))
       (or (gptel-runner-store--writer-tokens writer)
           (gptel-runner-store--writer-checks writer))))))

(defun gptel-runner-store--begin (coordinator)
  "Begin an incremental snapshot for COORDINATOR's latest revision."
  (gptel-runner-store--save-step
   coordinator
   (lambda ()
     ;; Changes during capture or serialization have their own debounce window.
     (setf (gptel-runner-store--coordinator-state coordinator) 'writing
           (gptel-runner-store--coordinator-deadline coordinator) nil
           (gptel-runner-store--coordinator-due coordinator) nil)
     (gptel-runner-store--cancel-timer coordinator)
     ;; A synchronous flush supersedes any partially written revision.
     (gptel-runner-store--discard-writer coordinator)
     (let* ((run (gptel-runner-store--coordinator-run coordinator))
            (file (gptel-runner-store--coordinator-file coordinator))
            (revision (gptel-runner-store--coordinator-revision coordinator))
            (notify (prog1 (gptel-runner-store--coordinator-notify coordinator)
                      (setf (gptel-runner-store--coordinator-notify coordinator) nil)))
            (directory (file-name-directory file))
            ;; An exporter can fail.  Capture before allocating a temp file.
            (tokens (gptel-runner-store--snapshot-tokens run)))
       (when (gptel-runner-store--current-p coordinator)
         (make-directory directory t)
         (let ((writer (gptel-runner-store--writer-create
                        :revision revision :file file :tokens tokens :notify notify))
               (inhibit-quit t))
           ;; Register ownership before a pending quit can strand the file.
           (setf (gptel-runner-store--coordinator-writer coordinator) writer
                 (gptel-runner-store--writer-temporary writer)
                 (make-temp-file (expand-file-name ".gptel-runner-" directory)
                                 nil ".snapshot")
                 (gptel-runner-store--coordinator-error coordinator) nil)))
       t))))

(defun gptel-runner-store--schedule-begin (coordinator delay)
  "Begin saving COORDINATOR after DELAY seconds."
  (gptel-runner-store--cancel-timer coordinator)
  (setf (gptel-runner-store--coordinator-timer coordinator)
        (run-at-time delay nil #'gptel-runner-store--begin coordinator)))

(defun gptel-runner-store--schedule-pending (coordinator)
  "Start COORDINATOR's next generation when due, or now if overdue."
  (setf (gptel-runner-store--coordinator-state coordinator) 'pending)
  (gptel-runner-store--schedule-begin
   coordinator (max 0 (- (gptel-runner-store--coordinator-due coordinator)
                         (float-time)))))

(defun gptel-runner-store--debounce (coordinator immediate)
  "Schedule COORDINATOR's next generation, bypassing delays if IMMEDIATE."
  (let* ((now (float-time))
         (deadline (or (gptel-runner-store--coordinator-deadline coordinator)
                       (+ now (max 0 gptel-runner-checkpoint-max-delay))))
         (due (if immediate now
                (min deadline (+ now (max 0 gptel-runner-checkpoint-delay)))))
         (previous (gptel-runner-store--coordinator-due coordinator)))
    ;; Never replace an already runnable timer or keep rearming the same
    ;; deadline.  A stream can continue to arrive even as the timer falls due.
    (unless (and previous (or (<= previous now) (= previous due)))
      (setf (gptel-runner-store--coordinator-deadline coordinator) deadline
            (gptel-runner-store--coordinator-due coordinator) due)
      (unless (eq (gptel-runner-store--coordinator-state coordinator) 'writing)
        (gptel-runner-store--schedule-pending coordinator)))))

(defun gptel-runner-store--queue (run file immediate notify)
  "Queue RUN for FILE, honoring IMMEDIATE and user NOTIFY flags."
  (gptel-runner-store--validate-run run)
  (setq file (expand-file-name
              (or file (gptel-runner-run-snapshot-file run)
                  (gptel-runner-store--default-file run))))
  (setf (gptel-runner-run-snapshot-file run) file
        (gptel-runner-run-options run)
        (plist-put (gptel-runner-run-options run) :persist t))
  (let* ((coordinator (gptel-runner-store--coordinator run))
         (state (gptel-runner-store--coordinator-state coordinator))
         (retrying (and (eq state 'error)
                        (gptel-runner-store--coordinator-timer coordinator))))
    (setf (gptel-runner-store--coordinator-file coordinator) file
          (gptel-runner-store--coordinator-notify coordinator)
          (or notify (gptel-runner-store--coordinator-notify coordinator)))
    (cl-incf (gptel-runner-store--coordinator-revision coordinator))
    ;; Edits during backoff are included in the retry, without moving it.
    (unless (and retrying (not immediate))
      (when (or notify (and (eq state 'error) (not retrying)))
        (setf (gptel-runner-store--coordinator-retries coordinator) 0))
      (gptel-runner-store--debounce coordinator immediate)
      (unless (memq state '(pending writing))
        (gptel-runner--emit
         run 'snapshot-save-queued nil nil
         (list :file file
               :revision (gptel-runner-store--coordinator-revision coordinator)
               :immediate immediate))))
    file))

(defun gptel-runner-store--checkpoint-event (event)
  "Queue an immediate checkpoint for a run start or completed node EVENT."
  (when (memq (gptel-runner-event-type event)
              '(run-started node-succeeded node-failed node-blocked
                node-stalled node-cancelled node-skipped))
    (when-let* ((run (gptel-runner-find-run (gptel-runner-event-run-id event))))
      (gptel-runner--checkpoint run t))))

;; Let job workers assign their snapshot path before queuing the first save.
(add-hook 'gptel-runner-event-hook #'gptel-runner-store--checkpoint-event 90)

(defun gptel-runner-schedule-save (run &optional immediate)
  "Queue an automatic snapshot of RUN.
When IMMEDIATE is non-nil, bypass `gptel-runner-checkpoint-delay'."
  (gptel-runner-store--queue run nil immediate nil))

(defun gptel-runner-save-run (run &optional file)
  "Queue an atomic snapshot of RUN to FILE and return its absolute filename.
The command returns before serialization or disk I/O completes.  Completion
is reported through a `snapshot-saved' event; failures use `snapshot-error'."
  (gptel-runner-store--queue run file t t))

(defun gptel-runner-store--unsaved-p (coordinator)
  "Return non-nil if COORDINATOR still has uncommitted snapshot work."
  (or (not (eq (gptel-runner-store--coordinator-state coordinator) 'clean))
      (< (gptel-runner-store--coordinator-saved-revision coordinator)
         (gptel-runner-store--coordinator-revision coordinator))))

(defun gptel-runner-store--flush-coordinator (coordinator)
  "Synchronously commit COORDINATOR's latest queued revision."
  (when (gptel-runner-store--unsaved-p coordinator)
    (gptel-runner-store--begin coordinator)
    (when (gptel-runner-store--coordinator-writer coordinator)
      (gptel-runner-store--write-slice coordinator t))))

(defun gptel-runner-store-flush-pending ()
  "Synchronously attempt all uncommitted snapshots, including failed saves.
Each coordinator is attempted once.  Failures remain available through
`gptel-runner-store-save-status'.  This is also used as a best-effort flush
during forced or batch Emacs shutdown; interactive saves remain asynchronous."
  (maphash (lambda (_run coordinator)
             (gptel-runner-store--flush-coordinator coordinator))
           gptel-runner-store--coordinators))

(defun gptel-runner-store--allow-emacs-kill-p ()
  "Flush snapshots and veto normal interactive exit if any remain unsaved.
Used on `kill-emacs-query-functions', which direct `kill-emacs' bypasses.
Noninteractive shutdown relies on the best-effort `kill-emacs-hook' flush."
  (or noninteractive
      (progn
        (gptel-runner-store-flush-pending)
        (let (unsaved)
          (maphash
           (lambda (_run coordinator)
             (when (gptel-runner-store--unsaved-p coordinator)
               (push (format "%s: %s"
                             (gptel-runner-store--coordinator-file coordinator)
                             (if-let* ((err (gptel-runner-store--coordinator-error
                                             coordinator)))
                                 (error-message-string err)
                               "new changes queued during shutdown"))
                     unsaved)))
           gptel-runner-store--coordinators)
          (if unsaved
              (progn
                (message "Exit canceled: unsaved runner snapshots (%s). Resolve the save problem and try exiting again."
                         (mapconcat #'identity (nreverse unsaved) "; "))
                nil)
            t)))))

(defun gptel-runner-store-flush-run (run)
  "Finish saving RUN before releasing its live session."
  (gptel-runner-schedule-save run t)
  (let ((coordinator (gptel-runner-store--coordinator run)))
    (gptel-runner-store--flush-coordinator coordinator)
    (when-let* ((err (gptel-runner-store--coordinator-error coordinator)))
      (signal (car err) (cdr err)))))

(defun gptel-runner-store--node (root id)
  "Find node ID below ROOT."
  (gptel-runner-find-node root id))

(defun gptel-runner-store--notice-id (id)
  "Advance the process-local identifier counter beyond string ID."
  (when (and (stringp id) (string-match "-\\([0-9]+\\)\\'" id))
    (setq gptel-runner--next-id
          (max gptel-runner--next-id
               (string-to-number (match-string 1 id))))))

(defun gptel-runner-store--read-file (file)
  "Read and validate session or legacy version 2 checkpoint FILE as data."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((data (read (current-buffer))))
      (unless (eq (plist-get data :format) 'gptel-runner-snapshot)
        (user-error "Not a gptel-runner snapshot: %s" file))
      (unless (memq (plist-get data :version) (list 2 3 gptel-runner-snapshot-version))
        (user-error "Unsupported snapshot version %S (expected v2, v3 or v4)"
                    (plist-get data :version)))
      data)))

(defun gptel-runner-store--restore-call (run record)
  "Restore RECORD's place in RUN without creating a buffer or a request."
  (let* ((node (gptel-runner--resolve-node run (plist-get record :node)))
         (id (plist-get record :id))
         (state (plist-get record :state))
         (interrupted
          (and (not (gptel-runner--terminal-p state))
               (or (plist-get record :feedback-interrupted)
                   ;; Older snapshots only retain a completed proposal on
                   ;; an active call when a revision is in progress.
                   (and (memq state gptel-runner--active-request-states)
                        (stringp (plist-get record :result)))))))
    (unless (and (stringp id) (string-match-p "\\`[[:alnum:]_-]+\\'" id)
                 (eq (gptel-runner-node-kind node) 'agent)
                 (gethash (gptel-runner-node-id node) (gptel-runner-run-chats run)))
      (user-error "Invalid saved chat call %S" id))
    (gptel-runner-store--notice-id id)
    (gptel-runner-call-create
     :id id :run run :node node
     :workspace (gptel-runner--node-workspace
                 node (gptel-runner-run-workspace run) t)
     :agent (gptel-runner--agent (plist-get (gptel-runner-node-properties node) :agent))
     :state (cond ((gptel-runner--terminal-p state) state)
                  ((or interrupted (eq state 'waiting-feedback)) 'waiting-feedback)
                  (t 'paused))
     :iteration (plist-get record :iteration)
     :discussion-owner (plist-get record :discussion-owner)
     :started-at (plist-get record :started-at) :finished-at (plist-get record :finished-at)
     :result (plist-get record :result) :error (plist-get record :error)
     :prompt (plist-get record :prompt) :generation (or (plist-get record :generation) 0)
     :repair-p (plist-get record :repair) :request-attempt (or (plist-get record :attempt) 0)
     :driver-data (list :restored t :submitted-end (plist-get record :submitted-end)
                        :rendered-end (plist-get record :rendered-end)
                        :feedback-interrupted interrupted
                        :discussion-wait (plist-get record :discussion-wait)))))

(defun gptel-runner-store--restore-producer (run record artifact)
  "Restore RECORD as a terminal inspection row for RUN's ARTIFACT."
  (let* ((node (gptel-runner--resolve-node run (plist-get record :node)))
         (id (plist-get record :id))
         (epoch (plist-get artifact :epoch))
         (state (plist-get record :state)))
    (unless (and artifact (stringp id) (string-match-p "\\`[[:alnum:]_-]+\\'" id)
                 (or (null epoch) (natnump epoch))
                 (eq (gptel-runner-node-kind node) 'elisp)
                 (gptel-runner--terminal-p state))
      (user-error "Invalid saved publication producer %S" id))
    (gptel-runner-store--notice-id id)
    (gptel-runner-call-create
     :id id :run run :node node :state state
     :workspace (gptel-runner--node-workspace node (gptel-runner-run-workspace run) t)
     :iteration (plist-get record :iteration)
     :started-at (plist-get record :started-at) :finished-at (plist-get record :finished-at)
     :driver-data (list :historical t :producer-epoch epoch))))

(defun gptel-runner-store--restore-calls (run data)
  "Interleave saved chats and publication rows of RUN in DATA's dispatch order."
  (let ((chats (plist-get data :chat-calls))
        (records (plist-get data :producer-calls))
        (artifacts (make-hash-table :test #'equal))
        (ordinal 0) calls)
    (dolist (item (gptel-runner-run-artifacts run))
      (puthash (plist-get item :call-id) item artifacts))
    (while (or chats records)
      (cond
       ((and records (eql ordinal (plist-get (car records) :ordinal)))
        (let* ((record (pop records)) (id (plist-get record :id)))
          (push (gptel-runner-store--restore-producer run record (gethash id artifacts)) calls)
          (remhash id artifacts)))
       (chats (push (gptel-runner-store--restore-call run (pop chats)) calls))
       (t (user-error "Invalid publication producer order in snapshot")))
      (cl-incf ordinal))
    (nreverse calls)))

(defun gptel-runner-store--prior-iteration-values (history prior)
  "Return the latest recorded values through iteration PRIOR in HISTORY."
  (let (values)
    (when (proper-list-p history)
      (dolist (entry history)
        (let ((iteration (and (consp entry) (plist-get entry :iteration))))
          ;; A nested repeat starts numbering again in each outer iteration.
          (when (eql iteration 1) (setq values nil))
          (when (and (integerp iteration) (<= iteration prior))
            (setq values (append (plist-get entry :values) values))))))
    values))

(defun gptel-runner-store--infer-output-undo (run)
  "Reconstruct displaced values from the current outcomes in an older RUN.
Replay only executed writers against a scratch blackboard.  Keep unavailable
values explicit so a targeted retry can reject an ambiguous checkpoint."
  (let ((shadow (copy-gptel-runner-run run))
        (unknown gptel-runner--unknown-old-output)
        (last-writers (make-hash-table :test #'equal))
        replay)
    (setf (gptel-runner-run-blackboard shadow) (make-hash-table :test #'equal)
          (gptel-runner-run-repeat-writes shadow) (make-hash-table :test #'equal)
          (gptel-runner-run-options shadow) nil)
    (cl-labels
        ((write (node key value)
           (when key
             (if replay (gptel-runner--put-node-output shadow node key value)
               ;; Old snapshots saved the final blackboard, including any
               ;; surviving inputs, but omitted the original input map.
               (puthash key unknown (gptel-runner-run-blackboard shadow))
               (puthash key node last-writers))))
         (walk (node)
           (let* ((id (gptel-runner-node-id node))
                  (state (gptel-runner-node-state run node))
                  (kind (gptel-runner-node-kind node))
                  (props (gptel-runner-node-properties node))
                  (body (plist-get props :body))
                  (key (gptel-runner--node-save-key node))
                  (history (and replay (eq kind 'repeat)
                                (eq node (gethash key last-writers))
                                (gptel-runner-get run key))))
             (unless (memq state '(pending skipped))
               (when (eq kind 'try)
                 ;; These snapshots cleared both wrapper keys on body entry.
                 (dolist (property '(:save-as :error-as))
                   (when-let* ((slot (plist-get props property)))
                     (if replay
                         (progn
                           (gptel-runner--remember-output-write shadow node slot t)
                           (remhash slot (gptel-runner-run-blackboard shadow)))
                       (write node slot unknown)))))
               (when (eq kind 'repeat)
                 ;; The node outcomes describe only the most recent body.
                 (let* ((completed (gptel-runner-iteration run id))
                        (prior (if (eq (gptel-runner-node-state run body) 'succeeded)
                                   (1- completed) completed))
                        (earlier-values (gptel-runner-store--prior-iteration-values history prior)))
                   (when (> prior 0)
                     (dolist (body-key (delete-dups (gptel-runner--node-save-keys body)))
                       (let ((entry (assoc body-key earlier-values)))
                         (write node body-key (if entry (cdr entry) unknown))))
                     (remhash id (gptel-runner-run-repeat-writes shadow)))))
               (dolist (child (gptel-runner-node-children node))
                 (walk child)
                 (when (and (eq kind 'try) (eq child body))
                   (let* ((outcome (gptel-runner-node-outcome run body))
                          (status (plist-get outcome :state)))
                     (when (memq status gptel-runner--outcome-states)
                       (write node (plist-get props :error-as)
                              (cond ((eq status 'succeeded) nil)
                                    ((plist-member outcome :value) outcome)
                                    (t unknown)))))))
               (cond
                ((eq kind 'repeat)
                 (when (> (gptel-runner-iteration run id) 0)
                   (write node key (or history unknown))))
                ((and key (eq state 'succeeded))
                 (let ((value (gptel-runner-node-result run node unknown)))
                   (when (eq value unknown)
                     (when-let* ((event
                                  (cl-find-if
                                   (lambda (event)
                                     (and (eq (gptel-runner-event-type event) 'node-succeeded)
                                          (equal (gptel-runner-event-node-id event) id)))
                                   (gptel-runner-run-events run) :from-end t)))
                       (setq value (gptel-runner-event-data event))))
                   (write node key value))))))))
      ;; A blackboard history is evidence only when this repeat last wrote it.
      (walk (gptel-runner--source-root run))
      (setq replay t)
      (walk (gptel-runner--source-root run)))))

(defun gptel-runner-store--infer-repeat-writes (run)
  "Recover known writes in RUN from a snapshot predating write tracking."
  (gptel-runner-map-nodes
   (lambda (repeat)
     (let* ((props (gptel-runner-node-properties repeat))
            (keys (plist-get props :collect-keys))
            (body (plist-get props :body)))
       (when (and keys
                  (memq (gptel-runner-node-state run repeat)
                        '(running failed blocked stalled cancelled))
                  ;; A completed body may already have been collected before
                  ;; the repeat stopped at its verdict or iteration limit.
                  (or (zerop (gptel-runner-iteration run (gptel-runner-node-id repeat)))
                      (not (eq (gptel-runner-node-state run body) 'succeeded))))
         (let (written)
           (dolist (node (gptel-runner-list-nodes body))
             (let* ((kind (gptel-runner-node-kind node))
                    (state (gptel-runner-node-state run node))
                    (id (gptel-runner-node-id node))
                    (key (gptel-runner--node-save-key node))
                    (error-key (plist-get (gptel-runner-node-properties node) :error-as)))
               (when (and (member key keys)
                          (if (eq kind 'repeat)
                              (> (gptel-runner-iteration run id) 0)
                            (eq state 'succeeded)))
                 (cl-pushnew key written :test #'equal))
               (when (and (member error-key keys)
                          (or (memq state '(succeeded failed blocked stalled))
                              (memq (plist-get (gptel-runner-get run (list 'gptel-runner-try id))
                                               :phase)
                                    '(catch finally complete))))
                 (cl-pushnew error-key written :test #'equal))))
           (puthash (gptel-runner-node-id repeat) written
                    (gptel-runner-run-repeat-writes run))))))
   run))

(defun gptel-runner-load-run (file &optional callback driver)
  "Open the run saved in FILE using CALLBACK and DRIVER.
The workflow and agents must already be registered.  Its node conversations
open on demand, even if original context files or workspaces were removed.
New execution still requires its node's inputs and workspace to be available.
A version 2 checkpoint restores execution state only."
  (setq file (expand-file-name file))
  (let* ((snapshot (gptel-runner-store--read-file file))
         (data (plist-get snapshot :run))
         (run-id (plist-get data :id))
         (workflow-name (plist-get data :workflow))
         (registered (or (gethash workflow-name gptel-runner--workflows)
                         (user-error "Define workflow %S before loading snapshot"
                                     workflow-name)))
         (workflow (gptel-runner--restore-node-ids
                    registered (and (>= (plist-get snapshot :version) 3)
                                    (plist-get data :generated-node-ids))))
         (root (gptel-runner-workflow-root workflow))
         (repeat-limits
          (let ((limits (gptel-runner--workflow-repeat-limits root)))
            (dolist (entry (plist-get data :repeat-limits) limits)
              (puthash (car entry) (cdr entry) limits))))
         (budget-data (plist-get data :budget))
         (budget
          (gptel-runner-budget-create
           :max-requests (plist-get budget-data :max-requests)
           :max-calls (plist-get budget-data :max-calls)
           :max-duration (plist-get budget-data :max-duration)
           :requests (or (plist-get budget-data :requests) 0)
           :calls (or (plist-get budget-data :calls) 0)))
         (saved-state (plist-get data :state))
         (run
          (gptel-runner-run-create
           :id run-id :workflow workflow
           :goal (plist-get data :goal) :workspace (plist-get data :workspace)
           :output-directory (plist-get data :output-directory)
           :artifacts (plist-get data :artifacts)
           :output-epoch (plist-get data :output-epoch)
           :state (if (gptel-runner--terminal-p saved-state)
                      saved-state 'paused)
           :blackboard (gptel-runner-store--alist-hash
                        (plist-get data :blackboard))
           :node-states (gptel-runner-store--alist-hash
                         (plist-get data :node-states))
           :node-outcomes (gptel-runner-store--alist-hash
                           (plist-get data :node-outcomes))
           :output-undo (gptel-runner-store--alist-hash (plist-get data :output-undo))
           :chats (gptel-runner-store--alist-hash (plist-get data :chats))
           :child-chats (gptel-runner-store--alist-hash (plist-get data :child-chats))
           :discussions (gptel-runner-store--alist-hash (plist-get data :discussions))
           :iterations (gptel-runner-store--alist-hash
                        (plist-get data :iterations))
           :repeat-writes (gptel-runner-store--alist-hash
                           (plist-get data :repeat-writes))
           :repeat-limits repeat-limits
           :events (plist-get data :messages) :budget budget
           :driver (gptel-runner--resolve-driver root driver)
           :queue nil :active-calls nil :calls nil
           :started-at (plist-get data :started-at)
           :finished-at (plist-get data :finished-at)
           :terminal-data (plist-get data :terminal-data)
           :extension-context (plist-get data :extension-context)
           :finalization (plist-get data :finalization)
           :paused-at (or (plist-get data :paused-at) (float-time))
           :duration-remaining (plist-get data :duration-remaining)
           :generation (or (plist-get data :generation) 0)
           :callback callback :snapshot-file file
           :options (let ((options (copy-sequence (plist-get data :options))))
                      ;; Checkpoints predating tool handoffs completed on prose.
                      (unless (plist-member options :completion)
                        (setq options (plist-put options :completion 'response)))
                      (plist-put options :persist t)))))
    (when (gethash run-id gptel-runner--runs)
      (user-error "Run %s is already loaded in this Emacs session" run-id))
    (gptel-runner--validate-workflow
     root (plist-get (gptel-runner-run-options run) :allow-writes)
     (gptel-runner-run-workspace run)
     (list (cons "workflow" (plist-get (gptel-runner-workflow-options workflow)
                                       :context))
           (cons "run" (plist-get (gptel-runner-run-options run) :context)))
     t)
    (gptel-runner--validate-discussions run)
    (unless (plist-member data :output-undo)
      (gptel-runner-store--infer-output-undo run))
    (unless (plist-member data :repeat-writes)
      (gptel-runner-store--infer-repeat-writes run))
    (dolist (entry (plist-get data :node-states))
      (unless (gptel-runner-store--node root (car entry))
        (user-error "Snapshot node %S is absent from workflow %S"
                    (car entry) workflow-name)))
    (dolist (entry (plist-get data :node-outcomes))
      (let ((state (plist-get (cdr entry) :state)))
        (unless (and (gptel-runner-find-node root (car entry))
                     (gptel-runner--terminal-p state)
                     (eq state (gethash (car entry)
                                        (gptel-runner-run-node-states run)))
                     (plist-member (cdr entry) :value))
          (user-error "Snapshot node outcome %S is invalid for workflow %S"
                      (car entry) workflow-name))))
    (dolist (entry (plist-get data :iterations))
      (unless (gptel-runner-store--node root (car entry))
        (user-error "Snapshot iteration node %S is absent from workflow %S"
                    (car entry) workflow-name)))
    (dolist (entry (plist-get data :repeat-limits))
      (let ((node (gptel-runner-store--node root (car entry))))
        (unless (and node
                     (eq (gptel-runner-node-kind node) 'repeat)
                     (integerp (cdr entry))
                     (> (cdr entry) 0))
          (user-error "Snapshot repeat limit %S is invalid for workflow %S"
                      entry workflow-name))))
    (setf (gptel-runner-run-calls run) (gptel-runner-store--restore-calls run data))
    (maphash
     (lambda (id record)
       (unless (and (stringp id) (equal id (plist-get record :id))
                    (stringp (plist-get record :name))
                    (memq (plist-get record :kind) '(agent discussion review-aside))
                    (memq (car-safe (plist-get record :chat)) '(gptel gptel-agent transcript))
                    (gptel-runner-find-node run (plist-get record :node))
                    (cl-find (plist-get record :call) (gptel-runner-run-calls run)
                             :key #'gptel-runner-call-id :test #'equal)
                    (or (null (plist-get record :parent-id))
                        (gethash (plist-get record :parent-id) (gptel-runner-run-child-chats run))))
         (user-error "Invalid child transcript %S" id))
       (gptel-runner-store--notice-id id))
     (gptel-runner-run-child-chats run))
    (gptel-runner-store--notice-id (gptel-runner-run-id run))
    (puthash (gptel-runner-run-id run) run gptel-runner--runs)
    (gptel-runner--emit run 'snapshot-loaded nil nil file)
    run))

(defun gptel-runner-resume-snapshot
    (file &optional feedback callback driver)
  "Load FILE and resume it with FEEDBACK, CALLBACK, and DRIVER."
  (gptel-runner-resume-run
   (gptel-runner-load-run file callback driver) feedback callback))

(defun gptel-runner-list-snapshots ()
  "Return known snapshot files, newest first."
  (when (file-directory-p gptel-runner-snapshot-directory)
    (sort (directory-files gptel-runner-snapshot-directory t
                           "\\.snapshot\\.el\\'")
          (lambda (a b)
            (time-less-p (file-attribute-modification-time
                          (file-attributes b))
                         (file-attribute-modification-time
                          (file-attributes a)))))))

(add-hook 'kill-emacs-query-functions #'gptel-runner-store--allow-emacs-kill-p 90)
(add-hook 'kill-emacs-hook #'gptel-runner-store-flush-pending)

(provide 'gptel-runner-store)
;;; gptel-runner-store.el ends here
