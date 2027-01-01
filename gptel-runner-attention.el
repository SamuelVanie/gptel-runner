;;; gptel-runner-attention.el --- Decisions across local and worker runs -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A suspended review has no scheduler slot.  Inspect the call journal and
;; current requests instead.  Visiting a decision never submits a response.

;;; Code:

(require 'gptel-runner-core)
(require 'text-property-search)

(declare-function gptel-runner-gptel-manual-feedback-p "gptel-runner-gptel" (call))
(declare-function gptel-runner-gptel-pending-interactions "gptel-runner-gptel" (call))
(declare-function gptel-runner-gptel-interaction-target "gptel-runner-gptel" (call id))
(declare-function gptel-runner-invocation-list "gptel-runner-jobs" (&optional cache))
(declare-function gptel-runner-invocation-get "gptel-runner-jobs" (id))
(autoload 'gptel-runner-invocation-forgotten-p "gptel-runner-jobs")
(declare-function gptel-runner-jobs--observed "gptel-runner-jobs" (record))
(declare-function gptel-runner-jobs--root "gptel-runner-jobs" ())
(declare-function gptel-runner-background-open "gptel-runner-jobs-panel" (&optional target))
(declare-function gptel-runner-call-chat-buffer "gptel-runner-store" (call))
(declare-function gptel-runner-review-tools "gptel-runner-ui" (call))
(declare-function gptel-runner-show-dashboard "gptel-runner-ui")
(declare-function gptel-runner-ui--select-new-run "gptel-runner-ui" (target))

(defvar gptel-runner-attention--history-cache (make-hash-table :test #'equal)
  "Compact worker manifests, keyed by absolute path.
`gptel-runner-invocation-list' evicts all paths outside the active store
on each refresh and checks worker liveness even on cache hits.")

(defun gptel-runner-attention-feedback-since (call)
  "Return the time CALL began waiting for this round of feedback."
  (when (eq (gptel-runner-call-state call) 'waiting-feedback)
    (when-let* ((run (gptel-runner-call-run call))
                (event (cl-find-if
                        (lambda (item)
                          (and (memq (gptel-runner-event-type item)
                                     '(call-waiting-feedback feedback-completed feedback-failed))
                               (equal (gptel-runner-event-call-id item)
                                      (gptel-runner-call-id call))))
                        (gptel-runner-run-events run) :from-end t)))
      (gptel-runner-event-time event))))

(defun gptel-runner-attention--requests (run call)
  "Read live interactions for CALL in RUN, checking worker generations."
  (if (gptel-runner-call-p call)
      (when (fboundp 'gptel-runner-gptel-pending-interactions)
        (gptel-runner-gptel-pending-interactions call))
    (cl-loop for item in (plist-get run :interactions)
             when (and (equal (plist-get item :epoch) (plist-get call :epoch))
                       (equal (plist-get item :call-id) (plist-get call :id))
                       (or (not (plist-member call :generation))
                           (equal (plist-get item :generation) (plist-get call :generation))))
             collect item)))

(defun gptel-runner-attention-revising-p (call)
  "Whether live CALL has a pending Runner or ordinary chat revision."
  (and (memq (gptel-runner-call-state call) '(paused waiting-feedback))
       (or (plist-get (gptel-runner-call-driver-data call) :feedback-active)
           (and (fboundp 'gptel-runner-gptel-manual-feedback-p)
                (gptel-runner-gptel-manual-feedback-p call)))))

(defun gptel-runner-attention--call-decisions (run call)
  "List unique pending requests or feedback for the current CALL of RUN."
  (let* ((live (gptel-runner-call-p call))
         (id (if live (gptel-runner-call-id call) (plist-get call :id)))
         (generation (if live (gptel-runner-call-generation call) (plist-get call :generation)))
         (requests (gptel-runner-attention--requests run call))
         (feedback
          (and (null requests)
               (if live
                   (and (eq (gptel-runner-call-state call) 'waiting-feedback)
                        (not (gptel-runner-attention-revising-p call)))
                 (and (eq (plist-get call :state) 'waiting-feedback)
                      (not (plist-get call :feedback-active))))))
         (run-id (if (gptel-runner-run-p run) (gptel-runner-run-id run) (plist-get run :id)))
         (scope (if live 'local (plist-get run :epoch)))
         (print-length nil)
         (print-level nil)
         seen)
    ;; Each batch needs one answer, regardless of the number of questions.
    ;; Legacy workers did not always provide request IDs.
    (cl-loop for request in (if feedback '(nil) requests)
             for index from 0
             for kind = (cond (feedback 'feedback)
                              ((eq (plist-get request :kind) 'question) 'question)
                              (t 'approval))
             for key = (or (plist-get request :id) index)
             unless (member key seen)
             collect (list :id (format "runner:%S" (list scope run-id id generation kind key))
                           :kind kind :call call :request request)
             and do (push key seen))))

(defun gptel-runner-attention--current-calls (run &optional call)
  "List active calls on RUN, optionally limited to a particular CALL.
Used by both decision lists and controls that act on a single attempt."
  (let* ((live (gptel-runner-run-p run))
         (calls (cond (live (gptel-runner-run-calls run))
                      (run (plist-get run :calls))
                      (call (list call))))
         (seen (make-hash-table :test #'equal))
         current)
    (when (cond (live (memq (gptel-runner-run-state run) '(running paused)))
                (run (and (memq (plist-get run :state) '(running paused))
                          (not (memq (plist-get run :phase) '(starting closing closed)))
                          (not (gptel-runner-invocation-forgotten-p run))))
                (t (gptel-runner-call-p call)))
      ;; Calls are appended in dispatch order.  A newer attempt wins even
      ;; when it is already terminal.  Some old records omit the node ID.
      (dolist (item (reverse calls))
        (let* ((local (gptel-runner-call-p item))
               (node (if local (when-let* ((step (gptel-runner-call-node item)))
                                 (gptel-runner-node-id step))
                       (plist-get item :node))))
          (when (and (or local (equal (plist-get item :epoch) (plist-get run :epoch)))
                     (not (and node (gethash node seen))))
            (when node (puthash node t seen))
            (when (and (or (null call) (eq call item))
                       (not (if local (gptel-runner--call-terminal-p item)
                              (gptel-runner--terminal-p (plist-get item :state)))))
              (push item current)))))
      current)))

(defun gptel-runner-attention-decisions (run &optional call)
  "List decisions on RUN, optionally limited to a particular CALL.
Accept live objects or compact worker records.  Each result has a stable
:id, a :kind (approval, question or feedback), the owning :call and the
original :request, if any.  Earlier attempts cannot own a decision."
  (cl-loop for item in (gptel-runner-attention--current-calls run call)
           append (gptel-runner-attention--call-decisions run item)))

(defun gptel-runner-attention-summary (decisions)
  "Return a compact dashboard label for DECISIONS, or nil."
  (when decisions
    (let* ((count (length decisions))
           (kind (plist-get (car decisions) :kind))
           (noun (if (cl-every (lambda (d) (eq kind (plist-get d :kind))) decisions)
                     kind 'decision)))
      (propertize
       (if (eq noun 'feedback)
           (format "%d awaiting feedback" count)
         (format "%d %s%s pending" count noun (if (= count 1) "" "s")))
       'face 'warning))))

(defun gptel-runner-attention--target (decision)
  "Return the current native target of local DECISION, without displaying it."
  (let ((call (plist-get decision :call)))
    (when (gptel-runner-call-p call)
      (if-let* ((request (plist-get decision :request)))
          (gptel-runner-gptel-interaction-target call (plist-get request :id))
        (gptel-runner-call-buffer call)))))

(defun gptel-runner-attention--section (id)
  "Move to request ID in a tool review or worker panel."
  (when id
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward 'runner-section id t)))
      (goto-char (prop-match-beginning match)))))

(defun gptel-runner-attention--visit (store run-id id)
  "Revalidate decision ID in RUN-ID under STORE, or locally if nil."
  (when (and store (not (equal store (gptel-runner-jobs--root))))
    (user-error "The active Runner job directory has changed"))
  (let* ((run (if (not store) (gptel-runner-find-run run-id)
                (when-let* ((record (ignore-error file-missing
                                       (gptel-runner-invocation-get run-id))))
                  (gptel-runner-jobs--observed record))))
         (decision (cl-find id (gptel-runner-attention-decisions run)
                            :key (lambda (item) (plist-get item :id)) :test #'equal))
         (call (or (plist-get decision :call)
                   (user-error "This Runner decision is no longer pending")))
         (request-id (plist-get (plist-get decision :request) :id))
         (target (gptel-runner-attention--target decision)))
    (cond
     (store
      (gptel-runner-background-open
       (list 'background-call run-id (plist-get call :epoch) (plist-get call :id)))
      (gptel-runner-attention--section request-id))
     ((overlayp target)
      (pop-to-buffer (overlay-buffer target))
      (unless (<= (point-min) (overlay-start target) (overlay-end target) (point-max))
        (widen))
      (goto-char (overlay-start target)))
     ((buffer-live-p target) (pop-to-buffer target))
     ((eq (plist-get decision :kind) 'approval)
      (gptel-runner-review-tools call)
      (gptel-runner-attention--section request-id))
     ((eq (plist-get decision :kind) 'question)
      (user-error "This Runner question form is unavailable"))
     (t
      (if-let* ((chat (gptel-runner-call-chat-buffer call)))
          (pop-to-buffer chat)
        ;; Scripted drivers can suspend a call without creating a chat.
        (gptel-runner-show-dashboard)
        (gptel-runner-ui--select-new-run (list 'call (gptel-runner-call-id call))))))))

(defun gptel-runner-attention-visit (run decision)
  "Open the still-pending DECISION on RUN without answering it."
  (let ((local (gptel-runner-run-p run)))
    (gptel-runner-attention--visit
     (unless local (gptel-runner-jobs--root))
     (if local (gptel-runner-run-id run) (plist-get run :id)) (plist-get decision :id))))

(defun gptel-runner-attention--item (run decision)
  "Describe DECISION on RUN for cross-project navigation."
  (let* ((local (gptel-runner-run-p run))
         (run-id (if local (gptel-runner-run-id run) (plist-get run :id)))
         (call (plist-get decision :call))
         (request (plist-get decision :request))
         (id (plist-get decision :id))
         (target (gptel-runner-attention--target decision))
         (buffer (if (overlayp target) (overlay-buffer target) target))
         (job (unless local (plist-get run :job)))
         (project (if local (or (gptel-runner-call-workspace call)
                                (gptel-runner-run-workspace run))
                    (or (plist-get run :workspace)
                        (plist-get (plist-get job :arguments) :workspace)
                        (plist-get job :base-directory))))
         (workflow (if local (when-let* ((flow (gptel-runner-run-workflow run)))
                               (gptel-runner-workflow-name flow))
                     (or (plist-get job :name) (plist-get run :workflow))))
         (node (if local (gptel-runner-node-id (gptel-runner-call-node call))
                 (or (plist-get call :node) (plist-get call :id))))
         (iteration (if local (gptel-runner-call-iteration call) (plist-get call :iteration))))
    (list :id id :kind (plist-get decision :kind)
          :label (format "%s / %s%s%s [%s]" (or workflow "Runner") node
                         (if iteration (format " #%s" iteration) "")
                         (if-let* ((source (plist-get request :source-buffer)))
                             (concat " / " source) "")
                         run-id)
          :project project
          :time (cond (request (plist-get request :requested-at))
                      (local (gptel-runner-attention-feedback-since call))
                      (t (plist-get call :feedback-since)))
          :buffer (and (buffer-live-p buffer) buffer)
          :visit (apply-partially #'gptel-runner-attention--visit
                                  (unless local (gptel-runner-jobs--root)) run-id id))))

(defun gptel-runner-attention--items (runs)
  "Collect pending items for RUNS in order."
  (cl-loop for run in runs
           append (mapcar (lambda (decision)
                            (gptel-runner-attention--item run decision))
                          (gptel-runner-attention-decisions run))))

(defun gptel-runner-attention-items ()
  "List pending feedback, tool approvals and question batches across runs.
Each item has :id, :kind, :label, :project, :time, :buffer and a no-argument
:visit function.  Reading the list never opens a chat or restores a worker.
If worker history is unreadable, return any local items or signal the error."
  (let ((local (gptel-runner-attention--items (gptel-runner-list-runs))))
    (append local
            (when (fboundp 'gptel-runner-invocation-list)
              (gptel-runner-attention--items
               (condition-case err
                   (gptel-runner-invocation-list gptel-runner-attention--history-cache)
                 (file-error (unless local (signal (car err) (cdr err))))))))))

(provide 'gptel-runner-attention)
;;; gptel-runner-attention.el ends here
