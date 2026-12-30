;;; gptel-runner-canvas-session.el --- Step context and steering for Runner -*- lexical-binding: t; -*-

;;; Commentary:

;; Only the built-in dashboard registers these actions.

;;; Code:

(require 'gptel-runner)

(declare-function gptel-runner-canvas--resolve "gptel-runner-canvas" (args))
(declare-function gptel-runner-canvas--call "gptel-runner-canvas" (run key))
(declare-function gptel-runner-canvas--revision "gptel-runner-canvas" (run))
(declare-function gptel-runner-canvas--confirm "gptel-runner-canvas" (prompt))
(declare-function gptel-runner-canvas--text "gptel-runner-canvas" (value &optional max))
(declare-function gptel-runner-steering-pending "gptel-runner-gptel" (call))
(declare-function gptel-runner-steering-edit "gptel-runner-gptel" (call id text))

(defun gptel-runner-canvas-session--target (args)
  "Resolve ARGS to a run and an exact call, including repeat iterations."
  (let* ((run (gptel-runner-canvas--resolve args))
         (node (alist-get 'node args))
         (call (and (stringp node) (gptel-runner-canvas--call run node)))
         (live (plist-get call :local))
         (generation (if live (gptel-runner-call-generation live)
                       (plist-get call :generation))))
    (unless (and call (equal (alist-get 'revision args) (gptel-runner-canvas--revision run)))
      (user-error "Step changed, refresh Runner"))
    (list run call (format "%s/%s/%s/%s" (plist-get call :epoch)
                           (plist-get call :id) generation (plist-get call :state)))))

(defun gptel-runner-canvas-session--mode (run call)
  "Determine whether CALL on RUN can take instructions or feedback."
  (let ((live (plist-get call :local)))
    (when (and (eq (plist-get run :state) 'running)
               ;; Historical calls are inspectable even when a newer
               ;; execution of the same step is currently taking input.
               (or (not (plist-get call :node))
                   (eq call (cl-find (plist-get call :node) (plist-get run :calls)
                                     :key (lambda (item) (plist-get item :node))
                                     :test #'equal :from-end t)))
               (or live (and (equal (plist-get run :epoch) (plist-get call :epoch))
                             (natnump (plist-get call :generation))
                             (eq (plist-get call :kind) 'agent))))
      (cond
       ((and (memq (plist-get call :state) '(paused waiting-feedback))
             (if live
                 (and (buffer-live-p (gptel-runner-call-buffer live))
                      (not (plist-get (gptel-runner-call-driver-data live) :feedback-active))
                      (not (gptel-runner-gptel-manual-feedback-p live)))
               (not (plist-get call :feedback-active))))
        "feedback")
       ((if live (gptel-runner-gptel-steerable-p live)
          (gptel-runner-jobs-ui--can-act-p 'steer run call))
        "steer")))))

(defun gptel-runner-canvas-session--pending (run call)
  "Read the outstanding user instructions for CALL on RUN."
  (if-let* ((live (plist-get call :local)))
      (gptel-runner-steering-pending live)
    (when (and (plist-get call :steering-pending)
               (not (gptel-runner-jobs-ui--large-record run (plist-get call :record))))
      (plist-get (gptel-runner-invocation-call run call) :steering))))

(defun gptel-runner-canvas-session--describe (_app args)
  "Describe the selected step in ARGS and its current steering queue."
  (pcase-let* ((`(,run ,call ,token) (gptel-runner-canvas-session--target args))
               (mode (gptel-runner-canvas-session--mode run call)))
    `((target . ,token)
      (call . ,(format "%s/%s" (plist-get call :epoch) (plist-get call :id)))
      (mode . ,(or mode :null))
      (queue . ,(vconcat
                 (when (equal mode "steer")
                   (cl-loop for (id . text) in (gptel-runner-canvas-session--pending run call)
                            collect `((id . ,id) (text . ,(gptel-runner-canvas--text text 4096))
                                      (editable . ,(if (<= (length text) 4096) t :false))))))))))

(defun gptel-runner-canvas-session--validate (args)
  "Reject stale or unauthorized mutations in ARGS before and after consent."
  (pcase-let* ((`(,run ,call ,target) (gptel-runner-canvas-session--target args))
               (mode (gptel-runner-canvas-session--mode run call))
               (operation (alist-get 'operation args))
               (text (alist-get 'text args))
               (id (alist-get 'message args)))
    (unless (and (equal target (alist-get 'target args))
                 (if (equal operation "cancel")
                     (null text)
                   (and (stringp text) (<= (length text) 4096) (not (string-blank-p text))))
                 (pcase operation
                   ((or "steer" "feedback") (and (null id) (equal mode operation)))
                   ((or "edit" "cancel")
                    (and (equal mode "steer") (stringp id)
                         (assoc id (gptel-runner-canvas-session--pending run call))))))
      (user-error "Invalid instruction or changed step, refresh before sending"))
    (list run call operation text id)))

(defun gptel-runner-canvas-session--message (_app args)
  "Confirm ARGS in Emacs and deliver through Runner's normal control path."
  (pcase-let* ((`(,_ ,_ ,op ,text ,id) (gptel-runner-canvas-session--validate args))
               (print-escape-newlines t) (print-escape-control-characters t))
    (gptel-runner-canvas--confirm
     (format "%s for %S step %S%s%s?" (capitalize op)
             (alist-get 'id args) (alist-get 'node args)
             (if id (format " message %S" id) "")
             (if text (format " with %S" text) "")))
    (pcase-let ((`(,run ,call . ,_) (gptel-runner-canvas-session--validate args)))
      (if-let* ((live (plist-get call :local)))
          (progn
            (pcase op
              ("steer" (gptel-runner-steer live text))
              ("feedback" (gptel-runner-gptel-feedback live text))
              (_ (gptel-runner-steering-edit live id text)))
            `((message . ,(pcase op
                           ("cancel" "Queued instruction cancelled")
                           ("edit" "Queued instruction updated")
                           ("feedback" "Feedback submitted to the agent")
                           (_ "Queued for the next model request")))))
        (let* ((operation (pcase op ("steer" 'steer) ("feedback" 'feedback) (_ 'steer-edit)))
               (arguments (append (list :call-id (plist-get call :id)
                                        :call-epoch (plist-get call :epoch)
                                        :generation (plist-get call :generation))
                                  (when id (list :steering-id id))
                                  (when text (list (if (eq operation 'feedback) :feedback :text)
                                                   text))))
               (receipt (gptel-runner-job-command run operation arguments t)))
          `((message . "Command queued for the worker") (operation . ,op)
            (receipt . ,(plist-get receipt :id))))))))

(defun gptel-runner-canvas-session--workspace (args)
  "Resolve the exact local workspace for ARGS without accepting browser paths."
  (pcase-let* ((`(,run ,call ,target) (gptel-runner-canvas-session--target args))
               (live (plist-get call :local))
               (path (if live (gptel-runner-call-workspace live)
                       (unless (gptel-runner-jobs-ui--large-record run (plist-get call :record))
                         (plist-get (gptel-runner-invocation-call run call) :workspace)))))
    (unless (and (equal target (alist-get 'target args))
                 (stringp path) (file-name-absolute-p path)
                 (not (file-remote-p path)) (file-directory-p path))
      (user-error "The selected step has no available local workspace"))
    (file-truename path)))

(defun gptel-runner-canvas-session--changes (_app args)
  "Return a bounded preview of tracked workspace changes after confirming ARGS."
  (let ((directory (gptel-runner-canvas-session--workspace args))
        (print-escape-newlines t) (print-escape-control-characters t))
    (gptel-runner-canvas--confirm
     (format "Show current tracked Git changes under %S for %S in the dashboard? This can include unrelated work"
             directory (alist-get 'id args)))
    (unless (equal directory (gptel-runner-canvas-session--workspace args))
      (user-error "Step workspace changed"))
    (let ((patch (or (gptel-runner--git-output
                      directory "-c" "core.fsmonitor=false" "diff" "--no-ext-diff"
                      "--no-textconv" "--no-color" "--no-renames" "--relative"
                      "--src-prefix=a/" "--dst-prefix=b/"
                      "--ignore-submodules=all" "HEAD" "--" ".")
                     (user-error "No Git diff available.  Check Git and the workspace HEAD"))))
      `((workspace . ,directory)
        (diff . ,(gptel-runner-canvas--text patch 65536))
        (truncated . ,(if (> (length patch) 65536) t :false))))))

(defun gptel-runner-canvas-session-actions ()
  "Return the dashboard's step context and steering operations."
  '(("runner.session" . gptel-runner-canvas-session--describe)
    ("runner.message" . gptel-runner-canvas-session--message)
    ("runner.changes" . gptel-runner-canvas-session--changes)))

(provide 'gptel-runner-canvas-session)
;;; gptel-runner-canvas-session.el ends here
