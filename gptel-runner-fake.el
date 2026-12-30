;;; gptel-runner-fake.el --- Deterministic fake driver for gptel-runner -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A network-free scripted driver used by tests and workflow prototyping.

;;; Code:

(require 'cl-lib)
(require 'gptel-runner-core)

(cl-defstruct (gptel-runner-fake-driver
               (:constructor gptel-runner-fake-driver-create))
  "A scripted fake driver.
SCRIPTS maps agent names to outcome queues.  PENDING maps active call IDs
to completion closures.  TIMERS holds delayed deliveries and their late flags."
  (scripts (make-hash-table :test #'eq))
  (pending (make-hash-table :test #'equal))
  (timers (make-hash-table :test #'equal))
  starts (active 0) (max-active 0))

(defun gptel-runner-fake-queue (driver agent &rest outcomes)
  "Append OUTCOMES to DRIVER's script for AGENT and return DRIVER.
An outcome is a plist with `:status', `:value', `:metadata', `:delay',
`:manual', `:observations', and optional `:duplicate'.  A delayed outcome
with `:late' set still invokes the callback after cancellation."
  (let ((scripts (gptel-runner-fake-driver-scripts driver)))
    (puthash agent (nconc (gethash agent scripts) (copy-sequence outcomes))
             scripts))
  driver)

(defun gptel-runner-fake-release (driver call-or-id &optional outcome)
  "Release a manual CALL-OR-ID on DRIVER, optionally replacing its OUTCOME."
  (let* ((id (if (gptel-runner-call-p call-or-id)
                 (gptel-runner-call-id call-or-id)
               call-or-id))
         (pending (gethash id (gptel-runner-fake-driver-pending driver))))
    (unless (and pending (not (gethash id (gptel-runner-fake-driver-timers driver))))
      (user-error "No manual fake outcome for %S" id))
    (funcall pending outcome)))

(defun gptel-runner-fake--next (driver call)
  "Pop DRIVER's next scripted outcome for CALL."
  (let* ((name (gptel-runner-agent-name (gptel-runner-call-agent call)))
         (scripts (gptel-runner-fake-driver-scripts driver))
         (queue (gethash name scripts)))
    (unless queue
      (error "No fake outcome queued for agent %S" name))
    (puthash name (cdr queue) scripts)
    (car queue)))

(defun gptel-runner-fake--retire (driver id)
  "Release the active attempt for ID in DRIVER exactly once."
  (when (gethash id (gptel-runner-fake-driver-pending driver))
    (remhash id (gptel-runner-fake-driver-pending driver))
    (remhash id (gptel-runner-fake-driver-timers driver))
    (cl-decf (gptel-runner-fake-driver-active driver))))

(cl-defmethod gptel-runner-driver-start
  ((driver gptel-runner-fake-driver) call complete observe)
  "Start scripted CALL with fake DRIVER."
  (let* ((raw (gptel-runner-fake--next driver call))
         (generation (gptel-runner-call-generation call))
         (outcome (if (functionp raw) (funcall raw call) raw))
         (id (gptel-runner-call-id call))
         (pending (gptel-runner-fake-driver-pending driver))
         deliver)
    (setq deliver
          (lambda (&optional replacement)
            ;; Even a deliberately late callback must leave a newer attempt
            ;; using the same call ID alone.
            (when (eq deliver (gethash id pending))
              (gptel-runner-fake--retire driver id))
            (let ((result (or replacement outcome)))
              (dotimes (_ (if (plist-get result :duplicate) 2 1))
                (funcall complete
                         (or (plist-get result :status) 'success)
                         (plist-get result :value)
                         (plist-get result :metadata))))))
    (setf (gptel-runner-fake-driver-starts driver)
          (nconc (gptel-runner-fake-driver-starts driver) (list call)))
    (when (and (= generation (gptel-runner-call-generation call))
               (not (gptel-runner--call-terminal-p call)))
      ;; Observers may cancel synchronously.  Register the attempt first.
      (puthash id deliver pending)
      (cl-incf (gptel-runner-fake-driver-active driver))
      (setf (gptel-runner-fake-driver-max-active driver)
            (max (gptel-runner-fake-driver-max-active driver)
                 (gptel-runner-fake-driver-active driver)))
      (dolist (observation (plist-get outcome :observations))
        (funcall observe (car observation) (cdr observation)))
      (when (and (eq deliver (gethash id pending)) (not (plist-get outcome :manual)))
        (if-let* ((delay (plist-get outcome :delay)))
            (puthash id (cons (run-at-time delay nil deliver) (plist-get outcome :late))
                     (gptel-runner-fake-driver-timers driver))
          (funcall deliver))))))

(cl-defmethod gptel-runner-driver-cancel
  ((driver gptel-runner-fake-driver) call)
  "Cancel fake CALL timers in DRIVER unless modeling lateness."
  (let* ((id (gptel-runner-call-id call))
         (entry (gethash id (gptel-runner-fake-driver-timers driver))))
    (when (and entry (not (cdr entry)))
      (cancel-timer (car entry)))
    (gptel-runner-fake--retire driver id)))

(provide 'gptel-runner-fake)
;;; gptel-runner-fake.el ends here
