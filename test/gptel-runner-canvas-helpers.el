;;; gptel-runner-canvas-helpers.el --- Scripted dashboard fixtures -*- lexical-binding: t; -*-

(require 'gptel-runner-canvas)

(defmacro gptel-runner-canvas-test--isolated (&rest body)
  "Run BODY with a private registry, output storage and job history."
  (declare (indent 0) (debug t))
  `(let* ((gptel-runner--runs (make-hash-table :test #'equal))
          (gptel-runner--workflows (make-hash-table :test #'eq))
          (gptel-runner-canvas-workflows nil)
          (gptel-runner-canvas--directories nil)
          (gptel-runner-canvas--app nil)
          (gptel-runner-job-directory (make-temp-file "runner-canvas-" t))
          (gptel-runner-snapshot-directory gptel-runner-job-directory)
          (gptel-runner-output-directory gptel-runner-job-directory)
          (default-directory (file-name-as-directory gptel-runner-job-directory)))
     (unwind-protect (progn ,@body)
       (delete-directory gptel-runner-job-directory t))))

(defun gptel-runner-canvas-test--invoke (name &optional args)
  "Call action NAME on ARGS and ensure its result survives the JSON wire."
  (let* ((fn (cdr (assoc name (gptel-runner-canvas-actions))))
         (result (funcall fn nil args)))
    (json-parse-string (json-serialize result) :object-type 'alist)))

(defun gptel-runner-canvas-test--register ()
  "Register a small local workflow with an unselected arm."
  (puthash
   'tickets
   (gptel-runner-workflow-create
    :name 'tickets :options '(:auto-approve-tools t :allow-unconfirmed-tools t)
    :root (gptel-runner-branch
           :id 'choose :predicate (lambda (_run) t)
           :then (gptel-runner-elisp-step
                  :id 'work :function (lambda (run _node)
                                         (gptel-runner-get run 'ticket "empty")))
           :else (gptel-runner-elisp-step :id "work" :function #'ignore)))
   gptel-runner--workflows))

(provide 'gptel-runner-canvas-helpers)
;;; gptel-runner-canvas-helpers.el ends here
