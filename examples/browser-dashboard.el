;;; browser-dashboard.el --- Three scripted workflows in the browser -*- lexical-binding: t; -*-

;;; Commentary:

;; Load this file and call M-x gptel-runner-example-browser-dashboard.
;; The example uses its own fake drivers, and never changes the default.

;;; Code:

(require 'gptel-runner-canvas)
(load (expand-file-name "release-brief.el" (file-name-directory load-file-name)) nil t)

(gptel-runner-register-agent 'browser-example-author)

(gptel-runner-defworkflow browser-example-ticket (:completion response)
  (apply #'gptel-runner-sequence :id 'ticket
         (mapcar (lambda (id)
                   (gptel-runner-agent-step
                    :id id :agent 'browser-example-author
                    :prompt (format "Complete the %s step for this ticket." id)
                    :save-as id))
                 '(inspect implement test review))))

(defun gptel-runner-example-browser-runs ()
  "Run two tickets and a release brief with local scripted responses."
  (dolist (task '(("Fix duplicate rows on retry"
                   "The retry starts one row early."
                   "Resume after the last written row."
                   "All 18 export tests passed."
                   "The duplicate row regression is covered.")
                  ("Validate imported headers"
                   "An import can omit required columns."
                   "Check column names before reading rows."
                   "All 12 import tests passed."
                   "The error now identifies each missing header.")))
    (let ((driver (gptel-runner-fake-driver-create)))
      (cl-loop for answer in (cdr task) for n from 1
               do (gptel-runner-fake-queue
                   driver 'browser-example-author
                   (list :value answer :delay (* n 2))))
      (gptel-runner-start 'browser-example-ticket :goal (car task) :driver driver)))
  (let ((gptel-runner-example-release-brief-delay 3))
    (gptel-runner-example-release-brief-demo)))

(defun gptel-runner-example-browser-dashboard ()
  "Open the standalone Runner dashboard with three live scripted runs."
  (interactive)
  (gptel-runner-canvas-app)
  (gptel-runner-example-browser-runs)
  (gptel-runner-show-canvas))

(provide 'browser-dashboard)
;;; browser-dashboard.el ends here
