;;; gptel-runner-canvas-session-integration.el --- Dashboard instructions -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the dashboard against a real local gptel call with fake transport.

;;; Code:

(require 'gptel-runner-steering-integration)
(require 'gptel-runner-canvas)

(defun gptel-runner-canvas-session-test--select (run)
  "Select the read step of RUN as the browser would."
  (let ((args `((id . ,(gptel-runner-canvas--id run))
                (node . "node:read")
                (revision . ,(gptel-runner-canvas--revision run)))))
    (append args (gptel-runner-canvas-session--describe nil args))))

(ert-deftest gptel-runner-canvas-session-steer-edit-and-cancel ()
  (gptel-runner-steering-test--with-call
    (let* ((view (gptel-runner-canvas-session-test--select (gptel-runner-canvas--local-run run)))
           (args (append view '((operation . "steer") (text . "Inspect first")))))
      (should (equal "steer" (alist-get 'mode view)))
      (should (json-serialize view))
      (dolist (action (gptel-runner-canvas-session-actions))
        (should-not (assoc (car action) (gptel-runner-canvas-actions))))
      (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
        (should-error (gptel-runner-canvas-session--message nil args) :type 'user-error)
        (should-not (gptel-runner-steering-pending call)))
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (gptel-runner-canvas-session--message nil args)
        (let* ((queue (alist-get 'queue (gptel-runner-canvas-session--describe nil view)))
               (old (alist-get 'id (aref queue 0)))
               (edit (append view `((operation . "edit") (text . "Revised") (message . ,old)))))
          (should (equal (alist-get 'text (aref queue 0)) "Inspect first"))
          (gptel-runner-canvas-session--message nil edit)
          (should-error (gptel-runner-canvas-session--message nil edit) :type 'user-error)
          (should (equal (cdar (gptel-runner-steering-pending call)) "Revised"))
          (gptel-runner-canvas-session--message
           nil (append view `((operation . "cancel")
                              (message . ,(caar (gptel-runner-steering-pending call)))))))
        (should-not (gptel-runner-steering-pending call))
        (gptel-runner-gptel-test--reply fsm "Done" "stop")
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should-not requests)))))

(ert-deftest gptel-runner-canvas-session-recheck-generation-after-consent ()
  (gptel-runner-steering-test--with-call
    (let ((args (gptel-runner-canvas-session-test--select (gptel-runner-canvas--local-run run))))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_) (cl-incf (gptel-runner-call-generation call)))))
        (should-error
         (gptel-runner-canvas-session--message
          nil (append args '((operation . "steer") (text . "Too late"))))
         :type 'user-error))
      (cl-decf (gptel-runner-call-generation call))
      (should-not (gptel-runner-steering-pending call)))))

(ert-deftest gptel-runner-canvas-session-changes-use-selected-workspace ()
  (gptel-runner-steering-test--with-call
    (let ((args (gptel-runner-canvas-session-test--select (gptel-runner-canvas--local-run run)))
          accessed)
      (setf (gptel-runner-call-workspace call) default-directory)
      (push '(workspace . "/untrusted") args)
      (cl-letf (((symbol-function 'gptel-runner--git-output)
                 (lambda (path &rest flags)
                   (setq accessed path)
                   (should (member "--no-ext-diff" flags))
                   (should (member "--no-textconv" flags))
                   (make-string 70000 ?x))))
        (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
          (should-error (gptel-runner-canvas-session--changes nil args) :type 'user-error)
          (should-not accessed))
        (cl-letf (((symbol-function 'yes-or-no-p) #'always))
          (let ((preview (gptel-runner-canvas-session--changes nil args)))
            (should (equal accessed (file-truename default-directory)))
            (should (eq t (alist-get 'truncated preview)))
            (should (= (length (alist-get 'diff preview)) 65537))))))))

(ert-deftest gptel-runner-canvas-session-worker-feedback-has-receipt ()
  (let* ((call '(:id "reader" :epoch 7 :state waiting-feedback :generation 3 :kind agent))
         (run (list :id "job1" :state 'running :epoch 7 :generation 2 :calls (list call)))
         command)
    (cl-letf (((symbol-function 'gptel-runner-canvas--resolve) (lambda (_) run))
              ((symbol-function 'gptel-runner-canvas--call) (lambda (_ _) call))
              ((symbol-function 'yes-or-no-p) #'always)
              ((symbol-function 'gptel-runner-job-command)
               (lambda (worker op args receipt)
                 (setq command (list worker op args receipt))
                 '(:id "ack"))))
      (let* ((view (gptel-runner-canvas-session-test--select run))
             (args (append view '((operation . "feedback") (text . "Revise")))))
        (should (equal (alist-get 'mode view) "feedback"))
        (should (equal (alist-get 'receipt (gptel-runner-canvas-session--message nil args)) "ack"))
        (should (equal command (list run 'feedback '(:call-id "reader" :call-epoch 7
                                                     :generation 3 :feedback "Revise") t)))
        (setq call (cons :feedback-active (cons t call)))
        (setf (plist-get run :calls) (list call))
        (should-error (gptel-runner-canvas-session--message nil args) :type 'user-error)))))

(provide 'gptel-runner-canvas-session-integration)
;;; gptel-runner-canvas-session-integration.el ends here
