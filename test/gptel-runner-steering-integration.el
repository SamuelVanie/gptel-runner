;;; gptel-runner-steering-integration.el --- Edit pending instructions -*- lexical-binding: t; -*-

;;; Commentary:
;; Use the adapter's in-memory transport so no model sees test messages.

;;; Code:

(require 'gptel-runner-gptel-test)

(defmacro gptel-runner-steering-test--with-call (&rest body)
  "Run BODY in a real gptel turn with a queued transport."
  (declare (indent 0))
  `(gptel-runner-gptel-test--with-transport
     (gptel-runner-register-agent 'reader)
     (let* ((run (gptel-runner-start
                  (gptel-runner-agent-step :id 'read :agent 'reader :prompt "Read")
                  :completion 'response :max-requests 2))
            (call (car (gptel-runner-run-calls run)))
            (fsm (pop requests))
            (info (gptel-fsm-info fsm)))
       ,@body)))

(ert-deftest gptel-runner-steering-preserves-order-and-rejects-stale-edits ()
  (gptel-runner-steering-test--with-call
    (dolist (text '("First" "First" "Last"))
      (gptel-runner-steer call text))
    (let* ((queue (gptel-runner-steering-pending call))
           (first (caar queue))
           (second (caadr queue)))
      (should-not (equal first second))
      (should-error (gptel-runner-steering-edit call second " ") :type 'user-error)
      (gptel-runner-steering-edit call second "Middle")
      (should-error (gptel-runner-steering-edit call second nil) :type 'user-error)
      (gptel-runner-steering-edit call first nil)
      (should-error (gptel-runner-steering-edit call first "Again") :type 'user-error)
      (should (equal (mapcar #'cdr (gptel-runner-steering-pending call)) '("Middle" "Last")))
      (should-not requests)
      (gptel-runner-gptel-test--reply fsm "Draft" "stop")
      (should (eq (pop requests) fsm))
      (let ((messages (plist-get (plist-get info :data) :messages)))
        (should (equal "Middle\n\nLast" (plist-get (elt messages (1- (length messages))) :content))))
      (should-not (gptel-runner-steering-pending call))
      (should-error (gptel-runner-steering-edit call (caar (last queue)) nil) :type 'user-error)
      (gptel-runner-gptel-test--reply fsm "Done" "stop")
      (should (eq (gptel-runner-run-state run) 'succeeded)))))

(ert-deftest gptel-runner-steering-ignores-private-prompts-and-retired-generations ()
  (gptel-runner-steering-test--with-call
    (plist-put info :runner-steering (list gptel-runner-gptel--synthesis-prompt))
    (plist-put info :steering-message "Declined tool")
    (should-not (gptel-runner-steering-pending call))
    (gptel-runner-steer call "User instruction")
    (let ((id (caar (gptel-runner-steering-pending call))))
      (cl-incf (gptel-runner-call-generation call))
      (should-not (gptel-runner-steering-pending call))
      (should-error (gptel-runner-steering-edit call id nil) :type 'user-error)
      (cl-decf (gptel-runner-call-generation call))
      (gptel-runner-steering-edit call id nil)
      (should (equal (gptel-runner-gptel--steering-p info)
                     (list gptel-runner-gptel--synthesis-prompt)))
      (should (equal (plist-get info :steering-message) "Declined tool")))))

(ert-deftest gptel-runner-steering-dashboard-removes-last-without-extra-request ()
  (gptel-runner-steering-test--with-call
    (gptel-runner-steer call "Draft")
    (with-current-buffer (gptel-runner-call-buffer call)
      (cl-letf (((symbol-function 'read-string) (lambda (_ initial)
                                                  (should (equal initial "Draft"))
                                                  "")))
        (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
          (should-error (gptel-runner-dashboard-edit-steering) :type 'user-error))
        (should (gptel-runner-steering-pending call))
        (cl-letf (((symbol-function 'y-or-n-p) #'always))
          (gptel-runner-dashboard-edit-steering))))
    (should-not (gptel-runner-steering-pending call))
    (gptel-runner-gptel-test--reply fsm "Done" "stop")
    (should-not requests)
    (should (eq (gptel-runner-run-state run) 'succeeded))))

(ert-deftest gptel-runner-steering-dashboard-rechecks-after-minibuffer ()
  (gptel-runner-steering-test--with-call
    (dotimes (_ 2) (gptel-runner-steer call "Same"))
    (with-current-buffer (gptel-runner-call-buffer call)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ choices &rest _)
                   (should-not (equal (caar choices) (caadr choices)))
                   (caadr choices)))
                ((symbol-function 'read-string) (lambda (&rest _) "Changed")))
        (gptel-runner-dashboard-edit-steering)
        (should (equal (mapcar #'cdr (gptel-runner-steering-pending call)) '("Same" "Changed")))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _)
                     (gptel-runner-gptel-test--reply fsm "Draft" "stop")
                     "Too late")))
          (should-error (gptel-runner-dashboard-edit-steering) :type 'user-error))))
    (should (eq (pop requests) fsm))
    (should-not (gptel-runner-steering-pending call))
    (gptel-runner-gptel-test--reply fsm "Done" "stop")
    (should (eq (gptel-runner-run-state run) 'succeeded))))

(provide 'gptel-runner-steering-integration)
;;; gptel-runner-steering-integration.el ends here
