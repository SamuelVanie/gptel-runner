;;; gptel-runner-jobs-panel-test.el --- Node panel tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-runner-jobs-panel)

(defmacro gptel-runner-panel-test--with-panel (&rest body)
  "Render a panel with two current requests and evaluate BODY."
  (declare (indent 0))
  `(let* ((gptel-runner-dashboard-refresh-interval nil)
          (call (copy-tree '(:id "c1" :epoch 2 :generation 3 :node inspect :agent reader
                  :state waiting-confirmation :outside-access nil)))
          (first (copy-tree '(:id "i1" :call-id "c1" :epoch 2 :generation 3
                   :source-buffer "reader" :outside-access t
                   :tools ((:name "Read" :args (:file_path "/outside/a"))))))
          (second '(:id "i2" :call-id "c1" :epoch 2 :generation 3
                    :source-buffer "child" :tools ((:name "Shell" :args (:command "ls")))))
          (run (list :id "run1" :workflow 'demo :state 'running :epoch 2 :generation 0
                     :calls (list call)
                     :interactions (list first second
                                         '(:id "old" :call-id "c1" :epoch 1)
                                         '(:id "other" :call-id "c2" :epoch 2))))
          (status 'queued) sent)
     (with-temp-buffer
       (gptel-runner-panel-mode)
       (setq-local gptel-runner-background--target '(background-call "run1" 2 "c1"))
       (cl-letf (((symbol-function 'gptel-runner-invocation-get) (lambda (_) run))
                 ((symbol-function 'gptel-runner-invocation-call)
                  (lambda (&rest _) '(:workspace "/project/" :prompt "Inspect")))
                 ((symbol-function 'gptel-runner-job-command)
                  (lambda (_run operation arguments)
                    (push (cons operation arguments) sent)
                    '(:id "cmd1" :status queued)))
                 ((symbol-function 'gptel-runner-job-command-status)
                  (lambda (&rest _) (list :id "cmd1" :status status
                                          :error (when (eq status 'rejected) "Stale request"))))
                 ((symbol-function 'pop-to-buffer)
                  (lambda (&rest _) (ert-fail "Decision opened another buffer"))))
         (gptel-runner-panel-refresh)
         ,@body))))

(ert-deftest gptel-runner-panel-pause-for-feedback-requires-a-started-agent ()
  (gptel-runner-panel-test--with-panel
    (setf (plist-get run :epoch) 2
          (plist-get run :interactions) nil
          (plist-get call :kind) 'agent
          (plist-get call :state) 'ready
          (plist-get run :calls) (list call))
    (gptel-runner-panel-refresh)
    (should-not (string-search "Pause for feedback" (buffer-string)))
    (should (string-search "Cancel node" (buffer-string)))
    (should-error (gptel-runner-background-command 'pause-call) :type 'user-error)
    (should-not sent)
    (dolist (state '(running waiting-tool waiting-confirmation retry-wait))
      (setf (plist-get call :state) state)
      (gptel-runner-panel-refresh)
      (should (string-search "Pause for feedback" (buffer-string))))
    (setf (plist-get call :kind) 'elisp)
    (gptel-runner-panel-refresh)
    (should-not (string-search "Pause for feedback" (buffer-string)))))

(ert-deftest gptel-runner-panel-rejects-a-new-generation-behind-a-button ()
  (gptel-runner-panel-test--with-panel
    (setf (plist-get call :state) 'waiting-feedback)
    (gptel-runner-panel-refresh)
    (search-forward "Accept response")
    (setf (plist-get run :calls) (list (plist-put (copy-sequence call) :generation 4)))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (ert-fail "Stale prompt"))))
      (should-error (button-activate (button-at (1- (point)))) :type 'user-error))
    (should-not sent)))

(ert-deftest gptel-runner-panel-edits-only-the-displayed-queued-instruction ()
  (gptel-runner-panel-test--with-panel
    (setf (plist-get call :kind) 'agent
          (plist-get call :steering-pending) t
          (plist-get run :calls) (list call))
    (cl-letf (((symbol-function 'gptel-runner-invocation-call)
               (lambda (&rest _) '(:steering (("first" . "Same") ("second" . "Same")))))
              ((symbol-function 'read-string) (lambda (_ text &rest _) (concat text " revised")))
              ((symbol-function 'y-or-n-p) (lambda (_) t)))
      (gptel-runner-panel-refresh)
      (search-forward "Edit instruction")
      (button-activate (button-at (1- (point))))
      (should (equal (car sent) '(steer-edit :steering-id "first" :generation 3
                                  :text "Same revised" :call-id "c1" :call-epoch 2)))
      (goto-char (point-min))
      (search-forward "Submitted — awaiting worker update")
      (search-forward "Remove instruction")
      (button-activate (button-at (1- (point))))
      (should (equal (car sent) '(steer-edit :steering-id "second" :generation 3
                                  :call-id "c1" :call-epoch 2)))
      (setf (plist-get run :epoch) 3)
      (gptel-runner-panel-refresh)
      (should-not (string-search "Queued instructions" (buffer-string)))
      (should-error (gptel-runner-background-edit-steering) :type 'user-error)
      (should (length= sent 2)))))

(ert-deftest gptel-runner-panel-pending-feedback-blocks-another-revision ()
  (gptel-runner-panel-test--with-panel
    (setf (plist-get call :kind) 'agent
          (plist-get call :state) 'waiting-feedback
          (plist-get call :feedback-active) t
          (plist-get run :calls) (list call))
    (gptel-runner-panel-refresh)
    (should (string-search "Agent revising" (buffer-string)))
    (should-not (string-search "Send feedback" (buffer-string)))
    (should-not (string-search "Accept response" (buffer-string)))
    (should-error (gptel-runner-background-feedback) :type 'user-error)
    (should-error (gptel-runner-background-accept) :type 'user-error)
    (should-not sent)
    (setf (plist-get call :feedback-active) nil)
    (gptel-runner-panel-refresh)
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Again")))
      (gptel-runner-background-feedback)
      (should (equal sent '((feedback :feedback "Again" :call-id "c1" :call-epoch 2
                                      :generation 3)))))))

(ert-deftest gptel-runner-panel-approves-displayed-snapshot-once ()
  (gptel-runner-panel-test--with-panel
    (should (string-match-p "Needs your approval · 2 requests" (buffer-string)))
    (should (string-match-p "/outside/a" (buffer-string)))
    ;; A request arriving after render must not be added to this approval.
    (push '(:id "new" :call-id "c1" :epoch 2 :generation 3 :tools nil)
          (plist-get run :interactions))
    (let ((action (alist-get 'approve gptel-runner-panel--actions)))
      (funcall action)
      (should (equal sent '((approve-all :call-id "c1" :call-epoch 2 :generation 3
                                       :interaction-ids ("i1" "i2") :allow-outside nil))))
      (should-error (funcall action) :type 'user-error))
    (should (string-match-p "queued" (buffer-string)))
    (should (= (length sent) 1))))

(ert-deftest gptel-runner-panel-outside-option-is-explicit-and-revocable ()
  (gptel-runner-panel-test--with-panel
    (should (string-match-p "Other tool confirmations and file reviews still apply" (buffer-string)))
    (gptel-runner-panel-allow-outside)
    (should (plist-get (cdar sent) :allow-outside))
    (setf (plist-get call :outside-access) t)
    (gptel-runner-panel-refresh)
    (should (string-match-p "Revoke outside access" (buffer-string)))))

(ert-deftest gptel-runner-panel-auto-approval-is-explicit-and-run-wide ()
  (gptel-runner-panel-test--with-panel
    (let ((confirm nil) (prompts 0))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_prompt) (cl-incf prompts) confirm)))
        (search-forward "Auto-approve all tools for this run")
        (should-error (button-activate (button-at (1- (point)))) :type 'user-error)
        (should-not sent)
        (setq confirm t)
        (call-interactively (key-binding (kbd "u")))
        (should (equal sent '((auto-approve-tools :run-epoch 2 :generation 0 :enabled t))))
        (should (string-match-p "auto-approve-tools · queued" (buffer-string)))
        (setq-local gptel-runner-background--target '(background-run "run1"))
        (setf (plist-get run :auto-approve-tools) t
              (plist-get run :interactions) nil)
        (gptel-runner-panel-refresh)
        (goto-char (point-min))
        (search-forward "Turn off auto-approval for this run")
        ;; A change elsewhere must not turn a displayed disable into an enable.
        (setf (plist-get run :auto-approve-tools) nil)
        (button-activate (button-at (1- (point))))
        (should (equal (car sent) '(auto-approve-tools :run-epoch 2 :generation 0 :enabled nil)))
        (should (= prompts 2))
        (setf (plist-get run :state) 'succeeded)
        (gptel-runner-panel-refresh)
        (should-error (call-interactively (key-binding (kbd "u"))) :type 'user-error)
        (should (= (length sent) 2))))))

(ert-deftest gptel-runner-panel-decides-child-request-at-point-once ()
  (dolist (key '("y" "d"))
    (gptel-runner-panel-test--with-panel
      (should-error (call-interactively (key-binding (kbd key))) :type 'user-error)
      (search-forward "Shell")
      (call-interactively (key-binding (kbd key)))
      (should (equal sent
                     (if (equal key "y")
                         '((approve :call-id "c1" :call-epoch 2 :generation 3
                                    :interaction-id "i2"))
                       '((deny :call-id "c1" :call-epoch 2 :generation 3
                               :interaction-ids ("i2"))))))
      (should-error (call-interactively (key-binding (kbd key))) :type 'user-error)
      (should (= (length sent) 1)))))

(ert-deftest gptel-runner-panel-questions-keep-their-own-actions ()
  (gptel-runner-panel-test--with-panel
    (let* ((batch '(:id "q1" :call-id "c1" :epoch 2 :generation 3 :kind question
                    :source-buffer "Planner"
                    :questions ((:question "Which version?"
                                 :choices ((:value "Stable" :description "Tagged release"
                                            :recommended t))))))
           (pending (cons batch (list first second))))
      (setf (plist-get run :interactions) pending)
      (gptel-runner-panel-refresh)
      (should (string-match-p "1 question · 2 approvals"
                              (gptel-runner-jobs-ui--interaction-summary pending)))
      (search-forward "Questions from Planner")
      (should-error (gptel-runner-panel-approve-selection) :type 'user-error)
      (search-forward "Stable (recommended) — Tagged release")
      (search-forward "Cancel questions")
      (button-activate (button-at (1- (point))))
      (should (equal (car sent) '(cancel-questions :call-id "c1" :call-epoch 2
                                                  :generation 3 :interaction-id "q1")))
      (gptel-runner-panel-approve-all)
      (should (equal (plist-get (cdar sent) :interaction-ids) '("i1" "i2"))))))

(ert-deftest gptel-runner-job-answer-requires-a-target-and-nonblank-answers ()
  (let ((args '(:call-id "c1" :call-epoch 2 :generation 0 :interaction-id "q1")))
    (gptel-runner-jobs--validate-command-arguments 'cancel-questions args)
    (gptel-runner-jobs--validate-command-arguments 'answer (append args '(:answers ("Yes"))))
    (dolist (answers '(nil ("") ("  ") (1) ("valid" . "extra")))
      (should-error (gptel-runner-jobs--validate-command-arguments
                     'answer (append args (list :answers answers)))))
    (should-error (gptel-runner-jobs--validate-command-arguments
                   'cancel-questions (append args '(:answers ("Yes")))))
    (dolist (key '(:call-id :call-epoch :generation :interaction-id))
      (let ((missing (copy-sequence args)))
        (cl-remf missing key)
        (should-error (gptel-runner-jobs--validate-command-arguments 'cancel-questions missing))
        (should-error (gptel-runner-jobs--validate-command-arguments
                       'answer (append missing '(:answers ("Yes")))))))))

(ert-deftest gptel-runner-panel-decides-only-parent-and-child-requests-in-region ()
  (dolist (key '("y" "d"))
    (gptel-runner-panel-test--with-panel
      (let ((transient-mark-mode t))
        (push '(:id "before" :call-id "c1" :epoch 2 :generation 3 :source-buffer "sibling")
              (plist-get run :interactions))
        (gptel-runner-panel-refresh)
        (search-forward "/outside/a")
        (push-mark (point) t t)
        (search-forward "Shell")
        (push '(:id "new" :call-id "c1" :epoch 2 :generation 3)
              (plist-get run :interactions))
        (call-interactively (key-binding (kbd key)))
        (should (equal sent
                       (if (equal key "y")
                           '((approve-all :call-id "c1" :call-epoch 2 :generation 3
                                          :interaction-ids ("i1" "i2") :allow-outside nil))
                         '((deny :call-id "c1" :call-epoch 2 :generation 3
                                 :interaction-ids ("i1" "i2"))))))
        (should-not (region-active-p))))))

(ert-deftest gptel-runner-panel-denies-all-shown-without-cancelling-node ()
  (gptel-runner-panel-test--with-panel
    (push '(:id "new" :call-id "c1" :epoch 2 :generation 3) (plist-get run :interactions))
    (call-interactively (key-binding (kbd "D")))
    (should (equal sent '((deny :call-id "c1" :call-epoch 2 :generation 3
                                :interaction-ids ("i1" "i2")))))
    (should (string-match-p "Deny all 1 pending" (buffer-string)))
    (should (string-match-p "Reject & cancel node" (buffer-string)))))

(ert-deftest gptel-runner-panel-region-skips-requests-with-submitted-decisions ()
  (gptel-runner-panel-test--with-panel
    (let ((transient-mark-mode t))
      (search-forward "/outside/a")
      (call-interactively (key-binding (kbd "y")))
      (push-mark (point) t t)
      (search-forward "Shell")
      (call-interactively (key-binding (kbd "d")))
      (should (equal sent '((deny :call-id "c1" :call-epoch 2 :generation 3
                                  :interaction-ids ("i2"))
                            (approve :call-id "c1" :call-epoch 2 :generation 3
                                     :interaction-id "i1")))))))

(ert-deftest gptel-runner-panel-disappearing-request-clears-keyboard-target ()
  (gptel-runner-panel-test--with-panel
    (search-forward "/outside/a")
    (setf (plist-get run :interactions) (list second))
    (gptel-runner-panel-refresh)
    (should (= (point) (point-min)))
    (should-error (call-interactively (key-binding (kbd "y"))) :type 'user-error)
    (should-not sent)))

(ert-deftest gptel-runner-panel-auto-refresh-waits-for-active-region ()
  (let ((gptel-runner-dashboard-refresh-interval 1)
        (transient-mark-mode t) timer-function refreshed)
    (save-window-excursion
      (with-temp-buffer
        (set-window-buffer (selected-window) (current-buffer))
        (cl-letf (((symbol-function 'run-with-timer)
                   (lambda (_delay _interval function) (setq timer-function function)))
                  ((symbol-function 'gptel-runner-panel-refresh) (lambda () (setq refreshed t))))
          (gptel-runner-panel-mode)
          (let ((inhibit-read-only t)) (insert "two requests"))
          (push-mark (point-min) t t)
          (funcall timer-function)
          (should-not refreshed)
          (deactivate-mark)
          (funcall timer-function)
          (should refreshed))))))

(ert-deftest gptel-runner-panel-rejected-receipt-is-visible-and-retryable ()
  (gptel-runner-panel-test--with-panel
    (gptel-runner-panel-approve-all)
    (should-not (alist-get 'approve gptel-runner-panel--actions))
    (setq status 'rejected)
    (gptel-runner-panel-refresh)
    (should (string-match-p "rejected — Stale request" (buffer-string)))
    (should (alist-get 'approve gptel-runner-panel--actions))))

(ert-deftest gptel-runner-panel-refresh-keeps-focused-action ()
  (gptel-runner-panel-test--with-panel
    (goto-char (point-min))
    (search-forward "Approve once")
    (backward-char 3)
    (let ((key (button-get (button-at (point)) 'runner-action)))
      (push '(:operation pause :receipt (:id "earlier" :status queued))
            gptel-runner-panel--receipts)
      (gptel-runner-panel-refresh)
      (should (equal (button-get (button-at (point)) 'runner-action) key)))))

(ert-deftest gptel-runner-panel-no-grant-option-for-ordinary-confirmations ()
  (gptel-runner-panel-test--with-panel
    (setf (plist-get first :outside-access) nil)
    (gptel-runner-panel-refresh)
    (should-not (string-match-p "allow outside paths" (buffer-string)))
    (should-error (gptel-runner-panel-allow-outside) :type 'user-error)))

(ert-deftest gptel-runner-panel-refresh-preserves-reading-position-and-removes-stale-focus ()
  (gptel-runner-panel-test--with-panel
    (goto-char (point-min))
    (search-forward "/outside/a")
    (let ((location (gptel-runner-panel--location (point))))
      (push '(:operation pause :receipt (:id "earlier" :status queued))
            gptel-runner-panel--receipts)
      (gptel-runner-panel-refresh)
      (should (equal (gptel-runner-panel--location (point)) location)))
    (search-forward "Approve once")
    (backward-char 2)
    (setf (plist-get run :interactions) (list second))
    (gptel-runner-panel-refresh)
    (should-not (button-at (point)))
    (should (= (point) (point-min)))))

(ert-deftest gptel-runner-dashboard-fold-preserves-other-runs ()
  (let ((gptel-runner-dashboard--collapsed '((background-run "a")))
        (gptel-runner-dashboard-entry-functions
         (list (lambda () '(((background-run "a") [])
                            ((background-call "a" 1 "c") [])
                            ((background-run "b") [])
                            ((background-call "b" 1 "d") []))))))
    (cl-letf (((symbol-function 'gptel-runner-ui--local-entries) #'ignore))
      (should (equal (mapcar #'car (gptel-runner-ui--entries))
                     '((background-run "a") (background-run "b")
                       (background-call "b" 1 "d")))))))

(ert-deftest gptel-runner-jobs-batch-command-schema-requires-exact-identities ()
  (let ((args '(:call-id "c1" :call-epoch 2 :generation 0
                :interaction-ids ("i1" "i2"))))
    (dolist (operation '(approve-all deny))
      (gptel-runner-jobs--validate-command-arguments operation args)
      (dolist (invalid '(nil ("i1" "i1") (all)))
        (should-error
         (gptel-runner-jobs--validate-command-arguments
          operation (plist-put (copy-sequence args) :interaction-ids invalid))))
      (dolist (key '(:call-id :call-epoch :generation :interaction-ids))
        (let ((missing (copy-sequence args)))
          (cl-remf missing key)
          (should-error (gptel-runner-jobs--validate-command-arguments operation missing)))))
    (gptel-runner-jobs--validate-command-arguments 'approve-all (append args '(:allow-outside t)))
    (should-error (gptel-runner-jobs--validate-command-arguments
                   'approve-all (append args '(:allow-outside everything))))
    (should-error (gptel-runner-jobs--validate-command-arguments
                   'deny (append args '(:allow-outside t))))))

(ert-deftest gptel-runner-background-command-keeps-current-buffer ()
  (gptel-runner-panel-test--with-panel
    (let ((buffer (current-buffer)))
      (should-error (gptel-runner-background-command 'accept '(:result "Reviewed"))
                    :type 'user-error)
      (should-not sent)
      (setf (plist-get call :state) 'waiting-feedback)
      (gptel-runner-background-command 'accept '(:result "Reviewed"))
      (should (eq buffer (current-buffer)))
      (should (eq (caar sent) 'accept)))))

(ert-deftest gptel-runner-panel-offers-rerun-only-after-the-worker-closes ()
  (gptel-runner-panel-test--with-panel
    (setq-local gptel-runner-background--target '(background-run "run1"))
    (setf (plist-get run :state) 'failed
          (plist-get run :phase) 'closing)
    (gptel-runner-panel-refresh)
    (should (string-search "interrupted" (buffer-string)))
    (should-not (string-search "New run from start" (buffer-string)))
    (cl-letf (((symbol-function 'gptel-runner-invocation-live-p) (lambda (_) t)))
      (gptel-runner-panel-refresh)
      (should (string-search "Retry checkpoint" (buffer-string)))
      (should-not (string-search "New run from start" (buffer-string)))
      (should-not (gptel-runner-jobs-ui--available-p 'rerun)))
    (setf (plist-get run :phase) 'closed)
    (gptel-runner-panel-refresh)
    (should (string-search "New run from start" (buffer-string)))
    (should (gptel-runner-jobs-ui--available-p 'rerun))))

(ert-deftest gptel-runner-panel-historical-attempts-are-inspection-only ()
  (gptel-runner-panel-test--with-panel
    (setf (plist-get call :state) 'waiting-feedback
          (plist-get call :outside-access) t
          (plist-get run :calls)
          (list call '(:id "c2" :epoch 2 :node inspect :state succeeded)))
    (gptel-runner-panel-refresh)
    (dolist (label '("Send feedback" "Accept response" "Cancel node" "Revoke outside access"))
      (should-not (string-search label (buffer-string))))
    (dolist (op '(feedback accept cancel-call revoke-outside))
      (should-not (gptel-runner-jobs-ui--available-p op))
      (should-error (gptel-runner-background-command op) :type 'user-error))
    (should-not sent)))

(ert-deftest gptel-runner-panel-approve-one-displayed-folder ()
  (gptel-runner-panel-test--with-panel
    (should-not (search-forward "remember folder" nil t))
    (setf (plist-get run :interactions)
          (list (append first '(:outside-folders ("/outside/" "/second/"))) second))
    (gptel-runner-panel-refresh)
    (search-forward "Approve + remember folder /outside/")
    (button-activate (button-at (1- (point))))
    (should (equal sent '((approve :call-id "c1" :call-epoch 2 :generation 3
                                  :interaction-id "i1" :allow-folder "/outside/"))))
    (let ((args (cdar sent)))
      (gptel-runner-jobs--validate-command-arguments 'approve args)
      (should-error (gptel-runner-jobs--validate-command-arguments
                     'approve (append args '(:allow-outside t))))
      (should-error (gptel-runner-jobs--validate-command-arguments 'reject args)))))

(provide 'gptel-runner-jobs-panel-test)
;;; gptel-runner-jobs-panel-test.el ends here
