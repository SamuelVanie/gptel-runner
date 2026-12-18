;;; gptel-runner-lifecycle-integration.el --- Request teardown -*- lexical-binding: t; -*-

(require 'gptel-runner-gptel-test)

(defun gptel-runner-lifecycle--start (&optional review)
  "Start a writer, optionally requesting REVIEW."
  (gptel-runner-register-agent 'writer :workspace-mode 'write)
  (gptel-runner-start
   (gptel-runner-agent-step :id 'write :agent 'writer :prompt "Inspect"
                            :pause-after review :save-as 'answer)
   :completion 'response :allow-writes t :allow-unconfirmed-tools t))

(defun gptel-runner-lifecycle--inactive (run fsm)
  "Check that RUN has released both slots and disarmed FSM."
  (should-not (gptel-runner-run-active-calls run))
  (should (zerop (gptel-runner-run-active-count run)))
  (should (zerop (gptel-runner-run-writer-active run)))
  (should-not (cl-find fsm gptel--request-alist :key #'cadr))
  (should-not (cl-some #'cdr (gptel-fsm-handlers fsm)))
  (should-not (gptel-runner-gptel-pending-interactions (car (gptel-runner-run-calls run)))))

(defun gptel-runner-lifecycle--propose (fsm)
  "Propose a test tool through FSM, even after it was retired."
  (gptel-runner-gptel-test--reply
   fsm nil "tool_calls" [(:id "attempt" :type "function"
                             :function (:name "runner_probe" :arguments "{}"))]))

(ert-deftest gptel-runner-lifecycle-hook-failure-retires-exact-transport ()
  (dolist (mode '(startup deferred next-round cancel))
    (ert-info ((format "Failure point %s" mode))
      (gptel-runner-gptel-test--with-transport
        (let* (events resume process original sibling
               (gptel--request-alist nil)
               (gptel-tools (list (gptel-make-tool
                                   :name "runner_probe" :description "Count invocations."
                                   :args nil :function (lambda () (push 'tool events) "result"))))
               (gptel-post-request-hook
                (list (lambda ()
                        (when (memq mode '(startup deferred next-round))
                          (error "Failed after registration")))))
               (gptel-prompt-transform-functions
                (when (eq mode 'deferred)
                  (list (lambda (done _fsm) (setq resume done)))))
               (gptel-runner-event-hook
                (list (lambda (event)
                        (when (memq (gptel-runner-event-type event) '(call-failed call-cancelled))
                          (push 'published events))))))
          (unwind-protect
              (cl-letf (((symbol-function 'gptel-curl-get-response)
                         (lambda (fsm)
                           (push fsm requests)
                           (when (or (not (eq mode 'next-round)) (cdr requests))
                             (let* ((info (gptel-fsm-info fsm))
                                    (other (gptel-make-fsm :info (list :buffer (plist-get info :buffer)))))
                               (setq original (plist-get info :callback)
                                     process (make-pipe-process :name "runner-probe" :noquery t)
                                     sibling (cons 'sibling (cons other (lambda () (push 'wrong events)))))
                               (push sibling gptel--request-alist)
                               (push (cons process
                                           (cons fsm (lambda ()
                                                       (push 'abort events)
                                                       (gptel-runner-lifecycle--propose fsm)
                                                       (signal 'quit nil))))
                                     gptel--request-alist)
                               (plist-put info :post
                                          (list (lambda (_) (push 'post events) (error "Broken post"))
                                                (lambda (_) (push 'last events)))))))))
                (let* ((gptel-post-request-hook
                        (unless (eq mode 'next-round) gptel-post-request-hook))
                       (run (gptel-runner-lifecycle--start))
                       (call (car (gptel-runner-run-calls run)))
                       (fsm (gptel-runner-call-fsm call))
                       (info (gptel-fsm-info fsm)))
                  (pcase mode
                    ;; An optional supervisor may handle the hook error itself.
                    ('deferred (ignore-errors (funcall resume)))
                    ('next-round
                     (let ((gptel-post-request-hook (list (lambda () (error "Next round failed")))))
                       (ignore-errors (gptel-runner-lifecycle--propose fsm))))
                    ('cancel (gptel-abort (gptel-runner-call-buffer call))))
                  (should (eq (gptel-runner-run-state run)
                              (if (eq mode 'cancel) 'cancelled 'failed)))
                  (should (equal gptel--request-alist (list sibling)))
                  (should-not (process-live-p process))
                  (gptel-runner-lifecycle--inactive run fsm)
                  (funcall original "Too late" info)
                  (gptel-runner-lifecycle--propose fsm)
                  (gptel--fsm-transition fsm 'TOOL)
                  (should-not (gptel-runner-call-response-parts call))
                  (should (equal (reverse events)
                                 (append (when (eq mode 'next-round) '(tool))
                                         '(abort post last published))))
                  (should-not (gptel-runner-call-retry-timer call))))
            (when (and process (process-live-p process)) (delete-process process))))))))

(ert-deftest gptel-runner-lifecycle-cancel-before-transport-registration ()
  (gptel-runner-gptel-test--with-transport
    (let ((gptel--request-alist nil) (aborts 0))
      (cl-letf (((symbol-function 'gptel-curl-get-response)
                 (lambda (fsm)
                   (gptel-runner-abort-call (plist-get (gptel-fsm-info fsm) :context))
                   (push (cons 'transport (cons fsm (lambda () (cl-incf aborts))))
                         gptel--request-alist))))
        (let* ((run (gptel-runner-lifecycle--start))
               (call (car (gptel-runner-run-calls run))))
          (should (= 1 aborts))
          (should (eq (gptel-runner-run-state run) 'cancelled))
          (gptel-runner-lifecycle--inactive run (gptel-runner-call-fsm call)))))))

(ert-deftest gptel-runner-lifecycle-feedback-rollback-respects-cleanup-cancellation ()
  (gptel-runner-gptel-test--with-transport
    (let* ((run (gptel-runner-lifecycle--start t))
           (call (car (gptel-runner-run-calls run))))
      (gptel-runner-gptel-test--reply (pop requests) "Draft" "stop")
      (let ((gptel-prompt-transform-functions
             (list (lambda (fsm)
                     (plist-put (gptel-fsm-info fsm) :post
                                (list (lambda (_) (gptel-runner-abort-call call))))
                     (error "Feedback setup failed")))))
        (should-error (gptel-runner-gptel-feedback call "Revise")))
      (should (eq (gptel-runner-run-state run) 'cancelled))
      (should (eq (gptel-runner-call-state call) 'cancelled))
      (should-not requests)
      (gptel-runner-lifecycle--inactive run (gptel-runner-call-fsm call)))))

(ert-deftest gptel-runner-lifecycle-transform-abandonment-disposes-prompt ()
  (dolist (action '(signal cancel))
    (gptel-runner-gptel-test--with-transport
      (let* (resume prompt
             (gptel-prompt-transform-functions
              (list (lambda (done _fsm)
                      (setq resume done prompt (current-buffer))
                      (when (eq action 'signal) (error "Failed transform")))))
             (run (gptel-runner-lifecycle--start))
             (call (car (gptel-runner-run-calls run)))
             (fsm (gptel-runner-call-fsm call)))
        (when (eq action 'cancel) (gptel-runner-abort-call call))
        (should (eq (gptel-runner-run-state run)
                    (if (eq action 'cancel) 'cancelled 'failed)))
        (should (bufferp prompt))
        (should-not (buffer-live-p prompt))
        (funcall resume)
        (should-not requests)
        (gptel-runner-lifecycle--inactive run fsm)))))

(ert-deftest gptel-runner-lifecycle-terminal-cleanups-run-once ()
  (dolist (state '(ERRS ABRT DONE feedback))
    (gptel-runner-gptel-test--with-transport
      (let* ((run (gptel-runner-lifecycle--start (eq state 'feedback)))
             (call (car (gptel-runner-run-calls run)))
             (fsm (pop requests))
             posts)
        (when (eq state 'feedback)
          (gptel-runner-gptel-test--reply fsm "Draft" "stop")
          (gptel-runner-gptel-feedback call "Revise")
          (setq fsm (pop requests)))
        (let ((info (gptel-fsm-info fsm)))
          (plist-put info :post
                     (list (lambda (_) (push 1 posts) (error "Cleanup failed"))
                           (lambda (_) (push 2 posts) (signal 'quit nil))
                           (lambda (_) (push 3 posts))))
          (unless (eq state 'DONE)
            (plist-put info :http-status "400")
            (plist-put info :error "Original error"))
          ;; Native handlers re-signal, supervised handlers can consume it.
          (ignore-errors
           (if (eq state 'DONE)
               (gptel-runner-gptel-test--reply fsm "Done" "stop")
             (gptel--fsm-transition fsm (if (eq state 'feedback) 'ERRS state))))
          (gptel--fsm-transition fsm 'ERRS)
          (should (equal posts '(3 2 1)))
          (gptel-runner-lifecycle--inactive run fsm)
          (should (eq (gptel-runner-call-state call)
                      (pcase state ('DONE 'succeeded) ('ERRS 'failed)
                             ('ABRT 'cancelled) ('feedback 'waiting-feedback))))
          (when (eq state 'feedback)
            (should-not (plist-get (gptel-runner-call-driver-data call) :feedback-active))
            (gptel-runner-gptel-feedback call "Try again")
            (should (pop requests))))))))

(ert-deftest gptel-runner-lifecycle-post-tool-failure-drains-all-cleanups ()
  (dolist (action '(return cancel))
    (gptel-runner-gptel-test--with-transport
      (let* ((gptel-confirm-tool-calls t)
             (run (gptel-runner-lifecycle--start))
             (call (car (gptel-runner-run-calls run)))
             (fsm (pop requests))
             (info (gptel-fsm-info fsm))
             posts)
        (plist-put info :post-tool
                   (list (lambda (_) (push 1 posts) (error "Tool cleanup failed"))
                         (lambda (_) (push 2 posts))))
        (plist-put info :post (list (lambda (_) (push 3 posts))))
        (if (eq action 'cancel)
            (gptel-runner-abort-call call)
          (ignore-errors
            (gptel-runner-gptel-test--reply
             fsm nil "tool_calls" [(:id "read" :type "function"
                                        :function (:name "runner_missing" :arguments "{}"))])))
        (should (eq (gptel-runner-run-state run)
                    (if (eq action 'cancel) 'cancelled 'failed)))
        (should (equal posts '(3 2 1)))
        (should-not (plist-get info :post-tool))
        (should-not requests)
        (gptel-runner-lifecycle--inactive run fsm)))))

(ert-deftest gptel-runner-lifecycle-native-dismissal-resumes-owner-once ()
  (gptel-runner-gptel-test--with-transport
    (let ((gptel-confirm-tool-calls t))
      (gptel-runner-register-agent 'reader)
      (let* ((run (gptel-runner-start
                   (gptel-runner-agent-step :agent 'reader :prompt "Read")
                   :completion 'response))
             (call (car (gptel-runner-run-calls run)))
             (fsm (pop requests)))
        (gptel-runner-gptel-test--reply
         fsm nil "tool_calls"
         [(:id "one" :type "function" :function (:name "runner_read" :arguments "{}"))
          (:id "two" :type "function" :function (:name "runner_read" :arguments "{}"))])
        (let* ((entry (car (gptel-runner-gptel--interactions call)))
               (overlay (plist-get entry :overlay))
               (tools (plist-get entry :tools)))
          (with-current-buffer (overlay-buffer overlay)
            (goto-char (overlay-start overlay))
            (call-interactively #'gptel--reject-tool-calls))
          (should-not (overlay-buffer overlay))
          (should-not (gptel-runner-gptel-pending-interactions call))
          (should-error (gptel--reject-tool-calls tools overlay) :type 'user-error)
          (should-error (gptel--accept-tool-calls tools overlay) :type 'user-error))
        (should (equal requests (list fsm)))
        (should (eq (gptel-runner-call-state call) 'running))
        (let ((messages (plist-get (plist-get (gptel-fsm-info fsm) :data) :messages)))
          (should (= 2 (cl-count "Tool call rejected by user." messages
                                 :test #'equal :key (lambda (item) (plist-get item :content))))))
        (gptel-runner-gptel-test--reply (pop requests) "Done" "stop")
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (gptel-runner-lifecycle--inactive run fsm)))))

(defun gptel-runner-lifecycle--stale-approval (action)
  "Try ACTION from the previous approval while its FSM awaits the next one."
  (gptel-runner-gptel-test--with-transport
    (let ((gptel-confirm-tool-calls t))
      (gptel-runner-register-agent 'reader)
      (let* ((run (gptel-runner-start
                   (gptel-runner-agent-step :agent 'reader :prompt "Read")
                   :completion 'response))
             (call (car (gptel-runner-run-calls run)))
             (fsm (pop requests))
             (info (gptel-fsm-info fsm))
             inspector)
        (gptel-runner-gptel-test--reply
         fsm nil "tool_calls"
         [(:id "old" :type "function" :function (:name "runner_read" :arguments "{}"))])
        (let* ((entry (car (gptel-runner-gptel--interactions call)))
               (overlay (plist-get entry :overlay))
               (tools (plist-get entry :tools)))
          (unwind-protect
              (progn
                (when (eq action 'inspect)
                  (save-window-excursion
                    (gptel--inspect-tool-calls tools info overlay)
                    (setq inspector (get-buffer "*gptel-tool-calls*")))
                  (with-current-buffer inspector
                    (let ((inhibit-read-only t))
                      (goto-char (point-min))
                      (search-forward ":args nil")
                      (replace-match ":args (:key \"stale\")" t t))
                    (should (buffer-modified-p))))
                (gptel--reject-tool-calls tools overlay)
                (should (eq fsm (pop requests)))
                (gptel-runner-gptel-test--reply
                 fsm nil "tool_calls"
                 [(:id "new" :type "function" :function (:name "runner_read" :arguments "{}"))])
                (let ((pending (gptel-runner-gptel-pending-interactions call))
                      (history (copy-tree (plist-get (plist-get info :data) :messages) t)))
                  (should (= (length pending) 1))
                  (pcase action
                    ('steer
                     (with-current-buffer (gptel-runner-call-buffer call)
                       (cl-letf (((symbol-function 'read-string)
                                  (lambda (&rest _) (ert-fail "Prompted for stale steering"))))
                         (ignore-error user-error (gptel--steer-tool-calls tools overlay info)))))
                    ('inspect
                     ;; Native inspection injects edits before invoking accept.
                     (with-current-buffer inspector
                       (cl-letf (((symbol-function 'gptel--inject-tool-call)
                                  (lambda (&rest _) (ert-fail "Applied a stale edit"))))
                         (ignore-error user-error (gptel--inspect-accept-tool-calls)))))
                    ('callback (funcall (caddar tools) "Late result")))
                  (should-not requests)
                  (should-not (plist-get info :steering-message))
                  (should-not (plist-get info :tool-result))
                  (should (equal history (plist-get (plist-get info :data) :messages)))
                  (should (equal pending (gptel-runner-gptel-pending-interactions call)))
                  (should (eq 'waiting-confirmation (gptel-runner-call-state call)))
                  (gptel-runner-gptel-answer-interaction call (plist-get (car pending) :id) t))
                (should (eq fsm (pop requests)))
                (should-not requests)
                (let* ((messages (plist-get (plist-get info :data) :messages))
                       (result (aref messages (1- (length messages)))))
                  (should (equal "new" (plist-get result :tool_call_id)))
                  (should (equal "repository findings" (plist-get result :content))))
                (gptel-runner-gptel-test--reply fsm "Done" "stop")
                (should (eq 'succeeded (gptel-runner-run-state run))))
            (when (buffer-live-p inspector) (kill-buffer inspector))))))))

(ert-deftest gptel-runner-lifecycle-stale-steering-cannot-reject-next-approval ()
  (gptel-runner-lifecycle--stale-approval 'steer))

(ert-deftest gptel-runner-lifecycle-stale-inspection-cannot-edit-next-approval ()
  (gptel-runner-lifecycle--stale-approval 'inspect))

(ert-deftest gptel-runner-lifecycle-stale-result-cannot-complete-next-approval ()
  (gptel-runner-lifecycle--stale-approval 'callback))

(provide 'gptel-runner-lifecycle-integration)
;;; gptel-runner-lifecycle-integration.el ends here
