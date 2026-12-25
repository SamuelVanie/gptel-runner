;;; gptel-runner-tool-startup-integration.el --- Tool dispatch failures -*- lexical-binding: t; -*-

(require 'gptel-runner-gptel-test)

(defmacro gptel-runner-tool-startup--with-call (mode function &rest body)
  "Run BODY with an async test FUNCTION using approval MODE."
  (declare (indent 2))
  `(gptel-runner-gptel-test--with-transport
     (gptel-runner-register-agent 'reader)
     (let* ((gptel-confirm-tool-calls (not (eq ,mode 'unconfirmed)))
            (gptel-runner-headless (not (eq ,mode 'native)))
            (gptel-tools (list (gptel--make-tool
                                :name "runner_async" :description "Test delivery."
                                :async t :include t :function ,function)))
            (run (gptel-runner-start
                  (gptel-runner-agent-step :id 'read :agent 'reader :prompt "Read")
                  :completion 'response :auto-approve-tools (eq ,mode 'automatic)))
            (call (car (gptel-runner-run-calls run)))
            (fsm (pop requests))
            (info (gptel-fsm-info fsm)))
       ,@body)))

(defun gptel-runner-tool-startup--propose (fsm &optional pair)
  "Ask FSM to run the test tool, twice if PAIR is non-nil."
  (gptel-runner-gptel-test--reply
   fsm nil "tool_calls"
   (vconcat (mapcar (lambda (id)
                      (list :id id :type "function"
                            :function (list :name "runner_async" :arguments "{}")))
                    (if pair '("a" "b") '("a"))))))

(defun gptel-runner-tool-startup--results (info)
  "Return the tool messages in INFO prepared for the model."
  (seq-filter (lambda (message) (equal (plist-get message :role) "tool"))
              (append (plist-get (plist-get info :data) :messages) nil)))

(ert-deftest gptel-runner-tool-startup-error-continues-once ()
  (dolist (mode '(native dashboard automatic unconfirmed))
    (ert-info ((format "Approval: %s" mode))
      (let ((starts 0) late)
        (gptel-runner-tool-startup--with-call mode
            (lambda (done)
              (cl-incf starts)
              (setq late done)
              (error "Cannot start worker"))
          (gptel-runner-tool-startup--propose fsm)
          (when (memq mode '(native dashboard))
            (let* ((entry (car (gptel-runner-gptel--interactions call)))
                   (id (plist-get (plist-get entry :description) :id)))
              (should (zerop starts))
              (if (eq mode 'native)
                  (gptel--accept-tool-calls (plist-get entry :tools) (plist-get entry :overlay))
                (gptel-runner-gptel-answer-interaction call id t))
              (should-error (gptel--accept-tool-calls (plist-get entry :tools)) :type 'user-error)
              (should-error (gptel-runner-gptel-answer-interaction call id t) :type 'user-error)))
          (should (= starts 1))
          (should-not (gptel-runner-gptel-pending-interactions call))
          (let ((messages (gptel-runner-tool-startup--results info)))
            (should (= 1 (length messages)))
            (should (equal "a" (plist-get (car messages) :tool_call_id)))
            (should (string-search "Cannot start worker" (plist-get (car messages) :content))))
          (funcall late "Do not replace the error")
          (should (eq (gptel-fsm-state fsm) 'WAIT))
          (should (equal requests (list fsm)))
          (gptel-runner-gptel-test--reply (pop requests) "Recovered" "stop")
          (should (eq (gptel-runner-run-state run) 'succeeded))
          (should (zerop (gptel-runner-run-active-count run))))))))

(ert-deftest gptel-runner-tool-startup-siblings-and-synchronous-callback ()
  (let ((starts 0) deferred)
    (gptel-runner-tool-startup--with-call 'dashboard
        (lambda (done)
          (cl-incf starts)
          (if (= starts 1)
              (progn (funcall done "First result") (error "After delivery"))
            (setq deferred done)))
      (gptel-runner-tool-startup--propose fsm t)
      (gptel-runner-gptel-answer-interaction
       call (plist-get (car (gptel-runner-gptel-pending-interactions call)) :id) t)
      (should-not requests)
      (should-not (gptel-runner-gptel-pending-interactions call))
      ;; The native menu can reenter dispatch while an async tool is pending.
      (gptel--handle-tool-use fsm)
      (should-not (gptel-runner-gptel-pending-interactions call))
      (should (= starts 2))
      (funcall deferred "Second result")
      (funcall deferred "Duplicate")
      (should (equal requests (list fsm)))
      (should (equal (sort (mapcar (lambda (item) (plist-get item :content))
                                   (gptel-runner-tool-startup--results info))
                           #'string<)
                     '("First result" "Second result"))))))

(ert-deftest gptel-runner-tool-startup-cancellation-disarms-remaining-tools ()
  (dolist (mode '(unconfirmed automatic))
    (let ((starts 0) late owner)
      (gptel-runner-tool-startup--with-call mode
          (lambda (done)
            (cl-incf starts)
            (setq late done)
            (gptel-runner-abort-call owner))
        (setq owner call)
        (gptel-runner-tool-startup--propose fsm t)
        (should (= starts 1))
        (should (eq (gptel-runner-call-state call) 'cancelled))
        (should (zerop (gptel-runner-run-active-count run)))
        (funcall late "Late result")
        (should-not (plist-get info :tool-result))
        (should-not requests)))))

(ert-deftest gptel-runner-tool-startup-result-error-does-not-replay ()
  (let ((starts 0) (deliveries 0) late)
    (gptel-runner-tool-startup--with-call 'unconfirmed
        (lambda (done) (cl-incf starts) (setq late done))
      (cl-letf (((symbol-function 'gptel--process-tool-call)
                 (lambda (&rest _) (cl-incf deliveries) (error "Cannot deliver"))))
        (gptel-runner-tool-startup--propose fsm)
        (funcall late "Result")
        (funcall late "Duplicate"))
      (should (= starts 1))
      (should (= deliveries 1))
      (should (eq (gptel-runner-call-state call) 'failed))
      (should (eq (gptel-runner-run-state run) 'failed))
      (should (zerop (gptel-runner-run-active-count run)))
      (should-not (gptel-runner-call-retry-timer call))
      (should-not requests))))

(ert-deftest gptel-runner-tool-startup-cancelled-callbacks-without-overlay ()
  (let ((starts 0))
    (gptel-runner-tool-startup--with-call 'native
        (lambda (_) (cl-incf starts))
      (gptel-runner-tool-startup--propose fsm)
      (let ((tools (plist-get (car (gptel-runner-gptel--interactions call)) :tools)))
        (should tools)
        (gptel-runner-abort-call call)
        (should-error (gptel--accept-tool-calls tools) :type 'user-error)
        (gptel--handle-tool-use fsm)
        (should (zerop starts))
        (should-not requests)))))

(ert-deftest gptel-runner-tool-startup-empty-inspection-releases-owner ()
  (let ((starts 0))
    (gptel-runner-tool-startup--with-call 'native
        (lambda (_) (cl-incf starts))
      (gptel-runner-tool-startup--propose fsm)
      (let ((entry (car (gptel-runner-gptel--interactions call))))
        ;; Native Inspect removes deleted proposals before accepting the rest.
        (plist-put info :tool-use nil)
        (gptel--accept-tool-calls nil (plist-get entry :overlay))
        (should (eq (gptel-runner-call-state call) 'cancelled))
        (should (zerop (gptel-runner-run-active-count run)))
        (should-not (gptel-runner-gptel-pending-interactions call))
        (should-not (overlay-buffer (plist-get entry :overlay)))
        (should (zerop starts))
        (should-not requests)))))

(ert-deftest gptel-runner-tool-startup-replacement-tool-is-guarded ()
  (let ((starts 0))
    (gptel-runner-tool-startup--with-call 'unconfirmed
        (lambda (done) (funcall done "Ready"))
      (gptel-runner-tool-startup--propose fsm)
      (should (eq (pop requests) fsm))
      ;; A skill can change the active tool set after request preparation.
      (plist-put info :tools
                 (list (gptel--make-tool
                        :name "runner_async" :description "New instance."
                        :async t :include t
                        :function (lambda (_) (cl-incf starts) (error "Replacement failed")))))
      (gptel-runner-tool-startup--propose fsm)
      (should (= starts 1))
      (should (equal requests (list fsm)))
      (should (string-search "Replacement failed"
                             (plist-get (car (last (gptel-runner-tool-startup--results info)))
                                        :content))))))

(ert-deftest gptel-runner-tool-startup-rejects-mixed-callbacks-before-dispatch ()
  (let ((starts 0))
    (gptel-runner-tool-startup--with-call 'dashboard
        (lambda (done) (cl-incf starts) (funcall done "Ready"))
      (gptel-runner-tool-startup--propose fsm)
      (let ((old (plist-get (car (gptel-runner-gptel--interactions call)) :tools)))
        (gptel--accept-tool-calls old)
        (should (eq (pop requests) fsm))
        (gptel-runner-tool-startup--propose fsm)
        (let ((new (plist-get (car (gptel-runner-gptel--interactions call)) :tools)))
          (dolist (mixed (list (append new old) (append old new) (append new new)))
            (should-error (gptel--accept-tool-calls mixed) :type 'user-error))
          (should (= starts 1))
          (should (gptel-runner-gptel-pending-interactions call))
          (gptel--accept-tool-calls new)
          (should (= starts 2))
          (should (equal requests (list fsm))))))))

(provide 'gptel-runner-tool-startup-integration)
;;; gptel-runner-tool-startup-integration.el ends here
