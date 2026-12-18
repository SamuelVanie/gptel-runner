;;; gptel-runner-transport-integration.el --- Interrupted streams -*- lexical-binding: t; -*-

(require 'gptel-runner-gptel-test)
(require 'gptel-runner-gptel)
(require 'gptel-openai-responses)

(defun gptel-runner-transport--pipe (fsm)
  "Stand in for curl while keeping gptel's filter and sentinel for FSM."
  (let* ((buffer (generate-new-buffer " *runner-stream*"))
         (process (make-pipe-process
                   :name "runner-stream" :buffer buffer :noquery t
                   :filter #'gptel-curl--stream-filter
                   :sentinel #'gptel-curl--stream-cleanup)))
    (plist-put (gptel-fsm-info fsm) :uuid (process-name process))
    (setf (alist-get process gptel--request-alist)
          (cons fsm (lambda ()
                      (set-process-sentinel process #'ignore)
                      (delete-process process)
                      (when (buffer-live-p buffer) (kill-buffer buffer)))))
    process))

(defmacro gptel-runner-transport--with-plan (&rest body)
  "Run BODY with a streaming plan CALL and its queued REQUESTS."
  (declare (indent 0))
  `(gptel-runner-gptel-test--with-transport
     (let ((gptel-stream t)
           (gptel-use-header-line nil)
           (gptel--request-alist nil)
           (gptel-backend (gptel-make-openai-responses
                           "runner-stream" :host "example.invalid"
                           :stream t :models '(runner-test))))
       (unwind-protect
           (cl-letf (((symbol-function 'gptel-curl-get-response)
                      (lambda (fsm)
                        (setq requests
                              (nconc requests (list (gptel-runner-transport--pipe fsm)))))))
             (gptel-runner-register-agent 'plan)
             (let* ((run (gptel-runner-start
                          (gptel-runner-agent-step
                           :id 'plan :agent 'plan :prompt "Research" :save-as 'proposal)
                          :completion 'response))
                    (call (car (gptel-runner-run-calls run)))
                    (fsm (gptel-runner-call-fsm call)))
               (should (plist-get (gptel-fsm-info fsm) :stream))
               ,@body))
         (dolist (entry gptel--request-alist) (funcall (cddr entry)))))))

(defun gptel-runner-transport--event (process event)
  "Deliver one Responses API EVENT to PROCESS."
  (funcall (process-filter process) process
           (format "event: %s\ndata: %s\n\n"
                   (car event) (gptel--json-encode (cdr event)))))

(defun gptel-runner-transport--stream (process &rest events)
  "Deliver HTTP success headers and Responses API EVENTS to PROCESS."
  (funcall (process-filter process) process "HTTP/2 200\r\n\r\n")
  (dolist (event events) (gptel-runner-transport--event process event)))

(defun gptel-runner-transport--exit (process code)
  "End PROCESS with curl exit CODE, allowing the installed sentinel to run."
  (let ((sentinel (process-sentinel process)))
    (set-process-sentinel process #'ignore)
    (delete-process process)
    (cl-letf (((symbol-function 'process-exit-status) (lambda (_) code)))
      (funcall sentinel process (if (zerop code) "finished\n"
                                  (format "exited abnormally with code %d\n" code)))))
  (should-not (assq process gptel--request-alist)))

(defun gptel-runner-transport--complete (process)
  "Deliver a final plan on PROCESS and close the stream normally."
  (gptel-runner-transport--stream
   process '("response.output_text.delta" :delta "Complete plan")
   '("response.completed" :response (:status "completed")))
  (gptel-runner-transport--exit process 0))

(ert-deftest gptel-runner-transport-retries-only-interrupted-tool-round ()
  (gptel-runner-transport--with-plan
    (let ((first (pop requests)))
      (gptel-runner-transport--stream
       first '("response.output_item.done"
               :item (:type "function_call" :call_id "read-1"
                      :name "runner_read" :arguments "{}"))
       '("response.completed" :response (:status "completed")))
      (gptel-runner-transport--exit first 0))
    (let* ((second (pop requests))
           (info (gptel-fsm-info fsm))
           (input (copy-tree (map-nested-elt info '(:data :input)) t)))
      (should (equal (plist-get (elt input (1- (length input))) :output)
                     "repository findings"))
      (gptel-runner-transport--stream
       second '("response.output_text.delta" :delta "Partial plan")
       '("response.function_call_arguments.delta" :delta "{\"path\":"))
      (should (plist-get info :partial_json))
      (with-current-buffer (gptel-runner-call-buffer call)
        (should (string-search "Partial plan" (buffer-string)))
        (goto-char (point-max))
        (insert "Unsent draft"))
      (gptel-runner-transport--exit second 92)
      ;; gptel versions differ on whether cleanup also advances past ERRS.
      ;; The retry must resume the original request in either case.
      (should (eq (gptel-runner-call-state call) 'retry-wait))
      (should (eq (gptel-fsm-state fsm) 'ERRS))
      (should-not (gptel-runner-get run 'proposal))
      (should-not requests)
      (gptel-runner-gptel-test--retry call)
      (should (= (length requests) 1))
      (let ((retry (pop requests)))
        (should (eq (car (alist-get retry gptel--request-alist)) fsm))
        (should (equal (map-nested-elt (gptel-fsm-info fsm) '(:data :input)) input))
        (should-not (plist-get (gptel-fsm-info fsm) :partial_json))
        (should-not (gptel-runner-call-response-parts call))
        (with-current-buffer (gptel-runner-call-buffer call)
          (should-not (string-search "Partial plan" (buffer-string)))
          (should (string-search "repository findings" (buffer-string)))
          (should (string-search "Unsent draft" (buffer-string))))
        (gptel-runner-transport--complete retry)))
    (should (eq (gptel-runner-run-state run) 'succeeded))
    (should (equal (gptel-runner-get run 'proposal) "Complete plan"))
    (should (= 1 (cl-count 'tool-results (gptel-runner-run-events run)
                           :key #'gptel-runner-event-type)))
    (should (= 3 (gptel-runner-budget-requests (gptel-runner-run-budget run))))
    (should-not requests)))

(ert-deftest gptel-runner-transport-rollback-before-tool-dispatch ()
  (dolist (termination '(missing-completion curl-failure))
    (ert-info ((format "Stream termination: %s" termination))
      (gptel-runner-transport--with-plan
        (let* ((process (pop requests))
               (info (gptel-fsm-info fsm))
               (input (copy-tree (map-nested-elt info '(:data :input)) t)))
          (gptel-runner-transport--stream
           process '("response.output_item.done"
                     :item (:type "function_call" :call_id "discard"
                            :name "runner_read" :arguments "{}")))
          (should (plist-get info :tool-use))
          (if (eq termination 'missing-completion)
              (gptel-runner-transport--exit process 0)
            ;; The Responses parser appends a prospective function call
            ;; before curl reports the failed transfer.
            (gptel-runner-transport--event
             process '("response.completed" :response (:status "completed")))
            (should-not (equal input (map-nested-elt info '(:data :input))))
            (gptel-runner-transport--exit process 92))
          (should (eq (gptel-runner-call-state call) 'retry-wait))
          (should-not requests)
          (gptel-runner-gptel-test--retry call)
          (should (equal input (map-nested-elt (gptel-fsm-info fsm) '(:data :input))))
          (should-not (plist-get (gptel-fsm-info fsm) :tool-use))
          (gptel-runner-transport--complete (pop requests)))
        (should (equal (gptel-runner-get run 'proposal) "Complete plan"))
        (should-not (cl-find 'tool-results (gptel-runner-run-events run)
                             :key #'gptel-runner-event-type))
        (should-not requests)))))

(ert-deftest gptel-runner-transport-retries-unfinished-tool-arguments ()
  (dolist (termination '(clean-eof whitespace-limit))
    (ert-info ((format "Stream termination: %s" termination))
      (let ((gptel-runner-stream-whitespace-limit 32))
        (gptel-runner-transport--with-plan
          (let ((process (pop requests)))
            (gptel-runner-transport--stream
             process '("response.output_text.delta" :delta "Unfinished")
             '("response.function_call_arguments.delta" :delta "{\"line\":300"))
            (if (eq termination 'clean-eof)
                (gptel-runner-transport--exit process 0)
              (gptel-runner-transport--event
               process (list "response.function_call_arguments.delta"
                             :delta (make-string 32 ?\s)))
              (should-not (process-live-p process))
              (should-not (assq process gptel--request-alist))))
          (should (eq (gptel-runner-call-state call) 'retry-wait))
          (should-not (gptel-runner-get run 'proposal))
          (should-not requests)
          (gptel-runner-gptel-test--retry call)
          (should-not (plist-get (gptel-fsm-info fsm) :partial_json))
          (gptel-runner-transport--complete (pop requests))
          (should (equal (gptel-runner-get run 'proposal) "Complete plan"))
          (should-not requests))))))

(ert-deftest gptel-runner-transport-retries-truncated-text-on-clean-exit ()
  (gptel-runner-transport--with-plan
    (let ((process (pop requests)))
      (gptel-runner-transport--stream
       process '("response.output_text.delta" :delta "Partial plan"))
      (gptel-runner-transport--exit process 0))
    (should (eq (gptel-runner-call-state call) 'retry-wait))
    (should-not (gptel-runner-get run 'proposal))
    (gptel-runner-gptel-test--retry call)
    (gptel-runner-transport--complete (pop requests))
    (should (equal (gptel-runner-get run 'proposal) "Complete plan"))))

(ert-deftest gptel-runner-transport-retry-discards-buffered-org-markdown ()
  (require 'gptel-org)
  (let ((gptel-default-mode 'org-mode))
    (gptel-runner-transport--with-plan
      (let* ((process (pop requests))
             (info (gptel-fsm-info fsm))
             (position (plist-get info :position)))
        ;; Our pipe replaces curl, including its initial converter setup.
        (plist-put info :transformer (gptel--stream-convert-markdown->org position))
        (gptel-runner-transport--stream
         process '("response.output_text.delta" :delta "Partial plan\n#"))
        (gptel-runner-transport--exit process 92))
      (gptel-runner-gptel-test--retry call)
      (gptel-runner-transport--complete (pop requests))
      (with-current-buffer (gptel-runner-call-buffer call)
        (should (string-search "Complete plan" (buffer-string)))
        (should-not (string-search "Partial plan" (buffer-string)))
        (should-not (string-search "#Complete plan" (buffer-string)))))))

(ert-deftest gptel-runner-transport-rejects-explicit-failed-responses ()
  (dolist (event '(("response.failed" :response (:error (:message "Invalid request")))
                   ("response.incomplete" :response (:incomplete_details
                                                     (:reason "max_output_tokens")))))
    (gptel-runner-transport--with-plan
      (let ((process (pop requests)))
        (gptel-runner-transport--stream
         process '("response.output_text.delta" :delta "Partial plan") event)
        (gptel-runner-transport--exit process 0))
      (should (eq (gptel-runner-run-state run) 'failed))
      (should (eq (plist-get (gptel-runner-call-error call) :type) 'permanent))
      (should (string-search (if (equal (car event) "response.failed")
                                 "Invalid request" "max_output_tokens")
                             (gptel-runner-ui--call-state call)))
      (should-not (gptel-runner-get run 'proposal))
      (should-not (gptel-runner-call-retry-timer call)))))

(ert-deftest gptel-runner-transport-budget-retains-original-diagnosis ()
  (gptel-runner-transport--with-plan
    (setf (gptel-runner-budget-max-requests (gptel-runner-run-budget run)) 1)
    (let ((process (pop requests)))
      (gptel-runner-transport--stream process)
      (gptel-runner-transport--exit process 92))
    (let ((failure (gptel-runner-node-error run 'plan)))
      (should (eq (plist-get failure :type) 'budget))
      (should (eq (plist-get failure :kind) 'requests))
      (should (= (map-nested-elt failure '(:metadata :curl-exit-code)) 92)))
    (should (string-search "? b" (gptel-runner-ui--request-recovery run)))
    (should (string-search "curl 92" (gptel-runner-ui--call-state call)))
    (should-not (gptel-runner-call-retry-timer call))
    (should-not requests)))

(ert-deftest gptel-runner-transport-clears-stream-parser-accumulators ()
  (let* ((history [(:role "user" :content "Original")])
         (info (list :runner-sent-history (cons :messages history)
                     :data (list :messages (vconcat history [(:role "assistant")]))
                     :reasoning-chunks '("discard" :reasoning_content)
                     :partial_reasoning "discard" :signature "old signature"
                     :partial_json '("{") :partial_text '("partial"))))
    (gptel-runner-gptel--rollback-stream info)
    (should (equal history (map-nested-elt info '(:data :messages))))
    (dolist (key '(:reasoning-chunks :partial_reasoning :signature :partial_json :partial_text))
      (should-not (plist-get info key)))))

(ert-deftest gptel-runner-transport-exhausts-retries-with-curl-error ()
  (gptel-runner-transport--with-plan
    (dotimes (attempt 3)
      (should (= 1 (length requests)))
      (let ((process (pop requests)))
        (gptel-runner-transport--stream process)
        (gptel-runner-transport--exit process 92))
      (should-not requests)
      (when (< attempt 2)
        (should (eq (gptel-runner-call-state call) 'retry-wait))
        (gptel-runner-gptel-test--retry call)))
    (should (eq (gptel-runner-run-state run) 'failed))
    (should (= (length (gptel-runner-run-calls run)) 1))
    (should (= 2 (cl-count 'request-retry-scheduled (gptel-runner-run-events run)
                           :key #'gptel-runner-event-type)))
    (should-not (gptel-runner-call-retry-timer call))
    (let* ((error-data (gptel-runner-call-error call))
           (metadata (plist-get error-data :metadata))
           (status (buffer-local-value 'mode-line-process (gptel-runner-call-buffer call))))
      (should (eq (plist-get error-data :type) 'request-error))
      (should (equal (plist-get metadata :http-status) 200))
      (should (equal (plist-get metadata :curl-exit-code) 92))
      (should (plist-get metadata :retryable))
      (should (string-search "92" (plist-get error-data :value)))
      (should (string-search "92" status))
      (should-not (string-search "Error: 200" status)))))

(ert-deftest gptel-runner-transport-permanent-stream-error-is-not-retried ()
  (gptel-runner-transport--with-plan
    ;; A prior transport failure must not make the next error retryable.
    (let ((process (pop requests)))
      (gptel-runner-transport--stream process)
      (gptel-runner-transport--exit process 92))
    (gptel-runner-gptel-test--retry call)
    (let ((process (pop requests)))
      (gptel-runner-transport--stream
       process '("error" :error (:type "invalid_request_error" :message "Invalid input")))
      (gptel-runner-transport--exit process 0))
    (should (eq (gptel-runner-run-state run) 'failed))
    (should (eq (plist-get (gptel-runner-call-error call) :type) 'permanent))
    (should-not (map-nested-elt (gptel-runner-call-error call) '(:metadata :curl-exit-code)))
    (should (string-search "Invalid input"
                           (buffer-local-value 'mode-line-process
                                               (gptel-runner-call-buffer call))))
    (should-not (gptel-runner-call-retry-timer call))
    (should-not requests)))

(ert-deftest gptel-runner-transport-certificate-failure-before-headers ()
  (gptel-runner-transport--with-plan
    (gptel-runner-transport--exit (pop requests) 60)
    (should (eq (gptel-runner-run-state run) 'failed))
    (let* ((failure (gptel-runner-call-error call))
           (metadata (plist-get failure :metadata)))
      (should (eq (plist-get failure :type) 'permanent))
      (should-not (plist-get metadata :http-status))
      (should (equal (plist-get metadata :curl-exit-code) 60))
      (should (string-search "60" (plist-get failure :value))))
    (should-not (gptel-runner-call-retry-timer call))
    (should-not requests)))

(ert-deftest gptel-runner-transport-preserves-rejection-before-curl-error ()
  (gptel-runner-transport--with-plan
    (let ((process (pop requests)))
      (gptel-runner-transport--stream
       process '("error" :error (:type "invalid_request_error" :message "Invalid input")))
      (gptel-runner-transport--exit process 92))
    (let* ((failure (gptel-runner-call-error call))
           (metadata (plist-get failure :metadata)))
      (should (eq (plist-get failure :type) 'permanent))
      (should (equal (plist-get metadata :curl-exit-code) 92))
      (should (string-search "Invalid input" (plist-get metadata :summary)))
      (should-not (plist-get metadata :retryable)))
    (should-not (gptel-runner-call-retry-timer call))
    (should-not requests)))

(ert-deftest gptel-runner-transport-cancel-backoff-leaves-no-sends ()
  (gptel-runner-transport--with-plan
    (let ((process (pop requests)))
      (gptel-runner-transport--stream process)
      (gptel-runner-transport--exit process 92))
    (let ((timer (gptel-runner-call-retry-timer call)))
      (should (timerp timer))
      (gptel-runner-abort-run run)
      (apply (timer--function timer) (timer--args timer))
      (should-not (gptel-runner-call-retry-timer call)))
    (should (eq (gptel-runner-run-state run) 'cancelled))
    (should-not requests)))

(provide 'gptel-runner-transport-integration)
;;; gptel-runner-transport-integration.el ends here
