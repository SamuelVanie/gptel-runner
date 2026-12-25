;;; gptel-runner-model-integration.el --- Provider completion -*- lexical-binding: t; -*-

(require 'gptel-runner-transport-integration)
(require 'gptel-gemini)

(defmacro gptel-runner-model--with-request (backend streaming &rest body)
  "Start a request using BACKEND and STREAMING and run BODY."
  (declare (indent 2))
  `(gptel-runner-gptel-test--with-transport
     (let* ((gptel-backend (pcase ,backend
                             ('responses (gptel-make-openai-responses
                                          "Responses" :stream t :models '(runner-test)))
                             ('anthropic (gptel-make-anthropic
                                          "Anthropic" :stream t :models '(runner-test)))
                             ('gemini (gptel-make-gemini
                                       "Gemini" :stream t :models '(runner-test)))
                             (_ gptel-backend)))
            (gptel-stream ,streaming)
            (gptel-use-header-line nil)
            (gptel--request-alist nil)
            (executions 0)
            (gptel-tools (list (gptel-make-tool
                                :name "runner_read" :description "Count calls."
                                :args nil :include nil
                                :function (lambda () (cl-incf executions) "Saved evidence")))))
       (unwind-protect
           (cl-letf (((symbol-function 'gptel-curl-get-response)
                      (lambda (fsm)
                        (push (if gptel-stream (gptel-runner-transport--pipe fsm) fsm)
                              requests))))
             (gptel-runner-register-agent 'plan)
             (let* ((run (gptel-runner-start
                          (gptel-runner-agent-step
                           :id 'plan :agent 'plan :prompt "Research" :save-as 'answer)
                          :completion 'response))
                    (call (car (gptel-runner-run-calls run)))
                    (fsm (gptel-runner-call-fsm call))
                    (info (gptel-fsm-info fsm))
                    (request (pop requests)))
               ,@body))
         (dolist (entry gptel--request-alist) (funcall (cddr entry)))))))

(defun gptel-runner-model--reply (fsm body)
  "Send a non-streaming provider BODY through FSM."
  (let* ((info (gptel-fsm-info fsm))
         (text (gptel--parse-response (plist-get info :backend) body info)))
    (plist-put info :http-status "200")
    (gptel--fsm-transition fsm)
    (when text (funcall (plist-get info :callback) text info))
    (gptel--fsm-transition fsm)))

(defun gptel-runner-model--chat-stream (process reason &optional end delta)
  "Deliver a Chat Completions DELTA, REASON and split END marker to PROCESS."
  (let ((filter (process-filter process)))
    (funcall filter process "HTTP/2 200\r\n\r\n")
    (funcall filter process
             (concat "data: "
                     (gptel--json-encode
                      (list :choices (vector (list :delta (or delta '(:content "The plan is to"))
                                                   :finish_reason reason))))
                     "\r\n\r\n"))
    (when end
      (funcall filter process "data: [DO")
      (funcall filter process "NE]\r\n\r\n"))
    (gptel-runner-transport--exit process 0)))

(ert-deftest gptel-runner-model-chat-requires-done-even-after-stop ()
  (dolist (reason '(nil "stop"))
    (gptel-runner-model--with-request 'chat t
      (gptel-runner-model--chat-stream request reason)
      (should (eq (gptel-runner-call-state call) 'retry-wait))
      (should-not (gptel-runner-get run 'answer))
      (should-not (gptel-runner-call-response-parts call))
      (gptel-runner-gptel-test--retry call)
      (gptel-runner-model--chat-stream (pop requests) "stop" t '(:content "Complete"))
      (should (equal "Complete" (gptel-runner-get run 'answer)))
      (with-current-buffer (gptel-runner-call-buffer call)
        (should-not (string-search "The plan is to" (buffer-string)))))))

(ert-deftest gptel-runner-model-chat-refuses-limited-or-filtered-output ()
  (dolist (reason '("length" "content_filter"))
    (dolist (stream '(nil t))
      (gptel-runner-model--with-request 'chat stream
        (if stream (gptel-runner-model--chat-stream request reason t)
          (gptel-runner-gptel-test--reply request "The plan is to" reason))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (string-search reason (gptel-runner-ui--call-state call)))
        (should-not (gptel-runner-get run 'answer))
        (should-not requests)
        (should-not (gptel-runner-call-retry-timer call))))))

(ert-deftest gptel-runner-model-chat-rejects-incomplete-tool-batches ()
  (dolist (kind '(missing-done invalid-json wrong-finish length))
    (dolist (stream (if (eq kind 'missing-done) '(t) '(nil t)))
      (ert-info ((format "Stream %S, failure %s" stream kind))
        (gptel-runner-model--with-request 'chat stream
          (let* ((before (copy-tree (map-nested-elt info '(:data :messages)) t))
                 (reason (pcase kind ('length "length") ('wrong-finish "stop") (_ "tool_calls")))
                 (proposal (vector (list :index 0 :id "call_1" :type "function"
                                         :function (list :name "runner_read" :arguments
                                                         (if (eq kind 'invalid-json) "{" "{}"))))))
            (if stream
                (gptel-runner-model--chat-stream
                 request reason (not (eq kind 'missing-done)) (list :tool_calls proposal))
              (gptel-runner-gptel-test--reply
               request nil reason
               (vconcat [(:id "valid" :type "function"
                              :function (:name "runner_read" :arguments "{}"))] proposal)))
            (should (zerop executions))
            (should-not requests)
            (should-not (plist-get info :tool-use))
            (should (equal before (map-nested-elt info '(:data :messages))))
            (should (eq (gptel-runner-call-state call)
                        (if (eq kind 'length) 'failed 'retry-wait)))))))))

(ert-deftest gptel-runner-model-chat-tolerates-placeholder-fields ()
  (gptel-runner-model--with-request 'chat t
    (gptel-runner-transport--stream request)
    (dolist (spec '((:index 0 :id "call_1" :type "function"
                     :function (:name "runner_read" :arguments "{"))
                    (:index 0 :function (:name "null" :arguments "}"))))
      (funcall (process-filter request) request
               (format "data: %s\n\n"
                       (gptel--json-encode
                        (list :choices (vector (list :delta (list :tool_calls (vector spec)))))))))
    (funcall (process-filter request) request
             "data: {\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}\n\ndata: [DONE]\n\n")
    (gptel-runner-transport--exit request 0)
    (should (= 1 executions))
    (gptel-runner-model--chat-stream
     (pop requests) "stop" t '(:content "Result" :phase :null :refusal ""))
    (should (equal "Result" (gptel-runner-get run 'answer)))))

(ert-deftest gptel-runner-model-chat-preserves-tool-result-across-interruption ()
  (gptel-runner-model--with-request 'chat t
    (gptel-runner-model--chat-stream
     request "tool_calls" t
     '(:tool_calls [(:index 0 :id "call_1" :type "function"
                            :function (:name "runner_read" :arguments "{}"))]))
    (should (= executions 1))
    (let ((messages (copy-tree (map-nested-elt info '(:data :messages)) t)))
      (gptel-runner-model--chat-stream (pop requests) "stop")
      (gptel-runner-gptel-test--retry call)
      (should (equal messages (map-nested-elt info '(:data :messages))))
      (should (string-search "Saved evidence" (prin1-to-string messages))))
    (gptel-runner-model--chat-stream (pop requests) "stop" t '(:content "Done"))
    (should (= executions 1))
    (should (equal "Done" (gptel-runner-get run 'answer)))))

(ert-deftest gptel-runner-model-rejects-failed-or-incomplete-responses ()
  (dolist (failure '((:status "incomplete" :incomplete_details (:reason "max_output_tokens"))
                     (:status "failed" :error (:code "invalid_request_error" :message "Rejected"))))
    (gptel-runner-model--with-request 'responses nil
      (gptel-runner-model--reply
       request (append failure
                       '(:output [(:type "message" :content [(:type "output_text" :text "Partial")])
                                  (:type "function_call" :call_id "a" :name "runner_read"
                                         :arguments "{}")])))
      (should (eq (gptel-runner-run-state run) 'failed))
      (should (zerop executions))
      (should-not (gptel-runner-get run 'answer))
      (should (string-search (if (plist-get failure :error) "Rejected" "max_output_tokens")
                             (gptel-runner-ui--call-state call)))
      (should-not requests))))

(ert-deftest gptel-runner-model-explicit-provider-error-classification ()
  (dolist (stream '(nil t))
    (dolist (temporary '(nil t))
      (gptel-runner-model--with-request 'chat stream
        (let ((error-body (list :error (if temporary
                                           '(:code "server_error" :message "Provider overloaded")
                                         '(:code "invalid_request_error" :message "Invalid input")))))
          (if stream
              (progn
                (funcall (process-filter request) request
                         (concat "HTTP/2 200\r\n\r\ndata: {\"choices\":[{\"delta\":{\"content\":\"Partial\"}}]}\n\n"
                                 "data: " (gptel--json-encode error-body) "\n\n"))
                (gptel-runner-transport--exit request 0))
            (gptel-runner-model--reply request error-body)))
        (should-not (gptel-runner-get run 'answer))
        (should (eq (gptel-runner-call-state call) (if temporary 'retry-wait 'failed)))))))

(ert-deftest gptel-runner-model-responses-validates-original-tool-arguments ()
  (dolist (stream '(nil t))
    (dolist (arguments '("{" "null" "[]" ""))
      (gptel-runner-model--with-request 'responses stream
        (let ((item (list :type "function_call" :call_id "read" :name "runner_read"
                          :arguments arguments))
              (input (copy-tree (map-nested-elt info '(:data :input)) t)))
          (if stream
              (progn
                (gptel-runner-transport--stream
                 request (list "response.output_item.done" :item item)
                 '("response.completed" :response (:status "completed")))
                (gptel-runner-transport--exit request 0))
            (gptel-runner-model--reply request (list :status "completed" :output (vector item))))
          (should (zerop executions))
          (should (eq (gptel-runner-call-state call) 'retry-wait))
          (should (equal input (map-nested-elt info '(:data :input))))
          (should-not (plist-get info :tool-use))
          (should-not requests))))))

(ert-deftest gptel-runner-model-responses-publishes-only-final-phase ()
  (dolist (stream '(nil t))
    (gptel-runner-model--with-request 'responses stream
      (let ((comment '(:type "message" :phase "commentary"
                             :content [(:type "output_text" :text "Checking.")]))
            (final '(:type "message" :phase "final_answer"
                           :content [(:type "output_text" :text "Result.")])))
        (if stream
            (progn
              (gptel-runner-transport--stream
               request '("response.output_text.delta" :delta "Checking.")
               (list "response.output_item.done" :item comment)
               '("response.output_text.delta" :delta "Result.")
               (list "response.output_item.done" :item final)
               '("response.completed" :response (:status "completed")))
              (gptel-runner-transport--exit request 0))
          (gptel-runner-model--reply
           request (list :status "completed" :output (vector comment final)))))
      (should (equal (gptel-runner-get run 'answer) "Result."))
      (should-not requests))))

(ert-deftest gptel-runner-model-empty-final-synthesizes-without-tools ()
  (dolist (outcome '(answer empty tool budget))
    (gptel-runner-model--with-request 'chat nil
      (when (eq outcome 'budget)
        (setf (gptel-runner-budget-max-requests (gptel-runner-run-budget run)) 2))
      (gptel-runner-gptel-test--reply
       request "Checking." "tool_calls"
       [(:id "call_1" :type "function" :function (:name "runner_read" :arguments "{}"))])
      (should (= executions 1))
      (let ((sent (copy-tree (map-nested-elt info '(:data :messages)) t)))
        (gptel-runner-gptel-test--reply (pop requests) nil "stop")
        (should-not (gptel-runner-get run 'answer))
        (unless (eq outcome 'budget)
          (let* ((repair (pop requests))
                 (repair-info (gptel-fsm-info repair))
                 (data (plist-get repair-info :data)))
            (should-not (plist-get data :tools))
            (should-not (plist-get data :tool_choice))
            (should-not (plist-get repair-info :tools))
            (should (equal sent (seq-take (plist-get data :messages) (length sent))))
            (should (string-search "Saved evidence" (prin1-to-string data)))
            (pcase outcome
              ('answer (gptel-runner-gptel-test--reply repair "Answer" "stop"))
              ('empty (gptel-runner-gptel-test--reply repair "  " "stop"))
              ('tool (gptel-runner-gptel-test--reply
                      repair nil "tool_calls"
                      [(:id "new" :type "function"
                            :function (:name "runner_read" :arguments "{}"))]))))))
      (should-not requests)
      (should (= executions 1))
      (should (= (gptel-runner-budget-requests (gptel-runner-run-budget run))
                 (if (eq outcome 'budget) 2 3)))
      (if (eq outcome 'answer)
          (should (equal (gptel-runner-get run 'answer) "Answer"))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should-not (gptel-runner-get run 'answer))))))

(ert-deftest gptel-runner-model-rejects-provider-stop-reasons ()
  (dolist (case '((anthropic (:stop_reason "max_tokens" :content [(:type "text" :text "Partial")]))
                  (gemini (:candidates [(:finishReason "SAFETY"
                                         :content (:parts [(:text "Partial")]))]))
                  (gemini (:promptFeedback (:blockReason "PROHIBITED_CONTENT")))))
    (gptel-runner-model--with-request (car case) nil
      (gptel-runner-model--reply request (cadr case))
      (should (eq (gptel-runner-run-state run) 'failed))
      (should-not (gptel-runner-get run 'answer))
      (should-not requests))))

(ert-deftest gptel-runner-model-clean-eof-without-headers-retries ()
  (gptel-runner-model--with-request 'chat t
    (gptel-runner-transport--exit request 0)
    (should (eq (gptel-runner-call-state call) 'retry-wait))
    (should-not (gptel-runner-call-response-parts call))
    (should-not (plist-get info :runner-watchdog))))

(ert-deftest gptel-runner-model-chat-rejects-missing-finish-or-identifier ()
  (dolist (case '(nonstream stream missing-id dropped-fragment))
    (gptel-runner-model--with-request 'chat (memq case '(stream dropped-fragment))
      (pcase case
        ('stream (gptel-runner-model--chat-stream request :null t))
        ('nonstream (gptel-runner-gptel-test--reply request "Partial" :null))
        ('missing-id
         (gptel-runner-gptel-test--reply
          request nil "tool_calls" [(:type "function"
                                     :function (:name "runner_read" :arguments "{}"))]))
        ('dropped-fragment
         (gptel-runner-model--chat-stream
          request "tool_calls" t
          '(:tool_calls [(:index 0 :id "call_1" :type "function"
                                 :function (:name "runner_read" :arguments "{}"))
                         (:index 1 :function (:arguments "{"))]))))
      (should (zerop executions))
      (should (eq (gptel-runner-call-state call) 'retry-wait))
      (should-not (gptel-runner-get run 'answer)))))

(ert-deftest gptel-runner-model-responses-validates-whole-stream ()
  (dolist (case '(unfinished-call failed incomplete temporary))
    (gptel-runner-model--with-request 'responses t
      (gptel-runner-transport--stream
       request '("response.output_text.delta" :delta "Partial")
       '("response.output_item.added"
         :item (:type "function_call" :call_id "read" :name "runner_read" :arguments "")))
      (unless (eq case 'unfinished-call)
        (gptel-runner-transport--event
         request '("response.output_item.done"
                   :item (:type "function_call" :call_id "read" :name "runner_read" :arguments "{}"))))
      (gptel-runner-transport--event
       request
       (pcase case
         ('failed '("response.failed" :response (:error (:code "invalid_request_error"))))
         ('temporary '("response.failed" :response (:error (:message "Server error"))))
         ('incomplete '("response.incomplete" :response (:incomplete_details (:reason "limit"))))
         (_ '("response.completed" :response (:status "completed")))))
      (gptel-runner-transport--exit request 0)
      (should (eq (gptel-runner-call-state call)
                  (if (memq case '(temporary unfinished-call)) 'retry-wait 'failed)))
      (should (zerop executions))
      (should-not (plist-get info :tool-use))
      (should-not (gptel-runner-get run 'answer)))))

(ert-deftest gptel-runner-model-responses-commentary-only-needs-synthesis ()
  (gptel-runner-model--with-request 'responses t
    (gptel-runner-transport--stream
     request '("response.output_item.added" :item (:type "message" :phase "commentary"))
     '("response.output_text.delta" :delta "Working on it.")
     '("response.completed" :response (:status "completed")))
    (gptel-runner-transport--exit request 0)
    (should-not (gptel-runner-get run 'answer))
    (let* ((repair (pop requests))
           (repair-fsm (car (alist-get repair gptel--request-alist)))
           (repair-info (gptel-fsm-info repair-fsm)))
      (should-not (plist-get repair-info :tools))
      (should-not (map-nested-elt repair-info '(:data :tools)))
      (gptel-runner-transport--complete repair))
    (should (equal "Complete plan" (gptel-runner-get run 'answer)))
    (should-not requests)))

(ert-deftest gptel-runner-model-responses-streamed-phases-and-refusals ()
  (dolist (refused '(nil t))
    (gptel-runner-model--with-request 'responses t
      (gptel-runner-transport--stream
       request '("response.output_item.added" :item (:type "message" :phase "commentary"))
       '("response.output_text.delta" :delta "Checking.")
       '("response.output_item.added" :item (:type "message" :phase "final_answer"))
       (if refused '("response.refusal.delta" :delta "Refused")
         '("response.output_text.delta" :delta "Result."))
       '("response.completed" :response (:status "completed")))
      (gptel-runner-transport--exit request 0)
      (if refused
          (should (eq (gptel-runner-run-state run) 'failed))
        (should (equal "Result." (gptel-runner-get run 'answer))))
      (should-not requests))))

(ert-deftest gptel-runner-model-responses-phase-first-seen-in-done ()
  (gptel-runner-model--with-request 'responses t
    (gptel-runner-transport--stream
     request '("response.output_text.delta" :delta "Working.")
     '("response.output_item.done"
       :item (:type "message" :phase "commentary" :content [(:type "output_text" :text "Working.")]))
     '("response.completed" :response (:status "completed")))
    (gptel-runner-transport--exit request 0)
    (should-not (gptel-runner-get run 'answer))
    (gptel-runner-transport--complete (pop requests))
    (should (equal "Complete plan" (gptel-runner-get run 'answer)))))

(ert-deftest gptel-runner-model-review-ignores-commentary-on-empty-revision ()
  (dolist (answer '("Revised" nil))
    (gptel-runner-gptel-test--with-transport
      (gptel-runner-register-agent 'review)
      (let* ((run (gptel-runner-start
                   (gptel-runner-agent-step :id 'review :agent 'review :prompt "Read"
                                            :save-as 'answer :pause-after t)
                   :completion 'response))
             (call (car (gptel-runner-run-calls run))))
        (gptel-runner-gptel-test--reply (pop requests) "Original" "stop")
        (gptel-runner-gptel-feedback call "Revise")
        (gptel-runner-gptel-test--reply
         (pop requests) "Checking" "tool_calls"
         [(:id "a" :type "function" :function (:name "runner_read" :arguments "{}"))])
        (gptel-runner-gptel-test--reply (pop requests) nil "stop")
        (let* ((repair (pop requests)) (info (gptel-fsm-info repair)))
          (should-not (plist-get info :tools))
          (should (string-search "repository findings" (prin1-to-string (plist-get info :data))))
          (gptel-runner-gptel-test--reply repair answer "stop"))
        (should (eq 'waiting-feedback (gptel-runner-call-state call)))
        (should-not requests)
        (gptel-runner-complete-call-from-buffer nil call)
        (should (equal (or answer "Original") (gptel-runner-get run 'answer)))))))

(ert-deftest gptel-runner-model-anthropic-stream-loses-no-batch-members ()
  (dolist (kind '(missing-stop missing-block-stop malformed non-object valid))
    (gptel-runner-model--with-request 'anthropic t
      (gptel-runner-transport--stream
       request
       '("content_block_start" :content_block (:type "tool_use" :id "one" :name "runner_read"))
       '("content_block_delta" :delta (:partial_json "{}"))
       '("content_block_stop")
       '("content_block_start" :content_block (:type "tool_use" :id "two" :name "runner_read"))
       (list "content_block_delta" :delta
             (list :partial_json (pcase kind ('malformed "{") ('non-object "null") (_ "{}")))))
      (unless (eq kind 'missing-block-stop)
        (gptel-runner-transport--event request '("content_block_stop")))
      (gptel-runner-transport--event request '("message_delta" :delta (:stop_reason "tool_use")))
      (unless (eq kind 'missing-stop)
        (gptel-runner-transport--event request '("message_stop")))
      (gptel-runner-transport--exit request 0)
      (if (eq kind 'valid)
          (should (= 2 executions))
        (should (zerop executions))
        (should (eq (gptel-runner-call-state call) 'retry-wait))
        (should-not (plist-get info :tool-use))))))

(ert-deftest gptel-runner-model-failed-responses-with-null-output ()
  (gptel-runner-model--with-request 'responses nil
    (gptel-runner-model--reply
     request '(:status "failed" :error (:message "Bad request") :output :null))
    (should (eq (gptel-runner-run-state run) 'failed))
    (should (string-search "Bad request" (gptel-runner-ui--call-state call)))
    (should-not requests)))

(ert-deftest gptel-runner-model-does-not-publish-server-tool-status-or-refusal ()
  (dolist (refused '(nil t))
    (gptel-runner-model--with-request 'responses nil
      (gptel-runner-model--reply
       request (list :status "completed" :output
                     (if refused
                         [(:type "message" :content [(:type "refusal" :refusal "No")])]
                       [(:type "web_search_call" :status "completed")])))
      (should-not (gptel-runner-get run 'answer))
      (if refused
          (should (eq (gptel-runner-run-state run) 'failed))
        (let ((repair (pop requests)))
          (should-not (plist-get (gptel-fsm-info repair) :tools))
          (gptel-runner-model--reply
           repair '(:status "completed"
                    :output [(:type "message" :content [(:type "output_text" :text "OK")])]))
          (should (equal "OK" (gptel-runner-get run 'answer)))))
      (should-not requests))))

(ert-deftest gptel-runner-model-rejects-ambiguous-tool-transactions ()
  (gptel-runner-model--with-request 'chat nil
    (gptel-runner-gptel-test--reply
     request nil "tool_calls"
     [(:id "same" :function (:name "runner_read" :arguments "{}"))
      (:id "same" :function (:name "runner_read" :arguments "{}"))])
    (should (zerop executions))
    (should (eq 'retry-wait (gptel-runner-call-state call))))
  (gptel-runner-model--with-request 'responses t
    (gptel-runner-transport--stream
     request
     '("response.output_item.done"
       :item (:type "function_call" :call_id "a" :name "runner_read" :arguments "{}"))
     '("response.completed"
       :response (:status "completed"
                  :output [(:type "function_call" :call_id "b" :name "runner_read" :arguments "{}")])))
    (gptel-runner-transport--exit request 0)
    (should (zerop executions))
    (should (eq 'retry-wait (gptel-runner-call-state call)))))

(ert-deftest gptel-runner-model-each-streamed-call-needs-a-distinct-match ()
  (let ((a '(:type "function_call" :call_id "a" :name "runner_read" :arguments "{}"))
        (b '(:type "function_call" :call_id "b" :name "runner_read" :arguments "{}")))
    (dolist (duplicate '(nil t))
      (gptel-runner-model--with-request 'responses t
        (gptel-runner-transport--stream
         request (list "response.output_item.done" :item a)
         (list "response.output_item.done" :item b)
         (list "response.completed" :response
               (list :status "completed" :output (vector (if duplicate a b) a))))
        (gptel-runner-transport--exit request 0)
        (if duplicate
            (progn
              (should (zerop executions))
              (should (eq 'retry-wait (gptel-runner-call-state call))))
          (should (= 2 executions)))))))

(ert-deftest gptel-runner-model-response-argument-order ()
  (let ((tools '((:id "a" :name "read" :args (:input [(:a 1 :b [2 3])])))))
    (dolist (case '(("{\"input\":[{\"b\":[2,3],\"a\":1}]}" t)
                    ("{\"input\":[{\"b\":[3,2],\"a\":1}]}" nil)
                    ("{\"input\":[{\"a\":1,\"a\":1}]}" nil)))
      (let ((proposal (list :call_id "a" :name "read" :arguments (car case))))
        (should (eq (gptel-runner-gptel--proposals-match-p (list proposal) tools)
                    (cadr case)))))))

(ert-deftest gptel-runner-model-synthesis-does-not-restart-the-task ()
  (gptel-runner-gptel-test--with-transport
    (gptel-runner-register-agent 'reader)
    (let* ((run (gptel-runner-start
                 (gptel-runner-agent-step :id 'read :agent 'reader :prompt "Read" :retries 2)
                 :completion 'response))
           (request (pop requests)))
      (gptel-runner-gptel-test--reply request nil "stop")
      (let* ((repair (pop requests)) (info (gptel-fsm-info repair))
             (messages (copy-tree (map-nested-elt info '(:data :messages)) t)))
        (plist-put info :http-status "503")
        (plist-put info :error "Unavailable")
        (gptel--fsm-transition repair 'ERRS)
        (gptel-runner-gptel-test--retry (plist-get info :context))
        (should (eq repair (pop requests)))
        (should (equal messages (map-nested-elt info '(:data :messages))))
        (should-not (map-nested-elt info '(:data :tools)))
        (should-not (plist-get info :tools))
        (gptel-runner-gptel-test--reply
         repair nil "tool_calls" [(:id "one" :function (:name "runner_read" :arguments "{}"))]))
      (should (eq (gptel-runner-run-state run) 'failed))
      (should (gptel-runner--empty-output-error-p (gptel-runner-node-error run 'read)))
      (should-not requests)
      (should (= (length (gptel-runner-run-calls run)) 2)))))

(ert-deftest gptel-runner-model-handoff-synthesis-requires-human-acceptance ()
  (gptel-runner-gptel-test--with-transport
    (gptel-runner-register-agent 'reader)
    (let* ((run (gptel-runner-start
                 (gptel-runner-agent-step :id 'read :agent 'reader :prompt "Read" :save-as 'answer)))
           (request (pop requests)))
      (gptel-runner-gptel-test--reply request nil "stop")
      (let* ((repair (pop requests))
             (info (gptel-fsm-info repair))
             (call (plist-get info :context)))
        (should-not (plist-get info :tools))
        (should (string-search gptel-runner-gptel--synthesis-prompt
                               (prin1-to-string (plist-get info :data))))
        (gptel-runner-gptel-test--reply repair "Review this" "stop")
        (should (eq (gptel-runner-call-state call) 'waiting-feedback))
        (should-not (gptel-runner-get run 'answer))
        (gptel-runner-gptel-feedback call "Finish")
        (gptel-runner-gptel-test--handoff (pop requests) "Accepted")
        (should (equal "Accepted" (gptel-runner-get run 'answer)))))))

(provide 'gptel-runner-model-integration)
;;; gptel-runner-model-integration.el ends here
