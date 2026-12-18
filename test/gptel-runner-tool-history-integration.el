;;; gptel-runner-tool-history-integration.el --- Tool transcripts -*- lexical-binding: t; -*-

(require 'gptel-runner-gptel-test)
(require 'gptel-openai-responses)

(ert-deftest gptel-runner-gptel-unknown-tool-continues-with-error-and-available-names ()
  (dolist (display '(auto t call nil))
    (gptel-runner-gptel-test--with-transport
      (let ((gptel-include-tool-results display)
            ;; Replacing a known result makes gptel inspect every preceding
            ;; spec, including the missing one, before invoking the renderer.
            (gptel-post-tool-call-functions
             (list (lambda (item)
                     (when (equal (plist-get item :name) "runner_read")
                       '(:result "Reviewed evidence"))))))
        (gptel-runner-register-agent 'reader)
        (let* ((run (gptel-runner-start
                     (gptel-runner-agent-step :id 'read :agent 'reader :prompt "Read")
                     :completion 'response))
               (call (car (gptel-runner-run-calls run)))
               (fsm (pop requests))
               (info (gptel-fsm-info fsm)))
          (gptel-runner-gptel-test--reply
           fsm nil "tool_calls"
           [(:id "call_read" :type "function"
                 :function (:name "runner_read" :arguments "{}"))
            (:id "call_missing" :type "function"
                 :function (:name "runner_nonexistent" :arguments "{}"))])
          (should (eq fsm (pop requests)))
          (should-not requests)
          (let* ((messages (plist-get (plist-get info :data) :messages))
                 (results (cl-loop for message across messages
                                   when (plist-get message :tool_call_id)
                                   collect (cons (plist-get message :tool_call_id)
                                                 (plist-get message :content))))
                 (error-text (cdr (assoc "call_missing" results))))
            (should (= (length results) 2))
            (should (equal "Reviewed evidence" (cdr (assoc "call_read" results))))
            (should (string-search "runner_nonexistent" error-text))
            (should (string-search "runner_read" error-text)))
          (should-not (cl-find "runner_nonexistent" (plist-get info :tools)
                               :key #'gptel-tool-name :test #'equal))
          (should-error (gptel-get-tool "runner_nonexistent"))
          (with-current-buffer (gptel-runner-call-buffer call)
            (should (eq (and display t)
                        (and (string-search "runner_nonexistent" (buffer-string)) t)))
            (when (memq display '(auto t))
              (should (string-search "Available tools" (buffer-string)))))
          (gptel-runner-gptel-test--reply fsm "Done" "stop")
          (should (eq 'succeeded (gptel-runner-run-state run)))
          (should (zerop (gptel-runner-run-active-count run))))))))

(defun gptel-runner-tool-history--reply (fsm output)
  "Deliver a completed Responses API OUTPUT through FSM's native parser."
  (let* ((info (gptel-fsm-info fsm))
         (text (gptel--parse-response (plist-get info :backend)
                                      (list :status "completed" :output output) info)))
    (plist-put info :http-status "200")
    (gptel--fsm-transition fsm)
    (when text (funcall (plist-get info :callback) text info))
    (gptel--fsm-transition fsm)))

(ert-deftest gptel-runner-gptel-repeated-tool-ids-survive-feedback-and-restore ()
  (dolist (restore '(nil t))
    (gptel-runner-gptel-test--with-transport
      (let* ((gptel-include-tool-results 'auto)
             (gptel-backend (gptel-make-openai-responses
                             "history" :host "example.invalid" :models '(runner-test)))
             (gptel-tools
              (cons (gptel-make-tool
                     :name "runner_lookup" :include t :description "Test lookup."
                     :args '((:name "key" :type string :description "Lookup key."))
                     :function (lambda (key) (concat "Found " key)))
                    gptel-tools)))
        (gptel-runner-register-agent 'reader)
        (let* ((run (gptel-runner-start
                     (gptel-runner-agent-step :id 'read :agent 'reader :prompt "Read"
                                              :pause-after t)
                     :completion 'response))
               (call (car (gptel-runner-run-calls run)))
               (fsm (pop requests)))
          (gptel-runner-tool-history--reply
           fsm [(:type "function_call" :call_id "call_1" :name "runner_lookup"
                       :arguments "{\"key\":\"one\"}")
                (:type "function_call" :call_id "call_2" :name "runner_lookup"
                       :arguments "{\"key\":\"two\"}")
                (:type "function_call" :call_id "call_3" :name "runner_read" :arguments "{}")
                (:type "function_call" :call_id "call_4" :name "runner_read" :arguments "{}")])
          (should (eq fsm (pop requests)))
          (gptel-runner-tool-history--reply
           fsm [(:type "message" :content [(:type "output_text" :text "Reply")])])
          (when restore
            (let* ((chat (gptel-runner-call-buffer call))
                   (saved (gptel-runner-gptel-chat-text chat)))
              (gptel-runner-store-track-chat call (gptel-runner-gptel-chat-from-text saved))
              (kill-buffer chat)))
          (gptel-runner-gptel-feedback call "Compare outputs")
          (let* ((info (gptel-fsm-info (pop requests)))
                 (input (plist-get (plist-get info :data) :input))
                 (calls (cl-loop for item across input
                                 when (equal (plist-get item :type) "function_call")
                                 collect (cons (plist-get item :call_id)
                                               (plist-get item :arguments))))
                 (results (cl-loop for item across input
                                   when (equal (plist-get item :type) "function_call_output")
                                   collect (cons (plist-get item :call_id)
                                                 (plist-get item :output)))))
            (should (= (length calls) (length results) 4))
            (dolist (id '("call_1" "call_2" "call_3" "call_4"))
              (should (assoc id calls))
              (should (assoc id results)))
            (dolist (pair '(("call_1" . "one") ("call_2" . "two")))
              (should (string-search (cdr pair) (cdr (assoc (car pair) calls))))
              (should (equal (concat "Found " (cdr pair))
                             (cdr (assoc (car pair) results)))))))))))

(provide 'gptel-runner-tool-history-integration)
;;; gptel-runner-tool-history-integration.el ends here
