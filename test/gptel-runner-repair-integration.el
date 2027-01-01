;;; gptel-runner-repair-integration.el --- Format repairs -*- lexical-binding: t; -*-

(require 'gptel-runner-tool-history-integration)

(defun gptel-runner-repair--reply (fsm responses handoff answer)
  "Deliver ANSWER through FSM for the RESPONSES and HANDOFF test case."
  (cond
   (responses
    (gptel-runner-tool-history--reply
     fsm (vector
          (if handoff
              (list :type "function_call" :call_id "call_handoff" :name "RunnerHandoff"
                    :arguments (gptel--json-encode (list :message answer)))
            (list :type "message" :content (vector (list :type "output_text" :text answer)))))))
   (handoff (gptel-runner-gptel-test--handoff fsm answer))
   (t (gptel-runner-gptel-test--reply fsm answer "stop"))))

(ert-deftest gptel-runner-repair-sends-review-once ()
  (dolist (responses '(nil t))
    (dolist (handoff '(nil t))
      (ert-info ((format "Responses %s, handoff %s" responses handoff))
        (gptel-runner-gptel-test--with-transport
          (let* ((gptel-default-mode 'text-mode)
                 (gptel-backend (if responses
                                    (gptel-make-openai-responses
                                     "repair" :host "example.invalid" :models '(runner-test))
                                  gptel-backend))
                 (summary (concat "Retain this evidence " (make-string 2048 ?x)))
                 (bad (json-encode (list :verdict "invalid" :summary summary :issues [])))
                 (fixed (json-encode (list :verdict "pass" :summary summary :issues []))))
            (gptel-runner-register-agent 'reviewer :parser #'gptel-runner-parse-review
                                         :schema gptel-runner-review-schema)
            (let ((run (gptel-runner-start
                        (gptel-runner-agent-step :id 'review :agent 'reviewer
                                                 :prompt "Review" :save-as 'result)
                        :completion (if handoff 'handoff 'response))))
              (gptel-runner-repair--reply (pop requests) responses handoff bad)
              (let* ((repair (pop requests))
                     (data (plist-get (gptel-fsm-info repair) :data))
                     (history (plist-get data (if responses :input :messages)))
                     (text (gptel-runner-gptel--message-text (aref history (1- (length history)))))
                     (wire (prin1-to-string history))
                     (pos (string-search summary wire)))
                (should pos)
                (should-not (string-search summary wire (1+ pos)))
                (should-not (string-search "Invalid output:" text))
                (should (string-search "pass, revise or blocked" text))
                (should (string-search "do not repeat the task" text))
                (should (eq handoff (and (string-search "RunnerHandoff" text) t)))
                (gptel-runner-repair--reply repair responses handoff fixed))
              (should (eq (gptel-runner-run-state run) 'succeeded))
              (should (equal (plist-get (gptel-runner-get run 'result) :summary) summary))
              (should-not requests))))))))

(ert-deftest gptel-runner-repair-keeps-input-without-matching-history ()
  (dolist (limit '(nil 0))
    (gptel-runner-gptel-test--with-transport
      (let* ((gptel-default-mode 'text-mode)
             (gptel--num-messages-to-send limit)
             (bad (concat "Malformed \"review\"\nInvalid output:\n" (make-string 2048 ?x)))
             (gptel-prompt-transform-functions
              (unless limit
                (list (lambda ()
                        (goto-char (point-min))
                        (when (search-forward bad nil t)
                          (replace-match "Edited response" t t)))))))
        (gptel-runner-register-agent 'reviewer :parser (lambda (value)
                                                        (error "Expected JSON, got %S" value)))
        (let ((run (gptel-runner-start
                    (gptel-runner-agent-step :id 'review :agent 'reviewer :prompt "Review"
                                             :repair-invalid t :completion 'response))))
          (gptel-runner-gptel-test--reply (pop requests) bad "stop")
          (let* ((repair (pop requests))
                 (history (map-nested-elt (gptel-fsm-info repair) '(:data :messages)))
                 (text (plist-get (aref history (1- (length history))) :content)))
            (should (string-search "Expected JSON, got [invalid output]" text))
            (should (string-suffix-p bad text))
            (gptel-runner-gptel-test--reply repair "still broken" "stop"))
          (should (eq 'failed (gptel-runner-run-state run)))
          (should-not requests))))))

(provide 'gptel-runner-repair-integration)
;;; gptel-runner-repair-integration.el ends here
