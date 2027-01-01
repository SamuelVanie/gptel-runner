;;; gptel-runner-context-integration.el --- Context in outgoing chats -*- lexical-binding: t; -*-

(require 'gptel-runner-gptel-test)

(defun gptel-runner-context-test--users (request)
  "Return user messages in REQUEST's provider payload."
  (let ((messages (plist-get (plist-get (gptel-fsm-info request) :data) :messages)))
    (cl-loop for message across messages
             when (equal (plist-get message :role) "user")
             collect (plist-get message :content))))

(ert-deftest gptel-runner-context-review-loop-retains-one-copy-per-history ()
  (dolist (gptel--num-messages-to-send '(nil 1 0))
    (gptel-runner-gptel-test--with-transport
      (let ((gptel-default-mode 'text-mode)
            (gptel--known-presets (copy-tree gptel--known-presets))
            (gptel-runner--workflows (make-hash-table :test #'eq))
            (rules "A rule\n\nTask\n====\n\nStill part of the rule."))
        (load (expand-file-name "examples/natural-language-review-loop.el"
                                (file-name-directory (locate-library "gptel-runner")))
              nil t)
        (dolist (agent '(natural-review-implementer natural-review-reviewer))
          (gptel-make-preset agent :description "Test workflow agent"))
        (let ((run (gptel-runner-start 'natural-language-review-loop
                                       :goal "Verify the build" :allow-writes t
                                       :allow-unconfirmed-tools t
                                       :context rules :persist nil)))
          (dotimes (index 8)
            (let* ((request (pop requests))
                   (users (gptel-runner-context-test--users request))
                   (current (car (last users)))
                   (report (format "Implementation #%d" (/ index 2))))
              (should (string-search rules (car users)))
              (should-not (seq-some (lambda (text) (string-search rules text)) (cdr users)))
              (unless gptel--num-messages-to-send
                (should (= (length users) (1+ (/ index 2)))))
              (when (and gptel--num-messages-to-send (>= index 6))
                (should (< (length users) 4))
                (should-not (string-search (if (cl-evenp index)
                                               "Iteration: 0" "Implementation #0")
                                           (car users))))
              (if (cl-evenp index)
                  (progn
                    (should (string-search (format "Iteration: %d" (/ index 2)) current))
                    (gptel-runner-gptel-test--handoff request report))
                (should (string-search (concat "Handoff from natural-implementation:\n" report)
                                       current))
                (should (= (length (split-string current report)) 2))
                (gptel-runner-gptel-test--handoff
                 request (if (= index 7) "STATUS: PASS" (format "STATUS: REVISE %d" index))))))
          (should (eq (gptel-runner-run-state run) 'succeeded))
          (should (equal "Implementation #3" (gptel-runner-get run 'latest-implementation-report)))
          (dolist (call (gptel-runner-run-calls run))
            (should (string-search rules (gptel-runner-call-prompt call))))
          (dolist (node '(natural-implementation natural-review))
            (with-current-buffer (gptel-runner-node-buffer run node)
              (should (= 4 (how-many (regexp-quote rules) (point-min) (point-max)))))))))))

(ert-deftest gptel-runner-context-refreshes-changed-and-returning-values ()
  (gptel-runner-gptel-test--with-transport
    (gptel-runner-register-agent 'reader :context "Agent instructions")
    (let* ((values '("First" "First" "Second" "First"))
           (run (gptel-runner-start
                 (gptel-runner-repeat-until
                  :id 'loop :max 4 :until (lambda (_run) (null values))
                  :body (gptel-runner-agent-step
                         :id 'read :agent 'reader
                         :context (lambda (_run _node) (pop values))
                         :prompt "Inspect"))
                 :context "Run instructions" :completion 'response)))
      (dotimes (index 4)
        (let* ((request (pop requests))
               (users (gptel-runner-context-test--users request)))
          (when (= index 3)
            (should (= 4 (length users)))
            (should (equal (nth 1 users) "Inspect"))
            (should (string-search "Second" (nth 2 users)))
            (should (equal (car users) (nth 3 users)))
            (should (string-search "First" (car users)))
            (should (string-search "Run instructions" (car users)))
            (should (string-search "Agent instructions" (car users))))
          (gptel-runner-gptel-test--reply request "Done" "stop")))
      (should (eq (gptel-runner-run-state run) 'succeeded)))))

(ert-deftest gptel-runner-context-rechecks-repairs-on-later-iterations ()
  (dolist (variant '(response handoff no-context))
    (gptel-runner-gptel-test--with-transport
      (gptel-runner-register-agent 'reader)
      (let* ((gptel-default-mode 'text-mode)
             (handoff (eq variant 'handoff))
             (bad "invalid-answer-XYZ")
             (rules "starting-rules-XYZ")
             (run (gptel-runner-start
                   (gptel-runner-repeat-until
                    :id 'loop :max 3 :until (lambda (r) (equal (gptel-runner-get r 'result) "done"))
                    :body (gptel-runner-agent-step
                           :id 'read :agent 'reader :prompt "Inspect" :save-as 'result
                           :repair-invalid t :validator (lambda (answer) (not (equal answer bad)))))
                   :context (unless (eq variant 'no-context) rules)
                   :completion (if handoff 'handoff 'response))))
        (cl-loop for answer in (list "ok" bad "fixed" "done")
                 for i from 0
                 for request = (pop requests)
                 for data = (plist-get (gptel-fsm-info request) :data)
                 for wire = (prin1-to-string (plist-get data :messages))
                 do (should (= (length (split-string wire rules))
                               (if (eq variant 'no-context) 1 2)))
                 (should (= (length (split-string wire bad)) (if (< i 2) 1 2)))
                 (when (>= i 2)
                   (should (string-search "Repair only the format" wire))
                   (should-not (string-search "Invalid output:" wire)))
                 (if handoff
                     (gptel-runner-gptel-test--handoff request answer)
                   (gptel-runner-gptel-test--reply request answer "stop")))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (with-current-buffer (gptel-runner-node-buffer run 'read)
          (unless (eq variant 'no-context)
            (should (= 3 (how-many rules (point-min) (point-max)))))
          (should (string-search (concat "Invalid output:\n" bad) (buffer-string))))))))

(ert-deftest gptel-runner-context-requires-intact-live-workflow-turns ()
  (dolist (variant '(manual unmarked edited reopened transformed tool anthropic bedrock gemini mixed))
    (with-temp-buffer
      (let* ((prompt (gptel-runner--prepend-context "Do this" '(("Run" . "Rules"))))
             (text (substring-no-properties prompt))
             (first (list :role "user" :content text))
             (last (list :role "user" :content text))
             (middle (pcase variant
                       ('anthropic '(:role "user" :content [(:type "tool_result" :content "ok")]))
                       ('bedrock '(:role "user" :content [(:toolResult (:status "success"))]))
                       ('gemini '(:role "user" :parts [(:functionResponse (:name "read"))]))
                       ('mixed '(:role "user" :content [(:type "tool_result" :content "ok")
                                                       (:type "text" :text "More")]))
                       (_ (list :role "tool" :content text))))
             (messages (vector first middle last)))
        (gptel-runner-gptel--insert-turn prompt 'task)
        (pcase variant
          ('edited (goto-char (point-min)) (search-forward "Rules") (replace-match "Edits"))
          ('reopened (setq gptel-runner-gptel--workflow-turns nil))
          ('transformed (plist-put first :content (concat text " revised"))))
        (goto-char (point-max))
        (insert (propertize "Reply" 'gptel 'response))
        (gptel-runner-gptel--insert-turn (if (eq variant 'unmarked) text prompt)
                                         (unless (eq variant 'manual) 'task))
        (let ((original (copy-tree messages t))
              (out (gptel-runner-gptel--deduplicate-history messages)))
          (should (equal (plist-get (aref out 2) :content)
                         (if (memq variant '(tool anthropic bedrock gemini)) "Do this" text)))
          (should (equal (aref out 0) first))
          (should (equal (aref out 1) middle))
          (should (equal messages original)))))))

(ert-deftest gptel-runner-context-text-only-parts-retain-provider-metadata ()
  (let ((message (list :role "user"
                       :content (vector (list :type "text" :text "A"
                                              :cache_control '(:type "ephemeral"))))))
    (should (equal (gptel-runner-gptel--message-text message) "A"))
    (should (equal (plist-get (gptel-runner-gptel--message-with-text message "B") :content)
                   [(:type "text" :text "B" :cache_control (:type "ephemeral"))])))
  (should (equal (gptel-runner-gptel--message-text '(:parts [(:text "Gemini")])) "Gemini"))
  (should-not (gptel-runner-gptel--message-text
               '(:content [(:type "tool_result" :text "tool")])))
  (should-not (gptel-runner-gptel--message-text
               '(:content [(:type "text" :text "A") (:type "text" :text "B")]))))

(provide 'gptel-runner-context-integration)
;;; gptel-runner-context-integration.el ends here
