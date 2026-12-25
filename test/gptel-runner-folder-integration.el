;;; gptel-runner-folder-integration.el --- Folder approvals -*- lexical-binding: t; -*-

(require 'gptel-runner-delegation-test)
(require 'gptel-runner-ui)

(ert-deftest gptel-runner-delegation-auto-approve-outside-edits ()
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "runner-auto-" t))))
         (gptel-agent-history-directory (expand-file-name "history/" dir))
         (gptel-agent-review-apply-immediately nil)
         (gptel-runner-delegation-test--tool-names '("Agent" "Discussion" "Write"))
         (gptel-runner-delegation-test--start-arguments '(:auto-approve-tools t)))
    (unwind-protect
        (gptel-runner-delegation-test--with-run
          (let* ((gptel-runner-headless nil)
                 (worker (gptel-runner-delegation-test--agent fsm t))
                 (child (gptel-agent--run-fsm worker))
                 (chat (gptel-runner-delegation-test--discussion child))
                 (nested (gptel-agent-discussion--chat-fsm chat)))
            (cl-loop for request in (list fsm child nested) for n from 1
                     for owner = (plist-get (gptel-fsm-info request) :buffer)
                     for path = (expand-file-name (number-to-string n) dir) do
                     (with-current-buffer owner
                       (setq-local gptel-confirm-tool-calls t
                                   gptel-pre-tool-call-functions '(smv/gptel-ediff-tool-call)))
                     (gptel-runner-delegation-test--tool
                      request "Write" (list :file_path path :content "approved"))
                     (should-not interactions)
                     (should-not (gptel-runner-gptel-pending-interactions call))
                     (should-not (buffer-local-value 'gptel-agent-review--queue owner))
                     (should-not (buffer-local-value 'gptel-agent-access--grant owner))
                     (should (equal "approved" (with-temp-buffer
                                                 (insert-file-contents path) (buffer-string)))))
            (should-not (gptel-agent-discussion--chat-pending chat))
            (gptel-runner-set-auto-approve-tools pipeline nil)
            (gptel-runner-delegation-test--tool
             nested "Write" (list :file_path (expand-file-name "blocked" dir) :content "pending"))
            (should (plist-get (car interactions) :outside-access))
            (should-not (file-exists-p (expand-file-name "blocked" dir)))))
      (delete-directory dir t))))

(ert-deftest gptel-runner-delegation-auto-approve-during-backoff ()
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "runner-retry-" t))))
         (file (expand-file-name "result" dir))
         (gptel-agent-history-directory (expand-file-name "history/" dir))
         (gptel-agent-review-apply-immediately nil)
         (gptel-runner-delegation-test--tool-names '("Write"))
         (gptel-runner-delegation-test--prompt-transforms nil))
    (unwind-protect
        (gptel-runner-delegation-test--with-run
          (with-current-buffer parent
            (setq-local gptel-confirm-tool-calls t
                        gptel-pre-tool-call-functions '(smv/gptel-ediff-tool-call)))
          (gptel-runner-gptel-test--reply fsm "Trying" "tool_calls")
          (should (eq (gptel-runner-call-state call) 'retry-wait))
          (gptel-runner-set-auto-approve-tools pipeline t)
          (gptel-runner-gptel-test--retry call)
          (gptel-runner-delegation-test--tool fsm "Write" (list :file_path file :content "done"))
          (should-not interactions)
          (should-not (buffer-local-value 'gptel-agent-review--queue parent))
          (should (file-exists-p file))
          (gptel-runner-delegation-test--answer fsm "Finished")
          (should (eq (gptel-runner-run-state pipeline) 'succeeded)))
      (delete-directory dir t))))

(ert-deftest gptel-runner-delegation-dashboard-outside-folder ()
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "runner-folder-" t))))
         (first (expand-file-name "one" dir))
         (next (expand-file-name "two" dir))
         (gptel-runner-delegation-test--tool-names '("Read")))
    (unwind-protect
        (gptel-runner-delegation-test--with-run
          (with-temp-file first (insert "one"))
          (with-temp-file next (insert "two"))
          (with-current-buffer parent (setq-local gptel-confirm-tool-calls 'auto))
          (let ((gptel-runner-headless nil))
            (gptel-runner-delegation-test--tool fsm "Read" (list :file_path first))
            (should (equal (plist-get (car interactions) :outside-folders) (list dir)))
            (save-window-excursion
              (with-current-buffer (gptel-runner-review-tools call)
                (search-forward (concat "Approve + remember folder " dir))
                (button-activate (button-at (1- (point))))
                (should-not (gptel-runner-gptel-pending-interactions call))
                (setq interactions nil)
                (gptel-runner-delegation-test--tool fsm "Read" (list :file_path next))
                (should-not interactions)
                (goto-char (point-min))
                (search-forward "Revoke outside access")
                (button-activate (button-at (1- (point))))
                (gptel-runner-delegation-test--tool fsm "Read" (list :file_path next))
                (should (equal (plist-get (car interactions) :outside-folders) (list dir)))))))
      (delete-directory dir t))))

(ert-deftest gptel-runner-delegation-worker-outside-folder ()
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "runner-child-folder-" t))))
         (file (expand-file-name "evidence" dir)))
    (unwind-protect
        (gptel-runner-delegation-test--with-run
          (with-temp-file file (insert "evidence"))
          (let* ((child (gptel-agent--run-fsm (gptel-runner-delegation-test--agent fsm t)))
                 (info (gptel-fsm-info child))
                 (owner (plist-get info :buffer))
                 (gptel-runner-jobs--run pipeline)
                 (gptel-runner-jobs--invocation '(:id "job" :epoch 1))
                 (gptel-runner-jobs--command-started nil))
            (push (gptel-get-tool "Read") (plist-get info :tools))
            (gptel-runner-delegation-test--tool child "Read" (list :file_path file))
            (should (equal (plist-get (car interactions) :outside-folders) (list dir)))
            (cl-flet ((approve (folder)
                        (gptel-runner-jobs--apply-command
                         (list :operation 'approve :invocation "job" :epoch 1
                               :arguments (list :call-id (gptel-runner-call-id call)
                                                :call-epoch 1 :generation (gptel-runner-call-generation call)
                                                :interaction-id (plist-get (car interactions) :id)
                                                :allow-folder folder)))))
              (should-error (approve "/") :type 'user-error)
              (should-not gptel-runner-jobs--command-started)
              (approve dir)
              (should-error (approve dir) :type 'user-error))
            (should (equal (buffer-local-value 'gptel-agent-access--folders owner) (list dir)))
            (should-not (buffer-local-value 'gptel-agent-access--grant parent))
            (gptel-runner-gptel-revoke-outside-access call)
            (should-not (buffer-local-value 'gptel-agent-access--grant owner))))
      (delete-directory dir t))))

(provide 'gptel-runner-folder-integration)
;;; gptel-runner-folder-integration.el ends here
