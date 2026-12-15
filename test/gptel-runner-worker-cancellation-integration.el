;;; gptel-runner-worker-cancellation-integration.el --- Worker cancellation -*- lexical-binding: t; -*-

(require 'gptel-runner-delegation-test)

(ert-deftest gptel-runner-delegation-close-worker-during-approval ()
  (dolist (background '(nil t))
    (dolist (headless '(nil t))
      (gptel-runner-delegation-test--with-run
        (let* ((gptel-runner-headless headless)
               (worker (gptel-runner-delegation-test--agent fsm background))
               (child (gptel-agent--run-fsm worker))
               (buffer (gptel-agent--run-child-buffer worker))
               (id (buffer-local-value 'gptel-runner-store--child-id buffer)))
          (when background
            (gptel-runner-delegation-test--answer fsm "Provisional")
            (should (eq (gptel-fsm-state fsm) 'AGWT)))
          (with-current-buffer buffer (setq-local gptel-confirm-tool-calls t))
          (gptel-runner-delegation-test--tool child "delegation_probe" nil)
          (should (eq (gptel-runner-call-state call) 'waiting-confirmation))
          (setq requests nil)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (should (kill-buffer buffer)))
          (gptel-runner-delegation-test--settle)
          (should-not (buffer-live-p buffer))
          (should (eq (car (plist-get (gethash id (gptel-runner-run-child-chats pipeline))
                                       :chat))
                      'transcript))
          (should (equal requests (list fsm)))
          (should (eq (gptel-fsm-state fsm) 'WAIT))
          (should (eq (gptel-runner-call-state call) 'running))
          (should-not (gptel-runner-call-tool-names call))
          (should-not (gptel-runner-gptel--interactions call))
          (should-error (gptel-runner-gptel-answer-interaction
                         call (plist-get (car interactions) :id) t)
                        :type 'user-error)
          (should-not executions)
          (gptel-runner-delegation-test--answer fsm "Continued")
          (should (eq (gptel-runner-run-state pipeline) 'succeeded)))))))

(ert-deftest gptel-runner-delegation-close-worker-preserves-sibling-approval ()
  (gptel-runner-delegation-test--with-run
    (let* ((first (gptel-runner-delegation-test--agent fsm t))
           (second (gptel-runner-delegation-test--agent fsm t)))
      (dolist (worker (list first second))
        (with-current-buffer (gptel-agent--run-child-buffer worker)
          (setq-local gptel-confirm-tool-calls t))
        (gptel-runner-delegation-test--tool
         (gptel-agent--run-fsm worker) "delegation_probe" nil))
      (setq requests nil)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (should (kill-buffer (gptel-agent--run-child-buffer first))))
      ;; The parent is already receiving its own response.  There is no
      ;; request boundary to expire stale approvals until the next event.
      (should-not requests)
      (should (eq (gptel-runner-call-state call) 'waiting-confirmation))
      (should (= (length (gptel-runner-gptel--interactions call)) 1))
      (should (equal (gptel-runner-gptel-pending-interactions call)
                     (list (car interactions))))
      (gptel-runner-gptel-answer-interaction call (plist-get (car interactions) :id) t)
      (should (equal executions (list (gptel-agent--run-child-buffer second))))
      (should (equal requests (list (gptel-agent--run-fsm second))))
      (should (eq (gptel-runner-call-state call) 'running)))))

(provide 'gptel-runner-worker-cancellation-integration)
;;; gptel-runner-worker-cancellation-integration.el ends here
