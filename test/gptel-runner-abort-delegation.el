;;; gptel-runner-abort-delegation.el --- Abort advice ordering -*- lexical-binding: t; -*-

(require 'gptel-agent)
(require 'gptel-runner-transport-integration)

(ert-deftest gptel-runner-delegation-abort-with-agent-loaded-last ()
  ;; The suite preloads Agent.  Register its advice last as in a Runner-first session.
  (cl-letf (((symbol-function 'gptel-abort)))
    (advice-remove 'gptel-abort #'gptel-agent--abort-with-owned-runs)
    (advice-add 'gptel-abort :around #'gptel-agent--abort-with-owned-runs)
    (gptel-runner-transport--with-plan
      ;; Agent tracks this request even when it has no active child.
      (gptel-agent--workers-install fsm)
      (let* ((buffer (gptel-runner-call-buffer call))
             (managed (pop requests))
             (sibling (gptel-runner-transport--pipe
                       (gptel-make-fsm :handlers nil :info (list :buffer buffer)))))
        (should (process-live-p managed))
        (gptel-abort buffer)
        (should (eq (gptel-runner-run-state run) 'cancelled))
        (should-not (process-live-p managed))
        (should (process-live-p sibling))
        ;; A separate abort should still reach the ordinary gptel request.
        (gptel-abort buffer)
        (should-not (process-live-p sibling))))))

(provide 'gptel-runner-abort-delegation)
;;; gptel-runner-abort-delegation.el ends here
