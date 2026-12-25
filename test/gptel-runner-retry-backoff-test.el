;;; gptel-runner-retry-backoff-test.el --- Retry policy bounds -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-runner)

(ert-deftest gptel-runner-retry-backoff-honors-minimum-and-bounds-5xx ()
  (let ((gptel-runner--agents (make-hash-table :test #'eq))
        (gptel-runner--runs (make-hash-table :test #'equal))
        (driver (gptel-runner-fake-driver-create))
        (jitter 0.0))
    (gptel-runner-register-agent
     'worker :retry-policy (gptel-runner-retry-policy-create
                            :max-retries 4 :base-delay 2 :max-delay 5 :jitter 0.25))
    (gptel-runner-fake-queue
     driver 'worker
     '(:status transient :metadata (:http-status 500))
     '(:status transient :metadata (:http-status 501))
     '(:status transient :metadata (:http-status 504))
     '(:status transient :metadata (:http-status 429 :retry-after 120))
     '(:status transient :metadata (:http-status 503)))
    (cl-letf (((symbol-function 'cl-random) (lambda (_limit &optional _state) jitter)))
      (let* ((run (gptel-runner-start
                   (gptel-runner-agent-step :id 'work :agent 'worker :prompt "Research")
                   :driver driver))
             (call (car (gptel-runner-run-calls run))))
        (unwind-protect
            (progn
              (dolist (delay '(1.5 3.0 5 120))
                (should (eq 'retry-wait (gptel-runner-call-state call)))
                (let* ((event (cl-find 'request-retry-scheduled (gptel-runner-run-events run)
                                       :key #'gptel-runner-event-type :from-end t))
                       (timer (gptel-runner-call-retry-timer call)))
                  (should (= delay (plist-get (gptel-runner-event-data event) :delay)))
                  (setq jitter (if (= delay 3.0) 0.99 0.0))
                  (cancel-timer timer)
                  (apply (timer--function timer) (timer--args timer))))
              (should (eq 'failed (gptel-runner-run-state run)))
              (should (= 5 (length (gptel-runner-fake-driver-starts driver))))
              (should-not (gptel-runner-call-retry-timer call)))
          (gptel-runner-abort-run run))))))

(ert-deftest gptel-runner-retry-backoff-abort-on-notification-releases-timer ()
  (let ((gptel-runner--agents (make-hash-table :test #'eq))
        (gptel-runner--runs (make-hash-table :test #'equal))
        (driver (gptel-runner-fake-driver-create))
        (gptel-runner-event-hook
         (list (lambda (event)
                 (when (eq 'request-retry-scheduled (gptel-runner-event-type event))
                   (gptel-runner-abort-run (gptel-runner-find-run
                                            (gptel-runner-event-run-id event))))))))
    (gptel-runner-register-agent 'worker)
    (gptel-runner-fake-queue
     driver 'worker '(:status transient :metadata (:http-status 429 :retry-after 120)))
    (let* ((run (gptel-runner-start
                 (gptel-runner-agent-step :id 'work :agent 'worker :prompt "Research")
                 :driver driver))
           (call (car (gptel-runner-run-calls run))))
      (should (eq 'cancelled (gptel-runner-run-state run)))
      (should-not (gptel-runner-call-retry-timer call)))))

(provide 'gptel-runner-retry-backoff-test)
;;; gptel-runner-retry-backoff-test.el ends here
