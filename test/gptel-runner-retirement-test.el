;;; gptel-runner-retirement-test.el --- Driver teardown regressions -*- lexical-binding: t; -*-

(require 'gptel-runner-dispatch-test)

(defun gptel-runner-retirement-test--start (driver callback)
  "Start a manual writer with DRIVER and terminal CALLBACK."
  (gptel-runner-register-agent 'writer :workspace-mode 'write)
  (gptel-runner-fake-queue driver 'writer '(:manual t))
  (gptel-runner-start
   (gptel-runner-agent-step :agent 'writer :prompt "write" :save-as 'answer)
   :driver driver :allow-writes t :callback callback))

(defun gptel-runner-retirement-test--idle (run driver)
  "Check that RUN and DRIVER have no remaining work."
  (should-not (gptel-runner-run-queue run))
  (should-not (gptel-runner-run-active-calls run))
  (should (zerop (gptel-runner-run-active-count run)))
  (should (zerop (gptel-runner-run-writer-active run)))
  (should (zerop (gptel-runner-fake-driver-active driver)))
  (should (zerop (hash-table-count (gptel-runner-fake-driver-timers driver))))
  (should (zerop (hash-table-count (gptel-runner-fake-driver-pending driver)))))

(ert-deftest gptel-runner-retirement-fake-cancel-during-observation ()
  (gptel-runner-dispatch-test--isolated
    (gptel-runner-register-agent 'worker)
    (let* ((driver (gptel-runner-fake-queue
                    (gptel-runner-fake-driver-create) 'worker
                    '(:manual t :observations ((waiting-tool "stop")))))
           (gptel-runner-event-hook
            (list (lambda (event)
                    (when (eq 'waiting-tool (gptel-runner-event-type event))
                      (gptel-runner-abort-run
                       (gptel-runner-find-run (gptel-runner-event-run-id event)))))))
           (run (gptel-runner-start
                 (gptel-runner-agent-step :agent 'worker :prompt "work")
                 :driver driver)))
      (should (eq (gptel-runner-run-state run) 'cancelled))
      (gptel-runner-retirement-test--idle run driver))))

(ert-deftest gptel-runner-retirement-fake-retires-exact-attempt-once ()
  (gptel-runner-dispatch-test--isolated
    (gptel-runner-register-agent 'worker)
    (let* ((driver (gptel-runner-fake-queue
                    (gptel-runner-fake-driver-create) 'worker
                    '(:manual t) '(:delay 60 :value "done")))
           (step (gptel-runner-agent-step :agent 'worker :prompt "work"))
           (first (gptel-runner-start step :driver driver))
           (call (car (gptel-runner-run-calls first)))
           (late (gethash (gptel-runner-call-id call)
                          (gptel-runner-fake-driver-pending driver))))
      (gptel-runner-abort-run first)
      (let* ((second (gptel-runner-start step :driver driver))
             (timer (caar (hash-table-values (gptel-runner-fake-driver-timers driver)))))
        (cancel-timer timer)
        (funcall late '(:value "stale"))
        (should (= (gptel-runner-fake-driver-active driver) 1))
        (apply (timer--function timer) (timer--args timer))
        (should (eq (gptel-runner-run-state second) 'succeeded))
        (gptel-runner-retirement-test--idle second driver)))))

(ert-deftest gptel-runner-retirement-start-error-disarms-before-cancelling ()
  (dolist (failure '(error quit))
    (gptel-runner-dispatch-test--isolated
      (let* ((driver (gptel-runner-fake-driver-create))
             (start (symbol-function 'gptel-runner-driver-start))
             (cancel (symbol-function 'gptel-runner-driver-cancel))
             (cancellations 0) (callbacks 0) complete observe at-publication
             (gptel-runner-event-hook
              (list (lambda (event)
                      (when (memq (gptel-runner-event-type event)
                                  '(call-failed call-cancelled))
                        (setq at-publication
                              (list cancellations
                                    (gptel-runner-fake-driver-active driver))))))))
        (cl-letf (((symbol-function 'gptel-runner-driver-start)
                   (lambda (d call done notify)
                     (setq complete done observe notify)
                     (funcall start d call done notify)
                     (signal failure '("startup failed"))))
                  ((symbol-function 'gptel-runner-driver-cancel)
                   (lambda (d call)
                     (cl-incf cancellations)
                     (funcall cancel d call)
                     ;; A sentinel can run synchronously inside cancellation.
                     (funcall observe 'waiting-tool '("stale"))
                     (funcall complete 'success "obsolete")
                     (signal 'quit nil))))
          (let* ((run (gptel-runner-retirement-test--start
                       driver (lambda (_) (cl-incf callbacks))))
                 (call (car (gptel-runner-run-calls run)))
                 (expected (if (eq failure 'quit) 'cancelled 'failed)))
            (funcall complete 'success "late")
            (funcall observe 'waiting-tool '("late"))
            (should (eq (gptel-runner-run-state run) expected))
            (should (eq (gptel-runner-call-state call) expected))
            (should (equal at-publication '(1 0)))
            (should (= 1 callbacks cancellations))
            (should-not (gptel-runner-get run 'answer))
            (should-not (cl-find 'waiting-tool (gptel-runner-run-events run)
                                 :key #'gptel-runner-event-type))
            (gptel-runner-retirement-test--idle run driver)))))))

(ert-deftest gptel-runner-retirement-cleanup-errors-do-not-skip-releases ()
  (dolist (action '(abort pause))
    (gptel-runner-dispatch-test--isolated
      (let* ((driver (gptel-runner-fake-driver-create))
             (cancel (symbol-function 'gptel-runner-driver-cancel))
             (callbacks 0) (releases 0)
             (gptel-runner-call-release-hook
              (list (lambda (_) (error "first cleanup failed"))
                    (lambda (_) (cl-incf releases))))
             (gptel-runner-event-hook
              (list (lambda (event)
                      (when (memq (gptel-runner-event-type event)
                                  '(call-cleanup-error call-cancelled))
                        (error "observer failed")))))
             (run (gptel-runner-retirement-test--start
                   driver (lambda (_) (cl-incf callbacks))))
             (call (car (gptel-runner-run-calls run))))
        (cl-letf (((symbol-function 'gptel-runner-driver-cancel)
                   (lambda (d c) (funcall cancel d c) (signal 'quit nil))))
          (if (eq action 'abort)
              (gptel-runner-abort-run run)
            (gptel-runner-pause-call call)
            (should (eq (gptel-runner-call-state call) 'waiting-feedback))
            (gptel-runner-retirement-test--idle run driver)
            (gptel-runner-abort-call call)))
        (should (eq (gptel-runner-run-state run) 'cancelled))
        (should (= 1 releases callbacks))
        (should (cl-find 'call-cleanup-error (gptel-runner-run-events run)
                         :key #'gptel-runner-event-type))
        (gptel-runner-retirement-test--idle run driver)))))

(ert-deftest gptel-runner-retirement-cancel-during-admission-releases-once ()
  (dolist (admitted '(nil t))
    (gptel-runner-dispatch-test--isolated
      (let* ((driver (gptel-runner-fake-driver-create))
             (releases 0)
             (gptel-runner-call-admission-functions
              (list (lambda (call) (gptel-runner-abort-call call) admitted)))
             (gptel-runner-call-release-hook
              (list (lambda (_) (signal 'quit nil)) (lambda (_) (cl-incf releases))))
             (run (gptel-runner-retirement-test--start driver #'ignore)))
        (should (eq (gptel-runner-run-state run) 'cancelled))
        (should (= 1 releases))
        (should-not (gptel-runner-fake-driver-starts driver))
        (gptel-runner-retirement-test--idle run driver)))))

(ert-deftest gptel-runner-retirement-cancel-during-pause-stays-cancelled ()
  (dolist (scope '(call run))
    (gptel-runner-dispatch-test--isolated
      (let* ((driver (gptel-runner-fake-driver-create))
             (run (gptel-runner-retirement-test--start driver #'ignore))
             (call (car (gptel-runner-run-calls run)))
             (cancel (symbol-function 'gptel-runner-driver-cancel))
             (stops 0))
        (cl-letf (((symbol-function 'gptel-runner-driver-cancel)
                   (lambda (d c)
                     (cl-incf stops)
                     (funcall cancel d c)
                     (gptel-runner-abort-run run))))
          (if (eq scope 'call)
              (gptel-runner-pause-call call)
            (setf (gptel-runner-workflow-name (gptel-runner-run-workflow run))
                  'retirement)
            (gptel-runner-pause-run run)))
        (should (eq (gptel-runner-run-state run) 'cancelled))
        (should (eq (gptel-runner-call-state call) 'cancelled))
        (should (= 1 stops))
        (gptel-runner-retirement-test--idle run driver)))))

(provide 'gptel-runner-retirement-test)
;;; gptel-runner-retirement-test.el ends here
