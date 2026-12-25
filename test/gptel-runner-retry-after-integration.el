;;; gptel-runner-retry-after-integration.el --- HTTP retry delays -*- lexical-binding: t; -*-

(require 'gptel-runner-transport-integration)

(defun gptel-runner-retry-after--scheduled (run)
  "Return the most recent request retry scheduled in RUN."
  (gptel-runner-event-data
   (cl-find 'request-retry-scheduled (gptel-runner-run-events run)
            :key #'gptel-runner-event-type :from-end t)))

(defun gptel-runner-retry-after--check (call)
  "Check that CALL and the worker status respect the server's minimum."
  (let ((data (gptel-runner-retry-after--scheduled (gptel-runner-call-run call)))
        (status (buffer-local-value 'mode-line-process (gptel-runner-call-buffer call))))
    (should (eq 'retry-wait (gptel-runner-call-state call)))
    (should (= 429 (plist-get data :http-status)))
    (should (= 120 (plist-get data :delay)))
    (should (string-search "Retrying automatically" status))
    (should (string-search "120" status))))

(ert-deftest gptel-runner-retry-after-stream-reads-headers-once-per-attempt ()
  (gptel-runner-transport--with-plan
    (let ((process (pop requests)))
      (funcall (process-filter process) process "HTTP/2 429\r\nretry-")
      (funcall (process-filter process) process "after:\t120 \r\n\r\n")
      (gptel-runner-transport--exit process 0))
    (gptel-runner-retry-after--check call)
    (gptel-runner-gptel-test--retry call)
    ;; Neither the previous delay nor text in a response body is a header.
    (let ((process (pop requests)))
      (funcall (process-filter process) process
               "HTTP/2 503\r\nContent-Type: text/plain\r\n\r\nRetry-After: 500\r\n")
      (gptel-runner-transport--exit process 0))
    (let ((data (gptel-runner-retry-after--scheduled run)))
      (should (= 503 (plist-get data :http-status)))
      (should (<= 1.6 (plist-get data :delay) 2.4)))
    (gptel-runner-gptel-test--retry call)
    (gptel-runner-transport--complete (pop requests))
    (should (equal "Complete plan" (gptel-runner-get run 'proposal)))))

(ert-deftest gptel-runner-retry-after-nonstream-curl ()
  (gptel-runner-gptel-test--with-transport
    (let ((gptel--request-alist nil) (gptel-use-header-line nil))
      (gptel-runner-register-agent 'plan)
      (let* ((run (gptel-runner-start
                   (gptel-runner-agent-step :id 'plan :agent 'plan :prompt "Research")))
             (call (car (gptel-runner-run-calls run)))
             (fsm (pop requests))
             (process (gptel-runner-transport--pipe fsm))
             (headers "HTTP/1.1 429 Too Many Requests\r\nRetry-After: 120\r\n\r\n"))
        (set-process-sentinel process #'gptel-curl--sentinel)
        (with-current-buffer (process-buffer process)
          (insert headers "{\"error\":{\"message\":\"Try again later\"}}"
                  (format "(%s . %d)" (plist-get (gptel-fsm-info fsm) :uuid)
                          (length headers))))
        (let ((status (symbol-function 'process-status)))
          (cl-letf (((symbol-function 'process-status)
                     (lambda (p) (if (eq p process) 'exit (funcall status p)))))
            (gptel-runner-transport--exit process 0)))
        (gptel-runner-retry-after--check call)))))

(ert-deftest gptel-runner-retry-after-nonstream-url ()
  (gptel-runner-gptel-test--with-transport
    (let ((gptel-use-curl nil) (gptel-api-key "test") (gptel--request-alist nil)
          (gptel-use-header-line nil) (buffer (generate-new-buffer " *runner-url*"))
          callback)
      (unwind-protect
          (cl-letf (((symbol-function 'url-retrieve)
                     (lambda (_url cb &rest _) (setq callback cb) buffer)))
            (gptel-runner-register-agent 'plan)
            (let* ((run (gptel-runner-start
                         (gptel-runner-agent-step :id 'plan :agent 'plan :prompt "Research")))
                   (call (car (gptel-runner-run-calls run))))
              (with-current-buffer buffer
                (insert "HTTP/1.1 429 Too Many Requests\nRETRY-AFTER: 120\n\n")
                (setq-local url-http-response-status 429
                            url-http-end-of-headers (point-marker))
                (insert "{\"error\":{\"message\":\"Please wait\"}}")
                (goto-char (point-min))
                (funcall callback nil))
              (gptel-runner-retry-after--check call)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gptel-runner-retry-after-reads-only-the-final-response-headers ()
  (dolist (delay '(nil 120))
    (with-temp-buffer
      (insert "HTTP/1.1 200 Connection established\r\nRetry-After: 500\r\n\r\n"
              "HTTP/1.1 100 Continue\r\n\r\n"
              "HTTP/2 429\r\n"
              (if delay "Retry-After: 120\r\n" "")
              "\r\nHTTP/2 429\r\nRetry-After: 900\r\n\r\n")
      (let ((gptel--request-alist (list (list (current-buffer) 'request))))
        (should (equal delay (gptel-runner-gptel--transport-retry-after 'request)))))))

(ert-deftest gptel-runner-retry-after-date-and-malformed-values ()
  (let* ((now (float-time))
         (deadline (+ 3600 (floor now)))
         (date (let ((system-time-locale "C"))
                 (format-time-string "%a, %d %b %Y %T GMT" deadline t)))
         (delay (gptel-runner-gptel--retry-after-seconds date)))
    (should (<= (- deadline (float-time)) delay (- deadline now))))
  (dolist (invalid '(nil "" "-1" "123 junk" "invalid" :null 1.0e+INF))
    (should-not (gptel-runner-gptel--retry-after-seconds invalid))))

(ert-deftest gptel-runner-retry-after-failure-before-http-headers ()
  (gptel-runner-gptel-test--with-transport
    (let ((gptel-use-header-line nil))
      (gptel-runner-register-agent 'plan)
      (let* ((run (gptel-runner-start
                   (gptel-runner-agent-step :id 'plan :agent 'plan :prompt "Research")))
             (call (car (gptel-runner-run-calls run))))
        (dolist (raw '("() Could not parse HTTP response." "000" "503"))
          (let* ((fsm (pop requests)) (info (gptel-fsm-info fsm)))
            (plist-put info :http-status raw)
            (plist-put info :error "Connection failed")
            (gptel--fsm-transition fsm 'ERRS)
            (unless (equal raw "503")
              (should-not (plist-get (gptel-runner-retry-after--scheduled run) :http-status))
              (gptel-runner-gptel-test--retry call))))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should-not (gptel-runner-call-retry-timer call))
        (should (string-search "No more automatic retries"
                               (gptel-runner-ui--call-state call)))))))

(provide 'gptel-runner-retry-after-integration)
;;; gptel-runner-retry-after-integration.el ends here
