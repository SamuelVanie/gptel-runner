;;; gptel-runner-stream-integration.el --- Stream guard tests -*- lexical-binding: t; -*-

(require 'gptel-runner-gptel-test)
(require 'gptel-openai-responses)

(ert-deftest gptel-runner-stream-counts-only-new-whitespace-outside-strings ()
  (let ((detect (gptel-runner-gptel--stream-whitespace-detector 4))
        parts)
    ;; Split an escaped quote and a literal backslash across deltas.
    (dolist (delta '("{\"text\":\"a\\" "\"    " "\\" "\\    " "\",  "))
      (push delta parts)
      (should-not (funcall detect parts)))
    ;; No delta arrived.  Prior blanks must not count twice.
    (should-not (funcall detect parts))
    (push "\t" parts)
    (should-not (funcall detect parts))
    (push "\r" parts)
    (should (funcall detect parts))))

(ert-deftest gptel-runner-stream-resets-at-argument-and-progress-boundaries ()
  (let ((detect (gptel-runner-gptel--stream-whitespace-detector 4))
        (parts (list "{   ")))
    (should-not (funcall detect parts))
    ;; Two deltas in one filter pass, most recent first.  Progress resumes.
    (setq parts (cons "\"k\":1\n" (cons "   " parts)))
    (should-not (funcall detect parts))
    ;; A new argument replaced the list without an observable nil in between.
    (setq parts (list "   "))
    (should-not (funcall detect parts))
    (should-not (funcall detect nil))
    (should-not (funcall detect (list "\n")))))

(defmacro gptel-runner-stream-test--with-pipe (&rest body)
  "Run BODY with a local pipe and gptel's real Responses stream parser."
  (declare (indent 0))
  `(with-temp-buffer
     (let* ((gptel-runner-stream-whitespace-limit 8)
            (cleanups 0) (sentinels 0) (failures 0)
            (call (gptel-runner-call-create :state 'running))
            (info (list :stream t :runner-request-managed t :context call
                        :backend (gptel--make-openai-responses :name "local")
                        :uuid "first" :data (list :input []) :callback #'ignore))
            (fsm (gptel-make-fsm
                  :state 'WAIT :info info
                  :handlers (list (list 'ERRS (lambda (_) (cl-incf failures))))))
            (proc (make-pipe-process
                   :name "runner-stream-local" :buffer (current-buffer) :noquery t
                   :filter #'gptel-curl--stream-filter
                   :sentinel (lambda (&rest _) (cl-incf sentinels))))
            (entry (cons proc (cons fsm (lambda ()
                                          (cl-incf cleanups)
                                          (delete-process proc)))))
            (sibling (list 'another-transport (gptel-make-fsm)))
            (gptel--request-alist (list entry sibling)))
       (setf (gptel-runner-call-fsm call) fsm)
       (unwind-protect (progn ,@body)
         (when (process-live-p proc) (delete-process proc))))))

(defun gptel-runner-stream-test--delta (text)
  "Return a Responses function argument delta containing TEXT."
  (concat "event: response.function_call_arguments.delta\n"
          "data: " (json-serialize (list :delta text)) "\n\n"))

(ert-deftest gptel-runner-stream-detaches-only-the-stalled-transport-once ()
  (gptel-runner-stream-test--with-pipe
    (gptel-runner-gptel--watch-stream fsm)
    (let ((filter (process-filter proc)))
      (gptel-runner-gptel--watch-stream fsm)
      (should (eq filter (process-filter proc)))
      (funcall filter proc (concat "HTTP/2 200\r\n\r\n"
                                   (gptel-runner-stream-test--delta
                                    "{\"end_line\":300  \n\t \t ")))
      (should (eq (gptel-fsm-state fsm) 'TYPE))
      (should (process-live-p proc))
      (funcall filter proc (gptel-runner-stream-test--delta "\n"))
      (should (eq (gptel-fsm-state fsm) 'ERRS))
      (should (plist-get info :runner-stream-stalled))
      (should (string-match-p "stalled" (plist-get info :error)))
      (should (equal (plist-get info :http-status) "200"))
      (should-not (process-live-p proc))
      (should (equal gptel--request-alist (list sibling)))
      ;; Simulate a queued stale filter callback after the attempt was removed.
      (funcall filter proc (gptel-runner-stream-test--delta "ignored"))
      (should (= cleanups failures 1))
      (should (zerop sentinels)))))

(ert-deftest gptel-runner-stream-ignores-other-transports-and-disabled-checks ()
  (gptel-runner-stream-test--with-pipe
    (dolist (change '((:runner-request-managed nil) (:stream nil) (:data (:messages []))))
      (let ((saved (plist-get info (car change))))
        (plist-put info (car change) (cadr change))
        (gptel-runner-gptel--watch-stream fsm)
        (plist-put info (car change) saved)))
    (let ((gptel-runner-stream-whitespace-limit nil))
      (gptel-runner-gptel--watch-stream fsm))
    (should (eq (process-filter proc) #'gptel-curl--stream-filter))))

(ert-deftest gptel-runner-stream-cancellation-during-cleanup-wins ()
  (gptel-runner-stream-test--with-pipe
    (setcdr (cdr entry)
            (lambda ()
              (cl-incf cleanups)
              (gptel--fsm-transition fsm 'ABRT)
              (error "Cleanup interrupted")))
    (gptel-runner-gptel--watch-stream fsm)
    (funcall (process-filter proc) proc
             (concat "HTTP/2 200\r\n\r\n"
                     (gptel-runner-stream-test--delta "{\"line\":300        ")))
    (should (eq (gptel-fsm-state fsm) 'ABRT))
    (should-not (process-live-p proc))
    (should (= cleanups 1))
    (should (= failures sentinels 0))))

(ert-deftest gptel-runner-stream-preserves-errors-and-ignores-replaced-sends ()
  (dolist (condition '(failure completed cancelled replaced))
    (gptel-runner-stream-test--with-pipe
      (set-process-filter
       proc (lambda (_proc _output)
              (setf (gptel-fsm-state fsm) 'TYPE)
              (plist-put info :partial_json '("        "))
              (pcase condition
                ('failure (plist-put info :error "Original error"))
                ('completed (plist-put info :stop-reason "completed"))
                ('cancelled (cl-incf (gptel-runner-call-generation call)))
                ('replaced (plist-put info :uuid "second")))))
      (gptel-runner-gptel--watch-stream fsm)
      (funcall (process-filter proc) proc "event")
      (when (eq condition 'failure)
        (should (equal (plist-get info :error) "Original error")))
      (should-not (plist-get info :runner-stream-stalled))
      (should (process-live-p proc))
      (should (= cleanups failures 0)))))

(provide 'gptel-runner-stream-integration)
;;; gptel-runner-stream-integration.el ends here
