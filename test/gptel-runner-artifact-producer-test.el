;;; gptel-runner-artifact-producer-test.el --- Publication identity -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-runner-canvas-helpers)

(ert-deftest gptel-runner-artifact-producer-records-exact-iteration ()
  (gptel-runner-canvas-test--isolated
    (let* ((body (gptel-runner-elisp-step
                  :id 'publish :function
                  (lambda (run _node)
                    (with-temp-buffer
                      (gptel-runner-write-artifact run "report" "repeat")))))
           (run (gptel-runner-start
                 (gptel-runner-repeat-until
                  :id 'loop :max 2 :body body
                  :until (lambda (run) (= 2 (gptel-runner-iteration run 'loop))))))
           (calls (gptel-runner-run-calls run)))
      (should (eq (gptel-runner-run-state run) 'succeeded))
      (should (= (length calls) 2))
      (should (equal (mapcar #'gptel-runner-call-id calls)
                     (mapcar (lambda (item) (plist-get item :call-id))
                             (gptel-runner-artifacts run))))
      ;; Out-of-band publication must not assume the last call produced it.
      (should-not (plist-get (gptel-runner-write-artifact run "manual" "later")
                             :call-id)))))

(ert-deftest gptel-runner-artifact-producer-supports-async-callbacks ()
  (gptel-runner-canvas-test--isolated
    (let* (publish
           (run (gptel-runner-start
                 (gptel-runner-elisp-step
                  :id 'capture :async t :function
                  (lambda (run _node succeed _fail)
                    (let ((call gptel-runner-current-elisp-call))
                      (setq publish
                            (lambda ()
                              (funcall succeed
                                       (gptel-runner-write-artifact
                                        run "later" "async" nil call)))))
                    nil))))
           (call (car (gptel-runner-run-calls run)))
           (other (gptel-runner-start (gptel-runner-sequence))))
      (should-not gptel-runner-current-elisp-call)
      (should-error (gptel-runner-write-artifact other "unrelated" "text" nil call)
                    :type 'user-error)
      (should-not (gptel-runner-artifacts other))
      (funcall publish)
      (should (eq (gptel-runner-run-state run) 'succeeded))
      (should-error (funcall publish) :type 'user-error)
      (should (length= (gptel-runner-artifacts run) 1))
      (should (equal (gptel-runner-call-id call)
                     (plist-get (car (gptel-runner-artifacts run)) :call-id))))))

(ert-deftest gptel-runner-artifact-producer-rejects-retried-and-cancelled-calls ()
  (gptel-runner-canvas-test--isolated
    (let* (reject publish
           (run (gptel-runner-start
                 (gptel-runner-elisp-step
                  :id 'capture :async t :retries 1
                  :function
                  (lambda (run _node _succeed fail)
                    (let ((call gptel-runner-current-elisp-call))
                      (setq reject fail
                            publish (lambda ()
                                      (gptel-runner-write-artifact run "out" "text" nil call))))
                    nil))))
           (first publish))
      (funcall reject '(error "Retry"))
      (should-not (eq first publish))
      (should-error (funcall first) :type 'user-error)
      (should (funcall publish))
      (gptel-runner-abort-run run)
      (should-error (funcall publish) :type 'user-error)
      (should (length= (gptel-runner-artifacts run) 1)))))

(provide 'gptel-runner-artifact-producer-test)
;;; gptel-runner-artifact-producer-test.el ends here
