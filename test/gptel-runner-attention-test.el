;;; gptel-runner-attention-test.el --- Pending decision tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-runner)
(require 'gptel-runner-attention)
(require 'gptel-runner-canvas-test)

(ert-deftest gptel-runner-attention-suspended-parallel-reviews ()
  (gptel-runner-canvas-test--isolated
    (let ((gptel-runner--agents (make-hash-table :test #'eq)))
      (gptel-runner-register-agent 'reviewer)
      (let* ((driver (gptel-runner-fake-queue
                      (gptel-runner-fake-driver-create) 'reviewer
                      '(:value "Draft A") '(:value "Draft B")))
             (run (gptel-runner-start
                   (gptel-runner-parallel
                    (gptel-runner-agent-step :id 'a :agent 'reviewer :prompt "A" :pause-after t)
                    (gptel-runner-agent-step :id 'b :agent 'reviewer :prompt "B" :pause-after t))
                   :driver driver :max-concurrency 2))
             (calls (copy-sequence (gptel-runner-run-calls run)))
             (items (gptel-runner-attention-items)))
        (should-not (gptel-runner-run-active-calls run))
        (should (length= items 2))
        (should (floatp (plist-get (car items) :time)))
        (should (eq (plist-get (car items) :kind) 'feedback))
        (should (equal (gptel-runner-attention-summary (gptel-runner-attention-decisions run))
                       "2 awaiting feedback"))
        (dolist (n '(2 1 0))
          (should (= n (length (gptel-runner-attention-decisions run))))
          (should (= n (length (gptel-runner-attention-items))))
          (when calls
            (gptel-runner-complete-call-from-buffer "Accepted" (pop calls))
            (should-error (funcall (plist-get (pop items) :visit)) :type 'user-error)))
        (should (eq (gptel-runner-run-state run) 'succeeded))))))

(ert-deftest gptel-runner-attention-worker-current-requests-only ()
  (let* ((run '(:id "job" :state running :epoch 2
                :calls ((:id "earlier" :node old :epoch 1 :state waiting-feedback)
                        (:id "superseded" :node a :epoch 2 :state waiting-feedback)
                        (:id "active" :node a :epoch 2 :state waiting-feedback :feedback-active t)
                        (:id "child" :node b :epoch 2 :state waiting-tool :generation 3))
                :interactions ((:id "q" :kind question :call-id "child" :epoch 2 :generation 3
                                :questions ((:question "When?") (:question "How?")))
                               (:id "ask" :call-id "child" :epoch 2 :generation 3)
                               (:id "ask" :call-id "child" :epoch 2 :generation 3)
                               (:id "old" :call-id "child" :epoch 1 :generation 3)
                               (:id "stale" :call-id "child" :epoch 2 :generation 2))))
         (decisions (gptel-runner-attention-decisions run)))
    (should (equal (mapcar (lambda (item) (plist-get item :kind)) decisions)
                   '(question approval)))
    (should (equal (gptel-runner-attention-summary decisions) "2 decisions pending"))
    (should (equal (gptel-runner-attention-summary (cdr decisions)) "1 approval pending"))
    (should (equal (gptel-runner-attention-summary (list (car decisions))) "1 question pending"))
    (should-not (gptel-runner-attention-decisions (cons :phase (cons 'closed run))))
    (should-not (gptel-runner-attention-decisions (cons :forgotten-epoch (cons 2 run))))))

(provide 'gptel-runner-attention-test)
;;; gptel-runner-attention-test.el ends here
