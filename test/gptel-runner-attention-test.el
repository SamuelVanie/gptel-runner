;;; gptel-runner-attention-test.el --- Pending decision tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-runner)
(require 'gptel-runner-attention)
(require 'gptel-runner-canvas-helpers)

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
             (gptel-runner-dashboard-columns '(state))
             (gptel-runner-dashboard--collapsed (list (list 'run (gptel-runner-run-id run))))
             (gptel-runner-dashboard-refresh-interval nil)
             (gptel-runner-dashboard-buffer "*Runner test collapsed*")
             (items (gptel-runner-attention-items)))
        (should-not (gptel-runner-run-active-calls run))
        (should (length= items 2))
        (should (floatp (plist-get (car items) :time)))
        (should (eq (plist-get (car items) :kind) 'feedback))
        (should (equal (gptel-runner-attention-summary (gptel-runner-attention-decisions run))
                       "2 awaiting feedback"))
        (save-window-excursion
          (unwind-protect
              (progn
                (gptel-runner-show-dashboard)
                (setq-local gptel-runner-dashboard--collapsed
                            (list (list 'run (gptel-runner-run-id run))))
                (gptel-runner-dashboard-refresh)
                (funcall (plist-get (cadr items) :visit))
                (should (eq (gptel-runner-ui--call-at-point) (cadr calls))))
            (kill-buffer gptel-runner-dashboard-buffer)))
        (dolist (n '(2 1 0))
          (should (= n (length (gptel-runner-attention-decisions run))))
          (should (= n (length (gptel-runner-attention-items))))
          (let* ((snapshot (gptel-runner-canvas-test--invoke "runner.snapshot"))
                 (row (aref (alist-get 'runs snapshot) 0))
                 (detail (gptel-runner-canvas-test--invoke "runner.detail" (list (assq 'id row))))
                 (steps (alist-get 'children (alist-get 'root detail)))
                 (folded (gptel-runner-ui--entries)))
            (should (= n (alist-get 'attention row) (alist-get 'attention detail)
                       (cl-loop for step across steps sum (alist-get 'attention step))))
            (should (length= folded 1))
            (should (equal (aref (cadar folded) 0)
                           (if (zerop n) "succeeded" (format "%d awaiting feedback" n)))))
          (when calls
            (gptel-runner-complete-call-from-buffer "Accepted" (pop calls))
            (should-error (funcall (plist-get (pop items) :visit)) :type 'user-error)))
        (should (eq (gptel-runner-run-state run) 'succeeded))))))

(ert-deftest gptel-runner-attention-local-feedback-survives-unreadable-history ()
  (gptel-runner-canvas-test--isolated
    (let ((gptel-runner--agents (make-hash-table :test #'eq)))
      (gptel-runner-register-agent 'reviewer)
      (let* ((driver (gptel-runner-fake-queue
                      (gptel-runner-fake-driver-create) 'reviewer '(:value "Draft")))
             (run (gptel-runner-start
                   (gptel-runner-agent-step :id 'a :agent 'reviewer :prompt "A" :pause-after t)
                   :driver driver)))
        (cl-letf (((symbol-function 'gptel-runner-invocation-list)
                   (lambda (&rest _) (signal 'file-error '("Unreadable job history")))))
          (should (eq (plist-get (car (gptel-runner-attention-items)) :kind) 'feedback))
          (gptel-runner-complete-call-from-buffer "Accepted" (car (gptel-runner-run-calls run)))
          (should-error (gptel-runner-attention-items) :type 'file-error))))))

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
    (let ((requests (gptel-runner-jobs-ui--call-interactions run (car (last (plist-get run :calls))))))
      (should (equal (mapcar (lambda (item) (plist-get item :id)) requests) '("q" "ask")))
      (should (equal "1 question · 1 approval"
                     (gptel-runner-jobs-ui--interaction-summary requests))))
    (should-not (gptel-runner-attention-decisions (cons :phase (cons 'closed run))))
    (should-not (gptel-runner-attention-decisions (cons :forgotten-epoch (cons 2 run))))))

(ert-deftest gptel-runner-attention-worker-visits-exact-section-and-rechecks-owner ()
  (gptel-runner-canvas-test--isolated
    (let* ((gptel-runner-dashboard-refresh-interval nil)
           (gptel-runner-dashboard-columns '(state))
           (record (copy-tree
                    '(:format runner-invocation :version 1 :id "review" :phase open :epoch 2
                      :workflow demo :state running :workspace "/projects/release/" :created-at 1
                      :calls ((:id "c" :node inspect :kind agent :epoch 2 :generation 3
                               :state waiting-confirmation))
                      :interactions ((:id "a" :call-id "c" :epoch 2 :generation 3
                                      :tools ((:name "Shell" :args (:command "ls"))))
                                     (:id "q" :kind question :call-id "c" :epoch 2 :generation 3
                                      :questions ((:question "Where?") (:question "Why?")))))))
           (manifest (expand-file-name "runs/review/manifest.el"))
           (live t))
      (gptel-runner-jobs--write manifest record)
      (cl-letf (((symbol-function 'gptel-runner-invocation-live-p) (lambda (_) live))
                ((symbol-function 'gptel-runner-job-command)
                 (lambda (&rest _) (ert-fail "Reading a decision sent a command")))
                ((symbol-function 'gptel-runner-invocation-call) #'ignore))
        (let ((items (gptel-runner-attention-items)))
          (should (length= items 2))
          (should (equal (plist-get (car items) :project) "/projects/release/"))
          (should (equal (mapcar #'cadr (gptel-runner-jobs-ui--entries))
                         '(["2 decisions pending"] ["2 decisions pending"])))
          (should (= 2 (alist-get 'attention
                                  (gptel-runner-canvas-test--invoke
                                   "runner.detail" '((id . "background:review"))))))
          (save-window-excursion
            (unwind-protect
                (cl-loop for item in items for id in '("a" "q") do
                         (funcall (plist-get item :visit))
                         (should (derived-mode-p 'gptel-runner-panel-mode))
                         (should (equal (get-text-property (point) 'runner-section) id))
                         (should (equal gptel-runner-background--target
                                        '(background-call "review" 2 "c"))))
              (when (derived-mode-p 'gptel-runner-panel-mode) (kill-buffer))))
          (setq live nil)
          (should-not (gptel-runner-attention-items))
          (should-error (funcall (plist-get (car items) :visit)) :type 'user-error)
          (setq live t)
          (setf (plist-get record :epoch) 3)
          (gptel-runner-jobs--write manifest record)
          (should-error (funcall (plist-get (cadr items) :visit)) :type 'user-error))))))

(ert-deftest gptel-runner-attention-reuses-only-current-store-without-creating-it ()
  (gptel-runner-canvas-test--isolated
    (let ((gptel-runner-attention--history-cache (make-hash-table :test #'equal))
          (read-record (symbol-function 'gptel-runner-jobs--record))
          (reads 0))
      (gptel-runner-jobs--write
       (expand-file-name "runs/review/manifest.el")
       '(:format runner-invocation :version 1 :id "review" :phase open :epoch 1
         :workflow demo :state running :created-at 1
         :calls ((:id "c" :node inspect :kind agent :epoch 1 :state waiting-feedback))))
      (cl-letf (((symbol-function 'gptel-runner-invocation-live-p) (lambda (_) t))
                ((symbol-function 'gptel-runner-jobs--record)
                 (lambda (path type) (cl-incf reads) (funcall read-record path type))))
        (let ((visit (plist-get (car (gptel-runner-attention-items)) :visit)))
          (should (length= (gptel-runner-attention-items) 1))
          (should (= reads 1))
          (let ((gptel-runner-job-directory (expand-file-name "unused")))
            (should-not (gptel-runner-attention-items))
            (should (zerop (hash-table-count gptel-runner-attention--history-cache)))
            (should-error (funcall visit) :type 'user-error)
            (should-not (file-exists-p gptel-runner-job-directory)))
          (should (length= (gptel-runner-attention-items) 1))
          (should (= reads 2)))))))

(provide 'gptel-runner-attention-test)
;;; gptel-runner-attention-test.el ends here
