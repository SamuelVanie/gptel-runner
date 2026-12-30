;;; gptel-runner-graph-test.el --- Exact step selection -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-runner-canvas-helpers)

(defun gptel-runner-graph-test--repeat ()
  "Run two rounds, each with a separate publication under the same name."
  (gptel-runner-start
   (gptel-runner-repeat-until
    :id 'rounds :max 2
    :until (lambda (run) (= 2 (gptel-runner-iteration run 'rounds)))
    :body (gptel-runner-elisp-step
           :id 'write
           :function (lambda (run _node)
                       (let ((text (format "Version %s"
                                           (gptel-runner-call-iteration
                                            gptel-runner-current-elisp-call))))
                         (gptel-runner-write-artifact run "Report" text)
                         text))))))

(ert-deftest gptel-runner-graph-repeat-retains-precise-inspection-and-publication ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-graph-test--repeat))
           (id (concat "local:" (gptel-runner-run-id run)))
           (args (list (cons 'id id)))
           (detail (gptel-runner-canvas-test--invoke "runner.detail" args))
           (items (alist-get 'artifacts detail))
           (steps (alist-get 'executions detail)))
      (should (= (length steps) (length items) 2))
      (cl-loop for step across steps for item across items for i from 1
               for target = (cons (cons 'node (alist-get 'id step)) args)
               do (should (equal "node:write" (alist-get 'node step)))
               (should (= i (alist-get 'iteration step)))
               (should (equal (alist-get 'producer item) (alist-get 'id step)))
               (should (equal (format "Version %s" i)
                              (alist-get 'result
                                         (gptel-runner-canvas-test--invoke
                                          "runner.inspect" target)))))
      (should (equal "Version 2" (alist-get 'result
                                            (gptel-runner-canvas-test--invoke
                                             "runner.inspect" (cons '(node . "node:write") args)))))
      (should-error (gptel-runner-canvas-test--invoke
                     "runner.inspect" (cons '(node . "call:nil:missing") args)) :type 'user-error)
      (with-temp-buffer
        (setq-local gptel-runner-artifacts--context (cons run (car (gptel-runner-artifacts run))))
        (should (equal (alist-get 'nodeId (gptel-runner-canvas--step-target))
                       (alist-get 'producer (aref items 0))))
        (setq-local gptel-runner-artifacts--context
                    (cons run (gptel-runner-write-artifact run "manual" "later")))
        (should-error (gptel-runner-canvas--step-target) :type 'user-error)))))

(ert-deftest gptel-runner-graph-worker-reuses-call-id-in-different-epochs ()
  (gptel-runner-canvas-test--isolated
    (let* ((file (expand-file-name "runs/worker/manifest.el"))
           (record '(:format runner-invocation :version 1 :id "worker" :state succeeded
                     :phase closed :epoch 2 :workflow x :created-at 1
                     :tree (:kind agent :node inspect :state succeeded)
                     :calls ((:id "c" :node inspect :kind agent :epoch 1 :iteration 1
                              :state succeeded :result "one")
                             (:id "c" :node inspect :kind agent :epoch 2 :iteration 1
                              :state succeeded :result "two"))
                     :artifacts ((:name "Report" :file "report" :epoch 1 :call-id "c"))))
           (args '((id . "background:worker"))))
      (gptel-runner-jobs--write file record)
      (let* ((detail (gptel-runner-canvas-test--invoke "runner.detail" args))
             (item (aref (alist-get 'artifacts detail) 0))
             (target (cons (cons 'node (alist-get 'producer item)) args))
             (gptel-runner-background--target '(background-call "worker" 1 "c")))
        (should (equal (alist-get 'producer item)
                       (alist-get 'nodeId (gptel-runner-canvas--step-target))))
        (should (equal "one" (alist-get 'result
                                        (gptel-runner-canvas-test--invoke "runner.inspect" target))))
        (should (equal "two" (alist-get 'result
                                        (gptel-runner-canvas-test--invoke
                                         "runner.inspect" (cons '(node . "node:inspect") args)))))
        (gptel-runner-jobs--write file (append '(:forgotten-epoch 2) record))
        (should-error (gptel-runner-canvas--step-target) :type 'user-error)))))

(ert-deftest gptel-runner-graph-jump-seeds-only-the-new-view ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-graph-test--repeat))
           (call (car (gptel-runner-run-calls run)))
           (id (concat "local:" (gptel-runner-run-id run)))
           (other (gptel-runner-start (gptel-runner-sequence)))
           (gptel-runner-canvas--app 'original)
           options display)
      (cl-letf (((symbol-value 'features) (cons 'gptel-canvas features))
                ((symbol-function 'gptel-canvas-available-p) #'always)
                ((symbol-function 'gptel-canvas-create)
                 (lambda (&rest opts) (setq options opts) 'private))
                ((symbol-function 'gptel-canvas-open)
                 (lambda (app &optional destination)
                   (should (eq app 'private)) (setq display destination))))
        (with-temp-buffer
          (setq-local gptel-runner--call call)
          (setf (gptel-runner-call-buffer call) (current-buffer))
          (gptel-runner-show-step-in-graph 'xwidget))
        (should (eq display 'xwidget))
        (should (eq gptel-runner-canvas--app 'original))
        (should-not (plist-get options :owner))
        (should (string-prefix-p "runner-step-" (plist-get options :id)))
        (let* ((focus (alist-get 'focus (plist-get options :state)))
               (actions (plist-get options :actions))
               (snapshot (funcall (cdr (assoc "runner.snapshot" actions)) 'private nil))
               (node (alist-get 'nodeId focus))
               (inspect (cdr (assoc "runner.inspect" actions))))
          (should (equal (alist-get 'runId focus) id))
          (should (equal (alist-get 'id (aref (alist-get 'runs snapshot) 0)) id))
          (should (length= (alist-get 'runs snapshot) 1))
          (should-not (assoc "runner.start" actions))
          (should-not (assoc "runner.workflows" actions))
          (should (equal (alist-get 'result
                                    (funcall inspect 'private (list (cons 'id id) (cons 'node node))))
                         "Version 1"))
          (should-error (funcall inspect 'private
                                 (list (cons 'id (concat "local:" (gptel-runner-run-id other)))))
                        :type 'user-error)
          (remhash (gptel-runner-run-id run) gptel-runner--runs)
          (should-error (funcall inspect 'private (list (cons 'id id))) :type 'user-error))))))

(ert-deftest gptel-runner-graph-superseded-execution-cannot-accept-feedback ()
  (let* ((past '(:node review :id "old" :epoch 1 :generation 3 :state waiting-feedback :kind agent))
         (current '(:node review :id "new" :epoch 1 :generation 3 :state waiting-feedback :kind agent))
         (run (list :state 'running :epoch 1 :calls (list past current))))
    (should-not (gptel-runner-canvas-session--mode run past))
    (should (equal (gptel-runner-canvas-session--mode run current) "feedback"))))

(ert-deftest gptel-runner-graph-publication-survives-reload-continue-and-reload ()
  (gptel-runner-canvas-test--isolated
    (let ((count 0)
          (gptel-runner-store--coordinators (make-hash-table :test #'eq)))
      (gptel-runner-defworkflow durable-publication ()
        (gptel-runner-elisp-step
         :id 'publish :save-as 'report
         :function (lambda (run _node)
                     (gptel-runner-write-artifact run "report.html"
                                                  (format "Draft %d" (cl-incf count))))))
      (let* ((run (gptel-runner-start 'durable-publication))
             (first (gptel-runner-get run 'report))
             (producer (plist-get first :call-id))
             (key (gptel-runner-canvas--call-key producer nil)))
        (unwind-protect
            (dolist (n '(1 2))
              (gptel-runner-save-run run)
              (gptel-runner-store-flush-pending)
              (let ((file (gptel-runner-run-snapshot-file run)))
                (gptel-runner-forget-run run)
                (setq run (gptel-runner-load-run file)))
              (should (= n count (length (gptel-runner-run-calls run))))
              (should-not (gptel-runner-run-active-calls run))
              (should-not (gptel-runner-run-queue run))
              (let* ((call (car (gptel-runner-run-calls run)))
                     (args (list (cons 'id (concat "local:" (gptel-runner-run-id run)))))
                     (detail (gptel-runner-canvas-test--invoke "runner.detail" args)))
                (should (equal producer (gptel-runner-call-id call)))
                (should (eq 'succeeded (gptel-runner-call-state call)))
                (should-not (gptel-runner-call-on-complete call))
                (should-not (gptel-runner-call-buffer call))
                (should (equal key (alist-get 'producer (aref (alist-get 'artifacts detail) 0))))
                (should (equal key (alist-get 'id (aref (alist-get 'executions detail) 0))))
                (should (assoc (list 'call producer) (gptel-runner-ui--local-entries)))
                (should-error (gptel-runner-write-artifact run "later" "text" nil call)
                              :type 'user-error)
                (when (= n 1) (gptel-runner-continue run "Another version"))
                (with-temp-buffer
                  (gptel-runner-artifacts--remember run first)
                  (should (equal key (alist-get 'nodeId (gptel-runner-canvas--step-target)))))))
          (gptel-runner-store-cancel-save run))))))

(ert-deftest gptel-runner-graph-legacy-publication-never-borrows-newer-call ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-graph-test--repeat))
           (first (car (gptel-runner-artifacts run))))
      ;; Earlier snapshots could retain the descriptor without its call.
      (setf (gptel-runner-run-calls run) (cdr (gptel-runner-run-calls run)))
      (let ((items (gptel-runner-canvas--artifacts (gptel-runner-canvas--local-run run t))))
        (should (eq (alist-get 'producer (aref items 0)) :null))
        (should (stringp (alist-get 'producer (aref items 1)))))
      (with-temp-buffer
        (gptel-runner-artifacts--remember run first)
        (should-error (gptel-runner-canvas--step-target) :type 'user-error)))))

(ert-deftest gptel-runner-graph-rejects-symlink-to-sibling-publication ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-graph-test--repeat))
           (id (concat "local:" (gptel-runner-run-id run)))
           (items (gptel-runner-artifacts run))
           (first (gptel-runner-artifact-file run (car items)))
           (second (gptel-runner-artifact-file run (cadr items)))
           (read (cdr (assoc "runner.readArtifact" (gptel-runner-canvas--step-actions id))))
           (args (list (cons 'id id)
                       (cons 'artifact (gptel-runner-canvas--artifact-id (car items))))))
      (should (equal "Version 1" (alist-get 'text (funcall read nil args))))
      (make-symbolic-link second first t)
      (should-error (funcall read nil args) :type 'user-error))))

(ert-deftest gptel-runner-graph-recovery-retains-unpublished-producer-epoch ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-graph-test--repeat))
           (call (car (gptel-runner-run-calls run)))
           (id (gptel-runner-call-id call))
           (item (car (gptel-runner-artifacts run)))
           (record (gptel-runner-store--producer-record call 0))
           (other (list :id id :epoch 2 :node 'write)))
      ;; The checkpoint was committed before the worker wrote its manifest.
      (setf (plist-get item :epoch) 1
            (gptel-runner-run-calls run)
            (list (gptel-runner-store--restore-producer run record item)))
      (let* ((rows (gptel-runner-jobs--retain-producers run (list other)))
             (restored (car rows)))
        (should (length= rows 2))
        (should (eq other (cadr rows)))
        (should (= (plist-get restored :epoch) (plist-get restored :iteration) 1))
        (should (equal id (plist-get restored :id)))
        (should (eq (plist-get restored :state) 'succeeded))
        (should (equal rows (gptel-runner-jobs--retain-producers run rows)))))))

(provide 'gptel-runner-graph-test)
;;; gptel-runner-graph-test.el ends here
