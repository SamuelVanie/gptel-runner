;;; gptel-runner-canvas-test.el --- Browser dashboard tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the shared action surface without starting a browser or model.

;;; Code:

(require 'ert)
(require 'gptel-runner-canvas)

(defmacro gptel-runner-canvas-test--isolated (&rest body)
  "Run BODY with a private registry, output storage and job history."
  (declare (indent 0) (debug t))
  `(let* ((gptel-runner--runs (make-hash-table :test #'equal))
          (gptel-runner--workflows (make-hash-table :test #'eq))
          (gptel-runner-canvas-workflows nil)
          (gptel-runner-canvas--directories nil)
          (gptel-runner-canvas--app nil)
          (gptel-runner-job-directory (make-temp-file "runner-canvas-" t))
          (gptel-runner-snapshot-directory gptel-runner-job-directory)
          (gptel-runner-output-directory gptel-runner-job-directory)
          (default-directory (file-name-as-directory gptel-runner-job-directory)))
     (unwind-protect (progn ,@body)
       (delete-directory gptel-runner-job-directory t))))

(defun gptel-runner-canvas-test--invoke (name &optional args)
  "Call action NAME on ARGS and ensure its result survives the JSON wire."
  (let* ((fn (cdr (assoc name (gptel-runner-canvas-actions))))
         (result (funcall fn nil args)))
    (json-parse-string (json-serialize result) :object-type 'alist)))

(defun gptel-runner-canvas-test--register ()
  "Register a small local workflow with an unselected arm."
  (puthash
   'tickets
   (gptel-runner-workflow-create
    :name 'tickets :options '(:auto-approve-tools t :allow-unconfirmed-tools t)
    :root (gptel-runner-branch
           :id 'choose :predicate (lambda (_run) t)
           :then (gptel-runner-elisp-step
                  :id 'work :function (lambda (run _node)
                                         (gptel-runner-get run 'ticket "empty")))
           :else (gptel-runner-elisp-step :id "work" :function #'ignore)))
   gptel-runner--workflows))

(ert-deftest gptel-runner-canvas-switches-runs-and-preserves-branch-topology ()
  (gptel-runner-canvas-test--isolated
    (gptel-runner-canvas-test--register)
    (dolist (name '("a" "b"))
      (gptel-runner-start 'tickets :goal name
                          :inputs (list (cons 'ticket (concat "result-" name)))))
    (let* ((snapshot (gptel-runner-canvas-test--invoke "runner.snapshot"))
           (runs (alist-get 'runs snapshot)))
      (should (= (length runs) 2))
      (should-not (string-match-p "result-" (json-serialize snapshot)))
      (seq-doseq (row runs)
        (let* ((args (list (assq 'id row)))
               (detail (gptel-runner-canvas-test--invoke "runner.detail" args))
               (root (alist-get 'root detail))
               (arms (alist-get 'children root))
               (first (aref arms 0)) (second (aref arms 1))
               (expected (concat "result-" (alist-get 'goal row))))
          (should (equal (alist-get 'kind root) "branch"))
          (should (equal (alist-get 'role first) "then"))
          (should (equal (alist-get 'role second) "else"))
          (should (equal (alist-get 'state first) "succeeded"))
          (should (equal (alist-get 'state second) "skipped"))
          (should-not (equal (alist-get 'id first) (alist-get 'id second)))
          (should-not (string-match-p "result-" (json-serialize detail)))
          (dolist (target (list args (cons (cons 'node (alist-get 'id first)) args)))
            (should (equal expected (alist-get 'result
                                                (gptel-runner-canvas-test--invoke
                                                 "runner.inspect" target)))))
          (should-error (gptel-runner-canvas-test--invoke
                         "runner.inspect" (cons '(node . "bogus") args))
                        :type 'user-error))))))

(ert-deftest gptel-runner-canvas-launch-requires-registration-validation-and-confirmation ()
  (gptel-runner-canvas-test--isolated
    (gptel-runner-canvas-test--register)
    (let ((args '((workflow . "tickets") (goal . "Fix issue") (inputs . ((ticket . "42")))))
          prompt)
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (question) (setq prompt question) nil)))
        (should-error (gptel-runner-canvas-test--invoke "runner.start" args) :type 'user-error)
        (setq gptel-runner-canvas-workflows '((tickets ticket) (missing)))
        (should (equal (alist-get 'workflows
                                  (gptel-runner-canvas-test--invoke "runner.workflows"))
                       [((name . "tickets") (inputs . ["ticket"]))]))
        (dolist (invalid '(((workflow . "missing") (goal . "Hello"))
                           ((workflow . "tickets") (goal . "   "))
                           ((workflow . "tickets") (goal . "A") (workspace . "/tmp"))
                           ((workflow . "tickets") (goal . "A") (inputs . ((ticket . 42))))
                           ((workflow . "tickets") (goal . "A") (inputs . ((unknown . "x"))))))
          (should-error (gptel-runner-canvas-test--invoke "runner.start" invalid)
                        :type 'user-error))
        (should-not prompt)
        (should-error (gptel-runner-canvas-test--invoke "runner.start" args) :type 'user-error)
        (should (string-match-p "42" prompt))
        (should-not (gptel-runner-list-runs)))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (let* ((reply (gptel-runner-canvas-test--invoke "runner.start" args))
               (run (gptel-runner-find-run (substring (alist-get 'id reply) 6))))
          (should (equal "42" (gptel-runner-get run 'ticket)))
          (should-not (gptel-runner-auto-approve-tools-p run))
          (should-not (plist-get (gptel-runner-run-options run) :allow-unconfirmed-tools)))
        (gptel-runner-canvas-test--invoke
         "runner.start" '((workflow . "tickets") (goal . "No inputs") (inputs . :null)))
        (should (= 2 (length (gptel-runner-list-runs))))))))

(ert-deftest gptel-runner-canvas-workspace-targets-stay-pinned-across-reopen ()
  (gptel-runner-canvas-test--isolated
    (gptel-runner-canvas-test--register)
    (setq gptel-runner-canvas-workflows '((tickets ticket)))
    (let ((a (expand-file-name "A/")) (b (expand-file-name "B/"))
          (args '((workflow . "tickets") (goal . "Test")))
          app prompts)
      (make-directory a)
      (make-directory b)
      (cl-letf (((symbol-value 'features) (cons 'gptel-canvas features))
                ((symbol-function 'gptel-canvas-available-p) (lambda () t))
                ((symbol-function 'gptel-canvas-get) (lambda (_) app))
                ((symbol-function 'gptel-canvas-create) (lambda (&rest opts) (setq app opts)))
                ((symbol-function 'gptel-canvas-open) #'identity)
                ((symbol-function 'yes-or-no-p) (lambda (text) (push text prompts) t)))
        (let ((default-directory a)) (gptel-runner-show-canvas))
        (let* ((actions (plist-get app :actions))
               (start (cdr (assoc "runner.start" actions)))
               (options (cdr (assoc "runner.workflows" actions)))
               (first (alist-get 'defaultTarget (funcall options app nil))))
          (gptel-runner-show-canvas b)
          (let* ((spec (funcall options app nil))
                 (second (alist-get 'defaultTarget spec))
                 (workflow (aref (alist-get 'workflows spec) 0)))
            (should-not (equal first second))
            (should (equal (mapcar (lambda (row) (alist-get 'workspace row))
                                   (alist-get 'targets workflow)) (list b a)))
            (should (eq (alist-get 'writes workflow) :false))
            (should-error (funcall start app (cons (cons 'target a) args)) :type 'user-error)
            ;; Connected generated apps cannot list or select dashboard directories.
            (should-not (alist-get 'defaultTarget (funcall options 'other nil)))
            (should-error (funcall start 'other (cons (cons 'target first) args)) :type 'user-error)
            (should-not prompts)
            (dolist (pair (list (cons first a) (cons second b)))
              (let* ((reply (funcall start app (cons (cons 'target (car pair)) args)))
                     (run (gptel-runner-find-run (substring (alist-get 'id reply) 6))))
                (should (equal (gptel-runner-run-workspace run) (file-truename (cdr pair))))
                (should (string-match-p (regexp-quote (cdr pair)) (car prompts)))))
            (setf (gptel-runner-workflow-options (gethash 'tickets gptel-runner--workflows))
                  (list :workspace a))
            (let* ((fixed (aref (alist-get 'workflows (funcall options app nil)) 0))
                   (reply (funcall start app (cons (cons 'target second) args)))
                   (run (gptel-runner-find-run (substring (alist-get 'id reply) 6))))
              (should (seq-every-p (lambda (row) (equal (alist-get 'workspace row) a))
                                   (alist-get 'targets fixed)))
              (should (equal (gptel-runner-run-workspace run) (file-truename a))))))))))

(ert-deftest gptel-runner-canvas-failed-launch-reports-a-closed-run-with-reason ()
  (gptel-runner-canvas-test--isolated
    (let ((job (gptel-runner-job-save
                (list :name "Failed start" :workflow 'saved :init-file (locate-library "gptel-runner"))))
          (gptel-runner-job-launch-function (lambda (_) (error "Worker launch failed"))))
      (should-error (gptel-runner-job-run job))
      (let* ((snapshot (gptel-runner-canvas-test--invoke "runner.snapshot"))
             (row (aref (alist-get 'runs snapshot) 0))
             (detail (gptel-runner-canvas-test--invoke "runner.detail" (list (assq 'id row)))))
        (should (equal (alist-get 'state row) "startup-error"))
        (should (eq (alist-get 'closed row) t))
        (should (numberp (alist-get 'finished row)))
        (should-not (assq 'error row))
        (should (equal (alist-get 'error detail) "Worker launch failed"))
        (should (equal (alist-get 'error
                                  (gptel-runner-canvas-test--invoke
                                   "runner.inspect" (list (assq 'id row))))
                       "Worker launch failed"))))))

(ert-deftest gptel-runner-canvas-feedback-opens-worker-controls-and-chat-opens-copy ()
  (gptel-runner-canvas-test--isolated
    (let ((record '(:format runner-invocation :version 1 :id "case" :state running
                    :phase open :epoch 2 :workflow x :created-at 1
                    :calls ((:id "c" :node inspect :kind agent :epoch 2
                             :state waiting-feedback :chat "chat1"))))
          (args '((id . "background:case"))) route)
      (gptel-runner-jobs--write (expand-file-name "runs/case/manifest.el") record)
      (cl-letf (((symbol-function 'gptel-runner-invocation-live-p) (lambda (_) t))
                ((symbol-function 'gptel-runner-background-transcript)
                 (lambda (_) (setq route 'copy)))
                ((symbol-function 'gptel-runner-background-open)
                 (lambda (target) (setq route target))))
        (let* ((detail (gptel-runner-canvas-test--invoke "runner.detail" args))
               (step (aref (alist-get 'children (alist-get 'root detail)) 0))
               (request (list (car args) (assq 'revision detail) (cons 'node (alist-get 'id step))))
               (target '(background-call "case" 2 "c")))
          (should (= (alist-get 'attention step) 1))
          (gptel-runner-canvas-test--invoke "runner.action" (cons '(action . "open") request))
          (should (equal route target))
          (gptel-runner-canvas-test--invoke "runner.action" (cons '(action . "chat") request))
          (should (eq route 'copy))
          (gptel-runner-background-visit target)
          (should (equal route target)))))))

(ert-deftest gptel-runner-canvas-receipt-is-scoped-to-visible-invocation ()
  (gptel-runner-canvas-test--isolated
    (let* ((record (list :format 'runner-invocation :version 1 :id "case" :state 'running
                         :directory (expand-file-name "runs/case/") :phase 'open :epoch 1))
           (manifest (gptel-runner-jobs--manifest-file record))
           (path (gptel-runner-jobs--receipt-file record "cmd"))
           (args '((id . "background:case") (receipt . "cmd"))))
      (gptel-runner-jobs--write manifest record)
      (cl-letf (((symbol-function 'gptel-runner-invocation-live-p) (lambda (_) t)))
        (dolist (status '(queued processing applied rejected indeterminate))
          (gptel-runner-jobs--write path (list :invocation "case" :id "cmd" :operation 'pause
                                               :status status :error "reason" :private "omit"))
          (should (equal (gptel-runner-canvas--receipt nil args)
                         `((operation . "pause") (status . ,(symbol-name status)) (error . "reason")))))
        (should-error (gptel-runner-canvas--receipt nil (cons '(receipt . "../case") args))
                      :type 'user-error)
        (gptel-runner-jobs--write path '(:invocation "other" :id "cmd" :status queued))
        (should-error (gptel-runner-canvas--receipt nil args) :type 'user-error)
        (gptel-runner-jobs--write manifest (append '(:forgotten-epoch 1) record))
        (should-error (gptel-runner-canvas--receipt nil args) :type 'user-error)))))

(ert-deftest gptel-runner-canvas-validates-control-before-and-after-prompt ()
  (gptel-runner-canvas-test--isolated
    (let* ((definition (gptel-runner-workflow-create
                        :name 'waiting
                        :root (gptel-runner-elisp-step
                               :id 'async :async t :function #'ignore)))
           (run (gptel-runner-start definition))
           (row (aref (alist-get 'runs (gptel-runner-canvas-test--invoke "runner.snapshot")) 0))
           (args (list (assq 'id row) (assq 'revision row)))
           (pause (cons '(action . "pause") args))
           (prompts 0))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_) (cl-incf prompts) (cl-incf (gptel-runner-run-generation run)) t)))
        (dolist (input (list (cons '(action . "approve") args)
                             (cons '(node . "node:async") pause)
                             (cons '(revision . "stale") pause)))
          (should-error (gptel-runner-canvas-test--invoke "runner.action" input)
                        :type 'user-error))
        (should (= prompts 0))
        (should-error (gptel-runner-canvas-test--invoke "runner.action" pause)
                      :type 'user-error)
        (should (= prompts 1))
        (should (eq (gptel-runner-run-state run) 'running)))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 'gptel-runner-save-run) #'ignore))
        (let* ((new (aref (alist-get 'runs (gptel-runner-canvas-test--invoke "runner.snapshot")) 0))
               (fresh (cons (assq 'revision new) pause)))
          (gptel-runner-canvas-test--invoke "runner.action" fresh)
          (should (eq (gptel-runner-run-state run) 'paused))
          (should-error (gptel-runner-canvas-test--invoke "runner.action" fresh)
                        :type 'user-error))))))

(ert-deftest gptel-runner-canvas-legacy-workers-use-exact-observed-epochs ()
  (gptel-runner-canvas-test--isolated
    (let* ((file (expand-file-name "runs/old/manifest.el"))
           (record '(:format runner-invocation :version 1 :id "old" :state running
                     :phase open :epoch 2 :workflow x :created-at 1
                     :calls ((:id "c" :node inspect :kind agent :epoch 1
                               :state waiting-feedback :result "one")
                             (:id "c" :node inspect :kind agent :epoch 2
                               :state waiting-feedback :result "two"))))
           (args '((id . "background:old"))))
      (gptel-runner-jobs--write file record)
      (cl-letf (((symbol-function 'gptel-runner-invocation-live-p) (lambda (_) t)))
        (let* ((detail (gptel-runner-canvas-test--invoke "runner.detail" args))
               (root (alist-get 'root detail))
               (calls (alist-get 'children root)))
          (should (equal (alist-get 'kind root) "observed"))
          (should (= 1 (alist-get 'attention detail)))
          (should (= 0 (alist-get 'attention (aref calls 0))))
          (should (= 1 (alist-get 'attention (aref calls 1))))
          (cl-loop for call across calls for value in '("one" "two") do
                   (let ((target (cons (cons 'node (alist-get 'id call)) args)))
                     (should (equal value (alist-get 'result
                                                     (gptel-runner-canvas-test--invoke
                                                      "runner.inspect" target))))))))
      (cl-letf (((symbol-function 'gptel-runner-invocation-live-p) #'ignore))
        (should (equal "interrupted" (alist-get 'state
                                                (gptel-runner-canvas-test--invoke
                                                 "runner.detail" args)))))
      (gptel-runner-jobs--write file (append '(:forgotten-epoch 2) record))
      (should-error (gptel-runner-canvas-test--invoke "runner.detail" args)
                    :type 'user-error)
      (should (equal [] (alist-get 'runs (gptel-runner-canvas-test--invoke "runner.snapshot"))))
      (should-not (gptel-runner-list-runs))
      (should-error (gptel-runner-canvas-test--invoke
                     "runner.detail" '((id . "background:../outside")))))))

(ert-deftest gptel-runner-canvas-artifacts-are-scoped-versioned-and-bounded ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-start (gptel-runner-canvas-test--register)))
           (args (list (cons 'id (concat "local:" (gptel-runner-run-id run))))))
      (gptel-runner-write-artifact run "Report" "first")
      (gptel-runner-write-artifact run "Report" (concat (make-string 32767 ?x) "☀"))
      (gptel-runner-write-artifact run "Image" "binary content" "image/png")
      (let* ((detail (gptel-runner-canvas-test--invoke "runner.detail" args))
             (items (alist-get 'artifacts detail))
             (listing (gptel-runner-canvas-test--invoke "runner.artifacts" args)))
        (should (equal (alist-get 'artifacts listing) items))
        (should (= 3 (length items)))
        (should-not (string-match-p "artifacts/" (json-serialize listing)))
        (cl-labels ((target (index) (cons (cons 'artifact (alist-get 'id (aref items index))) args))
                    (fetch (index) (gptel-runner-canvas-test--invoke "runner.readArtifact"
                                                                    (target index))))
          (should (equal "first" (alist-get 'text (fetch 0))))
          (should (eq t (alist-get 'truncated (fetch 1))))
          (should (<= (length (alist-get 'text (fetch 1))) 32768))
          (should (eq t (alist-get 'binary (fetch 2))))
          (should (equal "" (alist-get 'text (fetch 2))))
          (should-error (gptel-runner-canvas-test--invoke
                         "runner.readArtifact" (cons '(artifact . "../anything") args))
                        :type 'user-error)
          (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
            (should-error (gptel-runner-canvas-test--invoke
                           "runner.readArtifact" (cons '(open . t) (target 2)))
                          :type 'user-error)))))))

(ert-deftest gptel-runner-canvas-saved-jobs-use-current-revision-and-saved-arguments ()
  (gptel-runner-canvas-test--isolated
    (let* ((job (gptel-runner-job-save
                 (list :name "Saved" :workflow 'saved :init-file (locate-library "gptel-runner")
                       :arguments '(:goal "private input"))))
           (snapshot (gptel-runner-canvas-test--invoke "runner.snapshot"))
           (row (aref (alist-get 'jobs snapshot) 0))
           (args (list '(action . "run") (cons 'job (alist-get 'id row)) (assq 'revision row)))
           launched
           (gptel-runner-job-launch-function (lambda (record) (setq launched record))))
      (should-not (string-match-p "private input" (json-serialize snapshot)))
      (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
        (should-error (gptel-runner-canvas-test--invoke "runner.action" args) :type 'user-error))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (should-error (gptel-runner-canvas-test--invoke
                       "runner.action" (cons '(revision . 0) args)) :type 'user-error)
        (should-not launched)
        (let ((reply (gptel-runner-canvas-test--invoke "runner.action" args)))
          (should (equal (plist-get launched :job) job))
          (should (equal (alist-get 'id reply) (concat "background:" (plist-get launched :id)))))))))

(ert-deftest gptel-runner-canvas-worker-publishes-inspectable-topology ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-start (gptel-runner-canvas-test--register)))
           (gptel-runner-jobs--run run)
           (gptel-runner-jobs--exports (make-hash-table :test #'equal))
           (gptel-runner-jobs--interactions nil)
           (gptel-runner-jobs--pending-events nil)
           (gptel-runner-jobs--dirty t)
           (gptel-runner-jobs--invocation
            (list :format 'runner-invocation :version 1 :id "worker"
                  :root gptel-runner-job-directory
                  :directory (expand-file-name "runs/worker/")
                  :workflow 'tickets :phase 'closed :epoch 1 :created-at 1))
           (args '((id . "background:worker"))))
      (gptel-runner-jobs--publish)
      (should (equal (plist-get gptel-runner-jobs--invocation :workspace)
                     (gptel-runner-run-workspace run)))
      (let* ((detail (gptel-runner-canvas-test--invoke "runner.detail" args))
             (local (gptel-runner-canvas-test--invoke
                     "runner.detail" (list (cons 'id (concat "local:" (gptel-runner-run-id run)))))))
        (should (equal (alist-get 'root detail) (alist-get 'root local)))
        (should (equal (alist-get 'result (gptel-runner-canvas-test--invoke
                                           "runner.inspect" args))
                       "empty")))
      ;; The worker can change owners after confirmation, before the lock.
      (let ((stale (plist-put (copy-sequence gptel-runner-jobs--invocation) :epoch 0)))
        (should-error (gptel-runner-job-command stale 'retry nil t) :type 'user-error)))))

(ert-deftest gptel-runner-canvas-requires-host-and-trusted-dashboard-identity ()
  (let ((gptel-runner-canvas--app nil)
        (gptel-runner-canvas--directories nil)
        (registered (list 'foreign))
        available)
    (cl-letf (((symbol-value 'features) (cons 'gptel-canvas features))
              ((symbol-function 'gptel-canvas-available-p) (lambda () available))
              ((symbol-function 'gptel-canvas-get) (lambda (_) registered))
              ((symbol-function 'gptel-canvas-create)
               (lambda (&rest opts) (setq registered opts))))
      (should-error (gptel-runner-canvas-app) :type 'user-error)
      (setq available t)
      (should-not (gptel-runner-canvas-app-p registered))
      (should-error (gptel-runner-canvas-app) :type 'user-error)
      (setq registered nil)
      (let ((app (gptel-runner-canvas-app)))
        (should (eq app (gptel-runner-canvas-app)))
        (should (gptel-runner-canvas-app-p app))
        (should (equal "runner" (plist-get app :id)))
        (should (assoc "runner.snapshot" (plist-get app :actions)))
        (setq registered nil)
        (should-not (gptel-runner-canvas-app-p app))))))

(provide 'gptel-runner-canvas-test)
;;; gptel-runner-canvas-test.el ends here
