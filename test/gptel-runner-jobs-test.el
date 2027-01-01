;;; gptel-runner-jobs-test.el --- Background process integration tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Real batch Emacs processes, fake providers, and private temporary stores.

;;; Code:

(require 'ert)
(require 'package)
(require 'gptel-runner)
(require 'gptel-runner-launchd)

(defvar gptel-runner-jobs-test--processes nil)

(defun gptel-runner-jobs-test--launch (invocation)
  "Launch INVOCATION in a real child Emacs for testing."
  (let ((process
         (make-process
          :name (concat "runner-test-" (plist-get invocation :id))
          :buffer (generate-new-buffer " *runner worker test*")
          :connection-type 'pipe :noquery t
          :command (gptel-runner-job-worker-command invocation))))
    (push process gptel-runner-jobs-test--processes)
    process))

(defmacro gptel-runner-jobs-test--isolated (&rest body)
  "Run BODY with a private durable job store and child process cleanup."
  (declare (indent 0) (debug t))
  `(let ((gptel-runner-job-directory (make-temp-file "runner-jobs-test-" t))
         (gptel-runner-job-launch-function #'gptel-runner-jobs-test--launch)
         (gptel-runner-job-preload-features nil)
         (gptel-runner-jobs-test--processes nil))
     (unwind-protect
         (progn ,@body)
       (dolist (process gptel-runner-jobs-test--processes)
         (when (process-live-p process) (delete-process process))
         (when (buffer-live-p (process-buffer process))
           (kill-buffer (process-buffer process))))
       (delete-directory gptel-runner-job-directory t))))

(defun gptel-runner-jobs-test--job (&optional workflow name init arguments)
  "Create a job for WORKFLOW with optional NAME, INIT, and ARGUMENTS."
  (gptel-runner-job-save
   (list :name (or name "Test pipeline")
         :workflow (or workflow 'background-example)
         :init-file (or init (expand-file-name "examples/background-jobs.el"
                                               gptel-runner-jobs--package-directory))
         :arguments (append arguments
                            (list :workspace gptel-runner-job-directory
                                  :goal "Exercise isolated pipelines"
                                  :inputs '((subject . "parallel processes")))))))

(defun gptel-runner-jobs-test--wait (invocation predicate &optional timeout)
  "Wait until PREDICATE accepts INVOCATION, within TIMEOUT seconds."
  (let ((deadline (+ (float-time) (or timeout 10))) record)
    (while (and (progn
                  (setq record (gptel-runner-invocation-get (plist-get invocation :id)))
                  (not (funcall predicate record)))
                (< (float-time) deadline))
      (accept-process-output nil 0.03))
    (unless (funcall predicate record)
      (ert-fail
       (list :last-manifest record
             :worker-output
             (mapcar (lambda (process)
                       (with-current-buffer (process-buffer process) (buffer-string)))
                     gptel-runner-jobs-test--processes))))
    record))

(defun gptel-runner-jobs-test--finished (invocation)
  "Wait for INVOCATION's worker to finish committing its history."
  (let ((record (gptel-runner-jobs-test--wait
                 invocation (lambda (record) (eq (plist-get record :phase) 'closed)))))
    (when (plist-get record :error)
      (message "Test worker error: %s" (plist-get record :error)))
    record))

(defun gptel-runner-jobs-test--input (invocation)
  "Wait for INVOCATION to have a call waiting for feedback."
  (gptel-runner-jobs-test--wait
   invocation (lambda (record)
                (cl-some (lambda (call) (eq (plist-get call :state) 'waiting-feedback))
                         (plist-get record :calls)))))

(defun gptel-runner-jobs-test--command (invocation operation &optional args)
  "Send OPERATION with ARGS to INVOCATION and await its receipt."
  (let* ((receipt (gptel-runner-job-command invocation operation args))
         (deadline (+ (float-time) 8)))
    (while (and (memq (plist-get receipt :status) '(queued processing))
                (< (float-time) deadline))
      (accept-process-output nil 0.02)
      (setq receipt (gptel-runner-job-command-status invocation (plist-get receipt :id))))
    (should (eq (plist-get receipt :status) 'applied))
    receipt))

(ert-deftest gptel-runner-jobs-list-isolates-corrupt-definitions ()
  (gptel-runner-jobs-test--isolated
    (let ((last (gptel-runner-jobs-test--job nil "Z"))
          (first (gptel-runner-jobs-test--job nil "A")))
      (dolist (broken '(invalid
                        (:format runner-job :version 1 :id "bad" :name 42)
                        (:format runner-job :version 1 :id "other" :name "Wrong job")))
        (gptel-runner-jobs--write (gptel-runner-jobs--definition-file "bad") broken)
        (should (equal (gptel-runner-job-list) (list first last)))
        (should-error (gptel-runner-job-get "bad"))))))

(ert-deftest gptel-runner-jobs-history-skips-invalid-timestamps ()
  (gptel-runner-jobs-test--isolated
    (let ((cache (make-hash-table :test #'equal)))
      (dolist (entry '(("early" 1) ("bad" "yesterday") ("missing" nil) ("late" 2)))
        (gptel-runner-jobs--write
         (expand-file-name (concat "runs/" (car entry) "/manifest.el")
                           gptel-runner-job-directory)
         (list :format 'runner-invocation :version 1 :phase 'closed
               :id (car entry) :created-at (cadr entry))))
      (dolist (table (list nil cache cache))
        (should (equal (mapcar (lambda (item) (plist-get item :id))
                               (gptel-runner-invocation-list table))
                       '("late" "early"))))
      (should (= (hash-table-count cache) 2)))))

(ert-deftest gptel-runner-jobs-register-updates-one-definition ()
  (gptel-runner-jobs-test--isolated
    (let* ((system-type 'gnu/linux)
           (init (locate-library "gptel-runner"))
           (rule '(:interval 300))
           (job (gptel-runner-register-job
                 "checks" :workflow 'checks :init-file init
                 :arguments '(:goal "Check project" :max-calls 4)
                 :schedule rule)))
      (should (equal (plist-get job :name) "checks"))
      (should (equal (plist-get job :id) "checks"))
      (should-not (plist-get job :scheduler))
      (setq job (gptel-runner-register-job "checks" :name "Updated"
                                           :arguments '(:goal "Check tests")))
      (should (eq (plist-get job :workflow) 'checks))
      (should (equal (plist-get job :init-file) init))
      (should (equal (plist-get job :arguments) '(:goal "Check tests")))
      (should (equal (plist-get job :schedule) rule))
      (setq job (gptel-runner-register-job "checks" :schedule nil))
      (should (equal (plist-get job :name) "Updated"))
      (should-not (plist-get job :schedule))
      (should (equal (gptel-runner-job-list) (list job)))
      (should-not (gptel-runner-invocation-list)))))

(ert-deftest gptel-runner-jobs-register-rejects-invalid-properties ()
  (gptel-runner-jobs-test--isolated
    (let ((init (locate-library "gptel-runner")))
      (should-error (gptel-runner-register-job "checks" :workflow 'checks))
      (should-error (gptel-runner-register-job "checks" :init-file init))
      (should-error (gptel-runner-register-job "../checks" :workflow 'checks :init-file init))
      (should-not (gptel-runner-job-list))
      (let ((job (gptel-runner-register-job "checks" :workflow 'checks :init-file init)))
        (dolist (properties `((:name) (:unknown t) (:scheduler nil)
                              (:id "other") (:name "One" :name "Two")
                              (:emacs ,gptel-runner-job-directory)
                              (:arguments (:workspace ""))
                              (:arguments (:inputs (:key "not an alist")))
                              (:arguments (:inputs ((gptel-runner-continuations . "bad"))))
                              (:arguments (:max-requests -1))
                              (:arguments (:max-calls 0.5))
                              (:arguments (:max-concurrency 0))
                              (:arguments (:completion typo))
                              (:arguments (:max-duration 1.0e+INF))
                              (:environment (("RUNNER" . "invalid\0value")))))
          (should-error (apply #'gptel-runner-register-job "checks" properties)))
        (should-error (gptel-runner-jobs--batch-bootstrap gptel-runner-job-directory))
        (should (equal (gptel-runner-job-list) (list job)))))))

(ert-deftest gptel-runner-jobs-schedule-and-unschedule-a-registered-job ()
  (gptel-runner-jobs-test--isolated
    (let* ((system-type 'darwin)
           (gptel-runner-launchd-directory (expand-file-name "agents" gptel-runner-job-directory))
           (alternate-root (expand-file-name "other-store" gptel-runner-job-directory))
           (gptel-runner-job-launch-function #'ignore)
           (job (gptel-runner-jobs-test--job))
           (id (plist-get job :id))
           (rule '(:calendar ((:weekday 1 :hour 9))))
           (file (gptel-runner-launchd--schedule-file job))
           invocation commands)
      (cl-letf (((symbol-function 'gptel-runner-launchd--invoke)
                 (lambda (&rest args) (push (car args) commands) '(:exit 0 :output ""))))
        ;; A pre-registration definition has no separate LaunchAgent identity.
        (cl-remf job :launchd-id)
        (gptel-runner-jobs--write (gptel-runner-jobs--definition-file id) job)
        (setq invocation (gptel-runner-job-run job))
        (gptel-runner-register-job id :name "Renamed" :schedule '(:interval 300))
        (should (equal (file-name-nondirectory file)
                       (format "org.gnu.emacs.gptel-runner.schedule.%s.plist" id)))
        (should-not commands)
        (let* ((gptel-runner-job-directory alternate-root)
               (installed (gptel-runner-job-schedule job)))
          (should (equal (plist-get installed :name) "Renamed"))
          (should (equal (plist-get installed :schedule) '(:interval 300)))
          (should (eq (plist-get (plist-get installed :scheduler) :state) 'installed))
          (should-not (gptel-runner-job-list)))
        (should (member "bootstrap" commands))
        (should (file-exists-p file))
        (let ((installed (gptel-runner-job-schedule id rule)))
          (should (equal (plist-get installed :schedule) rule))
          (setq commands nil)
          (dolist (invalid '((:calendar ((:hour 24))) (:calendar (nil))
                             (:calendar ((:hour 9 :hour 10)))))
            (should-error (gptel-runner-job-schedule id invalid)))
          (let ((system-type 'berkeley-unix))
            (should-error (gptel-runner-job-schedule id '(:interval 15)) :type 'user-error)
            (should-error (gptel-runner-job-unschedule id) :type 'user-error))
          (should-not commands)
          (should (equal installed (gptel-runner-job-get id)))
          (with-temp-buffer
            (insert-file-contents file)
            (should (search-forward "<key>StartCalendarInterval</key>" nil t))))
        (let* ((gptel-runner-job-directory alternate-root)
               (removed (gptel-runner-job-unschedule job)))
          (should-not (plist-get removed :enabled))
          (should (equal (plist-get removed :schedule) rule))
          (should-not (gptel-runner-job-list)))
        (should (member "bootout" commands))
        (should-not (file-exists-p file))
        (should (equal (plist-get (gptel-runner-job-get id) :schedule) rule))
        (should (equal (gptel-runner-invocation-list) (list invocation)))))))

(ert-deftest gptel-runner-jobs-missing-init-preserves-live-launch-agent ()
  (gptel-runner-jobs-test--isolated
    (let* ((system-type 'darwin)
           (gptel-runner-launchd-directory (expand-file-name "agents" gptel-runner-job-directory))
           (init (make-temp-file (expand-file-name "init-" gptel-runner-job-directory)))
           (job (gptel-runner-register-job "checks" :workflow 'checks :init-file init
                                           :schedule '(:interval 60)))
           (file (gptel-runner-launchd--schedule-file job))
           commands)
      (cl-letf (((symbol-function 'gptel-runner-launchd--invoke)
                 (lambda (&rest args) (push args commands) '(:exit 0 :output ""))))
        (setq job (gptel-runner-job-schedule job)
              commands nil)
        (delete-file init)
        (should-error (gptel-runner-job-schedule job '(:interval 30)))
        (should-not commands)
        (should (equal job (gptel-runner-job-get "checks")))
        (with-temp-buffer
          (insert-file-contents file)
          (should (search-forward "<integer>60</integer>" nil t)))
        (gptel-runner-job-unschedule job)
        (should-not (file-exists-p file))))))

(ert-deftest gptel-runner-jobs-delete-without-an-installed-trigger ()
  (gptel-runner-jobs-test--isolated
    (let* ((system-type 'darwin)
           (gptel-runner-launchd-directory (expand-file-name "agents" gptel-runner-job-directory))
           (init (make-temp-file (expand-file-name "init-" gptel-runner-job-directory)))
           (manual (gptel-runner-register-job "manual" :workflow 'example :init-file init))
           (removed (gptel-runner-register-job "removed" :workflow 'example :init-file init
                                               :schedule '(:interval 60))))
      (gptel-runner-job-save (plist-put removed :scheduler '(:state removed)))
      (delete-file init)
      (cl-letf (((symbol-function 'gptel-runner-launchd--invoke)
                 (lambda (&rest _) (ert-fail "Unnecessary launchctl operation"))))
        (gptel-runner-job-delete (plist-get manual :id))
        (gptel-runner-job-delete "removed")
        (should-not (gptel-runner-job-list))))))

(ert-deftest gptel-runner-jobs-delete-retries-schedule-cleanup-and-preserves-workers ()
  (gptel-runner-jobs-test--isolated
    (let* ((system-type 'darwin)
           (gptel-runner-launchd-directory gptel-runner-job-directory)
           (gptel-runner-job-launch-function #'ignore))
      (dolist (evidence '(plist scheduler))
        (let* ((init (make-temp-file (expand-file-name "init-" gptel-runner-job-directory)))
               (job (gptel-runner-jobs-test--job nil nil init))
               (id (plist-get job :id))
               (file (gptel-runner-launchd--schedule-file job))
               (target (gptel-runner-launchd--target (gptel-runner-launchd--schedule-label job)))
               (bootout-status 5)
               invocation commands)
          ;; Older definitions use the job ID as the schedule's identity.
          (cl-remf job :launchd-id)
          (if (eq evidence 'plist)
              (write-region "plist" nil file nil 'silent)
            (setq job (plist-put job :scheduler '(:state installed))))
          (gptel-runner-jobs--write (gptel-runner-jobs--definition-file id) job)
          (setq invocation (gptel-runner-job-run id))
          (delete-file init)
          (cl-letf (((symbol-function 'gptel-runner-launchd--invoke)
                     (lambda (operation service)
                       (push (list operation service) commands)
                       (list :exit (if (equal operation "bootout") bootout-status 0)
                             :output ""))))
            (should-error (gptel-runner-job-delete id))
            (should (equal job (gptel-runner-job-get id)))
            (should (eq (file-exists-p file) (eq evidence 'plist)))
            (setq bootout-status 0 commands nil)
            (gptel-runner-job-delete id)
            (should (equal (nreverse commands) (list (list "print" target)
                                                      (list "bootout" target))))
            (should-not (file-exists-p file))
            (should-not (file-exists-p (gptel-runner-jobs--definition-file id)))
            (should (equal invocation (gptel-runner-invocation-get
                                       (plist-get invocation :id))))))))))

(ert-deftest gptel-runner-jobs-same-id-in-separate-stores-has-independent-triggers ()
  (gptel-runner-jobs-test--isolated
    (let* ((system-type 'darwin)
           (root gptel-runner-job-directory)
           (gptel-runner-launchd-directory (expand-file-name "agents" root))
           (init (locate-library "gptel-runner"))
           files enabled disabled)
      (cl-letf (((symbol-function 'gptel-runner-launchd--invoke)
                 (lambda (operation target &rest _)
                   (pcase operation
                     ("enable" (push target enabled))
                     ("disable" (push target disabled)))
                   '(:exit 0 :output ""))))
        (dolist (store '("first" "second"))
          (let ((gptel-runner-job-directory (expand-file-name store root)))
            (gptel-runner-register-job "checks" :workflow 'checks :init-file init)
            (push (gptel-runner-launchd--schedule-file
                   (gptel-runner-job-schedule "checks" '(:interval 60)))
                  files)))
        (should-not (equal (car files) (cadr files)))
        (should (= (length (delete-dups (copy-sequence enabled))) 2))
        (should (cl-every #'file-exists-p files))
        (let ((gptel-runner-job-directory (expand-file-name "second" root)))
          (gptel-runner-job-unschedule "checks"))
        (should (equal disabled (list (car enabled))))
        (should-not (file-exists-p (car files)))
        (should (file-exists-p (cadr files)))))))

(ert-deftest gptel-runner-jobs-independent-processes-retain-results ()
  (gptel-runner-jobs-test--isolated
   (let* ((local-count (hash-table-count gptel-runner--runs))
          (first (gptel-runner-job-run (gptel-runner-jobs-test--job nil "First")))
          (second (gptel-runner-job-run (gptel-runner-jobs-test--job nil "Second"))))
     (setq first (gptel-runner-jobs-test--finished first)
           second (gptel-runner-jobs-test--finished second))
     (should (eq (plist-get first :state) 'succeeded))
     (should (eq (plist-get second :state) 'succeeded))
     (should-not (equal (plist-get first :id) (plist-get second :id)))
     (should-not (equal (plist-get (plist-get first :worker) :pid)
                        (plist-get (plist-get second :worker) :pid)))
     ;; Loading history must not register executable runs in this Emacs.
     (should (= local-count (hash-table-count gptel-runner--runs)))
     (should (= 2 (length (gptel-runner-invocation-list))))
     (dolist (record (list first second))
       (let* ((calls (plist-get record :calls))
              (a (car calls)) (b (cadr calls))
              (outputs (gptel-runner-invocation-outputs record))
              (artifact (car (plist-get record :artifacts))))
         (should (= 3 (length calls)))
         (should (< (max (plist-get a :started-at) (plist-get b :started-at))
                    (min (plist-get a :finished-at) (plist-get b :finished-at))))
         (should (string-match-p "parallel processes" (alist-get 'report outputs)))
         (should (plist-get (gptel-runner-invocation-call record a) :result))
         (should (file-exists-p (expand-file-name (plist-get artifact :file)
                                                  (plist-get record :directory)))))))))

(ert-deftest gptel-runner-jobs-forget-preserves-history-and-reveals-new-generation ()
  (gptel-runner-jobs-test--isolated
   (let* ((job (gptel-runner-jobs-test--job))
          (run (gptel-runner-jobs-test--finished (gptel-runner-job-run job)))
          (id (plist-get run :id))
          (checkpoint (expand-file-name "checkpoint.el" (plist-get run :directory)))
          (outputs (gptel-runner-invocation-outputs run)))
     (gptel-runner-invocation-forget id)
     (should (gptel-runner-invocation-forgotten-p (gptel-runner-invocation-get id)))
     (should (= (length (gptel-runner-invocation-list)) 1))
     (should (file-exists-p checkpoint))
     (should (equal outputs (gptel-runner-invocation-outputs run)))
     (should (equal job (gptel-runner-job-get (plist-get job :id))))
     (gptel-runner-jobs-test--command run 'continue '(:observation "Check again"))
     (setq run (gptel-runner-jobs-test--finished run))
     (should-not (gptel-runner-invocation-forgotten-p run))
     (gptel-runner-invocation-forget run t)
     (should-not (file-exists-p checkpoint))
     (should (gptel-runner-invocation-outputs run))
     (should (gptel-runner-invocation-call run (car (plist-get run :calls))))
     (dolist (artifact (gptel-runner-artifacts run))
       (should (file-exists-p (gptel-runner-artifact-file run artifact)))))))

(ert-deftest gptel-runner-jobs-rerun-dashboard-launches-separate-invocation ()
  (gptel-runner-jobs-test--isolated
   (let* ((job (gptel-runner-jobs-test--job
                'artifact-pipeline "Separate report"
                (expand-file-name "examples/artifact-pipeline.el" gptel-runner-jobs--package-directory)))
          (first (gptel-runner-jobs-test--finished (gptel-runner-job-run job)))
          (id (plist-get first :id))
          (gptel-runner-background--target (list 'background-run id)))
     (gptel-runner-jobs-test--command first 'continue
                                      '(:observation "New goal" :context ("A" "B")))
     (setq first (gptel-runner-jobs-test--finished first))
     (let ((calls (plist-get first :calls)) (items (gptel-runner-artifacts first)))
       (should (length= calls 6))
       (should (equal (mapcar (lambda (item) (plist-get item :epoch)) items) '(1 2)))
       (dolist (item items)
         (let ((id (plist-get item :call-id)))
           (should (= 1 (cl-count id calls :key (lambda (call) (plist-get call :id)) :test #'equal)))
           (should (gptel-runner-artifacts--target first item)))))
     (let* ((new (gptel-runner-background-command 'rerun))
            (second (gptel-runner-jobs-test--finished new)))
       (should-not (equal id (plist-get second :id)))
       (should (eq (plist-get second :state) 'succeeded))
       (should (= 1 (plist-get second :epoch)))
       (should (equal "New goal" (plist-get second :goal)))
       (should (equal '("A" "B") (plist-get second :context)))
       (should (equal first (gptel-runner-invocation-get id)))
       (should (equal job (gptel-runner-job-get (plist-get job :id))))
       (should (= 2 (length (gptel-runner-invocation-list))))
       (should (= 1 (length (gptel-runner-artifacts second))))))))

(ert-deftest gptel-runner-jobs-rerun-finished-invocation ()
  (gptel-runner-jobs-test--isolated
   (let* ((job (gptel-runner-jobs-test--job 'artifact-pipeline "Rerun report"
                (expand-file-name "examples/artifact-pipeline.el" gptel-runner-jobs--package-directory)))
          (first (gptel-runner-jobs-test--finished (gptel-runner-job-run job))))
     (should (eq (plist-get first :state) 'succeeded))
     (gptel-runner-jobs-test--command first 'rerun)
     (let ((second (gptel-runner-jobs-test--finished first)))
       (should (equal (plist-get first :id) (plist-get second :id)))
       (should (eq (plist-get second :state) 'succeeded))
       (should (= (plist-get second :epoch) (1+ (plist-get first :epoch))))
       (should (= (length (gptel-runner-artifacts second)) 2))
       (should (equal (gptel-runner-get first 'report-text)
                      (gptel-runner-get second 'report-text)))))))

(ert-deftest gptel-runner-jobs-rerun-missing-init-rejects-receipt ()
  (gptel-runner-jobs-test--isolated
   (let ((init (expand-file-name "worker-init.el" gptel-runner-job-directory)))
     (copy-file (expand-file-name "examples/artifact-pipeline.el"
                                  gptel-runner-jobs--package-directory)
                init)
     (let* ((job (gptel-runner-jobs-test--job 'artifact-pipeline nil init))
            (first (gptel-runner-jobs-test--finished (gptel-runner-job-run job))))
       (should (eq (plist-get first :state) 'succeeded))
       (delete-file init)
       (let* ((queued (gptel-runner-job-command first 'rerun))
              (second (gptel-runner-jobs-test--finished first))
              (receipt (gptel-runner-job-command-status second (plist-get queued :id))))
         (should (= (plist-get second :epoch) 2))
         (should (eq (plist-get second :state) 'startup-error))
         (should (eq (plist-get second :worker-state) 'exited))
         (should (= (plist-get receipt :epoch) 2))
         (should (eq (plist-get receipt :status) 'rejected))
         (should (string-match-p (regexp-quote init) (plist-get receipt :error)))
         (should (numberp (plist-get receipt :finished-at))))))))

(ert-deftest gptel-runner-jobs-failed-launch-settles-only-its-pending-receipts ()
  (gptel-runner-jobs-test--isolated
   (let* ((job (gptel-runner-jobs-test--job))
          (first (gptel-runner-jobs-test--finished (gptel-runner-job-run job)))
          fixtures
          (gptel-runner-job-launch-function
           (lambda (invocation)
             (dolist (entry '(("in-progress" 2 processing)
                              ("applied" 2 applied)
                              ("old-processing" 1 processing)
                              ("old-queued" 1 queued)
                              ("future-processing" 3 processing)))
               (pcase-let* ((`(,id ,epoch ,status) entry)
                            (receipt (list :id id :epoch epoch :status status
                                           :invocation (plist-get invocation :id)
                                           :operation 'pause)))
                 (gptel-runner-jobs--write
                  (gptel-runner-jobs--receipt-file invocation id) receipt)
                 (push receipt fixtures)))
             (error "Launcher refused restart"))))
     (should-error (gptel-runner-job-command first 'rerun))
     (let* ((receipts (gptel-runner-invocation-commands first))
            (rerun (cl-find 'rerun receipts :key (lambda (r) (plist-get r :operation))))
            (processing (gptel-runner-job-command-status first "in-progress")))
       (should (eq (plist-get rerun :status) 'rejected))
       (should (eq (plist-get processing :status) 'indeterminate))
       (dolist (receipt (list rerun processing))
         (should (string-match-p "Launcher refused restart" (plist-get receipt :error)))
         (should (numberp (plist-get receipt :finished-at))))
       (dolist (original fixtures)
         (unless (equal (plist-get original :id) "in-progress")
           (should (equal original
                          (gptel-runner-job-command-status first (plist-get original :id))))))))))

(ert-deftest gptel-runner-jobs-forget-rechecks-state-and-generation-under-lock ()
  (let ((old '(:id "invocation-1" :epoch 1 :phase closed :root "/tmp/"))
        locked)
    (dolist (fresh '((:id "invocation-1" :epoch 2 :phase closed)
                     (:id "invocation-1" :epoch 1 :phase starting)
                     (:id "invocation-1" :epoch 1 :phase open :state paused)))
      (cl-letf (((symbol-function 'gptel-runner-jobs--with-control-lock)
                 (lambda (_run function)
                   (setq locked t)
                   (unwind-protect (funcall function) (setq locked nil))))
                ((symbol-function 'gptel-runner-invocation-get)
                 (lambda (_id) (should locked) fresh))
                ((symbol-function 'delete-file)
                 (lambda (&rest _) (ert-fail "Deleted an active checkpoint")))
                ((symbol-function 'gptel-runner-jobs--write)
                 (lambda (&rest _) (ert-fail "Replaced an active manifest"))))
        (should-error (gptel-runner-invocation-forget old t) :type 'user-error)))))

(ert-deftest gptel-runner-jobs-forget-requires-a-confirmed-stop ()
  (dolist (owner-state '(live dead unknown))
    (cl-letf (((symbol-function 'gptel-runner-jobs--lock-owner-state)
               (lambda (_owner) owner-state)))
      (dolist (phase '(starting open closing closed))
        (should (eq (and (gptel-runner-invocation-forgettable-p
                          (list :phase phase)) t)
                    (and (or (eq phase 'closed)
                             (and (memq phase '(open closing))
                                  (eq owner-state 'dead))) t)))))))

(defun gptel-runner-jobs-test--synchronous-job ()
  "Create a job whose first step leaves a visible effect immediately."
  (let ((init (expand-file-name "synchronous.el" gptel-runner-job-directory)))
    (with-temp-file init
      (prin1 '(gptel-runner-defworkflow synchronous ()
                (gptel-runner-elisp-step
                 :id 'work :function
                 (lambda (_run _node)
                   (write-region "ran" nil "effect" t 'silent))))
             (current-buffer)))
    (gptel-runner-jobs-test--job 'synchronous nil init)))

(ert-deftest gptel-runner-jobs-startup-cancel-precedes-synchronous-work ()
  (dolist (scenario '(((cancel pause resume cancel) (applied rejected rejected rejected))
                      ((pause resume cancel) (applied applied applied))))
    (gptel-runner-jobs-test--isolated
      (let* ((gptel-runner-job-launch-function #'ignore)
             (run (gptel-runner-job-run (gptel-runner-jobs-test--synchronous-job))))
        (dolist (operation (car scenario))
          (gptel-runner-job-command run operation))
        (gptel-runner-jobs-test--launch run)
        (setq run (gptel-runner-jobs-test--finished run))
        (should (eq (plist-get run :state) 'cancelled))
        (should-not (plist-get run :calls))
        (should-not (file-exists-p (expand-file-name "effect" gptel-runner-job-directory)))
        (should (equal (mapcar (lambda (r) (plist-get r :status))
                               (reverse (gptel-runner-invocation-commands run)))
                       (cadr scenario)))))))

(ert-deftest gptel-runner-jobs-startup-ignores-init-workflows ()
  (dolist (cancel '(t nil))
    (gptel-runner-jobs-test--isolated
      (let ((gptel-runner-job-launch-function #'ignore)
            (init (expand-file-name "init.el" gptel-runner-job-directory))
            (effect (expand-file-name "effect" gptel-runner-job-directory)))
        (with-temp-file init
          (prin1 '(progn
                    (gptel-runner-start
                     (gptel-runner-elisp-step :id 'helper :function #'ignore))
                    (gptel-runner-defworkflow target ()
                      (gptel-runner-elisp-step
                       :id 'work :async t :function
                       (lambda (_run _node resolve _reject)
                         (write-region "ran" nil "effect" t 'silent)
                         (run-at-time 0.05 nil resolve 'ok)
                         nil))))
                 (current-buffer)))
        (let ((run (gptel-runner-job-run (gptel-runner-jobs-test--job 'target nil init))))
          (when cancel (gptel-runner-job-command run 'cancel))
          (gptel-runner-jobs-test--launch run)
          (setq run (gptel-runner-jobs-test--finished run))
          (if cancel
              (progn
                (should (eq (plist-get run :state) 'cancelled))
                (should (eq (plist-get (car (gptel-runner-invocation-commands run))
                                       :status) 'applied))
                (should-not (file-exists-p effect)))
            (should (eq (plist-get run :state) 'succeeded))
            (should (= (length (plist-get run :calls)) 1))
            (should (equal (with-temp-buffer (insert-file-contents effect) (buffer-string))
                           "ran")))
          (with-temp-buffer
            (insert-file-contents (expand-file-name "events.el" (plist-get run :directory)))
            (while (progn (skip-chars-forward " \t\r\n") (not (eobp)))
              (should (equal (plist-get (read (current-buffer)) :run)
                             (plist-get run :run-id))))))))))

(ert-deftest gptel-runner-jobs-startup-cancel-runs-only-opted-in-cleanup ()
  (gptel-runner-jobs-test--isolated
    (let* ((gptel-runner-job-launch-function #'ignore)
           (init (expand-file-name "cleanup.el" gptel-runner-job-directory)))
      (with-temp-file init
        (prin1 '(gptel-runner-defworkflow cleanup ()
                  (gptel-runner-finalize
                   :id 'root :on-cancel 'finalize :max-duration 10
                   :body (gptel-runner-elisp-step :id 'work :function #'ignore)
                   :finally (gptel-runner-elisp-step :id 'cleanup :function #'ignore)))
               (current-buffer)))
      (let ((run (gptel-runner-job-run (gptel-runner-jobs-test--job 'cleanup nil init))))
        (gptel-runner-job-command run 'cancel)
        (gptel-runner-jobs-test--launch run)
        (setq run (gptel-runner-jobs-test--finished run))
        (should (eq (plist-get run :state) 'cancelled))
        (should (equal (mapcar (lambda (c) (plist-get c :node)) (plist-get run :calls))
                       '(cleanup)))))))

(ert-deftest gptel-runner-jobs-startup-pause-waits-for-resume ()
  (gptel-runner-jobs-test--isolated
    (let* ((gptel-runner-job-launch-function #'ignore)
           (run (gptel-runner-job-run (gptel-runner-jobs-test--synchronous-job)))
           (effect (expand-file-name "effect" gptel-runner-job-directory))
           (pause (gptel-runner-job-command run 'pause)))
      (gptel-runner-jobs-test--launch run)
      (setq run (gptel-runner-jobs-test--wait
                 run (lambda (r) (or (eq (plist-get r :phase) 'closed)
                                     (eq (plist-get r :state) 'paused)))))
      (should (eq (plist-get run :state) 'paused))
      (should-not (plist-get run :calls))
      (should-not (file-exists-p effect))
      (gptel-runner-jobs-test--command run 'resume)
      (should (eq (plist-get (gptel-runner-job-command-status run (plist-get pause :id))
                             :status) 'applied))
      (should (eq (plist-get (gptel-runner-jobs-test--finished run) :state) 'succeeded))
      (should (equal (with-temp-buffer (insert-file-contents effect) (buffer-string))
                     "ran")))))

(ert-deftest gptel-runner-jobs-startup-recovery-drains-controls-before-provider ()
  (gptel-runner-jobs-test--isolated
    (let* ((gptel-runner-job-launch-function #'ignore)
           (run (gptel-runner-job-run (gptel-runner-jobs-test--job)))
           (pause (gptel-runner-job-command run 'pause)))
      (gptel-runner-jobs-test--launch run)
      (gptel-runner-jobs-test--wait
       run (lambda (r) (eq (plist-get (gptel-runner-job-command-status
                                       r (plist-get pause :id)) :status) 'applied)))
      (delete-process (car gptel-runner-jobs-test--processes))
      (accept-process-output nil 0.1)
      ;; Hold the recovery launch as well.  Resume must not race the later
      ;; cancel into starting even one fake provider request.
      (gptel-runner-job-command run 'resume)
      (gptel-runner-job-command run 'cancel)
      (setq run (gptel-runner-invocation-get (plist-get run :id)))
      (should (= (plist-get run :epoch) 2))
      (gptel-runner-jobs-test--launch run)
      (setq run (gptel-runner-jobs-test--finished run))
      (should (eq (plist-get run :state) 'cancelled))
      (should-not (plist-get run :calls))
      (should (equal (mapcar (lambda (r) (plist-get r :status))
                             (gptel-runner-invocation-commands run))
                     '(applied applied applied)))
      (let* ((file (expand-file-name "checkpoint.el" (plist-get run :directory)))
             (saved (plist-get (gptel-runner-store--read-file file) :run))
             (budget (plist-get saved :budget)))
        (should (zerop (plist-get budget :calls)))
        (should (zerop (plist-get budget :requests)))))))

(ert-deftest gptel-runner-jobs-auto-approval-applies-to-one-live-invocation ()
  (gptel-runner-jobs-test--isolated
    (should-error (gptel-runner-jobs-test--job nil nil nil '(:auto-approve-tools "yes")))
    (let* ((job (gptel-runner-jobs-test--job
                 'background-example-feedback nil nil '(:auto-approve-tools t)))
           (run (gptel-runner-jobs-test--input (gptel-runner-job-run job))))
      (should (plist-get run :auto-approve-tools))
      (should-error (gptel-runner-job-command
                     run 'auto-approve-tools '(:run-epoch 2 :generation 0 :enabled nil)))
      (dolist (enabled '(nil t))
        (gptel-runner-jobs-test--command
         run 'auto-approve-tools (list :run-epoch (plist-get run :epoch)
                                       :generation (plist-get run :generation)
                                       :enabled enabled))
        (setq run (gptel-runner-invocation-get (plist-get run :id)))
        (should (eq (plist-get run :auto-approve-tools) enabled))
        (should (plist-get (plist-get (gptel-runner-job-get (plist-get job :id)) :arguments)
                           :auto-approve-tools)))
      (gptel-runner-jobs-test--command run 'cancel)
      (gptel-runner-jobs-test--finished run)
      (should-error (gptel-runner-job-command
                     run 'auto-approve-tools '(:run-epoch 1 :generation 0 :enabled t))))))

(ert-deftest gptel-runner-jobs-auto-approval-rejects-invalid-and-stale-controls ()
  (let ((gptel-runner-jobs--run (gptel-runner-run-create :state 'running :generation 4))
        (gptel-runner-jobs--invocation '(:id "inv" :epoch 2))
        (gptel-runner-jobs--command-started nil))
    (dolist (args '((:run-epoch 2 :generation 4)
                    (:run-epoch 2 :generation 4 :enabled all)
                    (:run-epoch 2 :generation 4 :enabled t :call-id "c")
                    (:run-epoch 2 :enabled t) (:generation 4 :enabled t)
                    (:run-epoch 1 :generation 4 :enabled t)
                    (:run-epoch 2 :generation 3 :enabled t)))
      (should-error (gptel-runner-jobs--apply-command
                     (list :operation 'auto-approve-tools :arguments args
                           :invocation "inv" :epoch 2)))
      (should-not gptel-runner-jobs--command-started))
    (should-not (gptel-runner-auto-approve-tools-p gptel-runner-jobs--run))))

(ert-deftest gptel-runner-jobs-overlap-pause-feedback-and-restart ()
  (gptel-runner-jobs-test--isolated
   (let* ((job (gptel-runner-jobs-test--job 'background-example-feedback))
          (invocation (gptel-runner-job-run job)))
     (setq invocation (gptel-runner-jobs-test--input invocation))
     (should (eq (plist-get (gptel-runner-job-run job) :state) 'skipped))
     (gptel-runner-jobs-test--command invocation 'decision '(:text "Keep results" :reason "Test"))
     (gptel-runner-jobs-test--command invocation 'pause)
     (gptel-runner-jobs-test--wait invocation (lambda (r) (eq (plist-get r :state) 'paused)))
     (should (eq (plist-get (gptel-runner-job-run job) :state) 'skipped))
     (gptel-runner-jobs-test--command invocation 'resume '(:feedback "Revisit the report"))
     (setq invocation (gptel-runner-jobs-test--input invocation))
     (let ((call (car (last (plist-get invocation :calls)))))
       (gptel-runner-jobs-test--command
        invocation 'accept (list :call-id (plist-get call :id) :call-epoch 1 :result "Accepted report")))
     (setq invocation (gptel-runner-jobs-test--finished invocation))
     (should (eq (plist-get invocation :state) 'succeeded))
     (should (equal (alist-get 'report (gptel-runner-invocation-outputs invocation)) "Accepted report"))
     (let ((old-calls (length (plist-get invocation :calls))))
       (gptel-runner-jobs-test--command invocation 'continue
                                        '(:observation "Try a second approach" :reset-budget t))
       (setq invocation (gptel-runner-jobs-test--input invocation))
       (should (= 2 (plist-get invocation :epoch)))
       (should (> (length (plist-get invocation :calls)) old-calls))
       (should-error (gptel-runner-job-command invocation 'accept
                                               '(:call-id "call-2" :call-epoch 1 :result "Stale")))
       (gptel-runner-jobs-test--command invocation 'cancel)
       (should (eq (plist-get (gptel-runner-jobs-test--finished invocation) :state) 'cancelled))))))

(ert-deftest gptel-runner-jobs-crash-recovery-invalidates-commands ()
  (gptel-runner-jobs-test--isolated
   (let* ((invocation (gptel-runner-job-run (gptel-runner-jobs-test--job 'background-example-feedback))))
     (setq invocation (gptel-runner-jobs-test--input invocation))
     (let ((receipt-file (gptel-runner-jobs--receipt-file invocation "ambiguous")))
       (gptel-runner-jobs--write receipt-file '(:id "ambiguous" :status processing :epoch 1)))
     (gptel-runner-jobs--write
      (gptel-runner-jobs--receipt-file invocation "unsubmitted")
      '(:id "unsubmitted" :status queued :epoch 1))
     (delete-process (car gptel-runner-jobs-test--processes))
     (accept-process-output nil 0.1)
     (should (eq (plist-get (car (gptel-runner-invocation-list)) :state) 'interrupted))
     (gptel-runner-jobs-test--command invocation 'resume)
     (setq invocation (gptel-runner-jobs-test--input invocation))
     (should (= 2 (plist-get invocation :epoch)))
     (should (eq (plist-get (gptel-runner-job-command-status invocation "ambiguous") :status)
                 'indeterminate))
     (should (eq (plist-get (gptel-runner-job-command-status invocation "unsubmitted") :status)
                 'rejected))
     (gptel-runner-jobs-test--command invocation 'cancel)
     (gptel-runner-jobs-test--finished invocation))))

(ert-deftest gptel-runner-jobs-retry-after-terminal-worker-exit ()
  (gptel-runner-jobs-test--isolated
   (let* ((invocation (gptel-runner-job-run (gptel-runner-jobs-test--job 'background-example-feedback))))
     (setq invocation (gptel-runner-jobs-test--input invocation))
     (gptel-runner-jobs-test--command invocation 'cancel)
     (setq invocation (gptel-runner-jobs-test--finished invocation))
     (gptel-runner-jobs-test--command invocation 'retry '(:from-node summary :feedback "Try again"))
     (setq invocation (gptel-runner-jobs-test--input invocation))
     (should (= 2 (plist-get invocation :epoch)))
     (gptel-runner-jobs-test--command invocation 'cancel)
     (gptel-runner-jobs-test--finished invocation))))

(ert-deftest gptel-runner-jobs-durable-command-flush-failure-is-not-rejected ()
  (gptel-runner-jobs-test--isolated
   (let* ((invocation (gptel-runner-jobs--new-invocation (gptel-runner-jobs-test--job) 'test))
          (gptel-runner-jobs--invocation invocation)
          (id "storage-failure")
          (command (list :id id :invocation (plist-get invocation :id)
                         :epoch 1 :operation 'resume))
          applied)
     (gptel-runner-jobs--write
      (expand-file-name (concat "commands/" id ".el") (plist-get invocation :directory)) command)
     (cl-letf (((symbol-function 'gptel-runner-jobs--apply-command)
                (lambda (_command) (setq applied t)))
               ((symbol-function 'gptel-runner-jobs--flush)
                (lambda () (error "Disk is full"))))
       (should-error (gptel-runner-jobs--commands)))
     (should applied)
     (should (eq (plist-get (gptel-runner-job-command-status invocation id) :status) 'processing))
     (gptel-runner-jobs--abandoned-receipts)
     (should (eq (plist-get (gptel-runner-job-command-status invocation id) :status) 'indeterminate)))))

(ert-deftest gptel-runner-jobs-invalid-input-and-startup-failure ()
  (gptel-runner-jobs-test--isolated
   (should-error (gptel-runner-jobs-test--job nil nil nil '(:unknown t)))
   (let ((init (expand-file-name "broken-init.el" gptel-runner-job-directory)))
     (with-temp-file init (insert "(error \"Test initialization failure\")\n"))
     (let ((invocation (gptel-runner-job-run (gptel-runner-jobs-test--job nil nil init))))
       (setq invocation (gptel-runner-jobs-test--finished invocation))
       (should (eq (plist-get invocation :state) 'startup-error))
       (should (string-match-p "initialization failure" (plist-get invocation :error)))
       (should-not (file-exists-p (gptel-runner-jobs--job-lock (plist-get invocation :job-id))))))))

(ert-deftest gptel-runner-jobs-writers-serialize-across-processes ()
  (gptel-runner-jobs-test--isolated
   (let ((init (expand-file-name "writer-init.el" gptel-runner-job-directory)))
     (gptel-runner-jobs--write
      init
      '(progn
         (require 'gptel-runner)
         (gptel-runner-register-agent 'job-writer :workspace-mode 'write)
         (gptel-runner-defworkflow job-writer-workflow nil
				   (gptel-runner-agent-step :id 'write :agent 'job-writer :prompt "write" :save-as 'result))
         (setq gptel-runner-default-driver (gptel-runner-fake-driver-create))
         (gptel-runner-fake-queue gptel-runner-default-driver 'job-writer '(:delay 0.8 :value "written"))))
     (let* ((first (gptel-runner-job-run
                    (gptel-runner-jobs-test--job 'job-writer-workflow "Writer one" init '(:allow-writes t))))
            (second (gptel-runner-job-run
                     (gptel-runner-jobs-test--job 'job-writer-workflow "Writer two" init '(:allow-writes t))))
            (a (car (plist-get (gptel-runner-jobs-test--finished first) :calls)))
            (b (car (plist-get (gptel-runner-jobs-test--finished second) :calls))))
       (should (eq (plist-get a :state) 'succeeded))
       (should (eq (plist-get b :state) 'succeeded))
       (should (or (<= (plist-get a :finished-at) (plist-get b :started-at))
                   (<= (plist-get b :finished-at) (plist-get a :started-at))))))))

(ert-deftest gptel-runner-jobs-command-order-is-submission-order ()
  (gptel-runner-jobs-test--isolated
   (let* ((invocation (gptel-runner-jobs--new-invocation (gptel-runner-jobs-test--job) 'test))
          (gptel-runner-jobs--invocation invocation)
          (ids '("z-first" "a-second")) operations)
     (dolist (entry '(("z-first" 1 pause) ("a-second" 2 resume)))
       (gptel-runner-jobs--write
        (expand-file-name (concat "commands/" (car entry) ".el") (plist-get invocation :directory))
        (list :id (car entry) :sequence (cadr entry) :operation (caddr entry))))
     (cl-letf (((symbol-function 'gptel-runner-jobs--apply-command)
                (lambda (command) (push (plist-get command :operation) operations)))
               ((symbol-function 'gptel-runner-jobs--flush) #'ignore))
       (gptel-runner-jobs--commands))
     (should (equal (nreverse operations) '(pause resume)))
     (dolist (id ids)
       (should (eq (plist-get (gptel-runner-job-command-status invocation id) :status) 'applied))))))

(ert-deftest gptel-runner-jobs-live-submission-failure-and-retry ()
  (gptel-runner-jobs-test--isolated
    (let* ((invocation (gptel-runner-jobs-test--input
                        (gptel-runner-job-run
                         (gptel-runner-jobs-test--job 'background-example-feedback))))
           (write (symbol-function 'gptel-runner-jobs--write))
           (args '(:text "Keep the report"))
           failed acknowledged)
      (cl-letf (((symbol-function 'gptel-runner-jobs--write)
                 (lambda (file data)
                   (if (string-match-p "/commands/" file)
                       (signal 'file-error '("Injected inbox write failure"))
                     (funcall write file data)))))
        (should-error (gptel-runner-job-command invocation 'decision args) :type 'file-error))
      (setq failed (car (gptel-runner-invocation-commands invocation)))
      (should (eq (plist-get failed :status) 'rejected))
      (should (string-match-p "Injected inbox write failure" (plist-get failed :error)))
      (should (numberp (plist-get failed :finished-at)))
      ;; The worker can acknowledge the retry while its submitter still has
      ;; the control lock.  Simulate a write reporting failure after rename.
      (cl-letf (((symbol-function 'gptel-runner-jobs--write)
                 (lambda (file data)
                   (prog1 (funcall write file data)
                     (when (string-match-p "/commands/" file)
                       (let ((id (plist-get data :id)))
                         (gptel-runner-jobs-test--wait
                          invocation
                          (lambda (_)
                            (eq (plist-get (gptel-runner-job-command-status invocation id)
                                           :status)
                                'applied)))
                         (setq acknowledged t))
                       (signal 'file-error '("Injected post-publication failure")))))))
        (let ((retry (gptel-runner-jobs-test--command invocation 'decision args)))
          (should (> (plist-get retry :sequence) (plist-get failed :sequence)))))
      (should acknowledged)
      ;; A client can disappear between the receipt and inbox writes.
      (gptel-runner-jobs--write
       (gptel-runner-jobs--receipt-file invocation "abandoned")
       (list :id "abandoned" :epoch 1 :status 'queued :operation 'cancel))
      (let ((call (car (last (plist-get invocation :calls)))))
        (gptel-runner-jobs-test--command
         invocation 'accept (list :call-id (plist-get call :id) :call-epoch 1 :result "OK")))
      (should (eq (plist-get (gptel-runner-jobs-test--finished invocation) :state) 'succeeded))
      (should (equal failed (gptel-runner-job-command-status invocation (plist-get failed :id))))
      (let ((abandoned (gptel-runner-job-command-status invocation "abandoned")))
        (should (eq (plist-get abandoned :status) 'rejected))
        (should (numberp (plist-get abandoned :finished-at)))))))

(ert-deftest gptel-runner-jobs-published-restart-survives-write-error ()
  (gptel-runner-jobs-test--isolated
    (let* ((first (gptel-runner-jobs-test--finished
                   (gptel-runner-job-run (gptel-runner-jobs-test--job))))
           (write (symbol-function 'gptel-runner-jobs--write)))
      (cl-letf (((symbol-function 'gptel-runner-jobs--write)
                 (lambda (file data)
                   (prog1 (funcall write file data)
                     (when (string-match-p "/commands/" file)
                       (signal 'file-error '("Injected post-publication failure")))))))
        (let ((retry (gptel-runner-jobs-test--command first 'rerun)))
          (should (= (plist-get retry :epoch) 2))))
      (should (eq (plist-get (gptel-runner-jobs-test--finished first) :state) 'succeeded)))))

(ert-deftest gptel-runner-jobs-published-command-survives-control-unlock-error ()
  (gptel-runner-jobs-test--isolated
    (let* ((invocation (gptel-runner-jobs-test--input
                        (gptel-runner-job-run
                         (gptel-runner-jobs-test--job 'background-example-feedback))))
           (control (expand-file-name "control.lock" (plist-get invocation :directory)))
           (unlock (symbol-function 'gptel-runner-jobs--unlock)))
      (dolist (operation '(cancel rerun))
        (let (injected)
          (cl-letf (((symbol-function 'gptel-runner-jobs--unlock)
                     (lambda (directory token)
                       (if (or injected (not (equal control directory)))
                           (funcall unlock directory token)
                         ;; Fail after releasing for the live worker, and
                         ;; before releasing the reservation's control lock.
                         (setq injected t)
                         (when (eq operation 'cancel)
                           (funcall unlock directory token))
                         (signal 'file-error '("Injected control unlock error"))))))
            (gptel-runner-jobs-test--command invocation operation))
          (should injected))
        (when (eq operation 'cancel)
          (should (eq (plist-get (gptel-runner-jobs-test--finished invocation) :state)
                      'cancelled))))
      (should (= 2 (plist-get (gptel-runner-jobs-test--input invocation) :epoch)))
      (gptel-runner-jobs-test--command invocation 'cancel)
      (gptel-runner-jobs-test--finished invocation))))

(ert-deftest gptel-runner-jobs-restart-write-failure-releases-reservation ()
  (dolist (failure '(manifest receipt command))
    (gptel-runner-jobs-test--isolated
     (let* ((job (gptel-runner-jobs-test--job))
            (first (gptel-runner-jobs-test--finished (gptel-runner-job-run job)))
            (lock (gptel-runner-jobs--job-lock (plist-get first :job-id)))
            (write (symbol-function 'gptel-runner-jobs--write))
            injected)
       (cl-letf (((symbol-function 'gptel-runner-jobs--write)
                  (lambda (file data)
                    (if (and (eq (plist-get data :epoch) 2)
                             (pcase failure
                               ('manifest (and (string-suffix-p "/manifest.el" file)
                                               (eq (plist-get data :phase) 'starting)))
                               ('receipt (string-match-p "/receipts/" file))
                               ('command (string-match-p "/commands/" file))))
                        (progn (setq injected t) (error "Injected restart write failure"))
                      (funcall write file data)))))
         (should-error (gptel-runner-job-command first 'rerun)))
       (should injected)
       (should-not (file-exists-p lock))
       (let ((fresh (gptel-runner-invocation-get (plist-get first :id)))
             (receipts (gptel-runner-invocation-commands first)))
         (if (eq failure 'manifest)
             (progn
               (should (equal first fresh))
               (should-not receipts))
           (should (= (plist-get fresh :epoch) 2))
           (should (eq (plist-get fresh :state) 'startup-error))
           (should (eq (plist-get fresh :phase) 'closed))
           (if (eq failure 'receipt)
               (should-not receipts)
             (should (= (length receipts) 1))
             (should (eq (plist-get (car receipts) :status) 'rejected)))))))))

(ert-deftest gptel-runner-jobs-synchronous-input-fails-without-hanging ()
  (gptel-runner-jobs-test--isolated
   (let ((init (expand-file-name "prompt-init.el" gptel-runner-job-directory)))
     (gptel-runner-jobs--write
      init
      '(progn
         (require 'gptel-runner)
         (when (or (bound-and-true-p native-comp-enable-subr-trampolines)
                   (bound-and-true-p native-comp-jit-compilation))
           (error "Worker must not depend on native compilation"))
         (gptel-runner-register-agent 'job-prompt)
         (gptel-runner-defworkflow job-prompt-workflow nil
				   (gptel-runner-agent-step :id 'ask :agent 'job-prompt :prompt "ask"))
         (setq gptel-runner-default-driver (gptel-runner-fake-driver-create))
         (gptel-runner-fake-queue gptel-runner-default-driver 'job-prompt
                                  (lambda (_call) (read-string "Unsupported prompt: ")))))
     (let* ((invocation (gptel-runner-job-run
                         (gptel-runner-jobs-test--job 'job-prompt-workflow nil init)))
            (record (gptel-runner-jobs-test--finished invocation)))
       (should (eq (plist-get record :state) 'failed))
       (should (string-match-p
                "asynchronous input adapter"
                (format "%S" (gptel-runner-invocation-call record (car (plist-get record :calls))))))))))

(ert-deftest gptel-runner-jobs-extend-budgets-and-repeat-after-exit ()
  (gptel-runner-jobs-test--isolated
   (let ((init (expand-file-name "budgets-init.el" gptel-runner-job-directory)))
     (gptel-runner-jobs--write
      init
      '(progn
         (require 'gptel-runner)
         (gptel-runner-register-agent 'job-budget-agent)
         (gptel-runner-defworkflow job-budget-workflow (:max-calls 1)
				   (gptel-runner-sequence
				    :id 'sequence
				    (gptel-runner-agent-step :id 'first :agent 'job-budget-agent :prompt "first")
				    (gptel-runner-agent-step :id 'second :agent 'job-budget-agent :prompt "second")))
         (defun job-test-repeat-done (run)
           (>= (gptel-runner-iteration run 'cycle) 2))
         (gptel-runner-defworkflow job-repeat-workflow nil
				   (gptel-runner-repeat-until
				    :id 'cycle :max 1 :until #'job-test-repeat-done
				    :body (gptel-runner-agent-step :id 'step :agent 'job-budget-agent :prompt "repeat")))
         (setq gptel-runner-default-driver (gptel-runner-fake-driver-create))
         (dotimes (_ 8)
           (gptel-runner-fake-queue gptel-runner-default-driver 'job-budget-agent '(:value "done")))))
     (dolist (spec '((job-budget-workflow extend (:additional-calls 1))
                     (job-repeat-workflow extend-repeat (:node cycle :additional-iterations 1))))
       (let* ((invocation (gptel-runner-job-run
                           (gptel-runner-jobs-test--job (car spec) nil init))))
         (setq invocation (gptel-runner-jobs-test--finished invocation))
         (should (eq (plist-get invocation :state) 'failed))
         (gptel-runner-jobs-test--command invocation (cadr spec) (caddr spec))
         (setq invocation (gptel-runner-jobs-test--finished invocation))
         (should (= 2 (plist-get invocation :epoch)))
         (when (eq (car spec) 'job-repeat-workflow)
           (should (equal (mapcar (lambda (call) (plist-get call :iteration))
                                  (plist-get invocation :calls))
                          '(1 2))))
         (should (eq (plist-get invocation :state) 'succeeded)))))))

(ert-deftest gptel-runner-jobs-call-pause-accept-and-cancel ()
  (gptel-runner-jobs-test--isolated
   (let* ((invocation (gptel-runner-job-run (gptel-runner-jobs-test--job 'background-example-feedback))))
     (setq invocation
           (gptel-runner-jobs-test--wait
            invocation (lambda (record) (cl-some (lambda (call) (eq (plist-get call :state) 'running))
                                                 (plist-get record :calls)))))
     (cl-labels ((target (call)
                   (list :call-id (plist-get call :id) :call-epoch (plist-get call :epoch)
                         :generation (plist-get call :generation))))
       (gptel-runner-jobs-test--command invocation 'pause-call
                                        (target (car (plist-get invocation :calls))))
       ;; Pausing advances the call generation.  Accept the new turn.
       (setq invocation (gptel-runner-jobs-test--input invocation))
       (gptel-runner-jobs-test--command
        invocation 'accept
        (append (target (car (plist-get invocation :calls))) '(:result "Human analysis")))
       (setq invocation (gptel-runner-jobs-test--input invocation))
       (gptel-runner-jobs-test--command invocation 'cancel-call
                                        (target (car (last (plist-get invocation :calls))))))
     (should (eq (plist-get (gptel-runner-jobs-test--finished invocation) :state) 'cancelled)))))

(ert-deftest gptel-runner-jobs-owner-publication-error-can-recover ()
  (gptel-runner-jobs-test--isolated
   (let* ((directory (expand-file-name "test-lock" gptel-runner-job-directory))
          (owner (gptel-runner-jobs--owner "test-token" "test-invocation"))
          (write (symbol-function 'gptel-runner-jobs--write)))
     (cl-letf (((symbol-function 'gptel-runner-jobs--write)
                (lambda (file data)
                  (if (string-suffix-p "/owner.el" file) (signal 'file-error '("Disk full"))
                    (funcall write file data)))))
       (should-error (gptel-runner-jobs--lock directory owner)))
     (should-not (file-exists-p directory))
     (should (gptel-runner-jobs--lock directory owner))
     (gptel-runner-jobs--unlock directory "test-token"))))

(ert-deftest gptel-runner-jobs-final-manifest-error-returns-nonzero ()
  (gptel-runner-jobs-test--isolated
   (let* ((gptel-runner--runs (make-hash-table :test #'equal))
          (gptel-runner--workflows (make-hash-table :test #'eq))
          (gptel-runner--agents (make-hash-table :test #'eq))
          (gptel-runner-default-driver nil)
          (invocation (gptel-runner-jobs--new-invocation (gptel-runner-jobs-test--job) 'test))
          (write (symbol-function 'gptel-runner-jobs--write))
          injected)
     (cl-letf (((symbol-function 'gptel-runner-jobs--write)
                (lambda (file data)
                  (if (and (not injected) (string-suffix-p "/manifest.el" file)
                           (eq (plist-get data :phase) 'closed))
                      (progn (setq injected t) (signal 'file-error '("Final commit failed")))
                    (funcall write file data)))))
       (should (= 2 (gptel-runner-jobs-worker (plist-get invocation :directory)))))
     (should injected)
     (should (eq (plist-get (gptel-runner-invocation-get (plist-get invocation :id)) :state)
                 'storage-error)))))

(defun gptel-runner-jobs-test--snapshot-handoff (failure)
  "Check snapshot ownership handoff with optional FAILURE injection."
  (gptel-runner-jobs-test--isolated
    (let* ((gptel-runner--runs (make-hash-table :test #'equal))
           (gptel-runner--workflows (make-hash-table :test #'eq))
           (gptel-runner-store--coordinators (make-hash-table :test #'eq))
           (gptel-runner-default-driver nil)
           (init (expand-file-name "init.el" gptel-runner-job-directory))
           (write (symbol-function 'gptel-runner-jobs--write))
           (write-parts (symbol-function 'gptel-runner-store--flush-parts))
           (flush (symbol-function 'gptel-runner-jobs--flush))
           (unlock (symbol-function 'gptel-runner-jobs--unlock))
           released coordinator-at-release progress-at-release
           late-flush manifest-failed run)
      (with-temp-file init)
      (gptel-runner-defworkflow snapshot-handoff ()
        (gptel-runner-elisp-step :id 'work :function #'ignore))
      (let* ((job (gptel-runner-jobs-test--job 'snapshot-handoff nil init))
             (invocation (gptel-runner-jobs--new-invocation job 'test))
             (lock (gptel-runner-jobs--job-lock (plist-get job :id)))
             (checkpoint (expand-file-name "checkpoint.el"
                                           (plist-get invocation :directory)))
             (kill-emacs-hook '(gptel-runner-store-flush-pending)))
        (unwind-protect
            (progn
              (cl-letf
                  (((symbol-function 'gptel-runner-jobs--flush)
                    (lambda ()
                      (when released (setq late-flush t))
                      (funcall flush)))
                   ((symbol-function 'gptel-runner-store--flush-parts)
                    (lambda (writer)
                      (when released (setq late-flush t))
                      (when (and (eq failure 'unwind-again)
                                 (gptel-runner-get gptel-runner-jobs--run 'latest))
                        (throw 'worker-exit 'cleanup-unwound))
                      (when (and (eq failure 'checkpoint) (not released))
                        (signal 'file-error '("Checkpoint disk full")))
                      (funcall write-parts writer)))
                   ((symbol-function 'gptel-runner-jobs--write)
                    (lambda (file data)
                      (if (and (eq failure 'manifest) (not manifest-failed)
                               (string-suffix-p "/manifest.el" file)
                               (eq (plist-get data :phase) 'closed))
                          (progn
                            (setq manifest-failed t)
                            (signal 'file-error '("Final manifest failed")))
                        (funcall write file data))))
                   ((symbol-function 'gptel-runner-jobs--commands)
                    (lambda ()
                      (when (memq failure '(unwind unwind-again))
                        (gptel-runner-put gptel-runner-jobs--run 'latest "pending")
                        (throw 'worker-exit 'unwound))))
                   ((symbol-function 'gptel-runner-jobs--unlock)
                    (lambda (directory token)
                      (when (and (equal directory lock) (not released))
                        (setq run gptel-runner-jobs--run
                              coordinator-at-release
                              (gethash run gptel-runner-store--coordinators))
                        (when (eq failure 'unwind)
                          (setq progress-at-release
                                (alist-get
                                 'latest
                                 (plist-get
                                  (plist-get (gptel-runner-store--read-file checkpoint)
                                             :run)
                                  :blackboard)))))
                      (prog1 (funcall unlock directory token)
                        (when (and (equal directory lock) (not released))
                          (setq released t)
                          ;; Stand in for a successor's newer durable state.
                          (with-temp-file checkpoint
                            (insert "successor checkpoint"))
                          ;; Lock-guard cleanup can fail after owner removal.
                          (when (eq failure 'unlock)
                            (signal 'file-error '("Lock guard cleanup failed"))))))))
                (should
                 (equal (catch 'worker-exit
                          (gptel-runner-jobs-worker
                           (plist-get invocation :directory)))
                        (pcase failure
                          ('unwind 'unwound)
                          ('unwind-again 'cleanup-unwound)
                          ((or 'checkpoint 'manifest 'unlock) 2)
                          (_ 0)))))
              (should released)
              (should run)
              (should-not coordinator-at-release)
              (when (eq failure 'unwind)
                (should (equal progress-at-release "pending")))
              (should-not late-flush)
              (should-not (gethash run gptel-runner-store--coordinators))
              ;; This is what the batch process does after its worker returns.
              (run-hooks 'kill-emacs-hook)
              (with-temp-buffer
                (insert-file-contents checkpoint)
                (should (equal (buffer-string) "successor checkpoint"))))
          (maphash (lambda (owned-run _coordinator)
                     (gptel-runner-store-cancel-save owned-run))
                   gptel-runner-store--coordinators))))))

(ert-deftest gptel-runner-jobs-success-disposes-snapshot-before-handoff ()
  (gptel-runner-jobs-test--snapshot-handoff nil))

(ert-deftest gptel-runner-jobs-checkpoint-error-disposes-snapshot-before-handoff ()
  (gptel-runner-jobs-test--snapshot-handoff 'checkpoint))

(ert-deftest gptel-runner-jobs-final-manifest-error-does-not-write-after-handoff ()
  (gptel-runner-jobs-test--snapshot-handoff 'manifest))

(ert-deftest gptel-runner-jobs-unlock-error-does-not-write-after-handoff ()
  (gptel-runner-jobs-test--snapshot-handoff 'unlock))

(ert-deftest gptel-runner-jobs-unwind-disposes-snapshot-before-handoff ()
  (gptel-runner-jobs-test--snapshot-handoff 'unwind))

(ert-deftest gptel-runner-jobs-interrupted-unwind-still-disposes-before-handoff ()
  (gptel-runner-jobs-test--snapshot-handoff 'unwind-again))

(ert-deftest gptel-runner-jobs-journal-error-retains-uncommitted-events ()
  (gptel-runner-jobs-test--isolated
   (let* ((invocation (gptel-runner-jobs--new-invocation (gptel-runner-jobs-test--job) 'test))
          (gptel-runner-jobs--invocation invocation)
          (gptel-runner-jobs--run
           (gptel-runner-run-create :id "test-run" :state 'running
                                    :workflow (gptel-runner-workflow-create
                                               :root (gptel-runner-sequence :id 'root))
                                    :node-states (make-hash-table :test #'equal)
                                    :blackboard (make-hash-table :test #'equal)))
          (gptel-runner-jobs--exports (make-hash-table :test #'equal))
          (gptel-runner-jobs--pending-events '((:type third) (:type second) (:type first)))
          (write (symbol-function 'write-region))
          (appends 0))
     (cl-letf (((symbol-function 'write-region)
                (lambda (start end filename &rest args)
                  (when (string-suffix-p "/events.el" filename)
                    (cl-incf appends)
                    (when (= appends 2) (signal 'file-error '("Journal full"))))
                  (apply write start end filename args))))
       (should-error (gptel-runner-jobs--publish)))
     (should (equal gptel-runner-jobs--pending-events '((:type third) (:type second))))
     (gptel-runner-jobs--publish)
     (should-not gptel-runner-jobs--pending-events)
     (with-temp-buffer
       (insert-file-contents (expand-file-name "events.el" (plist-get invocation :directory)))
       (goto-char (point-min))
       (should (equal (read (current-buffer)) '(:type first)))
       (should (equal (read (current-buffer)) '(:type second)))
       (should (equal (read (current-buffer)) '(:type third)))))))

(ert-deftest gptel-runner-jobs-uncertain-launch-keeps-reservation ()
  (gptel-runner-jobs-test--isolated
   (let* ((invocation (gptel-runner-jobs--new-invocation (gptel-runner-jobs-test--job) 'test))
          (lock (gptel-runner-jobs--job-lock (plist-get invocation :job-id))))
     (gptel-runner-jobs--launch-failed invocation '(gptel-runner-launchd-cleanup-error "Unconfirmed"))
     (setq invocation (gptel-runner-invocation-get (plist-get invocation :id)))
     (should (eq (plist-get invocation :state) 'launch-uncertain))
     (should (eq (gptel-runner-jobs--lock-owner-state
                  (gptel-runner-jobs--read (expand-file-name "owner.el" lock))) 'unknown))
     (should-not (gptel-runner-jobs--lock lock (gptel-runner-jobs--owner "other" "other")))
     (gptel-runner-jobs--confirm-stopped invocation)
     (should-not (file-exists-p lock))
     (should (eq (plist-get (gptel-runner-invocation-get (plist-get invocation :id)) :phase) 'closed)))))

(ert-deftest gptel-runner-jobs-rejects-stale-call-cancellation ()
  (gptel-runner-jobs-test--isolated
    (let* ((gptel-runner-jobs--invocation
            (gptel-runner-jobs--new-invocation (gptel-runner-jobs-test--job) 'test))
           (call (gptel-runner-call-create :id "call" :state 'succeeded))
           (gptel-runner-jobs--run (gptel-runner-run-create :state 'running :calls (list call)))
           (receipt (gptel-runner-job-command gptel-runner-jobs--invocation 'cancel-call
                                              '(:call-id "call" :call-epoch 1))))
      (cl-letf (((symbol-function 'gptel-runner-jobs--flush) #'ignore))
        (gptel-runner-jobs--commands))
      (should (eq (plist-get (gptel-runner-job-command-status
                              gptel-runner-jobs--invocation (plist-get receipt :id))
                             :status)
                  'rejected)))))

(ert-deftest gptel-runner-jobs-steering-edits-reject-stale-ids-before-mutation ()
  (gptel-runner-jobs-test--isolated
    (let* ((gptel-runner-jobs--invocation
            (gptel-runner-jobs--new-invocation (gptel-runner-jobs-test--job) 'test))
           (node (gptel-runner-node-create :id 'work :kind 'agent))
           (call (gptel-runner-call-create :id "call" :node node :state 'running :generation 3))
           (gptel-runner-jobs--run
            (gptel-runner-run-create :id "test" :state 'running :calls (list call)
                                     :workflow (gptel-runner-workflow-create :root node)
                                     :blackboard (make-hash-table :test #'equal)
                                     :node-states (make-hash-table :test #'equal)))
           (gptel-runner-jobs--exports (make-hash-table :test #'equal))
           (gptel-runner-jobs--pending-events nil)
           (gptel-runner-jobs--interactions nil)
           (gptel-runner-headless t)
           (pending '(("id1" . "original instruction")))
           (target '(:call-id "call" :call-epoch 1 :generation 3)))
      (setf (gptel-runner-call-run call) gptel-runner-jobs--run)
      (cl-letf (((symbol-function 'gptel-runner-steering-pending)
                 (lambda (item) (should (eq item call)) pending))
                ((symbol-function 'gptel-runner-steering-edit)
                 (lambda (item id text)
                   (should (eq item call))
                   (should (equal id (caar pending)))
                   (setq pending (when text (list (cons "id2" text))))))
                ((symbol-function 'gptel-runner-jobs--flush) #'gptel-runner-jobs--publish))
        (cl-labels
            ((send (op args)
               (let ((receipt (gptel-runner-job-command gptel-runner-jobs--invocation op args)))
                 (gptel-runner-jobs--commands)
                 (plist-get (gptel-runner-job-command-status
                             gptel-runner-jobs--invocation (plist-get receipt :id)) :status)))
             (check-export ()
               (let* ((manifest (gptel-runner-invocation-get
                                 (plist-get gptel-runner-jobs--invocation :id)))
                      (row (car (plist-get manifest :calls))))
                 (should (eq (plist-get row :steering-pending) (and pending t)))
                 (should-not (plist-member row :steering))
                 (should (equal (plist-get (gptel-runner-invocation-call manifest row) :steering)
                                pending)))))
          (gptel-runner-jobs--publish)
          (check-export)
          (dolist (invalid '(nil (:steering-id "") (:steering-id 1)
                             (:steering-id "id1" :text "  ")))
            (should-error (send 'steer-edit (append target invalid))))
          (should-error (send 'steer-edit '(:call-id "call" :call-epoch 1 :steering-id "id1")))
          (should-error (send 'steer-edit '(:call-id "call" :call-epoch 2 :generation 3
                                            :steering-id "id1")))
          (dolist (op '(pause-call cancel-call))
            (should (eq (send op '(:call-id "call" :call-epoch 1 :generation 2)) 'rejected)))
          (should (eq (gptel-runner-call-state call) 'running))
          (should (eq (send 'steer-edit '(:call-id "call" :call-epoch 1 :generation 2
                                          :steering-id "id1")) 'rejected))
          (should (eq (send 'steer-edit (append target '(:steering-id "id1" :text "new")))
                      'applied))
          (should (equal pending '(("id2" . "new"))))
          (check-export)
          (should (eq (send 'steer-edit (append target '(:steering-id "id1"))) 'rejected))
          (should (eq (send 'steer-edit (append target '(:steering-id "id2"))) 'applied))
          (should-not pending)
          (check-export)
          (setf (gptel-runner-call-state call) 'waiting-feedback)
          (should (eq (send 'feedback '(:call-id "call" :call-epoch 1 :generation 2
                                        :feedback "stale")) 'rejected))
          (should (eq (send 'accept '(:call-id "call" :call-epoch 1 :generation 2))
                      'rejected))
          (should (eq (gptel-runner-call-state call) 'waiting-feedback))
          (setf (gptel-runner-call-driver-data call) '(:feedback-active t))
          (gptel-runner-jobs--publish)
          (should (plist-get (car (plist-get gptel-runner-jobs--invocation :calls))
                             :feedback-active))
          (should (eq (send 'feedback (append target '(:feedback "duplicate"))) 'rejected))
          (should (eq (send 'accept '(:call-id "call" :call-epoch 1)) 'rejected)))))))

(ert-deftest gptel-runner-jobs-duration-must-be-positive-and-finite ()
  (let ((worker '(:id "work" :epoch 1 :phase open)))
    (cl-letf (((symbol-function 'gptel-runner-invocation-get) (lambda (_) worker)))
      (dolist (value '(0 -1 1.0e+INF 0.0e+NaN))
        (should-error (gptel-runner-jobs--validate-command-arguments
                       'extend (list :additional-duration value)))
        (should-error (gptel-runner-job-await-worker worker value)))
      (should (equal worker (gptel-runner-job-await-worker worker 0.5)))
      (gptel-runner-jobs--validate-command-arguments 'extend '(:additional-duration 0.5)))))

(ert-deftest gptel-runner-jobs-rejects-empty-commands-before-restart ()
  (dolist (entry '((extend) (decision :text " ") (continue :observation "\t")
                   (steer :call-id "call" :call-epoch 1 :generation 0 :text "\n")))
    (should-error (gptel-runner-jobs--validate-command-arguments (car entry) (cdr entry)))))

(ert-deftest gptel-runner-jobs-command-channel-rejects-executable-arguments ()
  (let (called)
    (cl-letf (((symbol-function 'gptel-runner-extend)
               (lambda (&rest _arguments) (setq called t))))
      (should-error
       (gptel-runner-jobs--apply-command
        '(:operation extend :arguments (:additional-calls 1 :callback ignore))))
      (should-error
       (gptel-runner-job-command nil 'continue
                                 '(:observation "work" :callback (lambda (_run) (error "executed"))))))
    (should-not called)
    (should-error (gptel-runner-jobs--validate-command-arguments
                   'continue '(:observation "work" :context ((lambda () "not data")))))
    (should-error (gptel-runner-jobs--validate-command-arguments
                   'steer '(:text "stop" :call-id "old" :call-epoch 1)))
    (should-error (gptel-runner-jobs--validate-command-arguments
                   'resume '(:feedback (lambda () "not data"))))))

(ert-deftest gptel-runner-jobs-worker-only-workspace-default-is-honored ()
  (gptel-runner-jobs-test--isolated
   (let* ((init (expand-file-name "workspace-init.el" gptel-runner-job-directory))
          (nested (expand-file-name "pipeline/nested" gptel-runner-job-directory))
          job invocation)
     (make-directory nested t)
     (should-not (gethash 'job-inherited-workspace gptel-runner--workflows))
     (gptel-runner-jobs--write
      init
      '(progn
         (require 'gptel-runner)
         (gptel-runner-register-agent 'job-workspace-agent)
         (gptel-runner-defworkflow job-inherited-workspace (:workspace "pipeline")
				   (gptel-runner-agent-step :id 'inspect :agent 'job-workspace-agent
							    :workspace "nested" :prompt "inspect" :save-as 'directory))
         (setq gptel-runner-default-driver (gptel-runner-fake-driver-create))
         (gptel-runner-fake-queue
          gptel-runner-default-driver 'job-workspace-agent
          (lambda (call) (list :value (gptel-runner-call-workspace call))))))
     (let ((default-directory (file-name-as-directory gptel-runner-job-directory)))
       (setq job (gptel-runner-job-save
                  (list :name "Worker-defined workspace" :workflow 'job-inherited-workspace
                        :init-file init))))
     (should-not (plist-member (plist-get job :arguments) :workspace))
     ;; Changing the launcher's directory must not affect either default.
     (let ((default-directory "/"))
       (setq invocation (gptel-runner-job-run job)))
     (setq invocation (gptel-runner-jobs-test--finished invocation))
     (should (eq (plist-get invocation :state) 'succeeded))
     (should (equal (alist-get 'directory (gptel-runner-invocation-outputs invocation))
                    (file-name-as-directory (file-truename nested))))
     (should-not (gethash 'job-inherited-workspace gptel-runner--workflows)))))

(ert-deftest gptel-runner-jobs-elisp-only-worker-retains-results-and-artifacts ()
  (gptel-runner-jobs-test--isolated
    (let ((init (expand-file-name "elisp-init.el" gptel-runner-job-directory)))
      (gptel-runner-jobs--write
       init
       '(progn
          (require 'gptel-runner)
          (setq gptel-runner-default-driver nil)
          (gptel-runner-defworkflow job-elisp-only nil
            (gptel-runner-sequence
             :id 'pipeline
             (gptel-runner-elisp-step
              :id 'prepare :save-as 'report
              :function (lambda (run _node)
                          (upcase (gptel-runner-get run 'subject))))
             (gptel-runner-elisp-step
              :id 'publish :save-as 'artifact :workspace-mode 'write
              :function (lambda (run _node)
                          (with-temp-file "report.txt"
                            (insert (gptel-runner-get run 'report)))
                          (gptel-runner-publish-artifact
                           run "report" "report.txt" "text/plain")))))))
      (let* ((job (gptel-runner-jobs-test--job
                   'job-elisp-only "Local Lisp" init '(:allow-writes t)))
             (invocation (gptel-runner-jobs-test--finished (gptel-runner-job-run job)))
             (calls (plist-get invocation :calls)))
        (should (eq (plist-get invocation :state) 'succeeded))
        (should (= (length calls) 2))
        (dolist (call calls)
          (should (eq (plist-get call :kind) 'elisp))
          (should-not (plist-get call :agent))
          (should (zerop (plist-get call :attempts))))
        (should (equal (plist-get (gptel-runner-invocation-call invocation (car calls))
                                  :result)
                       "PARALLEL PROCESSES"))
        (should (equal (alist-get 'report (gptel-runner-invocation-outputs invocation))
                       "PARALLEL PROCESSES"))
        (should (= (length (plist-get invocation :artifacts)) 1))))))

(ert-deftest gptel-runner-jobs-safe-value-preserves-list-and-reference-shapes ()
  (let ((cycle (list 1 2))
        (shared (cons 'left 'right))
        (recursive-vector (vector nil))
        (callback '(lambda () t)))
    (setcdr (cdr cycle) cycle)
    (aset recursive-vector 0 recursive-vector)
    (should (equal (gptel-runner-jobs--safe-value cycle)
                   '(1 2 :unavailable circular-reference)))
    (should (equal (gptel-runner-jobs--safe-value recursive-vector)
                   [(:unavailable circular-reference)]))
    (should (equal (gptel-runner-jobs--safe-value (cons (vector shared) shared))
                   '([(left . right)] :unavailable circular-reference)))
    (should (equal (gptel-runner-jobs--safe-value (cons 'callback callback))
                   (list 'callback :unavailable (type-of callback))))))

(ert-deftest gptel-runner-jobs-worker-records-long-list-result ()
  (gptel-runner-jobs-test--isolated
    (let ((init (expand-file-name "long-result.el" gptel-runner-job-directory)))
      (gptel-runner-jobs--write
       init
       '(progn
          (require 'gptel-runner)
          (gptel-runner-defworkflow job-long-result ()
            (gptel-runner-elisp-step
             :id 'collect :save-as 'numbers
             :function (lambda (_run _node) (number-sequence 1 4000))))))
      (let* ((job (gptel-runner-jobs-test--job 'job-long-result "Long result" init))
             (invocation (gptel-runner-jobs-test--finished (gptel-runner-job-run job)))
             (call (car (plist-get invocation :calls)))
             (expected (number-sequence 1 4000)))
        (should (eq (plist-get invocation :state) 'succeeded))
        (should (equal (plist-get (gptel-runner-invocation-call invocation call) :result)
                       expected))
        (should (equal (alist-get 'numbers (gptel-runner-invocation-outputs invocation))
                       expected))))))

(ert-deftest gptel-runner-jobs-finalizer-publishes-after-duration-exhaustion ()
  (gptel-runner-jobs-test--isolated
    (let ((init (expand-file-name "finalize-init.el" gptel-runner-job-directory)))
      (gptel-runner-jobs--write
       init
       '(progn
          (require 'gptel-runner)
          (gptel-runner-defworkflow job-finalizer ()
            (gptel-runner-finalize
             :id 'run :max-duration 5 :max-calls 0 :max-requests 0
             :on-budget-exhausted 'finalize
             :body (gptel-runner-sequence
                    :id 'body
                    (gptel-runner-elisp-step
                     :id 'prepare :save-as 'partial
                     :function (lambda (&rest _) "partial findings"))
                    (gptel-runner-elisp-step
                     :id 'wait :async t :function (lambda (&rest _) nil)))
             :finally
             (gptel-runner-elisp-step
              :id 'publish :workspace-mode 'write :save-as 'artifact
              :function (lambda (run _node)
                          (with-temp-file "report.txt"
                            (insert (gptel-runner-get run 'partial)))
                          (gptel-runner-publish-artifact
                           run "report" "report.txt" "text/plain")))))))
      (let* ((job (gptel-runner-jobs-test--job
                   'job-finalizer "Partial report" init
                   '(:allow-writes t :max-duration 0.1)))
             (invocation (gptel-runner-jobs-test--finished (gptel-runner-job-run job))))
        (should (eq (plist-get invocation :state) 'failed))
        (should (= (length (plist-get invocation :artifacts)) 1))
        (should (alist-get 'artifact (gptel-runner-invocation-outputs invocation)))
        (should (equal
                 (with-temp-buffer
                   (insert-file-contents
                    (expand-file-name
                     (plist-get (car (plist-get invocation :artifacts)) :file)
                     (plist-get invocation :directory)))
                   (buffer-string))
                 "partial findings"))))))

(defmacro gptel-runner-jobs-test--bootstrap-isolated (&rest body)
  "Run BODY in a fixture with its own editor libraries and worker HOME."
  (declare (indent 0) (debug t))
  `(gptel-runner-jobs-test--isolated
     (let* ((process-environment (copy-sequence process-environment))
            (default-directory (expand-file-name default-directory))
            (user-emacs-directory (expand-file-name ".emacs.d/" gptel-runner-job-directory))
            (package-user-dir (expand-file-name "elpa" user-emacs-directory))
            (package-directory-list nil)
            (package-load-list '(all))
            (gptel-runner-job-load-path nil)
            ;; Keep real parent packages out of the synthetic editor's
            ;; captured paths, including when running the integration suite.
            (load-path
             (cons gptel-runner-jobs--package-directory
                   (seq-filter
                    (lambda (path)
                      (and path (string-prefix-p (file-name-as-directory lisp-directory)
                                                 (file-name-as-directory (expand-file-name path)))))
                    load-path))))
       (setenv "HOME" gptel-runner-job-directory)
       ,@body)))

(cl-defun gptel-runner-jobs-test--install-package
    (root name version body &key requires (subdirectory ".") vc)
  "Install NAME at VERSION under ROOT, placing BODY under SUBDIRECTORY.
Write REQUIRES as the descriptor's declared dependencies.
For VC installs, forward autoloads to the checkout's Lisp subdirectory."
  (let* ((directory (expand-file-name (format "%s-%s/" name version) root))
         (base (expand-file-name (symbol-name name) directory))
         (sources (expand-file-name subdirectory directory))
         (autoloads (format "%s-autoloads.el" name)))
    (gptel-runner-jobs--write (concat base "-pkg.el")
                              `(define-package ,(symbol-name name) ,version "Test package"
                                 ',requires ,@(when vc '(:kind vc))))
    (gptel-runner-jobs--write
     (expand-file-name autoloads (if vc sources directory))
     `(add-to-list 'load-path (expand-file-name ,(if vc "." subdirectory)
                                               (file-name-directory load-file-name))))
    (when vc
      ;; package-vc--unpack-1 emits this forwarding file for :lisp-dir.
      (with-temp-file (expand-file-name autoloads directory)
        (insert ";; Autoload indirection for package-vc -*- lexical-binding: t -*-\n\n")
        (prin1 `(load (expand-file-name
                       ,(file-relative-name (expand-file-name autoloads sources) directory)
                       (or (and load-file-name (file-name-directory load-file-name))
                           (car load-path))))
               (current-buffer))))
    (gptel-runner-jobs--write (expand-file-name (format "%s.el" name) sources)
                              `(progn ,body (provide ',name)))
    directory))

(defun gptel-runner-jobs-test--package-probe ()
  "Write and return the workflow file for inspecting the loaded test package."
  (let ((init (expand-file-name "workflow.el" gptel-runner-job-directory)))
    (gptel-runner-jobs--write
     init '(gptel-runner-defworkflow package-probe ()
             (gptel-runner-elisp-step
              :id 'inspect :save-as 'version
              :function (lambda (_run _node) (bound-and-true-p runner-test-version)))))
    init))

(defun gptel-runner-jobs-test--check-package (id expected)
  "Run job ID in its worker and check the loaded package's EXPECTED version."
  (ert-info ((format "Worker for job %s" id))
    (let ((run (gptel-runner-jobs-test--finished (gptel-runner-job-run id))))
      (should (eq (plist-get run :state) 'succeeded))
      (should (equal (gptel-runner-get run 'version) expected)))))

(ert-deftest gptel-runner-jobs-bootstrap-upgrades-nested-package-path ()
  (gptel-runner-jobs-test--bootstrap-isolated
    (let* ((gptel-runner-job-preload-features 'auto)
           (old (gptel-runner-jobs-test--install-package
                 package-user-dir 'gptel "1.9" '(setq runner-test-version "1.9")
                 :subdirectory "lisp"))
           (load-path (cons (expand-file-name "lisp" old) load-path))
           (init (gptel-runner-jobs-test--package-probe)))
      (gptel-runner-register-job "nested" :workflow 'package-probe :init-file init)
      (gptel-runner-jobs-test--install-package
       package-user-dir 'gptel "1.10" '(setq runner-test-version "1.10")
       :subdirectory "lisp")
      (dolist (remove-old '(nil t))
        (when remove-old (delete-directory old t))
        (gptel-runner-jobs-test--check-package "nested" "1.10")))))

(ert-deftest gptel-runner-jobs-bootstrap-discovers-unactivated-vc-packages ()
  (gptel-runner-jobs-test--bootstrap-isolated
    (let* ((init (gptel-runner-jobs-test--package-probe))
           (marker (expand-file-name "unrelated-activated" gptel-runner-job-directory))
           (helper-marker (expand-file-name "helper-activated" gptel-runner-job-directory))
           (helper (gptel-runner-jobs-test--install-package
                    package-user-dir 'runner-vc-helper "1.0" '(setq runner-test-version "vc")
                    :subdirectory "support/libraries" :vc t))
           (helper-autoloads (expand-file-name "support/libraries/runner-vc-helper-autoloads.el"
                                               helper))
           (gptel (gptel-runner-jobs-test--install-package
                   package-user-dir 'gptel "1.0" '(require 'runner-vc-helper)
                   :requires '((runner-vc-helper "1.0")) :subdirectory "vendor/el" :vc t))
           (checkout (expand-file-name "checkout" gptel-runner-job-directory))
           (unrelated (gptel-runner-jobs-test--install-package
                       package-user-dir 'unrelated "1.0" nil)))
      (gptel-runner-jobs--write (expand-file-name "unrelated-autoloads.el" unrelated)
                                `(with-temp-file ,marker (insert "unexpected")))
      (gptel-runner-jobs--write helper-autoloads
                                `(progn ,(gptel-runner-jobs--read helper-autoloads)
                                        (with-temp-file ,helper-marker (insert "activated"))))
      (gptel-runner-jobs--write (expand-file-name "gptel.el" checkout)
                                '(progn (setq runner-test-version "checkout") (provide 'gptel)))
      (let ((load-path (cons checkout load-path)))
        (gptel-runner-register-job "checkout" :workflow 'package-probe :init-file init
                                   :preload-features '(gptel)))
      (gptel-runner-jobs-test--check-package "checkout" "checkout")
      (should-not (file-exists-p helper-marker))
      ;; A visible managed gptel still needs its previously unseen helper.
      (let ((load-path (cons (expand-file-name "vendor/el" gptel) load-path)))
        (gptel-runner-register-job "visible" :workflow 'package-probe :init-file init
                                   :preload-features '(gptel)))
      (gptel-runner-jobs-test--check-package "visible" "vc")
      ;; Register before any package has contributed a path to the editor.
      (with-temp-buffer
        (let ((status
               (call-process
                gptel-runner-job-emacs-program nil t nil "-Q" "--batch" "-L"
                gptel-runner-jobs--package-directory "--eval" "(setq load-prefer-newer t)"
                "-l" "gptel-runner-jobs" "--eval"
                (prin1-to-string
                 `(let ((gptel-runner-job-directory ,gptel-runner-job-directory)
                        (package-user-dir ,package-user-dir) (package-directory-list nil))
                    (gptel-runner-register-job "vc" :workflow 'package-probe
                                               :init-file ,init))))))
          (ert-info ((buffer-string)) (should (equal status 0)))))
      (gptel-runner-jobs-test--check-package "vc" "vc")
      (should-not (file-exists-p marker)))))

(ert-deftest gptel-runner-jobs-bootstrap-preserves-editor-path-order ()
  (gptel-runner-jobs-test--bootstrap-isolated
    (let* ((gptel-runner-job-preload-features 'auto)
           (old (gptel-runner-jobs-test--install-package
                 package-user-dir 'gptel "1.9" '(setq runner-test-version "old")))
           (alias (expand-file-name "alias" gptel-runner-job-directory))
           (managed (condition-case nil
                        (progn (make-symbolic-link package-user-dir alias)
                               (expand-file-name "gptel-1.9/" alias))
                      (file-error old)))
           (checkout (expand-file-name "checkout" gptel-runner-job-directory))
           (override (expand-file-name "override" gptel-runner-job-directory))
           (init (gptel-runner-jobs-test--package-probe)))
      (dolist (dir (list checkout override))
        (gptel-runner-jobs--write
         (expand-file-name "gptel.el" dir)
         `(progn (setq runner-test-version ,(file-name-nondirectory dir))
                 (provide 'gptel))))
      (dolist (entry `(("managed" ,managed ,checkout)
                       ("checkout" ,checkout ,managed)
                       ("override" ,managed ,checkout)))
        (let ((load-path (append (cdr entry) load-path))
              (gptel-runner-job-load-path (when (equal (car entry) "override")
                                            (list override))))
          (gptel-runner-register-job (car entry) :workflow 'package-probe :init-file init)))
      (gptel-runner-jobs-test--install-package
       package-user-dir 'gptel "1.10" '(setq runner-test-version "managed"))
      (dolist (id '("managed" "checkout" "override"))
        (gptel-runner-jobs-test--check-package id id)))))

(ert-deftest gptel-runner-jobs-bootstrap-tolerates-unrelated-malformed-descriptor ()
  (gptel-runner-jobs-test--bootstrap-isolated
    (let ((init (gptel-runner-jobs-test--package-probe)))
      (gptel-runner-jobs--write (expand-file-name "broken-1.0/broken-pkg.el" package-user-dir)
                                '(bad-descriptor))
      (gptel-runner-jobs-test--install-package
       package-user-dir 'gptel "1.0" '(setq runner-test-version "1.0"))
      (gptel-runner-register-job "standalone" :workflow 'package-probe :init-file init
                                 :preload-features nil)
      (gptel-runner-register-job "plain" :workflow 'package-probe :init-file init
                                 :preload-features '(gptel))
      (gptel-runner-jobs-test--check-package "standalone" nil)
      (gptel-runner-jobs-test--check-package "plain" "1.0"))))

(ert-deftest gptel-runner-jobs-bootstrap-honors-package-load-list ()
  (gptel-runner-jobs-test--bootstrap-isolated
    (let ((init (gptel-runner-jobs-test--package-probe)))
      (gptel-runner-jobs-test--install-package
       package-user-dir 'gptel "1.9"
       '(setq runner-test-version (list "held" (locate-library "runner-disabled"))))
      (gptel-runner-jobs-test--install-package
       package-user-dir 'gptel "1.10" '(setq runner-test-version "latest"))
      (gptel-runner-jobs-test--install-package package-user-dir 'runner-disabled "1.0" nil)
      (let ((package-load-list '((gptel "1.9") (runner-disabled nil) all)))
        (gptel-runner-register-job "held" :workflow 'package-probe :init-file init
                                   :preload-features '(gptel)))
      (gptel-runner-jobs-test--check-package "held" '("held" nil)))))

(ert-deftest gptel-runner-jobs-bootstrap-uses-current-package-install ()
  (gptel-runner-jobs-test--bootstrap-isolated
    (let* ((gptel-runner-job-preload-features 'auto)
           (package-user-dir (expand-file-name "custom elpa" gptel-runner-job-directory))
           (second-root (expand-file-name "shared elpa" gptel-runner-job-directory))
           (package-directory-list (list second-root))
           (old (gptel-runner-jobs-test--install-package
                 package-user-dir 'gptel "1.9" '(setq runner-test-version "1.9")))
           (load-path (cons old load-path))
           (init (gptel-runner-jobs-test--package-probe))
           (marker (expand-file-name "personal-init-ran" gptel-runner-job-directory)))
      (dolist (file '("init.el" "early-init.el"))
        (gptel-runner-jobs--write (expand-file-name file user-emacs-directory)
                                  `(with-temp-file ,marker (insert "unexpected"))))
      (gptel-runner-register-job "current" :workflow 'package-probe :init-file init)
      (gptel-runner-register-job "pinned" :workflow 'package-probe :init-file init
                                 :load-path (list old))
      ;; The new release introduces a dependency the saving editor never saw.
      (gptel-runner-jobs-test--install-package second-root 'runner-bootstrap-helper
                                               "1.0" '(setq runner-test-version "1.10"))
      (gptel-runner-jobs-test--install-package package-user-dir 'gptel "1.10"
                                               '(require 'runner-bootstrap-helper))
      ;; Native scheduler updates also save a complete, existing definition.
      (gptel-runner-job-save (plist-put (gptel-runner-job-get "current") :name "Renamed"))
      (gptel-runner-jobs-test--check-package "pinned" "1.9")
      (gptel-runner-jobs-test--check-package "current" "1.10")
      (delete-directory old t)
      (let ((run (gptel-runner-jobs-test--finished (gptel-runner-job-run "pinned"))))
        (should (eq (plist-get run :state) 'startup-error))
        (should (string-match-p "Could not preload gptel" (plist-get run :error))))
      (gptel-runner-jobs-test--check-package "current" "1.10")
      (gptel-runner-register-job "current" :load-path nil)
      (let ((run (gptel-runner-jobs-test--finished (gptel-runner-job-run "current"))))
        (should (eq (plist-get run :state) 'startup-error))
        (should (string-match-p "Could not preload gptel" (plist-get run :error))))
      (gptel-runner-register-job "current" :load-path 'auto)
      (gptel-runner-jobs-test--check-package "current" "1.10")
      (should-not (file-exists-p marker)))))

(ert-deftest gptel-runner-jobs-bootstrap-default-needs-only-gptel ()
  (gptel-runner-jobs-test--bootstrap-isolated
    (let* ((gptel-runner-job-preload-features
            (eval (car (get 'gptel-runner-job-preload-features 'standard-value)) t))
           (libraries (expand-file-name "libraries" gptel-runner-job-directory))
           (init (expand-file-name "init.el" gptel-runner-job-directory)))
      ;; The companion is on the worker's search path, but broken.
      (gptel-runner-jobs--write (expand-file-name "gptel-agent.el" libraries)
                                '(error "Missing companion dependency"))
      (gptel-runner-jobs--write (expand-file-name "gptel.el" libraries)
                                '(provide 'gptel))
      (gptel-runner-jobs--write
       init
       '(gptel-runner-defworkflow plain-job ()
          (gptel-runner-elisp-step
           :id 'inspect :function (lambda (_run _node) (featurep 'gptel))
           :save-as 'loaded)))
      (should (equal (plist-get (gptel-runner-register-job
                                 "empty-path" :workflow 'plain-job :init-file init
                                 :load-path nil)
                                :preload-features)
                     '(gptel)))
      (let* ((job (gptel-runner-register-job
                   "plain-job" :workflow 'plain-job :init-file init
                   :load-path (list libraries) :base-directory gptel-runner-job-directory))
             (run (gptel-runner-jobs-test--finished (gptel-runner-job-run job))))
        (should (equal (plist-get job :preload-features) '(gptel)))
        (should (eq (plist-get run :state) 'succeeded))
        (should (eq (gptel-runner-get run 'loaded) t)))
      ;; An explicitly requested companion stays mandatory on the next launch.
      (gptel-runner-register-job "plain-job" :preload-features '(gptel gptel-agent))
      (let ((run (gptel-runner-jobs-test--finished (gptel-runner-job-run "plain-job"))))
        (should (eq (plist-get run :state) 'startup-error))
        (should (string-match-p "Could not preload gptel-agent" (plist-get run :error)))
        (should (string-match-p "Missing companion dependency" (plist-get run :error)))))))

(ert-deftest gptel-runner-jobs-bootstrap-captures-and-preserves-library-paths ()
  (gptel-runner-jobs-test--bootstrap-isolated
   (let* ((default-directory (file-name-as-directory gptel-runner-job-directory))
          (extra (expand-file-name "extra-libs" default-directory))
          (editor (expand-file-name "editor-libs" default-directory))
          (gptel-runner-job-load-path (list extra))
          (gptel-runner-job-preload-features '(gptel gptel-agent))
          (load-path (append (list nil "editor-libs" extra) load-path))
          job paths)
     (make-directory extra t)
     (make-directory editor t)
     (setq job (gptel-runner-jobs-test--job)
           paths (plist-get job :load-path))
     (should (equal (plist-get job :preload-features) '(gptel gptel-agent)))
     (should (equal (mapcar #'directory-file-name (cl-subseq paths 0 2))
                    (list extra editor)))
     (should (= 1 (cl-count extra paths :key #'directory-file-name :test #'equal)))
     (should (cl-every #'file-name-absolute-p paths))
     (should-not (cl-some (lambda (path)
                           (or (file-equal-p path lisp-directory)
                               (file-in-directory-p path lisp-directory)))
                         paths))
     ;; A scheduler may save state from a fresh Emacs with different defaults.
     (let ((gptel-runner-job-load-path nil)
           (gptel-runner-job-preload-features '(unrelated-package))
           (load-path (list lisp-directory)))
       (setq job (gptel-runner-job-save job))
       (should (equal paths (plist-get job :load-path)))
       (should (equal (plist-get job :preload-features) '(gptel gptel-agent)))
       ;; Partial edits retain the stored bootstrap too.
       (let ((edited (copy-sequence job)))
         (cl-remf edited :load-path)
         (cl-remf edited :preload-features)
         (setq job (gptel-runner-job-save edited)))
       (should (equal paths (plist-get job :load-path)))
       (should (equal (plist-get job :preload-features) '(gptel gptel-agent)))
       ;; Explicit nil means no preloads, not "use the defaults".
       (setq job (gptel-runner-job-save
                  (plist-put (plist-put job :preload-features nil) :load-path nil)))
       (should (plist-member job :preload-features))
       (should-not (plist-get job :preload-features))
       (should (plist-member job :load-path))
       (should-not (plist-get job :load-path))))))

(ert-deftest gptel-runner-jobs-bootstrap-loads-packages-before-every-init ()
  (gptel-runner-jobs-test--bootstrap-isolated
   (let* ((libraries (expand-file-name "libraries" gptel-runner-job-directory))
          (dependencies (expand-file-name "dependencies" gptel-runner-job-directory))
          (gptel-runner-job-load-path (list libraries))
          (gptel-runner-job-preload-features '(gptel gptel-agent))
          (load-path (cons dependencies load-path))
          (parent-features (mapcar #'featurep '(gptel gptel-agent)))
          invocations)
     (gptel-runner-jobs--write
      (expand-file-name "runner-test-bootstrap-dependency.el" dependencies)
      '(provide 'runner-test-bootstrap-dependency))
     (gptel-runner-jobs--write
      (expand-file-name "gptel.el" libraries)
      '(progn
         (require 'runner-test-bootstrap-dependency)
         (provide 'gptel)))
     (gptel-runner-jobs--write
      (expand-file-name "gptel-agent.el" libraries)
      '(progn
         (require 'gptel)
         (defvar gptel-agent-dirs '(bundled))
         (defvar runner-test-bootstrap-update nil)
         (defun gptel-agent-update ()
           (setq runner-test-bootstrap-update
                 (list gptel-agent-dirs (emacs-pid))))
         (provide 'gptel-agent)))
     ;; A user's list (including nil) controls the required features.
     (dolist (choice '(nil (gptel)))
       (let ((gptel-runner-job-preload-features choice))
         (should (equal (plist-get (gptel-runner-jobs-test--job) :preload-features)
                        choice))))
     (dolist (label '(first second))
       (let ((init (expand-file-name (format "%s-init.el" label)
                                     gptel-runner-job-directory)))
         (gptel-runner-jobs--write
          init
          `(progn
             (unless (and (featurep 'gptel) (featurep 'gptel-agent)
                          (featurep 'runner-test-bootstrap-dependency))
               (error "Worker packages were not loaded before init"))
             (unless (equal (car runner-test-bootstrap-update) '(bundled))
               (error "Agent definitions were not refreshed before init"))
             (setq gptel-agent-dirs ',label)
             (require 'gptel-runner-fake)
             (gptel-runner-register-agent 'bootstrap-inspector)
             (gptel-runner-defworkflow bootstrap-example ()
               (gptel-runner-agent-step :id 'inspect :agent 'bootstrap-inspector
                                        :prompt "inspect" :save-as 'bootstrap))
             (setq gptel-runner-default-driver (gptel-runner-fake-driver-create))
             (gptel-runner-fake-queue
              gptel-runner-default-driver 'bootstrap-inspector
              (lambda (_call)
                (list :value (prin1-to-string
                              (list runner-test-bootstrap-update gptel-agent-dirs)))))))
         (push (cons label
                     (gptel-runner-job-run
                      (gptel-runner-jobs-test--job 'bootstrap-example
                                                  (symbol-name label) init)))
               invocations)))
     (dolist (entry invocations)
       (let ((invocation (gptel-runner-jobs-test--finished (cdr entry))))
         (should (eq (plist-get invocation :state) 'succeeded))
         (let ((result (read (alist-get 'bootstrap
                                       (gptel-runner-invocation-outputs invocation)))))
           ;; Bootstrap refreshes once, leaving init customizations intact.
           (should (equal (caar result) '(bundled)))
           (should (eq (cadr result) (car entry)))
           (should (= (cadar result) (plist-get (plist-get invocation :worker) :pid)))
           (should-not (= (cadar result) (emacs-pid))))))
     (should (equal parent-features (mapcar #'featurep '(gptel gptel-agent))))
     (should-not (featurep 'runner-test-bootstrap-dependency))
     (should-not (boundp 'runner-test-bootstrap-update)))))

(ert-deftest gptel-runner-jobs-bootstrap-legacy-invocation-keeps-init-loading ()
  (gptel-runner-jobs-test--bootstrap-isolated
   (let* ((gptel-runner-job-preload-features '(gptel gptel-agent))
          (init (expand-file-name "legacy-init.el" gptel-runner-job-directory))
          job invocation)
     (gptel-runner-jobs--write
      init
      '(progn
         (when (or (featurep 'gptel) (featurep 'gptel-agent))
           (error "Legacy invocation unexpectedly preloaded packages"))
         (require 'gptel-runner-fake)
         (gptel-runner-register-agent 'legacy-inspector)
         (gptel-runner-defworkflow legacy-example ()
           (gptel-runner-agent-step :id 'inspect :agent 'legacy-inspector
                                    :prompt "inspect" :save-as 'report))
         (setq gptel-runner-default-driver (gptel-runner-fake-driver-create))
         (gptel-runner-fake-queue gptel-runner-default-driver 'legacy-inspector
                                  '(:value "legacy init controlled loading"))))
     (setq job (gptel-runner-jobs-test--job 'legacy-example "Legacy" init)
           invocation (gptel-runner-jobs--new-invocation job 'test))
     ;; Model a stored invocation predating bootstrap metadata.
     (let ((legacy-job (copy-sequence (plist-get invocation :job))))
       (cl-remf legacy-job :load-path)
       (cl-remf legacy-job :package-roots)
       (cl-remf legacy-job :preload-features)
       (setq invocation (plist-put invocation :job legacy-job)))
     (gptel-runner-jobs--write (gptel-runner-jobs--manifest-file invocation) invocation)
     (gptel-runner-jobs-test--launch invocation)
     (setq invocation (gptel-runner-jobs-test--finished invocation))
     (should (eq (plist-get invocation :state) 'succeeded))
     (should (equal (alist-get 'report (gptel-runner-invocation-outputs invocation))
                    "legacy init controlled loading")))))

(ert-deftest gptel-runner-jobs-bootstrap-recovers-legacy-package-path ()
  (gptel-runner-jobs-test--bootstrap-isolated
    (let* ((old (gptel-runner-jobs-test--install-package
                 package-user-dir 'gptel "1.9" '(setq runner-test-version "1.9")))
           (init (gptel-runner-jobs-test--package-probe))
           ;; Older definitions stored both automatically chosen and explicitly
           ;; selected companions as precisely this same preload list.
           (legacy (list :format 'runner-job :version 1 :revision 1 :id "legacy"
                         :name "Legacy" :workflow 'package-probe :init-file init
                         :base-directory gptel-runner-job-directory
                         :root gptel-runner-job-directory :emacs gptel-runner-job-emacs-program
                         :load-path (list old) :preload-features '(gptel gptel-agent))))
      (gptel-runner-jobs--write (gptel-runner-jobs--definition-file "legacy") legacy)
      (delete-directory old t)
      ;; This dependency was absent when the old definition was captured.
      (gptel-runner-jobs-test--install-package package-user-dir 'runner-bootstrap-helper
                                               "1.0" '(setq runner-test-version "1.10"))
      (gptel-runner-jobs-test--install-package
       package-user-dir 'gptel "1.10" '(require 'runner-bootstrap-helper)
       :requires '((runner-bootstrap-helper "1.0")))
      (let ((run (gptel-runner-jobs-test--finished (gptel-runner-job-run "legacy"))))
        (should (eq (plist-get run :state) 'startup-error))
        (should (string-match-p "Could not preload gptel-agent" (plist-get run :error))))
      (gptel-runner-register-job "legacy" :preload-features '(gptel))
      (gptel-runner-jobs-test--check-package "legacy" "1.10"))))

(ert-deftest gptel-runner-jobs-bootstrap-missing-package-fails-before-init ()
  (gptel-runner-jobs-test--bootstrap-isolated
   (let* ((gptel-runner-job-preload-features '(runner-test-missing-bootstrap-package))
          (init (expand-file-name "must-not-run.el" gptel-runner-job-directory))
          (marker (expand-file-name "init-ran" gptel-runner-job-directory))
          job)
     (gptel-runner-jobs--write init `(with-temp-file ,marker (insert "unexpected")))
     (setq job (gptel-runner-jobs-test--job nil nil init))
     (dotimes (_ 2)
       (let ((invocation (gptel-runner-job-run job)))
         (should-not (eq (plist-get invocation :state) 'skipped))
         (setq invocation (gptel-runner-jobs-test--finished invocation))
         (should (eq (plist-get invocation :state) 'startup-error))
         (should (string-match-p "runner-test-missing-bootstrap-package"
                                 (plist-get invocation :error)))
         (should-not (file-exists-p marker))
         (should-not (file-exists-p (gptel-runner-jobs--job-lock
                                     (plist-get job :id)))))))))

(ert-deftest gptel-runner-jobs-public-output-contract-matches-local-and-restored ()
  (gptel-runner-jobs-test--isolated
    (let* ((init (expand-file-name "examples/artifact-pipeline.el"
                                   gptel-runner-jobs--package-directory))
           (gptel-runner-output-directory
            (expand-file-name "local/" gptel-runner-job-directory))
           (_loaded (load init nil t))
           (local (gptel-runner-start 'artifact-pipeline
                                      :inputs '((subject . "parallel processes"))))
           (invocation (gptel-runner-jobs-test--finished
                        (gptel-runner-job-run
                         (gptel-runner-jobs-test--job 'artifact-pipeline nil init))))
           (local-artifact (gptel-runner-get local 'report))
           (remote-artifact (gptel-runner-get invocation 'report)))
      (unwind-protect
          (progn
            (should (eq (plist-get invocation :state) 'succeeded))
            (should (equal (cl-loop for (key _value) on local-artifact by #'cddr collect key)
                           (cl-loop for (key _value) on remote-artifact by #'cddr collect key)))
            (dolist (source (list local invocation))
              (let ((artifact (gptel-runner-get source 'report)))
                (should (equal (gptel-runner-read-artifact source artifact)
                               "Report for parallel processes\n"))
                (should (equal (gptel-runner-artifacts source) (list artifact)))
                (should (equal (gptel-runner-node-result source 'report) artifact))
                (should (equal (gptel-runner-node-outcome source 'empty)
                               '(:node empty :state succeeded :value nil)))
                (should-not (gptel-runner-get source 'empty 'missing))
                (should (eq (gptel-runner-get source 'absent 'missing) 'missing))
                (should (eq (gptel-runner-node-state source 'read-report) 'succeeded))
                (should (eq (gptel-runner-node-error source 'report 'none) 'none))
                (should-error (gptel-runner-node-outcome source 'absent) :type 'user-error)))
            ;; Continuation starts a fresh worker from a checkpoint.  Keep the
            ;; original artifact and append a new version in the same storage.
            (gptel-runner-jobs-test--command invocation 'continue '(:observation "Again"))
            (setq invocation (gptel-runner-jobs-test--finished invocation))
            (should (= (plist-get invocation :epoch) 2))
            (should (= (length (gptel-runner-artifacts invocation)) 2))
            (should (equal (gptel-runner-read-artifact invocation remote-artifact)
                           "Report for parallel processes\n"))
            (should (= (plist-get (gptel-runner-get invocation 'report) :epoch) 2))
            (should (equal (gptel-runner-node-result invocation 'report)
                           (gptel-runner-get invocation 'report))))
        (gptel-runner-forget-run local)))))

(provide 'gptel-runner-jobs-test)
;;; gptel-runner-jobs-test.el ends here
