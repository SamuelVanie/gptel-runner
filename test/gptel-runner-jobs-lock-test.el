;;; gptel-runner-jobs-lock-test.el --- Process lock tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-runner-jobs)

(defmacro gptel-runner-jobs-lock-test--directory (&rest body)
  "Run BODY with fresh temporary directory ROOT and lock path LOCK."
  (declare (indent 0))
  `(let* ((root (make-temp-file "runner-lock-test-" t))
          (lock (expand-file-name "job" root)))
     (unwind-protect (progn ,@body)
       (delete-directory root t))))

(defun gptel-runner-jobs-lock-test--dead-owner ()
  "Return an exact local identity that cannot denote this live process."
  (let* ((owner (gptel-runner-jobs--owner "dead-owner" nil))
         (start (plist-get owner :start)))
    (plist-put owner :start (pcase start
                              (`(linux ,boot ,ticks) (list 'linux boot (1+ ticks)))
                              (_ '(0 0 0 0))))))

(ert-deftest gptel-runner-jobs-lock-live-owner-is-never-expired ()
  (gptel-runner-jobs-lock-test--directory
    (let ((first (plist-put (gptel-runner-jobs--owner "first" nil)
                            :created-at 0))
          (second (gptel-runner-jobs--owner "second" nil)))
      (should (gptel-runner-jobs--lock lock first))
      (should-not (gptel-runner-jobs--lock lock second))
      (should-not (gptel-runner-jobs--unlock lock "second"))
      (should (equal (gptel-runner-jobs--read (expand-file-name "owner.el" lock))
                     first))
      (should (gptel-runner-jobs--unlock lock "first"))
      (should (gptel-runner-jobs--lock lock second)))))

(ert-deftest gptel-runner-jobs-lock-unavailable-live-process-attributes-are-unknown ()
  (let ((owner (gptel-runner-jobs--owner "owner" nil)))
    (cl-letf (((symbol-function 'gptel-runner-jobs--process-attributes) #'ignore)
              ((symbol-function 'list-system-processes) (lambda () (list (emacs-pid)))))
      (should (eq (gptel-runner-jobs--lock-owner-state owner) 'unknown)))
    (cl-letf (((symbol-function 'gptel-runner-jobs--process-attributes) #'ignore)
              ((symbol-function 'list-system-processes) (lambda () nil)))
      (should (eq (gptel-runner-jobs--lock-owner-state owner) 'dead)))))

(ert-deftest gptel-runner-jobs-lock-linux-uses-boot-and-start-ticks ()
  (let ((gptel-runner-jobs--linux-boot-id "boot-1")
        (system-type 'gnu/linux)
        (state "R") (ticks 125)
        (estimated-start '(1 2 3 0)))
    (cl-letf (((symbol-function 'insert-file-contents-literally)
               (lambda (file)
                 (should (equal file (format "/proc/%d/stat" (emacs-pid))))
                 (insert (format "%d (emacs) child\nname) %s%s %d 999\n"
                                 (emacs-pid) state (apply #'concat (make-list 18 " 0"))
                                 ticks))))
              ((symbol-function 'process-attributes)
               (lambda (_) (list (cons 'state state) (cons 'start estimated-start)))))
      (let ((owner (gptel-runner-jobs--owner "owner" nil)))
        (should (equal (plist-get owner :start) '(linux "boot-1" 125)))
        (setq estimated-start '(1 2 10003 0))
        (should (gptel-runner-invocation-live-p (list :worker owner)))
        (let ((gptel-runner-jobs--linux-boot-id "boot-2"))
          (should (eq 'dead (gptel-runner-jobs--lock-owner-state owner))))
        (setq state "Z")
        (should (eq 'dead (gptel-runner-jobs--lock-owner-state owner)))
        (setq state "R" ticks 126)
        (should (eq 'dead (gptel-runner-jobs--lock-owner-state owner)))
        ;; Older Linux records only have a sampled wall-clock time.  A shift
        ;; in that estimate must never authorize taking a live lock.
        (setq owner (plist-put owner :start '(1 2 3 0)))
        (should (eq 'unknown (gptel-runner-jobs--lock-owner-state owner)))))))

(ert-deftest gptel-runner-jobs-lock-reclaim-serializes-competing-inspection ()
  (gptel-runner-jobs-lock-test--directory
    (let ((first (gptel-runner-jobs--owner "first" nil))
          (second (gptel-runner-jobs--owner "second" nil))
          (original (symbol-function 'gptel-runner-jobs--lock-owner-state))
          attempted acquired)
      (gptel-runner-jobs--write (expand-file-name "owner.el" lock)
                               (gptel-runner-jobs-lock-test--dead-owner))
      (cl-letf (((symbol-function 'gptel-runner-jobs--lock-owner-state)
                 (lambda (owner)
                   (when (and (not attempted)
                              (equal (plist-get owner :token) "dead-owner"))
                     (setq attempted t
                           acquired (gptel-runner-jobs--lock lock second)))
                   (funcall original owner))))
        (should (gptel-runner-jobs--lock lock first)))
      (should attempted)
      (should-not acquired)
      (should (equal (plist-get (gptel-runner-jobs--read
                                 (expand-file-name "owner.el" lock)) :token)
                     "first"))
      (should-not (gptel-runner-jobs--lock lock second)))))

(ert-deftest gptel-runner-jobs-lock-unlock-cannot-delete-replacement-owner ()
  (gptel-runner-jobs-lock-test--directory
    (let ((next (gptel-runner-jobs--owner "next" nil))
          (file (expand-file-name "owner.el" lock))
          (original (symbol-function 'gptel-runner-jobs--read))
          attempted acquired)
      (gptel-runner-jobs--write file (gptel-runner-jobs-lock-test--dead-owner))
      (cl-letf (((symbol-function 'gptel-runner-jobs--read)
                 (lambda (path)
                   (let ((value (funcall original path)))
                     (when (and (equal path file) (not attempted))
                       (setq attempted t acquired (gptel-runner-jobs--lock lock next)))
                     value))))
        (should (gptel-runner-jobs--unlock lock "dead-owner")))
      (should attempted)
      (should-not acquired)
      (should (gptel-runner-jobs--lock lock next))
      (should-not (gptel-runner-jobs--unlock lock "dead-owner"))
      (should (equal (gptel-runner-jobs--read file) next)))))

(ert-deftest gptel-runner-jobs-lock-worker-close-error-preserves-successor ()
  (gptel-runner-jobs-lock-test--directory
    (let* ((gptel-runner-job-directory root)
           (gptel-runner-job-launch-function #'ignore)
           (gptel-runner--workflows (make-hash-table :test #'eq))
           (gptel-runner--runs (make-hash-table :test #'equal))
           (init (make-temp-file (expand-file-name "init-" root) nil ".el"))
           (job (gptel-runner-register-job
                 "handoff" :workflow 'handoff :init-file init
                 :arguments (list :workspace root) :preload-features nil))
           (invocation (gptel-runner-job-run job))
           (id (plist-get invocation :id))
           (directory (plist-get invocation :directory))
           (control (expand-file-name "control.lock" directory))
           (checkpoint (expand-file-name "checkpoint.el" directory))
           (unlock (symbol-function 'gptel-runner-jobs--unlock))
           successor receipt)
      (gptel-runner-defworkflow handoff ()
        (gptel-runner-elisp-step :id 'work :function #'ignore))
      (cl-letf (((symbol-function 'gptel-runner-jobs--unlock)
                 (lambda (path token)
                   (prog1 (funcall unlock path token)
                     (when (and (not receipt) (equal path control)
                                (eq (plist-get (gptel-runner-invocation-get id) :phase)
                                    'closed))
                       ;; The restart can acquire control as soon as the first
                       ;; worker releases it, before that worker sees the error.
                       (setq receipt (gptel-runner-job-command id 'rerun)
                             successor (gptel-runner-invocation-get id))
                       (gptel-runner-jobs--write checkpoint 'successor-checkpoint)
                       (signal 'file-error '("Control lock cleanup failed")))))))
        (should (= 2 (gptel-runner-jobs-worker directory 1))))
      (should (= (plist-get successor :epoch) 2))
      (should (equal successor (gptel-runner-invocation-get id)))
      (should (equal (plist-get successor :worker)
                     (gptel-runner-jobs--read
                      (expand-file-name "owner.el" (gptel-runner-jobs--job-lock "handoff")))))
      (should (eq (plist-get receipt :status) 'queued))
      (should (equal receipt (gptel-runner-job-command-status id (plist-get receipt :id))))
      (should (eq (gptel-runner-jobs--read checkpoint) 'successor-checkpoint)))))

(ert-deftest gptel-runner-jobs-lock-incomplete-owner-stays-busy ()
  (gptel-runner-jobs-lock-test--directory
    (let ((owner (gptel-runner-jobs--owner "new" nil))
          (file (expand-file-name "owner.el" lock)))
      (make-directory lock)
      (should-not (gptel-runner-jobs--lock lock owner))
      (write-region "(:pid" nil file nil 'silent)
      (should-not (gptel-runner-jobs--lock lock owner))
      (gptel-runner-jobs--write file (list :pid (emacs-pid) :host (system-name)))
      (should-not (gptel-runner-jobs--lock lock owner))
      (gptel-runner-jobs--write file
                               (plist-put (copy-sequence owner) :host "another-host"))
      (should-not (gptel-runner-jobs--lock lock owner)))))

(ert-deftest gptel-runner-jobs-lock-interrupted-publication-can-recover ()
  ;; Exiting a real contender bypasses Lisp cleanup, unlike a write error.
  (dolist (stage '(initial reclaim published))
    (ert-info ((format "Interruption during %s" stage))
      (gptel-runner-jobs-lock-test--directory
        (let* ((file (expand-file-name "owner.el" lock))
               (dead (gptel-runner-jobs-lock-test--dead-owner))
               (next (gptel-runner-jobs--owner "next" nil))
               (form
                `(let ((write (symbol-function 'gptel-runner-jobs--write)))
                   (cl-letf (((symbol-function 'gptel-runner-jobs--write)
                              (lambda (path data)
                                (when (and ,(not (eq stage 'published))
                                           (string-suffix-p "/owner.el" path))
                                  (kill-emacs 71))
                                (funcall write path data))))
                     (when (gptel-runner-jobs--lock
                            ,lock (gptel-runner-jobs--owner "interrupted" nil))
                       (kill-emacs 72))))))
          (when (eq stage 'reclaim) (gptel-runner-jobs--write file dead))
          (should (= (if (eq stage 'published) 72 71)
                     (call-process (expand-file-name invocation-name invocation-directory)
                                   nil nil nil "-Q" "--batch" "-L"
                                   gptel-runner-jobs--package-directory
                                   "--eval" "(setq load-prefer-newer t)"
                                   "-l" "gptel-runner-jobs"
                                   "--eval" (prin1-to-string form))))
          (pcase stage
            ('initial (should-not (file-exists-p lock)))
            ('reclaim (should (equal (gptel-runner-jobs--read file) dead)))
            ('published
             (should (equal (plist-get (gptel-runner-jobs--read file) :token)
                            "interrupted"))))
          (should (gptel-runner-jobs--lock lock next))
          (should (equal (gptel-runner-jobs--read file) next)))))))

(ert-deftest gptel-runner-jobs-lock-interrupted-launch-releases-live-reservation ()
  ;; A quit can leave the launching Emacs alive.  Waiting for its death
  ;; would block future invocations even though no worker was started.
  (dolist (stage '(reservation manifest))
    (gptel-runner-jobs-lock-test--directory
      (let* ((gptel-runner-job-directory root)
             (job '(:id "example" :workflow example))
             (directory (gptel-runner-jobs--job-lock "example"))
             (publish (symbol-function 'gptel-runner-jobs--publish-lock))
             (write (symbol-function 'gptel-runner-jobs--write)))
        (cl-letf (((symbol-function 'gptel-runner-jobs--publish-lock)
                   (lambda (path owner)
                     (funcall publish path owner)
                     (when (eq stage 'reservation) (throw 'interrupted t))))
                  ((symbol-function 'gptel-runner-jobs--write)
                   (lambda (path data)
                     (when (eq (plist-get data :format) 'runner-invocation)
                       (throw 'interrupted t))
                     (funcall write path data))))
          (should (catch 'interrupted
                    (gptel-runner-jobs--new-invocation job 'test 'direct)
                    nil)))
        (should-not (file-exists-p directory))
        (should (eq 'starting (plist-get (gptel-runner-jobs--new-invocation job 'test 'direct)
                                         :state)))))))

(ert-deftest gptel-runner-jobs-lock-only-live-owners-count-as-overlap ()
  (gptel-runner-jobs-lock-test--directory
    (let* ((gptel-runner-job-directory root)
           (job '(:id "example" :workflow example :enabled t))
           (directory (gptel-runner-jobs--job-lock "example"))
           (file (expand-file-name "owner.el" directory))
           (owner (gptel-runner-jobs--owner "existing" nil))
           (contents (lambda ()
                       (when (file-exists-p file)
                         (with-temp-buffer (insert-file-contents file) (buffer-string)))))
           launches
           (gptel-runner-job-launch-function (lambda (run) (push run launches))))
      (make-directory directory t)
      (dolist (kind '(missing unreadable uncertain foreign))
        (pcase kind
          ('unreadable (write-region "(:pid" nil file nil 'silent))
          ('uncertain (gptel-runner-jobs--write
                       file (plist-put (copy-sequence owner) :uncertain t)))
          ('foreign (gptel-runner-jobs--write
                     file (plist-put (copy-sequence owner) :host "another-host"))))
        (let ((before (funcall contents)))
          (should-error (gptel-runner-job-run job 'schedule) :type 'file-error)
          (should (file-directory-p directory))
          (should (equal before (funcall contents)))))
      (let ((runs (gptel-runner-invocation-list)))
        (should (= (length runs) 4))
        (dolist (run runs)
          (should (eq (plist-get run :state) 'startup-error))
          (should (eq (plist-get run :phase) 'closed))
          (should (string-match-p "owner" (plist-get run :error)))))
      (gptel-runner-jobs--write file owner)
      (let ((duplicate (gptel-runner-job-run job 'schedule)))
        (should (eq (plist-get duplicate :state) 'skipped))
        (should (eq (plist-get duplicate :reason) 'overlap)))
      (should-not launches))))

(ert-deftest gptel-runner-jobs-lock-interrupted-release-does-not-block-successor ()
  (gptel-runner-jobs-lock-test--directory
    (should (gptel-runner-jobs--lock lock (gptel-runner-jobs--owner "first" nil)))
    ;; Interrupt recursive removal between deleting owner.el and its directory.
    (cl-letf (((symbol-function 'delete-directory)
               (lambda (path &rest _)
                 (delete-file (expand-file-name "owner.el" path))
                 (throw 'interrupted t))))
      (should (catch 'interrupted (gptel-runner-jobs--unlock lock "first") nil)))
    (should-not (file-exists-p lock))
    (should (gptel-runner-jobs--lock lock (gptel-runner-jobs--owner "next" nil)))
    (should-not (gptel-runner-jobs--unlock lock "first"))))

(ert-deftest gptel-runner-jobs-lock-scheduled-exit-distinguishes-unknown-and-busy ()
  (gptel-runner-jobs-lock-test--directory
    (let* ((gptel-runner-job-directory root)
           (directory (gptel-runner-jobs--job-lock "example"))
           (file (expand-file-name "owner.el" directory))
           (status (lambda ()
                     (let ((command-line-args-left '("scheduled-run" "example")))
                       (catch 'exit (gptel-runner-jobs-batch-main)))))
           started)
      (cl-letf (((symbol-function 'kill-emacs) (lambda (code) (throw 'exit code)))
                ((symbol-function 'gptel-runner-job-get)
                 (lambda (_) '(:id "example" :workflow example :enabled t)))
                ((symbol-function 'gptel-runner-jobs-worker)
                 (lambda (&rest _) (setq started t) 0)))
        (make-directory directory t)
        (should (= (funcall status) 2))
        (gptel-runner-jobs--write file (gptel-runner-jobs--owner "live" nil))
        (should (= (funcall status) 0))
        (cl-letf (((symbol-function 'gptel-runner-jobs--with-lock-guard) #'ignore))
          (should (= (funcall status) 2)))
        (should-not started)))))

(ert-deftest gptel-runner-jobs-lock-guard-survives-a-dead-contender ()
  (gptel-runner-jobs-lock-test--directory
    (let* ((guard (concat lock ".guard"))
           (dead-file (expand-file-name "dead.claim.el" guard))
           (owner (gptel-runner-jobs--owner "new" nil)))
      (gptel-runner-jobs--write
       dead-file (list :owner (gptel-runner-jobs-lock-test--dead-owner) :ticket nil))
      (should (gptel-runner-jobs--lock lock owner))
      (should-not (file-exists-p dead-file))
      (should (gptel-runner-jobs--unlock lock "new"))
      (gptel-runner-jobs--write dead-file '(:owner nil :ticket nil))
      (should-not (gptel-runner-jobs--lock lock owner)))))

(ert-deftest gptel-runner-jobs-lock-real-process-reclaim-has-one-winner ()
  (gptel-runner-jobs-lock-test--directory
    (let* ((emacs (expand-file-name invocation-name invocation-directory))
           (barrier (expand-file-name "start" root))
           (winner (expand-file-name "winner" root))
           (release (expand-file-name "release" root))
           processes buffers result-files)
      (gptel-runner-jobs--write (expand-file-name "owner.el" lock)
                               (gptel-runner-jobs-lock-test--dead-owner))
      (unwind-protect
          (progn
            (dotimes (index 3)
              (let* ((token (format "contender-%d" index))
                     (result (expand-file-name (concat token ".el") root))
                     (buffer (generate-new-buffer " *runner-lock-contender*"))
                     (form
                      `(let* ((owner (gptel-runner-jobs--owner ,token nil))
                              (deadline (+ (float-time) 8)) acquired)
                         (while (and (not (file-exists-p ,barrier))
                                     (< (float-time) deadline))
                           (sleep-for 0.005))
                         (while (and (not acquired) (not (file-exists-p ,winner))
                                     (< (float-time) deadline))
                           (setq acquired (gptel-runner-jobs--lock ,lock owner))
                           (unless acquired (sleep-for 0.005)))
                         (when acquired (gptel-runner-jobs--write ,winner ,token))
                         (gptel-runner-jobs--write ,result
                                                  (list :token ,token :acquired acquired))
                         (when acquired
                           (while (and (not (file-exists-p ,release))
                                       (< (float-time) deadline))
                             (sleep-for 0.005))
                           (gptel-runner-jobs--unlock ,lock ,token)))))
                (push result result-files)
                (push buffer buffers)
                (push (make-process
                       :name token :buffer buffer :noquery t
                       :command (list emacs "-Q" "--batch" "-L"
                                      gptel-runner-jobs--package-directory
                                      "--eval" "(setq load-prefer-newer t)"
                                      "-l" "gptel-runner-jobs"
                                      "--eval" (prin1-to-string form)))
                      processes)))
            (write-region "go" nil barrier nil 'silent)
            (let ((deadline (+ (float-time) 6)))
              (while (and (not (cl-every #'file-exists-p result-files))
                          (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (should (cl-every #'file-exists-p result-files))
            (let* ((results (mapcar #'gptel-runner-jobs--read result-files))
                   (winners (cl-remove-if-not
                             (lambda (item) (plist-get item :acquired)) results)))
              (should (= (length winners) 1))
              (should (equal (plist-get (car winners) :token)
                             (plist-get (gptel-runner-jobs--read
                                         (expand-file-name "owner.el" lock)) :token))))
            (write-region "done" nil release nil 'silent)
            (let ((deadline (+ (float-time) 3)))
              (while (and (cl-some #'process-live-p processes)
                          (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (dolist (process processes)
              (should-not (process-live-p process))
              (should (= (process-exit-status process) 0))))
        (dolist (process processes)
          (when (process-live-p process) (delete-process process)))
        (mapc #'kill-buffer buffers)))))

(provide 'gptel-runner-jobs-lock-test)
;;; gptel-runner-jobs-lock-test.el ends here
