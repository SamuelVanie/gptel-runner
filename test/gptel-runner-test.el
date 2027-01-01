;;; gptel-runner-test.el --- Tests for gptel-runner -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-runner)
(require 'gptel-runner-review)

(defmacro gptel-runner-test--isolated (&rest body)
  "Run BODY with fresh runner registries."
  (declare (indent 0))
  `(let ((gptel-runner--agents (make-hash-table :test #'eq))
         (gptel-runner--workflows (make-hash-table :test #'eq))
         (gptel-runner--runs (make-hash-table :test #'equal))
         (gptel-runner-store--coordinators (make-hash-table :test #'eq))
         (gptel-runner--next-id 0))
     (unwind-protect
         (progn ,@body)
       (maphash (lambda (run _coordinator)
                  (gptel-runner-store-cancel-save run))
                gptel-runner-store--coordinators))))

(defun gptel-runner-test--wait (run &optional seconds)
  "Wait up to SECONDS for RUN and return its state."
  (let ((deadline (+ (float-time) (or seconds 1.0))))
    (while (and (not (gptel-runner--run-terminal-p run))
                (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (gptel-runner-run-state run)))

(defun gptel-runner-test--event-count (run type)
  "Count TYPE events in RUN."
  (cl-count type (gptel-runner-run-events run)
            :key #'gptel-runner-event-type))

(defun gptel-runner-test--wait-for-snapshot (run &optional seconds)
  "Wait up to SECONDS for RUN's queued snapshot and return its status."
  (let ((deadline (+ (float-time) (or seconds 1.0))))
    (while (and (memq (gptel-runner-store-save-status run)
                      '(pending writing))
                (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (gptel-runner-store-save-status run)))

(defun gptel-runner-test--step (id agent &optional save)
  "Make a simple step with ID, AGENT, and SAVE key."
  (gptel-runner-agent-step :id id :agent agent :prompt "work" :save-as save))

(defun gptel-runner-test--assert-text-order (text fragments)
  "Assert that every string in FRAGMENTS occurs in order in TEXT."
  (let ((position 0))
    (dolist (fragment fragments)
      (let ((found (string-match (regexp-quote fragment) text position)))
        (should found)
        (setq position (+ found (length fragment)))))))

(ert-deftest gptel-runner-review-schema-is-json-serializable ()
  (let* ((encoded (json-serialize gptel-runner-review-schema))
         (decoded (json-parse-string encoded :object-type 'plist)))
    (should (equal (plist-get decoded :type) "object"))
    (should (equal
             (plist-get
              (plist-get
               (plist-get
                (plist-get decoded :properties) :issues)
               :items)
              :properties)
             '(:severity (:type "string")
               :file (:type ["string" "null"])
               :line (:type ["integer" "null"] :minimum 1)
               :message (:type "string")
               :suggested_fix (:type ["string" "null"]))))))

(ert-deftest gptel-runner-review-requires-json-issues-array ()
  (dolist (field '("" ",\"issues\":null" ",\"issues\":{}" ",\"issues\":false"
                   ",\"issues\":\"\"" ",\"issues\":1" ",\"issues\":[null]"
                   ",\"issues\":[{}]" ",\"issues\":[[]]"))
    (ert-info ((format "JSON issues field %S" field))
      (should-error
       (gptel-runner-parse-review
        (concat "{\"verdict\":\"pass\",\"summary\":\"ok\"" field "}")))))
  (should (equal (gptel-runner-parse-review
                  "{\"verdict\":\"pass\",\"summary\":\"ok\",\"issues\":[]}")
                 '(:verdict pass :summary "ok" :issues nil))))

(ert-deftest gptel-runner-review-checks-json-issue-field-types ()
  (let ((prefix (concat "{\"verdict\":\"revise\",\"summary\":\"check\",\"issues\":["
                        "{\"severity\":\"error\",\"message\":\"fix\"")))
    (dolist (field '("\"line\":{}" "\"line\":[]" "\"line\":0"
                     "\"file\":{}" "\"suggested_fix\":false"))
      (ert-info (field)
        (should-error (gptel-runner-parse-review (concat prefix "," field "}]}")))))
    (should (equal
             (plist-get (gptel-runner-parse-review
                         (concat prefix
                                 ",\"file\":null,\"line\":null,\"suggested_fix\":null,"
                                 "\"extra\":{\"null\":[null,1]}}]}"))
                        :issues)
             '((:severity "error" :message "fix" :file nil :line nil
                :suggested_fix nil :extra (:null (nil 1))))))))

(ert-deftest gptel-runner-review-preserves-lisp-issues ()
  (dolist (issues '(nil ((:severity "error" :message "fix" :line 3))))
    (let ((expected (list :verdict 'revise :summary "review" :issues issues)))
      (should (gptel-runner-valid-review-p expected))
      (should (equal (gptel-runner-parse-review expected) expected))
      (should (equal (gptel-runner-parse-review
                      (list :verdict "Revise" :summary "review" :issues issues))
                     expected))))
  (dolist (incomplete '((:verdict pass :summary "ok")
                        (:verdict pass :summary "ok" :issues)))
    (should-not (gptel-runner-valid-review-p incomplete))
    (should-error (gptel-runner-parse-review incomplete))))

(ert-deftest gptel-runner-review-checks-lisp-fields-without-mutating-the-input ()
  (let* ((issue '(:severity "error" :message "fix"))
         (input (list :verdict "Revise" :summary "review" :issues (list issue))))
    (should (eq (plist-get (gptel-runner-parse-review input) :verdict) 'revise))
    (should (equal (plist-get input :verdict) "Revise"))
    (dolist (fields '((:line 0) (:line "1") (:file 4) (:suggested_fix t) (:file)))
      (let ((review (list :verdict 'revise :summary "review"
                          :issues (list (append issue fields)))))
        (should-not (gptel-runner-valid-review-p review))
        (should-error (gptel-runner-parse-review review))))))

(ert-deftest gptel-runner-registry-and-blackboard ()
  (gptel-runner-test--isolated
    (let ((agent (gptel-runner-register-agent 'reader :preset 'p)))
      (should (eq (gptel-runner-agent-workspace-mode agent) 'read))
      (should-error (gptel-runner-register-agent 'bad :workspace-mode 'root))
      (should (gptel-runner-unregister-agent 'reader))
      (should-not (gptel-runner-unregister-agent 'reader)))
    (let ((run (gptel-runner-run-create
                :blackboard (make-hash-table :test #'equal)
                :iterations (make-hash-table :test #'equal))))
      (should (eq (gptel-runner-put run 'answer 42) 42))
      (should (= (gptel-runner-get run 'answer) 42))
      (should (eq (gptel-runner-get run 'missing 'none) 'none))
      (should (zerop (gptel-runner-iteration run 'loop))))
    (let ((run (gptel-runner-run-create :id "run-42")))
      (puthash "run-42" run gptel-runner--runs)
      (should (eq (gptel-runner-find-run "run-42") run))
      (should-not (gptel-runner-find-run "missing"))
      (should-not (gptel-runner-find-run 'run-42)))))

(ert-deftest gptel-runner-node-workspaces-override-and-inherit ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'researcher :preset 'p)
    (let* ((workspace (make-temp-file "gptel-runner-workspaces-" t))
           (directory (file-name-as-directory (file-truename workspace)))
           (a (expand-file-name "a/" directory))
           (b (expand-file-name "b/" directory))
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (make-directory a)
            (make-directory b)
            (dotimes (_ 4)
              (gptel-runner-fake-queue driver 'researcher '(:manual t)))
            (let* ((root
                    (gptel-runner-parallel
                     (gptel-runner-agent-step
                      :id 'a :agent 'researcher :workspace a
                      :prompt #'gptel-runner-node-workspace)
                     (gptel-runner-agent-step
                      :id 'b :agent 'researcher :workspace "b"
                      :prompt #'gptel-runner-node-workspace)
                     (gptel-runner-agent-step
                      :id 'inherited :agent 'researcher
                      :prompt #'gptel-runner-node-workspace)
                     (gptel-runner-agent-step
                      :id 'explicit-nil :agent 'researcher :workspace nil
                      :prompt #'gptel-runner-node-workspace)))
                   (run (gptel-runner-start
                         root :workspace workspace :driver driver
                         :max-concurrency 4))
                   (calls (gptel-runner-run-calls run)))
              (should (equal (gptel-runner-run-workspace run) directory))
              (should (equal (mapcar #'gptel-runner-call-workspace calls)
                             (list a b directory directory)))
              (should (equal (mapcar #'gptel-runner-call-prompt calls)
                             (list a b directory directory)))
              (should (= (gptel-runner-fake-driver-max-active driver) 4))
              (dolist (call calls)
                (gptel-runner-fake-release driver call '(:value "findings")))
              (should (eq (gptel-runner-run-state run) 'succeeded))
              ;; Resolving a relative workspace must not mutate the definition.
              (should (equal (plist-get (gptel-runner-node-properties
                                         (cadr (gptel-runner-node-children root)))
                                        :workspace)
                             "b"))))
        (delete-directory workspace t)))))

(ert-deftest gptel-runner-unconfirmed-tools-workflow-default-and-override ()
  (gptel-runner-test--isolated
    (gptel-runner-defworkflow autonomous (:allow-unconfirmed-tools t)
      (gptel-runner-elisp-step :id 'work :function #'ignore))
    (let ((automatic (gptel-runner-start 'autonomous))
          (guarded (gptel-runner-start 'autonomous :allow-unconfirmed-tools nil)))
      (should (plist-get (gptel-runner-run-options automatic) :allow-unconfirmed-tools))
      (should-not (plist-get (gptel-runner-run-options guarded) :allow-unconfirmed-tools)))))

(ert-deftest gptel-runner-auto-approve-tools-is-run-local ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :workspace-mode 'write)
    (gptel-runner-defworkflow trusted (:auto-approve-tools t)
      (gptel-runner-test--step 'build 'worker))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:manual t) '(:manual t) '(:manual t))
      (should-error (gptel-runner-start 'trusted :driver driver) :type 'user-error)
      (should-error (gptel-runner-start 'trusted :driver driver :allow-writes t
                                        :auto-approve-tools "no") :type 'user-error)
      (let ((first (gptel-runner-start 'trusted :driver driver :allow-writes t))
            (second (gptel-runner-start 'trusted :driver driver :allow-writes t
                                        :auto-approve-tools nil)))
        (should (gptel-runner-auto-approve-tools-p first))
        (should-not (gptel-runner-auto-approve-tools-p second))
        (gptel-runner-set-auto-approve-tools (gptel-runner-run-id second) t)
        (should (gptel-runner-auto-approve-tools-p second))
        (gptel-runner-set-auto-approve-tools first nil)
        (should-not (gptel-runner-auto-approve-tools-p first))
        (should (gptel-runner-auto-approve-tools-p second))
        (gptel-runner-fake-release driver (car (gptel-runner-run-calls second)) '(:value "done"))
        (should-error (gptel-runner-set-auto-approve-tools second t) :type 'user-error)
        (should-not (gptel-runner-auto-approve-tools-p (gptel-runner-rerun second)))))))

(ert-deftest gptel-runner-node-workspaces-validate-before-dispatch ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((workspace (make-temp-file "gptel-runner-workspaces-" t))
          (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "file" workspace) (insert "text"))
            (dolist (invalid '(42 "" "missing" "file"))
              (should-error
               (gptel-runner-start
                (gptel-runner-sequence
                 (gptel-runner-test--step 'first 'worker)
                 (gptel-runner-agent-step
                  :id 'invalid :agent 'worker :workspace invalid :prompt "work"))
                :workspace workspace :driver driver)
               :type 'user-error))
            (should-not (gptel-runner-fake-driver-starts driver))
            (should (zerop (hash-table-count gptel-runner--runs))))
        (delete-directory workspace t)))))

(ert-deftest gptel-runner-node-workspaces-resolve-all-context-scopes ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p :context '(:file "notes"))
    (let ((workspace (make-temp-file "gptel-runner-workspaces-" t))
          (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            ;; The file exists only in the node workspaces, not the run root.
            (dolist (name '("a" "b"))
              (make-directory (expand-file-name name workspace))
              (with-temp-file (expand-file-name (concat name "/notes") workspace)
                (insert (concat "Evidence from " name)))
              (gptel-runner-fake-queue driver 'worker '(:value "done")))
            (gptel-runner-defworkflow workspace-context
                (:context (:file "notes"))
              (gptel-runner-sequence
               :context '(:file "notes")
               (gptel-runner-agent-step
                :id 'a :agent 'worker :workspace "a" :context '(:file "notes")
                :prompt #'gptel-runner-node-workspace)
               (gptel-runner-agent-step
                :id 'b :agent 'worker :workspace "b" :context '(:file "notes")
                :prompt #'gptel-runner-node-workspace)))
            (let ((run (gptel-runner-start
                        'workspace-context :workspace workspace :driver driver
                        :context '(:file "notes"))))
              (should (eq (gptel-runner-run-state run) 'succeeded))
              (cl-mapc
               (lambda (call name)
                 (let ((prompt (gptel-runner-call-prompt call)))
                   (should (= (length (split-string
                                       prompt (concat "Evidence from " name))) 6))
                   (should (string-search
                            (concat "Task\n====\n\n" (gptel-runner-call-workspace call))
                            prompt))))
               (gptel-runner-run-calls run) '("a" "b")))
            ;; Inherited files must also be checked in each target workspace.
            (delete-file (expand-file-name "b/notes" workspace))
            (should-error
             (gptel-runner-start
              'workspace-context :workspace workspace :driver driver)
             :type 'user-error))
        (delete-directory workspace t)))))

(ert-deftest gptel-runner-node-workspaces-survive-repairs-and-step-retries ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((workspace (make-temp-file "gptel-runner-workspaces-" t))
           (directory (expand-file-name
                       "node/" (file-name-as-directory (file-truename workspace)))))
      (unwind-protect
          (progn
            (make-directory directory)
            (dolist (outcome '((:value "") (:value "invalid")
                               (:status permanent :value "failed")))
              (let ((driver (gptel-runner-fake-driver-create)))
                (gptel-runner-fake-queue driver 'worker outcome '(:value "done"))
                (let ((run (gptel-runner-start
                            (gptel-runner-agent-step
                             :id 'work :agent 'worker :workspace "node"
                             :prompt "Research" :retries 1 :repair-invalid t
                             :validator (lambda (value) (equal value "done")))
                            :workspace workspace :driver driver)))
                  (should (eq (gptel-runner-run-state run) 'succeeded))
                  (should (= (length (gptel-runner-run-calls run)) 2))
                  (dolist (call (gptel-runner-run-calls run))
                    (should (equal (gptel-runner-call-workspace call) directory))
                    (when (gptel-runner-call-repair-p call)
                      (should (string-match-p
                               (regexp-quote (concat "Workspace: " directory))
                               (gptel-runner-call-prompt call)))))))))
        (delete-directory workspace t)))))

(ert-deftest gptel-runner-node-workspaces-lock-writers-by-canonical-directory ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'writer :preset 'p :workspace-mode 'write)
    (let* ((workspace (make-temp-file "gptel-runner-workspaces-" t))
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "a" workspace))
            (make-directory (expand-file-name "b" workspace))
            (make-symbolic-link (expand-file-name "a" workspace)
                                (expand-file-name "alias" workspace))
            (dotimes (_ 3)
              (gptel-runner-fake-queue driver 'writer '(:manual t)))
            (let* ((run (gptel-runner-start
                         (gptel-runner-parallel
                          (gptel-runner-agent-step
                           :id 'a :agent 'writer :workspace "a" :prompt "write")
                          (gptel-runner-agent-step
                           :id 'alias :agent 'writer :workspace "alias"
                           :prompt "write")
                          (gptel-runner-agent-step
                           :id 'b :agent 'writer :workspace "b" :prompt "write"))
                         :driver driver :workspace workspace
                         :allow-writes t :max-concurrency 2))
                   (calls (gptel-runner-run-calls run)))
              (should (equal (gptel-runner-fake-driver-starts driver)
                             (list (nth 0 calls) (nth 2 calls))))
              (should (equal (gptel-runner-call-workspace (nth 0 calls))
                             (gptel-runner-call-workspace (nth 1 calls))))
              (gptel-runner-fake-release driver (nth 0 calls) '(:value "a"))
              (should (equal (gptel-runner-fake-driver-starts driver)
                             (list (nth 0 calls) (nth 2 calls) (nth 1 calls))))
              (gptel-runner-fake-release driver (nth 1 calls) '(:value "alias"))
              (gptel-runner-fake-release driver (nth 2 calls) '(:value "b"))
              (should (eq (gptel-runner-run-state run) 'succeeded))
              (should (= (gptel-runner-fake-driver-max-active driver) 2))
              (should (zerop (gptel-runner-run-writer-active run)))))
        (delete-directory workspace t)))))

(ert-deftest gptel-runner-node-workspaces-survive-snapshot-resume ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((workspace (make-temp-file "gptel-runner-workspaces-" t))
           (gptel-runner-snapshot-directory (expand-file-name "snapshots" workspace))
           (directory (expand-file-name "node/" (file-truename workspace)))
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (make-directory directory)
            (with-temp-file (expand-file-name "notes" directory)
              (insert "Node evidence"))
            (gptel-runner-defworkflow workspace-resume
                (:persist t :context (:file "notes"))
              (gptel-runner-agent-step
               :id 'research :agent 'worker :workspace "node" :prompt "Research"))
            (gptel-runner-fake-queue driver 'worker '(:manual t))
            (let ((run (gptel-runner-start
                        'workspace-resume :workspace workspace :driver driver)))
              (gptel-runner-pause-run run)
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (setq gptel-runner--runs (make-hash-table :test #'equal))
              (gptel-runner-fake-queue driver 'worker '(:value "done"))
              (let ((restored (gptel-runner-load-run
                               (gptel-runner-run-snapshot-file run) nil driver)))
                (gptel-runner-resume-run restored)
                (should (eq (gptel-runner-run-state restored) 'succeeded))
                (let ((call (car (gptel-runner-run-calls restored))))
                  (should (equal (gptel-runner-call-workspace call) directory))
                  (should (string-match-p "Node evidence"
                                          (gptel-runner-call-prompt call))))
                (should (eq (gptel-runner-test--wait-for-snapshot restored)
                            'clean)))))
        (delete-directory workspace t)))))

(ert-deftest gptel-runner-context-is-resolved-and-inherited-by-scope ()
  (gptel-runner-test--isolated
    (let ((workspace (make-temp-file "gptel-runner-context-" t))
          first-prompt second-prompt)
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "AGENTS.md" workspace)
              (insert "File context version one"))
            (gptel-runner-register-agent
             'worker :preset 'p
             :context "Agent context")
            (gptel-runner-defworkflow context-inheritance
                (:context
                 ("Workflow context"
                  (:file "AGENTS.md")
                  (lambda (_run node)
                    (format "Workflow function for %s"
                            (gptel-runner-node-id node)))))
              (gptel-runner-sequence
               :id 'root :context "Root context"
               (gptel-runner-repeat-until
                :id 'cycle :max 1 :context "Repeat context"
                :until (lambda (run)
                         (> (gptel-runner-iteration run 'cycle) 0))
                :body
                (gptel-runner-agent-step
                 :id 'first :agent 'worker :prompt "First task"
                 :context (lambda (_run node)
                            (format "Step context for %s"
                                    (gptel-runner-node-id node)))))
               (gptel-runner-agent-step
                :id 'second :agent 'worker :prompt "Second task")))
            (let ((driver (gptel-runner-fake-driver-create)))
              (gptel-runner-fake-queue
               driver 'worker
               (lambda (call)
                 (setq first-prompt (gptel-runner-call-prompt call))
                 (with-temp-file (expand-file-name "AGENTS.md" workspace)
                   (insert "File context version two"))
                 '(:value "first done"))
               (lambda (call)
                 (setq second-prompt (gptel-runner-call-prompt call))
                 '(:value "second done")))
              (let ((run (gptel-runner-start
                          'context-inheritance
                          :workspace workspace :driver driver
                          :context "Run context")))
                (should (eq (gptel-runner-run-state run) 'succeeded))))
            (gptel-runner-test--assert-text-order
             first-prompt
             '("Workflow context"
               "File context version one"
               "Workflow function for first"
               "Run context"
               "Agent context"
               "Root context"
               "Repeat context"
               "Step context for first"
               "First task"))
            (gptel-runner-test--assert-text-order
             second-prompt
             '("Workflow context"
               "File context version two"
               "Workflow function for second"
               "Run context"
               "Agent context"
               "Root context"
               "Second task"))
            (should-not (string-match-p "Repeat context" second-prompt))
            (should-not (string-match-p "Step context" second-prompt)))
        (delete-directory workspace t)))))

(ert-deftest gptel-runner-context-validation-rejects-invalid-sources ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (should (equal (gptel-runner-context-file "AGENTS.md")
                     '(:file "AGENTS.md")))
      (should-error (gptel-runner-context-file 42) :type 'user-error)
      (should-error
       (gptel-runner-start
        (gptel-runner-agent-step
         :id 'work :agent 'worker :prompt "work" :context 42)
        :driver driver)
       :type 'user-error)
      (should-error
       (gptel-runner-start
        (gptel-runner-agent-step
         :id 'work :agent 'worker :prompt "work")
        :driver driver :context '(:file 42))
       :type 'user-error)
      (let ((run-count (hash-table-count gptel-runner--runs)))
        (should-error
         (gptel-runner-start
          (gptel-runner-agent-step
           :id 'missing :agent 'worker :prompt "work")
          :driver driver :context '(:file "missing-context.md"))
         :type 'user-error)
        (should (= (hash-table-count gptel-runner--runs) run-count)))
      (let ((run (gptel-runner-start
                  (gptel-runner-agent-step
                   :id 'dynamic :agent 'worker :prompt "work")
                  :driver driver :context (lambda (_run _node) 42))))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (eq (plist-get (gptel-runner-run-terminal-data run) :type)
                    'prompt))
        (should-not (gptel-runner-run-calls run))))))

(ert-deftest gptel-runner-records-ordered-decisions-with-provenance ()
  (gptel-runner-test--isolated
    (let* ((run (gptel-runner-run-create
                 :id "run-1" :state 'running :events nil :options nil
                 :blackboard (make-hash-table :test #'equal)))
           (node (gptel-runner-node-create :id 'implement))
           (call (gptel-runner-call-create
                  :id "call-1" :run run :node node :state 'running))
           (first (gptel-runner-record-decision
                   run "  Use SQLite for state.  "
                   "  It provides atomic updates.  " call))
           (second (gptel-runner-record-decision
                    run "Keep migrations reversible."))
           (decisions (gptel-runner-decisions run)))
      (should (gptel-runner-decision-memory-p run))
      (should (= (length decisions) 2))
      (should (equal (mapcar (lambda (entry) (plist-get entry :text))
                             decisions)
                     '("Use SQLite for state."
                       "Keep migrations reversible.")))
      (should (equal (plist-get first :rationale)
                     "It provides atomic updates."))
      (should (eq (plist-get first :node-id) 'implement))
      (should (equal (plist-get first :call-id) "call-1"))
      (should-not (plist-get second :node-id))
      (should (string-match-p "Use SQLite for state"
                              (gptel-runner-format-decisions run)))
      (should (string-match-p "Recorded by node: implement"
                              (gptel-runner-format-decisions run)))
      (should (= (gptel-runner-test--event-count
                  run 'decision-recorded) 2))
      (should-error (gptel-runner-record-decision run "   ")
                    :type 'user-error)
      (let* ((other-run (gptel-runner-run-create :id "other"))
             (other-call (gptel-runner-call-create :run other-run)))
         (should-error
         (gptel-runner-record-decision run "Wrong source" nil other-call)
         :type 'user-error)))))

(ert-deftest gptel-runner-record-decision-accepts-displayed-run-id ()
  (gptel-runner-test--isolated
    (let ((run (gptel-runner-run-create
                :id "run-17" :state 'running :events nil
                :blackboard (make-hash-table :test #'equal))))
      (puthash "run-17" run gptel-runner--runs)
      (gptel-runner-record-decision
       "run-17" "Use the dashboard run identifier.")
      (should (equal (plist-get (car (gptel-runner-decisions run)) :text)
                     "Use the dashboard run identifier."))
      (should-error
       (gptel-runner-record-decision "run-missing" "Cannot be stored")
       :type 'user-error))))

(ert-deftest gptel-runner-decision-memory-defaults-on-and-propagates ()
  (gptel-runner-test--isolated
    (dolist (agent '(planner implementer))
      (gptel-runner-register-agent agent :preset 'p))
    (gptel-runner-defworkflow decision-memory-default ()
      (gptel-runner-sequence
       (gptel-runner-agent-step
        :id 'plan :agent 'planner :prompt "Create a plan")
       (gptel-runner-agent-step
        :id 'implement :agent 'implementer :prompt "Implement the plan")))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'planner
       (lambda (call)
         (gptel-runner-record-decision
          (gptel-runner-call-run call)
          "Use an append-only decision log."
          "It preserves provenance." call)
         '(:value "planned")))
      (gptel-runner-fake-queue
       driver 'implementer
       (lambda (call)
         (let ((prompt (gptel-runner-call-prompt call)))
           (should (string-match-p
                    "Workflow decisions recorded by earlier stages" prompt))
           (should (string-match-p
                    "Use an append-only decision log" prompt))
           (should (string-match-p "It preserves provenance" prompt)))
         '(:value "implemented")))
      (let ((run (gptel-runner-start
                  'decision-memory-default :driver driver)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (eq (plist-get (gptel-runner-run-options run)
                               :decision-memory)
                    t))
        (should (gptel-runner-decision-memory-p run))
        (should (= (length (gptel-runner-decisions run)) 1))))))

(ert-deftest gptel-runner-decision-memory-can-be-disabled ()
  (gptel-runner-test--isolated
    (dolist (agent '(planner implementer))
      (gptel-runner-register-agent agent :preset 'p))
    (gptel-runner-defworkflow decision-memory-disabled
        (:decision-memory nil)
      (gptel-runner-sequence
       (gptel-runner-agent-step
        :id 'plan :agent 'planner :prompt "Create a plan")
       (gptel-runner-agent-step
        :id 'implement :agent 'implementer :prompt "Implement the plan")))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'planner
       (lambda (call)
         (gptel-runner-record-decision
          (gptel-runner-call-run call) "Do not propagate this." nil call)
         '(:value "planned")))
      (gptel-runner-fake-queue
       driver 'implementer
       (lambda (call)
         (should-not (string-match-p
                      "Do not propagate this"
                      (gptel-runner-call-prompt call)))
         '(:value "implemented")))
      (let ((run (gptel-runner-start
                  'decision-memory-disabled :driver driver)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should-not (gptel-runner-decision-memory-p run))
        (should (= (length (gptel-runner-decisions run)) 1))))))

(ert-deftest gptel-runner-add-decision-uses-current-worker-call ()
  (gptel-runner-test--isolated
    (let* ((run (gptel-runner-run-create
                 :id "run" :state 'running :events nil
                 :blackboard (make-hash-table :test #'equal)))
           (node (gptel-runner-node-create :id 'review))
           (call (gptel-runner-call-create
                  :id "call" :run run :node node :state 'running))
           (answers '("Prefer the smaller API" "It is easier to maintain")))
      (with-temp-buffer
        (setf (gptel-runner-call-buffer call) (current-buffer))
        (setq-local gptel-runner--call call)
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _arguments) (pop answers)))
                  ((symbol-function 'message) #'ignore))
          (call-interactively #'gptel-runner-add-decision)))
      (let ((decision (car (gptel-runner-decisions run))))
        (should (equal (plist-get decision :text)
                       "Prefer the smaller API"))
        (should (equal (plist-get decision :rationale)
                       "It is easier to maintain"))
        (should (eq (plist-get decision :node-id) 'review))
        (should (equal (plist-get decision :call-id) "call"))))))

(ert-deftest gptel-runner-tool-observations-update-call-state ()
  (let* ((run (gptel-runner-run-create :id "run" :events nil))
         (node (gptel-runner-node-create :id 'work))
         (call (gptel-runner-call-create
                :id "call" :run run :node node :state 'running)))
    (gptel-runner--call-observe
     call 0 'waiting-tool '("AskUserQuestion"))
    (should (eq (gptel-runner-call-state call) 'waiting-tool))
    (should (equal (gptel-runner-call-tool-names call)
                   '("AskUserQuestion")))
    (gptel-runner--call-observe call 0 'waiting-confirmation nil)
    (should (eq (gptel-runner-call-state call) 'waiting-confirmation))
    (gptel-runner--call-observe call 0 'waiting-tool '("AskUserQuestion"))
    (gptel-runner--call-observe call 0 'tool-results nil)
    (should (eq (gptel-runner-call-state call) 'running))
    (should-not (gptel-runner-call-tool-names call))
    (should (equal (mapcar #'gptel-runner-event-type
                           (gptel-runner-run-events run))
                   '(waiting-tool waiting-confirmation waiting-tool
                     tool-results)))))

(ert-deftest gptel-runner-simple-handoff-success-and-callback-once ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create))
          (callbacks 0))
      (gptel-runner-fake-queue
       driver 'worker '(:status success :value "done" :duplicate t))
      (let ((run (gptel-runner-start
                  (gptel-runner-test--step 'work 'worker 'report)
                  :goal "goal" :workspace default-directory :driver driver
                  :callback (lambda (_run) (cl-incf callbacks)))))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'report) "done"))
        (should (= callbacks 1))
        (should (= (length (gptel-runner-run-calls run)) 1))
        (should (= (gptel-runner-test--event-count run 'run-completed) 1))))))

(ert-deftest gptel-runner-extend-resumes-the-question-without-replaying-steps ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'author)
    (gptel-runner-register-agent 'editor)
    (let ((driver (gptel-runner-fake-driver-create)) (checks 0))
      (gptel-runner-fake-queue driver 'author '(:value "original") '(:value "details"))
      (gptel-runner-fake-queue driver 'editor
                               '(:status follow-up :value "Which version?")
                               '(:value "complete"))
      (let* ((run (gptel-runner-start
                   (gptel-runner-sequence
                    (gptel-runner-sequence
                     (gptel-runner-test--step 'draft 'author 'draft)
                     (gptel-runner-elisp-step
                      :function (lambda (_run _node) (cl-incf checks))))
                    (gptel-runner-test--step 'edit 'editor 'final))
                   :driver driver :max-calls 2)))
        (should (eq 'failed (gptel-runner-run-state run)))
        (gptel-runner--validate-discussions run)
        (gptel-runner-extend run :additional-calls 2)
        (let ((calls (gptel-runner-fake-driver-starts driver)))
          (should (equal (mapcar (lambda (c) (gptel-runner-node-id (gptel-runner-call-node c)))
                                 calls)
                         '(draft edit draft edit)))
          (should (string-search "Which version?" (gptel-runner-call-prompt (nth 2 calls))))
          (should (string-search "details" (gptel-runner-call-prompt (nth 3 calls)))))
        (should (eq 'succeeded (gptel-runner-run-state run)))
        (should (= checks 1))
        (should (equal "original" (gptel-runner-get run 'draft)))
        (should (equal "complete" (gptel-runner-get run 'final)))))))

(ert-deftest gptel-runner-continue-adds-context-to-unfinished-question ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'author)
    (gptel-runner-register-agent 'editor)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'author '(:value "original") '(:value "details"))
      (gptel-runner-fake-queue driver 'editor
                               '(:status follow-up :value "Which version?")
                               '(:value "complete"))
      (let ((run (gptel-runner-start
                  (gptel-runner-sequence
                   (gptel-runner-test--step 'draft 'author 'draft)
                   (gptel-runner-test--step 'edit 'editor 'final))
                  :driver driver :max-calls 2 :goal "Edit")))
        (should (eq 'failed (gptel-runner-run-state run)))
        (gptel-runner-continue run "Edit the release notes" :additional-calls 2
                               :context '("Version 2" "Skip the appendix"))
        (should (eq 'succeeded (gptel-runner-run-state run)))
        (let ((calls (gptel-runner-fake-driver-starts driver)))
          (gptel-runner-test--assert-text-order
           (gptel-runner-call-prompt (nth 2 calls))
           '("Version 2" "Skip the appendix" "Which version?" "Edit the release notes")))
        (should (equal "original" (gptel-runner-get run 'draft)))))))

(ert-deftest gptel-runner-empty-output-is-repaired-before-handoff ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'planner :preset 'p)
    (gptel-runner-register-agent 'implementer :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'planner '(:value " \n\t") '(:value "repaired plan"))
      (gptel-runner-fake-queue
       driver 'implementer
       (lambda (call)
         (should (string-match-p "repaired plan"
                                 (gptel-runner-call-prompt call)))
         '(:value "implemented")))
      (let* ((root
              (gptel-runner-sequence
               (gptel-runner-agent-step
                :id 'plan :agent 'planner :prompt "Create the plan"
                :save-as 'plan)
               (gptel-runner-agent-step
                :id 'implement :agent 'implementer
                :prompt (lambda (run _node)
                          (format "Implement this: %s"
                                  (gptel-runner-get run 'plan))))))
             (run (gptel-runner-start root :goal "ship" :driver driver))
             (calls (gptel-runner-run-calls run)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'plan) "repaired plan"))
        (should (= (length calls) 3))
        (should (eq (gptel-runner-call-state (nth 0 calls)) 'failed))
        (should (gptel-runner--empty-output-error-p
                 (gptel-runner-call-error (nth 0 calls))))
        (should (gptel-runner-call-repair-p (nth 1 calls)))
        (should (string-match-p "Original task:\nCreate the plan"
                                (gptel-runner-call-prompt (nth 1 calls))))
        (should (= (gptel-runner-test--event-count
                    run 'output-repair-started) 1))))))

(ert-deftest gptel-runner-second-empty-output-fails-before-next-node ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'planner :preset 'p)
    (gptel-runner-register-agent 'implementer :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'planner '(:value nil) '(:value "  "))
      (gptel-runner-fake-queue driver 'implementer '(:value "must not run"))
      (let* ((root
              (gptel-runner-sequence
               (gptel-runner-agent-step
                :id 'plan :agent 'planner :prompt "Create the plan"
                :save-as 'plan :retries 3)
               (gptel-runner-test--step 'implement 'implementer)))
             (run (gptel-runner-start root :driver driver))
             (calls (gptel-runner-run-calls run)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should-not (gptel-runner-get run 'plan))
        (should (= (length calls) 2))
        (should (cl-every (lambda (call)
                            (eq (gptel-runner-call-state call) 'failed))
                          calls))
        (should (eq (gethash 'implement
                             (gptel-runner-run-node-states run))
                    'skipped))
        (should (= (gptel-runner-test--event-count
                    run 'output-repair-started) 1))
        (should (= (gptel-runner-test--event-count
                    run 'agent-step-retry) 0))))))

(ert-deftest gptel-runner-preflight-validation ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'writer :preset 'p :workspace-mode 'write)
    (gptel-runner-register-agent 'reader :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (should-error
       (gptel-runner-start (gptel-runner-test--step 'write 'writer 'x)
                           :driver driver :workspace default-directory))
      (let ((duplicate
             (gptel-runner-sequence
              (gptel-runner-test--step 'same 'reader 'a)
              (gptel-runner-test--step 'same 'reader 'b))))
        (should-error (gptel-runner-start duplicate :driver driver)))
      (let ((collision
             (gptel-runner-parallel
              (gptel-runner-test--step 'a 'reader 'same-key)
              (gptel-runner-test--step 'b 'reader 'same-key))))
        (should-error (gptel-runner-start collision :driver driver))))))

(ert-deftest gptel-runner-transient-request-retries-one-call ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent
     'worker :preset 'p
     :retry-policy (gptel-runner-retry-policy-create
                    :max-retries 2 :base-delay 0 :jitter 0))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'worker
       '(:status transient :value "busy" :metadata (:http-status 503))
       '(:status success :value "ok"))
      (let ((run (gptel-runner-start
                  (gptel-runner-test--step 'work 'worker 'result)
                  :driver driver :max-requests 3)))
        (should (eq (gptel-runner-test--wait run) 'succeeded))
        (should (= (length (gptel-runner-run-calls run)) 1))
        (should (= (gptel-runner-budget-requests
                    (gptel-runner-run-budget run)) 2))
        (should (= (gptel-runner-call-request-attempt
                    (car (gptel-runner-run-calls run))) 2))))))

(ert-deftest gptel-runner-retryable-protocol-errors-respect-retry-policy ()
  (dolist (recover '(t nil))
    (gptel-runner-test--isolated
      (gptel-runner-register-agent
       'worker :preset 'p
       :retry-policy (gptel-runner-retry-policy-create
                      :max-retries 1 :base-delay 0 :jitter 0))
      (let* ((driver (gptel-runner-fake-driver-create))
             (incomplete '(:status transient :value "Missing tool calls"
                           :metadata (:http-status 200 :retryable t))))
        (gptel-runner-fake-queue
         driver 'worker incomplete
         (if recover '(:value "complete proposal") incomplete)
         '(:value "report"))
        (let ((run (gptel-runner-start
                    (gptel-runner-sequence
                     (gptel-runner-test--step 'proposal 'worker 'proposal)
                     (gptel-runner-test--step 'report 'worker 'report))
                    :driver driver)))
          (should (eq (gptel-runner-test--wait run)
                      (if recover 'succeeded 'failed)))
          (should (= (length (gptel-runner-run-calls run))
                     (if recover 2 1)))
          (should (= (length (gptel-runner-fake-driver-starts driver))
                     (if recover 3 2)))
          (should (equal (gptel-runner-get run 'proposal)
                         (and recover "complete proposal")))
          (should (equal (gptel-runner-get run 'report)
                         (and recover "report"))))))))

(ert-deftest gptel-runner-exhausted-stream-retries-offer-checkpoint-recovery ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent
     'reader :retry-policy (gptel-runner-retry-policy-create
                            :max-retries 1 :base-delay 0 :jitter 0))
    (let* ((gptel-runner-snapshot-directory (make-temp-file "runner-recovery-" t))
           (gptel-runner-dashboard-columns '(state))
           (driver (gptel-runner-fake-driver-create))
           (failure '(:status transient :value "Interrupted"
                      :metadata (:http-status 200 :retryable t :curl-exit-code 92
                                 :summary "Stream interrupted (curl 92)"))))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow stream-recovery (:persist t)
              (gptel-runner-finalize
               :id 'delivery :max-duration 30 :max-requests 3 :max-calls 1
               :body (gptel-runner-sequence
                      :id 'work
                      (gptel-runner-test--step 'first 'reader 'evidence)
                      (gptel-runner-test--step 'plan 'reader 'proposal)
                      (gptel-runner-test--step 'implement 'reader 'result))
               :finally (gptel-runner-test--step 'report 'reader 'record)))
            (gptel-runner-fake-queue driver 'reader '(:value "original")
                                     failure failure '(:value "failure report"))
            (let* ((run (gptel-runner-start 'stream-recovery :driver driver))
                   (call (cadr (gptel-runner-run-calls run))))
              (should (string-search "Retry 2/2" (gptel-runner-ui--call-state call)))
              (should (eq (gptel-runner-test--wait run) 'failed))
              (should (string-search "curl 92" (gptel-runner-ui--call-state call)))
              (should (eq (gptel-runner-node-state run 'implement) 'skipped))
              (should (equal (gptel-runner-get run 'record) "failure report"))
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (let ((file (gptel-runner-run-snapshot-file run)))
                (gptel-runner-forget-run run)
                (setq run (gptel-runner-load-run file nil driver)))
              (should (string-search "? t" (aref (cadr (gptel-runner-ui--run-entry run)) 0)))
              (should (equal 92 (plist-get (plist-get (gptel-runner-node-error run 'plan)
                                                       :metadata) :curl-exit-code)))
              (gptel-runner-fake-queue driver 'reader '(:value "recovered")
                                       '(:value "done") '(:value "success report"))
              (gptel-runner-retry run)
              (should (eq (gptel-runner-run-state run) 'succeeded))
              (should (equal (gptel-runner-get run 'evidence) "original"))
              (should (equal (gptel-runner-get run 'proposal) "recovered"))
              (should (equal (gptel-runner-get run 'result) "done"))
              (should (equal (gptel-runner-get run 'record) "success report"))
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))))
        (delete-directory gptel-runner-snapshot-directory t)))))

(ert-deftest gptel-runner-cancellation-during-backoff-stops-retry ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent
     'worker :preset 'p
     :retry-policy (gptel-runner-retry-policy-create
                    :max-retries 2 :base-delay 0.1 :jitter 0))
    (let ((driver (gptel-runner-fake-driver-create)) (callbacks 0))
      (gptel-runner-fake-queue
       driver 'worker
       '(:status transient :metadata (:http-status 503))
       '(:status success :value "late retry"))
      (let ((run (gptel-runner-start
                  (gptel-runner-test--step 'work 'worker)
                  :driver driver
                  :callback (lambda (_run) (cl-incf callbacks)))))
        (should (eq (gptel-runner-call-state
                     (car (gptel-runner-run-calls run))) 'retry-wait))
        (gptel-runner-abort-run run)
        (sleep-for 0.15)
        (should (eq (gptel-runner-run-state run) 'cancelled))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 1))
        (should (= callbacks 1))))))

(ert-deftest gptel-runner-late-callback-after-cancellation-is-ignored ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)) (callbacks 0))
      (gptel-runner-fake-queue
       driver 'worker '(:status success :value "too late" :delay 0.05 :late t))
      (let* ((run (gptel-runner-start
                   (gptel-runner-test--step 'work 'worker 'result)
                   :driver driver :callback (lambda (_run) (cl-incf callbacks))))
             (call (car (gptel-runner-run-calls run))))
        (gptel-runner-abort-call call)
        (sleep-for 0.08)
        (should (eq (gptel-runner-run-state run) 'cancelled))
        (should (eq (gptel-runner-call-state call) 'cancelled))
        (should-not (gptel-runner-get run 'result))
        (should (= callbacks 1))))))

(defun gptel-runner-test--review-flow ()
  "Return the standard implementation/review repeat used in tests."
  (gptel-runner-repeat-until
   :id 'cycle :max 5
   :until (lambda (run)
            (eq (plist-get (gptel-runner-get run 'review) :verdict) 'pass))
   :stop-when (lambda (run)
                (eq (plist-get (gptel-runner-get run 'review) :verdict)
                    'blocked))
   :progress-key #'gptel-runner-review-progress-key
   :body
   (gptel-runner-sequence
    (gptel-runner-test--step 'implement 'implementer 'implementation)
    (gptel-runner-agent-step :id 'review :agent 'reviewer :prompt "review"
                             :save-as 'review :repair-invalid t))))

(defun gptel-runner-test--register-review-agents ()
  "Register standard implementer and reviewer test agents."
  (gptel-runner-register-agent 'implementer :preset 'p :workspace-mode 'write)
  (gptel-runner-register-agent
   'reviewer :preset 'p :schema gptel-runner-review-schema
   :parser #'gptel-runner-parse-review :validator #'gptel-runner-valid-review-p))

(ert-deftest gptel-runner-review-revise-then-pass ()
  (gptel-runner-test--isolated
    (gptel-runner-test--register-review-agents)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'implementer
                               '(:value "first") '(:value "revision"))
      (gptel-runner-fake-queue
       driver 'reviewer
       '(:value "{\"verdict\":\"revise\",\"summary\":\"fix\",\"issues\":[{\"severity\":\"error\",\"message\":\"x\"}]}")
       '(:value "{\"verdict\":\"pass\",\"summary\":\"ok\",\"issues\":[]}"))
      (let ((run (gptel-runner-start
                  (gptel-runner-test--review-flow) :driver driver
                  :workspace default-directory :allow-writes t)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (gptel-runner-iteration run 'cycle) 2))
        (should (= (length (gptel-runner-run-calls run)) 4))
        (should (eq (plist-get (gptel-runner-get run 'review) :verdict)
                    'pass))))))

(ert-deftest gptel-runner-review-blocked-stops-before-reimplementation ()
  (gptel-runner-test--isolated
    (gptel-runner-test--register-review-agents)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'implementer '(:value "first"))
      (gptel-runner-fake-queue
       driver 'reviewer
       '(:value "{\"verdict\":\"blocked\",\"summary\":\"needs user\",\"issues\":[]}"))
      (let ((run (gptel-runner-start
                  (gptel-runner-test--review-flow) :driver driver
                  :allow-writes t)))
        (should (eq (gptel-runner-run-state run) 'blocked))
        (should (= (length (gptel-runner-run-calls run)) 2))))))

(ert-deftest gptel-runner-review-repair-once ()
  (gptel-runner-test--isolated
    (gptel-runner-test--register-review-agents)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'implementer '(:value "first"))
      (gptel-runner-fake-queue
       driver 'reviewer '(:value "not json")
       '(:value "{\"verdict\":\"pass\",\"summary\":\"fixed\",\"issues\":[]}"))
      (let ((run (gptel-runner-start (gptel-runner-test--review-flow)
                                     :driver driver :allow-writes t)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (length (gptel-runner-run-calls run)) 3))
        (should (= (gptel-runner-test--event-count
                    run 'output-repair-started) 1))))))

(ert-deftest gptel-runner-review-second-malformed-fails-safe ()
  (gptel-runner-test--isolated
    (gptel-runner-test--register-review-agents)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'implementer '(:value "first"))
      (gptel-runner-fake-queue driver 'reviewer
                               '(:value "bad") '(:value "still bad"))
      (let ((run (gptel-runner-start (gptel-runner-test--review-flow)
                                     :driver driver :allow-writes t)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should-not (eq (plist-get (gptel-runner-get run 'review) :verdict)
                        'pass))))))

(ert-deftest gptel-runner-identical-progress-stalls ()
  (gptel-runner-test--isolated
    (gptel-runner-test--register-review-agents)
    (let ((driver (gptel-runner-fake-driver-create))
          (review "{\"verdict\":\"revise\",\"summary\":\"same\",\"issues\":[{\"severity\":\"error\",\"message\":\"same\"}]}"))
      (gptel-runner-fake-queue driver 'implementer '(:value "a") '(:value "b"))
      (gptel-runner-fake-queue driver 'reviewer
                               (list :value review) (list :value review))
      (let ((run (gptel-runner-start (gptel-runner-test--review-flow)
                                     :driver driver :allow-writes t)))
        (should (eq (gptel-runner-run-state run) 'stalled))
        (should (= (gptel-runner-iteration run 'cycle) 2))))))

(ert-deftest gptel-runner-review-diff-progress-in-linked-worktree ()
  (skip-unless (executable-find "git"))
  (gptel-runner-test--isolated
    (let* ((temp (make-temp-file "runner-review-diff-" t))
           (process-environment
            (append (list (concat "GIT_CONFIG_GLOBAL=" null-device)
                          (concat "GIT_CEILING_DIRECTORIES=" (file-truename temp))
                          "GIT_CONFIG_NOSYSTEM=1")
                    (seq-remove (lambda (entry) (string-prefix-p "GIT_" entry))
                                process-environment)))
           (primary (expand-file-name "primary/" temp))
           (linked (expand-file-name "linked/" temp))
           (workspace (expand-file-name "src/" linked)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "src" primary) t)
            (let ((default-directory primary))
              (should-not (gptel-runner-workspace-diff-key
                           (gptel-runner-run-create :workspace primary)))
              (cl-flet ((git (&rest args)
                          (should (zerop (apply #'process-file "git" nil nil nil
                                                args)))))
                (git "init" "-q")
                (with-temp-file "src/tracked" (insert "original\n"))
                (git "add" "src/tracked")
                (git "-c" "user.name=Runner" "-c" "user.email=runner@example.org"
                     "commit" "--no-gpg-sign" "-qm" "Initial")
                (git "worktree" "add" "-q" "--detach" linked)))
            (let* ((clean (gptel-runner-workspace-diff-key
                           (gptel-runner-run-create :workspace linked)))
                   (run (gptel-runner-start
                         (gptel-runner-repeat-until
                          :id 'cycle :max 4
                          :progress-key #'gptel-runner-review-diff-progress-key
                          :body (gptel-runner-elisp-step
                                 :workspace-mode 'write
                                 :function
                                 (lambda (run _node)
                                   (when (= 1 (gptel-runner-iteration run 'cycle))
                                     (with-temp-file "tracked" (insert "edited\n"))))))
                         :workspace workspace :allow-writes t
                         :inputs '((review :verdict revise :summary "same"
                                           :issues nil))))
                   (edited (gptel-runner-workspace-diff-key run)))
              (should (stringp clean))
              (should (stringp edited))
              (should-not (equal clean edited))
              (should (eq (gptel-runner-run-state run) 'stalled))
              (should (= (gptel-runner-iteration run 'cycle) 3))))
        (delete-directory temp t)))))

(ert-deftest gptel-runner-review-loop-observes-node-workspace-progress ()
  (skip-unless (executable-find "git"))
  (gptel-runner-test--isolated
    (let* ((workspace (make-temp-file "gptel-runner-review-loop-" t))
           (repository (expand-file-name "component" workspace)))
      (unwind-protect
          (progn
            (should (zerop (process-file "git" nil nil nil "init" "-q" repository)))
            (let* ((body
                    (gptel-runner-elisp-step
                     :workspace "component" :workspace-mode 'write
                     :save-as 'review
                     :function
                     (lambda (run _node)
                       (let ((iteration (gptel-runner-iteration run 'cycle)))
                         (when (< iteration 2)
                           (with-temp-file "draft"
                             (insert (number-to-string iteration)))))
                       '(:verdict revise :summary "same" :issues nil))))
                   (run (gptel-runner-start
                         (gptel-runner-repeat-until
                          :id 'cycle :max 4 :body body
                          :progress-key #'gptel-runner-review-diff-progress-key)
                         :workspace workspace :allow-writes t)))
              ;; The second edit advances the loop despite the same review.
              ;; The third iteration changes neither the review nor the file.
              (should (eq (gptel-runner-run-state run) 'stalled))
              (should (= (gptel-runner-iteration run 'cycle) 3))))
        (delete-directory workspace t)))))

(ert-deftest gptel-runner-parallel-obeys-concurrency-and-synthesizes ()
  (gptel-runner-test--isolated
    (dolist (agent '(a b c synth)) (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create)))
      (dolist (agent '(a b c))
        (gptel-runner-fake-queue driver agent '(:manual t)))
      (gptel-runner-fake-queue driver 'synth '(:value "decision"))
      (let* ((root
              (gptel-runner-sequence
               (gptel-runner-parallel
                :id 'fanout
                (gptel-runner-test--step 'a 'a 'a)
                (gptel-runner-test--step 'b 'b 'b)
                (gptel-runner-test--step 'c 'c 'c))
               (gptel-runner-test--step 'synth 'synth 'decision)))
             (run (gptel-runner-start root :driver driver :max-concurrency 2)))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 2))
        (gptel-runner-fake-release driver (nth 0 (gptel-runner-run-calls run))
                                   '(:value "A"))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 3))
        (gptel-runner-fake-release driver (nth 1 (gptel-runner-run-calls run))
                                   '(:value "B"))
        (gptel-runner-fake-release driver (nth 2 (gptel-runner-run-calls run))
                                   '(:value "C"))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'decision) "decision"))
        (should (= (gptel-runner-fake-driver-max-active driver) 2))))))

(ert-deftest gptel-runner-parallel-policies ()
  (gptel-runner-test--isolated
    (dolist (agent '(a b c)) (gptel-runner-register-agent agent :preset 'p))
    (dolist (case '((fail-fast nil failed) (collect nil succeeded)
                    (minimum-successes 2 succeeded)
                    (minimum-successes 3 failed)))
      (let ((driver (gptel-runner-fake-driver-create)))
        (gptel-runner-fake-queue driver 'a '(:value "a"))
        (gptel-runner-fake-queue driver 'b '(:status permanent :value "no"))
        (gptel-runner-fake-queue driver 'c '(:value "c"))
        (let* ((policy (nth 0 case)) (minimum (nth 1 case))
               (expected (nth 2 case))
               (args (append (list :id (intern (format "p-%s-%s" policy minimum))
                                   :policy policy)
                             (and minimum (list :minimum-successes minimum))
                             (list (gptel-runner-test--step
                                    (make-symbol "a") 'a 'a)
                                   (gptel-runner-test--step
                                    (make-symbol "b") 'b 'b)
                                   (gptel-runner-test--step
                                    (make-symbol "c") 'c 'c))))
               (run (gptel-runner-start
                     (apply #'gptel-runner-parallel args)
                     :driver driver :max-concurrency 3)))
          (should (eq (gptel-runner-run-state run) expected)))))))

(ert-deftest gptel-runner-shared-workspace-writers-never-overlap ()
  (gptel-runner-test--isolated
    (dolist (agent '(a b))
      (gptel-runner-register-agent agent :preset 'p :workspace-mode 'write))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'a '(:manual t))
      (gptel-runner-fake-queue driver 'b '(:manual t))
      (let* ((run
              (gptel-runner-start
               (gptel-runner-parallel
                (gptel-runner-test--step 'a 'a 'a)
                (gptel-runner-test--step 'b 'b 'b))
               :driver driver :max-concurrency 2 :allow-writes t))
             (first (car (gptel-runner-run-calls run))))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 1))
        (gptel-runner-fake-release driver first '(:value "a"))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 2))
        (gptel-runner-fake-release driver (cadr (gptel-runner-run-calls run))
                                   '(:value "b"))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (gptel-runner-fake-driver-max-active driver) 1))))))

(ert-deftest gptel-runner-budget-validates-counts-before-registering-run ()
  (gptel-runner-test--isolated
    (dolist (key '(:max-requests :max-calls))
      (dolist (value '(-1 0.5 "3" t 1.0e+INF))
        (let ((workflow (gptel-runner-workflow-create
                         :options (list key value) :root (gptel-runner-sequence))))
          (should-error (gptel-runner-start workflow) :type 'user-error)
          (should-error (gptel-runner-start (gptel-runner-sequence) key value)
                        :type 'user-error))))
    (should-not (gptel-runner-list-runs))
    (should (eq (gptel-runner-run-state
                 (gptel-runner-start (gptel-runner-sequence)
                                     :max-requests 0 :max-calls 0))
                'succeeded))))

(ert-deftest gptel-runner-budget-invalid-extension-preserves-live-deadline ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:manual t))
      (let* ((run (gptel-runner-start (gptel-runner-test--step 'work 'worker)
                                      :driver driver :max-duration 30 :max-calls 1))
             (timer (gptel-runner-run-duration-timer run)))
        (unwind-protect
            (progn
              (should-error (gptel-runner-extend run :additional-calls 2
                                                 :additional-duration 1.0e+INF)
                            :type 'user-error)
              (should (eq timer (gptel-runner-run-duration-timer run)))
              (should (= (gptel-runner-budget-max-calls (gptel-runner-run-budget run)) 1))
              (should-not (gptel-runner-run-extension-context run)))
          (gptel-runner-abort-run run))))))

(ert-deftest gptel-runner-budget-failures-terminalize-once ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)) (callbacks 0))
      (gptel-runner-fake-queue driver 'worker '(:value "one"))
      (let ((run (gptel-runner-start
                  (gptel-runner-sequence
                   (gptel-runner-test--step 'one 'worker)
                   (gptel-runner-test--step 'two 'worker))
                  :driver driver :max-calls 1
                  :callback (lambda (_run) (cl-incf callbacks)))))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (= callbacks 1))))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:manual t))
      (let ((run (gptel-runner-start
                  (gptel-runner-test--step 'slow 'worker)
                  :driver driver :max-duration 0.02)))
        (should (eq (gptel-runner-test--wait run) 'failed))
        (should (= (gptel-runner-test--event-count run 'run-failed) 1))))
    (gptel-runner-register-agent
     'retrying :preset 'p
     :retry-policy (gptel-runner-retry-policy-create
                    :max-retries 2 :base-delay 0 :jitter 0))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'retrying '(:status transient :metadata (:http-status 503)))
      (let ((run (gptel-runner-start
                  (gptel-runner-test--step 'retry 'retrying)
                  :driver driver :max-requests 1)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (eq (plist-get
                     (gptel-runner-call-error
                      (car (gptel-runner-run-calls run))) :type)
                    'budget))))))

(ert-deftest gptel-runner-extend-requires-every-budget-at-limit ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'worker '(:value "first") '(:value "second"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-sequence
               :id 'pipeline
               (gptel-runner-test--step 'first 'worker)
               (gptel-runner-test--step 'second 'worker 'result))
              :driver driver :max-calls 1 :max-requests 1)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (let ((error
               (should-error
                (gptel-runner-extend run :additional-calls 1)
                :type 'user-error)))
          (should (string-match-p ":additional-requests"
                                  (error-message-string error))))
        (should-not (gptel-runner-run-extension-context run))
        (gptel-runner-extend
         run :additional-calls 1 :additional-requests 1)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'result) "second"))))))

(ert-deftest gptel-runner-extend-provider-failure-at-last-call-or-request ()
  (dolist (case '((permanent (:max-calls 1) (:additional-calls 1))
                  (permanent (:max-requests 1) (:additional-requests 1))
                  (permanent (:max-calls 1 :max-requests 1)
                             (:additional-calls 1 :additional-requests 1))
                  (transient (:max-calls 1) (:additional-calls 1))))
    (ert-info ((format "Failure and limits: %S" case))
      (gptel-runner-test--isolated
        (gptel-runner-register-agent
         'worker :retry-policy (gptel-runner-retry-policy-create :max-retries 0))
        (let ((driver (gptel-runner-fake-driver-create)))
          (gptel-runner-fake-queue driver 'worker
                                   (list :status (car case) :value "offline")
                                   '(:value "done"))
          (let* ((run (apply #'gptel-runner-start
                             (gptel-runner-test--step 'work 'worker 'answer)
                             :driver driver (cadr case)))
                 (budget (gptel-runner-run-budget run))
                 (failure (gptel-runner-run-terminal-data run)))
            (should (memq (plist-get failure :type) '(permanent request-error)))
            (should-error (gptel-runner-retry run) :type 'user-error)
            (cl-letf (((symbol-function 'gptel-runner-ui--run-at-point)
                       (lambda () run)))
              (should (gptel-runner-ui--extendable-run-at-point-p)))
            (when (and (gptel-runner-budget-max-calls budget)
                       (gptel-runner-budget-max-requests budget))
              (should-error (gptel-runner-extend run :additional-calls 1)
                            :type 'user-error)
              (should (= (gptel-runner-budget-max-calls budget) 1)))
            (should (equal (gptel-runner-run-terminal-data run) failure))
            (apply #'gptel-runner-extend run (nth 2 case))
            (should (eq (gptel-runner-run-state run) 'succeeded))
            (should (equal (gptel-runner-get run 'answer) "done"))
            (should (= (gptel-runner-budget-calls budget) 2))
            (should (= (gptel-runner-budget-requests budget) 2))))))))

(ert-deftest gptel-runner-extend-rejects-unrelated-failures ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:status permanent) '(:value "ok"))
      (let ((run (gptel-runner-start (gptel-runner-test--step 'work 'worker)
                                     :driver driver :max-calls 2)))
        (should-error (gptel-runner-extend run :additional-calls 1) :type 'user-error)
        (gptel-runner-retry run)
        (should (eq (gptel-runner-run-state run) 'succeeded))))
    (let* ((fail t)
           (run (gptel-runner-start
                 (gptel-runner-elisp-step
                  :function (lambda (_run _node) (when fail (error "local failure"))))
                 :max-calls 0 :max-requests 0)))
      (should-error (gptel-runner-extend run :additional-calls 1 :additional-requests 1)
                    :type 'user-error)
      (setq fail nil)
      (gptel-runner-retry run)
      (should (eq (gptel-runner-run-state run) 'succeeded)))))

(ert-deftest gptel-runner-extend-running-run-without-restarting-work ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'worker '(:manual t :value "first") '(:value "second"))
      (let* ((run
              (gptel-runner-start
               (gptel-runner-sequence
                :id 'pipeline
                (gptel-runner-test--step 'first 'worker 'first-result)
                (gptel-runner-test--step 'second 'worker 'second-result))
               :driver driver :max-calls 1 :max-requests 1))
             (active (car (gptel-runner-run-calls run)))
             (generation (gptel-runner-run-generation run)))
        (should (eq (gptel-runner-run-state run) 'running))
        (gptel-runner-extend
         run :additional-calls 1 :additional-requests 1)
        (should (eq (gptel-runner-run-state run) 'running))
        (should (= (gptel-runner-run-generation run) generation))
        (should (eq (car (gptel-runner-run-active-calls run)) active))
        (should (= (length (gptel-runner-run-calls run)) 1))
        (should (= (gptel-runner-budget-max-calls
                    (gptel-runner-run-budget run)) 2))
        (should (= (gptel-runner-budget-max-requests
                    (gptel-runner-run-budget run)) 2))
        (should
         (equal (gptel-runner-run-extension-context run)
                '(:kind run :additional-requests 1 :additional-calls 1)))
        (gptel-runner-fake-release driver active)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (length (gptel-runner-run-calls run)) 2))
        (should (equal (gptel-runner-get run 'first-result) "first"))
        (should (equal (gptel-runner-get run 'second-result) "second"))
        (should (= (gptel-runner-test--event-count run 'run-extended) 1))
        (let ((event
               (cl-find-if
                (lambda (candidate)
                  (eq (gptel-runner-event-type candidate) 'run-extended))
                (gptel-runner-run-events run))))
          (should (eq (plist-get (gptel-runner-event-data event)
                                 :previous-state)
                      'running))
          (should (plist-member (gptel-runner-event-data event)
                                :restarted))
          (should-not (plist-get (gptel-runner-event-data event)
                                 :restarted)))))))

(ert-deftest gptel-runner-extend-running-duration-replaces-deadline ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:manual t :value "done"))
      (let* ((run
              (gptel-runner-start
               (gptel-runner-test--step 'slow 'worker 'result)
               :driver driver :max-duration 0.05))
             (call (car (gptel-runner-run-calls run)))
             (old-timer (gptel-runner-run-duration-timer run)))
        (accept-process-output nil 0.02)
        (gptel-runner-extend run :additional-duration 0.2)
        (should (eq (gptel-runner-run-state run) 'running))
        (should-not (eq old-timer (gptel-runner-run-duration-timer run)))
        (should (> (gptel-runner-run-duration-remaining run) 0.2))
        ;; Let the original deadline pass; only the replacement may expire.
        (accept-process-output nil 0.05)
        (should (eq (gptel-runner-run-state run) 'running))
        (gptel-runner-fake-release driver call)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'result) "done"))))))

(ert-deftest gptel-runner-extend-paused-run-without-resuming-it ()
  (let* ((callback (lambda (_run)))
         (run
          (gptel-runner-run-create
           :id "paused-run" :state 'paused :events nil
           :budget (gptel-runner-budget-create
                    :max-calls 2 :max-duration 10)
           :duration-remaining 4
           :extension-context '(:kind run :additional-calls 2)
           :options '(:max-calls 2 :max-duration 10))))
    (gptel-runner-extend
     run :additional-calls 3 :additional-duration 2 :callback callback)
    (should (eq (gptel-runner-run-state run) 'paused))
    (should-not (gptel-runner-run-duration-timer run))
    (should (= (gptel-runner-budget-max-calls
                (gptel-runner-run-budget run)) 5))
    (should (= (gptel-runner-budget-max-duration
                (gptel-runner-run-budget run)) 12))
    (should (= (gptel-runner-run-duration-remaining run) 6))
    (should (eq (gptel-runner-run-callback run) callback))
    (should
     (equal (gptel-runner-run-extension-context run)
            '(:kind run :additional-calls 5 :additional-duration 2)))))

(ert-deftest gptel-runner-extend-live-run-requires-a-finite-budget ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:manual t))
      (let ((run (gptel-runner-start
                  (gptel-runner-test--step 'work 'worker)
                  :driver driver)))
        (should-error (gptel-runner-extend run :additional-calls 1)
                      :type 'user-error)
        (should (eq (gptel-runner-run-state run) 'running))
        (gptel-runner-abort-run run)))))

(ert-deftest gptel-runner-repeat-iteration-budget-is-distinct ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:value "a") '(:value "b"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-repeat-until
               :id 'bounded :max 2 :until (lambda (_run) nil)
               :body (gptel-runner-test--step 'work 'worker))
              :driver driver :max-requests 10 :max-calls 10)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (= (gptel-runner-iteration run 'bounded) 2))
        (should (= (gptel-runner-budget-calls
                    (gptel-runner-run-budget run)) 2))))))

(ert-deftest gptel-runner-repeat-collects-history-for-downstream-node ()
  (gptel-runner-test--isolated
    (dolist (agent '(writer reviewer summarizer))
      (gptel-runner-register-agent agent :preset 'p))
    (let* ((driver (gptel-runner-fake-driver-create))
           (expected
            '((:iteration 1
               :values ((implementation . "first draft")
                        (review . "revise")))
              (:iteration 2
               :values ((implementation . "revised draft")
                        (review . "pass")))))
           observed-history)
      (gptel-runner-fake-queue
       driver 'writer '(:value "first draft") '(:value "revised draft"))
      (gptel-runner-fake-queue
       driver 'reviewer '(:value "revise") '(:value "pass"))
      (gptel-runner-fake-queue driver 'summarizer '(:value "final document"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-sequence
               (gptel-runner-repeat-until
                :id 'revision-cycle
                :max 3
                :until (lambda (current-run)
                         (equal (gptel-runner-get current-run 'review)
                                "pass"))
                :collect-keys '(implementation review)
                :save-history-as 'revision-history
                :body
                (gptel-runner-sequence
                 (gptel-runner-test--step
                  'write 'writer 'implementation)
                 (gptel-runner-test--step 'review 'reviewer 'review)))
               (gptel-runner-agent-step
                :id 'summarize
                :agent 'summarizer
                :prompt (lambda (current-run _node)
                          (setq observed-history
                                (gptel-runner-get
                                 current-run 'revision-history))
                          (format "Summarize: %S" observed-history))
                :save-as 'final-document))
              :driver driver)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal observed-history expected))
        (should (equal (gptel-runner-get run 'revision-history) expected))
        (should (equal (gptel-runner-get run 'implementation)
                       "revised draft"))
        (should (equal (gptel-runner-get run 'review) "pass"))
        (should (equal (gptel-runner-get run 'final-document)
                       "final document"))))))

(ert-deftest gptel-runner-extend-repeat-preserves-and-appends-history ()
  (gptel-runner-test--isolated
    (dolist (agent '(worker summarizer))
      (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create))
          (initial-callbacks 0)
          (extension-callbacks 0)
          observed-history)
      (gptel-runner-fake-queue
       driver 'worker
       '(:value "first") '(:value "second")
       '(:value "third") '(:value "pass"))
      (gptel-runner-fake-queue driver 'summarizer '(:value "summary"))
      (let* ((repeat
              (gptel-runner-repeat-until
               :id 'review-cycle :max 2
               :until (lambda (run)
                        (equal (gptel-runner-get run 'result) "pass"))
               :collect-keys '(result) :save-history-as 'review-history
               :body (gptel-runner-test--step 'work 'worker 'result)))
             (root
              (gptel-runner-sequence
               :id 'workflow
               repeat
               (gptel-runner-agent-step
                :id 'summarize :agent 'summarizer
                :prompt (lambda (run _node)
                          (setq observed-history
                                (gptel-runner-get run 'review-history))
                          "summarize")
                :save-as 'summary)))
             (run
              (gptel-runner-start
               root :driver driver :max-calls 2 :max-requests 2
               :callback (lambda (_run) (cl-incf initial-callbacks)))))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (= (gptel-runner-iteration run 'review-cycle) 2))
        (should (= initial-callbacks 1))
        (gptel-runner-extend-repeat
         (gptel-runner-run-id run) 'review-cycle 2
         :additional-calls 3 :additional-requests 3
         :callback (lambda (_run) (cl-incf extension-callbacks)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (gptel-runner-iteration run 'review-cycle) 4))
        (should (= (gptel-runner--repeat-limit run repeat) 4))
        (should (= (plist-get (gptel-runner-node-properties repeat) :max) 2))
        (should
         (equal
          (gptel-runner-get run 'review-history)
          '((:iteration 1 :values ((result . "first")))
            (:iteration 2 :values ((result . "second")))
            (:iteration 3 :values ((result . "third")))
            (:iteration 4 :values ((result . "pass"))))))
        (should (equal observed-history
                       (gptel-runner-get run 'review-history)))
        (should (equal (gptel-runner-get run 'summary) "summary"))
        (should (= (length (gptel-runner-run-calls run)) 5))
        (should (= (gptel-runner-budget-calls
                    (gptel-runner-run-budget run)) 5))
        (should (= (gptel-runner-budget-requests
                    (gptel-runner-run-budget run)) 5))
        (should (= initial-callbacks 1))
        (should (= extension-callbacks 1))
        (should (= (gptel-runner-test--event-count
                    run 'repeat-extended) 1))))))

(ert-deftest gptel-runner-continue-reruns-finished-workflow-with-observation ()
  (gptel-runner-test--isolated
    (dolist (agent '(researcher implementer))
      (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create))
          prompts
          (initial-callbacks 0)
          (continuation-callbacks 0))
      (gptel-runner-fake-queue
       driver 'researcher
       '(:value "old findings")
       (lambda (call)
         (push (gptel-runner-call-prompt call) prompts)
         '(:value "new findings")))
      (gptel-runner-fake-queue
       driver 'implementer
       '(:value "old implementation")
       (lambda (call)
         (push (gptel-runner-call-prompt call) prompts)
         '(:value "new implementation")))
      (let* ((root
              (gptel-runner-sequence
               :id 'pipeline
               (gptel-runner-agent-step
                :id 'research :agent 'researcher :prompt "research"
                :save-as 'findings)
               (gptel-runner-agent-step
                :id 'implement :agent 'implementer :prompt "implement"
                :save-as 'implementation)))
             (run
              (gptel-runner-start
               root :goal "Build the first version" :driver driver
               :max-calls 2 :max-requests 2
               :callback (lambda (_run) (cl-incf initial-callbacks)))))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (gptel-runner-put run 'exploration-note "keep this context")
        (gptel-runner-continue
         (gptel-runner-run-id run)
         "  Improve the behavior I observed  "
         :additional-calls 2 :additional-requests 2
         :callback (lambda (_run) (cl-incf continuation-callbacks)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-run-goal run)
                       "Improve the behavior I observed"))
        (should (equal (gptel-runner-get run 'findings) "new findings"))
        (should (equal (gptel-runner-get run 'implementation)
                       "new implementation"))
        (should (equal (gptel-runner-get run 'exploration-note)
                       "keep this context"))
        (should (= (length (gptel-runner-run-calls run)) 4))
        (should (= (gptel-runner-budget-calls
                    (gptel-runner-run-budget run)) 4))
        (should (= (gptel-runner-budget-max-calls
                    (gptel-runner-run-budget run)) 4))
        (should (= initial-callbacks 1))
        (should (= continuation-callbacks 1))
        (should (= (length prompts) 2))
        (dolist (prompt prompts)
          (should (string-match-p "Build the first version" prompt))
          (should (string-match-p "Improve the behavior I observed" prompt)))
        (let* ((history (gptel-runner-continuations run))
               (entry (car history)))
          (should (= (length history) 1))
          (should (= (plist-get entry :cycle) 1))
          (should (eq (plist-get entry :previous-state) 'succeeded))
          (should (equal (plist-get entry :previous-goal)
                         "Build the first version"))
          (should (equal (plist-get entry :observation)
                         "Improve the behavior I observed"))
          (should
           (equal (plist-get entry :results)
                  '((findings . "old findings")
                    (implementation . "old implementation")))))
        (should (= (gptel-runner-test--event-count run 'run-continued) 1))))))

(ert-deftest gptel-runner-rerun-isolates-nested-mutable-inputs ()
  (gptel-runner-test--isolated
    (let ((seed (make-hash-table :test #'equal)))
      (puthash "count" 0 seed)
      (puthash "label" (copy-sequence "abc") seed)
      (let* ((first (gptel-runner-start
                     (gptel-runner-elisp-step
                      :function
                      (lambda (run _node)
                        (let ((table (aref (gptel-runner-get run 'data) 0)))
                          (cl-incf (gethash "count" table))
                          (cl-incf (aref (gethash "label" table) 0)))))
                     :inputs (list (cons 'data (vector seed seed)))))
             (second (gptel-runner-rerun first)))
        (should (= (gethash "count" seed) 0))
        (should (equal (gethash "label" seed) "abc"))
        (dolist (run (list first second))
          (should (eq (gptel-runner-run-state run) 'succeeded))
          (let* ((data (gptel-runner-get run 'data))
                 (table (aref data 0)))
            (should (eq table (aref data 1)))
            (should (= (gethash "count" table) 1))
            (should (equal (gethash "label" table) "bbc"))))))))

(ert-deftest gptel-runner-rerun-dashboard-keeps-original-snapshot-and-inputs ()
  (gptel-runner-test--isolated
    (let ((gptel-runner-snapshot-directory (make-temp-file "rerun-" t))
          (gptel-runner-dashboard-entry-functions nil)
          (gptel-runner-dashboard-refresh-interval nil)
          (attempt 0) seen)
      (unwind-protect
          (progn
            (gptel-runner-defworkflow separate-runs (:persist t)
              (gptel-runner-elisp-step
               :id 'build :save-as 'project
               :function (lambda (run _node)
                           (push (gptel-runner-get run 'project) seen)
                           (cl-incf attempt))))
            (let* ((old (gptel-runner-start 'separate-runs :goal "Build it"
                                            :context "Keep this" :inputs '((project . "Input"))))
                   (file (gptel-runner-run-snapshot-file old)))
              (gptel-runner-record-decision old "Old decision")
              (gptel-runner-put old 'temporary "Old output")
              (gptel-runner-forget-run old)
              (setq old (gptel-runner-load-run file))
              (with-temp-buffer
                (gptel-runner-dashboard-mode)
                (gptel-runner-ui--select-new-run (list 'run (gptel-runner-run-id old)))
                (let* ((new (gptel-runner-dashboard-rerun))
                       (new-file (gptel-runner-run-snapshot-file new)))
                  (should (eq new (gptel-runner-ui--run-at-point)))
                  (should (= (length (gptel-runner-list-runs)) 2))
                  (should-not (equal (gptel-runner-run-id old) (gptel-runner-run-id new)))
                  (should (equal (gptel-runner-run-goal new) "Build it"))
                  (should (equal (plist-get (gptel-runner-run-options new) :context) "Keep this"))
                  (should (equal seen '("Input" "Input")))
                  (should (equal (gptel-runner-get old 'project) 1))
                  (should (equal (gptel-runner-get new 'project) 2))
                  (should-not (gptel-runner-get new 'temporary))
                  (should-not (gptel-runner-decisions new))
                  (should-not (gptel-runner-continuations old))
                  (should-not (equal file new-file))
                  (gptel-runner-store-flush-pending)
                  (should (file-exists-p new-file))
                  (should (equal 1 (cdr (assq 'project
                                             (plist-get (plist-get (gptel-runner-store--read-file file)
                                                                   :run) :blackboard)))))))))
        (delete-directory gptel-runner-snapshot-directory t)))))

(ert-deftest gptel-runner-continue-revises-checkpoint-goal-and-context ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker)
    (let ((driver (gptel-runner-fake-driver-create)) prompt)
      (gptel-runner-fake-queue driver 'worker '(:status permanent)
                               (lambda (call)
                                 (setq prompt (gptel-runner-call-prompt call))
                                 '(:value "Revised")))
      (let* ((steps 0)
             (run (gptel-runner-start
                   (gptel-runner-sequence
                    (gptel-runner-elisp-step :function (lambda (_run _node) (cl-incf steps)))
                    (gptel-runner-test--step 'write 'worker 'report))
                   :driver driver :context "Original context" :goal "Original goal"))
             (answers '("New goal" "Extra one" "Extra two" "")))
        (should (eq 'failed (gptel-runner-run-state run)))
        (should-error (gptel-runner-continue run "Discard" :context '(:bad 1)) :type 'user-error)
        (should (equal "Original goal" (gptel-runner-run-goal run)))
        (cl-letf (((symbol-function 'gptel-runner-ui--run-at-point) (lambda () run))
                  ((symbol-function 'read-string) (lambda (&rest _) (pop answers)))
                  ((symbol-function 'completing-read) (lambda (&rest _) "keep remaining"))
                  ((symbol-function 'revert-buffer) #'ignore))
          (gptel-runner-dashboard-continue-run))
        (should (equal 1 steps))
        (should (equal (gptel-runner-list-runs) (list run)))
        (should (eq 'succeeded (gptel-runner-run-state run)))
        (should (equal "New goal" (gptel-runner-run-goal run)))
        (gptel-runner-test--assert-text-order
         prompt '("Original context" "Extra one" "Extra two" "Original goal" "New goal"))))))

(ert-deftest gptel-runner-rerun-in-place-from-failed-snapshot-keeps-goal-and-repeats-prefix ()
  (gptel-runner-test--isolated
    (let ((gptel-runner-snapshot-directory (make-temp-file "runner-rerun-" t))
          (driver (gptel-runner-fake-driver-create))
          prompt)
      (unwind-protect
          (progn
            (gptel-runner-register-agent 'research)
            (gptel-runner-register-agent 'implement)
            (gptel-runner-defworkflow full-rerun (:persist t :max-calls 2 :max-requests 2)
              (gptel-runner-sequence
               :id 'pipeline
               (gptel-runner-test--step 'research 'research 'findings)
               (gptel-runner-test--step 'implement 'implement 'report)))
            (gptel-runner-fake-queue driver 'research '(:value "Original findings")
                                     (lambda (call)
                                       (setq prompt (gptel-runner-call-prompt call))
                                       '(:value "Revised findings")))
            (gptel-runner-fake-queue driver 'implement '(:status permanent)
                                     '(:value "Implemented"))
            (let* ((run (gptel-runner-start 'full-rerun :driver driver
                                            :inputs '((project . "Widget"))))
                   (file (gptel-runner-run-snapshot-file run)))
              (should (eq (gptel-runner-run-state run) 'failed))
              (gptel-runner-record-decision run "Use SQLite" "Existing storage")
              (gptel-runner-forget-run run)
              (setq run (gptel-runner-load-run file nil driver))
              (gptel-runner-rerun run :in-place t)
              (should (eq (gptel-runner-run-state run) 'succeeded))
              (should-not (gptel-runner-run-goal run))
              (should (equal (gptel-runner-get run 'project) "Widget"))
              (should (string-search "Use SQLite" prompt))
              (should-not (string-search "Human follow-up" prompt))
              (should (equal (gptel-runner-get run 'findings) "Revised findings"))
              (should (equal (gptel-runner-get run 'report) "Implemented"))
              (let ((entry (car (gptel-runner-continuations run))))
                (should (eq (plist-get entry :previous-state) 'failed))
                (should (eq (plist-get entry :restart-mode) 'new-cycle))
                (should (member '(:node research :state succeeded :value "Original findings")
                                (plist-get entry :node-outcomes)))
                (should (equal (plist-get entry :results) '((findings . "Original findings")))))
              (should (= (gptel-runner-test--event-count run 'run-rerun) 1))))
        (delete-directory gptel-runner-snapshot-directory t)))))

(ert-deftest gptel-runner-continue-retries-failed-node-before-following-node ()
  (gptel-runner-test--isolated
    (dolist (agent '(first failing following))
      (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create))
          retry-prompts
          following-prompt)
      (gptel-runner-fake-queue driver 'first '(:value "kept result"))
      (gptel-runner-fake-queue
       driver 'failing
       '(:status permanent :value "initial failure")
       (lambda (call)
         (push (gptel-runner-call-prompt call) retry-prompts)
         '(:status permanent :value "failed again"))
       (lambda (call)
         (push (gptel-runner-call-prompt call) retry-prompts)
         '(:value "recovered")))
      (gptel-runner-fake-queue
       driver 'following
       (lambda (call)
         (setq following-prompt (gptel-runner-call-prompt call))
         '(:value "finished")))
      (let* ((root
              (gptel-runner-sequence
               :id 'pipeline
               (gptel-runner-test--step 'first-step 'first 'first-result)
               (gptel-runner-test--step 'failing-step 'failing 'failed-result)
               (gptel-runner-test--step
                'following-step 'following 'following-result)))
             (run
              (gptel-runner-start
               root :goal "Original goal" :driver driver)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should
         (equal
          (mapcar
           (lambda (call)
             (gptel-runner-agent-name (gptel-runner-call-agent call)))
           (gptel-runner-fake-driver-starts driver))
          '(first failing)))
        (should (eq (gethash 'first-step
                             (gptel-runner-run-node-states run))
                    'succeeded))
        (should (eq (gethash 'failing-step
                             (gptel-runner-run-node-states run))
                    'failed))
        (should (eq (gethash 'following-step
                             (gptel-runner-run-node-states run))
                    'skipped))

        ;; The failed node fails once more.  The following node must remain
        ;; gated and the already successful first node must not run again.
        (gptel-runner-continue run "First observation")
        (should (eq (gptel-runner-run-state run) 'failed))
        (should
         (equal
          (mapcar
           (lambda (call)
             (gptel-runner-agent-name (gptel-runner-call-agent call)))
           (gptel-runner-fake-driver-starts driver))
          '(first failing failing)))
        (should-not following-prompt)
        (should (equal (gptel-runner-get run 'first-result) "kept result"))

        ;; A second continuation retries the same failed node.  Only after it
        ;; succeeds may the following node start.
        (gptel-runner-continue run "Second observation")
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should
         (equal
          (mapcar
           (lambda (call)
             (gptel-runner-agent-name (gptel-runner-call-agent call)))
           (gptel-runner-fake-driver-starts driver))
          '(first failing failing failing following)))
        (should (equal (gptel-runner-get run 'failed-result) "recovered"))
        (should (equal (gptel-runner-get run 'following-result) "finished"))
        (should (= (length retry-prompts) 2))
        (should (string-match-p "Original goal" (cadr retry-prompts)))
        (should (string-match-p "First observation" (cadr retry-prompts)))
        (should (string-match-p "First observation" (car retry-prompts)))
        (should (string-match-p "Second observation" (car retry-prompts)))
        (should (string-match-p "Second observation" following-prompt))
        (let ((history (gptel-runner-continuations run)))
          (should (= (length history) 2))
          (dolist (entry history)
            (should (eq (plist-get entry :previous-state) 'failed))
            (should (eq (plist-get entry :restart-mode) 'checkpoint)))
          (should
           (equal (plist-get (car history) :results)
                  '((first-result . "kept result")))))))))

(ert-deftest gptel-runner-retry-preserves-goal-and-retries-failed-node ()
  (gptel-runner-test--isolated
    (dolist (agent '(first failing following))
      (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create))
          retry-prompt
          following-prompt
          (initial-callbacks 0)
          (retry-callbacks 0))
      (gptel-runner-fake-queue driver 'first '(:value "kept result"))
      (gptel-runner-fake-queue
       driver 'failing
       '(:status permanent :value "failure")
       (lambda (call)
         (setq retry-prompt (gptel-runner-call-prompt call))
         '(:value "recovered")))
      (gptel-runner-fake-queue
       driver 'following
       (lambda (call)
         (setq following-prompt (gptel-runner-call-prompt call))
         '(:value "finished")))
      (let* ((root
              (gptel-runner-sequence
               :id 'pipeline
               (gptel-runner-test--step 'first-step 'first 'first-result)
               (gptel-runner-test--step 'failing-step 'failing 'failed-result)
               (gptel-runner-test--step
                'following-step 'following 'following-result)))
             (run
              (gptel-runner-start
               root :goal "Keep this exact goal" :driver driver
               :callback (lambda (_run) (cl-incf initial-callbacks)))))
        (should (eq (gptel-runner-run-state run) 'failed))
        (gptel-runner-retry
         (gptel-runner-run-id run)
         :callback (lambda (_run) (cl-incf retry-callbacks)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-run-goal run) "Keep this exact goal"))
        (should-not (gptel-runner-continuations run))
        (should (equal retry-prompt "work\n\nHandoff from first-step:\nkept result"))
        (should (equal following-prompt "work\n\nHandoff from failing-step:\nrecovered"))
        (should
         (equal
          (mapcar
           (lambda (call)
             (gptel-runner-agent-name (gptel-runner-call-agent call)))
           (gptel-runner-fake-driver-starts driver))
          '(first failing failing following)))
        (should (equal (gptel-runner-get run 'first-result) "kept result"))
        (should (equal (gptel-runner-get run 'failed-result) "recovered"))
        (should (equal (gptel-runner-get run 'following-result) "finished"))
        (should (= initial-callbacks 1))
        (should (= retry-callbacks 1))
        (should (= (gptel-runner-test--event-count run 'run-retried) 1))))))

(ert-deftest gptel-runner-retry-blocked-call-keeps-completed-repeat-prefix ()
  (gptel-runner-test--isolated
    (gptel-runner-test--register-review-agents)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'implementer '(:value "kept"))
      (gptel-runner-fake-queue
       driver 'reviewer '(:status blocked :value "Tests unavailable")
       '(:value "{\"verdict\":\"pass\",\"summary\":\"ok\",\"issues\":[]}"))
      (let ((run (gptel-runner-start (gptel-runner-test--review-flow)
                                    :driver driver :allow-writes t)))
        (should (eq (gptel-runner-run-state run) 'blocked))
        (gptel-runner-retry run)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 3))
        (should (equal (gptel-runner-get run 'implementation) "kept"))
        (should (= (gptel-runner-iteration run 'cycle) 1))))))

(ert-deftest gptel-runner-retry-from-reviewer-after-blocked-verdict ()
  (gptel-runner-test--isolated
    (gptel-runner-test--register-review-agents)
    (gptel-runner-register-agent 'summary :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create))
          (callbacks 0) retry-prompt)
      (gptel-runner-fake-queue driver 'implementer '(:value "kept"))
      (gptel-runner-fake-queue
       driver 'reviewer
       '(:value "{\"verdict\":\"blocked\",\"summary\":\"needs tests\",\"issues\":[]}")
       (lambda (call)
         (setq retry-prompt (gptel-runner-call-prompt call))
         '(:manual t :value "{\"verdict\":\"pass\",\"summary\":\"ok\",\"issues\":[]}")))
      (gptel-runner-fake-queue driver 'summary '(:value "finished"))
      (let* ((repeat (gptel-runner-test--review-flow))
             (_ (setf (gptel-runner-node-properties repeat)
                      (append (gptel-runner-node-properties repeat)
                              '(:collect-keys (implementation review)
                                :save-history-as history))))
             (run (gptel-runner-start
                   (gptel-runner-sequence
                    :id 'pipeline repeat
                    (gptel-runner-test--step 'summary 'summary 'summary))
                   :driver driver :allow-writes t :goal "Original goal")))
        (should (eq (gptel-runner-run-state run) 'blocked))
        (gptel-runner-retry
         (gptel-runner-run-id run) :from-node 'review
         :feedback "Installed the missing test dependency."
         :callback (lambda (_run) (cl-incf callbacks)))
        (should (eq (gptel-runner-run-state run) 'running))
        (should-not (gptel-runner-get run 'review))
        (should-not (gptel-runner-get run 'summary))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 3))
        (should (string-match-p "Installed the missing" retry-prompt))
        (should (equal (gptel-runner-get run 'implementation) "kept"))
        (gptel-runner-fake-release
         driver (car (last (gptel-runner-fake-driver-starts driver))))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-run-goal run) "Original goal"))
        (should (equal (gptel-runner-get run 'summary) "finished"))
        (should (= callbacks 1))
        (should (= (gptel-runner-budget-calls (gptel-runner-run-budget run)) 4))
        (should (= (gptel-runner-iteration run 'cycle) 2))
        (should (equal (mapcar (lambda (entry)
                                (mapcar #'car (plist-get entry :values)))
                              (gptel-runner-get run 'history))
                       '((implementation review) (review))))
        (should (equal (mapcar (lambda (entry) (plist-get entry :iteration))
                              (gptel-runner-get run 'history)) '(1 2)))
        (should-not (gptel-runner-get run 'gptel-runner-retry-feedback))
        (should-not (string-match-p
                     "Installed the missing"
                     (gptel-runner-call-prompt
                      (car (last (gptel-runner-fake-driver-starts driver))))))))))

(ert-deftest gptel-runner-retry-from-node-invalidates-dependent-results ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'worker '(:value "old") '(:value "old dependent")
       '(:status permanent :value "failed")
       (lambda (call)
         (should-not (gptel-runner-get (gptel-runner-call-run call) 'dependent))
         '(:value "new"))
       '(:value "new dependent") '(:value "finished"))
      (let ((run (gptel-runner-start
                  (gptel-runner-sequence
                   :id 'pipeline
                   (gptel-runner-test--step 'first 'worker 'first)
                   (gptel-runner-repeat-until
                    :id 'dependent-loop :max 1
                    :until (lambda (run) (gptel-runner-get run 'dependent))
                    :body (gptel-runner-test--step 'dependent 'worker 'dependent))
                   (gptel-runner-test--step 'last 'worker 'last))
                  :driver driver)))
        (gptel-runner-retry run :from-node 'first)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'dependent) "new dependent"))
        (should (= (gptel-runner-iteration run 'dependent-loop) 1))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 6))))))

(ert-deftest gptel-runner-retry-from-parallel-review-keeps-independent-sibling ()
  (gptel-runner-test--isolated
    (dolist (agent '(writer reviewer-a reviewer-b))
      (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'writer '(:value "kept"))
      (gptel-runner-fake-queue driver 'reviewer-a '(:value "blocked")
                               '(:value "pass"))
      (gptel-runner-fake-queue driver 'reviewer-b '(:value "pass"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-repeat-until
               :id 'cycle :max 3
               :stop-when (lambda (run) (equal (gptel-runner-get run 'a) "blocked"))
               :until (lambda (run) (equal (gptel-runner-get run 'a) "pass"))
               :body (gptel-runner-sequence
                      :id 'body
                      (gptel-runner-test--step 'writer 'writer 'implementation)
                      (gptel-runner-parallel
                       :id 'reviews :save-as 'reviews
                       (gptel-runner-test--step 'a 'reviewer-a 'a)
                       (gptel-runner-test--step 'b 'reviewer-b 'b))))
              :driver driver)))
        (should (eq (gptel-runner-run-state run) 'blocked))
        (gptel-runner-retry run :from-node 'a)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 4))
        (should (equal (gptel-runner-get run 'b) "pass"))
        (should (equal (gptel-runner-get run 'implementation) "kept"))
        (should (cl-every (lambda (result)
                            (equal (plist-get result :value) "pass"))
                          (gptel-runner-get run 'reviews)))))))

(ert-deftest gptel-runner-retry-from-node-validates-before-changing-state ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:status permanent :value "failed"))
      (let* ((run (gptel-runner-start
                   (gptel-runner-sequence
                    :id 'pipeline
                    (gptel-runner-test--step 'first 'worker)
                    (gptel-runner-test--step 'skipped 'worker))
                   :driver driver :max-calls 1))
             (states (copy-hash-table (gptel-runner-run-node-states run))))
        (dolist (node '(missing pipeline skipped))
          (should-error (gptel-runner-retry run :from-node node) :type 'user-error))
        (should-error (gptel-runner-retry run :from-node 'first :feedback 42)
                      :type 'user-error)
        (should-error (gptel-runner-retry run :from-node 'first)
                      :type 'user-error)
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (= (hash-table-count states)
                   (hash-table-count (gptel-runner-run-node-states run))))
        (maphash (lambda (id state)
                   (should (eq state (gethash id (gptel-runner-run-node-states run)))))
                 states)
        (should (= (length (gptel-runner-fake-driver-starts driver)) 1))))))

(ert-deftest gptel-runner-retry-from-node-can-recover-after-another-failure ()
  (gptel-runner-test--isolated
    (gptel-runner-test--register-review-agents)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'implementer '(:value "kept"))
      (gptel-runner-fake-queue
       driver 'reviewer
       '(:value "{\"verdict\":\"blocked\",\"summary\":\"needs tests\",\"issues\":[]}")
       '(:status permanent :value "Still unavailable")
       '(:value "{\"verdict\":\"pass\",\"summary\":\"ok\",\"issues\":[]}"))
      (let ((run (gptel-runner-start (gptel-runner-test--review-flow)
                                    :driver driver :allow-writes t)))
        (gptel-runner-retry run :from-node 'review)
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (= (gptel-runner-iteration run 'cycle) 1))
        (gptel-runner-retry run :feedback "Service is now running.")
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 4))
        (should (equal (gptel-runner-get run 'implementation) "kept"))
        (should (string-match-p
                 "Service is now running"
                 (gptel-runner-call-prompt
                  (car (last (gptel-runner-fake-driver-starts driver))))))))))

(ert-deftest gptel-runner-retry-from-node-runs-before-rechecking-until ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'reviewer :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)) fixed)
      (gptel-runner-fake-queue driver 'reviewer '(:value "blocked") '(:value "pass"))
      (let ((run (gptel-runner-start
                  (gptel-runner-repeat-until
                   :id 'cycle :max 3
                   :until (lambda (_run) fixed)
                   :stop-when (lambda (run)
                                (equal (gptel-runner-get run 'review) "blocked"))
                   :body (gptel-runner-test--step 'review 'reviewer 'review))
                  :driver driver)))
        (setq fixed t)
        (gptel-runner-retry run :from-node 'review)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'review) "pass"))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 2))))))

(ert-deftest gptel-runner-blocked-snapshot-can-retry-from-reviewer ()
  (gptel-runner-test--isolated
    (dolist (agent '(writer reviewer))
      (gptel-runner-register-agent agent :preset 'p))
    (let* ((snapshot-directory (make-temp-file "gptel-runner-blocked-retry-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow persisted-review-retry (:persist t)
              (gptel-runner-repeat-until
               :id 'cycle :max 3
               :stop-when (lambda (run) (equal (gptel-runner-get run 'review) "blocked"))
               :until (lambda (run) (equal (gptel-runner-get run 'review) "pass"))
               :body (gptel-runner-sequence
                      :id 'body
                      (gptel-runner-test--step 'write 'writer 'implementation)
                      (gptel-runner-test--step 'review 'reviewer 'review))))
            (gptel-runner-fake-queue driver 'writer '(:value "kept"))
            (gptel-runner-fake-queue driver 'reviewer '(:value "blocked"))
            (let ((run (gptel-runner-start 'persisted-review-retry :driver driver)))
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (setq gptel-runner--runs (make-hash-table :test #'equal))
              (let* ((restored-driver (gptel-runner-fake-driver-create))
                     (restored (gptel-runner-load-run
                                (gptel-runner-run-snapshot-file run)
                                nil restored-driver)))
                (should-not (gptel-runner-run-calls restored))
                (gptel-runner-fake-queue restored-driver 'reviewer '(:value "pass"))
                (gptel-runner-retry restored :from-node 'review)
                (should (eq (gptel-runner-run-state restored) 'succeeded))
                (should (= (length (gptel-runner-fake-driver-starts restored-driver)) 1))
                (should (equal (gptel-runner-get restored 'implementation) "kept"))
                (should (= (gptel-runner-iteration restored 'cycle) 2))
                (should (eq (gptel-runner-test--wait-for-snapshot restored) 'clean)))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-retry-reapplies-consumed-run-extension ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'worker
       '(:value "first")
       '(:status permanent :value "extension failed")
       '(:value "recovered"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-sequence
               :id 'pipeline
               (gptel-runner-test--step 'first 'worker 'first-result)
               (gptel-runner-test--step 'second 'worker 'second-result))
              :goal "Keep trying" :driver driver :max-calls 1)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (gptel-runner-extend run :additional-calls 1)
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (eq (plist-get (gptel-runner-run-terminal-data run) :type)
                    'permanent))
        (should (= (gptel-runner-budget-calls
                    (gptel-runner-run-budget run)) 2))
        (should (= (gptel-runner-budget-max-calls
                    (gptel-runner-run-budget run)) 2))
        (gptel-runner-retry run)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'first-result) "first"))
        (should (equal (gptel-runner-get run 'second-result) "recovered"))
        (should (= (gptel-runner-budget-calls
                    (gptel-runner-run-budget run)) 3))
        (should (= (gptel-runner-budget-max-calls
                    (gptel-runner-run-budget run)) 3))
        (should (= (gptel-runner-test--event-count run 'run-extended) 1))
        (should (= (gptel-runner-test--event-count run 'run-retried) 1))
        (let ((event
               (cl-find-if
                (lambda (candidate)
                  (eq (gptel-runner-event-type candidate) 'run-retried))
                (gptel-runner-run-events run) :from-end t)))
          (should
           (equal (plist-get (gptel-runner-event-data event)
                             :reapplied-extension)
                  '(:additional-calls 1))))))))

(ert-deftest gptel-runner-retry-reapplies-consumed-repeat-extension ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'worker
       '(:value "revise") '(:value "revise") '(:value "pass"))
      (let* ((repeat
              (gptel-runner-repeat-until
               :id 'cycle :max 1
               :until (lambda (run)
                        (equal (gptel-runner-get run 'result) "pass"))
               :body (gptel-runner-test--step 'work 'worker 'result)))
             (run (gptel-runner-start repeat :driver driver)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (gptel-runner-extend-repeat run 'cycle 1)
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (= (gptel-runner--repeat-limit run repeat) 2))
        (gptel-runner-retry run)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (gptel-runner--repeat-limit run repeat) 3))
        (should (= (gptel-runner-iteration run 'cycle) 3))
        (should (equal (gptel-runner-get run 'result) "pass"))
        (should (= (gptel-runner-test--event-count run 'repeat-extended) 1))
        (should (= (gptel-runner-test--event-count run 'run-retried) 1))))))

(ert-deftest gptel-runner-retry-from-node-keeps-prefix-when-reapplying-extension ()
  (gptel-runner-test--isolated
    (dolist (agent '(writer reviewer))
      (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'writer '(:value "first") '(:value "kept"))
      (gptel-runner-fake-queue driver 'reviewer
                               '(:value "revise") '(:value "revise") '(:value "pass"))
      (let ((run (gptel-runner-start
                  (gptel-runner-repeat-until
                   :id 'cycle :max 1
                   :until (lambda (run) (equal (gptel-runner-get run 'review) "pass"))
                   :body (gptel-runner-sequence
                          :id 'body
                          (gptel-runner-test--step 'write 'writer 'implementation)
                          (gptel-runner-test--step 'review 'reviewer 'review)))
                  :driver driver)))
        (gptel-runner-extend-repeat run 'cycle 1)
        (should (eq (gptel-runner-run-state run) 'failed))
        (gptel-runner-retry run :from-node 'review)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (gptel-runner-iteration run 'cycle) 3))
        (should (= (length (gptel-runner-fake-driver-starts driver)) 5))
        (should (equal (gptel-runner-get run 'implementation) "kept"))))))

(ert-deftest gptel-runner-retry-rejects-ineligible-and-budget-failed-runs ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((success-driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue success-driver 'worker '(:value "done"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-test--step 'work 'worker)
              :driver success-driver)))
        (should-error (gptel-runner-retry run) :type 'user-error)))
    (let ((budget-driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue budget-driver 'worker '(:value "first"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-sequence
               :id 'budget-pipeline
               (gptel-runner-test--step 'first 'worker)
               (gptel-runner-test--step 'exhausted 'worker))
              :driver budget-driver :max-calls 1)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should (string-search "? b" (gptel-runner-ui--request-recovery run)))
        (let ((error (should-error (gptel-runner-retry run)
                                   :type 'user-error)))
          (should (string-match-p "gptel-runner-extend"
                                  (error-message-string error))))))
    (let ((repeat-driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue repeat-driver 'worker '(:value "once"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-repeat-until
               :id 'limited-repeat :max 1 :until (lambda (_run) nil)
               :body (gptel-runner-test--step 'repeat-work 'worker))
              :driver repeat-driver)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (let ((error (should-error (gptel-runner-retry run)
                                   :type 'user-error)))
          (should (string-match-p "gptel-runner-extend-repeat"
                                  (error-message-string error))))))))

(ert-deftest gptel-runner-retry-reruns-a-stalled-repeat-body ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'worker
       '(:value "unchanged") '(:value "unchanged") '(:value "pass"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-repeat-until
               :id 'stalled-repeat :max 3
               :until (lambda (current-run)
                        (equal (gptel-runner-get current-run 'result) "pass"))
               :progress-key (lambda (current-run)
                               (gptel-runner-get current-run 'result))
               :body (gptel-runner-test--step 'work 'worker 'result))
              :goal "Reach a stable result" :driver driver)))
        (should (eq (gptel-runner-run-state run) 'stalled))
        (should (= (gptel-runner-iteration run 'stalled-repeat) 2))
        (gptel-runner-retry run)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (gptel-runner-iteration run 'stalled-repeat) 3))
        (should (= (length (gptel-runner-run-calls run)) 3))
        (should (equal (gptel-runner-get run 'result) "pass"))))))

(ert-deftest gptel-runner-continue-can-reset-budget-and-repeat-cycle ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue
       driver 'worker '(:value "pass") '(:value "pass again"))
      (let* ((root
              (gptel-runner-repeat-until
               :id 'review-cycle :max 1
               :until (lambda (run)
                        (string-prefix-p
                         "pass" (or (gptel-runner-get run 'result) "")))
               :collect-keys '(result) :save-history-as 'review-history
               :body (gptel-runner-test--step 'work 'worker 'result)))
             (run
              (gptel-runner-start
               root :goal "Initial goal" :driver driver
               :max-calls 1 :max-requests 1)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (gptel-runner-iteration run 'review-cycle) 1))
        (gptel-runner-continue run "Review my observation" :reset-budget t)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (gptel-runner-iteration run 'review-cycle) 1))
        (should (= (gptel-runner-budget-calls
                    (gptel-runner-run-budget run)) 1))
        (should (= (gptel-runner-budget-requests
                    (gptel-runner-run-budget run)) 1))
        (should (= (gptel-runner-budget-max-calls
                    (gptel-runner-run-budget run)) 1))
        (should
         (equal (gptel-runner-get run 'review-history)
                '((:iteration 1 :values ((result . "pass again"))))))
        (should
         (equal
          (plist-get (car (gptel-runner-continuations run)) :results)
          '((review-history
             (:iteration 1 :values ((result . "pass"))))
            (result . "pass"))))))))

(ert-deftest gptel-runner-finished-snapshot-can-continue-with-observation ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((snapshot-directory (make-temp-file "gptel-runner-continue-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow persisted-follow-up (:persist t)
              (gptel-runner-test--step 'work 'worker 'result))
            (gptel-runner-fake-queue driver 'worker '(:value "first result"))
            (let ((run
                   (gptel-runner-start
                    'persisted-follow-up :goal "First goal" :driver driver
                    :max-calls 1 :max-requests 1)))
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (let ((file (gptel-runner-run-snapshot-file run)))
                (setq gptel-runner--runs (make-hash-table :test #'equal))
                (let ((restored-driver (gptel-runner-fake-driver-create))
                      observed-prompt)
                  (gptel-runner-fake-queue
                   restored-driver 'worker
                   (lambda (call)
                     (setq observed-prompt (gptel-runner-call-prompt call))
                     '(:value "follow-up result")))
                  (let ((restored
                         (gptel-runner-load-run file nil restored-driver)))
                    (should (eq (gptel-runner-run-state restored) 'succeeded))
                    (gptel-runner-continue
                     restored "Apply the observation" :reset-budget t)
                    (should (eq (gptel-runner-run-state restored) 'succeeded))
                    (should (equal (gptel-runner-get restored 'result)
                                   "follow-up result"))
                    (should (string-match-p "First goal" observed-prompt))
                    (should (string-match-p "Apply the observation"
                                            observed-prompt))
                    (should
                     (equal
                      (plist-get
                       (car (gptel-runner-continuations restored)) :results)
                      '((result . "first result"))))
                    (should
                     (eq (gptel-runner-test--wait-for-snapshot restored)
                         'clean)))))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-failed-snapshot-can-retry-failed-node ()
  (gptel-runner-test--isolated
    (dolist (agent '(first failing following))
      (gptel-runner-register-agent agent :preset 'p))
    (let* ((snapshot-directory
            (make-temp-file "gptel-runner-failed-continue-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow persisted-failed-follow-up (:persist t)
              (gptel-runner-sequence
               :id 'pipeline
               (gptel-runner-test--step 'first-step 'first 'first-result)
               (gptel-runner-test--step 'failing-step 'failing 'failed-result)
               (gptel-runner-test--step
                'following-step 'following 'following-result)))
            (gptel-runner-fake-queue driver 'first '(:value "kept"))
            (gptel-runner-fake-queue
             driver 'failing '(:status permanent :value "failure"))
            (let ((run
                   (gptel-runner-start
                    'persisted-failed-follow-up :goal "Original"
                    :driver driver)))
              (should (eq (gptel-runner-run-state run) 'failed))
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (let ((file (gptel-runner-run-snapshot-file run)))
                (setq gptel-runner--runs (make-hash-table :test #'equal))
                (let ((restored-driver (gptel-runner-fake-driver-create)))
                  (gptel-runner-fake-queue
                   restored-driver 'failing '(:value "recovered"))
                  (gptel-runner-fake-queue
                   restored-driver 'following '(:value "finished"))
                  (let ((restored
                         (gptel-runner-load-run file nil restored-driver)))
                    (gptel-runner-retry restored)
                    (should (eq (gptel-runner-run-state restored) 'succeeded))
                    (should
                     (equal
                      (mapcar
                       (lambda (call)
                         (gptel-runner-agent-name
                          (gptel-runner-call-agent call)))
                       (gptel-runner-fake-driver-starts restored-driver))
                      '(failing following)))
                    (should (equal (gptel-runner-get restored 'first-result)
                                   "kept"))
                    (should
                     (eq (gptel-runner-test--wait-for-snapshot restored)
                         'clean)))))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-continue-validates-run-observation-and-budget ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:manual t :value "later"))
      (let ((run (gptel-runner-start
                  (gptel-runner-test--step 'work 'worker)
                  :driver driver)))
        (should-error (gptel-runner-continue run "new goal")
                      :type 'user-error)
        (gptel-runner-abort-run run)
        (should-error (gptel-runner-continue run "   ") :type 'user-error)
        (should-error (gptel-runner-continue run 42) :type 'user-error)
        (should-error
         (gptel-runner-continue run "new goal" :additional-calls 1.5)
         :type 'user-error)
        (should-error
         (gptel-runner-continue run "new goal" :additional-duration 1.0e+INF)
         :type 'user-error)
        (should-not (gptel-runner-continuations run))))))

(ert-deftest gptel-runner-extend-repeat-rejects-ineligible-runs ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:value "only"))
      (let* ((root
              (gptel-runner-sequence
               :id 'workflow
               (gptel-runner-repeat-until
                :id 'cycle :max 1 :until (lambda (_run) nil)
                :body (gptel-runner-test--step 'work 'worker))))
             (run (gptel-runner-start root :driver driver)))
        (should (eq (gptel-runner-run-state run) 'failed))
        (should-error (gptel-runner-extend-repeat run 'cycle 0)
                      :type 'user-error)
        (should-error (gptel-runner-extend-repeat run 'cycle nil)
                      :type 'user-error)
        (should-error (gptel-runner-extend-repeat run 'cycle 1 :additional-duration 1.0e+INF)
                      :type 'user-error)
        (should-error (gptel-runner-extend-repeat run 'missing 1)
                      :type 'user-error)
        (should-error (gptel-runner-extend-repeat run 'workflow 1)
                      :type 'user-error)
        (should-error (gptel-runner-extend run :additional-calls 1)
                      :type 'user-error)
        (should (= (gptel-runner-iteration run 'cycle) 1))
        (should (= (gptel-runner--repeat-limit
                    run (gptel-runner-find-node root 'cycle)) 1))))))

(ert-deftest gptel-runner-repeat-history-omits-stale-skipped-values ()
  (gptel-runner-test--isolated
    (dolist (agent '(optional reviewer))
      (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'optional '(:value "first only"))
      (gptel-runner-fake-queue
       driver 'reviewer '(:value "revise") '(:value "pass"))
      (let ((run
             (gptel-runner-start
              (gptel-runner-repeat-until
               :id 'conditional-cycle
               :max 3
               :until (lambda (current-run)
                        (equal (gptel-runner-get current-run 'review)
                               "pass"))
               :collect-keys '(optional-result review)
               :save-history-as 'conditional-history
               :body
               (gptel-runner-sequence
                (gptel-runner-branch
                 :id 'optional-branch
                 :predicate
                 (lambda (current-run)
                   (zerop (gptel-runner-iteration
                           current-run 'conditional-cycle)))
                 :then
                 (gptel-runner-test--step
                  'optional-step 'optional 'optional-result))
                (gptel-runner-test--step 'review-step 'reviewer 'review)))
              :driver driver)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should
         (equal
          (gptel-runner-get run 'conditional-history)
          '((:iteration 1
             :values ((optional-result . "first only")
                      (review . "revise")))
            (:iteration 2 :values ((review . "pass"))))))))))

(ert-deftest gptel-runner-repeat-history-options-are-validated ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let ((driver (gptel-runner-fake-driver-create))
          (body (gptel-runner-test--step 'work 'worker 'result)))
      (dolist
          (node
           (list
            (gptel-runner-repeat-until
             :id 'missing-history-key :max 1
             :collect-keys '(result) :body body)
            (gptel-runner-repeat-until
             :id 'missing-collected-keys :max 1
             :save-history-as 'history :body body)
            (gptel-runner-repeat-until
             :id 'empty-collected-keys :max 1
             :collect-keys nil :save-history-as 'history :body body)
            (gptel-runner-repeat-until
             :id 'duplicate-collected-keys :max 1
             :collect-keys '(result result)
             :save-history-as 'history :body body)
            (gptel-runner-repeat-until
             :id 'history-key-collision :max 1
             :collect-keys '(result)
             :save-history-as 'result :body body)
            (gptel-runner-repeat-until
             :id 'unknown-body-key :max 1
             :collect-keys '(unknown)
             :save-history-as 'history :body body)))
        (should-error (gptel-runner-start node :driver driver))))))

(ert-deftest gptel-runner-branch-selects-one-child ()
  (gptel-runner-test--isolated
    (dolist (agent '(yes no)) (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'yes '(:value "selected"))
      (let* ((no-node (gptel-runner-test--step 'no 'no 'no))
             (run (gptel-runner-start
                   (gptel-runner-branch
                    :id 'choice :predicate (lambda (_run) t)
                    :then (gptel-runner-test--step 'yes 'yes 'yes)
                    :else no-node)
                   :driver driver)))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'yes) "selected"))
        (should (eq (gethash 'no (gptel-runner-run-node-states run))
                    'skipped))))))

(ert-deftest gptel-runner-call-feedback-continues-original-workflow ()
  (gptel-runner-test--isolated
    (dolist (agent '(first second))
      (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'first '(:manual t))
      (gptel-runner-fake-queue driver 'second '(:value "second result"))
      (let* ((run
              (gptel-runner-start
               (gptel-runner-sequence
                (gptel-runner-test--step 'first 'first 'first-result)
                (gptel-runner-test--step 'second 'second 'second-result))
               :driver driver))
             (call (car (gptel-runner-run-calls run))))
        (gptel-runner-pause-call call 'test-feedback)
        (should (eq (gptel-runner-call-state call) 'waiting-feedback))
        (should (eq (gptel-runner-run-state run) 'running))
        (gptel-runner-complete-call-from-buffer "corrected result" call)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'first-result)
                       "corrected result"))
        (should (equal (gptel-runner-get run 'second-result)
                       "second result"))
        (should (= (length (gptel-runner-run-calls run)) 2))))))

(ert-deftest gptel-runner-pause-after-holds-result-before-next-node ()
  (gptel-runner-test--isolated
    (dolist (agent '(planner implementer))
      (gptel-runner-register-agent agent :preset 'p))
    (let ((driver (gptel-runner-fake-driver-create))
          (callbacks 0))
      (gptel-runner-fake-queue
       driver 'planner '(:value "draft plan" :duplicate t))
      (gptel-runner-fake-queue
       driver 'implementer
       (lambda (call)
         (should (string-match-p
                  "approved plan" (gptel-runner-call-prompt call)))
         '(:value "implemented")))
      (let* ((run
              (gptel-runner-start
               (gptel-runner-sequence
                (gptel-runner-agent-step
                 :id 'plan :agent 'planner :prompt "Create the plan"
                 :save-as 'plan :pause-after t)
                (gptel-runner-agent-step
                 :id 'implement :agent 'implementer
                 :prompt (lambda (current-run _node)
                           (format "Implement: %s"
                                   (gptel-runner-get current-run 'plan)))
                 :save-as 'report))
               :driver driver
               :callback (lambda (_run) (cl-incf callbacks))))
             (call (car (gptel-runner-run-calls run))))
        (should (eq (gptel-runner-run-state run) 'running))
        (should (eq (gptel-runner-call-state call) 'waiting-feedback))
        (should (eq (gethash 'plan (gptel-runner-run-node-states run))
                    'running))
        (should-not (gptel-runner-get run 'plan))
        (should (= (length (gptel-runner-run-calls run)) 1))
        (should (= (gptel-runner-test--event-count
                    run 'call-waiting-feedback) 1))
        (should (zerop callbacks))
        (gptel-runner-complete-call-from-buffer "approved plan" call)
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (equal (gptel-runner-get run 'plan) "approved plan"))
        (should (equal (gptel-runner-get run 'report) "implemented"))
        (should (= (length (gptel-runner-run-calls run)) 2))
        (should (= callbacks 1))))))

(ert-deftest gptel-runner-pause-after-survives-whole-run-pause ()
  (gptel-runner-test--isolated
    (dolist (agent '(planner implementer))
      (gptel-runner-register-agent agent :preset 'p))
    (let* ((snapshot-directory
            (make-temp-file "gptel-runner-pause-after-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow gated-handoff (:persist t)
              (gptel-runner-sequence
               :id 'handoff
               (gptel-runner-agent-step
                :id 'plan :agent 'planner :prompt "Create the plan"
                :save-as 'plan :pause-after t)
               (gptel-runner-agent-step
                :id 'implement :agent 'implementer
                :prompt (lambda (run _node)
                          (format "Implement: %s"
                                  (gptel-runner-get run 'plan)))
                :save-as 'report)))
            (gptel-runner-fake-queue driver 'planner '(:value "draft plan"))
            (gptel-runner-fake-queue
             driver 'implementer
             (lambda (call)
               (should (string-match-p
                        "final plan" (gptel-runner-call-prompt call)))
               '(:value "implemented")))
            (let* ((run (gptel-runner-start 'gated-handoff :driver driver))
                   (call (car (gptel-runner-run-calls run))))
              (should (eq (gptel-runner-call-state call) 'waiting-feedback))
              (gptel-runner-pause-run run 'test-approval)
              (should (eq (gptel-runner-run-state run) 'paused))
              (gptel-runner-complete-call-from-buffer "final plan" call)
              (should (eq (gptel-runner-run-state run) 'succeeded))
              (should (equal (gptel-runner-get run 'plan) "final plan"))
              (should (equal (gptel-runner-get run 'report) "implemented"))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-snapshot-load-resume-next-session ()
  (gptel-runner-test--isolated
    (dolist (agent '(first second))
      (gptel-runner-register-agent agent :preset 'p))
    (let* ((snapshot-directory (make-temp-file "gptel-runner-snapshot-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create))
           (callbacks 0)
           observed-prompt)
      (unwind-protect
          (progn
            (gptel-runner-defworkflow persisted-handoff (:persist t)
              (gptel-runner-sequence
               :id 'handoff
               (gptel-runner-test--step 'first 'first 'first-result)
               (gptel-runner-test--step 'second 'second 'second-result)))
            (gptel-runner-fake-queue driver 'first '(:value "kept result"))
            (gptel-runner-fake-queue driver 'second '(:manual t))
            (let* ((run (gptel-runner-start
                         'persisted-handoff :goal "ship it" :driver driver
                         :max-calls 5 :max-requests 5
                         :callback (lambda (_run) (cl-incf callbacks))))
                   (file (progn
                           (gptel-runner-record-decision
                            run "Keep the public API small."
                            "It reduces downstream maintenance.")
                           (gptel-runner-pause-run run 'overnight)
                                (gptel-runner-run-snapshot-file run))))
              (should (eq (gptel-runner-run-state run) 'paused))
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (should (file-exists-p file))
              (should (= (file-modes file) #o600))
              (should (= callbacks 0))
              ;; Model a fresh Emacs session: definitions remain loaded, but
              ;; no runtime objects or callbacks survive.
              (setq gptel-runner--runs (make-hash-table :test #'equal))
              (let ((resume-driver (gptel-runner-fake-driver-create)))
                (gptel-runner-fake-queue
                 resume-driver 'second
                 (lambda (call)
                   (setq observed-prompt (gptel-runner-call-prompt call))
                   '(:value "resumed result")))
                (let ((restored
                       (gptel-runner-load-run
                        file (lambda (_run) (cl-incf callbacks)) resume-driver)))
                  (should (eq (gptel-runner-run-state restored) 'paused))
                  (should (equal (gptel-runner-get restored 'first-result)
                                 "kept result"))
                  (should (equal
                           (mapcar (lambda (entry) (plist-get entry :text))
                                   (gptel-runner-decisions restored))
                           '("Keep the public API small.")))
                  (should-not (gptel-runner-run-calls restored))
                  (should (equal
                           (mapcar #'gptel-runner-event-type
                                   (gptel-runner-run-events restored))
                           '(node-handoff snapshot-loaded)))
                  (gptel-runner-resume-run restored "Use the smaller API")
                  (should (eq (gptel-runner-run-state restored) 'succeeded))
                  (should (string-match-p "Use the smaller API"
                                          observed-prompt))
                  (should (string-match-p "Keep the public API small"
                                          observed-prompt))
                  (should (equal (gptel-runner-get restored 'second-result)
                                 "resumed result"))
                  (should (= callbacks 1))
                  (should (= (gptel-runner-budget-calls
                              (gptel-runner-run-budget restored)) 3))
                  (should (= (gptel-runner-budget-requests
                              (gptel-runner-run-budget restored)) 3))
                  (should (= (length (gptel-runner-run-calls restored)) 1))
                  (should (eq (gptel-runner-call-state
                               (car (gptel-runner-run-calls restored)))
                              'succeeded))))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-snapshot-reopens-redefined-generated-nodes ()
  (gptel-runner-test--isolated
    (let* ((gptel-runner-snapshot-directory (make-temp-file "runner-layout-" t))
           (driver (gptel-runner-fake-driver-create))
           (define (lambda ()
                     (gptel-runner-defworkflow implicit-ids ()
                       (gptel-runner-sequence
                        (gptel-runner-elisp-step :id 'explicit :function #'ignore)
                        (gptel-runner-branch
                         :predicate #'always
                         :then (gptel-runner-agent-step
                                :agent 'reader :prompt "Inspect" :save-as 'result)))))))
      (unwind-protect
          (progn
            (gptel-runner-register-agent 'reader :preset nil)
            (funcall define)
            (gptel-runner-fake-queue driver 'reader '(:manual t))
            (let* ((run (gptel-runner-start 'implicit-ids :driver driver))
                   (ids (gptel-runner-map-nodes #'gptel-runner-node-id run))
                   (file (progn (gptel-runner-pause-run run)
                                (gptel-runner-run-snapshot-file run))))
              (gptel-runner-forget-run run)
              (let* ((saved (gptel-runner-store--read-file file))
                     (legacy (expand-file-name "legacy.el" gptel-runner-snapshot-directory))
                     (mapping (plist-get (plist-get saved :run) :generated-node-ids)))
                (should (equal (cdr mapping) (remq 'explicit (copy-sequence ids))))
                (with-temp-file legacy
                  (prin1 (plist-put (copy-sequence saved) :version 2) (current-buffer)))
                (funcall define)
                (let* ((fresh (gptel-runner-map-nodes #'gptel-runner-node-id 'implicit-ids))
                       (restored (gptel-runner-load-run file nil driver)))
                  (should-not (equal fresh ids))
                  (should (equal (gptel-runner-map-nodes #'gptel-runner-node-id restored) ids))
                  (gptel-runner-fake-queue driver 'reader '(:value "Resumed"))
                  (gptel-runner-resume-run restored)
                  (should (equal (gptel-runner-get restored 'result) "Resumed"))
                  (should (eq (gptel-runner-node-state restored (car (last ids))) 'succeeded))
                  (should (equal fresh (gptel-runner-map-nodes #'gptel-runner-node-id
                                                             'implicit-ids)))
                  (gptel-runner-forget-run restored))
                ;; V2 checkpoints still use the original registered IDs.
                (should-error (gptel-runner-load-run legacy nil driver) :type 'user-error)
                (gptel-runner-defworkflow implicit-ids ()
                  (gptel-runner-agent-step :agent 'reader :prompt "Changed layout"))
                (should-error (gptel-runner-load-run file nil driver) :type 'user-error))))
        (delete-directory gptel-runner-snapshot-directory t)))))

(ert-deftest gptel-runner-extended-repeat-limit-survives-snapshot-load ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((snapshot-directory (make-temp-file "gptel-runner-extend-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow persisted-extension (:persist t)
              (gptel-runner-repeat-until
               :id 'cycle :max 1 :until (lambda (_run) nil)
               :collect-keys '(result) :save-history-as 'history
               :body (gptel-runner-test--step 'work 'worker 'result)))
            (gptel-runner-fake-queue
             driver 'worker '(:value "first") '(:value "second"))
            (let ((run (gptel-runner-start
                        'persisted-extension :driver driver)))
              (gptel-runner-extend-repeat run 'cycle 1)
              (should (eq (gptel-runner-run-state run) 'failed))
              (should (= (gptel-runner-iteration run 'cycle) 2))
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (let ((file (gptel-runner-run-snapshot-file run)))
                (setq gptel-runner--runs (make-hash-table :test #'equal))
                (let ((restored-driver (gptel-runner-fake-driver-create)))
                  (gptel-runner-fake-queue
                   restored-driver 'worker '(:value "third"))
                  (let ((restored
                         (gptel-runner-load-run file nil restored-driver)))
                    (should (eq (gptel-runner-run-state restored) 'failed))
                    (should
                     (equal
                      (gptel-runner-run-extension-context restored)
                      '(:kind repeat :node-id cycle
                        :additional-iterations 1
                        :additional-requests nil :additional-calls nil
                        :additional-duration nil)))
                    (should (= (gethash
                                'cycle
                                (gptel-runner-run-repeat-limits restored))
                               2))
                    (gptel-runner-extend-repeat restored 'cycle 1)
                    (should (= (gptel-runner-iteration restored 'cycle) 3))
                    (should
                     (equal
                      (gptel-runner-get restored 'history)
                      '((:iteration 1 :values ((result . "first")))
                        (:iteration 2 :values ((result . "second")))
                        (:iteration 3 :values ((result . "third"))))))
                    (should
                     (eq (gptel-runner-test--wait-for-snapshot restored)
                         'clean)))))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-run-budget-extension-survives-snapshot-load ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((snapshot-directory (make-temp-file "gptel-runner-budget-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow persisted-budget (:persist t)
              (gptel-runner-repeat-until
               :id 'review-cycle :max 5
               :until (lambda (run)
                        (equal (gptel-runner-get run 'result) "pass"))
               :collect-keys '(result) :save-history-as 'history
               :body (gptel-runner-test--step 'work 'worker 'result)))
            (gptel-runner-fake-queue driver 'worker '(:value "revise"))
            (let ((run (gptel-runner-start
                        'persisted-budget :driver driver :max-calls 1)))
              (should (eq (gptel-runner-run-state run) 'failed))
              (should (= (gptel-runner-iteration run 'review-cycle) 1))
              (should (equal (gptel-runner-run-terminal-data run)
                             '(:type budget :kind calls :limit 1
                               :requests 1 :calls 1)))
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (let ((file (gptel-runner-run-snapshot-file run)))
                (setq gptel-runner--runs (make-hash-table :test #'equal))
                (let ((restored-driver (gptel-runner-fake-driver-create)))
                  (gptel-runner-fake-queue
                   restored-driver 'worker '(:value "pass"))
                  (let ((restored
                         (gptel-runner-load-run file nil restored-driver)))
                    (should-not (gptel-runner-run-calls restored))
                    (should (equal (gptel-runner-run-terminal-data restored)
                                   '(:type budget :kind calls :limit 1
                                     :requests 1 :calls 1)))
                    ;; Snapshots written before terminal-data was added have
                    ;; to infer the exhausted finite budget from accounting.
                    (setf (gptel-runner-run-terminal-data restored) nil)
                    (gptel-runner-extend
                     (gptel-runner-run-id restored) :additional-calls 1)
                    (should (eq (gptel-runner-run-state restored) 'succeeded))
                    (should (= (gptel-runner-iteration
                                restored 'review-cycle) 2))
                    (should (= (length (gptel-runner-run-calls restored)) 1))
                    (should
                     (equal
                      (gptel-runner-get restored 'history)
                      '((:iteration 1 :values ((result . "revise")))
                        (:iteration 2 :values ((result . "pass"))))))
                    (should (= (gptel-runner-test--event-count
                                restored 'run-extended) 1))
                    (should
                     (eq (gptel-runner-test--wait-for-snapshot restored)
                         'clean)))))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-persistence-requires-named-workflow ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (should-error
     (gptel-runner-start
      (gptel-runner-test--step 'work 'worker)
     :driver (gptel-runner-fake-driver-create) :persist t)
     :type 'user-error)))

(ert-deftest gptel-runner-restored-unfinished-call-restarts-statelessly ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((snapshot-directory (make-temp-file "gptel-runner-feedback-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow persisted-feedback (:persist t)
              (gptel-runner-agent-step
               :id 'work :agent 'worker :prompt "work" :save-as 'report))
            (gptel-runner-fake-queue driver 'worker '(:manual t))
            (let* ((run (gptel-runner-start 'persisted-feedback
                                            :driver driver))
                   (call (car (gptel-runner-run-calls run))))
              (gptel-runner-pause-call call 'feedback)
              (gptel-runner-pause-run run 'overnight)
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (setq gptel-runner--runs (make-hash-table :test #'equal))
              (let ((resume-driver (gptel-runner-fake-driver-create)))
                (gptel-runner-fake-queue
                 resume-driver 'worker '(:value "restarted result"))
                (let ((restored
                       (gptel-runner-load-run
                        (gptel-runner-run-snapshot-file run)
                        nil resume-driver)))
                  (should-not (gptel-runner-run-calls restored))
                  (gptel-runner-resume-run restored)
                  (should (eq (gptel-runner-run-state restored) 'succeeded))
                  (should (equal (gptel-runner-get restored 'report)
                                 "restarted result"))
                  (should (= (length (gptel-runner-run-calls restored)) 1))))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-checkpoints-are-coalesced-and-save-latest-state ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((snapshot-directory (make-temp-file "gptel-runner-coalesce-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (gptel-runner-checkpoint-delay 0.02)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow coalesced-save (:persist t)
              (gptel-runner-agent-step
               :id 'work :agent 'worker :prompt "work" :save-as 'report))
            (gptel-runner-fake-queue driver 'worker '(:manual t))
            (let ((run (gptel-runner-start 'coalesced-save :driver driver)))
              (gptel-runner-put run 'progress "one")
              (gptel-runner-put run 'progress "two")
              (should (eq (gptel-runner-store-save-status run) 'pending))
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (let* ((snapshot
                      (gptel-runner-store--read-file
                       (gptel-runner-run-snapshot-file run)))
                     (blackboard
                      (plist-get (plist-get snapshot :run) :blackboard)))
                (should (equal (cdr (assq 'progress blackboard)) "two")))
              (should (= (gptel-runner-test--event-count
                          run 'snapshot-saved)
                         1))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-explicit-save-does-not-write-synchronously ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((snapshot-directory (make-temp-file "gptel-runner-queued-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow queued-save ()
              (gptel-runner-agent-step
               :id 'work :agent 'worker :prompt "work"))
            (gptel-runner-fake-queue driver 'worker '(:value "done"))
            (let* ((run (gptel-runner-start 'queued-save :driver driver))
                   (file
                    (cl-letf (((symbol-function
                                'gptel-runner-store--begin)
                               (lambda (_coordinator)
                                 (ert-fail "save began synchronously"))))
                      (gptel-runner-save-run run))))
              (should (stringp file))
              (should-not (file-exists-p file))
              (should (eq (gptel-runner-store-save-status run) 'pending))
              (gptel-runner-store-flush-pending)
              (should (eq (gptel-runner-store-save-status run) 'clean))
              (should (file-exists-p file))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-v1-snapshot-is-rejected ()
  (let ((file (make-temp-file "gptel-runner-v1-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (prin1 '(:format gptel-runner-snapshot :version 1 :run nil)
                   (current-buffer)))
          (should-error (gptel-runner-store--read-file file)
                        :type 'user-error))
      (delete-file file))))

(ert-deftest gptel-runner-save-error-preserves-snapshot-and-can-retry ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((snapshot-directory (make-temp-file "gptel-runner-error-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow retry-save ()
              (gptel-runner-agent-step
               :id 'work :agent 'worker :prompt "work"))
            (gptel-runner-fake-queue driver 'worker '(:value "done"))
            (let ((run (gptel-runner-start 'retry-save :driver driver)))
              (gptel-runner-put run 'progress "old")
              (gptel-runner-save-run run)
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (with-temp-buffer
                (gptel-runner-put run 'unreadable (current-buffer))
                (gptel-runner-save-run run)
                (should (eq (gptel-runner-test--wait-for-snapshot run)
                            'error)))
              (let* ((old-snapshot
                      (gptel-runner-store--read-file
                       (gptel-runner-run-snapshot-file run)))
                     (old-board
                      (plist-get (plist-get old-snapshot :run) :blackboard)))
                (should (equal (cdr (assq 'progress old-board)) "old"))
                (should-not (assq 'unreadable old-board)))
              (remhash 'unreadable (gptel-runner-run-blackboard run))
              (gptel-runner-put run 'progress "new")
              (gptel-runner-save-run run)
              (should (eq (gptel-runner-test--wait-for-snapshot run) 'clean))
              (let* ((new-snapshot
                      (gptel-runner-store--read-file
                       (gptel-runner-run-snapshot-file run)))
                     (new-board
                      (plist-get (plist-get new-snapshot :run) :blackboard)))
                (should (equal (cdr (assq 'progress new-board)) "new")))
              (should (= (gptel-runner-test--event-count
                          run 'snapshot-error)
                         1))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-state-changing-during-save-queues-new-generation ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((snapshot-directory (make-temp-file "gptel-runner-generation-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow generation-save ()
              (gptel-runner-agent-step
               :id 'work :agent 'worker :prompt "work"))
            (gptel-runner-fake-queue driver 'worker '(:value "done"))
            (let* ((run (gptel-runner-start 'generation-save :driver driver))
                   (_old (gptel-runner-put run 'progress "old"))
                   (_file (gptel-runner-save-run run))
                   (coordinator
                    (gethash run gptel-runner-store--coordinators)))
              ;; Begin generation one, then change state before it commits.
              (gptel-runner-store--cancel-timer coordinator)
              (gptel-runner-store--begin coordinator)
              (gptel-runner-store--cancel-timer coordinator)
              (gptel-runner-put run 'progress "new")
              (gptel-runner-store--write-slice coordinator t)
              (should (eq (gptel-runner-store-save-status run) 'pending))
              (gptel-runner-store--cancel-timer coordinator)
              (gptel-runner-store--begin coordinator)
              (gptel-runner-store--cancel-timer coordinator)
              (gptel-runner-store--write-slice coordinator t)
              (should (eq (gptel-runner-store-save-status run) 'clean))
              (let* ((snapshot
                      (gptel-runner-store--read-file
                       (gptel-runner-run-snapshot-file run)))
                     (blackboard
                      (plist-get (plist-get snapshot :run) :blackboard)))
                (should (equal (cdr (assq 'progress blackboard)) "new")))
              (should (= (gptel-runner-test--event-count
                          run 'snapshot-saved)
                         2))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-forget-cancels-a-queued-save ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (let* ((snapshot-directory (make-temp-file "gptel-runner-cancel-save-" t))
           (gptel-runner-snapshot-directory snapshot-directory)
           (driver (gptel-runner-fake-driver-create)))
      (unwind-protect
          (progn
            (gptel-runner-defworkflow cancelled-save ()
              (gptel-runner-agent-step
               :id 'work :agent 'worker :prompt "work"))
            (gptel-runner-fake-queue driver 'worker '(:value "done"))
            (let* ((run (gptel-runner-start 'cancelled-save :driver driver))
                   (file (gptel-runner-save-run run)))
              (should (eq (gptel-runner-store-save-status run) 'pending))
              (gptel-runner-forget-run run t)
              (accept-process-output nil 0.02)
              (should-not (file-exists-p file))
              (should-not
               (gethash run gptel-runner-store--coordinators))))
        (delete-directory snapshot-directory t)))))

(ert-deftest gptel-runner-dashboard-groups-workflows-runs-and-calls ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (gptel-runner-defworkflow alpha-workflow ()
      (gptel-runner-agent-step
       :id 'alpha-step :agent 'worker :prompt "alpha"))
    (gptel-runner-defworkflow empty-workflow ()
      (gptel-runner-agent-step
       :id 'empty-step :agent 'worker :prompt "empty"))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:value "done"))
      (let* ((run (gptel-runner-start 'alpha-workflow :driver driver))
             (call (car (gptel-runner-run-calls run)))
             (entries (gptel-runner-ui--entries))
             (ids (mapcar #'car entries)))
        (should (equal ids
                       (list '(workflow alpha-workflow)
                             (list 'run (gptel-runner-run-id run))
                             (list 'call (gptel-runner-call-id call))
                             '(workflow empty-workflow))))
        (should (equal (aref (cadr (nth 1 entries)) 0)
                       (concat "▾ " (gptel-runner-run-id run))))
        (should (equal (aref (cadr (nth 2 entries)) 0) "    alpha-step"))
        (with-temp-buffer
          (gptel-runner-dashboard-mode)
          (tabulated-list-print t)
          (should (string-match-p "alpha-workflow" (buffer-string)))
          (should (string-match-p (gptel-runner-run-id run)
                                  (buffer-string)))
          (should (string-match-p "empty-workflow" (buffer-string))))))))

(ert-deftest gptel-runner-dashboard-groups-old-runs-and-shows-remaining-budgets ()
  (gptel-runner-test--isolated
    (gptel-runner-defworkflow archived () (gptel-runner-sequence))
    (let* ((gptel-runner-dashboard-columns '(requests calls))
           (old (gptel-runner-start 'archived :max-calls 0))
           (new (gptel-runner-start 'archived :max-requests 3)))
      (setf (gptel-runner-run-started-at old) 1
            (gptel-runner-run-started-at new) 2)
      (gptel-runner-unregister-workflow 'archived)
      (should (equal (gptel-runner-ui--local-entries)
                     (list (list (list 'run (gptel-runner-run-id new)) ["3" "∞"])
                           (list (list 'run (gptel-runner-run-id old)) ["∞" "0"])))))))

(ert-deftest gptel-runner-dashboard-columns-are-configurable-as-a-set ()
  (let ((gptel-runner-dashboard-columns '(state workflow call)))
    (should (equal
             (mapcar #'car (append (gptel-runner-ui--format) nil))
             '("Workflow" "Call" "State")))
    (should (= (length
                (cadr (gptel-runner-ui--workflow-entry 'workflow 2)))
               3)))
  (let ((gptel-runner-dashboard-columns '(bogus workflow)))
    (should-error (gptel-runner-ui--format) :type 'user-error))
  (let ((gptel-runner-dashboard-columns nil))
    (should-error (gptel-runner-ui--format) :type 'user-error)))

(ert-deftest gptel-runner-dashboard-keeps-only-primary-bindings ()
  (dolist (binding
           '(("RET" . gptel-runner-dashboard-open-at-point)
             ("?" . gptel-runner-dashboard-menu)
             ("g" . gptel-runner-dashboard-refresh)))
    (should (eq (lookup-key gptel-runner-dashboard-mode-map
                            (kbd (car binding)))
                (cdr binding))))
  (dolist (key '("a" "b" "c" "d" "e" "k" "K" "l" "p" "P" "r" "s"
                 "t" "T" "v" "V" "x" "X" "C"))
    ;; Preserve inherited navigation such as p for previous-line.
    (should (eq (lookup-key gptel-runner-dashboard-mode-map (kbd key))
                (lookup-key tabulated-list-mode-map (kbd key))))))

(ert-deftest gptel-runner-dashboard-ret-opens-row-inspection-target ()
  (let ((call (gptel-runner-call-create
               :node (gptel-runner-node-create :kind 'agent)))
        visited inspected)
    (cl-letf (((symbol-function 'gptel-runner-ui--call-at-point)
               (lambda () call))
              ((symbol-function 'gptel-runner-dashboard-visit-worker)
               (lambda () (setq visited t)))
              ((symbol-function 'gptel-runner-dashboard-inspect-events)
               (lambda () (setq inspected t))))
      (gptel-runner-dashboard-open-at-point)
      (should visited)
      (should-not inspected)
      (setq visited nil)
      (setf (gptel-runner-node-kind (gptel-runner-call-node call)) 'elisp)
      (gptel-runner-dashboard-open-at-point)
      (should-not visited)
      (should inspected))
    (setq visited nil inspected nil)
    (cl-letf (((symbol-function 'gptel-runner-ui--call-at-point)
               (lambda () nil))
              ((symbol-function 'gptel-runner-dashboard-visit-worker)
               (lambda () (setq visited t)))
              ((symbol-function 'gptel-runner-dashboard-inspect-events)
               (lambda () (setq inspected t))))
      (gptel-runner-dashboard-open-at-point)
      (should-not visited)
      (should inspected))))

(ert-deftest gptel-runner-dashboard-menu-contains-grouped-actions ()
  (with-temp-buffer
    (gptel-runner-dashboard-mode)
    (let ((suffixes (transient-suffixes 'gptel-runner-dashboard-menu)))
      (dolist (binding
               '(("e" . gptel-runner-dashboard-inspect-events)
                 ("v" . gptel-runner-dashboard-visit-worker)
                 ("p" . gptel-runner-dashboard-pause-call)
                 ("S" . gptel-runner-dashboard-steer)
                 ("a" . gptel-runner-dashboard-complete-call)
                 ("k" . gptel-runner-dashboard-abort-call)
                 ("P" . gptel-runner-dashboard-pause-run)
                 ("r" . gptel-runner-dashboard-resume-run)
                 ("t" . gptel-runner-dashboard-retry-run)
                 ("R" . gptel-runner-dashboard-rerun)
                 ("T" . gptel-runner-dashboard-retry-node)
                 ("b" . gptel-runner-dashboard-extend-run)
                 ("c" . gptel-runner-dashboard-continue-run)
                 ("K" . gptel-runner-dashboard-abort-run)
                 ("s" . gptel-runner-dashboard-save-run)
                 ("l" . gptel-runner-dashboard-load-snapshot)
                 ("d" . gptel-runner-add-decision)
                 ("V" . gptel-runner-dashboard-toggle-column)
                 ("x" . gptel-runner-dashboard-forget-run)
                 ("X" . gptel-runner-dashboard-forget-workflow)
                 ("C" . gptel-runner-dashboard-clear-finished)
                 ("g" . gptel-runner-dashboard-refresh)))
        (let ((suffix (should (object-assoc (car binding) 'key suffixes))))
          (should (eq (oref suffix command) (cdr binding))))))))

(ert-deftest gptel-runner-dashboard-retries-selected-node-with-feedback ()
  (let* ((run (gptel-runner-run-create :state 'blocked))
         (node (gptel-runner-node-create :id 'review))
         (call (gptel-runner-call-create :run run :node node))
         arguments refreshed)
    (cl-letf (((symbol-function 'gptel-runner-ui--call-at-point) (lambda () call))
              ((symbol-function 'read-string) (lambda (&rest _) "Fixed tests"))
              ((symbol-function 'gptel-runner-retry)
               (lambda (&rest args) (setq arguments args)))
              ((symbol-function 'revert-buffer) (lambda (&rest _) (setq refreshed t))))
      (gptel-runner-dashboard-retry-node)
      (should (equal arguments (list run :from-node 'review :feedback "Fixed tests")))
      (should refreshed))))

(ert-deftest gptel-runner-dashboard-extends-the-unhandled-repeat ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker)
    (let ((driver (gptel-runner-fake-driver-create))
          (gptel-runner-dashboard-columns '(state)))
      (gptel-runner-fake-queue driver 'worker '(:value "revise") '(:value "pass"))
      (let* ((run
              (gptel-runner-start
               (gptel-runner-finalize
                :max-duration 30
                :body (gptel-runner-sequence
                       (gptel-runner-try
                        :body (gptel-runner-repeat-until
                               :id 'handled :max 1
                               :body (gptel-runner-elisp-step :function #'ignore))
                        :catch (gptel-runner-elisp-step :function #'ignore))
                       (gptel-runner-repeat-until
                        :id 'review-cycle :max 1
                        :until (lambda (r) (equal (gptel-runner-get r 'result) "pass"))
                        :body (gptel-runner-test--step 'review 'worker 'result)))
                :finally (gptel-runner-elisp-step :id 'report :function #'ignore))
               :driver driver :max-requests 1 :max-calls 2))
             (state (aref (cadr (gptel-runner-ui--run-entry run)) 0))
             (answers '(1 1 0)))
        (should (equal state "failed · repeat limit · ? b"))
        (should (string-search "review-cycle" (get-text-property 0 'help-echo state)))
        (should (eq (gptel-runner-node-state run 'report) 'skipped))
        (cl-letf (((symbol-function 'gptel-runner-ui--run-at-point) (lambda () run))
                  ((symbol-function 'read-number) (lambda (&rest _) (pop answers)))
                  ((symbol-function 'revert-buffer) #'ignore))
          (should (gptel-runner-ui--extendable-run-at-point-p))
          (gptel-runner-dashboard-extend-run))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (= (gptel-runner-iteration run 'review-cycle) 2))
        (should (= (gethash 'handled (gptel-runner-run-repeat-limits run)) 1))
        (should (eq (gptel-runner-node-state run 'report) 'succeeded))))))

(ert-deftest gptel-runner-dashboard-extends-legacy-repeat-without-extra-budgets ()
  (gptel-runner-test--isolated
    (let ((run (gptel-runner-start
                (gptel-runner-repeat-until
                 :id 'cycle :max 1
                 :until (lambda (r) (= (gptel-runner-iteration r 'cycle) 2))
                 :body (gptel-runner-elisp-step :function #'ignore))
                :max-requests 10)))
      (setf (gptel-runner-run-terminal-data run) '(:type iteration-budget :max 1))
      (cl-letf (((symbol-function 'gptel-runner-ui--run-at-point) (lambda () run))
                ((symbol-function 'read-number) (lambda (_prompt default) default))
                ((symbol-function 'revert-buffer) #'ignore))
        (gptel-runner-dashboard-extend-run))
      (should (eq (gptel-runner-run-state run) 'succeeded))
      (should (= (gptel-runner-budget-max-requests (gptel-runner-run-budget run)) 10)))))

(ert-deftest gptel-runner-dashboard-offers-request-extension-on-deferred-run ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker)
    (let ((driver (gptel-runner-fake-driver-create))
          (gptel-runner-dashboard-columns '(state)))
      (gptel-runner-fake-queue driver 'worker '(:value "pass"))
      (let ((run (gptel-runner-start
                  (gptel-runner-finalize
                   :max-duration 30
                   :body (gptel-runner-test--step 'review 'worker)
                   :finally (gptel-runner-elisp-step :id 'report :function #'ignore))
                  :driver driver :max-requests 0)))
        (should (equal (aref (cadr (gptel-runner-ui--run-entry run)) 0)
                       "failed · request limit · ? b"))
        (cl-letf (((symbol-function 'gptel-runner-ui--run-at-point) (lambda () run))
                  ((symbol-function 'read-number) (lambda (&rest _) 1))
                  ((symbol-function 'revert-buffer) #'ignore))
          (should (gptel-runner-ui--extendable-run-at-point-p))
          (gptel-runner-dashboard-extend-run))
        (should (eq (gptel-runner-run-state run) 'succeeded))
        (should (eq (gptel-runner-node-state run 'report) 'succeeded))))))

(ert-deftest gptel-runner-dashboard-menu-actions-follow-row-state ()
  (let* ((workflow (gptel-runner-workflow-create :name 'menu-workflow))
         (run (gptel-runner-run-create
               :workflow workflow :state 'paused
               :budget (gptel-runner-budget-create :max-calls 2)))
         (call (gptel-runner-call-create
                :run run :state 'waiting-feedback
                :node (gptel-runner-node-create :kind 'agent)
                :buffer (current-buffer))))
    (cl-letf (((symbol-function 'gptel-runner-ui--run-at-point)
               (lambda () run))
              ((symbol-function 'gptel-runner-ui--call-at-point)
               (lambda () call)))
      (should (gptel-runner-ui--worker-at-point-p))
      (should (gptel-runner-ui--completable-call-at-point-p))
      (should-not (gptel-runner-ui--pausable-call-at-point-p))
      (should (gptel-runner-ui--resumable-run-at-point-p))
      (should (gptel-runner-ui--extendable-run-at-point-p))
      (should-not (gptel-runner-ui--pausable-run-at-point-p))
      (setf (gptel-runner-call-state call) 'running
            (gptel-runner-run-state run) 'running)
      (should (gptel-runner-ui--pausable-call-at-point-p))
      (setf (gptel-runner-node-kind (gptel-runner-call-node call)) 'elisp)
      (should-not (gptel-runner-ui--pausable-call-at-point-p))
      (setf (gptel-runner-node-kind (gptel-runner-call-node call)) 'agent)
      (should (gptel-runner-ui--pausable-run-at-point-p))
      (should (gptel-runner-ui--extendable-run-at-point-p))
      (should-not (gptel-runner-ui--completable-call-at-point-p))
      (should-not (gptel-runner-ui--resumable-run-at-point-p))
      (should-not (gptel-runner-ui--retryable-node-at-point-p))
      (setf (gptel-runner-run-state run) 'failed)
      (should (gptel-runner-ui--retryable-run-at-point-p))
      (should (gptel-runner-ui--retryable-node-at-point-p))
      (should (gptel-runner-ui--continuable-run-at-point-p))
      (should-not (gptel-runner-ui--extendable-run-at-point-p))
      (setf (gptel-runner-budget-calls (gptel-runner-run-budget run)) 2
            (gptel-runner-run-terminal-data run)
            '(:type budget :kind calls :limit 2))
      (should (gptel-runner-ui--extendable-run-at-point-p))
      (should-not (gptel-runner-ui--abortable-run-at-point-p)))))

(ert-deftest gptel-runner-dashboard-shows-active-tool-name ()
  (let* ((gptel-runner-dashboard-columns '(state))
         (run (gptel-runner-run-create
               :id "run" :iterations (make-hash-table :test #'equal)
               :budget (gptel-runner-budget-create)))
         (node (gptel-runner-node-create :id 'work))
         (call (gptel-runner-call-create
                :id "call" :run run :node node :state 'waiting-tool
                :tool-names '("AskUserQuestion")))
         (state-cell (aref (cadr (gptel-runner-ui--call-entry run call)) 0)))
    (should (equal (substring-no-properties state-cell)
                   "Calling AskUserQuestion..."))
    (should (eq (get-text-property 0 'face state-cell) 'warning))))

(ert-deftest gptel-runner-dashboard-long-values-remain-column-aligned ()
  (let ((gptel-runner-dashboard-columns '(workflow run node state)))
    (with-temp-buffer
      (gptel-runner-dashboard-mode)
      (setq tabulated-list-entries
            (list
             (list '(workflow long)
                   (gptel-runner-ui--row-vector
                    '((workflow . "this-is-a-very-long-workflow-name")
                      (state . "1 run"))))
             (list '(run "run-1")
                   (gptel-runner-ui--row-vector
                    '((run . "  run-1") (state . "succeeded"))))
             (list '(call "call-2")
                   (gptel-runner-ui--row-vector
                    '((node . "    this-is-a-very-long-node-name")
                      (state . "running"))))))
      (tabulated-list-print t)
      (let* ((lines (split-string (buffer-string) "\n" t))
             (workflow-column (string-match "1 run" (nth 0 lines)))
             (run-column (string-match "succeeded" (nth 1 lines)))
             (node-column (string-match "running" (nth 2 lines)))
             (workflow-cell (aref (cadr (nth 0 tabulated-list-entries)) 0)))
        (should (= workflow-column run-column node-column))
        (should (<= (string-width workflow-cell) 22))
        (should (string-suffix-p "…" workflow-cell))
        (should (equal (get-text-property 0 'help-echo workflow-cell)
                       "this-is-a-very-long-workflow-name"))))))

(ert-deftest gptel-runner-dashboard-configures-auto-refresh-timer ()
  (let ((gptel-runner-dashboard-refresh-interval 3.5)
        (timer (timer-create)) scheduled cancelled (refreshes 0))
    (cl-letf (((symbol-function 'run-with-timer)
               (lambda (delay repeat function buffer)
                 (setq scheduled (list delay repeat function buffer))
                 timer))
              ((symbol-function 'cancel-timer)
               (lambda (candidate) (setq cancelled candidate))))
      (with-temp-buffer
        (gptel-runner-dashboard-mode)
        (should (equal (seq-take scheduled 3)
                       '(3.5 3.5
                         gptel-runner-dashboard--refresh-buffer)))
        (should (eq (nth 3 scheduled) (current-buffer)))
        (should (eq gptel-runner-dashboard--refresh-timer timer))
        (cl-letf (((symbol-function 'gptel-runner-dashboard-refresh)
                   (lambda () (cl-incf refreshes))))
          (funcall (nth 2 scheduled) (nth 3 scheduled))
          (should (zerop refreshes))
          (save-window-excursion
            (set-window-buffer (selected-window) (current-buffer))
            (funcall (nth 2 scheduled) (nth 3 scheduled))
            (should (= refreshes 1)))
          (funcall (nth 2 scheduled) (nth 3 scheduled))
          (should (= refreshes 1)))
        (fundamental-mode)
        (should (eq cancelled timer))
        (cl-letf (((symbol-function 'gptel-runner-dashboard-refresh)
                   (lambda () (cl-incf refreshes))))
          (funcall (nth 2 scheduled) (nth 3 scheduled))
          (should (= refreshes 1)))))))

(ert-deftest gptel-runner-dashboard-auto-refresh-can-be-disabled ()
  (let ((gptel-runner-dashboard-refresh-interval nil)
        scheduled)
    (cl-letf (((symbol-function 'run-with-timer)
               (lambda (&rest arguments) (setq scheduled arguments))))
      (with-temp-buffer
        (gptel-runner-dashboard-mode)
        (should-not scheduled)
        (should-not gptel-runner-dashboard--refresh-timer)))))

(ert-deftest gptel-runner-dashboard-rejects-invalid-refresh-interval ()
  (dolist (interval '(0 -1 invalid))
    (let ((gptel-runner-dashboard-refresh-interval interval))
      (with-temp-buffer
        (should-error (gptel-runner-dashboard-mode) :type 'user-error)))))

(ert-deftest gptel-runner-dashboard-refresh-preserves-window-position ()
  (let ((gptel-runner-dashboard-refresh-interval nil)
        (gptel-runner-dashboard-columns '(workflow state))
        (dashboard (generate-new-buffer " *gptel-runner-dashboard-test*"))
        (other (generate-new-buffer " *gptel-runner-other-test*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let* ((other-window (selected-window))
                 (dashboard-window (split-window other-window))
                 point-id start-id)
            (set-window-buffer other-window other)
            (set-window-buffer dashboard-window dashboard)
            (with-current-buffer dashboard
              (gptel-runner-dashboard-mode)
              (setq tabulated-list-entries
                    (mapcar
                     (lambda (number)
                       (list (list 'workflow number)
                             (vector (format "workflow-%d" number) "1 run")))
                     (number-sequence 1 40)))
              (tabulated-list-print)
              (goto-char (point-min))
              (forward-line 15)
              (set-window-start dashboard-window (point) t)
              (setq start-id (tabulated-list-get-id))
              (forward-line 5)
              (move-to-column 7)
              (set-window-point dashboard-window (point))
              (setq point-id (tabulated-list-get-id))
              ;; A non-selected window has its own point, distinct from the
              ;; buffer point used by the timer callback.
              (goto-char (point-min)))
            (gptel-runner-dashboard--refresh-buffer dashboard)
            (with-current-buffer dashboard
              (should (equal
                       (get-text-property (window-point dashboard-window)
                                          'tabulated-list-id)
                       point-id))
              (should (= (save-excursion
                           (goto-char (window-point dashboard-window))
                           (current-column))
                         7))
              (should (equal
                       (get-text-property (window-start dashboard-window)
                                          'tabulated-list-id)
                       start-id)))))
      (kill-buffer dashboard)
      (kill-buffer other))))

(ert-deftest gptel-runner-forget-run-and-workflow-clean-session-noise ()
  (gptel-runner-test--isolated
    (gptel-runner-register-agent 'worker :preset 'p)
    (gptel-runner-defworkflow disposable-workflow ()
      (gptel-runner-agent-step
       :id 'work :agent 'worker :prompt "work"))
    (let ((driver (gptel-runner-fake-driver-create))
          (snapshot (make-temp-file "gptel-runner-forget-")))
      (unwind-protect
          (progn
            (gptel-runner-fake-queue driver 'worker '(:value "done"))
            (let* ((run (gptel-runner-start 'disposable-workflow
                                            :driver driver))
                   (call (car (gptel-runner-run-calls run)))
                   (worker-buffer (generate-new-buffer " *runner-worker*"))
                   (events-buffer
                    (get-buffer-create
                     (format "*gptel-runner events:%s*"
                             (gptel-runner-run-id run)))))
              (setf (gptel-runner-call-buffer call) worker-buffer
                    (gptel-runner-run-snapshot-file run) snapshot)
              (gptel-runner-forget-workflow 'disposable-workflow)
              (should-not (gethash 'disposable-workflow
                                   gptel-runner--workflows))
              (should-not (gethash (gptel-runner-run-id run)
                                   gptel-runner--runs))
              (should-not (buffer-live-p worker-buffer))
              (should-not (buffer-live-p events-buffer))
              ;; Forgetting dashboard state preserves durable recovery data
              ;; unless snapshot deletion was explicitly requested.
              (should (file-exists-p snapshot)))
            (gptel-runner-defworkflow disposable-workflow ()
              (gptel-runner-agent-step
               :id 'work :agent 'worker :prompt "work"))
            (gptel-runner-fake-queue driver 'worker '(:value "done again"))
            (let ((run (gptel-runner-start 'disposable-workflow
                                           :driver driver)))
              (setf (gptel-runner-run-snapshot-file run) snapshot)
              (gptel-runner-forget-run run t)
              (should-not (file-exists-p snapshot))))
        (when (file-exists-p snapshot) (delete-file snapshot))))
    (gptel-runner-defworkflow active-workflow ()
      (gptel-runner-agent-step
       :id 'active :agent 'worker :prompt "wait"))
    (let ((driver (gptel-runner-fake-driver-create)))
      (gptel-runner-fake-queue driver 'worker '(:manual t))
      (let ((run (gptel-runner-start 'active-workflow :driver driver)))
        (should-error (gptel-runner-forget-run run) :type 'user-error)
        (should-error (gptel-runner-forget-workflow 'active-workflow)
                      :type 'user-error)
        (gptel-runner-abort-run run)
        (gptel-runner-forget-workflow 'active-workflow)
        (should-not (gethash 'active-workflow gptel-runner--workflows))))))

(provide 'gptel-runner-test)
;;; gptel-runner-test.el ends here
