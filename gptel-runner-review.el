;;; gptel-runner-review.el --- Structured review helpers -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Provider schema hint, authoritative JSON parser, semantic validation, and
;; stable progress keys for implementation/review workflows.

;;; Code:

(require 'json)
(require 'seq)
(require 'gptel-runner-core)

(defconst gptel-runner-review-schema
  '(:type "object"
    :required ["verdict" "summary" "issues"]
    :properties
    (:verdict (:type "string" :enum ["pass" "revise" "blocked"])
     :summary (:type "string")
     :issues (:type "array"
              :items (:type "object"
                      :required ["severity" "message"]
                      :properties
                      (:severity (:type "string")
                       :file (:type ["string" "null"])
                       :line (:type ["integer" "null"] :minimum 1)
                       :message (:type "string")
                       :suggested_fix (:type ["string" "null"]))))))
  "JSON schema hint for review agents.")

(defun gptel-runner--valid-issue-p (issue null-value)
  "Check ISSUE fields, accepting NULL-VALUE for nullable fields."
  (and (plistp issue)
       (stringp (plist-get issue :severity))
       (stringp (plist-get issue :message))
       (cl-every
        (lambda (key)
          (let* ((field (plist-member issue key))
                 (value (cadr field)))
            (or (null field) (eq value null-value)
                (if (eq key :line)
                    (and (integerp value) (> value 0))
                  (stringp value)))))
        '(:file :line :suggested_fix))))

(defun gptel-runner--review-issues-error (issues null-value)
  "Describe the first invalid entry in ISSUES, allowing NULL-VALUE."
  (when-let* ((index (cl-position-if-not
                      (lambda (issue) (gptel-runner--valid-issue-p issue null-value))
                      issues)))
    (format (concat "Review issues[%d] requires string severity and message. "
                    "Optional file and suggested_fix must be strings or null, "
                    "and line must be a positive integer or null.")
            index)))

(defun gptel-runner--review-error (review)
  "Describe the first error in REVIEW without echoing the submitted text."
  (cond
   ((not (plistp review)) "Review must be a property list")
   ((not (memq (plist-get review :verdict) '(pass revise blocked)))
    "Review verdict must be pass, revise or blocked")
   ((not (stringp (plist-get review :summary))) "Review summary must be a string")
   ((not (and (plist-member review :issues) (proper-list-p (plist-get review :issues))))
    "Review requires an issues list")
   (t (gptel-runner--review-issues-error (plist-get review :issues) nil))))

(defun gptel-runner-valid-review-p (review)
  "Return non-nil when REVIEW is a safe, semantically valid review plist."
  (not (gptel-runner--review-error review)))

(defun gptel-runner--review-json-value (value)
  "Convert arrays and nulls in decoded JSON VALUE to the public Lisp form."
  (cond ((or (vectorp value) (consp value))
         (mapcar #'gptel-runner--review-json-value value))
        ((eq value 'null) nil)
        (t value)))

(defun gptel-runner--parse-review-json (text)
  "Parse review TEXT, checking JSON types before normalizing arrays and nulls."
  (let* ((object (json-parse-string text :object-type 'plist :array-type 'array
                                    :null-object 'null :false-object :false))
         (issues (and (listp object) (plist-get object :issues))))
    (unless (vectorp issues)
      (error "Review JSON requires an issues array"))
    ;; JSON {} decodes to nil, distinct from null until normalization.
    (when-let* ((problem (gptel-runner--review-issues-error issues 'null)))
      (error "%s" problem))
    (gptel-runner--review-json-value object)))

(defun gptel-runner-parse-review (value)
  "Parse VALUE into a validated review plist.
JSON must contain an issues array.  A Lisp plist supplies its issues
as a list, with nil representing an empty array.
Signal an error for malformed data or an unknown verdict."
  (let* ((review
          (cond
           ((stringp value) (gptel-runner--parse-review-json value))
           ((plistp value) (copy-sequence value))
           (t (error "Review result is neither JSON nor a plist"))))
         (verdict (plist-get review :verdict)))
    (when (stringp verdict)
      (setq review (plist-put review :verdict (intern-soft (downcase verdict)))))
    (when-let* ((problem (gptel-runner--review-error review)))
      (error "%s" problem))
    review))

(defun gptel-runner-normalize-review (review)
  "Return stable progress material for REVIEW, ignoring prose ordering noise."
  (let ((issues
         (mapcar
          (lambda (issue)
            (list (downcase (plist-get issue :severity))
                  (or (plist-get issue :file) "")
                  (or (plist-get issue :line) 0)
                  (string-trim (downcase (plist-get issue :message)))))
          (plist-get review :issues))))
    (list (plist-get review :verdict)
          (sort issues (lambda (a b)
                         (string< (prin1-to-string a)
                                  (prin1-to-string b)))))))

(defun gptel-runner-review-progress-key (run &optional review-key)
  "Hash normalized review in RUN at REVIEW-KEY, defaulting to `review'."
  (when-let* ((review (gptel-runner-get run (or review-key 'review))))
    (secure-hash 'sha256
                 (prin1-to-string (gptel-runner-normalize-review review)))))

(defun gptel-runner--git-output (directory &rest arguments)
  "Return Git's stdout in DIRECTORY for ARGUMENTS, or nil on failure.
Warn if Git is missing.  Ordinary non-repositories stay quiet."
  (when directory
    (let* ((default-directory (file-name-as-directory directory))
           (coding-system-for-read
            (coding-system-change-eol-conversion
             (or file-name-coding-system default-file-name-coding-system 'utf-8) 0))
           (coding-system-for-write coding-system-for-read))
      (with-temp-buffer
        (let ((status (ignore-error file-error
                        (apply #'process-file "git" nil '(t nil) nil
                               "--no-optional-locks" arguments))))
          (cond
           ((eql 0 status) (buffer-string))
           ;; A remote shell can report command not found as exit 127.
           ;; Other launch errors could also mean a missing directory.
           ((or (eql 127 status)
                (and (null status)
                     (ignore-error file-error (not (executable-find "git" t)))))
            (display-warning
             'gptel-runner
             (format "Git executable not found.  Install Git to fingerprint workspace %s."
                     directory))
            nil)))))))

(defun gptel-runner--git-dirty-path (record)
  "Extract a path needing a content hash from Git porcelain v2 RECORD."
  ;; Ordinary records have eight space-terminated fields, unmerged ones ten.
  ;; With renames disabled, each record (including its path) is NUL-delimited.
  (pcase (aref record 0)
    (?? (substring record 2))
    (?1 (unless (memq (aref record 3) '(?. ?D)) ; unchanged or deleted
          (when (string-match "\\`\\(?:[^ ]+ \\)\\{8\\}" record)
            (substring record (match-end 0)))))
    (?u (when (string-match "\\`\\(?:[^ ]+ \\)\\{10\\}" record)
          (substring record (match-end 0))))))

(defun gptel-runner--git-worktree-key (root)
  "Hash the HEAD, index and visible working tree changes at ROOT."
  (when-let* ((status (gptel-runner--git-output
                       root "status" "--porcelain=v2" "-z" "--branch"
                       "--no-ahead-behind" "--no-renames" "--untracked-files=all"
                       "--ignore-submodules=none")))
    (with-temp-buffer
      (let ((default-directory root)
            files)
        (dolist (record (sort (split-string status "\0" t) #'string<))
          ;; HEAD also records progress when a worker commits between reviews.
          (unless (and (eq (aref record 0) ?#)
                       (not (string-prefix-p "# branch.oid " record)))
            (insert record "\0")
            (when-let* ((path (gptel-runner--git-dirty-path record))
                        (file (concat "./" path))
                        (attrs (file-attributes file)))
              (let ((type (file-attribute-type attrs))
                    (mode (file-attribute-modes attrs)))
                (cond
                 ((stringp type) (insert "link " type "\0"))
                 ;; Submodule status carries the index gitlink and dirty flags.
                 ;; Read the checkout's HEAD to distinguish successive commits.
                 ((and (eq type t) (string-match-p "\\`[1u] .. S" record))
                  (when-let* ((head (gptel-runner--git-output
                                     root "--git-dir" (concat file "/.git")
                                     "rev-parse" "--verify" "HEAD")))
                    (insert "gitlink " head "\0")))
                 ((eq (aref mode 0) ?-)
                  (insert (if (memq (aref mode 3) '(?x ?s)) "+x\0" "-x\0"))
                  (push file files)))))))
        ;; Let Git read regular files directly.  Only fixed-size object IDs
        ;; enter Emacs, even for large binary files.  Never read FIFOs/devices.
        (catch 'incomplete
          (dolist (batch (seq-partition (nreverse files) 32))
            (let ((oids (apply #'gptel-runner--git-output root
                               "hash-object" "--no-filters" "--" batch)))
              (unless oids (throw 'incomplete nil))
              (insert oids)))
          (secure-hash 'sha256 (current-buffer)))))))

(defun gptel-runner-workspace-diff-key (run)
  "Hash Git worktrees used by RUN and its explicit node workspace overrides.
Each distinct worktree contributes its HEAD, staged changes, and unstaged
and non-ignored untracked changes.  A workspace inside a repository covers
the whole worktree.  Return nil if no worktree can be fingerprinted."
  (let* ((workspace (gptel-runner-run-workspace run))
         (directories (list workspace))
         roots keys)
    (when (gptel-runner-run-workflow run)
      (dolist (node (gptel-runner-list-nodes run))
        (when (and (memq (gptel-runner-node-kind node) '(agent elisp))
                   (plist-get (gptel-runner-node-properties node) :workspace))
          (push (gptel-runner--node-workspace node workspace t) directories))))
    (dolist (directory (delete-dups directories))
      (when-let* ((top (gptel-runner--git-output directory "rev-parse" "--show-toplevel")))
        (push (file-name-as-directory
               (concat (file-remote-p directory) (string-remove-suffix "\n" top)))
              roots)))
    (dolist (root (sort (delete-dups roots) #'string<))
      (when-let* ((key (gptel-runner--git-worktree-key root)))
        (push key keys)))
    (when keys (secure-hash 'sha256 (apply #'concat keys)))))

(defun gptel-runner-review-diff-progress-key (run &optional review-key)
  "Hash the review at REVIEW-KEY and the Git worktree progress of RUN."
  (when-let* ((review (gptel-runner-get run (or review-key 'review))))
    (secure-hash
     'sha256
     (prin1-to-string
      (list (gptel-runner-normalize-review review)
            (gptel-runner-workspace-diff-key run))))))

(provide 'gptel-runner-review)
;;; gptel-runner-review.el ends here
