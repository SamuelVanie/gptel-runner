;;; gptel-runner-artifacts.el --- Inspect exact publications -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Share the same publication picker and read-only views across live runs
;; and worker manifests.  The optional Canvas viewer receives one document,
;; with no chat attachment, file API or Runner dashboard grant.

;;; Code:

(require 'gptel-runner-output)
(require 'json)

(declare-function gptel-runner-ui--run-context "gptel-runner-ui" ())
(declare-function gptel-runner-ui--read-run "gptel-runner-ui" ())
(declare-function gptel-runner-ui--select-new-run "gptel-runner-ui" (row))
(declare-function gptel-runner-show-dashboard "gptel-runner-ui" ())
(declare-function gptel-runner-show-step-in-graph "gptel-runner-canvas")
(declare-function gptel-runner-jobs-ui--selection "gptel-runner-jobs-ui" (&optional target))
(declare-function gptel-runner-jobs-ui--target "gptel-runner-jobs-ui" (&optional row))
(declare-function gptel-runner-invocation-get "gptel-runner-jobs" (id))
(declare-function gptel-runner-invocation-forgotten-p "gptel-runner-jobs" (invocation))
(declare-function gptel-canvas-create "gptel-canvas")
(declare-function gptel-canvas-open "gptel-canvas")
(declare-function gptel-canvas-add-actions "gptel-canvas")
(declare-function gptel-canvas-close "gptel-canvas")
(defvar gptel-canvas-display)
(defvar gptel-runner-background--target)
(defvar gptel-runner-dashboard--collapsed)

(defvar-local gptel-runner-artifacts--context nil
  "Source and publication descriptor for this read-only artifact.")

(defun gptel-runner-artifact-context ()
  "Return (SOURCE . ITEM) for this publication, or nil in other buffers.
Recheck the original registry before following a reference."
  (when gptel-runner-artifacts--context
    (pcase-let* ((`(,source . ,item) gptel-runner-artifacts--context)
                 (live (if (gptel-runner-run-p source)
                           (and (eq source (gptel-runner-find-run (gptel-runner-run-id source)))
                                source)
                         (let ((record (gptel-runner-invocation-get (plist-get source :id))))
                           (and record (not (gptel-runner-invocation-forgotten-p record))
                                record)))))
      (unless (and live (member item (gptel-runner-artifacts live)))
        (user-error "Publication no longer available"))
      (cons live item))))

(defun gptel-runner-artifacts--source ()
  "Resolve the current artifact, worker, chat or dashboard selection."
  (or (car (gptel-runner-artifact-context))
      (when (and (fboundp 'gptel-runner-jobs-ui--target)
                 (gptel-runner-jobs-ui--target))
        (car (gptel-runner-jobs-ui--selection)))
      (car (gptel-runner-ui--run-context))
      (gptel-runner-ui--read-run)))

(defun gptel-runner-artifacts--name (item)
  "Return ITEM's display name, using its filename as a fallback."
  (or (plist-get item :name) (plist-get item :file)))

(defun gptel-runner-artifacts--choices (artifacts)
  "Return a completion alist with distinct labels for ARTIFACTS.
Keep unique names unchanged.  Qualify repeated names with the epoch, when
available, and retained filename.  Resolve remaining label collisions in
publication order, reserving literal names even when they resemble labels."
  (let ((names (make-hash-table :test #'equal))
        (used (make-hash-table :test #'equal))
        (choices (mapcar (lambda (item) (cons (gptel-runner-artifacts--name item) item))
                         artifacts)))
    (dolist (choice choices)
      (puthash (car choice) (1+ (gethash (car choice) names 0)) names))
    (dolist (choice choices)
      (when (> (gethash (car choice) names) 1)
        (let* ((item (cdr choice))
               (epoch (plist-get item :epoch))
               (base (format "%s [%s%s]" (car choice)
                             (if epoch (format "epoch %s; " epoch) "")
                             (plist-get item :file)))
               (label base)
               (number 1))
          ;; Filenames distinguish normal publications, including repeated
          ;; names in one epoch.  Also handle duplicate imported descriptors
          ;; and literal names that happen to match a generated label.
          (while (or (gethash label names) (gethash label used))
            (setq label (format "%s #%d" base (cl-incf number))))
          (setcar choice label)))
      (puthash (car choice) t used))
    choices))

(defun gptel-runner-artifacts--versions (source &optional comparing)
  "Choose a name and return its publication choices from SOURCE.
When COMPARING, offer only names with at least two publications."
  (let* ((artifacts (gptel-runner-artifacts source))
         (names (delete-dups (mapcar #'gptel-runner-artifacts--name artifacts)))
         (choices (gptel-runner-artifacts--choices artifacts)))
    (unless names (user-error "This run has no artifacts"))
    (when comparing
      (setq names (cl-remove-if-not
                   (lambda (name)
                     (> (cl-count name artifacts :key #'gptel-runner-artifacts--name
                                  :test #'equal) 1))
                   names)))
    (unless names (user-error "No artifact has two publications"))
    (let ((name (if (cdr names)
                    (completing-read "Artifact: " names nil t)
                  (car names))))
      (cl-remove-if-not
       (lambda (choice) (equal (gptel-runner-artifacts--name (cdr choice)) name))
       choices))))

(defun gptel-runner-artifacts--pick (choices &optional prompt)
  "Read a publication from CHOICES with PROMPT, defaulting to the latest."
  (unless choices (user-error "No matching publication"))
  (if (null (cdr choices)) (cdar choices)
    (let ((label (completing-read (or prompt "Publication: ") choices nil t
                                  nil nil (caar (last choices)))))
      (or (cdr (assoc label choices))
          (user-error "Unknown publication")))))

(defun gptel-runner-artifacts--target (source item)
  "Return the producing row of ITEM from SOURCE if known."
  (when-let* ((id (plist-get item :call-id)))
    (if (gptel-runner-run-p source) (list 'call id)
      (list 'background-call (plist-get source :id) (plist-get item :epoch) id))))

(defun gptel-runner-visit-artifact-step ()
  "Select this publication's exact producing step on the native dashboard."
  (interactive)
  (pcase-let* ((`(,source . ,item) (gptel-runner-artifact-context))
               (row (or (gptel-runner-artifacts--target source item)
                        (user-error "No producing call recorded for this publication")))
               (parent (if (gptel-runner-run-p source)
                           (list 'run (gptel-runner-run-id source))
                         (list 'background-run (plist-get source :id)))))
    (gptel-runner-show-dashboard)
    (setq gptel-runner-dashboard--collapsed (remove parent gptel-runner-dashboard--collapsed))
    (gptel-runner-ui--select-new-run row)
    (unless (equal (tabulated-list-get-id) row)
      (user-error "The producing call is no longer available"))))

(defun gptel-runner-artifacts--remember (source item)
  "Remember publication ITEM in SOURCE in the current inspection buffer."
  (setq-local gptel-runner-artifacts--context (cons source item))
  (when (listp source)
    (setq-local gptel-runner-background--target
                (or (gptel-runner-artifacts--target source item)
                    (list 'background-run (plist-get source :id)))))
  (use-local-map (copy-keymap (or (current-local-map) (make-sparse-keymap))))
  (local-set-key (kbd "C-c C-j") #'gptel-runner-visit-artifact-step)
  (local-set-key (kbd "C-c C-v") #'gptel-runner-show-step-in-graph)
  (read-only-mode 1))

(defun gptel-runner-artifacts--media (item)
  "Return ITEM's normalized MIME type or infer it from its retained file."
  (let ((type (downcase (car (split-string (or (plist-get item :media-type) "") ";")))))
    (if (member type '("" "text/plain" "application/octet-stream"))
        (or (cdr (assoc (downcase (or (file-name-extension (plist-get item :file)) ""))
                        '(("html" . "text/html") ("htm" . "text/html")
                          ("png" . "image/png") ("jpg" . "image/jpeg")
                          ("jpeg" . "image/jpeg") ("gif" . "image/gif")
                          ("webp" . "image/webp") ("svg" . "image/svg+xml")
                          ("pdf" . "application/pdf"))))
            type)
      type)))

(defun gptel-runner-open-artifact (source &optional item)
  "Visit a read-only publication from SOURCE, prompting unless given ITEM.
Use the normal native image or PDF viewer where available."
  (interactive (list (gptel-runner-artifacts--source)))
  (let* ((item (or item (gptel-runner-artifacts--pick
                         (gptel-runner-artifacts--versions source))))
         (file (gptel-runner-artifact-file source item))
         (type (gptel-runner-artifacts--media item))
         (enable-local-variables nil)
         (enable-local-eval nil)
         (buffer (find-file-noselect file)))
    (with-current-buffer buffer
      ;; File dispatch normally selected these modes.  Also cover a
      ;; publication with a MIME type and no filename extension.
      (when (and (display-images-p) (derived-mode-p 'fundamental-mode))
        (cond ((string-prefix-p "image/" type) (image-mode))
              ((equal type "application/pdf") (doc-view-mode))))
      (gptel-runner-artifacts--remember source item))
    (pop-to-buffer buffer)))

(defun gptel-runner-artifacts--text (source item)
  "Return text from ITEM in SOURCE, rejecting binary publications."
  (when (string-match-p (rx bos (or "image/" "audio/" "video/" "application/pdf"
                                    "application/octet-stream"))
                        (gptel-runner-artifacts--media item))
    (user-error "Ediff needs two text publications"))
  (let ((text (gptel-runner-read-artifact source item)))
    (when (string-match-p "[\x00-\x08\x0e-\x1f]" text)
      (user-error "Ediff needs two text publications"))
    text))

(defun gptel-runner-compare-artifacts (source &optional left right)
  "Compare text publications LEFT and RIGHT from SOURCE in Ediff.
Interactively choose a name and two versions, defaulting to the latest
and its predecessor.  Use independent read-only buffers for the snapshots."
  (interactive (list (gptel-runner-artifacts--source)))
  (unless (and left right)
    (let ((versions (gptel-runner-artifacts--versions source t)))
      (setq right (gptel-runner-artifacts--pick versions "New publication: ")
            left (gptel-runner-artifacts--pick
                  (cl-remove (plist-get right :file) versions :test #'equal
                             :key (lambda (entry) (plist-get (cdr entry) :file)))
                  "Compare against: "))))
  (let (buffers)
    (let ((cleanup (lambda ()
                     (dolist (buffer buffers)
                       (when (and (buffer-live-p buffer) (not (buffer-modified-p buffer)))
                         (kill-buffer buffer))))))
      (condition-case err
          (progn
            (dolist (item (list left right))
              (push (generate-new-buffer
                     (format "*Publication %s*" (file-name-nondirectory (plist-get item :file))))
                    buffers)
              (with-current-buffer (car buffers)
                (insert (gptel-runner-artifacts--text source item))
                (goto-char (point-min))
                (set-buffer-modified-p nil)
                (gptel-runner-artifacts--remember source item)))
            (ediff-buffers (cadr buffers) (car buffers)
                           (list (lambda ()
                                   (add-hook 'ediff-after-quit-hook-internal cleanup nil t)))))
        ((error quit) (funcall cleanup) (signal (car err) (cdr err)))))))

(defconst gptel-runner-artifacts--preview-limit (* 1500 1024)
  "Maximum publication bytes, leaving room for encoding and the viewer.")

(defconst gptel-runner-artifacts--template
  (expand-file-name "gptel-runner-artifact.html"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Trusted viewer template shipped alongside this library.")

(defun gptel-runner-artifacts--preview-html (source item)
  "Build a self-contained, read-only viewer for publication ITEM in SOURCE.
Use a sandboxed subdocument without permissions for published HTML.  Only
the trusted wrapper can call back into Emacs, to visit its fixed producer."
  (let* ((file (gptel-runner-artifact-file source item))
         (directory (expand-file-name "artifacts/" (gptel-runner--artifact-root source)))
         (type (gptel-runner-artifacts--media item)))
    (unless (member type '("text/html" "image/png" "image/jpeg" "image/gif"
                          "image/webp" "image/svg+xml"))
      (user-error "Preview supports HTML and images.  Use native open for other formats"))
    ;; A symlink pointing at a sibling or a private invocation manifest can
    ;; still be inside the run directory.  Never follow it in a preview.
    (unless (and (equal directory (file-name-directory file))
                 (not (file-symlink-p (directory-file-name directory)))
                 (not (file-symlink-p file)))
      (user-error "Preview needs an unlinked file in the artifact directory"))
    (let ((data (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file nil 0
                                                  (1+ gptel-runner-artifacts--preview-limit))
                  (when (> (buffer-size) gptel-runner-artifacts--preview-limit)
                    (user-error "Preview exceeds 1500 KiB.  Use native open"))
                  (base64-encode-string (buffer-string) t))))
      ;; Only Base64, an allowlisted type and a Boolean enter the script.
      (with-temp-buffer
        (insert-file-contents gptel-runner-artifacts--template)
        (search-forward "/*PUBLICATION*/ null")
        (replace-match
         (json-serialize (list (cons 'data data) (cons 'type type)
                               (cons 'producer (if (plist-get item :call-id) t :false))))
         t t)
        (buffer-string)))))

(defun gptel-runner--open-canvas (app display)
  "Open new APP on DISPLAY and revoke it if launching fails.
Older hosts accept only the app and read their display preference."
  (condition-case err
      (cond ((null display) (gptel-canvas-open app))
            ((equal 1 (cdr (func-arity #'gptel-canvas-open)))
             (let ((gptel-canvas-display display)) (gptel-canvas-open app)))
            (t (gptel-canvas-open app display)))
    ((error quit)
     (gptel-canvas-close app)
     ;; Older browser launch errors can contain private session URLs.
     (if (eq (car err) 'quit) (signal (car err) (cdr err))
       (user-error "Could not open Canvas.  Check your browser or WebKit support")))))

(defun gptel-runner-preview-artifact (source &optional item display)
  "Open ITEM from SOURCE in a separate, unsaved Canvas using DISPLAY.
Interactively use the current publication if any, otherwise prompt.
A prefix argument requests WebKit beside the current Emacs window."
  (interactive
   (let ((context (gptel-runner-artifact-context)))
     (list (or (car context) (gptel-runner-artifacts--source)) (cdr context)
           (and current-prefix-arg 'xwidget))))
  (unless (require 'gptel-canvas nil t)
    (user-error "Install gptel-agent with Canvas to use visual preview"))
  (let* ((item (or item (gptel-runner-artifacts--pick
                         (gptel-runner-artifacts--versions source))))
         (html (gptel-runner-artifacts--preview-html source item))
         (title (concat "Publication · "
                        (truncate-string-to-width (gptel-runner-artifacts--name item) 120)))
         ;; A host ID keeps the copy out of Canvas save and source editing.
         (app (gptel-canvas-create :id (gptel-runner--id "artifact-preview")
                                   :title title :html html)))
    (when (plist-get item :call-id)
      ;; Extra actions disappear if the viewer source is edited.
      (condition-case err
          (gptel-canvas-add-actions
           app (list (cons "artifact.visit"
                           (lambda (_app args)
                             (when args (user-error "Unexpected selection"))
                             (let ((gptel-runner-artifacts--context (cons source item)))
                               (gptel-runner-visit-artifact-step))
                             '((ok . t))))))
        ((error quit) (gptel-canvas-close app) (signal (car err) (cdr err)))))
    (gptel-runner--open-canvas app display)))

(provide 'gptel-runner-artifacts)
;;; gptel-runner-artifacts.el ends here
