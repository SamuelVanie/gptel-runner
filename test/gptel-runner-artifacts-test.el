;;; gptel-runner-artifacts-test.el --- Native publication views -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-runner-canvas-helpers)

(defun gptel-runner-artifacts-test--run ()
  "Publish two editions from separate iterations and an unrelated item."
  (let ((run
         (gptel-runner-start
          (gptel-runner-repeat-until
           :id 'loop :max 2
           :body (gptel-runner-elisp-step
                  :id 'publish :function
                  (lambda (run _node)
                    (gptel-runner-write-artifact
                     run "report.html"
                     (if (zerop (gptel-runner-iteration run 'loop))
                         "<h1>V1</h1><script>hidden()</script>"
                       "V2"))))
           :until (lambda (run) (= 2 (gptel-runner-iteration run 'loop)))))))
    (gptel-runner-write-artifact run "extra.txt" "private")
    run))

(defun gptel-runner-artifacts-test--worker (run)
  "Wrap RUN in an inspection manifest with an old publication epoch."
  (let ((items (gptel-runner-artifacts run)))
    (dolist (item items) (setf (plist-get item :epoch) 2))
    (list :format 'runner-invocation :id "worker" :epoch 3
          :directory (gptel-runner-run-output-directory run)
          :calls (mapcar (lambda (call)
                           (list :id (gptel-runner-call-id call) :epoch 2))
                         (gptel-runner-run-calls run))
          :artifacts items)))

(ert-deftest gptel-runner-artifacts-latest-per-name-in-both-sources ()
  (gptel-runner-canvas-test--isolated
    (let ((run (gptel-runner-artifacts-test--run)))
      (dolist (source (list run (gptel-runner-artifacts-test--worker run)))
        (let ((items (gptel-runner-artifacts source)) seen)
          (with-temp-buffer
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_ choices _predicate require-match &optional _initial _history def &rest _)
                         (should require-match)
                         (if (stringp (car choices))
                             (progn (should (equal choices '("report.html" "extra.txt")))
                                    "report.html")
                           (should (equal (mapcar #'cdr choices) (reverse (butlast items))))
                           (should (equal def (caar choices)))
                           (should (string-match-p "v2 (latest)" def))
                           (should (string-match-p "v1 " (caadr choices)))
                           (setq seen t)
                           def)))
                      ((symbol-function 'find-file-noselect)
                       (lambda (file &rest _)
                         (should-not enable-local-eval)
                         (should-not enable-local-variables)
                         (insert-file-contents file)
                         (current-buffer)))
                      ((symbol-function 'gptel-runner-invocation-get) (lambda (_) source))
                      ((symbol-function 'pop-to-buffer) #'identity))
              (gptel-runner-open-artifact source)
              (should seen)
              (should buffer-read-only)
              (should (equal "V2" (buffer-string)))
              (should (equal (cdr (gptel-runner-artifact-context)) (nth 1 items)))
              (should (eq (key-binding (kbd "C-c C-v")) 'gptel-runner-show-step-in-graph))
              (when (listp source)
                (should (equal gptel-runner-background--target
                               (list 'background-call "worker" 2
                                     (plist-get (nth 1 items) :call-id))))
                (setf (plist-get source :forgotten-epoch) 3)
                (should-error (gptel-runner-artifact-context) :type 'user-error)))))))))

(ert-deftest gptel-runner-artifacts-preserve-existing-file-buffers ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-artifacts-test--run))
           (item (car (gptel-runner-artifacts run)))
           (buffer (find-file-noselect (gptel-runner-artifact-file run item))))
      (unwind-protect
          (with-current-buffer buffer
            (use-local-map (define-keymap "C-c C-j" #'forward-char "C-c C-v" #'backward-char))
            (let ((map (current-local-map)))
              (dolist (edit '(nil t))
                (when edit (insert "My unsaved draft"))
                (let ((text (buffer-string)) (position (point)))
                  (should-error (gptel-runner-open-artifact run item) :type 'user-error)
                  (should (equal (buffer-string) text))
                  (should (= (point) position))
                  (should (eq (buffer-modified-p) edit))
                  (should-not buffer-read-only)
                  (should-not (gptel-runner-artifact-context))
                  (should (eq map (current-local-map)))
                  (should (eq (key-binding (kbd "C-c C-j")) 'forward-char))
                  (should (eq (key-binding (kbd "C-c C-v")) 'backward-char))))))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest gptel-runner-artifacts-reuse-only-unmodified-runner-views ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-artifacts-test--run))
           (item (car (gptel-runner-artifacts run)))
           (buffer (cl-letf (((symbol-function 'pop-to-buffer) #'identity))
                     (gptel-runner-open-artifact run item))))
      (unwind-protect
          (cl-letf (((symbol-function 'pop-to-buffer) #'identity))
            (should (eq (gptel-runner-open-artifact run item) buffer))
            (with-current-buffer buffer
              (let ((inhibit-read-only t)) (insert "Personal annotation"))
              (should-error (gptel-runner-open-artifact run item) :type 'user-error)
              (should (buffer-modified-p))
              (should (string-search "Personal annotation" (buffer-string)))))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest gptel-runner-artifacts-native-viewer-for-extensionless-publications ()
  (gptel-runner-canvas-test--isolated
    (let ((run (gptel-runner-start (gptel-runner-sequence))))
      (dolist (example '(("image/png" . image-mode) ("application/pdf" . doc-view-mode)))
        (with-temp-buffer
          (let ((item (gptel-runner-write-artifact run "chart" "fixture" (car example)))
                selected)
            (cl-letf (((symbol-function 'display-images-p) #'always)
                      ((symbol-function 'find-file-noselect) (lambda (&rest _) (current-buffer)))
                      ((symbol-function 'pop-to-buffer) #'identity)
                      ((symbol-function 'image-mode) (lambda () (setq selected 'image-mode)))
                      ((symbol-function 'doc-view-mode) (lambda () (setq selected 'doc-view-mode))))
              (gptel-runner-open-artifact run item)
              (should (eq selected (cdr example)))
              (should buffer-read-only))))))))

(ert-deftest gptel-runner-artifacts-return-to-exact-producing-row ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-artifacts-test--run))
           (gptel-runner-dashboard-buffer (generate-new-buffer-name "*Producer*"))
           (gptel-runner-dashboard-entry-functions nil))
      (unwind-protect
          (save-window-excursion
            (with-temp-buffer
              (gptel-runner-artifacts--remember run (car (gptel-runner-artifacts run)))
              (call-interactively (key-binding (kbd "C-c C-j")))
              (should (eq (gptel-runner-ui--call-at-point)
                          (car (gptel-runner-run-calls run))))))
        (when (get-buffer gptel-runner-dashboard-buffer)
          (kill-buffer gptel-runner-dashboard-buffer)))
      (with-temp-buffer
        (gptel-runner-artifacts--remember run (car (last (gptel-runner-artifacts run))))
        (should-error (gptel-runner-visit-artifact-step) :type 'user-error)
        (gptel-runner-forget-run run)
        (should-error (gptel-runner-artifact-context) :type 'user-error)))))

(ert-deftest gptel-runner-artifacts-hide-missing-and-wrong-epoch-producers ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-artifacts-test--run))
           (worker (gptel-runner-artifacts-test--worker run)))
      (dolist (source (list run worker))
        (let ((item (car (gptel-runner-artifacts source))) preview)
          (with-temp-buffer
            (gptel-runner-artifacts--remember source item)
            (should (eq (key-binding (kbd "C-c C-j")) 'gptel-runner-visit-artifact-step))
            ;; The same node, or even the same call ID in a later worker
            ;; epoch, must not become the destination of this publication.
            (if (eq source run)
                (setf (gptel-runner-run-calls run) (cdr (gptel-runner-run-calls run)))
              (setf (plist-get (car (plist-get worker :calls)) :epoch) 3))
            (should (plist-get item :call-id))
            (should-not (gptel-runner-artifacts--target source item))
            (cl-letf (((symbol-function 'gptel-runner-invocation-get) (lambda (_) worker)))
              (should-error (gptel-runner-visit-artifact-step) :type 'user-error))
            (gptel-runner-artifacts--remember source item)
            (should-not (eq (key-binding (kbd "C-c C-j")) 'gptel-runner-visit-artifact-step))
            (should-not (eq (key-binding (kbd "C-c C-v")) 'gptel-runner-show-step-in-graph))
            (when (eq source worker)
              (should (equal gptel-runner-background--target '(background-run "worker")))))
          (cl-letf (((symbol-value 'features) (cons 'gptel-canvas features))
                    ((symbol-function 'gptel-canvas-create)
                     (lambda (&rest args) (setq preview (plist-get args :html)) 'viewer))
                    ((symbol-function 'gptel-canvas-add-actions)
                     (lambda (&rest _) (ert-fail "Unexpected navigation action")))
                    ((symbol-function 'gptel-canvas-open) #'identity))
            (should (eq (gptel-runner-preview-artifact source item) 'viewer))
            (should (string-search "\"producer\":false" preview))))))))

(ert-deftest gptel-runner-artifacts-compare-snapshots-preserves-identity ()
  (gptel-runner-canvas-test--isolated
    (let ((run (gptel-runner-artifacts-test--run)))
      (dolist (source (list run (gptel-runner-artifacts-test--worker run)))
        (let (compared)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_ choices _p _required _input _hist def)
                       (should (= (length choices) 2))
                       def))
                    ((symbol-function 'gptel-runner-invocation-get) (lambda (_) source))
                    ((symbol-function 'ediff-buffers)
                     (lambda (before after hooks)
                       (setq compared (list before after))
                       (cl-mapc
                        (lambda (buffer item)
                          (with-current-buffer buffer
                            (should buffer-read-only)
                            (should-not buffer-file-name)
                            (should (equal item (cdr (gptel-runner-artifact-context))))
                            (should (equal (buffer-string) (gptel-runner-read-artifact source item)))))
                        compared (gptel-runner-artifacts source))
                       (with-temp-buffer
                         (mapc #'funcall hooks)
                         (run-hooks 'ediff-after-quit-hook-internal)))))
            (gptel-runner-compare-artifacts source)
            (should (= (length compared) 2))
            (should-not (seq-some #'buffer-live-p compared))))))))

(ert-deftest gptel-runner-artifacts-reject-binary-comparison-and-untrusted-viewers ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-artifacts-test--run))
           (items (gptel-runner-artifacts run))
           (image (gptel-runner-write-artifact run "art.png" "bytes" "image/png"))
           (html (gptel-runner-artifacts--preview-html run image)))
      (should (string-match-p (base64-encode-string "bytes" t) html))
      (should (string-match-p "image/png" html))
      (should-error (gptel-runner-compare-artifacts run (car items) image) :type 'user-error)
      (should-error (gptel-runner-artifacts--preview-html run (nth 2 items)) :type 'user-error)
      (should-error (gptel-runner-artifacts--preview-html
                     run (plist-put (copy-sequence image) :media-type "image/png' onclick='"))
                    :type 'user-error)
      (let ((gptel-runner-artifacts--preview-limit 1))
        (should-error (gptel-runner-artifacts--preview-html run image) :type 'user-error))
      ;; Inside the managed directory, a symlink can still alias another item.
      (let ((file (gptel-runner-artifact-file run image)))
        (delete-file file)
        (make-symbolic-link (gptel-runner-artifact-file run (nth 2 items)) file)
        (should-error (gptel-runner-artifacts--preview-html run image) :type 'user-error)))))

(ert-deftest gptel-runner-artifacts-visual-preview-scopes-and-revalidates ()
  (gptel-runner-canvas-test--isolated
    (let* ((run (gptel-runner-artifacts-test--run))
           (item (car (gptel-runner-artifacts run)))
           creation actions opened visited)
      (cl-letf (((symbol-value 'features) (cons 'gptel-canvas features))
                ((symbol-function 'gptel-canvas-create)
                 (lambda (&rest args) (setq creation args) 'viewer))
                ((symbol-function 'gptel-canvas-add-actions)
                 (lambda (app handlers)
                   (should (eq app 'viewer)) (setq actions handlers)))
                ((symbol-function 'gptel-canvas-open)
                 (lambda (app &optional display) (setq opened (list app display))))
                ((symbol-function 'gptel-runner-visit-artifact-step)
                 (lambda () (setq visited (gptel-runner-artifact-context)))))
        (gptel-runner-preview-artifact run item 'xwidget)
        (should (equal opened '(viewer xwidget)))
        (should (string-prefix-p "artifact-preview-" (plist-get creation :id)))
        (should-not (or (plist-get creation :owner) (plist-get creation :state)
                        (plist-get creation :actions)))
        (should (equal (mapcar #'car actions) '("artifact.visit")))
        (let ((html (plist-get creation :html)))
          (should (string-match-p "<iframe hidden sandbox=\"\"" html))
          (should (string-match-p (regexp-quote
                                   (base64-encode-string (gptel-runner-read-artifact run item) t))
                                  html))
          (dolist (text (list "hidden()" "extra.txt" "private" (plist-get item :file)
                              (base64-encode-string "private" t)))
            (should-not (string-search text html))))
        (let ((visit (cdar actions)))
          (should-error (funcall visit 'viewer '((item . "different"))) :type 'user-error)
          (should-not visited)
          (should (equal (funcall visit 'viewer nil) '((ok . t))))
          (should (eq (car visited) run))
          (should (equal (cdr visited) item))
          (gptel-runner-forget-run run)
          (should-error (funcall visit 'viewer nil) :type 'user-error))))))

(ert-deftest gptel-runner-artifacts-legacy-open-and-launch-failure ()
  (let (closed)
    (cl-letf (((symbol-function 'gptel-canvas-open)
               (lambda (_app) gptel-canvas-display))
              ((symbol-function 'gptel-canvas-close) (lambda (app) (setq closed app))))
      (should (eq (gptel-runner--open-canvas 'viewer 'browser) 'browser))
      (should-not closed)
      (cl-letf (((symbol-function 'gptel-canvas-open)
                 (lambda (_app) (error "secret-launch-key"))))
        (let ((err (should-error (gptel-runner--open-canvas 'viewer nil))))
          (should-not (string-search "secret" (error-message-string err))))
        (should (eq closed 'viewer))))))

(provide 'gptel-runner-artifacts-test)
;;; gptel-runner-artifacts-test.el ends here
