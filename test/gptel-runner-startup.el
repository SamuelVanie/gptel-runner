;;; gptel-runner-startup.el --- Compiled package smoke test -*- lexical-binding: t; -*-

;; Run via make startup-test in a fresh Emacs with only Runner bytecode.
(require 'ert)

(defvar gptel-runner-example-release-brief-delay)

(ert-deftest gptel-runner-clean-preserves-dependency-bytecode ()
  (let ((makefile (expand-file-name "Makefile"))
        (directory (make-temp-file "runner-clean-" t))
        (stale '("gptel-runner-obsolete.elc" "test/gptel-runner-test.elc"))
        (keep '("unrelated.elc" ".packages/gptel/gptel.elc" ".elpa/other/other.elc")))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (dolist (file (append stale keep))
            (make-directory (file-name-directory (expand-file-name file)) t)
            (write-region "fixture" nil file nil 'silent))
          (should (zerop (call-process "make" nil nil nil "-f" makefile "clean")))
          (dolist (file stale) (should-not (file-exists-p file)))
          (dolist (file keep) (should (file-exists-p file))))
      (delete-directory directory t))))

(ert-deftest gptel-runner-startup-standalone-release-brief ()
  (should-not (locate-library "gptel"))
  (should-not (locate-library "gptel-agent"))
  (require 'gptel-runner)
  (load (expand-file-name "examples/release-brief.el"))
  (let* ((gptel-runner-example-release-brief-delay nil)
         (run (gptel-runner-example-release-brief-demo)))
    (should (eq (gptel-runner-run-state run) 'succeeded))
    (should (= (length (gptel-runner-run-calls run)) 12))
    (should (string-match-p "v2\\.0" (gptel-runner-get run 'release-brief)))
    (should-not (featurep 'gptel))
    (should-not (featurep 'gptel-agent))))

;;; gptel-runner-startup.el ends here
