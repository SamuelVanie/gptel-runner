;;; gptel-runner.el --- Workflows over gptel conversations -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; URL: https://github.com/SamuelVanie/gptel-runner
;; Package-Requires: ((emacs "29.1") (gptel "0.9.9.6"))
;; Keywords: tools, convenience

;;; Commentary:

;; gptel-runner schedules inspectable workflow ASTs over per-node gptel conversations
;; and synchronous Elisp steps with explicit outputs.
;; It provides sequence, branch, bounded repeat, and parallel nodes together
;; with budgets, retries, cancellation, durable snapshots, human feedback,
;; an event journal, and a dashboard.
;; See README.md and the examples directory for usage.

;;; Code:

(require 'gptel-runner-core)
(require 'gptel-runner-output)
(require 'gptel-runner-flow)
(require 'gptel-runner-fake)
(require 'gptel-runner-gptel)
(require 'gptel-runner-ui)
(require 'gptel-runner-store)
(require 'gptel-runner-review)
(require 'gptel-runner-jobs)
(require 'gptel-runner-jobs-ui)

(autoload 'gptel-runner-show-canvas "gptel-runner-canvas" nil t)

(provide 'gptel-runner)
;;; gptel-runner.el ends here
