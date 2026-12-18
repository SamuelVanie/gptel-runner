EMACS ?= emacs
BATCH = $(EMACS) -Q --batch --eval '(setq load-prefer-newer t)'
ELFILES := $(wildcard gptel-runner*.el)

# New suites use -test.el (core), -integration.el (gptel), or -delegation.el
# (Agent).  Keep the older exceptions here and real timers strictly opt-in.
DELEGATION := test/gptel-runner-delegation-test.el \
              test/gptel-runner-question-integration.el \
              test/gptel-runner-folder-integration.el \
              test/gptel-runner-worker-cancellation-integration.el \
              $(wildcard test/*-delegation.el)
ADAPTER := test/gptel-runner-gptel-test.el \
           test/gptel-runner-session-test.el \
           test/gptel-runner-request-budget-test.el \
           $(filter-out $(DELEGATION) test/gptel-runner-native-schedule-integration.el,\
                        $(wildcard test/*-integration.el))
TESTFILES := $(filter-out $(ADAPTER) $(DELEGATION),$(wildcard test/*-test.el))
INTEGRATION_LOAD_PATH ?=
PRELOAD_AGENT = --eval "(require 'gptel-agent nil t)"
INTEGRATION_EMACS = $(BATCH) $(INTEGRATION_LOAD_PATH) -L . -L test $(PRELOAD_AGENT)

.PHONY: test startup-test integration-test agent-test compile checkdoc package-lint clean release-check

test: clean
	$(BATCH) -L . -L test $(foreach file,$(TESTFILES),-l $(file)) \
	  -f ert-run-tests-batch-and-exit

# Test the compiled package without a source fallback, init file or test helpers.
startup-test: compile
	@set -e; home=$$(mktemp -d); trap 'rm -rf "$$home"' EXIT; \
	  unset EMACSLOADPATH; \
	  cp $(ELFILES:.el=.elc) "$$home/"; \
	  HOME="$$home" $(BATCH) -L "$$home" -l test/gptel-runner-startup.el \
	    -f ert-run-tests-batch-and-exit

# Fail if the combined job cannot load Agent, even before the first adapter test.
agent-test: PRELOAD_AGENT = --eval "(require 'gptel-agent)"
agent-test: integration-test

integration-test:
	$(INTEGRATION_EMACS) \
	  --eval "(mapc #'require '($(basename $(notdir $(ADAPTER)))))" \
	  -f ert-run-tests-batch-and-exit
	$(INTEGRATION_EMACS) \
	  --eval "(unless (featurep 'gptel-agent) (message \"Skipping optional gptel-agent delegation tests\") (kill-emacs 0))" \
	  --eval "(mapc #'require '($(basename $(notdir $(DELEGATION)))))" \
	  --eval '(ert-run-tests-batch-and-exit "^gptel-runner-delegation-")'

compile: clean
	$(BATCH) -L . --eval \
	  "(setq byte-compile-error-on-warn t)" -f batch-byte-compile $(ELFILES)

checkdoc:
	$(BATCH) -L . --eval \
	  "(progn (require 'checkdoc) (dolist (f command-line-args-left) (checkdoc-file f)))" \
	  $(ELFILES)

package-lint:
	$(BATCH) -L . -l package-lint \
	  --eval "(progn (package-initialize) (add-to-list 'package-alist (cons 'gptel (list (package-desc-create :name 'gptel :version '(0 9 9 6) :summary \"gptel\" :kind 'single :dir default-directory)))) (cl-letf (((symbol-function 'package-initialize) #'ignore)) (kill-emacs (if (package-lint-batch-and-exit-1 '(\"gptel-runner.el\")) 0 1))))"

clean:
	$(RM) gptel-runner*.elc test/gptel-runner*.elc

release-check: test startup-test checkdoc
	@test -z "$$(git status --porcelain)" || \
	  { echo "release-check changed or found untracked files"; git status --short; exit 1; }
