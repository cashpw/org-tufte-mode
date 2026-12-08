EMACS ?= emacs
PYTHON ?= python3
ORG_DIR ?=
PACKAGE_LINT_DIR ?=

.PHONY: test test-org10 test-tty lint check clean

test:
	$(EMACS) --batch -Q -L . -l org-tufte-mode-test -f ert-run-tests-batch-and-exit

test-org10:
	@if [ -n "$(ORG_DIR)" ]; then \
	  $(EMACS) --batch -Q -L "$(ORG_DIR)" \
	    --eval "(progn (require 'org-archive) (require 'org-clock))" \
	    -L . -l org-tufte-mode-test -f ert-run-tests-batch-and-exit; \
	else \
	  echo "Skipping test-org10 (set ORG_DIR=/path/to/org to run against Org 10)."; \
	fi

test-tty:
	ORG_DIR="$(ORG_DIR)" $(PYTHON) test-tty.py

lint:
	$(EMACS) --batch -Q \
	  --eval "(setq byte-compile-error-on-warn t)" \
	  -L . -f batch-byte-compile org-tufte-mode.el org-tufte-mode-test.el
	@rm -f org-tufte-mode.elc org-tufte-mode-test.elc
	$(EMACS) --batch -Q \
	  --eval "(progn \
	            (require 'checkdoc) \
	            (checkdoc-file \"org-tufte-mode.el\") \
	            (dolist (name (list checkdoc-diagnostic-buffer \"*Warnings*\")) \
	              (when-let* ((buf (get-buffer name))) \
	                (with-current-buffer buf \
	                  (when (> (buffer-size) 0) \
	                    (princ (buffer-string)) \
	                    (kill-emacs 1))))))"
	@if [ -n "$(PACKAGE_LINT_DIR)" ]; then \
	  $(EMACS) --batch -Q -L "$(PACKAGE_LINT_DIR)" -l package-lint \
	    -f package-lint-batch-and-exit org-tufte-mode.el; \
	else \
	  echo "Skipping package-lint (set PACKAGE_LINT_DIR=/path/to/package-lint to run)."; \
	fi

check: lint test test-org10 test-tty

clean:
	rm -f *.elc
