EMACS ?= emacs
ORG_DIR ?=
PACKAGE_LINT_DIR ?=

.PHONY: test test-org10 lint check clean

test:
	$(EMACS) --batch -Q -L . -l repeat-todo-test -f ert-run-tests-batch-and-exit

test-org10:
	@if [ -n "$(ORG_DIR)" ]; then \
	  $(EMACS) --batch -Q -L "$(ORG_DIR)" \
	    --eval "(progn (require 'org) (unless (string-prefix-p \"10.\" (org-version)) (error \"Expected Org 10.x from ORG_DIR, got %s\" (org-version))))" \
	    -L . -l repeat-todo-test -f ert-run-tests-batch-and-exit; \
	else \
	  echo "Skipping test-org10 (set ORG_DIR=/path/to/org to run against Org 10)."; \
	fi

lint:
	@status=0; \
	$(EMACS) --batch -Q \
	  --eval "(setq byte-compile-error-on-warn t)" \
	  -L . -f batch-byte-compile repeat-todo.el repeat-todo-test.el || status=$$?; \
	rm -f repeat-todo.elc repeat-todo-test.elc; \
	exit $$status
	$(EMACS) --batch -Q \
	  --eval "(progn \
	            (require 'checkdoc) \
	            (checkdoc-file \"repeat-todo.el\") \
	            (dolist (name (list checkdoc-diagnostic-buffer \"*Warnings*\")) \
	              (when-let* ((buf (get-buffer name))) \
	                (with-current-buffer buf \
	                  (when (> (buffer-size) 0) \
	                    (princ (buffer-string)) \
	                    (kill-emacs 1))))))"
	@if [ -n "$(PACKAGE_LINT_DIR)" ]; then \
	  $(EMACS) --batch -Q -L "$(PACKAGE_LINT_DIR)" -l package-lint \
	    --eval "(setq package-lint-batch-fail-on-warnings t)" \
	    -f package-lint-batch-and-exit repeat-todo.el; \
	else \
	  echo "Skipping package-lint (set PACKAGE_LINT_DIR=/path/to/package-lint to run)."; \
	fi

check: lint test test-org10

clean:
	rm -f *.elc
