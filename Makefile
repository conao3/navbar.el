# Offline build and test entry points for navbar.el.

EMACS ?= emacs
BATCH = "$(EMACS)" -Q --batch -L . --eval '(setq load-prefer-newer t)'
SOURCES = navbar.el navbar-item.el
COMPILED = $(SOURCES:.el=.elc)

.PHONY: all build lint check allcheck test clean

all: build

build: $(COMPILED)

%.elc: %.el
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<

navbar-item.elc: navbar.elc

lint:
	$(BATCH) --eval '(dolist (file (list "navbar.el" "navbar-item.el" "navbar-tests.el")) (with-temp-buffer (insert-file-contents file) (emacs-lisp-mode) (check-parens)))'

check: lint build
	$(BATCH) -l navbar-tests.el -f ert-run-tests-batch-and-exit

allcheck test: check

clean:
	rm -f $(COMPILED)
