# Offline build and test entry points for navbar.el.

EMACS ?= emacs
BATCH = "$(EMACS)" -Q --batch -L . --eval '(setq load-prefer-newer t)'
SOURCES = navbar.el navbar-item.el
TEST_SOURCES = navbar-tests.el cort-test.el scripts/check-lisp.el
LISP_FILES = $(SOURCES) $(TEST_SOURCES)
COMPILED = $(SOURCES:.el=.elc)
TEST_COMPILED = $(TEST_SOURCES:.el=.elc)

.PHONY: all build lint check allcheck test clean

all: build

build: $(COMPILED)

%.elc: %.el
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<

navbar-item.elc: navbar.elc
navbar-tests.elc: navbar-item.elc

lint:
	$(BATCH) -l scripts/check-lisp.el --eval '(navbar-check-lisp (list $(foreach file,$(LISP_FILES),"$(file)")))'

check: lint build $(TEST_COMPILED)
	$(BATCH) -l navbar-tests.el -f ert-run-tests-batch-and-exit

allcheck test: check

clean:
	rm -f $(COMPILED) $(TEST_COMPILED)
