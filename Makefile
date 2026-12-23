EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L .

.PHONY: check compile test

check: compile test

# Do not leave a .elc behind: Emacs would load it even when it is out of date
compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile blood-mode.el
	rm -f blood-mode.elc

test:
	$(BATCH) -l test/blood-mode-tests.el -f ert-run-tests-batch-and-exit
