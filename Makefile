# Sigillo: everything runs in Emacs.
#
#   make            compile lisp/ and run the tests
#   make test       the tests: the prelude, the examples, the cases of the kernel
#   make check M=tests/esempi.sigillo     check one file after the prelude (or several)

EMACS ?= emacs
BATCH  = $(EMACS) --batch -Q -L lisp

LISP = $(wildcard lisp/sigillo*.el)

all: compile test

compile: $(LISP:.el=.elc)

lisp/%.elc: lisp/%.el
	@$(BATCH) --eval '(setq byte-compile-error-on-warn t load-prefer-newer t)' -f batch-byte-compile $<

# The modules a test reads are compiled with everything: a stale .elc is never loaded.
test: compile
	$(BATCH) -l tests/sigillo-test.el -f ert-run-tests-batch-and-exit

check: compile
	$(BATCH) -l sigillo -f sigillo-batch-check $(M)

clean:
	rm -f lisp/*.elc tests/*.elc

.PHONY: all compile test check clean
