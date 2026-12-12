EMACS ?= emacs

.PHONY: test unit smoke

## Everything: fast unit tests, then a full-config smoke test.
test: unit smoke

## Unit tests for lisp/ (no config, no network, ~instant).
unit:
	$(EMACS) -Q --batch -L lisp -l test/cjrl-lean-test.el -f ert-run-tests-batch-and-exit

## Load the real init.el, open a Lean file in a throwaway Lake project, and
## check that the whole Lean setup works end to end (needs elan on PATH).
smoke:
	$(EMACS) -Q --batch -l test/startup-smoke.el
