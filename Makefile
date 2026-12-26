EMACS ?= emacs

.PHONY: test install unit config gui smoke freeze

## Everything: unit tests, the whole config, then Lean end to end.
test: unit config smoke

## Load the config once, which installs any missing packages.
install:
	$(EMACS) -Q --batch -l early-init.el -l init.el

## Unit tests for lisp/ (no config, no network, ~instant).
unit:
	$(EMACS) -Q --batch -L lisp -l test/cjrl-lean-test.el -f ert-run-tests-batch-and-exit

## Load the real init.el and check packages, keys and modes (no Lean needed).
config:
	$(EMACS) -Q --batch -l test/config-test.el -f ert-run-tests-batch-and-exit

## Start Emacs normally, in a window on a virtual display (needs xvfb).
gui:
	xvfb-run -a -s "-screen 0 1400x900x24" timeout 120 $(EMACS) -l test/startup-gui.el

## Load the real init.el, open a Lean file in a throwaway Lake project, and
## check that the whole Lean setup works end to end (needs elan on PATH).
## SMOKE_INFOVIEW=no leaves out the infoview, which needs Chrome.
smoke:
	$(EMACS) -Q --batch -l test/startup-smoke.el

## Record the installed version of every package in straight/versions/.  CI and
## new machines install exactly those.  Run after updating packages; commit it.
freeze:
	$(EMACS) -Q --batch -l early-init.el -l init.el --eval '(straight-freeze-versions t)'
