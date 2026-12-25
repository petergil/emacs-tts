EMACS ?= emacs
SHELLCHECK ?= shellcheck
# Number of processes to split the tests over; empty for the default
SHARDS ?=

.PHONY: test lint lint-shellcheck lint-emacs

test:
	EMACS="$(EMACS)" scripts/run-tests.sh $(SHARDS)

lint: lint-shellcheck lint-emacs

lint-shellcheck:
	$(SHELLCHECK) scripts/*.sh

lint-emacs:
	$(EMACS) -Q --batch -L . -l scripts/lint.el *.el scripts/*.el
