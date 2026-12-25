EMACS ?= emacs
SHELLCHECK ?= shellcheck
# Number of processes to split the tests over; empty for the default
SHARDS ?=

.PHONY: test coverage lint lint-shellcheck lint-emacs pre-commit install-hooks

test:
	EMACS="$(EMACS)" scripts/run-tests.sh $(SHARDS)

coverage:
	$(EMACS) -Q --batch -L . -l scripts/coverage.el \
		$(filter-out %-test.el,$(wildcard *.el))

lint: lint-shellcheck lint-emacs

lint-shellcheck:
	$(SHELLCHECK) scripts/*.sh .hooks/*

lint-emacs:
	$(EMACS) -Q --batch -L . -l scripts/lint.el *.el scripts/*.el

pre-commit: lint test

# Git then uses them from there, so changes to them need no reinstalling
install-hooks:
	git config core.hooksPath .hooks
