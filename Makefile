EMACS ?= emacs
FILES = devsy-auth.el devsy-backend.el devsy-tramp.el devsy-devcontainer.el devsy-ui.el devsy-integrations.el devsy.el

.PHONY: all compile test clean

all: compile test

compile:
	$(EMACS) --batch -L . --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(FILES)

test:
	$(EMACS) --batch -L . -l test/devsy-test.el -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc
