EMACS ?= emacs
TEST_FILE = azure-browser-test.el

.PHONY: test compile clean

test:
	$(EMACS) -Q --batch -L . -L test -l $(TEST_FILE) -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . -L test -f batch-byte-compile azure-browser.el $(TEST_FILE)

clean:
	rm -f azure-browser.elc *.elc
