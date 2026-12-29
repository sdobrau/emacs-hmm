EMACS ?= emacs
ELFILES = emacs-hmm.el

.PHONY: test compile clean

test:
	$(EMACS) -Q --batch -L . \
		-l test/emacs-hmm-test.el \
		-l test/emacs-hmm-view-test.el \
		-l test/emacs-hmm-org-test.el \
		-l test/emacs-hmm-markdown-test.el \
		-l test/emacs-hmm-todo-test.el \
		-f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . -f batch-byte-compile $(ELFILES)

clean:
	rm -f *.elc

