EMACS ?= emacs
ELFILES = mindmapper.el

.PHONY: test compile clean

test:
	$(EMACS) -Q --batch -L . \
		-l test/mindmapper-test.el \
		-l test/mindmapper-view-test.el \
		-l test/mindmapper-org-test.el \
		-l test/mindmapper-markdown-test.el \
		-l test/mindmapper-todo-test.el \
		-f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . -f batch-byte-compile $(ELFILES)

clean:
	rm -f *.elc

