EMACS ?= emacs
ELFILES = mindmapper.el mindmapper-agent.el

.PHONY: test compile render clean

test:
	$(EMACS) -Q --batch -L . \
		-l test/mindmapper-test.el \
		-l test/mindmapper-agent-test.el \
		-f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . -f batch-byte-compile $(ELFILES)

render:
	$(EMACS) -Q --batch -L . \
		--eval '(progn (require (quote mindmapper)) (mindmapper-batch-render "mindmaps/web-vulnerabilities.mindmap"))'

clean:
	rm -f *.elc
