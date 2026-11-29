EMACS ?= emacs

.PHONY: guides

guides:
	$(EMACS) -Q --batch -l docs/build.el -f mailx-docs-build-guides
