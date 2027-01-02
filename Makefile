# SPDX-License-Identifier: AGPL-3.0-or-later
EMACS ?= emacs

SRC_DIRS := . $(sort $(patsubst %/,%,$(dir $(wildcard src/*/*.el))))
LOAD_FLAGS := $(addprefix -L ,$(SRC_DIRS))
FILES = lispm-ui.el $(wildcard src/*/*.el)
EXAMPLES = $(wildcard examples/*.el)

.PHONY: all test test-algebra-ui lint compile i18n golden gallery

all: test lint compile

test:
	$(EMACS) -Q --batch $(LOAD_FLAGS) -l test/lispm-ui-test-suite.el -f ert-run-tests-batch-and-exit

# A live X display is needed: xvfb-run -a -s '-screen 0 1280x900x24' make test-algebra-ui
test-algebra-ui:
	@set -e; home=$$(mktemp -d); trap 'rm -rf "$$home"' EXIT; \
	HOME="$$home" $(EMACS) -Q $(LOAD_FLAGS) -l test/lispm-ui-alert-graphical.el

lint:
	$(EMACS) -Q --batch -L . -l test/lispm-ui-layout-lint-test.el -f ert-run-tests-batch-and-exit

# A check: the .elc files are removed again, as they would shadow the
# sources of a checkout Emacs loads from.
compile:
	$(EMACS) -Q --batch $(LOAD_FLAGS) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(FILES) $(EXAMPLES); \
	status=$$?; rm -f lispm-ui.elc src/*/*.elc examples/*.elc; exit $$status

# The messages each catalog of i18n/ lacks, and those it holds that the
# code no longer gives.
i18n:
	$(EMACS) -Q --batch $(LOAD_FLAGS) -l test/lispm-ui-test.el -f lispm-ui-test-report-catalogs

# What LispM Desktop drew, which LispM UI's tests compare its drawing with,
# from its lisp/ as LISPM_DESKTOP names it, at a commit from before LispM UI
# drew for it, with the lisp/ of LispM's agent, which it requires, as
# LISPM_AGENT names it: see test/lispm-ui-golden.el.
golden:
	@test -n "$(LISPM_DESKTOP)" -a -n "$(LISPM_AGENT)" || { echo "Say where LispM Desktop's lisp/ and LispM's are: make golden LISPM_DESKTOP=... LISPM_AGENT=..."; exit 2; }
	$(EMACS) -Q --batch $(LOAD_FLAGS) -L $(LISPM_DESKTOP) -L $(LISPM_AGENT) -l test/lispm-ui-golden.el -f lispm-ui-golden-write

# Every control drawn, in each of its states, as SVG in gallery/ (or where
# GALLERY says), with gallery/index.html showing them: to look at.
gallery:
	$(EMACS) -Q --batch $(LOAD_FLAGS) -l test/lispm-ui-gallery.el -f lispm-ui-gallery-write
