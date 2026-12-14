EMACS ?= emacs
EGAF_DIR ?=
EGFX_DIR ?=

LOAD_FLAGS := -L . -L lisp
ifneq ($(EGAF_DIR),)
LOAD_FLAGS += -L $(EGAF_DIR)
endif
ifneq ($(EGFX_DIR),)
LOAD_FLAGS += -L $(EGFX_DIR)
endif

.PHONY: test test-parser compile clean

test-parser:
	$(EMACS) -Q --batch $(LOAD_FLAGS) -l tests/egaf-org-tests.el \
		-f ert-run-tests-batch-and-exit

test: test-parser

compile:
	$(EMACS) -Q --batch $(LOAD_FLAGS) \
		--eval '(setq byte-compile-error-on-warn nil)' \
		-f batch-byte-compile egaf-org.el lisp/*.el

clean:
	rm -f *.elc lisp/*.elc tests/*.elc
