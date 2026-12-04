## Makefile

all:

REPO_USER    := conao3
PACKAGE_NAME := oj
REPO_NAME    := oj.el

EMACS        ?= emacs
export CASK_EMACS ?= $(EMACS)
ELS          := $(PACKAGE_NAME).el

CHECKDOC     := (progn (checkdoc-current-buffer t) \
                 (when checkdoc-pending-errors \
                   (princ (with-current-buffer checkdoc-diagnostic-buffer (buffer-string))) \
                   (kill-emacs 1)))

GIT_HOOKS    := pre-commit

##################################################

.PHONY: all git-hook help build lint test clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Compile Elisp files)
	$(info   - make lint     # Run package-lint and checkdoc)
	$(info   - make test     # Compile Elisp files and test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files)
	$(info )
	$(info This Makefile required `cask`)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

%.elc: %.el .cask/.installed
	cask exec $(EMACS) -Q --batch -f batch-byte-compile $<

.cask/.installed: Cask $(ELS)
	cask install
	touch $@

##############################

build: $(ELS:%.el=%.elc)

lint: .cask/.installed
	cask emacs --batch -l package-lint \
		-f package-lint-batch-and-exit $(ELS)
	cask exec $(EMACS) -Q --batch -l checkdoc $(ELS) \
		--eval '$(CHECKDOC)'

test: build
	cask exec $(EMACS) -Q --batch -L . -l $(PACKAGE_NAME)-tests.el -f cort-test-run

clean:
	rm -rf $(ELS:%.el=%.elc) .cask
