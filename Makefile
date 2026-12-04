## Makefile

# Copyright (C) 2019  Naoya Yamashita

# This program is free software; you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.

# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.

# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <https://www.gnu.org/licenses/>.

all:

REPO_USER    := conao3
PACKAGE_NAME := ppp
REPO_NAME    := ppp.el
TESTFILE     := ppp-tests.el

EMACS        ?= emacs
ELS          := $(PACKAGE_NAME).el

GIT_HOOKS    := pre-commit

##################################################

.PHONY: all help build lint test clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Byte-compile $(PACKAGE_NAME))
	$(info   - make lint     # Run checkdoc and package-lint)
	$(info   - make test     # Test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files, docker conf files)
	$(info )
	$(info Testing requires `cask`. Linting requires `package-lint`.)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

%.elc: %.el
	$(EMACS) -Q --batch --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<

.cask: Cask
	cask install
	touch $@

##############################

build: $(ELS:%.el=%.elc)

lint: build
	$(EMACS) -Q --batch -l checkdoc $(ELS) -f checkdoc-batch $(TESTFILE) -f checkdoc-batch
	$(EMACS) -Q --batch --eval '(progn (package-initialize) (setq package-lint-batch-fail-on-warnings t))' -l package-lint -f package-lint-batch-and-exit $(ELS)

test: build .cask
	cask exec $(EMACS) -Q --batch -L . -l $(TESTFILE) -f cort-test-run -f ert-run-tests-batch-and-exit

clean:
	rm -rf $(ELS:%.el=%.elc) .cask
