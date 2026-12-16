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
PACKAGE_NAME := leaf-browser
REPO_NAME    := leaf-browser.el

EMACS        ?= emacs

GIT_HOOKS    := pre-commit

##################################################

.PHONY: all build lint test check clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make test     # Test $(PACKAGE_NAME))
	$(info   - make check    # Lint and test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files, docker conf files)
	$(info )
	$(info This Makefile required `keg`)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

.keg: Keg
	keg install
	touch $@

build: .keg
	keg build

##############################

lint: .keg
	keg lint

check: lint test

test: build
	keg exec $(EMACS) --batch -L . -l tests/leaf-browser-test.el -f ert-run-tests-batch-and-exit

clean:
	keg clean
	rm -rf .keg
