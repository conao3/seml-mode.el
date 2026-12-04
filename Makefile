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

EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L . -l scripts/build.el

.PHONY: all build lint test check deps clean git-hook

all: check

deps:
	$(BATCH) -f seml-build-install

build: deps
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile seml-mode.el

lint: deps
	$(BATCH) -f seml-build-lint

test: build
	$(BATCH) -l seml-mode-tests.el -f cort-run-tests -f ert-run-tests-batch-and-exit

check: lint test

clean:
	rm -rf seml-mode.elc .elpa

git-hook:
	cp -a git-hooks/pre-commit .git/hooks/pre-commit
