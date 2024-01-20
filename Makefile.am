# guix-qa-frontpage
#
# Copyright © 2022 Christopher Baines <mail@cbaines.net>
#
# This file is part of guix-qa-frontpage.
#
# guix-qa-frontpage is free software; you can redistribute it and/or
# modify it under the terms of the GNU General Public License as
# published by the Free Software Foundation; either version 3 of the
# License, or (at your option) any later version.
#
# guix-qa-frontpage is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
# General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with the guix-qa-frontpage.  If not, see
# <http://www.gnu.org/licenses/>.

include guile.am

bin_SCRIPTS =							\
  scripts/guix-qa-frontpage

moddir = $(prefix)/share/guile/site/$(GUILE_EFFECTIVE_VERSION)
godir  = $(prefix)/lib/guile/$(GUILE_EFFECTIVE_VERSION)/site-ccache
assetsdir = $(datadir)/@PACKAGE@

SOURCES =									\
  guix-qa-frontpage/utils.scm							\
  guix-qa-frontpage/server.scm							\
  guix-qa-frontpage/database.scm						\
  guix-qa-frontpage/patchwork.scm						\
  guix-qa-frontpage/guix-data-service.scm					\
  guix-qa-frontpage/package.scm						\
  guix-qa-frontpage/branch.scm							\
  guix-qa-frontpage/issue.scm							\
  guix-qa-frontpage/mumi.scm							\
  guix-qa-frontpage/reproducible-builds.scm					\
  guix-qa-frontpage/debbugs.scm						\
  guix-qa-frontpage/derivation-changes.scm					\
  guix-qa-frontpage/manage-builds.scm						\
  guix-qa-frontpage/manage-patch-branches.scm					\
  guix-qa-frontpage/git-repository.scm						\
  guix-qa-frontpage/view/util.scm						\
  guix-qa-frontpage/view/home.scm						\
  guix-qa-frontpage/view/package.scm						\
  guix-qa-frontpage/view/branches.scm						\
  guix-qa-frontpage/view/patches.scm						\
  guix-qa-frontpage/view/branch.scm						\
  guix-qa-frontpage/view/shared.scm						\
  guix-qa-frontpage/view/reproducible-builds.scm				\
  guix-qa-frontpage/view/issue.scm

README.html: README.org
	emacs -q --no-splash -batch -visit README.org \
		-eval "(progn (require 'org) (let ((org-export-htmlize-output-type 'css)) (org-html-export-to-html nil nil nil t nil)))"

qa-information-flow.png: qa-information-flow.plantuml
	plantuml -v qa-information-flow.plantuml

install-data-local: README.html qa-information-flow.png
	mkdir -p "$(DESTDIR)$(pkgdatadir)" || exit 1;
	cp -r assets "$(DESTDIR)$(pkgdatadir)/" || exit 1;
	mkdir -p "$(DESTDIR)$(docdir)";
	cp README.org "$(DESTDIR)$(docdir)/README.org"
	cp README.html "$(DESTDIR)$(docdir)/README.html"
	cp qa-information-flow.plantuml qa-information-flow.png "$(DESTDIR)$(docdir)"
