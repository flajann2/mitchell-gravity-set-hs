# =============================================================================
# Makefile for the Mitchell Gravity Set (wraps cabal, README export, AUR)
# =============================================================================
# Run `make help` for the full list. Common ones:
#   make                  # Build (cabal build exe:mgs)
#   make run              # Build and run (both windows)
#   make test             # Run the test suite
#   make install          # Install mgs to ~/.local/bin
#   make install-hackage  # Install the released mgs from Hackage
#   make readme           # Export README.org -> .github/README.md
#   make upload-candidate # Hackage candidate (check it on the web, then:)
#   make publish          # Publish the release on Hackage
#   make release          # Check, tag, push tag, publish to the AUR
#   make aur-test         # Build the AUR package in a scratch copy
#   make flatpak-sources  # Regenerate the Flatpak's Haskell dependencies
#   make flatpak          # Build and install the Flatpak locally
#   make clean
#
# The master PKGBUILD lives in packaging/aur/$(PKG_NAME)/; the AUR clone in
# $(AUR_ROOT)/$(PKG_NAME)/ is only ever written by this Makefile.
#
# Releasing (jj with a colocated git repo: git HEAD is jj's @-):
#   1. bump version: in mitchell-gravity-set.cabal, and a ChangeLog.org entry
#   2. make readme metainfo-release, then commit (jj commit), so the release commit is @-
#   3. make release
# =============================================================================

PKG_NAME      ?= mitchell-gravity-set
EXE_NAME      ?= mgs
CABAL_FILE    := $(PKG_NAME).cabal

# Version from the .cabal file
VERSION := $(shell grep -m1 '^version:' $(CABAL_FILE) | cut -d: -f2 | tr -d ' \t')
TAG     := v$(VERSION)
TARBALL := dist/$(PKG_NAME)-$(VERSION).tar.gz
SDIST   := dist-newstyle/sdist/$(PKG_NAME)-$(VERSION).tar.gz

GITHUB_REMOTE ?= github
AUR_ROOT      ?= /development/aur
PKGREL        ?= 1
AUR_SRC       := packaging/aur/$(PKG_NAME)
AUR_DEST      := $(AUR_ROOT)/$(PKG_NAME)

FLATPAK_ID    := de.atomlogik.MitchellGravitySet
FLATPAK_DIR   := packaging/flatpak
FLATPAK_YAML  := $(FLATPAK_DIR)/$(FLATPAK_ID).yaml
FLATPAK_META  := $(FLATPAK_DIR)/$(FLATPAK_ID).metainfo.xml
FLATPAK_ARCH  ?= --arch x86_64
FLATHUB_DIR   ?= ../flathub
FLATPAK_BUILD := build-flatpak

PREFIX        ?= $(HOME)/.local
INSTALL_DIR   ?= $(PREFIX)/bin
JOBS          ?= $(shell nproc)
ARGS          ?=

README_ORG    := README.org
README_MD     := .github/README.md

INSTALL_FLAGS := --installdir=$(INSTALL_DIR) \
                 --install-method=copy \
                 --overwrite-policy=always

.DEFAULT_GOAL := build
.PHONY: help version deps build run run-gpu test check install install-desktop install-hackage uninstall \
        readme readme-check dist tag tag-push \
        changelog sdist upload-candidate publish docs-candidate docs-publish \
        aur-prepare aur-check aur-test aur-publish release \
        flatpak-sources flatpak-bump flatpak flatpak-run flatpak-lint flathub \
        metainfo-release metainfo-check flatpak-install-data \
        clean clean-aur distclean

# ---------------------------------------------------------------- info -------

help: ## List the targets
	@awk 'BEGIN {FS = ":.*## "} /^[a-zA-Z_-]+:.*## / {printf "  \033[36m%-14s\033[0m %s\n", $$1, $$2}' $(MAKEFILE_LIST)

version: ## Print the version from the .cabal file
	@echo $(VERSION)

deps: ## Install build tools (Arch, via aura)
	aura -S --needed ghc ghc-static cabal-install pandoc namcap

# --------------------------------------------------------------- build -------

build: ## Build mgs
	cabal build exe:$(EXE_NAME) -j$(JOBS)

run: build ## Build and run (ARGS="+RTS -s -RTS", say)
	cabal run exe:$(EXE_NAME) -- $(ARGS)

run-gpu: build ## Build and run on the discrete GPU of a hybrid laptop (prime-run)
	prime-run cabal run exe:$(EXE_NAME) -- $(ARGS)

test: ## Run the test suite
	cabal test --enable-tests

check: ## cabal check (package metadata)
	cabal check

install: install-desktop ## Install mgs to ~/.local/bin (or INSTALL_DIR=...), with its menu entry and icon
	@mkdir -p $(INSTALL_DIR)
	cabal install exe:$(EXE_NAME) $(INSTALL_FLAGS)
	@echo "Installed $(INSTALL_DIR)/$(EXE_NAME)"

# The menu entry and icons, under $(PREFIX)/share. The installed entry
# runs mgs by its full path, as launchers don't always have ~/.local/bin
# on their PATH.
DATA_DIR     ?= $(PREFIX)/share
ICON_SIZES   := 16 24 32 48 64 128 256 512
DESKTOP_FILE := mitchell-gravity-set.desktop

install-desktop: ## Install the menu entry and icons to ~/.local/share
	@mkdir -p $(DATA_DIR)/applications
	sed 's|^Exec=mgs|Exec=$(INSTALL_DIR)/$(EXE_NAME)|' packaging/$(DESKTOP_FILE) \
	  > $(DATA_DIR)/applications/$(DESKTOP_FILE)
	@for s in $(ICON_SIZES); do \
	  install -Dm644 packaging/icons/hicolor/$${s}x$${s}/apps/mitchell-gravity-set.png \
	    $(DATA_DIR)/icons/hicolor/$${s}x$${s}/apps/mitchell-gravity-set.png; \
	done
	@if command -v gtk-update-icon-cache >/dev/null; then gtk-update-icon-cache -q -t $(DATA_DIR)/icons/hicolor; fi
	@if command -v update-desktop-database >/dev/null; then update-desktop-database -q $(DATA_DIR)/applications; fi
	@echo "Installed the menu entry and icons under $(DATA_DIR)"

# Built outside this tree (from /tmp) so cabal fetches the release from
# Hackage, not the local package; the allow-newer is for GHC 9.14+.
install-hackage: ## Install the released mgs from Hackage to ~/.local/bin
	@mkdir -p $(INSTALL_DIR)
	cabal update
	cd /tmp && cabal install $(PKG_NAME) $(INSTALL_FLAGS) \
	  --allow-newer=h-raylib:template-haskell
	@echo "Installed $(INSTALL_DIR)/$(EXE_NAME) from Hackage"

uninstall: ## Remove the installed mgs, its menu entry and icons
	rm -f $(INSTALL_DIR)/$(EXE_NAME)
	rm -f $(DATA_DIR)/applications/$(DESKTOP_FILE)
	@for s in $(ICON_SIZES); do \
	  rm -f $(DATA_DIR)/icons/hicolor/$${s}x$${s}/apps/mitchell-gravity-set.png; \
	done

# -------------------------------------------------------------- README -------
# GitHub shows .github/README.md in preference to README.org.

# Links in .github/README.md resolve from .github/, so relative links to
# files in the repo (docs/x.png) are made root-relative (/docs/x.png).
# In README.org, write them relative: [[file:docs/images/x.png]].
README_GEN = pandoc $(README_ORG) -f org -t gfm --wrap=none | \
  sed -E 's\#\]\((\./)?(docs|packaging|app|src|test)/\#](/\2/\#g'

$(README_MD): $(README_ORG)
	@mkdir -p $(dir $@)
	$(README_GEN) > $@

readme: $(README_MD) ## Export README.org to .github/README.md

readme-check: ## Fail if .github/README.md doesn't match README.org
	@# compares contents, not timestamps: checkouts (jj new, git checkout)
	@# rewrite both files with arbitrary relative times
	@$(README_GEN) | cmp -s - $(README_MD) || \
	  { echo "$(README_MD) is out of date; run 'make readme' and commit."; exit 1; }

# ------------------------------------------------------------- release -------

dist: ## Source tarball of the last commit (git HEAD = jj @-)
	@mkdir -p dist
	git archive --format=tar.gz --prefix=$(PKG_NAME)-$(VERSION)/ -o $(TARBALL) HEAD
	@echo "Created $(TARBALL)"

tag: ## Tag the last commit as v<version>
	@git rev-parse -q --verify refs/tags/$(TAG) >/dev/null && \
	  { echo "Tag $(TAG) already exists; bump the version in $(CABAL_FILE)."; exit 1; } || true
	git tag -a $(TAG) -m "Release $(VERSION)"
	@echo "Tagged $(TAG) on $$(git rev-parse --short HEAD)"

tag-push: ## Push the tag to GitHub
	git push $(GITHUB_REMOTE) $(TAG)

# ------------------------------------------------------------- Hackage -------
# Hackage shows a Markdown changelog, not an .org one.

changelog: ## Convert ChangeLog.org to CHANGELOG.md (for Hackage)
	pandoc ChangeLog.org -f org -t gfm --wrap=none -o CHANGELOG.md

sdist: changelog readme ## cabal check, then the Hackage source tarball
	cabal check
	cabal sdist
	@echo "Created $(SDIST)"

upload-candidate: sdist ## Upload as a Hackage candidate (not public)
	cabal upload $(SDIST)
	@echo "Check https://hackage.haskell.org/package/$(PKG_NAME)-$(VERSION)/candidate"

publish: sdist ## Publish the release on Hackage (permanent; asks first)
	@printf "Publish $(PKG_NAME) $(VERSION) on Hackage? This can't be undone. [y/N] "; \
	  read ans; [ "$$ans" = "y" ] || { echo "Aborted."; exit 1; }
	cabal upload --publish $(SDIST)

# Hackage's builders may not build the docs (h-raylib needs X11 and GL
# headers), so the docs can be built here and uploaded.
docs-candidate: ## Build Haddock docs and upload them to the candidate
	cabal haddock lib:$(PKG_NAME) --haddock-for-hackage
	cabal upload -d dist-newstyle/$(PKG_NAME)-$(VERSION)-docs.tar.gz

docs-publish: ## Build Haddock docs and upload them to the published release
	cabal haddock lib:$(PKG_NAME) --haddock-for-hackage
	cabal upload -d --publish dist-newstyle/$(PKG_NAME)-$(VERSION)-docs.tar.gz

# ----------------------------------------------------------------- AUR -------

aur-prepare: ## Set pkgver, update checksums and .SRCINFO in the AUR clone
	@test -d $(AUR_DEST)/.git || \
	  { echo "No AUR clone at $(AUR_DEST); run:"; \
	    echo "  git clone ssh://aur@aur.archlinux.org/$(PKG_NAME).git $(AUR_DEST)"; exit 1; }
	@git ls-remote --exit-code --tags $(GITHUB_REMOTE) $(TAG) >/dev/null || \
	  { echo "$(TAG) is not on $(GITHUB_REMOTE); run 'make tag tag-push' first."; exit 1; }
	sed -i -E 's/^pkgver=.*/pkgver=$(VERSION)/; s/^pkgrel=.*/pkgrel=$(PKGREL)/' $(AUR_SRC)/PKGBUILD
	cp $(AUR_SRC)/PKGBUILD $(AUR_DEST)/PKGBUILD
	cd $(AUR_DEST) && updpkgsums && makepkg --printsrcinfo > .SRCINFO
	cp $(AUR_DEST)/PKGBUILD $(AUR_SRC)/PKGBUILD
	@echo "$(PKG_NAME) $(VERSION)-$(PKGREL) ready in $(AUR_DEST); checksum copied back to $(AUR_SRC)"

aur-check: ## Lint the PKGBUILD with namcap
	namcap $(AUR_SRC)/PKGBUILD

aur-test: aur-prepare ## Build the package in a scratch copy and lint it
	@tmp=$$(mktemp -d) && cp $(AUR_DEST)/PKGBUILD $$tmp/ && \
	  cd $$tmp && makepkg -sf --noconfirm && namcap *.pkg.tar.zst; \
	  status=$$?; rm -rf $$tmp; exit $$status

aur-publish: readme-check aur-prepare ## Commit and push to the AUR (asks first)
	@cd $(AUR_DEST) && git --no-pager diff --stat && git --no-pager diff
	@printf "Push $(PKG_NAME) $(VERSION)-$(PKGREL) to the AUR? [y/N] "; \
	  read ans; [ "$$ans" = "y" ] || { echo "Aborted."; exit 1; }
	cd $(AUR_DEST) && git add PKGBUILD .SRCINFO && \
	  git commit -m "Update to $(VERSION)-$(PKGREL)" && git push

release: readme-check metainfo-check build test ## Tag, push tag, publish to the AUR (asks first)
	@printf "Release $(VERSION): tag $$(git rev-parse --short HEAD) as $(TAG) and push? [y/N] "; \
	  read ans; [ "$$ans" = "y" ] || { echo "Aborted."; exit 1; }
	$(MAKE) tag tag-push
	$(MAKE) aur-publish

# ------------------------------------------------------------- flatpak -------
# The manifest, metainfo and desktop entry in $(FLATPAK_DIR)/ are kept by
# hand. The Flatpak build installs the desktop entry, metainfo, icon and
# licence with `make flatpak-install-data PREFIX=/app` from the tagged
# release, so the metainfo's <release> entry must be committed before
# tagging (make metainfo-release; make release checks it). haskell-sources.yaml (GHC and every Haskell dependency, pinned) is
# generated by cabal-flatpak from cabal's build plan: rerun flatpak-sources
# whenever a dependency changes. cabal-flatpak writes it at the project
# root; it is moved next to the manifest.
#
# Releasing: after `make release`, run `make flatpak-bump flatpak-sources`
# and commit, so the manifest builds the new tag; then `make flathub`.

flatpak-sources: ## Regenerate the Flatpak's haskell-sources.yaml from the build plan
	cabal build all --dry-run --disable-tests --disable-benchmarks
	cabal-flatpak generate --dependencies --force $(FLATPAK_ARCH)
	mv haskell-sources.yaml $(FLATPAK_DIR)/haskell-sources.yaml
	sed -i -f $(FLATPAK_DIR)/h-raylib-bounds.sed $(FLATPAK_DIR)/haskell-sources.yaml

# Before tagging: the tagged metainfo is what the Flatpak installs, so it
# must already list this release. Screenshots are pinned to the new tag,
# which exists by the time Flathub fetches them.
metainfo-release: ## List $(VERSION) in the metainfo (dated today) and pin screenshots to $(TAG); run before tagging
	@grep -q 'release version="$(VERSION)"' $(FLATPAK_META) || \
	  sed -i "s|  <releases>|  <releases>\n    <release version=\"$(VERSION)\" date=\"$$(date +%F)\"/>|" $(FLATPAK_META)
	@sed -i -E "s|(mitchell-gravity-set-hs/)[^/]+(/docs/images/)|\1$(TAG)\2|" $(FLATPAK_META)
	@echo "Metainfo lists $(VERSION); commit it before make release"

metainfo-check: ## Fail if the metainfo doesn't list $(VERSION)
	@grep -q 'release version="$(VERSION)"' $(FLATPAK_META) || \
	  { echo "$(FLATPAK_META) has no <release> for $(VERSION); run 'make metainfo-release' and commit."; exit 1; }

flatpak-bump: metainfo-check ## Point the Flatpak manifest at $(TAG)
	@commit=$$(git rev-list -n1 $(TAG)) || { echo "No tag $(TAG); run make tag first."; exit 1; }; \
	  sed -i -E -e "s/^(    tag: ).*/\1$(TAG)/" -e "s/^(    commit: ).*/\1$$commit/" $(FLATPAK_YAML); \
	  echo "Flatpak manifest -> $(TAG) ($$commit)"

# Run by the Flatpak build (PREFIX=/app) from the tagged source tree.
flatpak-install-data: ## Install the Flatpak's desktop entry, metainfo, icon and licence under $(PREFIX)
	install -Dm644 $(FLATPAK_DIR)/$(FLATPAK_ID).desktop $(PREFIX)/share/applications/$(FLATPAK_ID).desktop
	install -Dm644 $(FLATPAK_META) $(PREFIX)/share/metainfo/$(FLATPAK_ID).metainfo.xml
	install -Dm644 packaging/icons/hicolor/512x512/apps/mitchell-gravity-set.png \
	  $(PREFIX)/share/icons/hicolor/512x512/apps/$(FLATPAK_ID).png
	install -Dm644 LICENSE $(PREFIX)/share/licenses/$(FLATPAK_ID)/LICENSE

flatpak: ## Build the Flatpak and install it for this user
	flatpak-builder --user --install --force-clean \
	  --install-deps-from=flathub $(FLATPAK_BUILD) $(FLATPAK_YAML)

flatpak-run: ## Run the installed Flatpak
	flatpak run $(FLATPAK_ID) $(ARGS)

flathub: ## Copy the Flathub submission files into $(FLATHUB_DIR) (your flathub/flathub fork)
	@test -d $(FLATHUB_DIR)/.git || { echo "No git repo at $(FLATHUB_DIR); clone your fork of flathub/flathub there."; exit 1; }
	cp $(FLATPAK_YAML) $(FLATPAK_DIR)/haskell-sources.yaml $(FLATPAK_DIR)/flathub.json $(FLATHUB_DIR)/
	@cd $(FLATHUB_DIR) && rm -f $(FLATPAK_ID).metainfo.xml $(FLATPAK_ID).desktop
	@echo "Staged in $(FLATHUB_DIR); commit there and open the PR against the new-pr branch."

flatpak-lint: ## Lint the manifest and metainfo (Flathub's linter)
	flatpak run --command=flatpak-builder-lint org.flatpak.Builder manifest $(FLATPAK_YAML)
	flatpak run --command=flatpak-builder-lint org.flatpak.Builder appstream $(FLATPAK_META)

# ---------------------------------------------------------------- clean ------

clean: ## Remove build products
	cabal clean

clean-aur: ## Remove makepkg leftovers from the AUR clone
	-cd $(AUR_DEST) && rm -rf src pkg *.tar.gz *.pkg.tar.zst

distclean: clean clean-aur ## clean, plus dist/
	rm -rf dist
