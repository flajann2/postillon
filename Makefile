# =============================================================================
# Makefile for Postillon (wraps cabal, the playground, and releases)
# =============================================================================
# Run `make help` for the full list. Common ones:
#   make                  # Build the library and the playground
#   make demo             # A router and two dealers, talking
#   make router           # Just the router; then, in another terminal:
#   make dealer ID=w1     #   a dealer, as many as you like
#   make play             # List the other playground programs
#   make test             # Run the test suite
#   make docs             # Build the API reference and open it
#   make upload-candidate # Hackage candidate (check it on the web, then:)
#   make publish          # Publish the release on Hackage
#   make release          # Check, tag and push the tag
#   make clean
#
# Releasing (what master is, see REV below):
#   1. bump version: in postillon.cabal, and a CHANGELOG.org entry
#   2. commit, move master there and push it
#   3. make release, and make publish if it is to go on Hackage
# =============================================================================

PKG_NAME      ?= postillon
CABAL_FILE    := $(PKG_NAME).cabal

# Version from the .cabal file
VERSION := $(shell grep -m1 '^version:' $(CABAL_FILE) | cut -d: -f2 | tr -d ' \t')
TAG     := v$(VERSION)
SDIST   := dist-newstyle/sdist/$(PKG_NAME)-$(VERSION).tar.gz

GITHUB_REMOTE ?= github

# What to release. In a jj repository git's HEAD is the parent of the working
# copy, which need not be what you are looking at, so name the branch there.
REV ?= $(if $(wildcard .jj),master,HEAD)

JOBS          ?= $(shell nproc)
ARGS          ?=

# For the playground
ID            ?= w1
ENDPOINT      ?=
PROG          ?=

.DEFAULT_GOAL := build
.PHONY: help version deps build lib test check docs format format-check \
        demo router dealer play \
        tag-check tag tag-push release \
        sdist upload-candidate publish docs-candidate docs-publish \
        clean

# ---------------------------------------------------------------- info -------

help: ## List the targets
	@awk 'BEGIN {FS = ":.*## "} /^[a-zA-Z_-]+:.*## / {printf "  \033[36m%-17s\033[0m %s\n", $$1, $$2}' $(MAKEFILE_LIST)

version: ## Print the version from the .cabal file
	@echo $(VERSION)

deps: ## Install the C library it needs (Arch, via aura); GHC 9.14 and cabal are up to you
	aura -S --needed zeromq pkgconf

# --------------------------------------------------------------- build -------

build: ## Build the library and all playground programs
	cabal build all -j$(JOBS)

lib: ## Build only the library
	cabal build lib:$(PKG_NAME) -j$(JOBS)

test: ## Run the test suite
	cabal test --test-show-details=direct

check: ## cabal check (package metadata)
	cabal check

docs: ## Build the API reference and open it in the browser
	cabal haddock lib:$(PKG_NAME) --open

format: ## Format the library with fourmolu
	fourmolu --mode inplace lib

format-check: ## Fail if the library is not formatted
	fourmolu --mode check lib

# ---------------------------------------------------------- playground -------

demo: ## Run a router and two dealers together, until Ctrl-C
	cabal build exe:zio-router exe:zio-dealer -j$(JOBS)
	@router="$$(cabal list-bin exe:zio-router)" && dealer="$$(cabal list-bin exe:zio-dealer)" || exit 1; \
	  "$$dealer" w1 >/dev/null & one=$$!; \
	  "$$dealer" w2 >/dev/null & two=$$!; \
	  trap 'kill $$one $$two 2>/dev/null' EXIT; trap 'exit 0' INT TERM; \
	  "$$router"

router: ## Run zio-router (ENDPOINT=tcp://*:5555)
	cabal run exe:zio-router -- $(if $(ENDPOINT),'$(ENDPOINT)')

dealer: ## Run a zio-dealer (ID=w1 ENDPOINT=tcp://localhost:5555)
	cabal run exe:zio-dealer -- '$(ID)' $(if $(ENDPOINT),'$(ENDPOINT)')

play: ## Run any playground program (PROG=zmq-prompt ARGS="tcp://*:5556 fred")
	@test -n "$(PROG)" || { echo "Choose one with PROG=<name>, and ARGS=\"…\" if it takes any:"; \
	  sed -n 's/^executable */  /p' $(CABAL_FILE); exit 1; }
	cabal run exe:$(PROG) -- $(ARGS)

# ------------------------------------------------------------- release -------

tag-check: ## Check that what would be tagged is these files, and is on GitHub
	@git diff --quiet $(REV) || \
	  { echo "These files are not the same as $(REV); commit, or move $(REV), first."; exit 1; }
	@test "$$(git ls-remote $(GITHUB_REMOTE) refs/heads/master | cut -f1)" = "$$(git rev-parse $(REV))" || \
	  { echo "$(REV) is not what master is on $(GITHUB_REMOTE); push or fetch first."; exit 1; }

tag: tag-check ## Tag master as v<version>
	@git rev-parse -q --verify refs/tags/$(TAG) >/dev/null && \
	  { echo "Tag $(TAG) already exists; bump the version in $(CABAL_FILE)."; exit 1; } || true
	git tag -a $(TAG) -m "Release $(VERSION)" $(REV)
	@echo "Tagged $(TAG) on $$(git rev-parse --short $(REV))"

tag-push: ## Push the tag to GitHub
	git push $(GITHUB_REMOTE) $(TAG)

release: tag-check build test ## Build, test, tag and push the tag (asks first)
	@printf "Release $(VERSION): tag $$(git rev-parse --short $(REV)) as $(TAG) and push? [y/N] "; \
	  read ans; [ "$$ans" = "y" ] || { echo "Aborted."; exit 1; }
	$(MAKE) tag
	$(MAKE) tag-push

# ------------------------------------------------------------- Hackage -------

sdist: ## cabal check, then the Hackage source tarball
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

# Hackage's builders may lack the ZeroMQ library, so the docs can be built here
# and uploaded.
docs-candidate: ## Build Haddock docs and upload them to the candidate
	cabal haddock lib:$(PKG_NAME) --haddock-for-hackage
	cabal upload -d dist-newstyle/$(PKG_NAME)-$(VERSION)-docs.tar.gz

docs-publish: ## Build Haddock docs and upload them to the published release
	cabal haddock lib:$(PKG_NAME) --haddock-for-hackage
	cabal upload -d --publish dist-newstyle/$(PKG_NAME)-$(VERSION)-docs.tar.gz

# ---------------------------------------------------------------- clean ------

clean: ## Remove build products
	cabal clean
