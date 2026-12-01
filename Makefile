DIST_DIR ?= $(CURDIR)/dist
TOOLCHAIN ?= $(DIST_DIR)/toolchain
NATIVE ?= $(DIST_DIR)/native
PROFILE ?= release
ONLY ?=
BASE ?=
INTO ?=
IMAGE ?= fluxer:dev
SOURCE ?=
DIST ?=
BUILD_CC ?= gcc-12
BUILD_CXX ?= g++-12

.PHONY: toolchain native-deps dist image clean-build

toolchain:
	tools/dist/toolchain.sh '$(TOOLCHAIN)'

native-deps:
	@if [ "$$(id -u)" = 0 ]; then echo "run make native-deps as a normal user, install-native-deps.sh registers its prefix system-wide when run as root" >&2; exit 1; fi
	CC='$(BUILD_CC)' CXX='$(BUILD_CXX)' FLUXER_NATIVE_BUNDLE=1 fluxer_media_proxy/tools/install-native-deps.sh '$(NATIVE)'

dist:
	CC='$(BUILD_CC)' CXX='$(BUILD_CXX)' FLUXER_TOOLCHAIN='$(TOOLCHAIN)' FLUXER_NATIVE_PREFIX='$(NATIVE)' PROFILE='$(PROFILE)' \
		tools/dist/build.sh $(if $(ONLY),--only '$(ONLY)') $(if $(INTO),--into '$(INTO)') '$(DIST_DIR)'

image:
ifneq ($(BASE),)
	@docker image inspect '$(BASE)' >/dev/null 2>&1 || docker pull '$(BASE)'
	@rev="$$(docker image inspect '$(BASE)' --format '{{index .Config.Labels "org.opencontainers.image.revision"}}')"; \
	ver="$$(docker image inspect '$(BASE)' --format '{{index .Config.Labels "org.opencontainers.image.version"}}')"; \
	if [ -z "$$rev" ] || ! git merge-base --is-ancestor "$$rev" HEAD 2>/dev/null \
		|| [ "$$(git rev-list --count "$$rev..HEAD")" != "$$(git rev-list --count "$$rev..HEAD" --not --remotes='*/main')" ]; then \
		echo "Check out fluxer-release@$$ver before you build on $(BASE)." >&2; exit 1; \
	fi
	docker build -f packaging/monolith/Dockerfile -t '$(IMAGE)' --target patched --build-arg PROFILE='$(PROFILE)' \
		--build-arg BASE='$(BASE)' --build-arg ONLY='$(or $(ONLY),server)' \
		$(if $(CARGO_BUILD_JOBS),--build-arg CARGO_BUILD_JOBS='$(CARGO_BUILD_JOBS)') \
		.
else
	docker build -f packaging/monolith/Dockerfile -t '$(IMAGE)' --build-arg PROFILE='$(PROFILE)' \
		$(if $(SOURCE),--build-arg SOURCE='$(SOURCE)') \
		$(if $(filter fromdist,$(SOURCE)),--build-context dist='$(DIST_DIR)') \
		$(if $(DIST),--build-arg DIST='$(DIST)') \
		$(if $(BUILD_VERSION),--build-arg BUILD_VERSION='$(BUILD_VERSION)') \
		$(if $(CARGO_BUILD_JOBS),--build-arg CARGO_BUILD_JOBS='$(CARGO_BUILD_JOBS)') \
		.
endif

clean-build:
	find '$(CURDIR)' \( -path '$(CURDIR)/.git' -o -path '$(DIST_DIR)' -o -path '$(TOOLCHAIN)' -o -path '$(NATIVE)' \) -prune \
		-o \( -name target -o -name node_modules \) -type d -prune -exec rm -rf {} +
	rm -rf fluxer_gateway/build fluxer_gateway/bouncer/build fluxer_gateway/bouncer_proto/build fluxer_gateway/priv fluxer_app/dist fluxer_api/dist
	if [ -n "$${PNPM_STORE_DIR:-}" ]; then rm -rf "$$PNPM_STORE_DIR"; fi
