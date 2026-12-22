# SPDX-License-Identifier: AGPL-3.0-or-later

ARG BUILD_VERSION=""
ARG PUBLIC_ASSET_BASE_URL=""
ARG BUNDLE_LOCAL_ASSETS="true"
ARG APP_ASSETS_REF=app-assets
ARG APP_ASSETS_PLATFORM=$BUILDPLATFORM

FROM node:26.15.1-trixie-slim@sha256:733cc443cf6497f7bbaa3e522c0367f36a806b53713eae68cbc28bfbc5e8849b AS app-build

ARG BUILD_VERSION
ARG PUBLIC_ASSET_BASE_URL

WORKDIR /usr/src/app

RUN npm install -g pnpm@11.27.0

RUN apt-get update && apt-get install -y --no-install-recommends \
	curl ca-certificates build-essential clang \
	&& rm -rf /var/lib/apt/lists/*

ARG RUST_VERSION=1.100.1
ENV RUSTUP_HOME=/usr/local/rustup \
	CARGO_HOME=/usr/local/cargo \
	PATH=/usr/local/cargo/bin:$PATH
RUN set -eux; \
	curl --retry 3 --retry-all-errors --proto '=https' --tlsv1.2 -fsSL https://sh.rustup.rs \
		| sh -s -- -y --no-modify-path --profile minimal --default-toolchain "${RUST_VERSION}" \
			--target wasm32-unknown-unknown; \
	rustc --version; cargo --version


COPY package.json pnpm-lock.yaml pnpm-workspace.yaml ./
COPY patches/ ./patches/
COPY fluxer_app/package.json ./fluxer_app/
COPY fluxer_common/js/fluxer-constants/package.json ./fluxer_common/js/fluxer-constants/
COPY fluxer_common/js/fluxer-date-utils/package.json ./fluxer_common/js/fluxer-date-utils/
COPY fluxer_common/js/fluxer-desktop-ipc/package.json ./fluxer_common/js/fluxer-desktop-ipc/
COPY fluxer_common/js/fluxer-geo-utils/package.json ./fluxer_common/js/fluxer-geo-utils/
COPY fluxer_common/js/fluxer-instance-bootstrap/package.json ./fluxer_common/js/fluxer-instance-bootstrap/
COPY fluxer_common/js/fluxer-limits/package.json ./fluxer_common/js/fluxer-limits/
COPY fluxer_common/js/fluxer-markdown-parser/package.json ./fluxer_common/js/fluxer-markdown-parser/
COPY fluxer_common/js/fluxer-number-utils/package.json ./fluxer_common/js/fluxer-number-utils/
COPY fluxer_common/js/fluxer-record-utils/package.json ./fluxer_common/js/fluxer-record-utils/
COPY fluxer_common/js/fluxer-schema/package.json ./fluxer_common/js/fluxer-schema/
COPY fluxer_common/js/fluxer-snowflake/package.json ./fluxer_common/js/fluxer-snowflake/
COPY fluxer_common/js/fluxer-voice-engine-v2/package.json ./fluxer_common/js/fluxer-voice-engine-v2/
COPY fluxer_app/pkgs/livekit-client/package.json ./fluxer_app/pkgs/livekit-client/

RUN pnpm install --frozen-lockfile --filter fluxer_app...

COPY tsconfigs ./tsconfigs
COPY fluxer_common/js/fluxer-constants/ ./fluxer_common/js/fluxer-constants/
COPY fluxer_common/js/fluxer-date-utils/ ./fluxer_common/js/fluxer-date-utils/
COPY fluxer_common/js/fluxer-desktop-ipc/ ./fluxer_common/js/fluxer-desktop-ipc/
COPY fluxer_common/js/fluxer-geo-utils/ ./fluxer_common/js/fluxer-geo-utils/
COPY fluxer_common/js/fluxer-instance-bootstrap/ ./fluxer_common/js/fluxer-instance-bootstrap/
COPY fluxer_common/js/fluxer-limits/ ./fluxer_common/js/fluxer-limits/
COPY fluxer_common/js/fluxer-markdown-parser/package.json fluxer_common/js/fluxer-markdown-parser/tsconfig.json ./fluxer_common/js/fluxer-markdown-parser/
COPY fluxer_common/js/fluxer-markdown-parser/ts/ ./fluxer_common/js/fluxer-markdown-parser/ts/
COPY fluxer_common/js/fluxer-number-utils/ ./fluxer_common/js/fluxer-number-utils/
COPY fluxer_common/js/fluxer-record-utils/ ./fluxer_common/js/fluxer-record-utils/
COPY fluxer_common/js/fluxer-schema/ ./fluxer_common/js/fluxer-schema/
COPY fluxer_common/js/fluxer-snowflake/ ./fluxer_common/js/fluxer-snowflake/
COPY fluxer_common/js/fluxer-voice-engine-v2/ ./fluxer_common/js/fluxer-voice-engine-v2/
COPY fluxer_common/js/fluxer-fonts/css/ ./fluxer_common/js/fluxer-fonts/css/
COPY fluxer_common/js/fluxer-fonts/files/ ./fluxer_common/js/fluxer-fonts/files/
COPY fluxer_common/js/fluxer-fonts/NOTICE.md fluxer_common/js/fluxer-fonts/LICENSE-IBM-PLEX.txt fluxer_common/js/fluxer-fonts/LICENSE-NOTO-SANS-BENGALI.txt ./fluxer_common/js/fluxer-fonts/
COPY fluxer_common/js/fluxer-markdown-parser/rust/Cargo.toml ./fluxer_common/js/fluxer-markdown-parser/rust/
COPY fluxer_common/js/fluxer-markdown-parser/rust/.cargo/ ./fluxer_common/js/fluxer-markdown-parser/rust/.cargo/
COPY fluxer_common/js/fluxer-markdown-parser/rust/benches/parser.rs ./fluxer_common/js/fluxer-markdown-parser/rust/benches/
COPY fluxer_common/js/fluxer-markdown-parser/rust/src/ ./fluxer_common/js/fluxer-markdown-parser/rust/src/
COPY tools/ci/ ./tools/ci/
COPY fluxer_app/index.html fluxer_app/lingui.config.js fluxer_app/package.json fluxer_app/postcss.config.js fluxer_app/rspack.config.mjs fluxer_app/tsconfig.base.json fluxer_app/tsconfig.json ./fluxer_app/
COPY fluxer_app/inline_scripts/ ./fluxer_app/inline_scripts/
COPY fluxer_app/pkgs/livekit-client/ ./fluxer_app/pkgs/livekit-client/
COPY fluxer_app/rust/ ./fluxer_app/rust/
COPY Cargo.lock ./
RUN printf '%s\n' \
	'[workspace]' \
	'members = [' \
	'    "fluxer_app/rust/libfluxcore",' \
	'    "fluxer_app/rust/libfluxwebp",' \
	'    "fluxer_common/js/fluxer-markdown-parser/rust",' \
	']' \
	'exclude = [' \
	'    "tools/ci",' \
	']' \
	'resolver = "2"' \
	'' \
	'[profile.wasm-release]' \
	'inherits = "release"' \
	'codegen-units = 1' \
	'lto = true' \
	'opt-level = "z"' \
	'panic = "abort"' \
	'strip = true' \
	> Cargo.toml \
	&& cargo update --workspace
COPY fluxer_app/scripts/ ./fluxer_app/scripts/
COPY fluxer_app/src/ ./fluxer_app/src/

ENV BUILD_VERSION=${BUILD_VERSION} \
	PUBLIC_ASSET_BASE_URL=${PUBLIC_ASSET_BASE_URL}

RUN --mount=type=cache,target=/usr/local/cargo/registry \
	--mount=type=cache,target=/usr/local/cargo/git \
	cd fluxer_app && pnpm build

FROM alpine:3.25 AS app-dist
COPY --from=app-build /usr/src/app/fluxer_app/dist /dist

FROM alpine:3.25 AS app-assets
ARG BUNDLE_LOCAL_ASSETS=true
ARG PUBLIC_ASSET_BASE_URL=""
COPY fluxer_app_proxy/scripts/precompress_assets.sh /usr/local/bin/precompress_assets.sh
RUN apk add --no-cache brotli
RUN --mount=type=bind,from=app-dist,source=/dist,target=/dist \
	cp -a /dist /assets \
	&& if [ "${BUNDLE_LOCAL_ASSETS}" != "true" ]; then \
		case "${PUBLIC_ASSET_BASE_URL}" in \
		http://* | https://*) ;; \
		*) \
			echo "BUNDLE_LOCAL_ASSETS=false requires an absolute PUBLIC_ASSET_BASE_URL." >&2; \
			echo "Without one, index.html links same-origin /assets/* that this image would no longer contain." >&2; \
			exit 1 \
			;; \
		esac; \
		find /assets/assets -type f ! -name 'fonts-*.txt' -delete; \
	fi \
	&& find /assets/assets -type f -name '*.map' -delete \
	&& /usr/local/bin/precompress_assets.sh /assets

FROM --platform=${APP_ASSETS_PLATFORM} ${APP_ASSETS_REF} AS app-static

FROM rust:1.100.1-trixie@sha256:df62ac7989cb1de3fe91497ed50fdb5148534baafcb75bdabef0a5f7b965f7a2 AS rust-builder


WORKDIR /usr/src/app

COPY Cargo.lock ./
COPY fluxer_common/rs/fluxer-common/ fluxer_common/rs/fluxer-common/
COPY fluxer_app_proxy/ fluxer_app_proxy/

RUN printf '%s\n' \
	'[workspace]' \
	'members = [' \
	'    "fluxer_app_proxy",' \
	'    "fluxer_common/rs/fluxer-common",' \
	']' \
	'resolver = "2"' \
	'' \
	'[workspace.package]' \
	'edition = "2024"' \
	'license = "AGPL-3.0-or-later"' \
	'' \
	'[profile.release]' \
	'lto = "fat"' \
	'codegen-units = 1' \
	'strip = "symbols"' \
	> Cargo.toml

RUN cargo build --release -p fluxer_app_proxy \
	&& cp target/release/fluxer_app_proxy /usr/local/bin/fluxer-app-proxy

FROM debian:trixie-slim

ARG BUILD_VERSION=""
ARG PUBLIC_ASSET_BASE_URL=""
ARG FLUXER_SELF_HOSTED="false"
ARG SOURCE_SHA=""
ARG SOURCE_DATE=""

LABEL org.opencontainers.image.title="fluxer-app-proxy"
LABEL org.opencontainers.image.description="Fluxer web app and edge proxy"
LABEL org.opencontainers.image.licenses="AGPL-3.0-or-later"
LABEL org.opencontainers.image.vendor="Fluxer"
LABEL org.opencontainers.image.url="https://fluxer.com"
LABEL org.opencontainers.image.documentation="https://docs.fluxer.com"
LABEL org.opencontainers.image.source="https://github.com/fluxerapp/fluxer"
LABEL org.opencontainers.image.version="${BUILD_VERSION}"
LABEL org.opencontainers.image.revision="${SOURCE_SHA}"
LABEL org.opencontainers.image.created="${SOURCE_DATE}"
LABEL app.fluxer.build-version="${BUILD_VERSION}"

WORKDIR /srv/app

RUN apt-get update && apt-get install -y --no-install-recommends \
	ca-certificates curl libjemalloc2 \
	&& rm -rf /var/lib/apt/lists/*

COPY --from=rust-builder /usr/local/bin/fluxer-app-proxy /usr/local/bin/fluxer-app-proxy
COPY --from=app-static /assets ./static/

ENV BUILD_VERSION="${BUILD_VERSION}"
ENV FLUXER_SELF_HOSTED="${FLUXER_SELF_HOSTED}"
ENV FLUXER_STATIC_CDN_ENDPOINT="${PUBLIC_ASSET_BASE_URL}"
ENV FLUXER_APP_PROXY_HOST="0.0.0.0"
ENV FLUXER_APP_PROXY_PORT="8080"
ENV LD_PRELOAD=libjemalloc.so.2
ENV MALLOC_CONF="background_thread:true,metadata_thp:auto,dirty_decay_ms:5000,muzzy_decay_ms:5000"

USER 65532:65532

EXPOSE 8080

HEALTHCHECK --interval=30s --timeout=5s --start-period=5s --retries=3 \
	CMD curl -f http://127.0.0.1:${FLUXER_APP_PROXY_PORT:-8080}/_ready || exit 1

CMD ["/usr/local/bin/fluxer-app-proxy"]
