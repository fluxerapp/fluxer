# SPDX-License-Identifier: AGPL-3.0-or-later

FROM rust:1.100.1-trixie@sha256:df62ac7989cb1de3fe91497ed50fdb5148534baafcb75bdabef0a5f7b965f7a2 AS builder

ARG TARGETARCH

WORKDIR /usr/src/app

RUN apt-get update \
	&& apt-get install -y --no-install-recommends ca-certificates nodejs npm pkg-config \
	&& npm install -g pnpm@11.27.0 \
	&& rm -rf /var/lib/apt/lists/*

RUN npm install --no-audit --no-fund @tailwindcss/cli@4.2.1 tailwindcss@4.2.1
RUN TAILWIND_OXIDE_VERSION="4.2.1" \
	&& case "${TARGETARCH}" in \
		amd64) OXIDE_PKG="@tailwindcss/oxide-linux-x64-gnu" ;; \
		arm64) OXIDE_PKG="@tailwindcss/oxide-linux-arm64-gnu" ;; \
		*) echo "unsupported TARGETARCH: ${TARGETARCH}" >&2; exit 1 ;; \
	esac \
	&& npm install --no-audit --no-fund "${OXIDE_PKG}@${TAILWIND_OXIDE_VERSION}" \
	&& ls -la node_modules/.bin/tailwindcss

COPY Cargo.lock Cargo.lock
COPY fluxer_admin fluxer_admin
COPY fluxer_common/rs/fluxer-common fluxer_common/rs/fluxer-common
COPY fluxer_common/js/fluxer-markdown-parser/rust fluxer_common/js/fluxer-markdown-parser/rust
COPY fluxer_common/js/fluxer-fonts/manifest.json fluxer_common/js/fluxer-fonts/manifest.json
COPY fluxer_common/js/fluxer-fonts/NOTICE.md fluxer_common/js/fluxer-fonts/NOTICE.md
COPY fluxer_common/js/fluxer-fonts/LICENSE-IBM-PLEX.txt fluxer_common/js/fluxer-fonts/LICENSE-IBM-PLEX.txt
COPY fluxer_common/js/fluxer-fonts/files/FluxerSans fluxer_common/js/fluxer-fonts/files/FluxerSans
COPY fluxer_common/js/fluxer-fonts/files/FluxerMono fluxer_common/js/fluxer-fonts/files/FluxerMono
RUN printf '%s\n' \
	'[workspace]' \
	'members = ["fluxer_admin", "fluxer_common/rs/fluxer-common", "fluxer_common/js/fluxer-markdown-parser/rust"]' \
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

RUN cargo build --release -p fluxer_admin \
	&& cp target/release/fluxer_admin /usr/local/bin/fluxer-admin

RUN static="$(find target/release/build -type d -path '*fluxer_admin*/out/static')" \
	&& test "$(printf '%s\n' "$static" | wc -l)" -eq 1 \
	&& test -s "$static/app.css" \
	&& echo "Tailwind CSS compiled successfully" \
	&& test "$(ls "$static"/fonts/*.woff2 | wc -l)" -eq 16 \
	&& ls "$static"/fonts/fonts.*.css \
	&& echo "Latin-core fonts bundled successfully"

FROM debian:trixie-slim AS runtime

ARG BUILD_VERSION=""
ARG SOURCE_SHA=""
ARG SOURCE_DATE=""

LABEL org.opencontainers.image.title="fluxer-admin"
LABEL org.opencontainers.image.description="Fluxer admin console"
LABEL org.opencontainers.image.licenses="AGPL-3.0-or-later"
LABEL org.opencontainers.image.vendor="Fluxer"
LABEL org.opencontainers.image.url="https://fluxer.com"
LABEL org.opencontainers.image.documentation="https://docs.fluxer.com"
LABEL org.opencontainers.image.source="https://github.com/fluxerapp/fluxer"
LABEL org.opencontainers.image.version="${BUILD_VERSION}"
LABEL org.opencontainers.image.revision="${SOURCE_SHA}"
LABEL org.opencontainers.image.created="${SOURCE_DATE}"
LABEL app.fluxer.build-version="${BUILD_VERSION}"

WORKDIR /usr/local/bin

COPY --from=builder /etc/ssl/certs/ca-certificates.crt /etc/ssl/certs/ca-certificates.crt

COPY --from=builder /usr/local/bin/fluxer-admin /usr/local/bin/fluxer-admin

ENV BUILD_VERSION="${BUILD_VERSION}"
ENV FLUXER_ADMIN_HOST="0.0.0.0"
ENV FLUXER_ADMIN_PORT="8080"

USER 65532:65532

EXPOSE 8080

CMD ["/usr/local/bin/fluxer-admin"]
