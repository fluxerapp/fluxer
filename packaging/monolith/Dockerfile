# syntax=docker/dockerfile:1.7
# SPDX-License-Identifier: AGPL-3.0-or-later

ARG SOURCE=export
ARG BASE=scratch

FROM ubuntu:22.04@sha256:9abcaffc92a5279fff3a6a41635c0800ea33e528425fb389658806476e7defde AS toolchain

ENV DEBIAN_FRONTEND=noninteractive \
    CC=gcc-12 \
    CXX=g++-12

COPY tools/dist/toolchain.sh /usr/local/src/fluxer-dist/toolchain.sh
RUN /usr/local/src/fluxer-dist/toolchain.sh /opt/toolchain \
    && rm -rf /var/lib/apt/lists/*

FROM toolchain AS native

RUN useradd --create-home --uid 1000 build \
    && install -d -o build -g build /opt/native

COPY fluxer_media_proxy/tools/install-native-deps.sh /usr/local/src/fluxer-dist/install-native-deps.sh

USER build
RUN FLUXER_NATIVE_BUNDLE=1 /usr/local/src/fluxer-dist/install-native-deps.sh /opt/native
USER root

FROM native AS build

ARG BUILD_VERSION
ARG PROFILE
ARG CARGO_BUILD_JOBS

ENV FLUXER_TOOLCHAIN=/opt/toolchain \
    FLUXER_NATIVE_PREFIX=/opt/native \
    PNPM_STORE_DIR=/root/.cache/pnpm-store

WORKDIR /src
COPY . .

RUN --mount=type=cache,target=/opt/toolchain/cargo/registry \
    --mount=type=cache,target=/opt/toolchain/cargo/git \
    --mount=type=cache,target=/src/target \
    --mount=type=cache,target=/root/.cache \
    --mount=type=cache,target=/root/go/pkg/mod \
    tools/dist/build.sh /out

FROM ${BASE} AS base

FROM toolchain AS parts

ARG ONLY=server
ARG PROFILE
ARG CARGO_BUILD_JOBS

ENV FLUXER_TOOLCHAIN=/opt/toolchain \
    PNPM_STORE_DIR=/root/.cache/pnpm-store

COPY --from=base /opt/fluxer/current /dist
WORKDIR /src
COPY . .

RUN --mount=type=cache,target=/opt/toolchain/cargo/registry \
    --mount=type=cache,target=/opt/toolchain/cargo/git \
    --mount=type=cache,target=/src/target \
    --mount=type=cache,target=/root/.cache \
    --mount=type=cache,target=/root/go/pkg/mod \
    tools/dist/build.sh --only "$ONLY" --into /dist --no-pack /out

FROM base AS patched

ARG ONLY=server

COPY --from=parts /dist /opt/fluxer/current
LABEL app.fluxer.rebuilt="${ONLY}"

FROM scratch AS export
COPY --from=build /out/*.tar.zst /out/SHA256SUMS /

FROM scratch AS fromdist
ARG TARGETARCH
ARG DIST=fluxer-*-linux-${TARGETARCH}.tar.zst
COPY --from=dist ${DIST} /

FROM ${SOURCE} AS release

FROM debian:trixie-slim@sha256:a72b4433de1cf7d6bae0c4cee74d0547f58601a643b3375f070c51600d63b6b2 AS unpack
RUN --mount=type=cache,target=/var/cache/apt,sharing=locked \
    --mount=type=cache,target=/var/lib/apt,sharing=locked \
    rm -f /etc/apt/apt.conf.d/docker-clean \
    && apt-get update \
    && apt-get install -y --no-install-recommends zstd
RUN --mount=type=bind,from=release,target=/dist \
    set -eu; \
    set -- /dist/fluxer-*-linux-*.tar.zst; \
    [ "$#" -eq 1 ] && [ -f "$1" ] || { echo "expected exactly one fluxer-*-linux-*.tar.zst, found: $*" >&2; exit 1; }; \
    mkdir -p /stage; \
    tar --zstd -xf "$1" -C /stage --no-same-owner; \
    if [ -e /stage/bin ]; then mv /stage /release; else mv /stage/* /release; fi; \
    test -x /release/bin/fluxerd; \
    rm -f /release/bin/weed /release/bin/valkey-server /release/bin/valkey-cli

FROM debian:trixie-slim@sha256:a72b4433de1cf7d6bae0c4cee74d0547f58601a643b3375f070c51600d63b6b2 AS runtime

ARG BUILD_VERSION=""
ARG SOURCE_SHA=""
ARG SOURCE_DATE=""

LABEL org.opencontainers.image.title="fluxer"
LABEL org.opencontainers.image.description="Fluxer in one container, supervised by fluxerd"
LABEL org.opencontainers.image.licenses="AGPL-3.0-or-later"
LABEL org.opencontainers.image.vendor="Fluxer"
LABEL org.opencontainers.image.url="https://fluxer.com"
LABEL org.opencontainers.image.documentation="https://docs.fluxer.com"
LABEL org.opencontainers.image.source="https://github.com/fluxerapp/fluxer"
LABEL org.opencontainers.image.version="${BUILD_VERSION}"
LABEL org.opencontainers.image.revision="${SOURCE_SHA}"
LABEL org.opencontainers.image.created="${SOURCE_DATE}"
LABEL app.fluxer.build-version="${BUILD_VERSION}"

RUN --mount=type=cache,target=/var/cache/apt,sharing=locked \
    --mount=type=cache,target=/var/lib/apt,sharing=locked \
    --mount=type=bind,from=unpack,source=/release/share/runtime-packages,target=/run/runtime-packages \
    rm -f /etc/apt/apt.conf.d/docker-clean \
    && apt-get update \
    && apt-get install -y --no-install-recommends postgresql-common \
    && sed -ri 's/^#?[[:space:]]*create_main_cluster[[:space:]]*=.*/create_main_cluster = false/' \
        /etc/postgresql-common/createcluster.conf \
    && grep -q '^create_main_cluster = false$' /etc/postgresql-common/createcluster.conf \
    && apt-get install -y --no-install-recommends tini libnss-wrapper postgresql-17 $(cat /run/runtime-packages) \
    && test ! -e /etc/postgresql/17/main

COPY --from=unpack /release /opt/fluxer/current

RUN groupadd --gid 65532 fluxer \
    && useradd --uid 65532 --gid 65532 --home-dir /var/lib/fluxer --no-create-home --shell /usr/sbin/nologin fluxer \
    && install -d -o 65532 -g 65532 -m 1777 /var/lib/fluxer /run/fluxer \
    && for f in /opt/fluxer/current/bin/* /opt/fluxer/current/gateway/erts-*/bin/beam.smp; do \
        out="$(ldd "$f" 2>&1)" || continue; \
        if printf '%s\n' "$out" | grep 'not found'; then echo "$f has unresolved libraries" >&2; exit 1; fi; \
    done

ENV FLUXER_DATA_DIR=/var/lib/fluxer
ENV FLUXER_CONTAINER=1
ENV PATH=/opt/fluxer/current/bin:$PATH
ENV BUILD_VERSION="${BUILD_VERSION}"

USER 65532:65532
WORKDIR /var/lib/fluxer
VOLUME /var/lib/fluxer

EXPOSE 80 443 443/udp 8080 7881 7882/udp

HEALTHCHECK --interval=30s --timeout=10s --start-period=300s --retries=3 \
    CMD ["/opt/fluxer/current/bin/fluxerd", "health"]

STOPSIGNAL SIGTERM

ENTRYPOINT ["/usr/bin/tini", "--", "/opt/fluxer/current/bin/fluxerd"]
CMD ["run"]
