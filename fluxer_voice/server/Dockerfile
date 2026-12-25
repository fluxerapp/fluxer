# SPDX-License-Identifier: AGPL-3.0-or-later

FROM rust:1.100.1-trixie@sha256:df62ac7989cb1de3fe91497ed50fdb5148534baafcb75bdabef0a5f7b965f7a2 AS builder

SHELL ["/bin/bash", "-o", "pipefail", "-c"]

RUN apt-get update \
    && apt-get install -y --no-install-recommends clang cmake libclang-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /usr/src/app

COPY . .

ARG BUILD_VERSION=""
ARG SOURCE_SHA=""

RUN OPENSSL_LIB_DIR="/usr/lib/$(gcc -print-multiarch)" \
    BUILD_VERSION="${BUILD_VERSION}" \
    SOURCE_SHA="${SOURCE_SHA}" \
    FLUXER_VOICE_DAVE_STATIC=1 \
    OPENSSL_STATIC=1 \
    cargo build --release --locked -p fluxer-voice-server

RUN ldd target/release/fluxer-voice > /tmp/fluxer-voice.ldd \
    && cat /tmp/fluxer-voice.ldd \
    && ! grep -E 'libssl|libcrypto|libstdc\+\+' /tmp/fluxer-voice.ldd

RUN strings target/release/fluxer-voice > /tmp/fluxer-voice.strings \
    && ! grep -qi 'x264 - core' /tmp/fluxer-voice.strings

RUN python3 -I fluxer_voice/server/scripts/third_party_notices.py \
    --out /usr/src/THIRD-PARTY-NOTICES \
    --openssl-license /usr/share/doc/libssl-dev/copyright \
    --openssl-license /usr/share/common-licenses/Apache-2.0 \
    --libstdcxx-license /usr/share/doc/libstdc++6/copyright

FROM debian:trixie-slim

ARG BUILD_VERSION=""
ARG SOURCE_SHA=""
ARG SOURCE_DATE=""

LABEL org.opencontainers.image.title="fluxer-voice"
LABEL org.opencontainers.image.description="Fluxer voice node: call signalling and media forwarding"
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

COPY --from=builder /usr/src/app/target/release/fluxer-voice /usr/local/bin/fluxer-voice

COPY --from=builder /usr/src/THIRD-PARTY-NOTICES /usr/share/doc/fluxer-voice/THIRD-PARTY-NOTICES

ENV BUILD_VERSION="${BUILD_VERSION}"

USER 65532:65532

EXPOSE 7890/tcp 7900/udp

CMD ["/usr/local/bin/fluxer-voice", "serve"]
