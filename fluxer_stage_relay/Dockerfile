# SPDX-License-Identifier: AGPL-3.0-or-later

FROM golang:1.27-trixie AS builder

WORKDIR /usr/src/app

COPY fluxer_stage_relay/go.mod fluxer_stage_relay/go.sum ./
RUN go mod download

COPY fluxer_stage_relay/ ./
RUN CGO_ENABLED=0 go build -trimpath -ldflags="-s -w" -o /out/fluxer-stage-relay .

FROM debian:trixie-slim

ARG BUILD_VERSION=dev
LABEL app.fluxer.build-version="${BUILD_VERSION}"

COPY --from=builder /etc/ssl/certs/ca-certificates.crt /etc/ssl/certs/ca-certificates.crt

COPY --from=builder /out/fluxer-stage-relay /usr/local/bin/fluxer-stage-relay

ENV BUILD_VERSION="${BUILD_VERSION}"

USER 65532:65532

EXPOSE 8080 9090

CMD ["/usr/local/bin/fluxer-stage-relay"]
