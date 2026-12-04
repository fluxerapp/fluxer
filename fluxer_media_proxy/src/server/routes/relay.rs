// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    config::StoreSide,
    http_client, http_headers,
    server::{
        relay::body::{
            RelayBodyProgress, RelayBodyStream, RelayBodyStreamRequest, RetainedRelayBody,
            relay_body_chunks, relay_etag, retain_relay_body, validate_completed_relay_body,
        },
        response::error::text,
        state::AppState,
    },
    spool::{SpoolError, spool_to_temp},
    storage::{RelayBody, RelayPutOptions, StorageError, Store},
    upload_relay::{BufferReservation, RelayError, target, token},
};
use axum::{
    body::Body,
    extract::{Path, Query, State},
    http::{HeaderMap, HeaderValue, Request, StatusCode, header},
    response::Response,
};
use std::{
    collections::HashMap,
    sync::{Arc, OnceLock},
    time::{Duration, Instant},
};
use tracing::warn;

const RELAY_STREAM_MIN_CLIENT_BYTES_PER_SEC: u64 = 16 * 1024;

struct StreamedRelayBody {
    failure: Arc<OnceLock<RelayError>>,
    progress: RelayBodyProgress,
}

pub(in crate::server) async fn relay_options() -> Response {
    let mut response = Response::new(Body::empty());
    *response.status_mut() = StatusCode::NO_CONTENT;
    http_headers::add_security_headers(response.headers_mut());
    relay_cors(response.headers_mut());
    response.headers_mut().insert(
        header::ACCESS_CONTROL_MAX_AGE,
        HeaderValue::from_static("600"),
    );
    response
}

pub(in crate::server) async fn relay_put(
    State(app): State<Arc<AppState>>,
    Path(key): Path<String>,
    Query(params): Query<HashMap<String, String>>,
    headers: HeaderMap,
    request: Request<Body>,
) -> Response {
    if !app.cfg.mode.serves_upload_relay() {
        return text(StatusCode::NOT_FOUND, "Not Found");
    }
    let key = fluxer_common::external_media_path::percent_decode_string(&key, false);
    let token_raw = match token::token_from_query(params.get("t").map(String::as_str)) {
        Ok(token_raw) => token_raw,
        Err(err) => return relay_error(err),
    };
    let token = match token::decode_token(
        token_raw,
        app.cfg.upload_relay.secret.expose(),
        token::now_unix(),
    ) {
        Ok(token) => token,
        Err(err) => return relay_error(token::map_token_error(err)),
    };
    let part_number = match target::query_part_number(params.get("partNumber").map(String::as_str))
    {
        Ok(part_number) => part_number,
        Err(err) => return relay_error(err),
    };
    let content_length = http_headers::parse_content_length(&headers);
    let Some(side) = app.cfg.storage.relay_side(token.s.as_deref(), &token.b) else {
        return relay_error(RelayError::WrongBucket);
    };
    let accepted_buckets = accepted_uploads_buckets(&app);
    if let Err(err) = target::validate_relay_request(
        &token,
        target::RelayRequest {
            uploads_buckets: &accepted_buckets,
            request_key: &key,
            request_method: request.method(),
            query_upload_id: params.get("uploadId").map(String::as_str),
            query_part_number: part_number,
            content_length,
            max_body_bytes: app.cfg.upload_relay.max_body_bytes,
        },
    ) {
        return relay_error(err);
    }
    let timeout_ms = relay_upstream_timeout_ms(&app, content_length);
    let received_at = Instant::now();
    let mut retained: Option<RetainedRelayBody> = None;
    let (body, body_length, streamed, _buffered_budget, _spooled_budget) = match content_length {
        Some(declared) => {
            let Some(deadline) =
                tokio::time::Instant::now().checked_add(Duration::from_millis(timeout_ms))
            else {
                return relay_error(RelayError::InternalError);
            };
            let failure = Arc::new(OnceLock::new());
            let stream = RelayBodyStream::new(RelayBodyStreamRequest {
                body: request.into_body(),
                declared_length: declared,
                deadline,
                failure: Arc::clone(&failure),
            });
            let progress = stream.progress();
            match buffer_reservation(&app, declared) {
                Some(reservation) => {
                    let relay_metrics = app.metrics.relay();
                    let (forwarded, body) =
                        retain_relay_body(relay_body_chunks(stream), declared, move || {
                            relay_metrics.observe_body_received(received_at);
                        });
                    retained = Some(body);
                    (
                        RelayBody::Streamed(forwarded),
                        declared,
                        Some(StreamedRelayBody { failure, progress }),
                        Some(reservation),
                        None,
                    )
                }
                None => (
                    RelayBody::Streamed(relay_body_chunks(stream)),
                    declared,
                    Some(StreamedRelayBody { failure, progress }),
                    None,
                    None,
                ),
            }
        }
        None => {
            let body_length_limit = token.mb.min(app.cfg.upload_relay.max_body_bytes);
            let Some(deadline) = tokio::time::Instant::now().checked_add(Duration::from_millis(
                relay_upstream_timeout_ms(&app, Some(body_length_limit)),
            )) else {
                return relay_error(RelayError::InternalError);
            };
            let spool = spool_to_temp(
                request.into_body(),
                content_length,
                body_length_limit,
                &app.cfg.upload_relay.spool_dir,
                app.cfg.upload_relay.spool_chunk_bytes,
                app.cfg.upload_relay.spool_max_total_bytes,
            );
            let Ok(spooled) = tokio::time::timeout_at(deadline, spool).await else {
                return relay_error(RelayError::ClientUploadFailed);
            };
            let spooled = match spooled {
                Ok(spooled) => spooled,
                Err(SpoolError::PayloadTooLarge) => {
                    return relay_error(RelayError::PayloadTooLarge);
                }
                Err(SpoolError::PayloadShortRead) | Err(SpoolError::Body(_)) => {
                    return relay_error(RelayError::ClientUploadFailed);
                }
                Err(SpoolError::BudgetExhausted) => {
                    app.metrics.relay().relay_upstream_failures_retryable.inc();
                    return relay_error(RelayError::UpstreamRetryable);
                }
                Err(SpoolError::Io(err)) => {
                    warn!(error = %err, spool_dir = %app.cfg.upload_relay.spool_dir.display(), "upload relay couldn't spool the request body");
                    return relay_error(RelayError::InternalError);
                }
            };
            let (file, spooled_length, spool_reservation) = spooled.into_parts();
            (
                RelayBody::Spooled(file),
                spooled_length,
                None,
                None,
                Some(spool_reservation),
            )
        }
    };
    let content_type = resolve_relay_content_type(
        token.ct.as_deref(),
        headers
            .get(header::CONTENT_TYPE)
            .and_then(|v| v.to_str().ok()),
    );
    let upload_id = params.get("uploadId").cloned();
    let relay_options = |body| RelayPutOptions {
        body,
        content_length: body_length,
        content_type: content_type.clone(),
        upload_id: upload_id.clone(),
        part_number,
        timeout_ms,
    };
    let (store, bucket) = relay_target(&app, side);
    let (body, mut replay) = with_replay(body).await;
    let mut outcome = timed_relay_put(&app, store, &bucket, &key, relay_options(body)).await;
    if matches!(&outcome, Err(err) if retries_upstream_put(err, retained.is_some())) {
        if replay.is_none()
            && let Some(body) = retained.take()
        {
            replay = body.finish().await.map(RelayBody::Buffered);
        }
        if let Some(body) = replay.take() {
            app.metrics.relay().relay_upstream_retries.inc();
            let (body, next_replay) = with_replay(body).await;
            replay = next_replay;
            outcome = timed_relay_put(&app, store, &bucket, &key, relay_options(body)).await;
        }
    }
    if matches!(outcome, Err(StorageError::NoSuchUpload))
        && replay.is_none()
        && let Some(body) = retained.take()
    {
        replay = body.finish().await.map(RelayBody::Buffered);
    }
    if matches!(outcome, Err(StorageError::NoSuchUpload))
        && let Some(other) = other_side(&app, side)
        && let Some(body) = replay
    {
        let (other_store, other_bucket) = relay_target(&app, other);
        outcome = other_store
            .relay_put_object(&other_bucket, &key, relay_options(body))
            .await;
    }
    if outcome.is_ok()
        && let Some(body) = retained.take()
        && body.finish().await.is_none()
    {
        return relay_error(
            streamed
                .as_ref()
                .and_then(|streamed| streamed.failure.get().copied())
                .unwrap_or(RelayError::ClientUploadFailed),
        );
    }
    if let Some(body) = retained.take() {
        body.abort();
    }
    match outcome {
        Ok(etag) => match relay_success_etag(etag, streamed.as_ref(), body_length) {
            Ok(etag) => {
                app.metrics.relay().relay_upstream_success.inc();
                relay_success_response(etag)
            }
            Err(err) => relay_error(err),
        },
        Err(err) => {
            if let Some(client_err) = streamed
                .as_ref()
                .and_then(|streamed| streamed.failure.get())
            {
                return relay_error(*client_err);
            }
            if matches!(err, StorageError::NoSuchUpload) {
                return relay_error(RelayError::UploadIdMismatch);
            }
            warn!(error = %err, "upload relay upstream S3 PUT failed");
            app.metrics.relay().relay_upstream_failures_hard.inc();
            relay_error(RelayError::UpstreamS3Error)
        }
    }
}

async fn timed_relay_put(
    app: &AppState,
    store: &Store,
    bucket: &str,
    key: &str,
    options: RelayPutOptions,
) -> Result<Option<String>, StorageError> {
    let started_at = Instant::now();
    let outcome = store.relay_put_object(bucket, key, options).await;
    app.metrics
        .relay()
        .observe_upstream_put(started_at, outcome.is_ok());
    outcome
}

fn retries_upstream_put(err: &StorageError, retained: bool) -> bool {
    match err {
        StorageError::NoSuchUpload => false,
        err if http_client::is_dropped_connection(err) => true,
        _ => retained,
    }
}

fn buffer_reservation(app: &AppState, declared_length: u64) -> Option<BufferReservation> {
    if declared_length > app.cfg.upload_relay.buffered_retry_max_bytes {
        return None;
    }
    BufferReservation::try_new(
        declared_length,
        app.cfg.upload_relay.buffered_retry_total_bytes,
    )
}

fn other_side(app: &AppState, side: StoreSide) -> Option<StoreSide> {
    app.cfg.storage.dual_store.as_ref()?;
    match side {
        StoreSide::Primary => Some(StoreSide::Fallback),
        StoreSide::Fallback => Some(StoreSide::Primary),
    }
}

fn accepted_uploads_buckets(app: &AppState) -> Vec<&str> {
    let storage = &app.cfg.storage;
    let mut buckets = vec![storage.bucket_uploads.as_str()];
    if let Some(dual) = storage.dual_store.as_ref() {
        buckets.push(dual.bucket_uploads.as_str());
    }
    buckets
}

fn relay_target(app: &AppState, side: StoreSide) -> (&Store, String) {
    match (
        side,
        app.store.side(side),
        app.cfg.storage.dual_store.as_ref(),
    ) {
        (StoreSide::Fallback, Some(store), Some(dual)) => (store, dual.bucket_uploads.clone()),
        _ => (&app.store, app.cfg.storage.bucket_uploads.clone()),
    }
}

async fn with_replay(body: RelayBody) -> (RelayBody, Option<RelayBody>) {
    match body {
        RelayBody::Buffered(bytes) => (
            RelayBody::Buffered(bytes.clone()),
            Some(RelayBody::Buffered(bytes)),
        ),
        RelayBody::Spooled(file) => {
            let replay = file.try_clone().await.ok().map(RelayBody::Spooled);
            (RelayBody::Spooled(file), replay)
        }
        RelayBody::Streamed(chunks) => (RelayBody::Streamed(chunks), None),
    }
}

fn relay_upstream_timeout_ms(app: &AppState, content_length: Option<u64>) -> u64 {
    let Some(declared) = content_length else {
        return app.cfg.upload_relay.s3_timeout_ms;
    };
    app.cfg.upload_relay.s3_timeout_ms.saturating_add(
        declared
            .div_ceil(RELAY_STREAM_MIN_CLIENT_BYTES_PER_SEC)
            .saturating_mul(1000),
    )
}

fn relay_success_etag(
    upstream_etag: Option<String>,
    streamed: Option<&StreamedRelayBody>,
    body_length: u64,
) -> Result<Option<HeaderValue>, RelayError> {
    if let Some(streamed) = streamed {
        validate_completed_relay_body(&streamed.failure, &streamed.progress, body_length)?;
    }
    // Only the store's own entity tag goes back to the client, because that is the value S3 wants
    // when the client completes a multipart upload. A tag invented here would be rejected there,
    // so a store that returns none leaves the response without an ETag.
    Ok(upstream_etag.as_deref().map(relay_etag))
}

fn relay_success_response(etag: Option<HeaderValue>) -> Response {
    let mut response = Response::new(Body::empty());
    *response.status_mut() = StatusCode::OK;
    http_headers::add_security_headers(response.headers_mut());
    relay_cors(response.headers_mut());
    if let Some(etag) = etag {
        response.headers_mut().insert(header::ETAG, etag);
    }
    response
}

fn resolve_relay_content_type(
    token_content_type: Option<&str>,
    header_content_type: Option<&str>,
) -> Option<String> {
    token_content_type
        .or(header_content_type)
        .filter(|value| target::valid_content_type(value))
        .map(ToOwned::to_owned)
}

pub(in crate::server) fn relay_error(err: RelayError) -> Response {
    let status = match err {
        RelayError::MissingToken | RelayError::InvalidToken | RelayError::RelayTokenExpired => {
            StatusCode::UNAUTHORIZED
        }
        RelayError::WrongBucket
        | RelayError::KeyMismatch
        | RelayError::MethodMismatch
        | RelayError::PartNumberMismatch
        | RelayError::UploadIdMismatch => StatusCode::FORBIDDEN,
        RelayError::PayloadTooLarge => StatusCode::PAYLOAD_TOO_LARGE,
        RelayError::UpstreamRetryable => StatusCode::SERVICE_UNAVAILABLE,
        RelayError::UpstreamS3Error => StatusCode::BAD_GATEWAY,
        RelayError::InternalError => StatusCode::INTERNAL_SERVER_ERROR,
        _ => StatusCode::BAD_REQUEST,
    };
    let mut response = text(status, status.canonical_reason().unwrap_or("Bad Request"));
    relay_cors(response.headers_mut());
    response
}

pub(in crate::server) fn relay_cors(headers: &mut HeaderMap) {
    headers.insert(
        header::ACCESS_CONTROL_ALLOW_ORIGIN,
        HeaderValue::from_static("*"),
    );
    headers.insert(
        header::ACCESS_CONTROL_ALLOW_METHODS,
        HeaderValue::from_static("PUT, OPTIONS"),
    );
    headers.insert(
        header::ACCESS_CONTROL_ALLOW_HEADERS,
        HeaderValue::from_static(
            "Content-Type, Content-Length, Authorization, X-Fluxer-Features, X-Client-Context",
        ),
    );
    headers.insert(
        header::ACCESS_CONTROL_EXPOSE_HEADERS,
        HeaderValue::from_static("ETag, X-Fluxer-Version"),
    );
}
