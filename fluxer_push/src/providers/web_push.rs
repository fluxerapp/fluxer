// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::crypto;
use crate::metrics::RelayLeg;
use crate::payload::{self, RecordKind};
use crate::providers::SendOutcome;
use crate::relay;
use crate::server::AppState;
use crate::subscription::Subscription;
use crate::vendor::{Unreachable, is_transient_status};
use fluxer_common::public_dns::is_private_host;
use fluxer_common::public_ip::{PUBLIC_WEB_PORTS, is_public_ip, is_valid_public_hostname};
use rand::RngExt as _;
use reqwest::header::{AUTHORIZATION, CONTENT_ENCODING, CONTENT_TYPE, RETRY_AFTER};
use serde_json::Value;
use std::time::{Duration, Instant};
use tracing::{info, warn};
use url::{Host, Url};

pub const RECORD_SIZE: usize = 2816;

const HEADER_BYTES: usize = 86;
const TAG_BYTES: usize = 16;
const PADDING_DELIMITER_BYTES: usize = 1;
pub const PLAINTEXT_BUDGET: usize =
    RECORD_SIZE - HEADER_BYTES - TAG_BYTES - PADDING_DELIMITER_BYTES;

const MAX_TRANSIENT_RETRIES: u32 = 2;
const BASE_RETRY_DELAY_MS: u64 = 200;
const MAX_RETRY_DELAY_MS: u64 = 2_000;
const ALERT_TTL_SECONDS: &str = "86400";
const CLEAR_TTL_SECONDS: &str = "86400";
const RING_TTL_SECONDS: &str = "0";
const TTL_HEADER: &str = "TTL";
const URGENCY_HEADER: &str = "Urgency";
const ALERT_URGENCY: &str = "high";
const CLEAR_URGENCY: &str = "low";
const OCTET_STREAM: &str = "application/octet-stream";
const AES128GCM: &str = "aes128gcm";
const NOT_FOUND: u16 = 404;
const GONE: u16 = 410;
const INSUFFICIENT_STORAGE: u16 = 507;
const TOO_MANY_REQUESTS: u16 = 429;

pub async fn send(state: &AppState, sub: &Subscription, envelope: &Value) -> SendOutcome {
    let record = match seal(state, sub, envelope) {
        Ok(record) => record,
        Err(outcome) => return outcome,
    };
    let vapid = &state.cfg.vapid;
    let token = match state
        .tokens
        .vapid(&origin_of(&sub.endpoint), vapid, &state.metrics)
        .await
    {
        Ok(token) => token,
        Err(error) => return SendOutcome::permanent(format!("vapid_token: {error}")),
    };
    let authorization = format!("vapid t={token}, k={}", vapid.public_key);
    deliver(state, sub, &record, &Hop::Network(&authorization)).await
}

pub enum InProcess<'a> {
    Apns(relay::ApnsTarget<'a>),
    Fcm(relay::FcmTarget<'a>),
}

impl InProcess<'_> {
    pub fn leg(&self) -> RelayLeg {
        match self {
            Self::Apns(_) => RelayLeg::Apns,
            Self::Fcm(_) => RelayLeg::Fcm,
        }
    }
}

pub async fn send_in_process(
    state: &AppState,
    sub: &Subscription,
    envelope: &Value,
    target: InProcess<'_>,
) -> SendOutcome {
    let record = match seal(state, sub, envelope) {
        Ok(record) => record,
        Err(outcome) => return outcome,
    };
    deliver(state, sub, &record, &Hop::InProcess(target)).await
}

enum Hop<'a> {
    Network(&'a str),
    InProcess(InProcess<'a>),
}

struct Record {
    body: Vec<u8>,
    ttl_seconds: &'static str,
    urgency: &'static str,
}

fn seal(state: &AppState, sub: &Subscription, envelope: &Value) -> Result<Record, SendOutcome> {
    if !endpoint_is_allowed(&sub.endpoint, &state.cfg.private_hosts) {
        return Err(SendOutcome::permanent("endpoint_rejected"));
    }
    let (Some(p256dh), Some(auth)) = (sub.p256dh_key.as_deref(), sub.auth_key.as_deref()) else {
        return Err(SendOutcome::permanent("missing_keys"));
    };
    let (Ok(p256dh), Ok(auth)) = (
        crypto::decode_subscription_key(p256dh),
        crypto::decode_subscription_key(auth),
    ) else {
        return Err(SendOutcome::permanent("invalid_keys"));
    };

    let (plaintext, shrunk) = payload::fit(envelope, PLAINTEXT_BUDGET);
    if let Some(step) = shrunk {
        state.metrics.record_payload_shrink(step);
    }
    let body = crypto::encrypt_aes128gcm(&plaintext, &p256dh, &auth, RECORD_SIZE)
        .map_err(|error| SendOutcome::permanent(format!("encrypt: {error}")))?;
    let (ttl_seconds, urgency) = delivery_headers(envelope);
    Ok(Record {
        body,
        ttl_seconds,
        urgency,
    })
}

async fn deliver(
    state: &AppState,
    sub: &Subscription,
    record: &Record,
    hop: &Hop<'_>,
) -> SendOutcome {
    let origin = origin_of(&sub.endpoint);
    let network = matches!(hop, Hop::Network(_));
    let mut attempt: u32 = 0;
    loop {
        if network && !admitted(state, sub, &origin) {
            return SendOutcome::Deferred;
        }
        let reply = match post(state, sub, &origin, record, hop).await {
            Ok(reply) => reply,
            Err(unreachable) => {
                if network {
                    origin_failed(state, &origin, unreachable);
                }
                if unreachable.is_permanent() {
                    return SendOutcome::permanent(unreachable.label());
                }
                if attempt >= MAX_TRANSIENT_RETRIES {
                    return SendOutcome::transient(unreachable.label());
                }
                tokio::time::sleep(retry_delay(attempt)).await;
                attempt += 1;
                continue;
            }
        };
        if network {
            answered(state, sub, &origin, &reply);
        }
        if should_retry(reply.status, attempt) {
            tokio::time::sleep(retry_delay(attempt)).await;
            attempt += 1;
            continue;
        }
        return classify(reply.status);
    }
}

fn admitted(state: &AppState, sub: &Subscription, origin: &str) -> bool {
    let now = Instant::now();
    state.web_push_origins.admits(origin, now)
        && state.web_push_endpoints.admits(&sub.endpoint, now)
}

fn origin_failed(state: &AppState, origin: &str, unreachable: Unreachable) {
    if unreachable == Unreachable::BlockedAddress {
        return;
    }
    if let Some(window) = state.web_push_origins.failed(origin, Instant::now(), None) {
        warn!(
            endpoint = %origin,
            kind = unreachable.label(),
            backoff_secs = window.as_secs(),
            "web push origin keeps failing, backing off"
        );
    }
}

fn answered(state: &AppState, sub: &Subscription, origin: &str, reply: &Reply) {
    if state.web_push_origins.succeeded(origin) {
        info!(endpoint = %origin, "web push origin answers again");
    }
    if reply.status != TOO_MANY_REQUESTS {
        if state.web_push_endpoints.succeeded(&sub.endpoint) {
            info!(
                endpoint = %origin,
                subscription_id = %sub.subscription_id,
                "web push subscription no longer rate limited"
            );
        }
        return;
    }
    if let Some(window) =
        state
            .web_push_endpoints
            .failed(&sub.endpoint, Instant::now(), reply.retry_after)
    {
        warn!(
            endpoint = %origin,
            subscription_id = %sub.subscription_id,
            retry_after_secs = reply.retry_after.map(|wait| wait.as_secs()),
            backoff_secs = window.as_secs(),
            "web push subscription rate limited, backing off"
        );
    }
}

struct Reply {
    status: u16,
    retry_after: Option<Duration>,
}

impl Reply {
    fn of(status: u16) -> Self {
        Self {
            status,
            retry_after: None,
        }
    }
}

async fn post(
    state: &AppState,
    sub: &Subscription,
    origin: &str,
    record: &Record,
    hop: &Hop<'_>,
) -> Result<Reply, Unreachable> {
    let authorization = match hop {
        Hop::Network(authorization) => authorization,
        Hop::InProcess(InProcess::Apns(target)) => {
            return Ok(Reply::of(
                relay::forward_apns(
                    &state.apns_http,
                    &state.tokens,
                    &state.metrics,
                    target,
                    &record.body,
                    record.urgency,
                    record.ttl_seconds,
                )
                .await,
            ));
        }
        Hop::InProcess(InProcess::Fcm(target)) => {
            return Ok(Reply::of(
                relay::forward_fcm(
                    &state.http,
                    &state.tokens,
                    &state.metrics,
                    target,
                    &record.body,
                    record.urgency,
                    record.ttl_seconds,
                )
                .await,
            ));
        }
    };
    let response = state
        .web_push_http
        .post(&sub.endpoint)
        .header(TTL_HEADER, record.ttl_seconds)
        .header(URGENCY_HEADER, record.urgency)
        .header(CONTENT_TYPE, OCTET_STREAM)
        .header(CONTENT_ENCODING, AES128GCM)
        .header(AUTHORIZATION, *authorization)
        .body(record.body.clone())
        .send()
        .await;
    response
        .map(|response| Reply {
            status: response.status().as_u16(),
            retry_after: response
                .headers()
                .get(RETRY_AFTER)
                .and_then(|value| value.to_str().ok())
                .and_then(|value| value.trim().parse().ok())
                .map(Duration::from_secs),
        })
        .map_err(|error| {
            let unreachable = Unreachable::of(&error);
            warn!(
                error = %error.without_url(),
                kind = unreachable.label(),
                endpoint = %origin,
                "web push request did not complete"
            );
            unreachable
        })
}

fn delivery_headers(envelope: &Value) -> (&'static str, &'static str) {
    match payload::record_kind(envelope) {
        RecordKind::Message => (ALERT_TTL_SECONDS, ALERT_URGENCY),
        RecordKind::Clear => (CLEAR_TTL_SECONDS, CLEAR_URGENCY),
        RecordKind::Ring => (RING_TTL_SECONDS, ALERT_URGENCY),
    }
}

fn should_retry(status: u16, attempt: u32) -> bool {
    is_transient_status(status)
        && !matches!(status, INSUFFICIENT_STORAGE | TOO_MANY_REQUESTS)
        && attempt < MAX_TRANSIENT_RETRIES
}

fn classify(status: u16) -> SendOutcome {
    match status {
        200..=299 => SendOutcome::Accepted,
        GONE => SendOutcome::TokenInvalid { reason: "expired" },
        NOT_FOUND => SendOutcome::TokenInvalid {
            reason: "not_found",
        },
        INSUFFICIENT_STORAGE | TOO_MANY_REQUESTS => {
            SendOutcome::permanent(format!("http_{status}"))
        }
        _ if is_transient_status(status) => SendOutcome::transient(format!("http_{status}")),
        _ => SendOutcome::permanent(format!("http_{status}")),
    }
}

fn endpoint_is_allowed(endpoint: &str, private_hosts: &[String]) -> bool {
    let Ok(url) = Url::parse(endpoint) else {
        return false;
    };
    if url.scheme() != "https" {
        return false;
    }
    if !url.username().is_empty() || url.password().is_some() {
        return false;
    }
    if !url
        .port_or_known_default()
        .is_some_and(|port| PUBLIC_WEB_PORTS.contains(&port))
    {
        return false;
    }
    match url.host() {
        Some(Host::Domain(host)) => {
            is_private_host(host, private_hosts)
                || is_valid_public_hostname(host.strip_suffix('.').unwrap_or(host))
        }
        Some(Host::Ipv4(ip)) => is_public_ip(ip.into()),
        Some(Host::Ipv6(ip)) => is_public_ip(ip.into()),
        None => false,
    }
}

fn origin_of(endpoint: &str) -> String {
    match endpoint.split_once("://") {
        Some((scheme, rest)) => {
            let host = rest.split('/').next().unwrap_or(rest);
            format!("{scheme}://{host}")
        }
        None => endpoint.to_owned(),
    }
}

fn retry_delay(attempt: u32) -> Duration {
    let base = MAX_RETRY_DELAY_MS.min(
        BASE_RETRY_DELAY_MS
            .checked_shl(attempt)
            .unwrap_or(MAX_RETRY_DELAY_MS),
    );
    let jitter = rand::rng().random_range(1..=(base / 4).max(1));
    Duration::from_millis(MAX_RETRY_DELAY_MS.min(base + jitter - 1))
}
