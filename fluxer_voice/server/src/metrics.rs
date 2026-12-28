// SPDX-License-Identifier: AGPL-3.0-or-later

use std::fmt::{Display, Write as _};
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Duration;

use axum::Router;
use axum::extract::State;
use axum::http::{HeaderMap, StatusCode, header};
use axum::response::{IntoResponse, Response};
use axum::routing::get;
use fluxer_voice_protocol::direct::{
    DirectEndReason, DirectFamily, DirectMode, DirectPath, DirectRoomMode,
};
use sha2::{Digest as _, Sha256};
use subtle::ConstantTimeEq as _;
use tokio::time::Instant;

use crate::channel::registry::Registry;
use crate::channel::room::MediaPlane;
use crate::control::http::ControlMetrics;
use crate::control::outbox::EventMetrics;
use crate::dave::metrics::DaveTotals;
use crate::early_media::EarlyMediaMetrics;
use crate::limits::IngressBudget;
use crate::sfu::api::{Outbound, Request};
use crate::sfu::egress_budget::{DowngradeReason, EgressBudget};
use crate::sfu::metrics::{
    INGRESS_DROPPED_BYTES_TOTAL, INGRESS_DROPPED_PACKETS_TOTAL, IngressDropReason,
    KEYFRAME_OVERLOAD_EVENTS_TOTAL, KEYFRAME_REQUEST_DROP_EVENTS_TOTAL,
    KEYFRAME_STREAM_DROP_EVENTS_TOTAL, KeyframeOverloadReason, KeyframeRequestDropReason,
    KeyframeStreamDropReason, NodeMetrics, QUIC_MEDIA_DROPPED_BYTES_TOTAL,
    QUIC_MEDIA_DROPPED_PACKETS_TOTAL, QuicMediaDropReason, WORKER_SERIES, WorkerMetrics,
};
use crate::sfu::router::RouterMetrics;
use crate::signalling::admission::Admission;
use crate::signalling::metrics::SignallingMetrics;
use crate::tls_readiness::TlsReadiness;

pub const METRICS_PATH: &str = "/metrics";
pub const CONTENT_TYPE: &str = "text/plain; version=0.0.4; charset=utf-8";
pub const SFU_STATS_TIMEOUT: Duration = Duration::from_secs(2);

pub const SECONDS_BUCKETS: &[f64] = &[
    0.05, 0.1, 0.25, 0.5, 1.0, 2.0, 3.0, 5.0, 10.0, 20.0, 30.0, 60.0,
];
pub const COUNT_BUCKETS: &[f64] = &[
    1.0, 2.0, 4.0, 8.0, 16.0, 32.0, 64.0, 128.0, 256.0, 512.0, 1024.0,
];

pub const BUILD_INFO: &str = "fluxer_voice_build_info";
pub const SESSIONS: &str = "fluxer_voice_sessions";
pub const ROOMS: &str = "fluxer_voice_rooms";
pub const ROOM_MEMBERS: &str = "fluxer_voice_room_members";
pub const EVENTS_QUEUE_DEPTH: &str = "fluxer_voice_events_queue_depth";
pub const TLS_CERT_NOT_AFTER_SECONDS: &str = "fluxer_voice_tls_cert_not_after_seconds";
pub const TLS_ROTATION_FAILURES_TOTAL: &str = "fluxer_voice_tls_rotation_failures_total";
pub const SFU_STATS_UP: &str = "fluxer_voice_sfu_stats_up";
pub const ROUTER_UNKNOWN_ROOM_EVENTS_TOTAL: &str = "fluxer_voice_router_unknown_room_events_total";
pub const ROUTER_ADVISORY_EVENTS_DROPPED_TOTAL: &str =
    "fluxer_voice_router_advisory_events_dropped_total";
pub const INGRESS_BUDGET_REFUSALS_TOTAL: &str = "fluxer_voice_ingress_budget_refusals_total";
pub const EGRESS_BPS: &str = "fluxer_voice_egress_bps";
pub const EGRESS_BUDGET_BPS: &str = "fluxer_voice_egress_budget_bps";
pub const EGRESS_BUDGET_DOWNGRADES_TOTAL: &str = "fluxer_voice_egress_budget_downgrades_total";
pub const TRANSFER_BYTES_TOTAL: &str = "fluxer_voice_transfer_bytes_total";
pub const DRAIN_SESSIONS_REMAINING: &str = "fluxer_voice_drain_sessions_remaining";
pub const DRAIN_STARTED_TIMESTAMP_SECONDS: &str = "fluxer_voice_drain_started_timestamp_seconds";
pub const DRAIN_DEADLINE_TIMESTAMP_SECONDS: &str = "fluxer_voice_drain_deadline_timestamp_seconds";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SeriesKind {
    Counter,
    Gauge,
    ConnectionMean,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Series {
    pub name: &'static str,
    pub kind: SeriesKind,
    pub value: u64,
}

pub fn slot<T: Copy + PartialEq>(all: &[T], value: T) -> usize {
    all.iter()
        .position(|candidate| *candidate == value)
        .expect("a metric label value is one of its fixed set")
}

pub fn add(counter: &AtomicU64) {
    counter.fetch_add(1, Ordering::Relaxed);
}

#[derive(Debug)]
pub struct Histogram {
    bounds: &'static [f64],
    buckets: Box<[AtomicU64]>,
    count: AtomicU64,
    sum: AtomicU64,
}

impl Histogram {
    pub fn new(bounds: &'static [f64]) -> Self {
        Self {
            bounds,
            buckets: bounds.iter().map(|_| AtomicU64::new(0)).collect(),
            count: AtomicU64::new(0),
            sum: AtomicU64::new(0f64.to_bits()),
        }
    }

    pub fn seconds() -> Self {
        Self::new(SECONDS_BUCKETS)
    }

    pub fn counts() -> Self {
        Self::new(COUNT_BUCKETS)
    }

    pub fn observe(&self, value: f64) {
        let value = if value.is_finite() {
            value.max(0.0)
        } else {
            0.0
        };
        if let Some(bucket) = self.bounds.iter().position(|bound| value <= *bound) {
            self.buckets[bucket].fetch_add(1, Ordering::Relaxed);
        }
        self.count.fetch_add(1, Ordering::Relaxed);
        let _ = self
            .sum
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |bits| {
                Some((f64::from_bits(bits) + value).to_bits())
            });
    }

    pub fn count(&self) -> u64 {
        self.count.load(Ordering::Relaxed)
    }

    pub fn sum(&self) -> f64 {
        f64::from_bits(self.sum.load(Ordering::Relaxed))
    }
}

pub struct Exposition {
    out: String,
    names: Vec<&'static str>,
}

impl Exposition {
    pub(crate) fn new() -> Self {
        Self {
            out: String::new(),
            names: Vec::new(),
        }
    }

    pub fn family(&mut self, name: &'static str, kind: &str) {
        assert!(!self.names.contains(&name), "{name} is rendered once");
        self.names.push(name);
        writeln!(self.out, "# TYPE {name} {kind}").expect("writing to a String succeeds");
    }

    pub fn sample(&mut self, name: &str, labels: &[(&str, &str)], value: impl Display) {
        self.out.push_str(name);
        if !labels.is_empty() {
            self.out.push('{');
            for (index, (label, value)) in labels.iter().enumerate() {
                if index > 0 {
                    self.out.push(',');
                }
                write!(self.out, "{label}=\"{value}\"").expect("writing to a String succeeds");
            }
            self.out.push('}');
        }
        writeln!(self.out, " {value}").expect("writing to a String succeeds");
    }

    pub fn counter(&mut self, name: &'static str, value: u64) {
        self.family(name, "counter");
        self.sample(name, &[], value);
    }

    pub fn gauge(&mut self, name: &'static str, value: u64) {
        self.family(name, "gauge");
        self.sample(name, &[], value);
    }

    pub fn labelled(
        &mut self,
        name: &'static str,
        kind: &str,
        samples: impl IntoIterator<Item = (Vec<(&'static str, &'static str)>, u64)>,
    ) {
        self.family(name, kind);
        for (labels, value) in samples {
            self.sample(name, &labels, value);
        }
    }

    pub fn histograms<'a>(
        &mut self,
        name: &'static str,
        series: impl IntoIterator<Item = (Vec<(&'static str, &'static str)>, &'a Histogram)>,
    ) {
        self.family(name, "histogram");
        let bucket = format!("{name}_bucket");
        let sum = format!("{name}_sum");
        let count = format!("{name}_count");
        for (labels, histogram) in series {
            let total = histogram.count();
            let mut cumulative = 0u64;
            for (bound, observed) in histogram.bounds.iter().zip(histogram.buckets.iter()) {
                cumulative = cumulative
                    .saturating_add(observed.load(Ordering::Relaxed))
                    .min(total);
                let le = bound.to_string();
                let mut with_le: Vec<(&str, &str)> = labels.clone();
                with_le.push(("le", le.as_str()));
                self.sample(&bucket, &with_le, cumulative);
            }
            let mut with_inf: Vec<(&str, &str)> = labels.clone();
            with_inf.push(("le", "+Inf"));
            self.sample(&bucket, &with_inf, total);
            self.sample(&sum, &labels, histogram.sum());
            self.sample(&count, &labels, total);
        }
    }

    pub fn histogram(&mut self, name: &'static str, histogram: &Histogram) {
        self.histograms(name, [(Vec::new(), histogram)]);
    }

    pub fn names(&self) -> &[&'static str] {
        &self.names
    }

    pub fn into_text(self) -> String {
        self.out
    }
}

pub const QOS_SESSIONS: &str = "fluxer_voice_qos_sessions";
pub const QOS_STREAMS: &str = "fluxer_voice_qos_streams";
pub const QOS_ACTIONS_TOTAL: &str = "fluxer_voice_qos_actions_total";
pub const QOS_LADDER_SOURCES: &str = "fluxer_voice_qos_ladder_sources";
pub const QOS_COMPLIANCE_SECONDS: &str = "fluxer_voice_qos_compliance_seconds";
pub const QOS_TIME_DEGRADED_SECONDS_TOTAL: &str = "fluxer_voice_qos_time_degraded_seconds_total";
pub const QOS_ATTESTATION_REPORTS_TOTAL: &str = "fluxer_voice_qos_attestation_reports_total";
pub const QOS_POLICY_APPLIES_TOTAL: &str = "fluxer_voice_qos_policy_applies_total";
pub const QOS_POLICY_LAG_SECONDS: &str = "fluxer_voice_qos_policy_lag_seconds";
pub const QOS_STRIKES_TOTAL: &str = "fluxer_voice_qos_strikes_total";
pub const QOS_TELEMETRY_DROPPED_TOTAL: &str = "fluxer_voice_qos_telemetry_dropped_total";
pub const QOS_MODE: &str = "fluxer_voice_qos_mode";
pub const QOS_FROZEN: &str = "fluxer_voice_qos_frozen";

pub const QOS_VIDEO_SOURCES: [&str; 2] = ["screen", "camera"];
pub const QOS_USING: [&str; 2] = ["premium", "standard"];
pub const QOS_LEVELS: [&str; 8] = [
    "l0_inform",
    "l1_pace",
    "l2_shed",
    "l3_thin",
    "l4_police",
    "l5_pause",
    "l6_revoke",
    "l7_disconnect",
];
pub const QOS_REASONS: [&str; 8] = [
    "entitlement",
    "channel",
    "community",
    "staff",
    "node_busy",
    "network",
    "over_limit",
    "restored",
];
pub const QOS_APPLIED: [&str; 2] = ["true", "false"];
pub const QOS_CAUSES: [&str; 8] = [
    "none",
    "load",
    "bitrate",
    "framerate",
    "layers",
    "resolution",
    "attested",
    "gross",
];
pub const QOS_CLIENT_CLASSES: [&str; 6] = [
    "desktop_native",
    "desktop",
    "web_chromium",
    "web_firefox",
    "web_safari",
    "other",
];
pub const QOS_ATTESTATION_OUTCOMES: [&str; 4] =
    ["accepted", "unsolicited", "contradicting", "attested_over"];
pub const QOS_POLICY_SCOPES: [&str; 3] = ["session", "room", "node"];
pub const QOS_POLICY_ORIGINS: [&str; 6] =
    ["claim", "control", "step", "expiry", "resume", "pending"];
pub const QOS_POLICY_OUTCOMES: [&str; 5] = ["applied", "older", "same", "unmatched", "pending"];
pub const QOS_STRIKE_LEVELS: [&str; 3] = ["l5_pause", "l6_revoke", "contradicting_report"];
pub const QOS_TELEMETRY_KINDS: [&str; 2] = ["media_limits_ack", "media_receive_report"];
pub const QOS_TELEMETRY_DROP_REASONS: [&str; 2] = ["session_rate", "room_busy"];
pub const QOS_MODES: [&str; 4] = ["off", "observe", "hint", "enforce"];
pub const QOS_FROZEN_BY: [&str; 2] = ["local", "node"];

const QOS_SOURCES_ALL: [&str; 4] = crate::sfu::metrics::QOS_SOURCES;
const QOS_TIERS_ALL: [&str; 4] = crate::sfu::metrics::QOS_TIERS;
const QOS_CLASSES_ALL: [&str; 5] = crate::sfu::metrics::QOS_CLASSES;

type BySource = [AtomicU64; QOS_SOURCES_ALL.len()];

#[derive(Debug)]
pub struct QosMetrics {
    sessions: [[AtomicU64; QOS_CLASSES_ALL.len()]; QOS_TIERS_ALL.len()],
    streams: [[[AtomicU64; QOS_USING.len()]; QOS_VIDEO_SOURCES.len()]; QOS_TIERS_ALL.len()],
    actions: [[[BySource; QOS_APPLIED.len()]; QOS_REASONS.len()]; QOS_LEVELS.len()],
    ladder: [[[AtomicU64; QOS_CAUSES.len()]; QOS_SOURCES_ALL.len()]; QOS_LEVELS.len()],
    compliance: Vec<Histogram>,
    degraded_ms: [BySource; QOS_CLASSES_ALL.len()],
    attestation: [AtomicU64; QOS_ATTESTATION_OUTCOMES.len()],
    applies: [[[AtomicU64; QOS_POLICY_OUTCOMES.len()]; QOS_POLICY_ORIGINS.len()];
        QOS_POLICY_SCOPES.len()],
    lag: Vec<Histogram>,
    strikes: [AtomicU64; QOS_STRIKE_LEVELS.len()],
    telemetry_dropped: [[AtomicU64; QOS_TELEMETRY_DROP_REASONS.len()]; QOS_TELEMETRY_KINDS.len()],
    mode: AtomicU64,
    frozen: [AtomicU64; QOS_FROZEN_BY.len()],
    pub sfu: Arc<crate::sfu::metrics::SfuQosMetrics>,
}

impl Default for QosMetrics {
    fn default() -> Self {
        Self {
            sessions: Default::default(),
            streams: Default::default(),
            actions: Default::default(),
            ladder: Default::default(),
            compliance: (0..QOS_CLIENT_CLASSES.len() * QOS_SOURCES_ALL.len())
                .map(|_| Histogram::seconds())
                .collect(),
            degraded_ms: Default::default(),
            attestation: Default::default(),
            applies: Default::default(),
            lag: (0..QOS_POLICY_SCOPES.len())
                .map(|_| Histogram::seconds())
                .collect(),
            strikes: Default::default(),
            telemetry_dropped: Default::default(),
            mode: AtomicU64::new(1),
            frozen: Default::default(),
            sfu: Arc::default(),
        }
    }
}

fn shift(counter: &AtomicU64, delta: i64) {
    if delta >= 0 {
        counter.fetch_add(delta.unsigned_abs(), Ordering::Relaxed);
    } else {
        let _ = counter.try_update(Ordering::Relaxed, Ordering::Relaxed, |value| {
            Some(value.saturating_sub(delta.unsigned_abs()))
        });
    }
}

impl QosMetrics {
    pub fn session(&self, tier: &'static str, class: u8, delta: i64) {
        shift(
            &self.sessions[slot(&QOS_TIERS_ALL, tier)][usize::from(class.min(4))],
            delta,
        );
    }

    pub fn sessions(&self, tier: &'static str, class: u8) -> u64 {
        self.sessions[slot(&QOS_TIERS_ALL, tier)][usize::from(class.min(4))].load(Ordering::Relaxed)
    }

    pub fn stream(
        &self,
        tier: &'static str,
        source: &'static str,
        using: &'static str,
        delta: i64,
    ) {
        shift(
            &self.streams[slot(&QOS_TIERS_ALL, tier)][slot(&QOS_VIDEO_SOURCES, source)]
                [slot(&QOS_USING, using)],
            delta,
        );
    }

    pub fn action(
        &self,
        level: &'static str,
        reason: &'static str,
        source: &'static str,
        applied: bool,
    ) {
        add(
            &self.actions[slot(&QOS_LEVELS, level)][slot(&QOS_REASONS, reason)]
                [usize::from(!applied)][slot(&QOS_SOURCES_ALL, source)],
        );
    }

    pub fn actions(
        &self,
        level: &'static str,
        reason: &'static str,
        source: &'static str,
        applied: bool,
    ) -> u64 {
        self.actions[slot(&QOS_LEVELS, level)][slot(&QOS_REASONS, reason)][usize::from(!applied)]
            [slot(&QOS_SOURCES_ALL, source)]
        .load(Ordering::Relaxed)
    }

    pub fn ladder_source(
        &self,
        level: &'static str,
        source: &'static str,
        cause: &'static str,
        delta: i64,
    ) {
        shift(
            &self.ladder[slot(&QOS_LEVELS, level)][slot(&QOS_SOURCES_ALL, source)]
                [slot(&QOS_CAUSES, cause)],
            delta,
        );
    }

    pub fn ladder_sources(&self, level: &'static str) -> u64 {
        self.ladder[slot(&QOS_LEVELS, level)]
            .iter()
            .flatten()
            .map(|counter| counter.load(Ordering::Relaxed))
            .sum()
    }

    pub fn compliance(&self, client_class: &'static str, source: &'static str, seconds: f64) {
        self.compliance[slot(&QOS_CLIENT_CLASSES, client_class) * QOS_SOURCES_ALL.len()
            + slot(&QOS_SOURCES_ALL, source)]
        .observe(seconds);
    }

    pub fn degraded(&self, class: u8, source: &'static str, millis: u64) {
        self.degraded_ms[usize::from(class.min(4))][slot(&QOS_SOURCES_ALL, source)]
            .fetch_add(millis, Ordering::Relaxed);
    }

    pub fn attestation(&self, outcome: &'static str) {
        add(&self.attestation[slot(&QOS_ATTESTATION_OUTCOMES, outcome)]);
    }

    pub fn attestations(&self, outcome: &'static str) -> u64 {
        self.attestation[slot(&QOS_ATTESTATION_OUTCOMES, outcome)].load(Ordering::Relaxed)
    }

    pub fn telemetry_drop(&self, kind: &'static str, reason: &'static str) {
        add(&self.telemetry_dropped[slot(&QOS_TELEMETRY_KINDS, kind)]
            [slot(&QOS_TELEMETRY_DROP_REASONS, reason)]);
    }

    pub fn telemetry_dropped(&self, kind: &'static str, reason: &'static str) -> u64 {
        self.telemetry_dropped[slot(&QOS_TELEMETRY_KINDS, kind)]
            [slot(&QOS_TELEMETRY_DROP_REASONS, reason)]
        .load(Ordering::Relaxed)
    }

    pub fn policy_apply(&self, scope: &'static str, origin: &'static str, outcome: &'static str) {
        add(
            &self.applies[slot(&QOS_POLICY_SCOPES, scope)][slot(&QOS_POLICY_ORIGINS, origin)]
                [slot(&QOS_POLICY_OUTCOMES, outcome)],
        );
    }

    pub fn policy_lag(&self, scope: &'static str, seconds: f64) {
        self.lag[slot(&QOS_POLICY_SCOPES, scope)].observe(seconds);
    }

    pub fn strike(&self, level: &'static str) {
        add(&self.strikes[slot(&QOS_STRIKE_LEVELS, level)]);
    }

    pub fn strikes(&self, level: &'static str) -> u64 {
        self.strikes[slot(&QOS_STRIKE_LEVELS, level)].load(Ordering::Relaxed)
    }

    pub fn set_mode(&self, mode: &'static str) {
        self.mode
            .store(slot(&QOS_MODES, mode) as u64, Ordering::Relaxed);
    }

    pub fn set_frozen(&self, by: &'static str, frozen: bool) {
        self.frozen[slot(&QOS_FROZEN_BY, by)].store(u64::from(frozen), Ordering::Relaxed);
    }

    pub fn frozen(&self, by: &'static str) -> bool {
        self.frozen[slot(&QOS_FROZEN_BY, by)].load(Ordering::Relaxed) == 1
    }

    pub fn render(&self, out: &mut Exposition) {
        let load = |counter: &AtomicU64| counter.load(Ordering::Relaxed);
        out.labelled(
            QOS_SESSIONS,
            "gauge",
            QOS_TIERS_ALL
                .iter()
                .enumerate()
                .flat_map(|(tier_index, tier)| {
                    QOS_CLASSES_ALL
                        .iter()
                        .enumerate()
                        .map(move |(class_index, class)| {
                            (
                                vec![("tier", *tier), ("class", *class)],
                                load(&self.sessions[tier_index][class_index]),
                            )
                        })
                }),
        );
        out.labelled(
            QOS_STREAMS,
            "gauge",
            QOS_TIERS_ALL
                .iter()
                .enumerate()
                .flat_map(|(tier_index, tier)| {
                    QOS_VIDEO_SOURCES
                        .iter()
                        .enumerate()
                        .flat_map(move |(source_index, source)| {
                            QOS_USING
                                .iter()
                                .enumerate()
                                .map(move |(using_index, using)| {
                                    (
                                        vec![
                                            ("tier", *tier),
                                            ("source", *source),
                                            ("using", *using),
                                        ],
                                        load(&self.streams[tier_index][source_index][using_index]),
                                    )
                                })
                        })
                }),
        );
        out.labelled(
            QOS_ACTIONS_TOTAL,
            "counter",
            QOS_LEVELS
                .iter()
                .enumerate()
                .flat_map(|(level_index, level)| {
                    QOS_REASONS
                        .iter()
                        .enumerate()
                        .flat_map(move |(reason_index, reason)| {
                            QOS_APPLIED.iter().enumerate().flat_map(
                                move |(applied_index, applied)| {
                                    QOS_SOURCES_ALL.iter().enumerate().map(
                                        move |(source_index, source)| {
                                            (
                                                vec![
                                                    ("level", *level),
                                                    ("reason", *reason),
                                                    ("source", *source),
                                                    ("applied", *applied),
                                                ],
                                                load(
                                                    &self.actions[level_index][reason_index]
                                                        [applied_index][source_index],
                                                ),
                                            )
                                        },
                                    )
                                },
                            )
                        })
                }),
        );
        out.labelled(
            QOS_LADDER_SOURCES,
            "gauge",
            QOS_LEVELS
                .iter()
                .enumerate()
                .flat_map(|(level_index, level)| {
                    QOS_SOURCES_ALL
                        .iter()
                        .enumerate()
                        .flat_map(move |(source_index, source)| {
                            QOS_CAUSES
                                .iter()
                                .enumerate()
                                .map(move |(cause_index, cause)| {
                                    (
                                        vec![
                                            ("level", *level),
                                            ("source", *source),
                                            ("cause", *cause),
                                        ],
                                        load(&self.ladder[level_index][source_index][cause_index]),
                                    )
                                })
                        })
                }),
        );
        out.histograms(
            QOS_COMPLIANCE_SECONDS,
            QOS_CLIENT_CLASSES
                .iter()
                .enumerate()
                .flat_map(|(class_index, client_class)| {
                    QOS_SOURCES_ALL
                        .iter()
                        .enumerate()
                        .map(move |(source_index, source)| {
                            (
                                vec![("client_class", *client_class), ("source", *source)],
                                &self.compliance
                                    [class_index * QOS_SOURCES_ALL.len() + source_index],
                            )
                        })
                }),
        );
        out.family(QOS_TIME_DEGRADED_SECONDS_TOTAL, "counter");
        for (class_index, class) in QOS_CLASSES_ALL.iter().enumerate() {
            for (source_index, source) in QOS_SOURCES_ALL.iter().enumerate() {
                let millis = load(&self.degraded_ms[class_index][source_index]);
                out.sample(
                    QOS_TIME_DEGRADED_SECONDS_TOTAL,
                    &[("class", class), ("source", source)],
                    millis as f64 / 1_000.0,
                );
            }
        }
        out.labelled(
            QOS_ATTESTATION_REPORTS_TOTAL,
            "counter",
            QOS_ATTESTATION_OUTCOMES
                .iter()
                .enumerate()
                .map(|(index, outcome)| {
                    (vec![("outcome", *outcome)], load(&self.attestation[index]))
                }),
        );
        out.labelled(
            QOS_POLICY_APPLIES_TOTAL,
            "counter",
            QOS_POLICY_SCOPES
                .iter()
                .enumerate()
                .flat_map(|(scope_index, scope)| {
                    QOS_POLICY_ORIGINS
                        .iter()
                        .enumerate()
                        .flat_map(move |(origin_index, origin)| {
                            QOS_POLICY_OUTCOMES.iter().enumerate().map(
                                move |(outcome_index, outcome)| {
                                    (
                                        vec![
                                            ("scope", *scope),
                                            ("origin", *origin),
                                            ("outcome", *outcome),
                                        ],
                                        load(
                                            &self.applies[scope_index][origin_index][outcome_index],
                                        ),
                                    )
                                },
                            )
                        })
                }),
        );
        out.histograms(
            QOS_POLICY_LAG_SECONDS,
            QOS_POLICY_SCOPES
                .iter()
                .enumerate()
                .map(|(index, scope)| (vec![("scope", *scope)], &self.lag[index])),
        );
        out.labelled(
            QOS_STRIKES_TOTAL,
            "counter",
            QOS_STRIKE_LEVELS
                .iter()
                .enumerate()
                .map(|(index, level)| (vec![("level", *level)], load(&self.strikes[index]))),
        );
        out.labelled(
            QOS_TELEMETRY_DROPPED_TOTAL,
            "counter",
            QOS_TELEMETRY_KINDS
                .iter()
                .enumerate()
                .flat_map(|(kind_index, kind)| {
                    QOS_TELEMETRY_DROP_REASONS.iter().enumerate().map(
                        move |(reason_index, reason)| {
                            (
                                vec![("kind", *kind), ("reason", *reason)],
                                load(&self.telemetry_dropped[kind_index][reason_index]),
                            )
                        },
                    )
                }),
        );
        let current = load(&self.mode);
        out.labelled(
            QOS_MODE,
            "gauge",
            QOS_MODES
                .iter()
                .enumerate()
                .map(|(index, mode)| (vec![("mode", *mode)], u64::from(index as u64 == current))),
        );
        out.labelled(
            QOS_FROZEN,
            "gauge",
            QOS_FROZEN_BY
                .iter()
                .zip(&self.frozen)
                .map(|(by, frozen)| (vec![("by", *by)], load(frozen))),
        );
        self.sfu.render(out);
    }
}

pub trait RoomCount: Send + Sync {
    fn rooms(&self) -> usize;
    fn largest_room(&self) -> usize;
}

impl RoomCount for Registry {
    fn rooms(&self) -> usize {
        self.len()
    }

    fn largest_room(&self) -> usize {
        Registry::largest_room(self)
    }
}

#[derive(Clone)]
pub struct MetricsSources {
    pub signalling: Arc<SignallingMetrics>,
    pub dave: Arc<DaveTotals>,
    pub router: Arc<RouterMetrics>,
    pub control: Arc<ControlMetrics>,
    pub events: Arc<EventMetrics>,
    pub admission: Arc<Admission>,
    pub rooms: Arc<dyn RoomCount>,
    pub media: Option<Arc<dyn MediaPlane>>,
    pub tls: Option<TlsReadiness>,
    pub ingress: Arc<IngressBudget>,
    pub egress: Arc<EgressBudget>,
    pub early_media: Arc<EarlyMediaMetrics>,
    pub qos: Arc<QosMetrics>,
    pub migrate: Option<Arc<crate::control::migrate::MigDesk>>,
    pub capacity: Arc<crate::budget::NodeCapacity>,
    pub node: Arc<crate::http::NodeState>,
}

#[derive(Clone)]
pub struct MetricsEndpoint {
    token: [u8; 32],
    sources: MetricsSources,
}

impl MetricsEndpoint {
    pub fn new(token: &[u8], sources: MetricsSources) -> Self {
        Self {
            token: Sha256::digest(token).into(),
            sources,
        }
    }

    fn authorized(&self, headers: &HeaderMap) -> bool {
        let presented = headers
            .get(header::AUTHORIZATION)
            .and_then(|value| bearer_credentials(value.as_bytes()))
            .unwrap_or_default();
        let presented: [u8; 32] = Sha256::digest(presented).into();
        bool::from(presented.ct_eq(&self.token))
    }
}

fn bearer_credentials(value: &[u8]) -> Option<&[u8]> {
    let space = value.iter().position(|byte| *byte == b' ')?;
    let (scheme, credentials) = value.split_at(space);
    scheme
        .eq_ignore_ascii_case(b"Bearer")
        .then(|| credentials.trim_ascii_start())
}

pub fn router(endpoint: Arc<MetricsEndpoint>) -> Router {
    Router::new()
        .route(METRICS_PATH, get(metrics))
        .with_state(endpoint)
}

async fn metrics(State(endpoint): State<Arc<MetricsEndpoint>>, headers: HeaderMap) -> Response {
    if !endpoint.authorized(&headers) {
        return (
            StatusCode::UNAUTHORIZED,
            [(header::WWW_AUTHENTICATE, "Bearer")],
        )
            .into_response();
    }
    let sfu = match &endpoint.sources.media {
        Some(media) => sfu_stats(media.as_ref()).await,
        None => None,
    };
    let text = render(&endpoint.sources, sfu.as_ref()).into_text();
    ([(header::CONTENT_TYPE, CONTENT_TYPE)], text).into_response()
}

pub struct SfuStats {
    pub node: NodeMetrics,
    pub workers: Vec<WorkerMetrics>,
}

async fn sfu_stats(media: &dyn MediaPlane) -> Option<SfuStats> {
    match media
        .call(Request::Stats, Instant::now() + SFU_STATS_TIMEOUT)
        .await
    {
        Ok(Outbound::Stats { node, workers }) => Some(SfuStats {
            node: *node,
            workers,
        }),
        Ok(other) => {
            tracing::error!(
                event = "voice_metrics_sfu_stats_unexpected",
                reply = ?other,
                "voice sfu answered a stats call with another reply"
            );
            None
        }
        Err(error) => {
            tracing::warn!(
                event = "voice_metrics_sfu_stats_failed",
                error = %error,
                "voice sfu stats call failed"
            );
            None
        }
    }
}

pub fn render(sources: &MetricsSources, sfu: Option<&SfuStats>) -> Exposition {
    let mut out = Exposition::new();
    out.labelled(
        SESSIONS,
        "gauge",
        [
            (
                vec![("state", "pending")],
                sources.admission.pending() as u64,
            ),
            (
                vec![("state", "established")],
                sources.admission.sessions() as u64,
            ),
        ],
    );
    sources.admission.render(&mut out);
    out.gauge(ROOMS, sources.rooms.rooms() as u64);
    out.gauge(ROOM_MEMBERS, sources.rooms.largest_room() as u64);
    sources.signalling.render(&mut out);
    sources.dave.render(&mut out);
    sources.events.render(&mut out);
    sources.control.render(&mut out);
    if let Some(migrate) = &sources.migrate {
        migrate.render(&mut out);
    }
    out.counter(
        ROUTER_UNKNOWN_ROOM_EVENTS_TOTAL,
        sources.router.unknown_room_events(),
    );
    out.counter(
        ROUTER_ADVISORY_EVENTS_DROPPED_TOTAL,
        sources.router.advisory_events_dropped(),
    );
    out.counter(INGRESS_BUDGET_REFUSALS_TOTAL, sources.ingress.refusals());
    sources.early_media.render(&mut out);
    sources.qos.render(&mut out);
    let (not_after, rotation_failures) = sources.tls.as_ref().map_or((0, 0), |tls| {
        (tls.not_after_unix_seconds(), tls.rotation_failures())
    });
    out.gauge(TLS_CERT_NOT_AFTER_SECONDS, not_after);
    out.counter(TLS_ROTATION_FAILURES_TOTAL, rotation_failures);
    render_egress(&mut out, &sources.egress);
    render_drain(&mut out, &sources.node);
    sources.capacity.render(&mut out);
    out.gauge(SFU_STATS_UP, u64::from(sfu.is_some()));
    if let Some(sfu) = sfu {
        render_sfu(&mut out, sfu);
    }
    out.labelled(
        BUILD_INFO,
        "gauge",
        [(
            vec![
                ("version", crate::release::VERSION),
                ("commit", crate::release::COMMIT),
            ],
            1,
        )],
    );
    out
}

fn render_drain(out: &mut Exposition, node: &crate::http::NodeState) {
    let window = node.drain_window();
    let remaining = window.map_or(0, |_| node.sessions() as u64);
    out.gauge(DRAIN_SESSIONS_REMAINING, remaining);
    out.gauge(
        DRAIN_STARTED_TIMESTAMP_SECONDS,
        window.map_or(0, |window| window.started_ms / 1_000),
    );
    out.gauge(
        DRAIN_DEADLINE_TIMESTAMP_SECONDS,
        window.map_or(0, |window| window.deadline_ms / 1_000),
    );
}

fn render_egress(out: &mut Exposition, egress: &EgressBudget) {
    out.gauge(EGRESS_BPS, egress.estimate_bps());
    out.gauge(EGRESS_BUDGET_BPS, egress.budget_bps());
    out.labelled(
        EGRESS_BUDGET_DOWNGRADES_TOTAL,
        "counter",
        DowngradeReason::ALL
            .map(|reason| (vec![("reason", reason.label())], egress.downgrades(reason))),
    );
    out.counter(TRANSFER_BYTES_TOTAL, egress.transfer_bytes());
}

fn render_sfu(out: &mut Exposition, sfu: &SfuStats) {
    for series in sfu.node.series() {
        render_series(out, series.name, series.kind, series.value);
    }
    let per_worker: Vec<[Series; WORKER_SERIES]> =
        sfu.workers.iter().map(WorkerMetrics::series).collect();
    let connections: Vec<u64> = sfu
        .workers
        .iter()
        .map(|worker| worker.quic_active_connections)
        .collect();
    let template = WorkerMetrics::default().series();
    for (index, series) in template.iter().enumerate() {
        let value = match series.kind {
            SeriesKind::Counter | SeriesKind::Gauge => per_worker
                .iter()
                .map(|worker| worker[index].value)
                .fold(0u64, u64::saturating_add),
            SeriesKind::ConnectionMean => connection_mean(
                per_worker.iter().map(|worker| worker[index].value),
                &connections,
            ),
        };
        render_series(out, series.name, series.kind, value);
    }
    render_worker_drops(out, &sfu.workers);
}

fn sum_drops(drops: impl Iterator<Item = (u64, u64)>) -> (u64, u64) {
    drops.fold(
        (0u64, 0u64),
        |(packets, bytes), (worker_packets, worker_bytes)| {
            (
                packets.saturating_add(worker_packets),
                bytes.saturating_add(worker_bytes),
            )
        },
    )
}

fn render_worker_drops(out: &mut Exposition, workers: &[WorkerMetrics]) {
    let ingress = |reason: IngressDropReason| {
        sum_drops(workers.iter().map(|worker| worker.ingress_drops(reason)))
    };
    let media = |reason: QuicMediaDropReason| {
        sum_drops(workers.iter().map(|worker| worker.quic_media_drops(reason)))
    };
    out.labelled(
        QUIC_MEDIA_DROPPED_PACKETS_TOTAL,
        "counter",
        QuicMediaDropReason::ALL.map(|reason| (vec![("reason", reason.label())], media(reason).0)),
    );
    out.labelled(
        QUIC_MEDIA_DROPPED_BYTES_TOTAL,
        "counter",
        QuicMediaDropReason::ALL.map(|reason| (vec![("reason", reason.label())], media(reason).1)),
    );
    out.counter(
        DIRECT_MESH_INGRESS_DROPPED_TOTAL,
        media(QuicMediaDropReason::MeshRoom).0,
    );
    out.labelled(
        INGRESS_DROPPED_PACKETS_TOTAL,
        "counter",
        IngressDropReason::ALL.map(|reason| (vec![("reason", reason.label())], ingress(reason).0)),
    );
    out.labelled(
        INGRESS_DROPPED_BYTES_TOTAL,
        "counter",
        IngressDropReason::ALL.map(|reason| (vec![("reason", reason.label())], ingress(reason).1)),
    );
    out.labelled(
        KEYFRAME_STREAM_DROP_EVENTS_TOTAL,
        "counter",
        KeyframeStreamDropReason::ALL.map(|reason| {
            (
                vec![("reason", reason.label())],
                workers
                    .iter()
                    .map(|worker| worker.keyframe_stream_drops(reason))
                    .fold(0u64, u64::saturating_add),
            )
        }),
    );
    out.labelled(
        KEYFRAME_REQUEST_DROP_EVENTS_TOTAL,
        "counter",
        KeyframeRequestDropReason::ALL.map(|reason| {
            (
                vec![("reason", reason.label())],
                workers
                    .iter()
                    .map(|worker| worker.keyframe_request_drops(reason))
                    .fold(0u64, u64::saturating_add),
            )
        }),
    );
    out.labelled(
        KEYFRAME_OVERLOAD_EVENTS_TOTAL,
        "counter",
        KeyframeOverloadReason::ALL.map(|reason| {
            (
                vec![("reason", reason.label())],
                workers
                    .iter()
                    .map(|worker| worker.keyframe_overloads(reason))
                    .fold(0u64, u64::saturating_add),
            )
        }),
    );
}

fn render_series(out: &mut Exposition, name: &'static str, kind: SeriesKind, value: u64) {
    match kind {
        SeriesKind::Counter => out.counter(name, value),
        SeriesKind::Gauge | SeriesKind::ConnectionMean => out.gauge(name, value),
    }
}

fn connection_mean(means: impl Iterator<Item = u64>, connections: &[u64]) -> u64 {
    let (weighted, total) =
        means
            .zip(connections)
            .fold((0u128, 0u128), |(weighted, total), (mean, count)| {
                (
                    weighted + u128::from(mean) * u128::from(*count),
                    total + u128::from(*count),
                )
            });
    if total == 0 {
        return 0;
    }
    u64::try_from(weighted / total).expect("a mean of u64 values fits u64")
}

pub const DIRECT_ATTEMPTS_TOTAL: &str = "fluxer_voice_direct_attempts_total";
pub const DIRECT_CONNECTED_TOTAL: &str = "fluxer_voice_direct_connected_total";
pub const DIRECT_SWITCHES_TOTAL: &str = "fluxer_voice_direct_switches_total";
pub const DIRECT_ENDS_TOTAL: &str = "fluxer_voice_direct_ends_total";
pub const DIRECT_PATHS_TOTAL: &str = "fluxer_voice_direct_paths_total";
pub const DIRECT_SECONDS_TOTAL: &str = "fluxer_voice_direct_seconds_total";
pub const DIRECT_ICE_RESTARTS_TOTAL: &str = "fluxer_voice_direct_ice_restarts_total";
pub const DIRECT_RENEWALS_TOTAL: &str = "fluxer_voice_direct_renewals_total";
pub const DIRECT_INGRESS_VIOLATIONS_TOTAL: &str = "fluxer_voice_direct_ingress_violations_total";
pub const DIRECT_MESH_LINK_FAILURES_TOTAL: &str = "fluxer_voice_direct_mesh_link_failures_total";
pub const DIRECT_MESH_INGRESS_DROPPED_TOTAL: &str = "fluxer_voice_mesh_ingress_dropped_total";
pub const DIRECT_DROPPED_TOTAL: &str = "fluxer_voice_direct_dropped_total";
pub const DIRECT_DROP_REASONS: [&str; 11] = [
    "stale",
    "phase",
    "role",
    "repeat",
    "candidates",
    "relay_only",
    "rate",
    "busy",
    "invalid",
    "consent",
    "consent_seq",
];

const DIRECT_END_REASONS: usize = DirectEndReason::ALL.len();
const DIRECT_PATHS: usize = DirectPath::ALL.len();
const DIRECT_FAMILIES: usize = DirectFamily::ALL.len();
const DIRECT_MODES: usize = DirectMode::ALL.len();
const DIRECT_ROOM_MODES: usize = DirectRoomMode::ALL.len();

#[derive(Debug, Default)]
pub struct DirectMetrics {
    attempts: [[AtomicU64; 2]; DIRECT_ROOM_MODES],
    connected: [AtomicU64; DIRECT_ROOM_MODES],
    switches: [AtomicU64; DIRECT_MODES],
    ends: [AtomicU64; DIRECT_END_REASONS],
    paths: [[AtomicU64; DIRECT_FAMILIES]; DIRECT_PATHS],
    direct_ms: AtomicU64,
    ice_restarts: AtomicU64,
    renewals: AtomicU64,
    ingress_violations: AtomicU64,
    mesh_link_failures: AtomicU64,
    dropped: [AtomicU64; DIRECT_DROP_REASONS.len()],
}

impl DirectMetrics {
    pub fn attempt(&self, mode: DirectRoomMode, relay_only: bool) {
        add(&self.attempts[slot(DirectRoomMode::ALL, mode)][usize::from(relay_only)]);
    }

    pub fn connected(&self, mode: DirectRoomMode) {
        add(&self.connected[slot(DirectRoomMode::ALL, mode)]);
    }

    pub fn switch(&self, mode: DirectMode) {
        add(&self.switches[slot(DirectMode::ALL, mode)]);
    }

    pub fn end(&self, reason: DirectEndReason) {
        add(&self.ends[slot(DirectEndReason::ALL, reason)]);
    }

    pub fn path(&self, path: DirectPath, family: DirectFamily) {
        add(&self.paths[slot(DirectPath::ALL, path)][slot(DirectFamily::ALL, family)]);
    }

    pub fn direct_time(&self, spent: Duration) {
        let ms = u64::try_from(spent.as_millis()).unwrap_or(u64::MAX);
        self.direct_ms.fetch_add(ms, Ordering::Relaxed);
    }

    pub fn ice_restart(&self) {
        add(&self.ice_restarts);
    }

    pub fn renewal(&self) {
        add(&self.renewals);
    }

    pub fn ingress_violation(&self) {
        add(&self.ingress_violations);
    }

    pub fn mesh_link_failure(&self) {
        add(&self.mesh_link_failures);
    }

    pub fn dropped(&self, reason: &'static str) {
        add(&self.dropped[slot(&DIRECT_DROP_REASONS, reason)]);
    }

    pub fn render(&self, out: &mut Exposition) {
        let load = |counter: &AtomicU64| counter.load(Ordering::Relaxed);
        out.labelled(
            DIRECT_ATTEMPTS_TOTAL,
            "counter",
            DirectRoomMode::ALL
                .iter()
                .zip(&self.attempts)
                .flat_map(|(mode, counts)| {
                    [("false", 0usize), ("true", 1)]
                        .into_iter()
                        .map(move |(label, index)| {
                            (
                                vec![("mode", mode.wire_value()), ("relay_only", label)],
                                load(&counts[index]),
                            )
                        })
                }),
        );
        out.labelled(
            DIRECT_CONNECTED_TOTAL,
            "counter",
            DirectRoomMode::ALL
                .iter()
                .zip(&self.connected)
                .map(|(mode, count)| (vec![("mode", mode.wire_value())], load(count))),
        );
        out.labelled(
            DIRECT_SWITCHES_TOTAL,
            "counter",
            DirectMode::ALL
                .iter()
                .zip(&self.switches)
                .map(|(mode, count)| (vec![("mode", mode.wire_value())], load(count))),
        );
        out.labelled(
            DIRECT_ENDS_TOTAL,
            "counter",
            DirectEndReason::ALL
                .iter()
                .zip(&self.ends)
                .map(|(reason, count)| (vec![("reason", reason.wire_value())], load(count))),
        );
        out.labelled(
            DIRECT_PATHS_TOTAL,
            "counter",
            DirectPath::ALL
                .iter()
                .zip(&self.paths)
                .flat_map(|(path, counts)| {
                    DirectFamily::ALL
                        .iter()
                        .zip(counts)
                        .map(move |(family, count)| {
                            (
                                vec![("path", path.wire_value()), ("family", family.wire_value())],
                                load(count),
                            )
                        })
                }),
        );
        out.counter(DIRECT_SECONDS_TOTAL, load(&self.direct_ms) / 1_000);
        out.counter(DIRECT_ICE_RESTARTS_TOTAL, load(&self.ice_restarts));
        out.counter(DIRECT_RENEWALS_TOTAL, load(&self.renewals));
        out.counter(
            DIRECT_INGRESS_VIOLATIONS_TOTAL,
            load(&self.ingress_violations),
        );
        out.counter(
            DIRECT_MESH_LINK_FAILURES_TOTAL,
            load(&self.mesh_link_failures),
        );
        out.labelled(
            DIRECT_DROPPED_TOTAL,
            "counter",
            DIRECT_DROP_REASONS
                .iter()
                .zip(&self.dropped)
                .map(|(reason, count)| (vec![("reason", *reason)], load(count))),
        );
    }
}
