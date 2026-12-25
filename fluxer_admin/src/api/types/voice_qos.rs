// SPDX-License-Identifier: AGPL-3.0-or-later

use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

pub type QosFields = serde_json::Map<String, serde_json::Value>;

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct QosTarget {
    pub kind: String,
    #[serde(default)]
    pub id: Option<String>,
}

impl QosTarget {
    pub fn label(&self) -> String {
        match &self.id {
            Some(id) => format!("{}:{id}", self.kind),
            None => self.kind.clone(),
        }
    }
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct QosRule {
    pub rule_id: String,
    pub subject: QosTarget,
    pub scope: QosTarget,
    pub effect: String,
    #[serde(default)]
    pub fields: QosFields,
    pub cap_class: Option<String>,
    #[serde(default)]
    pub exempt_caps: Vec<String>,
    #[serde(default)]
    pub bypass_community: Vec<String>,
    pub mode: String,
    pub note: Option<String>,
    pub public_reason: String,
    pub expires_at: Option<String>,
    #[serde(default)]
    pub active: bool,
    pub created_by: Option<String>,
    pub created_at: String,
    pub updated_by: Option<String>,
    pub updated_at: String,
    pub version: i64,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosRuleList {
    #[serde(default)]
    pub rules: Vec<QosRule>,
    pub next_cursor: Option<String>,
    #[serde(default)]
    pub hidden_dm_rules: i64,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosRuleEnvelope {
    pub rule: QosRule,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosNodeMode {
    pub server_id: String,
    pub mode: Option<String>,
    pub frozen_by: Option<String>,
    #[serde(default)]
    pub hosts_targets: bool,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosModeReport {
    pub effective_mode: String,
    #[serde(default)]
    pub node_modes: Vec<QosNodeMode>,
    pub warning: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosSavedRule {
    pub rule: QosRule,
    pub mode_report: QosModeReport,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosNodeStatus {
    pub server_id: String,
    #[serde(default)]
    pub region_id: String,
    pub status: String,
    pub error: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosFieldDiff {
    pub field: String,
    pub before: serde_json::Value,
    pub after: serde_json::Value,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosSessionDiff {
    pub server_id: String,
    pub room: String,
    pub user_id: String,
    #[serde(default)]
    pub changes: Vec<QosFieldDiff>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosPreview {
    pub affected_sessions: i64,
    pub affected_users: i64,
    #[serde(default)]
    pub diffs: Vec<QosSessionDiff>,
    #[serde(default)]
    pub truncated: bool,
    #[serde(default)]
    pub nodes: Vec<QosNodeStatus>,
    pub mode_report: QosModeReport,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosTraceCandidate {
    pub input: String,
    pub rule_id: Option<String>,
    #[serde(default)]
    pub limit_rule_id: Option<String>,
    pub value: serde_json::Value,
    #[serde(default)]
    pub applied: bool,
    pub note: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosTraceEntry {
    pub field: String,
    pub value: serde_json::Value,
    pub winner: String,
    #[serde(default)]
    pub candidates: Vec<QosTraceCandidate>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosResolution {
    #[serde(default)]
    pub effective: QosFields,
    pub tier: String,
    #[serde(default)]
    pub labels: Vec<String>,
    pub mode: String,
    pub valid_until: Option<String>,
    #[serde(default)]
    pub trace: Vec<QosTraceEntry>,
    #[serde(default)]
    pub matched_rule_ids: Vec<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosProfileEnvelope {
    pub profile: serde_json::Value,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct QosVersion {
    pub epoch: i64,
    pub hlc: i64,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosLayer {
    pub rid: String,
    pub ssrc: i64,
    pub granted_bps: i64,
    pub granted_framerate: i64,
    pub granted_pixels: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct QosSourceLimits {
    pub max_bitrate_bps: i64,
    pub max_framerate: i64,
    pub max_pixels: i64,
    pub max_long_edge: i64,
    pub max_layers: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct QosStrikes {
    pub pauses: i64,
    pub revokes: i64,
    pub reports: i64,
    pub expires_ms: i64,
    pub blocked_until_ms: Option<i64>,
}

impl QosStrikes {
    pub fn total(&self) -> i64 {
        self.pauses + self.revokes + self.reports
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosObserved {
    pub bps: i64,
    pub framerate: i64,
    pub verified_pixels: Option<i64>,
    pub grade: String,
    pub dropped_permille: i64,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosSource {
    pub source: String,
    pub codec: String,
    pub level: String,
    #[serde(default)]
    pub cause: Option<String>,
    #[serde(default)]
    pub premium: bool,
    #[serde(default)]
    pub opaque: bool,
    #[serde(default)]
    pub attested_over: bool,
    #[serde(default)]
    pub limits: QosSourceLimits,
    #[serde(default)]
    pub layers: Vec<QosLayer>,
    #[serde(default)]
    pub strikes: QosStrikes,
    #[serde(default)]
    pub observed: Option<QosObserved>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct QosAudio {
    pub mic_max_bitrate_bps: Option<i64>,
    pub screen_audio_max_bitrate_bps: Option<i64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosSession {
    pub server_id: String,
    #[serde(default)]
    pub region_id: String,
    pub room: String,
    pub guild_id: Option<String>,
    pub channel_id: Option<String>,
    #[serde(default)]
    pub dm: bool,
    pub user_id: String,
    pub connection_id: String,
    pub tier: String,
    pub class: i64,
    pub mode: String,
    #[serde(default)]
    pub labels: Vec<String>,
    pub version: QosVersion,
    pub digest: String,
    pub client_class: String,
    #[serde(default)]
    pub negotiated: bool,
    #[serde(default)]
    pub deny: i64,
    pub trust: String,
    #[serde(default)]
    pub audio: QosAudio,
    #[serde(default)]
    pub watching: i64,
    #[serde(default)]
    pub sources: Vec<QosSource>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosSessions {
    #[serde(default)]
    pub sessions: Vec<QosSession>,
    #[serde(default)]
    pub nodes: Vec<QosNodeStatus>,
    #[serde(default)]
    pub hidden_dm_sessions: i64,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosRoom {
    pub server_id: String,
    pub room: String,
    pub guild_id: Option<String>,
    pub channel_id: Option<String>,
    #[serde(default)]
    pub dm: bool,
    pub sessions: i64,
    pub users: i64,
    pub premium_streams: i64,
    pub highest_ladder_level: String,
    #[serde(default)]
    pub modes: Vec<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosRooms {
    #[serde(default)]
    pub rooms: Vec<QosRoom>,
    pub next_cursor: Option<String>,
    #[serde(default)]
    pub nodes: Vec<QosNodeStatus>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosPremiumStream {
    pub server_id: String,
    pub room: String,
    pub guild_id: Option<String>,
    pub channel_id: Option<String>,
    #[serde(default)]
    pub dm: bool,
    pub user_id: String,
    pub connection_id: String,
    pub tier: String,
    pub source: String,
    pub codec: String,
    #[serde(default)]
    pub premium: bool,
    pub granted_bps: i64,
    pub granted_framerate: i64,
    pub granted_pixels: i64,
    pub observed_bps: Option<i64>,
    pub observed_framerate: Option<i64>,
    pub observed_pixels: Option<i64>,
    pub size_grade: Option<String>,
    pub level: String,
    pub cause: Option<String>,
    #[serde(default)]
    pub strikes: QosStrikes,
    #[serde(default)]
    pub hold_until_ms: Option<i64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosPremiumStreams {
    #[serde(default)]
    pub streams: Vec<QosPremiumStream>,
    #[serde(default)]
    pub nodes: Vec<QosNodeStatus>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosActionResult {
    pub server_id: String,
    pub room: String,
    pub status: String,
    pub error: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosActionResults {
    #[serde(default)]
    pub results: Vec<QosActionResult>,
    #[serde(default)]
    pub nodes: Vec<QosNodeStatus>,
    #[serde(default)]
    pub hidden_dm_rooms: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct QosMeasured {
    pub bps: i64,
    pub fps: i64,
    pub pixels: Option<i64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosEvent {
    pub seq: i64,
    pub kind: String,
    pub room: String,
    pub user_id: String,
    pub source: String,
    #[serde(default)]
    pub from: Option<String>,
    #[serde(default)]
    pub to: Option<String>,
    pub reason: String,
    #[serde(default)]
    pub applied: bool,
    #[serde(default)]
    pub measured: QosMeasured,
    #[serde(default)]
    pub limits: BTreeMap<String, i64>,
    pub at: i64,
    pub server_id: String,
    pub scope_id: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosEvents {
    #[serde(default)]
    pub events: Vec<QosEvent>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct QosNodePolicy {
    #[serde(default)]
    pub version: Option<QosVersion>,
    pub mode: Option<String>,
    #[serde(default)]
    pub frozen: bool,
    pub egress_budget_bps: Option<i64>,
    pub ingress_budget_bps: Option<i64>,
    #[serde(default)]
    pub thresholds: BTreeMap<String, i64>,
    #[serde(default)]
    pub reserves: BTreeMap<String, i64>,
    pub protected_share_max: Option<i64>,
    pub attestation_streams_max: Option<i64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosNode {
    pub server_id: String,
    pub region_id: String,
    pub status: String,
    pub error: Option<String>,
    #[serde(default)]
    pub capabilities: Vec<String>,
    pub mode: Option<String>,
    #[serde(default)]
    pub env_mode: Option<String>,
    pub frozen_by: Option<String>,
    pub node_digest: Option<String>,
    #[serde(default)]
    pub applied_policy: Option<serde_json::Map<String, serde_json::Value>>,
    pub policy_in_step: Option<bool>,
    #[serde(default)]
    pub bounds: Option<serde_json::Map<String, serde_json::Value>>,
    #[serde(default)]
    pub rooms: Option<i64>,
    #[serde(default)]
    pub sessions_by_tier: BTreeMap<String, i64>,
    #[serde(default)]
    pub sessions_by_class: BTreeMap<String, i64>,
    #[serde(default)]
    pub sources_by_level: BTreeMap<String, i64>,
    #[serde(default)]
    pub last_event_seq: Option<i64>,
    #[serde(default)]
    pub drift_sessions: Option<i64>,
    #[serde(default)]
    pub drift_checked_at: Option<String>,
    #[serde(default)]
    pub policy: QosNodePolicy,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosNodes {
    #[serde(default)]
    pub nodes: Vec<QosNode>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosNodeEnvelope {
    pub node: QosNode,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosSummary {
    pub nodes_total: i64,
    pub nodes_reachable: i64,
    #[serde(default)]
    pub nodes_by_mode: BTreeMap<String, i64>,
    pub frozen_nodes: i64,
    pub local_freezes: i64,
    #[serde(default)]
    pub nodes_out_of_step: i64,
    #[serde(default)]
    pub sessions_by_tier: BTreeMap<String, i64>,
    #[serde(default)]
    pub sessions_by_class: BTreeMap<String, i64>,
    #[serde(default)]
    pub sources_by_level: BTreeMap<String, i64>,
    #[serde(default)]
    pub drift_sessions: i64,
    pub outbox_depth: Option<i64>,
    pub active_rules: i64,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QosReconcile {
    pub scope: String,
    pub queued: bool,
}
