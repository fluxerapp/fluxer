// SPDX-License-Identifier: AGPL-3.0-or-later

use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsNode {
    pub server_id: String,
    pub region_id: String,
    pub status: String,
    #[serde(default)]
    pub up: bool,
    #[serde(default)]
    pub self_draining: bool,
    pub admin_state: String,
    pub admin_state_reason: Option<String>,
    pub admin_state_by: Option<String>,
    pub admin_state_at: Option<String>,
    pub reported_state: Option<String>,
    pub migrate_mode: String,
    #[serde(default)]
    pub labels: Vec<String>,
    pub build: Option<String>,
    #[serde(default)]
    pub canary: bool,
    #[serde(default)]
    pub capabilities: Vec<String>,
    #[serde(default)]
    pub migrate_capable: bool,
    pub sessions: Option<i64>,
    #[serde(default)]
    pub sessions_max: Option<i64>,
    pub egress_bps: Option<i64>,
    pub egress_budget_bps: Option<i64>,
    pub utilisation_permille: Option<i64>,
    pub rooms: Option<i64>,
    pub spanned_rooms: Option<i64>,
    pub links: Option<i64>,
    pub reservations: Option<i64>,
    #[serde(default)]
    pub running_jobs: Vec<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsNodes {
    #[serde(default)]
    pub nodes: Vec<OpsNode>,
    #[serde(default)]
    pub moves_enabled: bool,
    #[serde(default)]
    pub api_ready: bool,
    #[serde(default)]
    pub lagging_api_pods: Vec<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct OpsMoves {
    pub moves_enabled: bool,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct OpsEvacuate {
    pub server_id: String,
    pub outcome: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct OpsNodeEnvelope {
    pub node: OpsNode,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsPlannedTarget {
    pub server_id: String,
    pub region_id: String,
    pub score: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsPlannedRoom {
    pub room: String,
    pub guild_id: Option<String>,
    #[serde(default)]
    pub dm: bool,
    pub source: String,
    pub source_region: String,
    pub kind: String,
    #[serde(default)]
    pub targets: Vec<OpsPlannedTarget>,
    pub participants: Option<i64>,
    #[serde(default)]
    pub hand_home: bool,
    #[serde(default)]
    pub seamless: i64,
    #[serde(default)]
    pub legacy: i64,
    #[serde(default)]
    pub egress_bps: i64,
    #[serde(default)]
    pub cross_region: bool,
    #[serde(default)]
    pub added_delay_ms: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsSkip {
    pub room: String,
    pub reason: String,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsWarning {
    pub code: String,
    pub room: Option<String>,
    pub message: String,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsTargetLoad {
    pub rooms: i64,
    pub sessions: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsClients {
    pub seamless: i64,
    pub legacy: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsPlan {
    #[serde(default)]
    pub rooms: Vec<OpsPlannedRoom>,
    #[serde(default)]
    pub skipped: Vec<OpsSkip>,
    #[serde(default)]
    pub hidden_dm_rooms: i64,
    #[serde(default)]
    pub warnings: Vec<OpsWarning>,
    #[serde(default)]
    pub per_target: BTreeMap<String, OpsTargetLoad>,
    #[serde(default)]
    pub clients: OpsClients,
    #[serde(default)]
    pub class_mix: BTreeMap<String, i64>,
    #[serde(default)]
    pub link_bps: i64,
    #[serde(default)]
    pub expected_seconds: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsCounters {
    pub rooms_total: i64,
    pub rooms_done: i64,
    pub rooms_failed: i64,
    pub rooms_skipped: i64,
    pub participants_moved: i64,
    pub legacy_moved: i64,
    pub fell_back: i64,
    pub fresh_groups: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsBreaker {
    pub reason: String,
    pub percent: f64,
    pub at: String,
    pub target: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsDrainSpec {
    pub server_id: String,
    pub region_id: String,
    pub mode: String,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsJob {
    pub job_id: String,
    pub kind: String,
    pub state: String,
    pub origin: String,
    pub actor_id: Option<String>,
    pub actor_cause: Option<String>,
    #[serde(default)]
    pub reason: String,
    pub action_id: Option<String>,
    pub granularity: String,
    #[serde(default)]
    pub selector_fields: BTreeMap<String, i64>,
    pub target: Option<serde_json::Value>,
    pub legacy: String,
    pub deadline_s: Option<i64>,
    pub drain: Option<OpsDrainSpec>,
    #[serde(default)]
    pub canary: bool,
    pub revert_of: Option<String>,
    pub counters: OpsCounters,
    pub breaker: Option<OpsBreaker>,
    pub deadline_at: Option<String>,
    pub created_at: String,
    pub updated_at: String,
    pub finished_at: Option<String>,
    pub version: i64,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct OpsJobEnvelope {
    pub job: OpsJob,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsJobResult {
    pub job: Option<OpsJob>,
    pub plan: Option<OpsPlan>,
    #[serde(default)]
    pub dry_run: bool,
    #[serde(default)]
    pub existing: bool,
    #[serde(default)]
    pub node: Option<OpsNode>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsJobs {
    #[serde(default)]
    pub jobs: Vec<OpsJob>,
    pub next_cursor: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsJobRoom {
    pub room: String,
    pub guild_id: Option<String>,
    pub channel_id: Option<String>,
    #[serde(default)]
    pub dm: bool,
    pub source: String,
    pub target: Option<String>,
    pub step: String,
    pub outcome: Option<String>,
    pub participants: Option<i64>,
    #[serde(default)]
    pub moved: i64,
    #[serde(default)]
    pub fell_back: i64,
    #[serde(default)]
    pub fresh_group: bool,
    pub abort_reason: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsJobRooms {
    pub job_id: String,
    pub selector: Option<serde_json::Value>,
    #[serde(default)]
    pub rooms: Vec<OpsJobRoom>,
    #[serde(default)]
    pub hidden_dm_rooms: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsPinSubject {
    pub kind: String,
    pub id: String,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsPin {
    pub rule_id: String,
    pub subject: OpsPinSubject,
    pub target: serde_json::Value,
    pub mode: String,
    pub note: Option<String>,
    pub expires_at: Option<String>,
    #[serde(default)]
    pub active: bool,
    pub created_by: Option<String>,
    pub updated_at: String,
    pub version: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsPins {
    #[serde(default)]
    pub pins: Vec<OpsPin>,
    #[serde(default)]
    pub hidden_dm_pins: i64,
    #[serde(default)]
    pub weights: BTreeMap<String, i64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct OpsPinEnvelope {
    pub pin: OpsPin,
    pub job: Option<OpsJob>,
    pub job_error: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsWeights {
    #[serde(default)]
    pub weights: BTreeMap<String, i64>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsPaceLimits {
    #[serde(default)]
    pub pace_limits: BTreeMap<String, i64>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsCanaryGuard {
    pub fell_back_permille: i64,
    pub failure_permille: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsCanaryConfig {
    pub build: String,
    #[serde(default)]
    pub nodes: Vec<String>,
    pub weight_percent: i64,
    #[serde(default)]
    pub fill_rooms: bool,
    pub guard: OpsCanaryGuard,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsCanaryNode {
    pub server_id: String,
    pub outcome: String,
    pub job_id: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsCanary {
    pub canary: Option<OpsCanaryConfig>,
    pub state: String,
    #[serde(default)]
    pub version: i64,
    pub by: Option<String>,
    pub at: Option<String>,
    pub cause: Option<String>,
    pub fill_job_id: Option<String>,
    #[serde(default)]
    pub nodes: Vec<OpsCanaryNode>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsAutobalanceConfig {
    pub enabled: bool,
    pub scope: Option<serde_json::Value>,
    pub band: Option<serde_json::Value>,
    pub interval_s: i64,
    pub max_moves: Option<i64>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct OpsAutobalance {
    pub autobalance: Option<OpsAutobalanceConfig>,
    #[serde(default)]
    pub version: i64,
    pub by: Option<String>,
    pub at: Option<String>,
    pub last_job_id: Option<String>,
    #[serde(default)]
    pub pace_limits: BTreeMap<String, i64>,
}
