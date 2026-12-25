// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use base64::Engine;
use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use fluxer_voice_protocol::qos::{QosClaim, QosVersion};
use futures::future::join_all;
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

use crate::channel::api::{ChannelCommand, ChannelError, ChannelHandle, RoomId};
use crate::channel::qos::{QosCommand, QosLiveAction, SessionDigest, SessionFilter, SessionView};
use crate::control::view::{ControlRooms, ROOM_REPLY_TIMEOUT, valid_room};
use crate::qos::events::{EVENTS_PAGE_MAX, EventPage};
use crate::qos::mode::{Level, QosMode};
use crate::qos::policy::{CapBounds, Digest, RoomPolicy, SourceLimits, Tier, Version};
use crate::qos::{
    GuardOverrides, LadderOverrides, NodeApplied, NodeBounds, NodePolicy, NodeQos, QOS_CAPABILITY,
};
use crate::signalling::session::{canonical_snowflake, valid_connection_id};

pub const APPLY_ITEMS_MAX: usize = 256;
pub const SESSIONS_PAGE_MAX: usize = 200;
pub const SESSIONS_PAGE_DEFAULT: usize = 50;
pub const DIGESTS_USERS_MAX: usize = 1024;
const SESSIONS_ROOMS_PER_ROUND: usize = 32;

#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
pub enum QosFailure {
    #[error("the request body is invalid")]
    BadRequest,
    #[error("a room did not answer")]
    Unavailable,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ApplyBody {
    pub items: Vec<ApplyItem>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ApplyItem {
    pub room: String,
    pub user_id: String,
    #[serde(default)]
    pub conn: Option<String>,
    pub qos: Value,
    #[serde(default)]
    pub caps: Option<ApplyCaps>,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct ApplyCapFields {
    #[serde(default)]
    pub b: Option<u64>,
    #[serde(default)]
    pub f: Option<u32>,
    #[serde(default)]
    pub p: Option<u64>,
    #[serde(default)]
    pub e: Option<u32>,
    #[serde(default)]
    pub l: Option<u8>,
}

impl ApplyCapFields {
    fn bound(self) -> SourceLimits {
        let open = SourceLimits::UNBOUNDED;
        SourceLimits {
            max_bitrate_bps: self.b.unwrap_or(open.max_bitrate_bps),
            max_framerate: self.f.unwrap_or(open.max_framerate),
            max_pixels: self.p.unwrap_or(open.max_pixels),
            max_long_edge: self.e.unwrap_or(open.max_long_edge),
            max_layers: self.l.unwrap_or(open.max_layers),
        }
    }
}

#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct ApplyCaps {
    #[serde(default)]
    pub s: ApplyCapFields,
    #[serde(default)]
    pub k: ApplyCapFields,
}

impl ApplyCaps {
    pub fn bounds(self) -> CapBounds {
        CapBounds {
            screen: self.s.bound(),
            camera: self.k.bound(),
        }
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SetRoomBody {
    pub room: String,
    pub rv: QosVersion,
    #[serde(default)]
    pub video_ceiling_bps: Option<u64>,
    #[serde(default)]
    pub egress_budget_bps: Option<u64>,
    #[serde(default)]
    pub ingress_budget_bps: Option<u64>,
    #[serde(default)]
    pub mode: Option<String>,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct Reserves {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ingress_percent: Option<u8>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub session_percent: Option<u8>,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct LadderBody {
    #[serde(default)]
    pub pace_permille: Option<u32>,
    #[serde(default)]
    pub police_permille: Option<u32>,
    #[serde(default)]
    pub gross_permille: Option<u32>,
    #[serde(default)]
    pub grace_camera_ms: Option<u64>,
    #[serde(default)]
    pub grace_screen_ms: Option<u64>,
    #[serde(default)]
    pub grace_native_screen_ms: Option<u64>,
    #[serde(default)]
    pub revoke_cooldown_ms: Option<u64>,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct GuardBody {
    #[serde(default)]
    pub start_below_top_percent: Option<u8>,
    #[serde(default)]
    pub over_budget_percent: Option<u8>,
    #[serde(default)]
    pub recovery_below_percent: Option<u8>,
    #[serde(default)]
    pub refusal_lift_below_percent: Option<u8>,
    #[serde(default)]
    pub room_screen_share_percent: Option<u8>,
    #[serde(default)]
    pub room_screen_recovery_below_percent: Option<u8>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SetNodeBody {
    pub nv: QosVersion,
    #[serde(default)]
    pub mode: Option<String>,
    #[serde(default)]
    pub freeze: Option<bool>,
    #[serde(default)]
    pub egress_budget_bps: Option<u64>,
    #[serde(default)]
    pub ingress_budget_bps: Option<u64>,
    #[serde(default)]
    pub thresholds: Option<LadderBody>,
    #[serde(default)]
    pub protected_share_max: Option<u8>,
    #[serde(default)]
    pub reserves: Option<Reserves>,
    #[serde(default)]
    pub attestation_streams_max: Option<u32>,
    #[serde(default)]
    pub ladder: Option<LadderBody>,
    #[serde(default)]
    pub guard: Option<GuardBody>,
}

#[derive(Deserialize, Default)]
#[serde(deny_unknown_fields)]
pub struct SessionsBody {
    #[serde(default)]
    pub room: Option<String>,
    #[serde(default)]
    pub guild_prefix: Option<String>,
    #[serde(default)]
    pub user_id: Option<String>,
    #[serde(default)]
    pub tier: Option<String>,
    #[serde(default)]
    pub min_class: Option<u8>,
    #[serde(default)]
    pub include_dm: bool,
    #[serde(default)]
    pub cursor: Option<String>,
    #[serde(default)]
    pub limit: Option<usize>,
}

#[derive(Deserialize, Default)]
#[serde(deny_unknown_fields)]
pub struct DigestsBody {
    pub rooms: Vec<DigestsRoom>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DigestsRoom {
    pub room: String,
    pub user_ids: Vec<String>,
}

#[derive(Deserialize, Default)]
#[serde(deny_unknown_fields)]
pub struct EventsBody {
    #[serde(default)]
    pub since_seq: Option<u64>,
    #[serde(default)]
    pub limit: Option<usize>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ActionBody {
    pub action_id: String,
    pub room: String,
    pub user_id: String,
    pub action: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct ApplyResult {
    pub room: String,
    pub user_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub conn: Option<String>,
    pub outcome: &'static str,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub digests: Vec<Digest>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct DigestRow {
    pub room: String,
    pub user_id: String,
    pub connection_id: String,
    pub digest: Digest,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize)]
pub struct DigestsPage {
    pub sessions: Vec<DigestRow>,
    pub unreachable: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct SessionsPage {
    pub sessions: Vec<SessionView>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub next_cursor: Option<String>,
    pub unreachable: usize,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct QosPing {
    pub mode: QosMode,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub frozen_by: Option<&'static str>,
    pub node_digest: String,
    pub bounds: NodeBounds,
    pub sessions_by_tier: BTreeMap<&'static str, u64>,
    pub sessions_by_class: BTreeMap<String, u64>,
}

pub struct QosDesk {
    qos: Arc<NodeQos>,
    rooms: Arc<dyn ControlRooms>,
    clock: fn() -> u64,
}

fn version(version: QosVersion) -> Version {
    Version {
        epoch: version.epoch(),
        hlc: version.hlc(),
    }
}

fn mode(raw: Option<&str>) -> Result<Option<QosMode>, QosFailure> {
    raw.map(|raw| QosMode::parse(raw).ok_or(QosFailure::BadRequest))
        .transpose()
}

fn user(raw: &str) -> Result<u64, QosFailure> {
    if !canonical_snowflake(raw) {
        return Err(QosFailure::BadRequest);
    }
    raw.parse().map_err(|_| QosFailure::BadRequest)
}

fn room(raw: &str) -> Result<RoomId, QosFailure> {
    if !valid_room(raw) {
        return Err(QosFailure::BadRequest);
    }
    Ok(RoomId(raw.to_owned()))
}

fn guard(body: GuardBody) -> GuardOverrides {
    GuardOverrides {
        start_below_top_percent: body.start_below_top_percent,
        over_budget_percent: body.over_budget_percent,
        recovery_below_percent: body.recovery_below_percent,
        refusal_lift_below_percent: body.refusal_lift_below_percent,
        room_screen_share_percent: body.room_screen_share_percent,
        room_screen_recovery_below_percent: body.room_screen_recovery_below_percent,
    }
}

fn ladder(body: LadderBody) -> LadderOverrides {
    LadderOverrides {
        pace_permille: body.pace_permille,
        police_permille: body.police_permille,
        gross_permille: body.gross_permille,
        grace_camera_ms: body.grace_camera_ms,
        grace_screen_ms: body.grace_screen_ms,
        grace_native_screen_ms: body.grace_native_screen_ms,
        revoke_cooldown_ms: body.revoke_cooldown_ms,
    }
}

fn selects(name: &str, room: Option<&str>, guild: Option<&str>, include_dm: bool) -> bool {
    room.is_none_or(|room| room == name)
        && guild.is_none_or(|guild| name.starts_with(&format!("guild_{guild}_")))
        && (include_dm || !name.starts_with("dm_channel_"))
}

fn cursor_of(view: &SessionView) -> String {
    URL_SAFE_NO_PAD.encode(format!(
        "{}\0{}\0{}",
        view.room, view.user_id, view.connection_id
    ))
}

fn sort_key(view: &SessionView) -> (String, String, String) {
    (
        view.room.clone(),
        view.user_id.clone(),
        view.connection_id.clone(),
    )
}

fn decode_cursor(cursor: &str) -> Result<(String, String, String), QosFailure> {
    let bytes = URL_SAFE_NO_PAD
        .decode(cursor)
        .map_err(|_| QosFailure::BadRequest)?;
    let text = String::from_utf8(bytes).map_err(|_| QosFailure::BadRequest)?;
    let mut parts = text.split('\0');
    match (parts.next(), parts.next(), parts.next(), parts.next()) {
        (Some(room), Some(user), Some(conn), None) => {
            Ok((room.to_owned(), user.to_owned(), conn.to_owned()))
        }
        _ => Err(QosFailure::BadRequest),
    }
}

async fn ask<T>(
    handle: &ChannelHandle,
    command: impl FnOnce(tokio::sync::oneshot::Sender<T>) -> QosCommand,
) -> Result<Option<T>, QosFailure> {
    match handle
        .call(
            |reply| ChannelCommand::Qos(command(reply)),
            ROOM_REPLY_TIMEOUT,
        )
        .await
    {
        Ok(value) => Ok(Some(value)),
        Err(ChannelError::Closed) => Ok(None),
        Err(_) => Err(QosFailure::Unavailable),
    }
}

impl QosDesk {
    pub fn new(qos: Arc<NodeQos>, rooms: Arc<dyn ControlRooms>, clock: fn() -> u64) -> Self {
        Self { qos, rooms, clock }
    }

    pub fn qos(&self) -> &Arc<NodeQos> {
        &self.qos
    }

    pub async fn apply(&self, body: ApplyBody) -> Result<Vec<ApplyResult>, QosFailure> {
        if body.items.len() > APPLY_ITEMS_MAX {
            return Err(QosFailure::BadRequest);
        }
        let mut parsed = Vec::with_capacity(body.items.len());
        for item in body.items {
            let room = room(&item.room)?;
            let user_id = user(&item.user_id)?;
            if item
                .conn
                .as_deref()
                .is_some_and(|conn| !valid_connection_id(conn))
            {
                return Err(QosFailure::BadRequest);
            }
            let claim = QosClaim::from_value(&item.qos).map_err(|_| QosFailure::BadRequest)?;
            let caps = item.caps.map(ApplyCaps::bounds);
            parsed.push((room, item.user_id, user_id, item.conn, claim, caps));
        }
        let now = (self.clock)();
        let mut results = Vec::with_capacity(parsed.len());
        for (room, raw_user, user_id, conn, claim, caps) in parsed {
            let recorded =
                self.qos
                    .record_pending(&room.0, user_id, conn.as_deref(), claim.clone(), now);
            let mut digests = Vec::new();
            if let Some(handle) = self.rooms.find(&room) {
                let connection_id = conn.clone();
                let boxed = Box::new(claim);
                digests = ask(&handle, |reply| QosCommand::Apply {
                    user_id,
                    connection_id,
                    claim: boxed,
                    caps,
                    reply,
                })
                .await?
                .unwrap_or_default();
            }
            let outcome = match (digests.len(), recorded) {
                (0, true) => {
                    self.qos
                        .metrics()
                        .policy_apply("session", "control", "pending");
                    "pending"
                }
                (0, false) => "full",
                _ => "applied",
            };
            results.push(ApplyResult {
                room: room.0,
                user_id: raw_user,
                conn,
                outcome,
                digests,
            });
        }
        Ok(results)
    }

    pub async fn digests(&self, body: DigestsBody) -> Result<DigestsPage, QosFailure> {
        let mut wanted: BTreeMap<String, BTreeSet<u64>> = BTreeMap::new();
        let mut asked = 0usize;
        for entry in body.rooms {
            let room = room(&entry.room)?;
            asked = asked.saturating_add(entry.user_ids.len());
            if asked > DIGESTS_USERS_MAX {
                return Err(QosFailure::BadRequest);
            }
            let users = wanted.entry(room.0).or_default();
            for raw in &entry.user_ids {
                users.insert(user(raw)?);
            }
        }
        let targets: Vec<(ChannelHandle, BTreeSet<u64>)> = wanted
            .into_iter()
            .filter(|(_, users)| !users.is_empty())
            .filter_map(|(room, users)| {
                self.rooms.find(&RoomId(room)).map(|handle| (handle, users))
            })
            .collect();
        let mut page = DigestsPage::default();
        for round in targets.chunks(SESSIONS_ROOMS_PER_ROUND) {
            let answers = join_all(round.iter().map(|(handle, users)| {
                let users = users.clone();
                async move { ask(handle, |reply| QosCommand::Digests { users, reply }).await }
            }))
            .await;
            for ((handle, _), answer) in round.iter().zip(answers) {
                match answer {
                    Ok(Some(digests)) => page.sessions.extend(digests.into_iter().map(
                        |SessionDigest {
                             user_id,
                             connection_id,
                             digest,
                         }| DigestRow {
                            room: handle.room().0.clone(),
                            user_id: user_id.to_string(),
                            connection_id,
                            digest,
                        },
                    )),
                    Ok(None) => {}
                    Err(_) => page.unreachable.push(handle.room().0.clone()),
                }
            }
        }
        Ok(page)
    }

    pub async fn set_room(&self, body: SetRoomBody) -> Result<Value, QosFailure> {
        let room = room(&body.room)?;
        let policy = RoomPolicy {
            version: version(body.rv),
            video_ceiling_bps: body.video_ceiling_bps,
            egress_budget_bps: body.egress_budget_bps,
            ingress_budget_bps: body.ingress_budget_bps,
            mode: mode(body.mode.as_deref())?,
        };
        let Some(handle) = self.rooms.find(&room) else {
            return Ok(json!({"hosted": false, "applied": false}));
        };
        let applied = ask(&handle, |reply| QosCommand::SetRoom { policy, reply })
            .await?
            .unwrap_or(false);
        Ok(json!({"hosted": true, "applied": applied}))
    }

    pub async fn set_node(&self, body: SetNodeBody) -> Result<Value, QosFailure> {
        let reserves = body.reserves.unwrap_or_default();
        let thresholds = body.thresholds.unwrap_or_default();
        let timings = body.ladder.unwrap_or_default();
        let merged = LadderBody {
            pace_permille: timings.pace_permille.or(thresholds.pace_permille),
            police_permille: timings.police_permille.or(thresholds.police_permille),
            gross_permille: timings.gross_permille.or(thresholds.gross_permille),
            grace_camera_ms: timings.grace_camera_ms.or(thresholds.grace_camera_ms),
            grace_screen_ms: timings.grace_screen_ms.or(thresholds.grace_screen_ms),
            grace_native_screen_ms: timings
                .grace_native_screen_ms
                .or(thresholds.grace_native_screen_ms),
            revoke_cooldown_ms: timings.revoke_cooldown_ms.or(thresholds.revoke_cooldown_ms),
        };
        let policy = NodePolicy {
            version: version(body.nv),
            mode: mode(body.mode.as_deref())?,
            freeze: body.freeze.unwrap_or(false),
            egress_budget_bps: body.egress_budget_bps,
            ingress_budget_bps: body.ingress_budget_bps,
            protected_share_max_percent: body.protected_share_max,
            ingress_reserve_percent: reserves.ingress_percent,
            session_reserve_percent: reserves.session_percent,
            attestation_streams_max: body.attestation_streams_max,
            ladder: ladder(merged),
            guard: guard(body.guard.unwrap_or_default()),
        };
        let applied = self.qos.set_node(policy);
        let (applied, policy) = match applied {
            NodeApplied::Applied(policy) => (true, policy),
            NodeApplied::Older(policy) => (false, policy),
        };
        if applied {
            self.refresh();
        }
        Ok(json!({
            "applied": applied,
            "policy": policy,
            "node_digest": self.qos.node_digest().hex(),
            "bounds": self.qos.bounds(),
            "frozen_by": self.qos.frozen_by().map(|frozen| frozen.label()),
        }))
    }

    pub fn refresh(&self) {
        for handle in self.rooms.hosted() {
            handle.post(ChannelCommand::Qos(QosCommand::Refresh));
        }
    }

    pub async fn sessions(&self, body: SessionsBody) -> Result<SessionsPage, QosFailure> {
        let limit = body
            .limit
            .unwrap_or(SESSIONS_PAGE_DEFAULT)
            .clamp(1, SESSIONS_PAGE_MAX);
        let user_id = body.user_id.as_deref().map(user).transpose()?;
        let tier = body
            .tier
            .as_deref()
            .map(|tier| Tier::parse(tier).ok_or(QosFailure::BadRequest))
            .transpose()?;
        if let Some(room) = body.room.as_deref() {
            self::room(room)?;
        }
        if body
            .guild_prefix
            .as_deref()
            .is_some_and(|prefix| !canonical_snowflake(prefix))
        {
            return Err(QosFailure::BadRequest);
        }
        let after = body.cursor.as_deref().map(decode_cursor).transpose()?;
        let filter = SessionFilter {
            user_id,
            tier,
            min_class: body.min_class,
            after: None,
            limit: Some(limit + 1),
        };
        let mut handles: Vec<ChannelHandle> = self
            .rooms
            .hosted()
            .into_iter()
            .filter(|handle| {
                selects(
                    &handle.room().0,
                    body.room.as_deref(),
                    body.guild_prefix.as_deref(),
                    body.include_dm,
                ) && after
                    .as_ref()
                    .is_none_or(|(room, _, _)| handle.room().0.as_str() >= room.as_str())
            })
            .collect();
        handles.sort_by(|left, right| left.room().0.cmp(&right.room().0));
        let mut unreachable = 0;
        let mut sessions: Vec<SessionView> = Vec::new();
        for round in handles.chunks(SESSIONS_ROOMS_PER_ROUND) {
            if sessions.len() > limit {
                break;
            }
            let answers = join_all(round.iter().map(|handle| {
                let mut filter = filter.clone();
                filter.after = after
                    .as_ref()
                    .filter(|(room, _, _)| handle.room().0 == *room)
                    .map(|(_, user, conn)| (user.clone(), conn.clone()));
                async move { ask(handle, |reply| QosCommand::Sessions { filter, reply }).await }
            }))
            .await;
            for answer in answers {
                match answer {
                    Ok(Some(views)) => sessions.extend(views),
                    Ok(None) => {}
                    Err(_) => unreachable += 1,
                }
            }
        }
        sessions.sort_by_key(sort_key);
        let next_cursor = (sessions.len() > limit).then(|| cursor_of(&sessions[limit - 1]));
        sessions.truncate(limit);
        Ok(SessionsPage {
            sessions,
            next_cursor,
            unreachable,
        })
    }

    pub fn events(&self, body: EventsBody) -> EventPage {
        self.qos.events_since(
            body.since_seq.unwrap_or(0),
            body.limit.unwrap_or(EVENTS_PAGE_MAX).min(EVENTS_PAGE_MAX),
        )
    }

    pub async fn action(&self, body: ActionBody) -> Result<Value, QosFailure> {
        let room = room(&body.room)?;
        let user_id = user(&body.user_id)?;
        let action = match body.action.as_str() {
            "reset_strikes" => QosLiveAction::ResetStrikes,
            "clear_ladder" => QosLiveAction::ClearLadder,
            _ => return Err(QosFailure::BadRequest),
        };
        if body.action_id.is_empty() || body.action_id.len() > 128 {
            return Err(QosFailure::BadRequest);
        }
        if !self.qos.first_action(&body.action_id) {
            return Ok(json!({"duplicate": true, "sessions": 0}));
        }
        match action {
            QosLiveAction::ResetStrikes => self.qos.reset_strikes(user_id, &room.0),
            QosLiveAction::ClearLadder => self.qos.lift_blocks(user_id, &room.0),
        };
        let mut sessions = 0;
        if let Some(handle) = self.rooms.find(&room) {
            match ask(&handle, |reply| QosCommand::Action {
                user_id,
                action,
                reply,
            })
            .await
            {
                Ok(answer) => sessions = answer.unwrap_or(0),
                Err(failure) => {
                    self.qos.forget_action(&body.action_id);
                    return Err(failure);
                }
            }
        }
        Ok(json!({"duplicate": false, "sessions": sessions}))
    }

    pub fn ping(&self) -> QosPing {
        let metrics = self.qos.metrics();
        let sessions_by_tier = Tier::ALL
            .into_iter()
            .map(|tier| {
                (
                    tier.label(),
                    (0..=4)
                        .map(|class| metrics.sessions(tier.label(), class))
                        .sum(),
                )
            })
            .collect();
        let sessions_by_class = (0..=4u8)
            .map(|class| {
                (
                    class.to_string(),
                    Tier::ALL
                        .into_iter()
                        .map(|tier| metrics.sessions(tier.label(), class))
                        .sum(),
                )
            })
            .collect();
        let view = self.qos.node_view();
        QosPing {
            mode: view.mode,
            frozen_by: view.frozen_by,
            node_digest: self.qos.node_digest().hex(),
            bounds: *self.qos.bounds(),
            sessions_by_tier,
            sessions_by_class,
        }
    }

    pub fn summary(&self) -> Value {
        let ping = self.ping();
        let metrics = self.qos.metrics();
        let by_level: BTreeMap<&'static str, u64> = Level::ALL
            .into_iter()
            .map(|level| (level.label(), metrics.ladder_sources(level.label())))
            .filter(|(_, count)| *count > 0)
            .collect();
        json!({
            "capabilities": [QOS_CAPABILITY],
            "mode": ping.mode,
            "env_mode": self.qos.env_mode(),
            "frozen_by": ping.frozen_by,
            "node_digest": ping.node_digest,
            "node_policy": self.qos.node_policy(),
            "bounds": ping.bounds,
            "sessions_by_tier": ping.sessions_by_tier,
            "sessions_by_class": ping.sessions_by_class,
            "sources_by_level": by_level,
            "rooms": self.rooms.hosted().len(),
            "last_event_seq": self.qos.last_event_seq(),
        })
    }

    pub fn freeze(&self) -> bool {
        let changed = self.qos.freeze_local();
        tracing::warn!(
            event = "voice_qos_local_freeze",
            changed,
            "voice qos frozen from the local admin bind"
        );
        changed
    }

    pub fn unfreeze(&self) -> bool {
        let changed = self.qos.unfreeze_local();
        tracing::warn!(
            event = "voice_qos_local_unfreeze",
            changed,
            "voice qos unfrozen from the local admin bind"
        );
        changed
    }
}
