// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::Value;

use super::steps::ParticipantPhase;
use super::wire::{MoveReason, VOICE_MOVE_DEADLINE_MS_MAX};
use super::{
    MigrateWireError, VOICE_MIGRATE_HPKE_PUBLIC_KEY_BYTES, base64url, check, is_false,
    voice_migrate_certificate_hashes_valid, voice_migrate_conn_valid, voice_migrate_endpoint_valid,
    voice_migrate_gateway_endpoint_valid, voice_migrate_id_valid, voice_migrate_region_id_valid,
    voice_migrate_room_valid, voice_migrate_server_id_valid, voice_migrate_user_id_valid,
};
use crate::qos::{QosVersion, wire_enum};
use crate::signalling::{VOICE_IDENTIFY_TOKEN_BYTES_MAX, VoiceMediaSource};

pub const MIG_INVENTORY_LIMIT_MAX: u16 = 200;
pub const MIG_EVENTS_LIMIT_MAX: u16 = 500;
pub const MIG_PARTICIPANTS_BATCH_MAX: usize = 64;
pub const MIG_LEASE_MS: u32 = 6_000;
pub const MIG_LEASE_RENEW_MS: u32 = 2_000;
pub const MIG_LEASE_ROOMS_MAX: usize = 4_096;
pub const MIG_LINK_TTL_S_MAX: u32 = 86_400;
pub const MIG_PREPARE_EXPIRES_MS_MAX: u32 = 60_000;
pub const MIG_HANDOFF_HOLD_MS: u32 = 2_000;
pub const MIG_SATELLITE_IDLE_DETACH_MS: u32 = 10_000;

wire_enum!(AdminState {
    Active => "active",
    Cordoned => "cordoned",
    Draining => "draining",
    Drained => "drained",
    Maintenance => "maintenance",
});

impl AdminState {
    pub const fn places_new_rooms(self) -> bool {
        matches!(self, Self::Active)
    }

    pub const fn accepts_moves(self) -> bool {
        matches!(self, Self::Active)
    }
}

wire_enum!(MigrateMode {
    Off => "off",
    Manual => "manual",
    Auto => "auto",
});

wire_enum!(RoomRole {
    Home => "home",
    Satellite => "satellite",
    Preparing => "preparing",
});

wire_enum!(MoveMode {
    Seamless => "seamless",
    Legacy => "legacy",
});

wire_enum!(PromoteCause {
    Handoff => "handoff",
    Rescue => "rescue",
    Settle => "settle",
});

wire_enum!(AbortReason {
    Cancelled => "cancelled",
    TargetFailed => "target_failed",
    SourceFailed => "source_failed",
    Deadline => "deadline",
    Preempted => "preempted",
    Operator => "operator",
});

wire_enum!(ParticipantOutcome {
    Started => "started",
    LegacyQueued => "legacy_queued",
    NotOwner => "not_owner",
    Unknown => "unknown",
    InFlight => "in_flight",
    DaveBehind => "dave_behind",
});

wire_enum!(StandbyOutcome {
    Held => "held",
    NotOwner => "not_owner",
    Legacy => "legacy",
    Expired => "expired",
    Unknown => "unknown",
});

wire_enum!(LeaseOutcome {
    Renewed => "renewed",
    NotHome => "not_home",
    StaleEpoch => "stale_epoch",
});

wire_enum!(LinkState {
    Connecting => "connecting",
    Up => "up",
    Relinking => "relinking",
    Lapsed => "lapsed",
    Closed => "closed",
});

wire_enum!(MigEventKind {
    OwnerChange => "owner_change",
    Outcome => "outcome",
    Handoff => "handoff",
    Promotion => "promotion",
    Hold => "hold",
    Lagging => "lagging",
    LinkState => "link_state",
    Fallback => "fallback",
    SsrcClash => "ssrc_clash",
});

pub fn mig_decode<T: DeserializeOwned + MigBody>(value: &Value) -> Result<T, MigrateWireError> {
    let body: T = serde_json::from_value(value.clone()).map_err(MigrateWireError::malformed)?;
    body.validate()?;
    Ok(body)
}

pub fn mig_encode<T: Serialize>(body: &T) -> Value {
    serde_json::to_value(body).expect("a migration control body always serialises")
}

pub trait MigBody {
    fn validate(&self) -> Result<(), MigrateWireError>;
}

fn optional_move_id(move_id: Option<&str>) -> Result<(), MigrateWireError> {
    check(move_id.is_none_or(voice_migrate_id_valid), "move_id")
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigNodeState {
    pub nv: QosVersion,
    pub admin_state: AdminState,
    pub migrate_mode: MigrateMode,
}

impl MigBody for MigNodeState {
    fn validate(&self) -> Result<(), MigrateWireError> {
        Ok(())
    }
}

#[derive(Clone, Debug, Default, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigInventory {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cursor: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub limit: Option<u16>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub room: Option<String>,
}

impl MigBody for MigInventory {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(
            self.limit
                .is_none_or(|limit| (1..=MIG_INVENTORY_LIMIT_MAX).contains(&limit)),
            "limit",
        )?;
        check(
            self.room.as_deref().is_none_or(voice_migrate_room_valid),
            "room",
        )?;
        check(
            self.cursor
                .as_deref()
                .is_none_or(|cursor| !cursor.is_empty() && cursor.len() <= 512),
            "cursor",
        )
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigRoomInventory {
    pub room: String,
    pub role: RoomRole,
    pub topology_epoch: u64,
    pub home_epoch: u64,
    pub sessions: BTreeMap<MoveMode, u32>,
    pub native_desktop_sessions: u32,
    pub publishers: BTreeMap<SourceKey, u32>,
    pub ingress_bps: u64,
    pub egress_bps: u64,
    pub classes: BTreeMap<String, u32>,
    pub links: u8,
    pub dave_epoch: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub dave_round: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub move_id: Option<String>,
    pub owner_digest: String,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub ssrcs: Vec<u32>,
}

wire_enum!(SourceKey {
    Microphone => "microphone",
    Camera => "camera",
    Screen => "screen",
    ScreenAudio => "screen_audio",
});

impl SourceKey {
    pub const fn for_video(source: VoiceMediaSource) -> Self {
        match source {
            VoiceMediaSource::Camera => Self::Camera,
            VoiceMediaSource::Screen => Self::Screen,
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigInventoryPage {
    pub rooms: Vec<MigRoomInventory>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub next_cursor: Option<String>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LinkPeer {
    pub server_id: String,
    pub address: String,
    pub certificate_hashes: Vec<String>,
}

impl LinkPeer {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(
            voice_migrate_server_id_valid(&self.server_id),
            "peer.server_id",
        )?;
        check(voice_migrate_endpoint_valid(&self.address), "peer.address")?;
        check(
            !self.certificate_hashes.is_empty()
                && voice_migrate_certificate_hashes_valid(&self.certificate_hashes),
            "peer.certificate_hashes",
        )
    }
}

#[derive(Clone, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LinkGrant {
    #[serde(with = "base64url")]
    pub secret: [u8; 32],
    pub generation: u64,
    pub peer: LinkPeer,
    pub ttl_s: u32,
}

impl std::fmt::Debug for LinkGrant {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkGrant")
            .field("generation", &self.generation)
            .field("peer", &self.peer)
            .field("ttl_s", &self.ttl_s)
            .finish_non_exhaustive()
    }
}

impl PartialEq for LinkGrant {
    fn eq(&self, other: &Self) -> bool {
        let secret: bool =
            subtle::ConstantTimeEq::ct_eq(&self.secret[..], &other.secret[..]).into();
        secret
            && self.generation == other.generation
            && self.peer == other.peer
            && self.ttl_s == other.ttl_s
    }
}

impl Eq for LinkGrant {}

impl Drop for LinkGrant {
    fn drop(&mut self) {
        zeroize::Zeroize::zeroize(&mut self.secret);
    }
}

impl LinkGrant {
    fn validate(&self) -> Result<(), MigrateWireError> {
        self.peer.validate()?;
        check(self.generation >= 1, "link.generation")?;
        check(self.secret != [0; 32], "link.secret")?;
        check((1..=MIG_LINK_TTL_S_MAX).contains(&self.ttl_s), "link.ttl_s")
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Reservation {
    pub sessions: u32,
    pub ingress_bps: u64,
    pub egress_bps: u64,
}

impl Reservation {
    pub const NONE: Self = Self {
        sessions: 0,
        ingress_bps: 0,
        egress_bps: 0,
    };
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigPrepare {
    pub move_id: String,
    pub room: String,
    pub topology_epoch: u64,
    pub source: String,
    pub link: LinkGrant,
    pub reservation: Reservation,
    pub expires_in_ms: u32,
    pub fence: u64,
    pub ssrcs: Vec<u32>,
    #[serde(default, skip_serializing_if = "is_false")]
    pub cross: bool,
}

impl MigBody for MigPrepare {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_id_valid(&self.move_id), "move_id")?;
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(voice_migrate_server_id_valid(&self.source), "source")?;
        self.link.validate()?;
        check(
            (1..=MIG_PREPARE_EXPIRES_MS_MAX).contains(&self.expires_in_ms),
            "expires_in_ms",
        )?;
        check(self.ssrcs.iter().all(|ssrc| *ssrc != 0), "ssrcs")?;
        check(
            !self.cross || (self.ssrcs.is_empty() && self.reservation == Reservation::NONE),
            "cross",
        )?;
        check(self.fence >= 1, "fence")
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigPrepared {
    #[serde(with = "base64url")]
    pub hpke_public_key: [u8; VOICE_MIGRATE_HPKE_PUBLIC_KEY_BYTES],
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigLink {
    pub move_id: String,
    pub room: String,
    pub topology_epoch: u64,
    pub home_epoch: u64,
    pub link: LinkGrant,
    #[serde(with = "base64url")]
    pub target_hpke_pub: [u8; VOICE_MIGRATE_HPKE_PUBLIC_KEY_BYTES],
    pub fence: u64,
    #[serde(default, skip_serializing_if = "is_false")]
    pub cross: bool,
}

impl MigBody for MigPrepared {
    fn validate(&self) -> Result<(), MigrateWireError> {
        Ok(())
    }
}

impl MigBody for MigLink {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_id_valid(&self.move_id), "move_id")?;
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(self.home_epoch >= 1, "home_epoch")?;
        self.link.validate()?;
        check(self.fence >= 1, "fence")
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigSpanReady {
    pub topology_epoch: u64,
    pub snapshot_schema: u16,
    pub snapshot_bytes: u64,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigHandoff {
    pub move_id: String,
    pub room: String,
    pub to: String,
    pub home_epoch: u64,
    pub topology_epoch: u64,
    pub fence: u64,
}

impl MigBody for MigHandoff {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_id_valid(&self.move_id), "move_id")?;
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(voice_migrate_server_id_valid(&self.to), "to")?;
        check(self.fence >= 1, "fence")
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigHandedOff {
    pub handoff_seq: u64,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigDemote {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub move_id: Option<String>,
    pub room: String,
    pub home_epoch: u64,
    pub topology_epoch: u64,
    pub fence: u64,
}

impl MigBody for MigDemote {
    fn validate(&self) -> Result<(), MigrateWireError> {
        optional_move_id(self.move_id.as_deref())?;
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(self.home_epoch >= 1, "home_epoch")?;
        check(self.fence >= 1, "fence")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigPromote {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub move_id: Option<String>,
    pub room: String,
    pub home_epoch: u64,
    pub topology_epoch: u64,
    pub cause: PromoteCause,
    pub fence: u64,
}

impl MigBody for MigPromote {
    fn validate(&self) -> Result<(), MigrateWireError> {
        optional_move_id(self.move_id.as_deref())?;
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(self.home_epoch >= 1, "home_epoch")?;
        check(
            (self.cause == PromoteCause::Handoff) == self.move_id.is_some(),
            "move_id",
        )?;
        check(self.fence >= 1, "fence")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MoveTargetNode {
    pub server_id: String,
    pub endpoint: String,
    pub certificate_hashes: Vec<String>,
    pub region_id: String,
}

impl MoveTargetNode {
    fn validate(&self, field: &'static str) -> Result<(), MigrateWireError> {
        check(voice_migrate_server_id_valid(&self.server_id), field)?;
        check(voice_migrate_gateway_endpoint_valid(&self.endpoint), field)?;
        check(
            voice_migrate_certificate_hashes_valid(&self.certificate_hashes),
            field,
        )?;
        check(voice_migrate_region_id_valid(&self.region_id), field)
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StandbyGrant {
    pub node: MoveTargetNode,
    pub token: String,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigParticipantItem {
    pub user_id: String,
    pub conn: String,
    pub mode: MoveMode,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub token: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub standby: Option<StandbyGrant>,
}

fn token_valid(token: &str) -> bool {
    !token.is_empty() && token.len() <= VOICE_IDENTIFY_TOKEN_BYTES_MAX
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigParticipants {
    pub move_id: String,
    pub room: String,
    pub topology_epoch: u64,
    pub target: MoveTargetNode,
    pub reason: MoveReason,
    pub items: Vec<MigParticipantItem>,
    pub deadline_ms: u32,
    pub fence: u64,
}

impl MigBody for MigParticipants {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_id_valid(&self.move_id), "move_id")?;
        check(voice_migrate_room_valid(&self.room), "room")?;
        self.target.validate("target")?;
        check(
            !self.items.is_empty() && self.items.len() <= MIG_PARTICIPANTS_BATCH_MAX,
            "items",
        )?;
        check(
            (1..=VOICE_MOVE_DEADLINE_MS_MAX).contains(&self.deadline_ms),
            "deadline_ms",
        )?;
        check(self.fence >= 1, "fence")?;
        let mut conns = BTreeSet::new();
        for item in &self.items {
            check(voice_migrate_user_id_valid(&item.user_id), "items.user_id")?;
            check(voice_migrate_conn_valid(&item.conn), "items.conn")?;
            if !conns.insert(item.conn.as_str()) {
                return Err(MigrateWireError::Duplicate("items.conn"));
            }
            match item.mode {
                MoveMode::Seamless => {
                    check(
                        item.token.as_deref().is_some_and(token_valid),
                        "items.token",
                    )?;
                }
                MoveMode::Legacy => {
                    check(item.token.is_none(), "items.token")?;
                    check(item.standby.is_none(), "items.standby")?;
                }
            }
            if let Some(standby) = &item.standby {
                standby.node.validate("items.standby")?;
                check(token_valid(&standby.token), "items.standby")?;
            }
        }
        Ok(())
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigParticipantResult {
    pub conn: String,
    pub outcome: ParticipantOutcome,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigStandbyItem {
    pub user_id: String,
    pub conn: String,
    pub owner_epoch: u64,
    pub move_id: String,
    pub standby: StandbyGrant,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigStandby {
    pub room: String,
    pub reason: MoveReason,
    pub items: Vec<MigStandbyItem>,
}

impl MigBody for MigStandby {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(
            !self.items.is_empty() && self.items.len() <= MIG_PARTICIPANTS_BATCH_MAX,
            "items",
        )?;
        let mut conns = BTreeSet::new();
        for item in &self.items {
            check(voice_migrate_user_id_valid(&item.user_id), "items.user_id")?;
            check(voice_migrate_conn_valid(&item.conn), "items.conn")?;
            if !conns.insert(item.conn.as_str()) {
                return Err(MigrateWireError::Duplicate("items.conn"));
            }
            check(voice_migrate_id_valid(&item.move_id), "items.move_id")?;
            item.standby.node.validate("items.standby")?;
            check(token_valid(&item.standby.token), "items.standby")?;
        }
        Ok(())
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigStandbyResult {
    pub conn: String,
    pub outcome: StandbyOutcome,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigAbort {
    pub move_id: String,
    pub room: String,
    pub topology_epoch: u64,
    pub reason: AbortReason,
    pub finish_in_flight: bool,
    pub fence: u64,
}

impl MigBody for MigAbort {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_id_valid(&self.move_id), "move_id")?;
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(self.fence >= 1, "fence")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigUnlink {
    pub room: String,
    pub topology_epoch: u64,
    pub fence: u64,
}

impl MigBody for MigUnlink {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(self.fence >= 1, "fence")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigLeaseRoom {
    pub room: String,
    pub home_epoch: u64,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigLease {
    pub rooms: Vec<MigLeaseRoom>,
    pub lease_ms: u32,
}

impl MigBody for MigLease {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(self.rooms.len() <= MIG_LEASE_ROOMS_MAX, "rooms")?;
        check((1..=MIG_LEASE_MS).contains(&self.lease_ms), "lease_ms")?;
        let mut seen = BTreeSet::new();
        for room in &self.rooms {
            check(voice_migrate_room_valid(&room.room), "rooms.room")?;
            check(room.home_epoch >= 1, "rooms.home_epoch")?;
            if !seen.insert(room.room.as_str()) {
                return Err(MigrateWireError::Duplicate("rooms.room"));
            }
        }
        Ok(())
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigLeaseResult {
    pub room: String,
    pub outcome: LeaseOutcome,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigStatus {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub room: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub peer: Option<String>,
}

impl MigBody for MigStatus {
    fn validate(&self) -> Result<(), MigrateWireError> {
        match (&self.room, &self.peer) {
            (Some(room), None) => check(voice_migrate_room_valid(room), "room"),
            (None, Some(peer)) => check(voice_migrate_server_id_valid(peer), "peer"),
            _ => Err(MigrateWireError::Inconsistent("room")),
        }
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct OwnerEntry {
    pub user_id: String,
    pub conn: String,
    pub owner: String,
    pub owner_epoch: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub phase: Option<ParticipantPhase>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub move_id: Option<String>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LinkHealth {
    pub peer: String,
    pub state: LinkState,
    pub rtt_ms: u32,
    pub send_bps: u64,
    pub receive_bps: u64,
    pub loss_permille: u16,
    pub certificate_hashes: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lapsed_for_ms: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub vouch_ack_age_ms: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub silent_for_ms: Option<u64>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigRoomStatus {
    pub room: String,
    pub role: RoomRole,
    pub topology_epoch: u64,
    pub home_epoch: u64,
    pub held: bool,
    pub lagging: Vec<String>,
    pub owners: Vec<OwnerEntry>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub fresh_group_move: Option<String>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigStatusReply {
    pub boot_id: String,
    pub admin_state: AdminState,
    pub migrate_mode: MigrateMode,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub room: Option<MigRoomStatus>,
    pub links: Vec<LinkHealth>,
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigEvents {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub since_seq: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub limit: Option<u16>,
}

impl MigBody for MigEvents {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(
            self.limit
                .is_none_or(|limit| (1..=MIG_EVENTS_LIMIT_MAX).contains(&limit)),
            "limit",
        )
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigEvent {
    pub seq: u64,
    pub at_ms: u64,
    pub kind: MigEventKind,
    pub room: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub move_id: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub conn: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub node: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub owner_epoch: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub home_epoch: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub outcome: Option<String>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(tag = "error", rename_all = "snake_case", deny_unknown_fields)]
pub enum MigRefusal {
    NotHome { home: String, home_epoch: u64 },
    StaleEpoch { topology_epoch: u64 },
    StaleFence { fence: u64 },
    SsrcClash { ssrcs: Vec<u32> },
    NotActive { admin_state: AdminState },
    MigrateOff,
    MigrateManual,
    Capacity,
    UnknownRoom,
    UnknownMove,
    LinkIncompatible,
    Expired,
    BadRequest,
}

impl MigRefusal {
    pub const fn http_status(&self) -> u16 {
        match self {
            Self::BadRequest => 400,
            Self::UnknownRoom | Self::UnknownMove => 404,
            Self::NotHome { .. }
            | Self::StaleEpoch { .. }
            | Self::StaleFence { .. }
            | Self::SsrcClash { .. }
            | Self::LinkIncompatible
            | Self::Expired => 409,
            Self::NotActive { .. } | Self::MigrateOff | Self::MigrateManual | Self::Capacity => 503,
        }
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigPing {
    pub boot_id: String,
    pub build: String,
    pub admin_state: AdminState,
    pub migrate_mode: MigrateMode,
    pub rooms: u32,
    pub spanned_rooms: u32,
    pub links: u32,
    pub reservations: u32,
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq, Serialize, Deserialize)]
pub struct ParticipantEventEpochs {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub topology_epoch: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub owner_epoch: Option<u64>,
}

impl ParticipantEventEpochs {
    pub const fn is_empty(&self) -> bool {
        self.topology_epoch.is_none() && self.owner_epoch.is_none()
    }
}
