// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;

use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use super::frame::{LINK_SNAPSHOT_BYTES_MAX, link_decode, link_encode};
use super::{LinkWireError, bytes_field, check};
use crate::migrate::claim::{ImportedMover, MoveProofSeed};
use crate::migrate::control::SourceKey;
use crate::migrate::{
    VoiceSpanLimits, voice_migrate_conn_valid, voice_migrate_room_valid,
    voice_migrate_server_id_valid, voice_migrate_user_id_valid,
};
use crate::qos::{QosMode, QosVersion, VOICE_QOS_DIGEST_BYTES};
use crate::signalling::{
    VOICE_CLIENT_PLATFORM_DESKTOP, VOICE_CLIENT_PLATFORM_PLAYSTATION, VOICE_RTP_RID_BYTES_MAX,
    VoiceMediaSource, VoiceOpcode, voice_video_frame_without_declared_limits,
};

pub const LINK_SNAPSHOT_SCHEMA: u16 = 2;
pub const LINK_SNAPSHOT_SCHEMA_REPLICATED: u16 = 2;
pub const LINK_SNAPSHOT_SCHEMA_OLDEST: u16 = 1;
pub const LINK_FORWARD_SPEAKERS_MAX: usize = 32;

pub fn snapshot_schema_accepted(schema: u16) -> bool {
    let oldest = LINK_SNAPSHOT_SCHEMA
        .saturating_sub(1)
        .max(LINK_SNAPSHOT_SCHEMA_OLDEST);
    (oldest..=LINK_SNAPSHOT_SCHEMA).contains(&schema)
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LinkWant {
    pub ssrc: u32,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub max_pixels: Option<u64>,
    pub quality: u8,
    pub focus: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub class: Option<u8>,
}

#[derive(Clone, Debug, Default, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ForwardSet {
    pub version: u64,
    pub speakers: Vec<String>,
    pub priority: Vec<String>,
}

impl ForwardSet {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(
            self.speakers.len() <= LINK_FORWARD_SPEAKERS_MAX,
            "forward_set.speakers",
        )?;
        unique_conns(self.speakers.iter().chain(&self.priority), "forward_set")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SinkWants {
    pub subscriber: String,
    pub wants: Vec<LinkWant>,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct QosRoomPolicy {
    pub rv: QosVersion,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub video_ceiling_bps: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub egress_budget_bps: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ingress_budget_bps: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub mode: Option<QosMode>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TokenRecord {
    pub jtis: Vec<String>,
    pub token_nonce: String,
    pub issued_at: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub authorized_us: Option<u64>,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PeerGrants {
    pub speak: bool,
    pub stream: bool,
    pub subscribe: bool,
    pub video: bool,
    pub priority_speaker: bool,
    pub server_mute: bool,
    pub server_deaf: bool,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct VideoAssignment {
    pub source: VoiceMediaSource,
    pub rid: String,
    pub ssrc: u32,
    pub rtx_ssrc: u32,
    pub active: bool,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaAssignment {
    pub audio_ssrc: u32,
    pub screen_audio_ssrc: u32,
    pub video: Vec<VideoAssignment>,
}

impl MediaAssignment {
    pub fn ssrcs(&self) -> impl Iterator<Item = u32> + '_ {
        [self.audio_ssrc, self.screen_audio_ssrc].into_iter().chain(
            self.video
                .iter()
                .flat_map(|layer| [layer.ssrc, layer.rtx_ssrc]),
        )
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct CodecState {
    pub audio: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub video: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub screen_video: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub backup_video: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub backup_video_quality: Option<u8>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PeerQos {
    pub ver: QosVersion,
    #[serde(with = "bytes_field::fixed")]
    pub digest: [u8; VOICE_QOS_DIGEST_BYTES],
    pub claim: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub negotiated: Option<u16>,
    #[serde(default)]
    pub revision: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub screen_hold: Option<QosHold>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub camera_hold: Option<QosHold>,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct QosHold {
    pub max_bitrate_bps: u64,
    pub max_framerate: u32,
    pub max_pixels: u64,
    pub max_long_edge: u32,
    pub max_layers: u8,
    pub until_ms: u64,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LadderLevel {
    pub source: SourceKey,
    pub level: u8,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StrikeEntry {
    pub kind: String,
    pub count: u32,
    pub expires_in_ms: u64,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct VerifierState {
    pub ssrc: u32,
    #[serde(with = "bytes_field")]
    pub parameter_sets: Vec<u8>,
    pub nonce_high_water: u64,
    pub bucket_bytes: u64,
    pub bucket_packets: u32,
    pub bucket_frames: u32,
    pub breach_window_ms: u32,
    pub breaches: u32,
}

pub(crate) fn validate_verifier(
    verifier: &[VerifierState],
    field: &'static str,
) -> Result<(), LinkWireError> {
    let mut ssrcs = BTreeSet::new();
    for state in verifier {
        check(state.ssrc != 0, field)?;
        if !ssrcs.insert(state.ssrc) {
            return Err(LinkWireError::Duplicate(field));
        }
    }
    Ok(())
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ResumeState {
    Attached,
    Suspended { deadline_ms: u32 },
}

#[derive(Clone, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PeerSnapshot {
    pub user_id: String,
    pub conn: String,
    pub owner: String,
    pub owner_epoch: u64,
    pub token: TokenRecord,
    pub move_proof_seed: MoveProofSeed,
    pub grants: PeerGrants,
    pub assignment: MediaAssignment,
    pub published: Vec<SourceKey>,
    pub codecs: CodecState,
    pub media_capabilities: u64,
    pub native_desktop: bool,
    #[serde(default, skip_serializing_if = "platform_is_desktop")]
    pub platform: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub migrate_negotiated: Option<u16>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub qos: Option<PeerQos>,
    pub ladder: Vec<LadderLevel>,
    pub strikes: Vec<StrikeEntry>,
    pub verifier: Vec<VerifierState>,
    pub resume: ResumeState,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub state: Vec<PeerFrame>,
}

const fn platform_is_desktop(platform: &u64) -> bool {
    *platform == VOICE_CLIENT_PLATFORM_DESKTOP
}

pub const LINK_PEER_FRAMES_MAX: usize = 8;
pub const LINK_PEER_FRAME_BYTES_MAX: usize = 16 * 1024;
pub const LINK_PEER_FRAME_OPS: [u8; 2] = [5, 12];

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PeerFrame {
    pub op: u8,
    pub d: String,
}

pub const LINK_FEATURE_PEER_FRAMES_WITH_LIMITS: &str = "peer_frames_with_limits";

pub fn legacy_peer_frames(frames: &[PeerFrame]) -> Vec<PeerFrame> {
    frames.iter().map(legacy_peer_frame).collect()
}

pub fn legacy_peer_frame(frame: &PeerFrame) -> PeerFrame {
    if frame.op != VoiceOpcode::Video.value() {
        return frame.clone();
    }
    serde_json::from_str::<serde_json::Value>(&frame.d)
        .ok()
        .and_then(|d| voice_video_frame_without_declared_limits(&d))
        .map_or_else(
            || frame.clone(),
            |d| PeerFrame {
                op: frame.op,
                d: d.to_string(),
            },
        )
}

pub fn downgrade_peer_frames(frames: &mut [PeerFrame]) {
    for frame in frames {
        *frame = legacy_peer_frame(frame);
    }
}

pub fn validate_peer_frames(
    frames: &[PeerFrame],
    field: &'static str,
) -> Result<(), LinkWireError> {
    check(frames.len() <= LINK_PEER_FRAMES_MAX, field)?;
    for frame in frames {
        check(
            LINK_PEER_FRAME_OPS.contains(&frame.op)
                && !frame.d.is_empty()
                && frame.d.len() <= LINK_PEER_FRAME_BYTES_MAX,
            field,
        )?;
    }
    Ok(())
}

impl PeerSnapshot {
    pub fn downgrade_for_legacy_link(&mut self) {
        downgrade_peer_frames(&mut self.state);
        self.platform = VOICE_CLIENT_PLATFORM_DESKTOP;
    }
}

impl std::fmt::Debug for PeerSnapshot {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("PeerSnapshot")
            .field("user_id", &self.user_id)
            .field("conn", &self.conn)
            .field("owner", &self.owner)
            .field("owner_epoch", &self.owner_epoch)
            .finish_non_exhaustive()
    }
}

impl PeerSnapshot {
    pub const fn imported_mover(&self) -> ImportedMover<'_> {
        ImportedMover {
            owner_epoch: self.owner_epoch,
            seed: &self.move_proof_seed,
        }
    }

    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(voice_migrate_user_id_valid(&self.user_id), "peer.user_id")?;
        check(voice_migrate_conn_valid(&self.conn), "peer.conn")?;
        check(voice_migrate_server_id_valid(&self.owner), "peer.owner")?;
        check(
            self.platform <= VOICE_CLIENT_PLATFORM_PLAYSTATION,
            "peer.platform",
        )?;
        check(
            !self.token.jtis.is_empty() && !self.token.token_nonce.is_empty(),
            "peer.token",
        )?;
        check(
            self.assignment.audio_ssrc != 0 && self.assignment.screen_audio_ssrc != 0,
            "peer.assignment",
        )?;
        for layer in &self.assignment.video {
            check(
                !layer.rid.is_empty()
                    && layer.rid.len() <= VOICE_RTP_RID_BYTES_MAX
                    && layer.ssrc != 0
                    && layer.rtx_ssrc != 0,
                "peer.assignment.video",
            )?;
        }
        let published: BTreeSet<SourceKey> = self.published.iter().copied().collect();
        if published.len() != self.published.len() {
            return Err(LinkWireError::Duplicate("peer.published"));
        }
        validate_peer_frames(&self.state, "peer.state")?;
        validate_verifier(&self.verifier, "peer.verifier")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DenyEntry {
    pub user_id: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub jti: Option<String>,
    pub expires_in_ms: u64,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PendingOverride {
    pub user_id: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub conn: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub server_mute: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub server_deaf: Option<bool>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PendingQos {
    pub user_id: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub conn: Option<String>,
    pub claim: String,
}

#[derive(Clone, Debug, Default, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PendingControl {
    pub denies: Vec<DenyEntry>,
    pub overrides: Vec<PendingOverride>,
    pub qos: Vec<PendingQos>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DaveGroupMirror {
    pub protocol_version: u16,
    pub epoch: u64,
    #[serde(with = "bytes_field")]
    pub mirror: Vec<u8>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RoomSnapshot {
    pub room: String,
    pub home: String,
    pub topology_epoch: u64,
    pub home_epoch: u64,
    pub codecs: Vec<String>,
    pub sink_wants: Vec<SinkWants>,
    pub forward_set: ForwardSet,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub qos_room: Option<QosRoomPolicy>,
    pub room_ssrcs: Vec<u32>,
    pub peers: Vec<PeerSnapshot>,
    pub pending: PendingControl,
    pub dave: DaveGroupMirror,
    #[serde(default, skip_serializing_if = "is_zero")]
    pub replication_seq: u64,
}

const fn is_zero(value: &u64) -> bool {
    *value == 0
}

fn unique_conns<'a>(
    conns: impl IntoIterator<Item = &'a String>,
    field: &'static str,
) -> Result<(), LinkWireError> {
    let mut seen = BTreeSet::new();
    for conn in conns {
        check(voice_migrate_conn_valid(conn), field)?;
        if !seen.insert(conn) {
            return Err(LinkWireError::Duplicate(field));
        }
    }
    Ok(())
}

impl RoomSnapshot {
    pub fn downgrade_for_legacy_link(&mut self) {
        for peer in &mut self.peers {
            peer.downgrade_for_legacy_link();
        }
    }

    pub fn fits(&self, limits: VoiceSpanLimits) -> bool {
        self.peers.len() <= limits.peers
    }

    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(voice_migrate_server_id_valid(&self.home), "home")?;
        check(self.home_epoch >= 1, "home_epoch")?;
        check(self.peers.len() <= VoiceSpanLimits::ENVELOPE.peers, "peers")?;
        unique_conns(self.peers.iter().map(|peer| &peer.conn), "peers.conn")?;
        let mut ssrcs = BTreeSet::new();
        for ssrc in self
            .room_ssrcs
            .iter()
            .copied()
            .chain(self.peers.iter().flat_map(|peer| peer.assignment.ssrcs()))
        {
            check(ssrc != 0, "ssrcs")?;
            if !ssrcs.insert(ssrc) {
                return Err(LinkWireError::Duplicate("ssrcs"));
            }
        }
        for peer in &self.peers {
            peer.validate()?;
        }
        let conns: BTreeSet<&str> = self.peers.iter().map(|peer| peer.conn.as_str()).collect();
        let known = |conn: &String| conns.contains(conn.as_str());
        self.forward_set.validate()?;
        check(
            self.forward_set
                .speakers
                .iter()
                .chain(&self.forward_set.priority)
                .all(known),
            "forward_set",
        )?;
        for wants in &self.sink_wants {
            check(known(&wants.subscriber), "sink_wants.subscriber")?;
        }
        check(self.dave.protocol_version >= 1, "dave.protocol_version")
    }

    pub fn digest(bytes: &[u8]) -> [u8; 32] {
        Sha256::digest(bytes).into()
    }
}

pub fn encode_snapshot(snapshot: &RoomSnapshot, schema: u16) -> Result<Vec<u8>, LinkWireError> {
    snapshot.validate()?;
    let bytes = match schema {
        1 if snapshot.replication_seq != 0 => return Err(LinkWireError::Schema(schema)),
        1 | LINK_SNAPSHOT_SCHEMA_REPLICATED => link_encode(snapshot)?,
        other => return Err(LinkWireError::Schema(other)),
    };
    if bytes.len() as u64 > LINK_SNAPSHOT_BYTES_MAX {
        return Err(LinkWireError::TooLarge(bytes.len() as u64));
    }
    Ok(bytes)
}

pub fn decode_snapshot(schema: u16, bytes: &[u8]) -> Result<RoomSnapshot, LinkWireError> {
    if !snapshot_schema_accepted(schema) {
        return Err(LinkWireError::Schema(schema));
    }
    if bytes.len() as u64 > LINK_SNAPSHOT_BYTES_MAX {
        return Err(LinkWireError::TooLarge(bytes.len() as u64));
    }
    let snapshot: RoomSnapshot = match schema {
        1 | LINK_SNAPSHOT_SCHEMA_REPLICATED => link_decode(bytes)?,
        other => return Err(LinkWireError::Schema(other)),
    };
    if schema < LINK_SNAPSHOT_SCHEMA_REPLICATED && snapshot.replication_seq != 0 {
        return Err(LinkWireError::Schema(schema));
    }
    snapshot.validate()?;
    Ok(snapshot)
}
