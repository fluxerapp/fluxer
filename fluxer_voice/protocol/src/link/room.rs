// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;

use serde::{Deserialize, Serialize};

use super::snapshot::{
    ForwardSet, LinkWant, PeerFrame, PeerGrants, PeerSnapshot, QosRoomPolicy, VerifierState,
};
use super::snapshot::{downgrade_peer_frames, validate_peer_frames, validate_verifier};
use super::{
    LINK_DEDUPE_WINDOW_PACKETS, LINK_DEDUPE_WINDOW_PACKETS_MAX, LinkWireError, bytes_field, check,
};
use crate::media_contract::RTCP_NACK_SEQUENCES_MAX;
use crate::migrate::control::AbortReason;
use crate::migrate::{
    VoiceSpanLimits, voice_migrate_conn_valid, voice_migrate_id_valid,
    voice_migrate_server_id_valid,
};

pub const LINK_ROOM_WANTS_MAX: usize = 1_024;
pub const LINK_WANT_CLASS_MAX: u8 = 4;
pub const LINK_CONTINUITY_SUBSCRIBERS_MAX: usize = 1_024;
pub const LINK_DECIDER_SSRCS_MAX: usize = 16;
pub const LINK_DEDUPE_BITMAP_BYTES_MIN: usize = LINK_DEDUPE_WINDOW_PACKETS as usize / 8;
pub const LINK_DEDUPE_BITMAP_BYTES_MAX: usize = LINK_DEDUPE_WINDOW_PACKETS_MAX as usize / 8;
pub const LINK_FORWARDED_FRAME_BYTES_MAX: usize = 4 * 1024 * 1024;
pub const LINK_MOVE_SEED_RTT_MS_MAX: u32 = 10_000;
pub const LINK_DAVE_ROSTER_MEMBERS_MAX: usize = VoiceSpanLimits::LEGACY.peers;
pub const LINK_REMOVAL_JTI_BYTES_MAX: usize = 256;
pub const LINK_PRE_BOUNDARY_RUN_MAX: u16 = 64;

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DaveRosterMember {
    pub user_id: String,
    pub conn: String,
    pub roster_pending: bool,
    pub dave_protocol_version: u16,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum PeerLeftReason {
    Left,
    Removed,
    Moved,
    RoleRelease,
    MediaLost,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum PeerRemoval {
    Token(String),
    AuthorizedThrough(u64),
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum RoomDelta {
    PeerJoined(Box<PeerSnapshot>),
    PeerLeft {
        conn: String,
        reason: PeerLeftReason,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        removal: Option<PeerRemoval>,
    },
    PeerGrants {
        conn: String,
        grants: PeerGrants,
    },
    PeerState {
        conn: String,
        frames: Vec<PeerFrame>,
    },
    SinkWants {
        subscriber: String,
        wants: Vec<LinkWant>,
    },
    QosRoom(QosRoomPolicy),
    QosPeer {
        conn: String,
        claim: String,
    },
    Dave {
        #[serde(with = "bytes_field")]
        step: Vec<u8>,
    },
    DaveRoster {
        members: Vec<DaveRosterMember>,
    },
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum RosterChange {
    Joined(Box<PeerSnapshot>),
    Activated {
        conn: String,
    },
    Left {
        conn: String,
        reason: PeerLeftReason,
    },
    State {
        conn: String,
        frames: Vec<PeerFrame>,
    },
}

impl RosterChange {
    pub fn downgrade_for_legacy_link(&mut self) {
        match self {
            Self::Joined(peer) => peer.downgrade_for_legacy_link(),
            Self::State { frames, .. } => downgrade_peer_frames(frames),
            Self::Activated { .. } | Self::Left { .. } => {}
        }
    }

    pub fn conn(&self) -> &str {
        match self {
            Self::Joined(peer) => &peer.conn,
            Self::Activated { conn } | Self::Left { conn, .. } | Self::State { conn, .. } => conn,
        }
    }

    pub fn validate(&self) -> Result<(), LinkWireError> {
        match self {
            Self::Joined(peer) => peer.validate(),
            Self::Activated { conn: owner } | Self::Left { conn: owner, .. } => {
                conn(owner, "roster.conn")
            }
            Self::State {
                conn: owner,
                frames,
            } => {
                conn(owner, "roster.conn")?;
                validate_peer_frames(frames, "roster.state")
            }
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum RelayDirection {
    ToHome,
    ToClient,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ForwardedFrame {
    Text(String),
    Binary(#[serde(with = "bytes_field")] Vec<u8>),
}

impl ForwardedFrame {
    pub fn len(&self) -> usize {
        match self {
            Self::Text(text) => text.len(),
            Self::Binary(bytes) => bytes.len(),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct IngressBoundary {
    pub ext_seq: u64,
    pub rtp_timestamp: u32,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EgressMapping {
    pub subscriber: String,
    pub egress_ssrc: u32,
    pub seq_offset: u16,
    pub timestamp_offset: u32,
    pub last_egress_seq: u16,
    pub last_egress_timestamp: u32,
    pub layer: u8,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub pre_boundary_run: Option<u16>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DedupeWindow {
    pub ssrc: u32,
    pub highest_ext_seq: u64,
    #[serde(with = "bytes_field")]
    pub seen: Vec<u8>,
}

impl DedupeWindow {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(self.ssrc != 0, "windows.ssrc")?;
        check(
            self.seen.len().is_power_of_two()
                && (LINK_DEDUPE_BITMAP_BYTES_MIN..=LINK_DEDUPE_BITMAP_BYTES_MAX)
                    .contains(&self.seen.len()),
            "windows.seen",
        )
    }

    pub fn packets(&self) -> u64 {
        self.seen.len() as u64 * 8
    }

    pub fn contains(&self, ext_seq: u64) -> bool {
        let Some(back) = self.highest_ext_seq.checked_sub(ext_seq) else {
            return false;
        };
        back < self.packets() && self.seen[(back / 8) as usize] & (1 << (back % 8)) != 0
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum RoomMessage {
    SnapshotSent {
        schema: u16,
        bytes: u64,
        #[serde(with = "bytes_field::fixed")]
        digest: [u8; 32],
    },
    SpanReady {
        topology_epoch: u64,
    },
    Delta {
        seq: u64,
        delta: RoomDelta,
    },
    ReplicationAck {
        seq: u64,
    },
    OwnerChange {
        seq: u64,
        user_id: String,
        conn: String,
        owner: String,
        owner_epoch: u64,
    },
    HandoffSeq {
        home_epoch: u64,
        seq: u64,
    },
    Demote {
        home_epoch: u64,
    },
    ContinuityHandoff {
        conn: String,
        ssrc: u32,
        boundary: IngressBoundary,
        egress: Vec<EgressMapping>,
    },
    ForwardedOp {
        conn: String,
        op: u8,
        frame: ForwardedFrame,
    },
    ForwardEnd {
        conn: String,
    },
    DeciderTransfer {
        conn: String,
        owner_epoch: u64,
        windows: Vec<DedupeWindow>,
        verifier: Vec<VerifierState>,
    },
    DaveRelay {
        conn: String,
        direction: RelayDirection,
        op: u8,
        #[serde(with = "bytes_field")]
        payload: Vec<u8>,
    },
    DaveFanout {
        conns: Vec<String>,
        op: u8,
        #[serde(with = "bytes_field")]
        payload: Vec<u8>,
    },
    DaveWelcomes {
        conns: Vec<String>,
        #[serde(with = "bytes_field")]
        payload: Vec<u8>,
    },
    SpeakingEdge {
        conn: String,
        ssrc: u32,
        flags: u8,
        at_ms: u64,
    },
    Wants {
        version: u64,
        wants: Vec<LinkWant>,
    },
    Feedback {
        ssrc: u32,
        kind: Feedback,
    },
    ForwardSet(ForwardSet),
    Unlink {
        topology_epoch: u64,
    },
    Abort {
        move_id: String,
        reason: AbortReason,
    },
    MoveSeed {
        conn: String,
        owner_epoch: u64,
        downlink_bps: u64,
        uplink_bps: u64,
        rtt_ms: u32,
        #[serde(default, skip_serializing_if = "Vec::is_empty")]
        wants: Vec<LinkWant>,
    },
    Roster(RosterChange),
    SwapRequest {
        move_id: String,
        conn: String,
        owner: String,
        owner_epoch: u64,
    },
    SwapAnswer {
        move_id: String,
        conn: String,
        owner: String,
        owner_epoch: u64,
        refused: bool,
    },
    MoveSwitched {
        move_id: String,
        conn: String,
        last_seq: u16,
    },
    MoveClosed {
        move_id: String,
        conn: String,
    },
    Topology {
        seq: u64,
        topology_epoch: u64,
        nodes: Vec<String>,
    },
    SsrcYield {
        conn: String,
        ssrc: u32,
    },
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Feedback {
    Pli,
    Fir,
    Nack(Vec<u16>),
    Remb(u64),
}

fn conn(conn: &str, field: &'static str) -> Result<(), LinkWireError> {
    check(voice_migrate_conn_valid(conn), field)
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct RoomOrderedFrame {
    pub after_roster: u64,
    pub message: RoomMessage,
}

impl RoomOrderedFrame {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        self.message.validate()
    }
}

impl RoomMessage {
    pub fn is_membership(&self) -> bool {
        matches!(
            self,
            Self::Roster(RosterChange::Joined(_) | RosterChange::Left { .. })
        )
    }

    pub fn has_peer_frames(&self) -> bool {
        match self {
            Self::Delta { delta, .. } => matches!(
                delta,
                RoomDelta::PeerJoined(_) | RoomDelta::PeerState { .. }
            ),
            Self::Roster(change) => {
                matches!(change, RosterChange::Joined(_) | RosterChange::State { .. })
            }
            _ => false,
        }
    }

    pub fn downgrade_for_legacy_link(&mut self) {
        match self {
            Self::Delta { delta, .. } => delta.downgrade_for_legacy_link(),
            Self::Roster(change) => change.downgrade_for_legacy_link(),
            _ => {}
        }
    }

    pub fn has_pre_boundary_runs(&self) -> bool {
        match self {
            Self::ContinuityHandoff { egress, .. } => egress
                .iter()
                .any(|mapping| mapping.pre_boundary_run.is_some()),
            _ => false,
        }
    }

    pub fn drop_pre_boundary_runs(&mut self) {
        if let Self::ContinuityHandoff { egress, .. } = self {
            for mapping in egress {
                mapping.pre_boundary_run = None;
            }
        }
    }

    pub fn validate(&self) -> Result<(), LinkWireError> {
        match self {
            Self::SnapshotSent { schema, bytes, .. } => {
                check(
                    super::snapshot::snapshot_schema_accepted(*schema),
                    "snapshot.schema",
                )?;
                check(
                    *bytes >= 1 && *bytes <= super::frame::LINK_SNAPSHOT_BYTES_MAX,
                    "snapshot.bytes",
                )
            }
            Self::SpanReady { .. }
            | Self::ReplicationAck { .. }
            | Self::HandoffSeq { .. }
            | Self::Unlink { .. } => Ok(()),
            Self::Demote { home_epoch } => check(*home_epoch >= 1, "home_epoch"),
            Self::Delta { delta, .. } => delta.validate(),
            Self::OwnerChange {
                user_id,
                conn: owned,
                owner,
                ..
            } => {
                check(
                    crate::migrate::voice_migrate_user_id_valid(user_id),
                    "user_id",
                )?;
                conn(owned, "conn")?;
                check(voice_migrate_server_id_valid(owner), "owner")
            }
            Self::ContinuityHandoff {
                conn: owner,
                ssrc,
                egress,
                ..
            } => {
                conn(owner, "conn")?;
                check(*ssrc != 0, "ssrc")?;
                check(egress.len() <= LINK_CONTINUITY_SUBSCRIBERS_MAX, "egress")?;
                let mut subscribers = BTreeSet::new();
                for mapping in egress {
                    conn(&mapping.subscriber, "egress.subscriber")?;
                    check(mapping.egress_ssrc != 0, "egress.egress_ssrc")?;
                    check(
                        mapping
                            .pre_boundary_run
                            .is_none_or(|run| run <= LINK_PRE_BOUNDARY_RUN_MAX),
                        "egress.pre_boundary_run",
                    )?;
                    if !subscribers.insert(&mapping.subscriber) {
                        return Err(LinkWireError::Duplicate("egress.subscriber"));
                    }
                }
                Ok(())
            }
            Self::ForwardedOp {
                conn: owner, frame, ..
            } => {
                conn(owner, "conn")?;
                check(
                    !frame.is_empty() && frame.len() <= LINK_FORWARDED_FRAME_BYTES_MAX,
                    "frame",
                )
            }
            Self::ForwardEnd { conn: owner } => conn(owner, "conn"),
            Self::DeciderTransfer {
                conn: owner,
                windows,
                verifier,
                ..
            } => {
                conn(owner, "conn")?;
                check(windows.len() <= LINK_DECIDER_SSRCS_MAX, "windows")?;
                check(verifier.len() <= LINK_DECIDER_SSRCS_MAX, "verifier")?;
                let mut ssrcs = BTreeSet::new();
                for window in windows {
                    window.validate()?;
                    if !ssrcs.insert(window.ssrc) {
                        return Err(LinkWireError::Duplicate("windows.ssrc"));
                    }
                }
                validate_verifier(verifier, "verifier")
            }
            Self::DaveRelay {
                conn: owner,
                payload,
                ..
            } => {
                conn(owner, "conn")?;
                check(
                    !payload.is_empty() && payload.len() <= LINK_FORWARDED_FRAME_BYTES_MAX,
                    "payload",
                )
            }
            Self::DaveFanout { conns, payload, .. } | Self::DaveWelcomes { conns, payload } => {
                check(
                    !conns.is_empty() && conns.len() <= LINK_DAVE_ROSTER_MEMBERS_MAX,
                    "conns",
                )?;
                let mut seen = BTreeSet::new();
                for owner in conns {
                    conn(owner, "conns")?;
                    if !seen.insert(owner.as_str()) {
                        return Err(LinkWireError::Duplicate("conns"));
                    }
                }
                check(
                    !payload.is_empty() && payload.len() <= LINK_FORWARDED_FRAME_BYTES_MAX,
                    "payload",
                )
            }
            Self::SpeakingEdge {
                conn: owner, ssrc, ..
            } => {
                conn(owner, "conn")?;
                check(*ssrc != 0, "ssrc")
            }
            Self::Wants { wants, .. } => validate_wants(wants),
            Self::Feedback { ssrc, kind } => {
                check(*ssrc != 0, "ssrc")?;
                match kind {
                    Feedback::Nack(seqs) => check(
                        !seqs.is_empty() && seqs.len() <= RTCP_NACK_SEQUENCES_MAX,
                        "feedback.nack",
                    ),
                    Feedback::Remb(bps) => check(*bps >= 1, "feedback.remb"),
                    Feedback::Pli | Feedback::Fir => Ok(()),
                }
            }
            Self::ForwardSet(set) => set.validate(),
            Self::Abort { move_id, .. } => check(voice_migrate_id_valid(move_id), "move_id"),
            Self::MoveSeed {
                conn: owner,
                owner_epoch,
                rtt_ms,
                wants,
                ..
            } => {
                conn(owner, "conn")?;
                check(*owner_epoch >= 1, "owner_epoch")?;
                check(*rtt_ms <= LINK_MOVE_SEED_RTT_MS_MAX, "rtt_ms")?;
                validate_wants(wants)
            }
            Self::Roster(change) => change.validate(),
            Self::SwapRequest {
                move_id,
                conn: owned,
                owner,
                owner_epoch,
            } => {
                check(voice_migrate_id_valid(move_id), "move_id")?;
                conn(owned, "conn")?;
                check(voice_migrate_server_id_valid(owner), "owner")?;
                check(*owner_epoch >= 1, "owner_epoch")
            }
            Self::SwapAnswer {
                move_id,
                conn: owned,
                owner,
                owner_epoch,
                ..
            } => {
                check(voice_migrate_id_valid(move_id), "move_id")?;
                conn(owned, "conn")?;
                check(voice_migrate_server_id_valid(owner), "owner")?;
                check(*owner_epoch >= 1, "owner_epoch")
            }
            Self::MoveSwitched {
                move_id,
                conn: owned,
                ..
            }
            | Self::MoveClosed {
                move_id,
                conn: owned,
            } => {
                check(voice_migrate_id_valid(move_id), "move_id")?;
                conn(owned, "conn")
            }
            Self::Topology { nodes, .. } => {
                check(
                    (2..=VoiceSpanLimits::ENVELOPE.nodes).contains(&nodes.len()),
                    "nodes",
                )?;
                let mut seen = BTreeSet::new();
                for node in nodes {
                    check(voice_migrate_server_id_valid(node), "nodes")?;
                    if !seen.insert(node.as_str()) {
                        return Err(LinkWireError::Duplicate("nodes"));
                    }
                }
                Ok(())
            }
            Self::SsrcYield { conn: owned, ssrc } => {
                conn(owned, "conn")?;
                check(*ssrc != 0, "ssrc")
            }
        }
    }
}

fn validate_wants(wants: &[LinkWant]) -> Result<(), LinkWireError> {
    check(wants.len() <= LINK_ROOM_WANTS_MAX, "wants")?;
    let mut ssrcs = BTreeSet::new();
    for want in wants {
        check(want.ssrc != 0 && want.quality <= 100, "wants")?;
        check(
            want.class.is_none_or(|class| class <= LINK_WANT_CLASS_MAX),
            "wants.class",
        )?;
        if !ssrcs.insert(want.ssrc) {
            return Err(LinkWireError::Duplicate("wants.ssrc"));
        }
    }
    Ok(())
}

impl RoomDelta {
    pub fn downgrade_for_legacy_link(&mut self) {
        match self {
            Self::PeerJoined(peer) => peer.downgrade_for_legacy_link(),
            Self::PeerState { frames, .. } => downgrade_peer_frames(frames),
            _ => {}
        }
    }

    pub fn validate(&self) -> Result<(), LinkWireError> {
        match self {
            Self::PeerJoined(peer) => peer.validate(),
            Self::PeerLeft {
                conn: owner,
                reason,
                removal,
            } => {
                conn(owner, "conn")?;
                check(
                    removal.as_ref().is_none_or(|removal| {
                        *reason == PeerLeftReason::Removed
                            && match removal {
                                PeerRemoval::Token(jti) => {
                                    !jti.is_empty() && jti.len() <= LINK_REMOVAL_JTI_BYTES_MAX
                                }
                                PeerRemoval::AuthorizedThrough(_) => true,
                            }
                    }),
                    "peer_left.removal",
                )
            }
            Self::PeerGrants { conn: owner, .. } | Self::QosPeer { conn: owner, .. } => {
                conn(owner, "conn")
            }
            Self::PeerState {
                conn: owner,
                frames,
            } => {
                conn(owner, "conn")?;
                validate_peer_frames(frames, "state")
            }
            Self::SinkWants { subscriber, wants } => {
                conn(subscriber, "subscriber")?;
                validate_wants(wants)
            }
            Self::QosRoom(_) => Ok(()),
            Self::Dave { step, .. } => check(
                !step.is_empty() && step.len() <= LINK_FORWARDED_FRAME_BYTES_MAX,
                "dave.step",
            ),
            Self::DaveRoster { members, .. } => {
                check(
                    members.len() <= LINK_DAVE_ROSTER_MEMBERS_MAX,
                    "dave_roster.members",
                )?;
                let mut conns = BTreeSet::new();
                for member in members {
                    check(
                        crate::migrate::voice_migrate_user_id_valid(&member.user_id),
                        "dave_roster.user_id",
                    )?;
                    conn(&member.conn, "dave_roster.conn")?;
                    if !conns.insert(member.conn.as_str()) {
                        return Err(LinkWireError::Duplicate("dave_roster.conn"));
                    }
                }
                Ok(())
            }
        }
    }
}
