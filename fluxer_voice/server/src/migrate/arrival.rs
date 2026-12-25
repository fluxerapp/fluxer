// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_dave::server::DaveGroup;
use fluxer_voice_dave::server::state::mls_identity;
use fluxer_voice_protocol::link::room::{ForwardedFrame, RoomMessage};
use fluxer_voice_protocol::link::snapshot::{
    LinkWant, MediaAssignment, PeerFrame, PeerGrants, PeerQos, PeerSnapshot,
};
use fluxer_voice_protocol::migrate::claim::{MigrateClaim, MigrateClaimKind, MoveAdmissionRefusal};
use fluxer_voice_protocol::migrate::control::SourceKey;
use fluxer_voice_protocol::migrate::wire::{
    IdentifyMove, IdentifyMoveKind, MoveStatus, MoveTracks, ReadyMove,
};
use fluxer_voice_protocol::signalling::VoiceMediaSource;

use crate::dave::host::peer_key_of;
use crate::migrate::tombstone::LateResume;
use crate::qos::policy::EntitlementHold;
use crate::sfu::control::proto::{PinnedLayer, PinnedSsrcs, StreamType};

pub const MOVE_ID_MEMORY: Duration =
    Duration::from_millis(fluxer_voice_protocol::migrate::wire::VOICE_MOVE_DEADLINE_MS_MAX as u64);
pub const SEEDED_WANTS_FOR: Duration = Duration::from_millis(
    fluxer_voice_protocol::migrate::wire::VOICE_MOVE_PARTICIPANT_DEADLINE_MS_DEFAULT as u64,
);

#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum ArrivalRefusal {
    #[error("the move token was presented without a move")]
    MoveWithoutIdentify,
    #[error("a move was presented with a token that has no move claim")]
    IdentifyWithoutClaim,
    #[error("this node holds no imported peer for the connection")]
    UnknownPeer,
    #[error("the imported connection is already attached")]
    AlreadyAttached,
    #[error("the move id was already used on this node")]
    Replay,
    #[error("the move expired before the arrival")]
    Expired,
    #[error("the move names a source that does not own the connection")]
    WrongSource,
    #[error("this node holds no span for the room")]
    NoSpan,
    #[error("the imported peer holds no leaf in the call group")]
    NotInGroup,
    #[error("the move was refused: {0}")]
    Admission(MoveAdmissionRefusal),
}

impl ArrivalRefusal {
    pub const fn code(self) -> &'static str {
        match self {
            Self::MoveWithoutIdentify => "move_without_identify",
            Self::IdentifyWithoutClaim => "identify_without_claim",
            Self::UnknownPeer => "unknown_peer",
            Self::AlreadyAttached => "already_attached",
            Self::Replay => "replay",
            Self::Expired => "expired",
            Self::WrongSource => "wrong_source",
            Self::NoSpan => "no_span",
            Self::NotInGroup => "not_in_group",
            Self::Admission(MoveAdmissionRefusal::NotAMoveToken) => "not_a_move_token",
            Self::Admission(MoveAdmissionRefusal::ClaimMismatch) => "claim_mismatch",
            Self::Admission(MoveAdmissionRefusal::ConnectionMismatch) => "connection_mismatch",
            Self::Admission(MoveAdmissionRefusal::OwnerEpochMismatch) => "owner_epoch_mismatch",
            Self::Admission(MoveAdmissionRefusal::Proof) => "proof",
        }
    }
}

#[derive(Debug)]
pub struct Arrival {
    pub plan: BindPlan,
    pub peer: Box<PeerSnapshot>,
    pub dave: Option<ReadyMove>,
    pub metadata: String,
}

pub trait ArrivalDesk: Send + Sync + std::fmt::Debug {
    fn serves_moves(&self) -> bool;

    fn admit_arrival(
        &self,
        room: &str,
        claim: &MigrateClaim,
        identify: Option<&IdentifyMove>,
        ticket: &str,
        metadata: &str,
        now: Instant,
    ) -> Result<Option<Arrival>, ArrivalRefusal>;

    fn release_arrival(&self, room: &str, conn: &str, attachment: u64);

    fn routes_client_ops(&self, _room: &str, _conn: &str) -> bool {
        false
    }

    fn route_client_op(
        &self,
        _room: &str,
        _conn: &str,
        _op: u8,
        frame: ForwardedFrame,
    ) -> ClientRoute {
        ClientRoute::Local(frame)
    }

    fn move_status(&self, _room: &str, _conn: &str, _status: &MoveStatus) {}

    fn move_tracks(&self, _room: &str, _conn: &str, _tracks: &MoveTracks) {}

    fn arrival_bound(&self, _room: &str, _conn: &str, _move_id: &Arc<str>) {}

    fn session_ended(&self, _room: &str, _conn: &str, _resumable: bool) {}

    fn late_resume(&self, _conn: &str, _negotiated: bool, _now: Instant) -> Option<LateResume> {
        None
    }
}

#[derive(Debug, Eq, PartialEq)]
pub enum ClientRoute {
    Local(ForwardedFrame),
    Taken,
}

pub fn requalify_peer(peer: &mut PeerSnapshot, claim: &str) {
    let Some(parsed) = serde_json::from_str::<serde_json::Value>(claim)
        .ok()
        .and_then(|value| fluxer_voice_protocol::qos::QosClaim::from_value(&value).ok())
    else {
        return;
    };
    match peer.qos.as_mut() {
        Some(qos) if qos.ver >= parsed.ver => {}
        Some(qos) => {
            qos.ver = parsed.ver;
            qos.digest = parsed.dg.0;
            claim.clone_into(&mut qos.claim);
        }
        None => {
            peer.qos = Some(PeerQos {
                ver: parsed.ver,
                digest: parsed.dg.0,
                claim: claim.to_owned(),
                negotiated: None,
                revision: 0,
                screen_hold: None,
                camera_hold: None,
            });
        }
    }
}

pub fn ready_move(group: &DaveGroup, user_id: &str, conn: &str) -> Option<ReadyMove> {
    if group.ungrouped() {
        return Some(ReadyMove::UNGROUPED);
    }
    let leaf_index = group.leaves().leaf(&mls_identity(user_id, conn))?;
    let epoch = group.epoch();
    if epoch == 0 {
        return None;
    }
    let transition_id = group
        .prepared_transition(&peer_key_of(user_id, conn))
        .or_else(|| group.committed_transition())
        .unwrap_or(0);
    Some(ReadyMove {
        bound: true,
        leaf_index,
        epoch,
        transition_id,
    })
}

pub fn switched_metadata(metadata: &str, server_id: &str) -> String {
    let Ok(serde_json::Value::Object(mut fields)) = serde_json::from_str(metadata) else {
        return metadata.to_owned();
    };
    if !fields.contains_key("server_id") {
        return metadata.to_owned();
    }
    fields.insert(
        "server_id".to_owned(),
        serde_json::Value::String(server_id.to_owned()),
    );
    serde_json::Value::Object(fields).to_string()
}

pub fn pinned_ssrcs(plan: &BindPlan) -> PinnedSsrcs {
    let assignment = &plan.assignment;
    PinnedSsrcs {
        audio: assignment.audio_ssrc,
        downlink_bps: plan
            .estimate
            .map(|estimate| u32::try_from(estimate.downlink_bps).unwrap_or(u32::MAX)),
        layers: assignment
            .video
            .iter()
            .map(|layer| PinnedLayer {
                stream_type: match layer.source {
                    VoiceMediaSource::Camera => StreamType::Video,
                    VoiceMediaSource::Screen => StreamType::Screen,
                },
                rid: layer.rid.clone(),
                ssrc: layer.ssrc,
                rtx_ssrc: layer.rtx_ssrc,
            })
            .collect(),
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct EstimateSeed {
    pub downlink_bps: u64,
    pub uplink_bps: u64,
    pub rtt_ms: u32,
}

#[derive(Debug, Eq, PartialEq)]
pub struct BindPlan {
    pub conn: String,
    pub user_id: String,
    pub move_id: Arc<str>,
    pub kind: IdentifyMoveKind,
    pub assignment: MediaAssignment,
    pub video_settled: bool,
    pub keyframe_at_bind: bool,
    pub forward_audio_at_ready: bool,
    pub estimate: Option<EstimateSeed>,
    pub supersedes: Option<u64>,
    pub attachment: u64,
    pub limits_revision: u64,
    pub qos_holds: BTreeMap<VoiceMediaSource, EntitlementHold>,
}

pub fn kept_holds(
    qos: Option<&PeerQos>,
    published: &[SourceKey],
) -> BTreeMap<VoiceMediaSource, EntitlementHold> {
    let Some(qos) = qos else {
        return BTreeMap::new();
    };
    [
        (VoiceMediaSource::Screen, qos.screen_hold),
        (VoiceMediaSource::Camera, qos.camera_hold),
    ]
    .into_iter()
    .filter(|(source, _)| published.contains(&SourceKey::for_video(*source)))
    .filter_map(|(source, hold)| hold.map(|hold| (source, EntitlementHold::from_wire(hold))))
    .collect()
}

#[derive(Debug)]
struct Imported {
    peer: Box<PeerSnapshot>,
    attachment: Option<u64>,
    estimate: Option<EstimateSeed>,
    wants: Vec<LinkWant>,
    wants_until: Option<Instant>,
    seeded: bool,
    provisional: bool,
}

#[derive(Debug, Default)]
pub struct Arrivals {
    peers: BTreeMap<String, Imported>,
    used: BTreeMap<String, Instant>,
    attachments: u64,
}

impl Arrivals {
    pub const fn new() -> Self {
        Self {
            peers: BTreeMap::new(),
            used: BTreeMap::new(),
            attachments: 0,
        }
    }

    pub fn import(&mut self, peer: PeerSnapshot) {
        let conn = peer.conn.clone();
        match self.peers.get_mut(&conn) {
            Some(existing) if existing.peer.owner_epoch > peer.owner_epoch => {}
            Some(existing) => *existing.peer = peer,
            None => {
                self.peers.insert(
                    conn,
                    Imported {
                        peer: Box::new(peer),
                        attachment: None,
                        estimate: None,
                        wants: Vec::new(),
                        wants_until: None,
                        seeded: false,
                        provisional: false,
                    },
                );
            }
        }
    }

    pub fn import_keeping_token(&mut self, mut peer: PeerSnapshot) {
        if let Some(existing) = self.peers.get(&peer.conn) {
            peer.token = existing.peer.token.clone();
            peer.move_proof_seed = existing.peer.move_proof_seed.clone();
        }
        self.import(peer);
    }

    pub fn len(&self) -> usize {
        self.peers.len()
    }

    pub fn is_empty(&self) -> bool {
        self.peers.is_empty()
    }

    pub fn peers(&self) -> impl Iterator<Item = &PeerSnapshot> {
        self.peers.values().map(|imported| imported.peer.as_ref())
    }

    pub fn peer(&self, conn: &str) -> Option<&PeerSnapshot> {
        self.peers.get(conn).map(|imported| imported.peer.as_ref())
    }

    pub fn reown(&mut self, conn: &str, owner: &str, owner_epoch: u64) {
        if let Some(imported) = self.peers.get_mut(conn)
            && imported.peer.owner_epoch <= owner_epoch
        {
            owner.clone_into(&mut imported.peer.owner);
            imported.peer.owner_epoch = owner_epoch;
        }
    }

    pub fn merge(&mut self, other: Self) {
        for (conn, imported) in other.peers {
            match self.peers.get_mut(&conn) {
                Some(existing) => {
                    if existing.peer.owner_epoch < imported.peer.owner_epoch {
                        existing.peer = imported.peer;
                    }
                    if existing.attachment.is_none() {
                        existing.attachment = imported.attachment;
                        existing.seeded = imported.seeded;
                    }
                    existing.estimate = existing.estimate.or(imported.estimate);
                    if existing.wants_until < imported.wants_until {
                        existing.wants = imported.wants;
                        existing.wants_until = imported.wants_until;
                    }
                    existing.provisional |= imported.provisional;
                }
                None => {
                    self.peers.insert(conn, imported);
                }
            }
        }
        for (move_id, until) in other.used {
            let kept = self.used.entry(move_id).or_insert(until);
            *kept = (*kept).max(until);
        }
        self.attachments = self.attachments.max(other.attachments);
    }

    pub fn regrant(&mut self, conn: &str, grants: PeerGrants) {
        if let Some(imported) = self.peers.get_mut(conn) {
            imported.peer.grants = grants;
        }
    }

    pub fn restate(&mut self, conn: &str, state: &[PeerFrame]) {
        if let Some(imported) = self.peers.get_mut(conn) {
            super::topology::restate_peer(&mut imported.peer, state);
        }
    }

    pub fn requalify(&mut self, conn: &str, claim: &str) {
        if let Some(imported) = self.peers.get_mut(conn) {
            requalify_peer(&mut imported.peer, claim);
        }
    }

    pub fn forget(&mut self, conn: &str) {
        self.peers.remove(conn);
    }

    pub fn contains(&self, conn: &str) -> bool {
        self.peers.contains_key(conn)
    }

    pub fn attached(&self, conn: &str) -> bool {
        self.peers
            .get(conn)
            .is_some_and(|imported| imported.attachment.is_some())
    }

    pub fn provisional(&self, conn: &str) -> bool {
        self.peers
            .get(conn)
            .is_some_and(|imported| imported.provisional)
    }

    pub fn ssrcs(&self) -> BTreeSet<u32> {
        self.peers
            .values()
            .flat_map(|imported| imported.peer.assignment.ssrcs())
            .collect()
    }

    pub fn seed(&mut self, message: &RoomMessage, now: Instant) -> bool {
        let RoomMessage::MoveSeed {
            conn,
            owner_epoch,
            downlink_bps,
            uplink_bps,
            rtt_ms,
            wants,
        } = message
        else {
            return false;
        };
        let Some(imported) = self.peers.get_mut(conn) else {
            return false;
        };
        if imported.peer.owner_epoch != *owner_epoch {
            return false;
        }
        imported.estimate = Some(EstimateSeed {
            downlink_bps: *downlink_bps,
            uplink_bps: *uplink_bps,
            rtt_ms: *rtt_ms,
        });
        imported.wants.clone_from(wants);
        imported.wants_until = Some(now + SEEDED_WANTS_FOR);
        true
    }

    pub fn seeded_wants(&self, conn: &str, now: Instant) -> &[LinkWant] {
        self.peers
            .get(conn)
            .filter(|imported| imported.wants_until.is_some_and(|until| now < until))
            .map_or(&[], |imported| imported.wants.as_slice())
    }

    pub fn deliver_seed(
        &mut self,
        conn: &str,
        apply: impl FnOnce(&PeerSnapshot, EstimateSeed) -> bool,
    ) -> bool {
        let Some(imported) = self.peers.get_mut(conn) else {
            return false;
        };
        if imported.attachment.is_none() || imported.seeded {
            return false;
        }
        let Some(estimate) = imported.estimate else {
            return false;
        };
        imported.seeded = apply(&imported.peer, estimate);
        imported.seeded
    }

    pub fn admit(
        &mut self,
        token_conn: &str,
        claim: Option<&MigrateClaim>,
        identify: Option<&IdentifyMove>,
        expires_at: Option<Instant>,
        now: Instant,
    ) -> Result<Option<BindPlan>, ArrivalRefusal> {
        self.admit_ticket(token_conn, claim, identify, expires_at, "", now)
    }

    pub fn admit_ticket(
        &mut self,
        token_conn: &str,
        claim: Option<&MigrateClaim>,
        identify: Option<&IdentifyMove>,
        expires_at: Option<Instant>,
        ticket: &str,
        now: Instant,
    ) -> Result<Option<BindPlan>, ArrivalRefusal> {
        self.used.retain(|_, until| *until > now);
        let claim_moves = claim.is_some_and(MigrateClaim::is_move);
        let (claim, identify) = match (claim_moves, identify) {
            (false, None) => return Ok(None),
            (true, None) => return Err(ArrivalRefusal::MoveWithoutIdentify),
            (false, Some(_)) => return Err(ArrivalRefusal::IdentifyWithoutClaim),
            (true, Some(identify)) => (claim.expect("a moving claim is present"), identify),
        };
        if expires_at.is_some_and(|expires_at| now >= expires_at) {
            return Err(ArrivalRefusal::Expired);
        }
        let spent = format!("{}\n{token_conn}\n{ticket}", identify.move_id);
        if self.used.contains_key(&spent) {
            return Err(ArrivalRefusal::Replay);
        }
        let imported = self
            .peers
            .get_mut(token_conn)
            .ok_or(ArrivalRefusal::UnknownPeer)?;
        claim
            .admits(
                token_conn,
                Some(identify),
                Some(imported.peer.imported_mover()),
            )
            .map_err(ArrivalRefusal::Admission)?;
        let rescue = claim.kind == MigrateClaimKind::Rescue;
        if !rescue && imported.attachment.is_some() {
            return Err(ArrivalRefusal::AlreadyAttached);
        }
        self.attachments += 1;
        let attachment = self.attachments;
        let supersedes = imported.attachment.replace(attachment);
        imported.seeded = imported.estimate.is_some();
        imported.provisional = rescue;
        self.used
            .insert(spent, expires_at.unwrap_or(now + MOVE_ID_MEMORY));
        Ok(Some(BindPlan {
            conn: imported.peer.conn.clone(),
            user_id: imported.peer.user_id.clone(),
            move_id: Arc::from(identify.move_id.as_str()),
            kind: identify.kind,
            assignment: imported.peer.assignment.clone(),
            video_settled: !rescue,
            keyframe_at_bind: rescue,
            forward_audio_at_ready: true,
            estimate: imported.estimate,
            supersedes,
            attachment,
            limits_revision: imported.peer.qos.as_ref().map_or(0, |qos| qos.revision),
            qos_holds: kept_holds(imported.peer.qos.as_ref(), &imported.peer.published),
        }))
    }

    pub fn confirm(&mut self, conn: &str) -> bool {
        self.peers
            .get_mut(conn)
            .map(|imported| std::mem::take(&mut imported.provisional))
            .unwrap_or(false)
    }

    pub fn detach(&mut self, conn: &str, attachment: u64) -> bool {
        match self.peers.get_mut(conn) {
            Some(imported) if imported.attachment == Some(attachment) => {
                imported.attachment = None;
                imported.seeded = false;
                imported.provisional = false;
                true
            }
            _ => false,
        }
    }
}
