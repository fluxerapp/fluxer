// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use tokio::time::Instant;

use fluxer_voice_dave::server::{
    DAVE_MIRROR_SCHEMA, HandoverContext, Roster as DaveRoster, SealTo,
};
use fluxer_voice_protocol::link::room::{
    DaveRosterMember, PeerLeftReason, PeerRemoval, RoomDelta, RoomMessage,
};
use fluxer_voice_protocol::link::snapshot::{
    CodecState, ForwardSet, LinkWant, MediaAssignment as WireAssignment, PeerFrame, PeerGrants,
    PeerSnapshot, PendingControl, ResumeState, RoomSnapshot, StrikeEntry, TokenRecord,
    VideoAssignment,
};
use fluxer_voice_protocol::migrate::claim::MoveProofSeed;
use fluxer_voice_protocol::migrate::control::{MoveMode, SourceKey};
use fluxer_voice_protocol::signalling::VoiceMediaSource;
use tokio::sync::{mpsc, oneshot};

use super::api::RosterKey;
use super::permissions::GrantUpdate;
use super::room::Room;
use super::roster::Peer;
use crate::migrate::legacy::Restore;
use crate::qos::strikes::{StrikeKey, StrikeSource, Strikes};
use crate::sfu::session::screen_audio_ssrc;
use crate::signalling::resume::ServerFrame;

const STRIKE_SOURCES: [StrikeSource; 5] = [
    StrikeSource::Screen,
    StrikeSource::Camera,
    StrikeSource::Mic,
    StrikeSource::ScreenAudio,
    StrikeSource::Report,
];

#[derive(Debug)]
pub struct SnapshotSeal {
    pub recipient: [u8; fluxer_voice_protocol::migrate::VOICE_MIGRATE_HPKE_PUBLIC_KEY_BYTES],
    pub move_id: String,
}

#[derive(Debug)]
pub struct SnapshotRequest {
    pub home: String,
    pub topology_epoch: u64,
    pub home_epoch: u64,
    pub owners: BTreeMap<String, (String, u64)>,
    pub forward_set: ForwardSet,
    pub seal: Option<SnapshotSeal>,
    pub now_ms: u64,
    pub replicate: Option<mpsc::UnboundedSender<Tapped>>,
    pub mark: Option<u64>,
}

pub type SnapshotReply = oneshot::Sender<Result<RoomSnapshot, SnapshotError>>;

#[derive(Debug)]
pub enum Tapped {
    Delta(RoomDelta),
    Snapshot {
        snapshot: Box<RoomSnapshot>,
        pin: u64,
        reply: SnapshotReply,
    },
    Barrier(DeliveryRelease),
    Relay {
        conn: String,
        message: RoomMessage,
    },
}

#[derive(Debug)]
pub struct DeliveryRelease {
    barrier: u64,
    to: mpsc::UnboundedSender<u64>,
}

impl DeliveryRelease {
    pub fn new(barrier: u64, to: mpsc::UnboundedSender<u64>) -> Self {
        Self { barrier, to }
    }
}

impl Drop for DeliveryRelease {
    fn drop(&mut self) {
        let _ = self.to.send(self.barrier);
    }
}

#[derive(Debug)]
struct GateBatch {
    barrier: u64,
    released: bool,
    frames: Vec<(RosterKey, ServerFrame)>,
}

#[derive(Debug)]
pub struct DeliveryGate {
    releases: mpsc::UnboundedSender<u64>,
    released: mpsc::UnboundedReceiver<u64>,
    next_barrier: u64,
    waiting: VecDeque<GateBatch>,
}

impl Default for DeliveryGate {
    fn default() -> Self {
        let (releases, released) = mpsc::unbounded_channel();
        Self {
            releases,
            released,
            next_barrier: 0,
            waiting: VecDeque::new(),
        }
    }
}

impl DeliveryGate {
    fn barrier(&mut self) -> (u64, DeliveryRelease) {
        self.next_barrier += 1;
        let barrier = self.next_barrier;
        (
            barrier,
            DeliveryRelease::new(barrier, self.releases.clone()),
        )
    }

    fn hold(&mut self, key: &RosterKey, frame: ServerFrame) -> Option<ServerFrame> {
        match self.waiting.back_mut() {
            Some(batch) => {
                batch.frames.push((key.clone(), frame));
                None
            }
            None => Some(frame),
        }
    }

    fn release(&mut self, barrier: u64) {
        if let Some(batch) = self
            .waiting
            .iter_mut()
            .find(|batch| batch.barrier == barrier)
        {
            batch.released = true;
        }
    }

    fn take_released(&mut self) -> Vec<(RosterKey, ServerFrame)> {
        while let Ok(barrier) = self.released.try_recv() {
            self.release(barrier);
        }
        let mut frames = Vec::new();
        while self.waiting.front().is_some_and(|batch| batch.released) {
            frames.extend(self.waiting.pop_front().expect("the front exists").frames);
        }
        frames
    }

    fn take_all(&mut self) -> Vec<(RosterKey, ServerFrame)> {
        self.waiting
            .drain(..)
            .flat_map(|batch| batch.frames)
            .collect()
    }

    pub fn holding(&self) -> usize {
        self.waiting.iter().map(|batch| batch.frames.len()).sum()
    }

    pub async fn next_release(&mut self) -> u64 {
        self.released
            .recv()
            .await
            .expect("the gate keeps its own release sender")
    }
}

#[derive(Debug)]
pub struct Replicating {
    deltas: mpsc::UnboundedSender<Tapped>,
    home: String,
    started: Instant,
    started_ms: u64,
    peers: BTreeMap<String, PeerGrants>,
    moved: BTreeSet<String>,
    removed: BTreeMap<String, PeerRemoval>,
    sink_wants: BTreeMap<String, Vec<LinkWant>>,
    roster: Option<Vec<DaveRosterMember>>,
    barrier_due: bool,
}

pub fn restored_grants(restore: &Restore) -> GrantUpdate {
    GrantUpdate {
        mute: restore.grants.server_mute.then_some(true),
        deaf: restore.grants.server_deaf.then_some(true),
        ..GrantUpdate::default()
    }
}

pub fn restored_claim(restore: &Restore) -> Option<fluxer_voice_protocol::qos::QosClaim> {
    let value: serde_json::Value = serde_json::from_str(&restore.qos.as_ref()?.claim).ok()?;
    fluxer_voice_protocol::qos::QosClaim::from_value(&value).ok()
}

pub fn kept_strikes(entries: &[StrikeEntry], now_ms: u64) -> Vec<(StrikeSource, Strikes)> {
    let mut kept: BTreeMap<&'static str, (StrikeSource, Strikes)> = BTreeMap::new();
    for entry in entries {
        let Some((label, kind)) = entry.kind.split_once(':') else {
            continue;
        };
        let Some(source) = STRIKE_SOURCES
            .into_iter()
            .find(|source| source.label() == label)
        else {
            continue;
        };
        let (_, strikes) = kept
            .entry(source.label())
            .or_insert_with(|| (source, Strikes::default()));
        let until = now_ms.saturating_add(entry.expires_in_ms);
        match kind {
            "pause" => strikes.pauses = entry.count,
            "revoke" => strikes.revokes = entry.count,
            "report" => strikes.reports = entry.count,
            "blocked" => strikes.blocked_until_ms = Some(until),
            _ => continue,
        }
        strikes.expires_ms = strikes.expires_ms.max(until);
    }
    kept.into_values().collect()
}

fn roster_members(roster: &DaveRoster) -> Vec<DaveRosterMember> {
    roster
        .values()
        .map(|view| DaveRosterMember {
            user_id: view.user_id.clone(),
            conn: view.session_id.clone(),
            roster_pending: view.roster_pending,
            dave_protocol_version: view.dave_protocol_version,
        })
        .collect()
}

#[derive(Debug, thiserror::Error, Eq, PartialEq)]
pub enum SnapshotError {
    #[error("the room is stopping")]
    Stopping,
    #[error("the dave mirror could not be exported")]
    Dave,
    #[error("peer {0} has an assignment a snapshot cannot fit")]
    Assignment(String),
    #[error("the room does not replicate, so no snapshot can be placed in its stream")]
    NotReplicating,
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct RoomFacts {
    pub sessions: BTreeMap<MoveMode, u32>,
    pub native_desktop_sessions: u32,
    pub publishers: BTreeMap<SourceKey, u32>,
    pub classes: BTreeMap<String, u32>,
    pub dave_epoch: u64,
    pub dave_round: Option<u64>,
    pub ssrcs: Vec<u32>,
}

#[derive(Debug)]
pub enum MigRoomCommand {
    Snapshot {
        request: Box<SnapshotRequest>,
        reply: SnapshotReply,
    },
    Facts {
        reply: oneshot::Sender<RoomFacts>,
    },
}

pub(super) fn grants(peer: &Peer) -> PeerGrants {
    let grant = peer.entry.grant;
    PeerGrants {
        speak: grant.speak,
        stream: grant.stream,
        subscribe: grant.subscribe,
        video: grant.video,
        priority_speaker: grant.priority_speaker,
        server_mute: grant.mute,
        server_deaf: grant.deaf,
    }
}

pub(super) fn assignment(peer: &Peer) -> Result<WireAssignment, SnapshotError> {
    let media = &peer.media;
    let refused = || SnapshotError::Assignment(peer.entry.key.connection_id.clone());
    if media.base_ssrc == 0 {
        return Err(refused());
    }
    let screen_audio = if media.screen_audio_ssrc == 0 {
        screen_audio_ssrc(media.base_ssrc)
    } else {
        media.screen_audio_ssrc
    };
    let mut video = Vec::with_capacity(media.layers.len());
    for layer in &media.layers {
        if layer.ssrc == 0 || layer.rtx_ssrc == 0 {
            return Err(refused());
        }
        let active = match layer.source {
            VoiceMediaSource::Camera => peer.published.camera.as_ref(),
            VoiceMediaSource::Screen => peer.published.screen.as_ref(),
        }
        .is_some_and(|state| {
            state
                .streams
                .iter()
                .any(|stream| stream.ssrc == layer.ssrc && stream.active)
        });
        video.push(VideoAssignment {
            source: layer.source,
            rid: layer.rid.clone(),
            ssrc: layer.ssrc,
            rtx_ssrc: layer.rtx_ssrc,
            active,
        });
    }
    Ok(WireAssignment {
        audio_ssrc: media.base_ssrc,
        screen_audio_ssrc: screen_audio,
        video,
    })
}

fn published(peer: &Peer) -> Vec<SourceKey> {
    let media = &peer.published;
    [
        (media.microphone.is_some(), SourceKey::Microphone),
        (media.camera.is_some(), SourceKey::Camera),
        (media.screen.is_some(), SourceKey::Screen),
        (media.soundshare.is_some(), SourceKey::ScreenAudio),
    ]
    .into_iter()
    .filter_map(|(live, source)| live.then_some(source))
    .collect()
}

pub(super) fn codecs(peer: &Peer) -> CodecState {
    let kept = |codec: &str| (!codec.is_empty()).then(|| codec.to_owned());
    CodecState {
        audio: crate::signalling::ready::AUDIO_CODEC.to_owned(),
        video: kept(&peer.video_codec),
        screen_video: kept(&peer.screen_codec),
        backup_video: peer.backup_codec.map(str::to_owned),
        backup_video_quality: peer.backup_codec.map(|_| peer.backup_quality),
    }
}

fn strike_entries(
    strikes: crate::qos::strikes::Strikes,
    source: StrikeSource,
    now_ms: u64,
) -> Vec<StrikeEntry> {
    let expires_in_ms = strikes.expires_ms.saturating_sub(now_ms);
    let mut entries: Vec<StrikeEntry> = [
        ("pause", strikes.pauses),
        ("revoke", strikes.revokes),
        ("report", strikes.reports),
    ]
    .into_iter()
    .filter(|(_, count)| *count > 0)
    .map(|(kind, count)| StrikeEntry {
        kind: format!("{}:{kind}", source.label()),
        count,
        expires_in_ms,
    })
    .collect();
    if let Some(until) = strikes.blocked_until_ms.filter(|until| *until > now_ms) {
        entries.push(StrikeEntry {
            kind: format!("{}:blocked", source.label()),
            count: 1,
            expires_in_ms: until - now_ms,
        });
    }
    entries
}

fn resume_state(peer: &Peer, now: Instant) -> ResumeState {
    if peer.session().is_some() {
        return ResumeState::Attached;
    }
    let deadline_ms = peer.replay.grace_deadline().map_or(0, |deadline| {
        deadline.saturating_duration_since(now).as_millis()
    });
    ResumeState::Suspended {
        deadline_ms: u32::try_from(deadline_ms).unwrap_or(u32::MAX),
    }
}

impl Room {
    pub(super) fn peer_snapshot(
        &self,
        peer: &Peer,
        request: &SnapshotRequest,
        now: Instant,
    ) -> Result<PeerSnapshot, SnapshotError> {
        let key = &peer.entry.key;
        let (owner, owner_epoch) = request
            .owners
            .get(&key.connection_id)
            .cloned()
            .unwrap_or_else(|| (request.home.clone(), 1));
        let token = &peer.control.token;
        let room = self.id.0.as_str();
        let strikes = STRIKE_SOURCES
            .into_iter()
            .flat_map(|source| {
                let counted = self.deps.qos.strikes(
                    &StrikeKey {
                        user_id: key.user_id,
                        room: room.to_owned(),
                        source,
                    },
                    request.now_ms,
                );
                strike_entries(counted, source, request.now_ms)
            })
            .collect();
        Ok(PeerSnapshot {
            user_id: key.user_id.to_string(),
            conn: key.connection_id.clone(),
            owner,
            owner_epoch,
            token: TokenRecord {
                jtis: vec![token.jti.clone()],
                token_nonce: token.jti.clone(),
                issued_at: token.iat,
                authorized_us: Some(token.authorized_us),
            },
            move_proof_seed: token.move_seed.clone().unwrap_or_else(unprovable_seed),
            grants: grants(peer),
            assignment: assignment(peer)?,
            published: published(peer),
            codecs: codecs(peer),
            media_capabilities: 0,
            native_desktop: peer
                .qos
                .as_ref()
                .is_some_and(|qos| qos.client_class() == "desktop_native"),
            platform: peer.platform,
            migrate_negotiated: token.migrate,
            qos: peer.qos.as_ref().and_then(super::qos::PeerQos::snapshot),
            ladder: Vec::new(),
            strikes,
            verifier: Vec::new(),
            resume: resume_state(peer, now),
            state: super::media::peer_frames(key, peer),
        })
    }

    pub(super) fn mig_snapshot(
        &mut self,
        request: &SnapshotRequest,
    ) -> Result<RoomSnapshot, SnapshotError> {
        if self.stopping.is_some() {
            return Err(SnapshotError::Stopping);
        }
        let now = Instant::now();
        let peers = self
            .roster
            .peers()
            .filter(|peer| peer.removal_retry.is_none() && peer.leaving.is_none())
            .map(|peer| self.peer_snapshot(peer, request, now))
            .collect::<Result<Vec<_>, _>>()?;
        let local: BTreeSet<&str> = peers.iter().map(|peer| peer.conn.as_str()).collect();
        let sink_wants = self.mig_sink_wants(&local);
        let mut peers = peers;
        peers.extend(self.remote_snapshots(request));
        let conns: BTreeSet<&str> = peers.iter().map(|peer| peer.conn.as_str()).collect();
        let room = self.id.0.clone();
        let dave = match &request.seal {
            Some(seal) => self.dave.export(
                DAVE_MIRROR_SCHEMA,
                Some(SealTo {
                    recipient: &seal.recipient,
                    context: HandoverContext {
                        room: &room,
                        move_id: &seal.move_id,
                        home_epoch: request.home_epoch,
                    },
                }),
            ),
            None => self.dave.export(DAVE_MIRROR_SCHEMA, None),
        }
        .map_err(|_| SnapshotError::Dave)?
        .ok_or(SnapshotError::Dave)?;
        if let Some(deltas) = request.replicate.clone() {
            self.dave.replicate(true);
            self.replicating = Some(Replicating {
                deltas,
                home: request.home.clone(),
                started: Instant::now(),
                started_ms: request.now_ms,
                peers: peers
                    .iter()
                    .map(|peer| (peer.conn.clone(), peer.grants))
                    .collect(),
                moved: BTreeSet::new(),
                removed: BTreeMap::new(),
                sink_wants: sink_wants
                    .iter()
                    .map(|entry| (entry.subscriber.clone(), entry.wants.clone()))
                    .collect(),
                roster: None,
                barrier_due: false,
            });
        }
        let mut forward_set = request.forward_set.clone();
        forward_set
            .speakers
            .retain(|speaker| conns.contains(speaker.as_str()));
        forward_set
            .priority
            .retain(|speaker| conns.contains(speaker.as_str()));
        Ok(RoomSnapshot {
            room,
            home: request.home.clone(),
            topology_epoch: request.topology_epoch,
            home_epoch: request.home_epoch,
            codecs: Vec::new(),
            sink_wants,
            forward_set,
            qos_room: None,
            room_ssrcs: Vec::new(),
            peers,
            pending: PendingControl::default(),
            dave,
            replication_seq: 0,
        })
    }

    fn mig_marked_snapshot(&mut self, request: &SnapshotRequest, pin: u64, reply: SnapshotReply) {
        assert!(request.replicate.is_none());
        self.mig_replicate();
        if self.replicating.is_none() {
            let _ = reply.send(Err(SnapshotError::NotReplicating));
            return;
        }
        let snapshot = match self.mig_snapshot(request) {
            Ok(snapshot) => snapshot,
            Err(error) => {
                let _ = reply.send(Err(error));
                return;
            }
        };
        let Some(replicating) = &mut self.replicating else {
            let _ = reply.send(Err(SnapshotError::NotReplicating));
            return;
        };
        replicating.roster = None;
        let tapped = Tapped::Snapshot {
            snapshot: Box::new(snapshot),
            pin,
            reply,
        };
        if let Err(mpsc::error::SendError(tapped)) = replicating.deltas.send(tapped) {
            self.stop_replicating();
            if let Tapped::Snapshot { reply, .. } = tapped {
                let _ = reply.send(Err(SnapshotError::NotReplicating));
            }
            return;
        }
        self.mig_sync_rosters();
    }

    pub(super) fn mig_moved(&mut self, key: &RosterKey) {
        if let Some(replicating) = &mut self.replicating {
            replicating.moved.insert(key.connection_id.clone());
        }
    }

    pub(super) fn mig_qos_peer(&mut self, conn: &str, claim: String) {
        self.replicate(RoomDelta::QosPeer {
            conn: conn.to_owned(),
            claim,
        });
    }

    pub(super) fn mig_refresh(&mut self, conn: &str) {
        if let Some(replicating) = &mut self.replicating {
            replicating.peers.remove(conn);
        }
    }

    pub(super) fn mig_removed(&mut self, key: &RosterKey, removal: PeerRemoval) {
        if let Some(replicating) = &mut self.replicating {
            replicating
                .removed
                .insert(key.connection_id.clone(), removal);
        }
    }

    pub(super) fn replicating_home(&self) -> Option<std::sync::Arc<str>> {
        self.replicating
            .as_ref()
            .map(|replicating| std::sync::Arc::from(replicating.home.as_str()))
    }

    pub(super) fn mig_relay(&mut self, conn: &str, message: RoomMessage) {
        let sent = self.replicating.as_ref().is_some_and(|replicating| {
            replicating
                .deltas
                .send(Tapped::Relay {
                    conn: conn.to_owned(),
                    message,
                })
                .is_ok()
        });
        if !sent {
            self.stop_replicating();
        }
    }

    fn remote_snapshots(&self, request: &SnapshotRequest) -> Vec<PeerSnapshot> {
        let Some(span) = self.span.as_ref().filter(|span| !span.is_satellite()) else {
            return Vec::new();
        };
        span.remotes
            .values()
            .map(|remote| {
                let mut snapshot = remote.snapshot.clone();
                if let Some((owner, owner_epoch)) = request.owners.get(&snapshot.conn) {
                    snapshot.owner.clone_from(owner);
                    snapshot.owner_epoch = *owner_epoch;
                }
                snapshot
            })
            .collect()
    }

    pub(super) fn mig_sync_rosters(&mut self) {
        let members = roster_members(self.roster.dave());
        let changed = self
            .replicating
            .as_ref()
            .is_some_and(|replicating| replicating.roster.as_ref() != Some(&members));
        if !changed {
            return;
        }
        if !self.replicate(RoomDelta::DaveRoster {
            members: members.clone(),
        }) {
            return;
        }
        if let Some(replicating) = &mut self.replicating {
            replicating.roster = Some(members);
        }
    }

    pub(super) fn mig_sent_roster(&self) -> Option<DaveRoster> {
        self.replicating
            .as_ref()
            .and_then(|replicating| replicating.roster.as_deref())
            .map(super::span::dave_roster_of)
    }

    pub(super) fn stop_replicating_for_demote(&mut self) {
        self.replicating = None;
    }

    pub(super) fn mig_arm(
        &mut self,
        deltas: mpsc::UnboundedSender<Tapped>,
        home: &str,
        now_ms: u64,
        roster: Option<&DaveRoster>,
    ) {
        let peers = self
            .replica_peers()
            .map(|peer| (peer.entry.key.connection_id.clone(), grants(peer)))
            .chain(self.span.iter().flat_map(|span| {
                span.remotes
                    .values()
                    .map(|remote| (remote.snapshot.conn.clone(), remote.snapshot.grants))
            }))
            .collect();
        let sink_wants = self.mig_local_sink_wants();
        self.replicating = Some(Replicating {
            deltas,
            home: home.to_owned(),
            started: Instant::now(),
            started_ms: now_ms,
            peers,
            moved: BTreeSet::new(),
            removed: BTreeMap::new(),
            sink_wants,
            roster: roster.map(roster_members),
            barrier_due: false,
        });
    }

    pub(super) fn mig_sequence_unknown(&mut self, sequenced: &BTreeMap<String, PeerGrants>) {
        if let Some(replicating) = self.replicating.as_mut() {
            replicating
                .peers
                .retain(|conn, _| sequenced.contains_key(conn));
            for (conn, grants) in sequenced {
                replicating.peers.entry(conn.clone()).or_insert(*grants);
            }
        }
    }

    fn mig_local_sink_wants(&self) -> BTreeMap<String, Vec<LinkWant>> {
        let local: BTreeSet<&str> = self
            .replica_peers()
            .map(|peer| peer.entry.key.connection_id.as_str())
            .collect();
        self.mig_sink_wants(&local)
            .into_iter()
            .map(|entry| (entry.subscriber, entry.wants))
            .collect()
    }

    fn replica_peers(&self) -> impl Iterator<Item = &Peer> {
        self.roster
            .peers()
            .filter(|peer| peer.removal_retry.is_none() && peer.leaving.is_none())
    }

    pub(super) fn mig_peer_state(&mut self, conn: &str, frames: Vec<PeerFrame>) {
        if self
            .replicating
            .as_ref()
            .is_some_and(|replicating| replicating.peers.contains_key(conn))
        {
            self.replicate(RoomDelta::PeerState {
                conn: conn.to_owned(),
                frames,
            });
        }
    }

    fn replicate(&mut self, delta: RoomDelta) -> bool {
        let Some(replicating) = &mut self.replicating else {
            return false;
        };
        let gates = matches!(
            delta,
            RoomDelta::Dave { .. }
                | RoomDelta::DaveRoster { .. }
                | RoomDelta::PeerJoined(_)
                | RoomDelta::PeerLeft { .. }
        );
        if replicating.deltas.send(Tapped::Delta(delta)).is_ok() {
            replicating.barrier_due |= gates;
            return true;
        }
        self.stop_replicating();
        false
    }

    pub(super) fn stop_replicating(&mut self) {
        if self.replicating.take().is_some() {
            self.dave.replicate(false);
        }
    }

    pub(super) fn gate(&mut self, key: &RosterKey, frame: ServerFrame) -> Option<ServerFrame> {
        let due = self
            .replicating
            .as_mut()
            .is_some_and(|replicating| std::mem::take(&mut replicating.barrier_due));
        if due {
            let (barrier, release) = self.gate.barrier();
            let sent = self.replicating.as_ref().is_some_and(|replicating| {
                replicating.deltas.send(Tapped::Barrier(release)).is_ok()
            });
            if sent {
                self.gate.waiting.push_back(GateBatch {
                    barrier,
                    released: false,
                    frames: Vec::new(),
                });
            } else {
                self.stop_replicating();
            }
        }
        self.gate.hold(key, frame)
    }

    pub(super) fn gate_released(&mut self, barrier: u64) {
        self.gate.release(barrier);
        self.flush_gate();
    }

    pub(super) fn flush_gate(&mut self) {
        let frames = self.gate.take_released();
        for (key, frame) in frames {
            self.deliver_now(&key, frame);
        }
    }

    pub(super) fn flush_gate_all(&mut self) {
        let frames = self.gate.take_all();
        for (key, frame) in frames {
            self.deliver_now(&key, frame);
        }
    }

    pub(super) fn mig_dave_steps(&mut self) {
        if self.replicating.is_none() {
            return;
        }
        let replication = self.dave.take_replication();
        if replication.resync {
            self.stop_replicating();
            return;
        }
        for step in replication.steps {
            self.mig_sync_rosters();
            if self.replicating.is_none() || !self.replicate(RoomDelta::Dave { step }) {
                return;
            }
        }
    }

    pub(super) fn mig_replicate(&mut self) {
        let Some(replicating) = &self.replicating else {
            return;
        };
        let now = Instant::now();
        let request = SnapshotRequest {
            home: replicating.home.clone(),
            topology_epoch: 0,
            home_epoch: 0,
            owners: BTreeMap::new(),
            forward_set: ForwardSet::default(),
            seal: None,
            mark: None,
            now_ms: replicating.started_ms.saturating_add(
                u64::try_from(
                    now.saturating_duration_since(replicating.started)
                        .as_millis(),
                )
                .unwrap_or(u64::MAX),
            ),
            replicate: None,
        };
        let mut deltas = Vec::new();
        let current: BTreeMap<&str, &Peer> = self
            .replica_peers()
            .map(|peer| (peer.entry.key.connection_id.as_str(), peer))
            .collect();
        let remotes: BTreeMap<&str, &super::span::RemotePeer> = self
            .span
            .iter()
            .filter(|span| !span.is_satellite())
            .flat_map(|span| span.remotes.values())
            .map(|remote| (remote.snapshot.conn.as_str(), remote))
            .collect();
        let mut peers = replicating.peers.clone();
        for conn in replicating.peers.keys() {
            if !current.contains_key(conn.as_str()) && !remotes.contains_key(conn.as_str()) {
                peers.remove(conn);
                let (reason, removal) = if replicating.moved.contains(conn) {
                    (PeerLeftReason::Moved, None)
                } else if let Some(removal) = replicating.removed.get(conn) {
                    (PeerLeftReason::Removed, Some(removal.clone()))
                } else {
                    (PeerLeftReason::Left, None)
                };
                deltas.push(RoomDelta::PeerLeft {
                    conn: conn.clone(),
                    reason,
                    removal,
                });
            }
        }
        for (conn, peer) in &current {
            if remotes.contains_key(conn) {
                continue;
            }
            let now_grants = grants(peer);
            match replicating.peers.get(*conn) {
                None => {
                    if let Ok(snapshot) = self.peer_snapshot(peer, &request, now) {
                        peers.insert((*conn).to_owned(), now_grants);
                        deltas.push(RoomDelta::PeerJoined(Box::new(snapshot)));
                    }
                }
                Some(previous) if *previous != now_grants => {
                    peers.insert((*conn).to_owned(), now_grants);
                    deltas.push(RoomDelta::PeerGrants {
                        conn: (*conn).to_owned(),
                        grants: now_grants,
                    });
                }
                Some(_) => {}
            }
        }
        for (conn, remote) in &remotes {
            match replicating.peers.get(*conn) {
                None => {
                    peers.insert((*conn).to_owned(), remote.snapshot.grants);
                    deltas.push(RoomDelta::PeerJoined(Box::new(remote.snapshot.clone())));
                }
                Some(previous) if *previous != remote.snapshot.grants => {
                    peers.insert((*conn).to_owned(), remote.snapshot.grants);
                    deltas.push(RoomDelta::PeerGrants {
                        conn: (*conn).to_owned(),
                        grants: remote.snapshot.grants,
                    });
                }
                Some(_) => {}
            }
        }
        let sink_wants = self.mig_local_sink_wants();
        for (subscriber, wants) in &sink_wants {
            if replicating.sink_wants.get(subscriber) != Some(wants) {
                deltas.push(RoomDelta::SinkWants {
                    subscriber: subscriber.clone(),
                    wants: wants.clone(),
                });
            }
        }
        for subscriber in replicating.sink_wants.keys() {
            if !sink_wants.contains_key(subscriber) && peers.contains_key(subscriber) {
                deltas.push(RoomDelta::SinkWants {
                    subscriber: subscriber.clone(),
                    wants: Vec::new(),
                });
            }
        }
        if let Some(replicating) = &mut self.replicating {
            replicating.moved.retain(|conn| peers.contains_key(conn));
            replicating
                .removed
                .retain(|conn, _| peers.contains_key(conn));
            replicating.peers = peers;
            replicating.sink_wants = sink_wants;
        }
        for delta in deltas {
            if !self.replicate(delta) {
                return;
            }
        }
        self.mig_dave_steps();
        if self.stopping.is_some() {
            self.stop_replicating();
        }
    }

    pub(super) fn mig_facts(&mut self) -> RoomFacts {
        let mut facts = RoomFacts::default();
        for peer in self
            .roster
            .peers()
            .filter(|peer| peer.removal_retry.is_none())
        {
            let mode = if peer.control.token.migrate.is_some() {
                MoveMode::Seamless
            } else {
                MoveMode::Legacy
            };
            *facts.sessions.entry(mode).or_default() += 1;
            if let Some(qos) = peer.qos.as_ref() {
                if qos.client_class() == "desktop_native" {
                    facts.native_desktop_sessions += 1;
                }
                *facts.classes.entry(qos.class().to_string()).or_default() += 1;
            }
            for source in published(peer) {
                *facts.publishers.entry(source).or_default() += 1;
            }
        }
        facts.dave_epoch = self.dave.epoch();
        facts.dave_round = self.dave.committed_transition().map(u64::from);
        let mut ssrcs: BTreeSet<u32> = self
            .roster
            .peers()
            .filter_map(|peer| assignment(peer).ok())
            .flat_map(|assigned| assigned.ssrcs().collect::<Vec<u32>>())
            .collect();
        ssrcs.extend(
            self.span
                .iter()
                .flat_map(|span| span.remotes.values())
                .flat_map(|remote| remote.snapshot.assignment.ssrcs()),
        );
        facts.ssrcs = ssrcs.into_iter().collect();
        facts
    }

    pub(super) fn mig_command(&mut self, command: MigRoomCommand) {
        match command {
            MigRoomCommand::Snapshot { request, reply } => match request.mark {
                Some(pin) => self.mig_marked_snapshot(&request, pin, reply),
                None => {
                    let _ = reply.send(self.mig_snapshot(&request));
                }
            },
            MigRoomCommand::Facts { reply } => {
                let _ = reply.send(self.mig_facts());
            }
        }
    }
}

fn unprovable_seed() -> MoveProofSeed {
    let mut bytes = [0u8; 32];
    crate::entropy::fill(&mut bytes).expect("the operating system provides randomness");
    MoveProofSeed::from_bytes(bytes)
}
