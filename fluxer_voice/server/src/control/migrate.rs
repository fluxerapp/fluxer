// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, HashSet, VecDeque};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, OnceLock, Weak};
use std::time::{Duration, Instant};

use fluxer_voice_dave::server::handover::HandoverKeyPair;
use fluxer_voice_dave::server::{DaveRoom, HandoverContext, PeerView, Roster as DaveRoster};
use fluxer_voice_protocol::link::room::{
    PeerLeftReason, RelayDirection, RoomDelta, RoomMessage, RosterChange,
};
use fluxer_voice_protocol::link::snapshot::{ForwardSet, LinkWant, RoomSnapshot};
use fluxer_voice_protocol::link::{
    LINK_FEATURE_DAVE_WELCOMES, LinkHeartbeatAck, LinkProto, LinkRole,
};
use fluxer_voice_protocol::migrate::claim::{MigrateClaim, MigrateClaimKind};
use fluxer_voice_protocol::migrate::control::ParticipantEventEpochs;
use fluxer_voice_protocol::migrate::control::{
    AdminState, LeaseOutcome, MIG_EVENTS_LIMIT_MAX, MIG_INVENTORY_LIMIT_MAX, MigAbort, MigDemote,
    MigEvent, MigEventKind, MigEvents, MigHandedOff, MigHandoff, MigInventory, MigInventoryPage,
    MigLease, MigLeaseResult, MigLink, MigNodeState, MigParticipantResult, MigParticipants,
    MigPing, MigPrepare, MigPrepared, MigPromote, MigRefusal, MigRoomInventory, MigRoomStatus,
    MigSpanReady, MigStatus, MigStatusReply, MigUnlink, MigrateMode, MoveMode, OwnerEntry,
    ParticipantOutcome, PromoteCause, Reservation, RoomRole as WireRole,
};
use fluxer_voice_protocol::migrate::wire::IdentifyMove;
use fluxer_voice_protocol::migrate::{
    VOICE_MIGRATE_CAPABILITY, VoiceSpanLimits, voice_migrate_room_valid,
};
use fluxer_voice_protocol::qos::QosVersion;
use serde::Serialize;
use sha2::{Digest, Sha256};
use subtle::ConstantTimeEq;
use tokio::sync::{Notify, mpsc, watch};
use tokio_util::sync::CancellationToken;

use crate::channel::api::{ChannelCommand, ChannelHandle, ParticipantsReply, RoomId};
use crate::channel::migrate::{
    DeliveryRelease, MigRoomCommand, RoomFacts, SnapshotRequest, SnapshotSeal, Tapped,
};
use crate::channel::span::{
    Demoted, GroupContinuity, Promotion, SatelliteReseed, SatelliteSeed, SpanBinder, SpanCommand,
};
use crate::channel::stage::StageCommand;
use crate::control::outbox::EventGate;
use crate::control::view::{ControlRooms, ROOM_REPLY_TIMEOUT, parse_identity};
use crate::migrate::arrival::{
    Arrival, ArrivalDesk, ArrivalRefusal, Arrivals, ready_move, switched_metadata,
};
use crate::migrate::dave_relay::{
    RelayRefusal, accept_at_home, deliver_at_satellite, fanout_at_satellite, relay_to_home,
    welcomes_as_relays, welcomes_at_satellite,
};
use crate::migrate::handhome::{HandHome, HandHomeRefusal, HoldAction, StatusVerdict};
use crate::migrate::lease::Authority;
use crate::migrate::legacy::{CLOSES_PER_SECOND_DEFAULT, ClosePacer, RejoinWatch, Restore};
use crate::migrate::link::{
    LinkConnection, OpenedRoom, RoomOutbound, RoomReceiver, RoomSender, RoomStream, room_outbound,
};
use crate::migrate::link_media::{LinkMedia, MediaPeer, MediaView, SpeakingHost};
use crate::migrate::link_refusal::{LinkRefusal, LinkRefused, room_hash};
use crate::migrate::metrics::{MigGauges, MigMetrics};
use crate::migrate::plane::{LinkHost, LinkPlane};
use crate::migrate::replication::ReplicaState;
use crate::migrate::snapshot::{SnapshotExport, SsrcIndex, export_snapshot, import_snapshot};
use crate::migrate::span::{Applied, RoomSpan, SpanRefusal, SpanRole, SpeakingOutcome, SwapAnswer};
use crate::migrate::speakers::{SpeakingEdge, replicated_class};
use crate::migrate::tombstone::Tombstones;
use crate::migrate::topology::{OwnerRecord, RoomRole, RoomTopology};

#[path = "mig_moves.rs"]
mod mig_moves;

pub const MIG_EVENTS_RING_MAX: usize = 4_096;
pub const ROLE_RELEASES_MAX: usize = 4_096;
pub const ROLE_RELEASE_TTL: Duration = Duration::from_secs(60);
pub const SPAN_READY_TIMEOUT: Duration = Duration::from_secs(10);
pub const LINK_BUDGET: Duration = Duration::from_secs(8);
pub const REPLICATION_HELD_RETRY: Duration = Duration::from_millis(100);
pub const REPLICATION_LOG_MAX: usize = 4_096;
pub const RESYNC_BACKOFF: Duration = Duration::from_secs(1);
pub const RESYNC_BACKOFF_MAX: Duration = Duration::from_secs(8);
pub const SPAN_EARLY_MAX: usize = 4_096;

pub const SPAN_LAPSE_GRACE: Duration = Duration::from_secs(5);
pub const SPAN_LAPSE_HOLD: Duration = Duration::from_secs(15);
pub const RELAY_STALL_MAX: Duration = Duration::from_secs(1);
pub const UPLINK_PARK_RETRY: Duration = Duration::from_millis(20);

fn sequenced_seq(message: &RoomMessage) -> Option<u64> {
    match message {
        RoomMessage::Delta { seq, .. }
        | RoomMessage::OwnerChange { seq, .. }
        | RoomMessage::Topology { seq, .. } => Some(*seq),
        _ => None,
    }
}

const fn rearranges_media(message: &RoomMessage) -> bool {
    match message {
        RoomMessage::SnapshotSent { .. }
        | RoomMessage::SpanReady { .. }
        | RoomMessage::Delta { .. }
        | RoomMessage::OwnerChange { .. }
        | RoomMessage::HandoffSeq { .. }
        | RoomMessage::Demote { .. }
        | RoomMessage::ContinuityHandoff { .. }
        | RoomMessage::Roster(_)
        | RoomMessage::Unlink { .. }
        | RoomMessage::Abort { .. }
        | RoomMessage::MoveSwitched { .. }
        | RoomMessage::MoveClosed { .. }
        | RoomMessage::MoveSeed { .. }
        | RoomMessage::SwapRequest { .. }
        | RoomMessage::Topology { .. } => true,
        RoomMessage::ReplicationAck { .. }
        | RoomMessage::ForwardedOp { .. }
        | RoomMessage::ForwardEnd { .. }
        | RoomMessage::DeciderTransfer { .. }
        | RoomMessage::DaveRelay { .. }
        | RoomMessage::DaveFanout { .. }
        | RoomMessage::DaveWelcomes { .. }
        | RoomMessage::SpeakingEdge { .. }
        | RoomMessage::Wants { .. }
        | RoomMessage::Feedback { .. }
        | RoomMessage::ForwardSet(_)
        | RoomMessage::SwapAnswer { .. }
        | RoomMessage::SsrcYield { .. } => false,
    }
}

fn resync_backoff(failures: u32) -> Duration {
    RESYNC_BACKOFF
        .saturating_mul(1u32 << failures.min(3))
        .min(RESYNC_BACKOFF_MAX)
}

struct PinGuard {
    desk: Weak<MigDesk>,
    room: String,
    pin: u64,
}

impl Drop for PinGuard {
    fn drop(&mut self) {
        if let Some(desk) = self.desk.upgrade() {
            desk.unpin(&self.room, self.pin);
        }
    }
}

struct ResyncMark {
    node: Arc<str>,
    room_tag: u32,
    schema: u16,
    peer_frames_with_limits: bool,
    export: Option<SnapshotExport>,
}

impl std::fmt::Debug for ResyncMark {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("ResyncMark")
            .field("node", &self.node)
            .field("room_tag", &self.room_tag)
            .field("announced", &self.export.is_some())
            .finish()
    }
}

#[derive(Debug)]
struct Resync {
    next_at: Instant,
    failures: u32,
    running: bool,
    sent_at: Option<Instant>,
}

#[derive(Debug, Default)]
pub struct ApiFeatures {
    migrate: AtomicBool,
    evacuate: AtomicBool,
}

impl ApiFeatures {
    pub fn set(&self, migrate: bool, evacuate: bool) {
        self.migrate.store(migrate, Ordering::Release);
        self.evacuate.store(evacuate, Ordering::Release);
    }

    pub fn migrate(&self) -> bool {
        self.migrate.load(Ordering::Acquire)
    }

    pub fn evacuate(&self) -> bool {
        self.evacuate.load(Ordering::Acquire)
    }
}

#[derive(Debug)]
struct Preparing {
    move_id: String,
    source: String,
    reservation: Reservation,
    until: Instant,
    keys: HandoverKeyPair,
}

#[derive(Debug)]
struct RoomLink {
    peer: Arc<str>,
    room_tag: u32,
    link: Weak<LinkConnection>,
    outbound: RoomOutbound,
    stop: CancellationToken,
}

impl RoomLink {
    fn send(&self, message: RoomMessage) -> bool {
        self.outbound.send(message)
    }

    fn has(&self, feature: &str) -> bool {
        self.link
            .upgrade()
            .is_some_and(|link| link.agreement().has(feature))
    }
}

enum Uplinked {
    Send(RoomOutbound, RoomMessage),
    Park(RoomMessage),
    Hold(RoomMessage),
    Drop,
}

type Parked = BTreeMap<String, VecDeque<(Instant, RoomMessage)>>;
type Held = VecDeque<(Instant, RoomMessage)>;

impl Drop for RoomLink {
    fn drop(&mut self) {
        self.stop.cancel();
    }
}

struct Replica {
    dave: DaveRoom,
    arrivals: Arrivals,
    ssrcs: Vec<u32>,
    imported_at: Instant,
    roster: Option<DaveRoster>,
    sink_wants: BTreeMap<String, Vec<LinkWant>>,
}

impl Replica {
    fn apply(
        &mut self,
        room: &str,
        delta: RoomDelta,
        ssrcs: &mut BTreeMap<u32, String>,
    ) -> Result<Option<Restore>, ()> {
        let applied = match delta {
            RoomDelta::PeerJoined(peer) => {
                let previous: Vec<u32> = match self.arrivals.peer(&peer.conn) {
                    Some(stored) if stored.owner_epoch > peer.owner_epoch => return Ok(None),
                    Some(stored) => stored.assignment.ssrcs().collect(),
                    None => Vec::new(),
                };
                let owned: Vec<u32> = peer.assignment.ssrcs().collect();
                if DeskSsrcs(ssrcs).reserve_room_ssrcs(room, &owned).is_err() {
                    return Err(());
                }
                let stale: Vec<u32> = previous
                    .into_iter()
                    .filter(|ssrc| !owned.contains(ssrc))
                    .collect();
                DeskSsrcs(ssrcs).release_room_ssrcs(room, &stale);
                self.ssrcs.retain(|ssrc| !stale.contains(ssrc));
                self.ssrcs.extend(owned);
                self.ssrcs.sort_unstable();
                self.ssrcs.dedup();
                self.arrivals.import(*peer);
                true
            }
            RoomDelta::PeerLeft { conn, reason, .. } => {
                let restore = self.arrivals.peer(&conn).map(|peer| {
                    let owned: Vec<u32> = peer.assignment.ssrcs().collect();
                    DeskSsrcs(ssrcs).release_room_ssrcs(room, &owned);
                    self.ssrcs.retain(|ssrc| !owned.contains(ssrc));
                    Restore {
                        user_id: peer.user_id.clone(),
                        conn: peer.conn.clone(),
                        grants: peer.grants,
                        qos: peer.qos.clone(),
                        published: peer.published.clone(),
                        ladder: peer.ladder.clone(),
                        strikes: peer.strikes.clone(),
                    }
                });
                self.arrivals.forget(&conn);
                self.sink_wants.remove(&conn);
                return Ok(restore.filter(|_| reason == PeerLeftReason::Moved));
            }
            RoomDelta::PeerGrants { conn, grants } => {
                self.arrivals.regrant(&conn, grants);
                true
            }
            RoomDelta::PeerState { conn, frames } => {
                self.arrivals.restate(&conn, &frames);
                true
            }
            RoomDelta::DaveRoster { members } => {
                let roster = members
                    .into_iter()
                    .map(|member| {
                        let key = crate::dave::host::peer_key_of(&member.user_id, &member.conn);
                        let view = PeerView {
                            user_id: member.user_id,
                            session_id: member.conn,
                            roster_pending: member.roster_pending,
                            dave_protocol_version: member.dave_protocol_version,
                        };
                        (key, view)
                    })
                    .collect();
                self.roster = Some(roster);
                true
            }
            RoomDelta::Dave { step } => {
                let empty = DaveRoster::new();
                let roster = self.roster.as_ref().unwrap_or(&empty);
                self.dave.apply(&step, roster).is_ok()
            }
            RoomDelta::SinkWants { subscriber, wants } => {
                if wants.is_empty() {
                    self.sink_wants.remove(&subscriber);
                } else if self.arrivals.contains(&subscriber) {
                    self.sink_wants.insert(subscriber, wants);
                }
                true
            }
            RoomDelta::QosPeer { conn, claim } => {
                self.arrivals.requalify(&conn, &claim);
                true
            }
            RoomDelta::QosRoom(_) => true,
        };
        if applied { Ok(None) } else { Err(()) }
    }
}

impl std::fmt::Debug for Replica {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("Replica")
            .field("ssrcs", &self.ssrcs.len())
            .finish_non_exhaustive()
    }
}

type LinkOutcome = Option<MigResult<MigSpanReady>>;

#[derive(Debug)]
struct Linking {
    move_id: String,
    attempt: u64,
    done: watch::Sender<LinkOutcome>,
}

#[derive(Debug)]
struct Crossing {
    move_id: String,
    until: Instant,
}

#[derive(Debug)]
struct SpannedMove {
    move_id: String,
    peer: Arc<str>,
    ready: MigSpanReady,
}

struct Announced {
    schema: u16,
    bytes: u64,
    digest: [u8; 32],
}

async fn take_announced_snapshot(
    plane: &LinkPlane,
    from: &Arc<str>,
    room_tag: u32,
    announced: &Announced,
    within: Duration,
) -> Option<Vec<u8>> {
    let deadline = tokio::time::Instant::now() + within;
    loop {
        let left = deadline.saturating_duration_since(tokio::time::Instant::now());
        let (header, body) = plane.take_snapshot(from, room_tag, left).await?;
        if header.schema == announced.schema
            && header.len == announced.bytes
            && bool::from(RoomSnapshot::digest(&body).ct_eq(&announced.digest))
        {
            return Some(body);
        }
    }
}

struct Rehoming<'a> {
    home: &'a Arc<str>,
    schema: u16,
    body: &'a [u8],
    digest: &'a [u8; 32],
    topology_epoch: u64,
}

struct OfferedStream {
    link: Arc<LinkConnection>,
    room_tag: u32,
    sender: RoomSender,
    receiver: RoomReceiver,
}

#[derive(Clone, Copy)]
struct SpanInstall<'a> {
    body: &'a MigLink,
    attempt: u64,
    peer: &'a Arc<str>,
    home_epoch: u64,
    snapshot: &'a fluxer_voice_protocol::link::snapshot::RoomSnapshot,
    forward_set: &'a ForwardSet,
    ready: MigSpanReady,
}

#[derive(Default)]
struct SpanOffer {
    sender: Option<RoomSender>,
}

enum LinkClaim {
    Ready(MigSpanReady),
    Joined(watch::Receiver<LinkOutcome>),
    Behind(watch::Receiver<LinkOutcome>),
    Claimed(u64),
}

#[derive(Debug)]
struct HandoffPoint {
    home_epoch: u64,
    seq: u64,
    speaking: Vec<(OwnerRecord, String, SpeakingEdge)>,
}

impl HandoffPoint {
    fn new(home_epoch: u64, seq: u64) -> Self {
        Self {
            home_epoch,
            seq,
            speaking: Vec::new(),
        }
    }

    fn forward_after_promotion(
        self,
        span: &mut RoomSpan<DeliveryRelease>,
        now: Instant,
    ) -> Option<RoomMessage> {
        let mut latest = None;
        for (owner, conn, edge) in self.speaking {
            if span.topology().owners().get(&conn) == Some(&owner)
                && let Ok(SpeakingOutcome::Home(Some(message))) =
                    span.speaking_edge(&conn, edge, now)
            {
                latest = Some(message);
            }
        }
        latest
    }
}

#[derive(Debug)]
struct DeskRoom {
    fence: u64,
    topology_epoch: u64,
    span: Option<RoomSpan<DeliveryRelease>>,
    hand_home: Option<HandHome<()>>,
    preparing: Option<Preparing>,
    move_id: Option<String>,
    links: Vec<RoomLink>,
    crossed: Vec<RoomLink>,
    crossing: BTreeMap<Arc<str>, Crossing>,
    replica: Option<Replica>,
    span_ready: Option<SpannedMove>,
    linking: BTreeMap<Arc<str>, Linking>,
    replication: Option<(u64, tokio_util::sync::DropGuard)>,
    log: VecDeque<RoomMessage>,
    pins: BTreeMap<u64, u64>,
    resyncs: BTreeMap<Arc<str>, Resync>,
    resync_marks: BTreeMap<u64, ResyncMark>,
    bound: Option<ChannelHandle>,
    early: VecDeque<(Arc<str>, RoomMessage)>,
    promoting: bool,
    demoting: Option<VecDeque<(Arc<str>, u32, RoomMessage)>>,
    pending_resume: Option<(Arc<str>, u64, u64)>,
    handoff_point: Option<HandoffPoint>,
    deferred_promote: Option<MigPromote>,
    deferrals: u64,
    deferred_lease: Option<(u64, Instant)>,
    kept_ssrcs: Vec<u32>,
    lapsed: BTreeMap<Arc<str>, Instant>,
    uncrossed: BTreeSet<Arc<str>>,
    arrivals: Arrivals,
    fresh_group: Option<String>,
}

impl DeskRoom {
    const fn new() -> Self {
        Self {
            fence: 0,
            topology_epoch: 0,
            span: None,
            hand_home: None,
            preparing: None,
            move_id: None,
            links: Vec::new(),
            crossed: Vec::new(),
            crossing: BTreeMap::new(),
            replica: None,
            span_ready: None,
            linking: BTreeMap::new(),
            replication: None,
            log: VecDeque::new(),
            pins: BTreeMap::new(),
            resyncs: BTreeMap::new(),
            resync_marks: BTreeMap::new(),
            bound: None,
            early: VecDeque::new(),
            promoting: false,
            demoting: None,
            pending_resume: None,
            handoff_point: None,
            deferred_promote: None,
            deferrals: 0,
            deferred_lease: None,
            kept_ssrcs: Vec::new(),
            lapsed: BTreeMap::new(),
            uncrossed: BTreeSet::new(),
            arrivals: Arrivals::new(),
            fresh_group: None,
        }
    }

    fn behind_handoff_point(&self) -> bool {
        let Some(span) = self.span.as_ref() else {
            return false;
        };
        let RoomRole::Satellite { home } = span.topology().role() else {
            return false;
        };
        if !span.applying() {
            return false;
        }
        match &self.handoff_point {
            Some(point) if point.home_epoch == span.topology().home_epoch() => {
                span.last_seq() < point.seq
            }
            _ => self.links.iter().any(|link| link.peer == *home),
        }
    }

    fn arrivals_mut(&mut self) -> &mut Arrivals {
        match self.replica.as_mut() {
            Some(replica) => &mut replica.arrivals,
            None => &mut self.arrivals,
        }
    }

    fn trim_log(&mut self) {
        let floor = self.span.as_ref().and_then(RoomSpan::replication_floor);
        let pinned = self.pins.values().copied().min();
        let floor = match (floor, pinned) {
            (Some(floor), Some(pinned)) => floor.min(pinned),
            (Some(floor), None) | (None, Some(floor)) => floor,
            (None, None) => {
                self.log.clear();
                return;
            }
        };
        while self
            .log
            .front()
            .and_then(sequenced_seq)
            .is_some_and(|seq| seq <= floor)
        {
            self.log.pop_front();
        }
        while self.log.len() > REPLICATION_LOG_MAX {
            self.log.pop_front();
        }
    }

    fn replay_after(&self, acked: u64, last_seq: u64) -> Option<Vec<RoomMessage>> {
        if last_seq <= acked {
            return Some(Vec::new());
        }
        let first = self.log.front().and_then(sequenced_seq)?;
        if first > acked + 1 {
            return None;
        }
        Some(
            self.log
                .iter()
                .filter(|message| sequenced_seq(message).is_some_and(|seq| seq > acked))
                .cloned()
                .collect(),
        )
    }

    fn links_for(&self, move_id: &str, attempt: u64) -> bool {
        self.linking
            .values()
            .any(|linking| linking.attempt == attempt && linking.move_id == move_id)
    }

    fn stop_linking(&mut self, move_id: &str, outcome: &MigResult<MigSpanReady>) {
        self.end_linking(|linking| linking.move_id == move_id, outcome);
    }

    fn stop_attempt(&mut self, attempt: u64, outcome: &MigResult<MigSpanReady>) {
        self.end_linking(|linking| linking.attempt == attempt, outcome);
    }

    fn end_linking(&mut self, ends: impl Fn(&Linking) -> bool, outcome: &MigResult<MigSpanReady>) {
        self.linking.retain(|_, linking| {
            if ends(linking) {
                linking.done.send_replace(Some(outcome.clone()));
                false
            } else {
                true
            }
        });
    }

    fn link_to(&self, peer: &str) -> Option<&RoomLink> {
        self.links.iter().find(|link| link.peer.as_ref() == peer)
    }

    fn peer_link(&self, peer: &str) -> Option<&RoomLink> {
        self.link_to(peer)
            .or_else(|| self.crossed.iter().find(|link| link.peer.as_ref() == peer))
    }

    fn media_linked(&self, peer: &str) -> bool {
        self.links
            .iter()
            .chain(&self.crossed)
            .filter(|link| link.peer.as_ref() == peer)
            .any(|link| {
                link.link
                    .upgrade()
                    .is_some_and(|link| link.connection().close_reason().is_none())
            })
    }

    fn cross_peer(&self, peer: &str, local: &str) -> MigResult<()> {
        let Some(span) = self.span.as_ref() else {
            return Err(MigRefusal::UnknownRoom);
        };
        let topology = span.topology();
        match topology.role() {
            RoomRole::Satellite { home }
                if home.as_ref() != peer && peer != local && topology.contains(peer) =>
            {
                Ok(())
            }
            _ => Err(MigRefusal::StaleEpoch {
                topology_epoch: self.topology_epoch.max(topology.topology_epoch()),
            }),
        }
    }

    fn add_cross(&mut self, link: RoomLink) {
        self.links.retain(|existing| existing.peer != link.peer);
        self.crossed.retain(|existing| existing.peer != link.peer);
        self.uncrossed.remove(&link.peer);
        self.crossed.push(link);
    }

    fn keep_crossed_members(&mut self) {
        let Some(span) = self.span.as_ref() else {
            self.crossed.clear();
            self.crossing.clear();
            self.uncrossed.clear();
            return;
        };
        let topology = span.topology();
        self.crossed.retain(|link| topology.contains(&link.peer));
        self.crossing.retain(|peer, _| topology.contains(peer));
        self.uncrossed.retain(|peer| topology.contains(peer));
    }

    fn links_over(&self, peer: &str, link: &Arc<LinkConnection>) -> bool {
        self.link_to(peer)
            .is_some_and(|room_link| Weak::ptr_eq(&room_link.link, &Arc::downgrade(link)))
    }

    fn crosses_over(&self, peer: &str, link: &Arc<LinkConnection>) -> bool {
        self.crossed.iter().any(|room_link| {
            room_link.peer.as_ref() == peer && Weak::ptr_eq(&room_link.link, &Arc::downgrade(link))
        })
    }

    fn relinks_satellite(&self, link: &Arc<LinkConnection>, now: Instant) -> bool {
        let peer = link.peer();
        let Some(span) = self.span.as_ref() else {
            return false;
        };
        span.topology().role().is_home()
            && span.authority(now) != Some(Authority::Demoted)
            && span.topology().peers().any(|node| node == peer)
            && !self.linking.contains_key(peer)
            && (self.lapsed.contains_key(peer) || self.link_to(peer).is_some())
            && !self.links_over(peer, link)
    }

    fn follows_home(&self, peer: &str, topology_epoch: u64) -> bool {
        self.span.as_ref().is_some_and(|span| {
            matches!(span.topology().role(), RoomRole::Satellite { home } if home.as_ref() == peer)
                && topology_epoch >= span.topology().topology_epoch()
        })
    }

    fn recrosses(&self, link: &Arc<LinkConnection>, local: &str) -> bool {
        link.role() == LinkRole::Dialler
            && link.agreement().crosses()
            && self.uncrossed.contains(link.peer())
            && self.cross_peer(link.peer(), local).is_ok()
            && !self.crosses_over(link.peer(), link)
    }

    fn idle_satellite(&self, local: &str) -> bool {
        self.replica.is_some()
            && self.span.as_ref().is_some_and(|span| {
                !span.topology().role().is_home()
                    && span.topology().owners().owned_by(local).next().is_none()
            })
    }

    fn unlinked_satellite(&self, local: &str) -> bool {
        self.links.is_empty() && self.idle_satellite(local)
    }

    fn orphaned_satellite(&mut self, local: &str, now: Instant) -> bool {
        self.unlinked_satellite(local)
            && !self
                .span
                .as_mut()
                .and_then(RoomSpan::satellite_lease_mut)
                .is_some_and(|lease| lease.api_lease_valid(now))
    }

    fn role(&self, now: Instant) -> WireRole {
        match self.span.as_ref().map(|span| span.role(now)) {
            Some(SpanRole::Home(_)) => WireRole::Home,
            Some(SpanRole::Satellite { .. }) => WireRole::Satellite,
            None if self.preparing.is_some() => WireRole::Preparing,
            None => WireRole::Home,
        }
    }

    fn home_epoch(&self) -> u64 {
        self.span
            .as_ref()
            .map_or(0, |span| span.topology().home_epoch())
    }

    fn not_home(&self, now: Instant) -> Option<MigRefusal> {
        let Some(span) = self.span.as_ref() else {
            return self
                .preparing
                .as_ref()
                .map(|preparing| MigRefusal::NotHome {
                    home: preparing.source.clone(),
                    home_epoch: 0,
                });
        };
        match span.role(now) {
            SpanRole::Home(Authority::Demoted) => Some(MigRefusal::StaleEpoch {
                topology_epoch: self.topology_epoch,
            }),
            SpanRole::Home(_) => None,
            SpanRole::Satellite { home } => Some(MigRefusal::NotHome {
                home: home.to_string(),
                home_epoch: self.home_epoch(),
            }),
        }
    }

    fn prepared_by_span_peer(&self, now: Instant) -> bool {
        let (Some(span), Some(preparing)) = (self.span.as_ref(), self.preparing.as_ref()) else {
            return false;
        };
        preparing.until > now && span.topology().contains(&preparing.source)
    }

    fn link_lapsed(&mut self, peer: &Arc<str>, now: Instant) {
        if self.link_to(peer).is_none() {
            self.lapsed.entry(Arc::clone(peer)).or_insert(now);
        }
    }

    fn add_link(&mut self, link: RoomLink) {
        self.uncrossed.remove(&link.peer);
        let lapsed = self.lapsed.remove(&link.peer).is_some();
        let replaced = self.link_to(&link.peer).is_some();
        let relinked = lapsed || replaced;
        self.links.retain(|existing| existing.peer != link.peer);
        self.crossed.retain(|existing| existing.peer != link.peer);
        let peer = Arc::clone(&link.peer);
        self.links.push(link);
        if relinked {
            self.rereport_to(&peer);
        }
    }

    fn rereport_to(&self, peer: &str) {
        let Some(span) = self.span.as_ref() else {
            return;
        };
        let topology = span.topology();
        if !matches!(topology.role(), RoomRole::Satellite { home } if home.as_ref() == peer) {
            return;
        }
        let Some(bound) = &self.bound else {
            return;
        };
        let owned = topology
            .owners()
            .owned_by(topology.local())
            .map(str::to_owned)
            .collect();
        bound.post(ChannelCommand::Span(SpanCommand::Rereport { owned }));
    }

    fn report_unhosted_left(&self, home: &str) {
        let Some(span) = self.span.as_ref() else {
            return;
        };
        let topology = span.topology();
        if self.bound.is_some()
            || !matches!(topology.role(), RoomRole::Satellite { home: current } if current.as_ref() == home)
        {
            return;
        }
        let Some(link) = self.link_to(home) else {
            return;
        };
        for conn in topology.owners().owned_by(topology.local()) {
            link.send(RoomMessage::Roster(RosterChange::Left {
                conn: conn.to_owned(),
                reason: PeerLeftReason::Left,
            }));
        }
    }
}

#[derive(Debug)]
struct RoleRelease {
    room: String,
    task: ChannelHandle,
    until: Instant,
}

#[derive(Debug)]
struct DeskState {
    nv: Option<QosVersion>,
    admin_state: AdminState,
    migrate_mode: MigrateMode,
    rooms: BTreeMap<String, DeskRoom>,
    tombstones: Tombstones,
    events: VecDeque<MigEvent>,
    next_seq: u64,
    released: VecDeque<RoleRelease>,
    pacer: Option<ClosePacer>,
    legacy_closes: VecDeque<(RoomId, String, MoveMode)>,
    rejoins: RejoinWatch,
    span_ssrcs: BTreeMap<u32, String>,
    next_attempt: u64,
    next_pin: u64,
    next_pump: u64,
    movers: mig_moves::MoveTable,
}

struct DeskSsrcs<'a>(&'a mut BTreeMap<u32, String>);

impl SsrcIndex for DeskSsrcs<'_> {
    fn reserve_room_ssrcs(&mut self, room: &str, ssrcs: &[u32]) -> Result<(), u32> {
        if let Some(clash) = ssrcs
            .iter()
            .find(|ssrc| self.0.get(ssrc).is_some_and(|owner| owner != room))
        {
            return Err(*clash);
        }
        for ssrc in ssrcs {
            self.0.insert(*ssrc, room.to_owned());
        }
        Ok(())
    }

    fn release_room_ssrcs(&mut self, room: &str, ssrcs: &[u32]) {
        for ssrc in ssrcs {
            if self.0.get(ssrc).is_some_and(|owner| owner == room) {
                self.0.remove(ssrc);
            }
        }
    }
}

#[derive(Clone, Debug, Serialize)]
pub struct MigEventsPage {
    pub events: Vec<MigEvent>,
    pub next_seq: u64,
    pub oldest_seq: u64,
    pub truncated: bool,
}

#[derive(Clone, Debug, Serialize)]
pub struct MigResults<T> {
    pub results: Vec<T>,
}

#[derive(Clone, Debug, Serialize)]
pub struct OpsRoom {
    pub room: String,
    pub role: WireRole,
    pub topology_epoch: u64,
    pub home_epoch: u64,
    pub fence: u64,
    pub owners: Vec<OwnerEntry>,
    pub links: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub crossed: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub replica: Option<OpsReplica>,
}

#[derive(Clone, Debug, Serialize)]
pub struct OpsReplica {
    pub dave_epoch: u64,
    pub arrivals: usize,
    pub reserved_ssrcs: usize,
}

#[derive(Clone, Debug, Serialize)]
pub struct OpsView {
    pub server_id: String,
    pub boot_id: String,
    pub admin_state: AdminState,
    pub migrate_mode: MigrateMode,
    pub capabilities: Vec<String>,
    pub rooms: Vec<OpsRoom>,
    pub reservations: u32,
    pub tombstones: usize,
    pub legacy_closes_queued: usize,
}

pub type MigResult<T> = Result<T, MigRefusal>;

pub struct MigDesk {
    server_id: Arc<str>,
    boot_id: String,
    build: String,
    rooms: Arc<dyn ControlRooms>,
    metrics: Arc<MigMetrics>,
    state: Mutex<DeskState>,
    called: AtomicBool,
    activity: Notify,
    plane: OnceLock<Arc<LinkPlane>>,
    me: OnceLock<Weak<MigDesk>>,
    moves: AtomicBool,
    api: ApiFeatures,
    clock_ms: fn() -> u64,
}

impl std::fmt::Debug for MigDesk {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("MigDesk")
            .field("server_id", &self.server_id)
            .finish_non_exhaustive()
    }
}

fn fenced(room: &mut DeskRoom, fence: u64) -> MigResult<()> {
    if fence < room.fence {
        return Err(MigRefusal::StaleFence { fence: room.fence });
    }
    room.fence = fence;
    Ok(())
}

fn epoch_current(room: &DeskRoom, topology_epoch: u64) -> MigResult<()> {
    if topology_epoch < room.topology_epoch {
        return Err(MigRefusal::StaleEpoch {
            topology_epoch: room.topology_epoch,
        });
    }
    Ok(())
}

fn span_refusal(refusal: &SpanRefusal, room: &DeskRoom) -> MigRefusal {
    match refusal {
        SpanRefusal::StaleEpoch | SpanRefusal::Demoted => MigRefusal::StaleEpoch {
            topology_epoch: room.topology_epoch,
        },
        SpanRefusal::NotHome | SpanRefusal::NotFromHome => MigRefusal::NotHome {
            home: room
                .span
                .as_ref()
                .map(|span| span.topology().home().to_string())
                .unwrap_or_default(),
            home_epoch: room.home_epoch(),
        },
        _ => MigRefusal::BadRequest,
    }
}

impl MigDesk {
    pub fn new(
        server_id: &str,
        boot_id: &str,
        rooms: Arc<dyn ControlRooms>,
        migrate_mode: MigrateMode,
        clock_ms: fn() -> u64,
    ) -> Self {
        Self {
            server_id: Arc::from(server_id),
            boot_id: boot_id.to_owned(),
            build: crate::VERSION.to_owned(),
            rooms,
            metrics: Arc::default(),
            state: Mutex::new(DeskState {
                nv: None,
                admin_state: AdminState::Active,
                migrate_mode,
                rooms: BTreeMap::new(),
                tombstones: Tombstones::default(),
                events: VecDeque::new(),
                next_seq: 0,
                released: VecDeque::new(),
                pacer: None,
                legacy_closes: VecDeque::new(),
                rejoins: RejoinWatch::default(),
                span_ssrcs: BTreeMap::new(),
                next_attempt: 0,
                next_pin: 0,
                next_pump: 0,
                movers: mig_moves::MoveTable::default(),
            }),
            called: AtomicBool::new(false),
            activity: Notify::new(),
            plane: OnceLock::new(),
            me: OnceLock::new(),
            moves: AtomicBool::new(false),
            api: ApiFeatures::default(),
            clock_ms,
        }
    }

    fn pin(self: &Arc<Self>, room: &str) -> PinGuard {
        let mut state = self.lock();
        state.next_pin += 1;
        PinGuard {
            desk: Arc::downgrade(self),
            room: room.to_owned(),
            pin: state.next_pin,
        }
    }

    fn unpin(&self, room: &str, pin: u64) {
        let mut state = self.lock();
        if let Some(record) = state.rooms.get_mut(room) {
            record.resync_marks.remove(&pin);
            if record.pins.remove(&pin).is_some() {
                record.trim_log();
            }
        }
    }

    pub fn api_features(&self) -> &ApiFeatures {
        &self.api
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, DeskState> {
        self.state
            .lock()
            .unwrap_or_else(|poison| poison.into_inner())
    }

    pub fn metrics(&self) -> Arc<MigMetrics> {
        self.metrics.clone()
    }

    pub fn attach_plane(self: &Arc<Self>, plane: Arc<LinkPlane>) {
        let host: std::sync::Weak<dyn LinkHost> = Arc::downgrade(self) as _;
        plane.attach_host(host);
        let speaking: std::sync::Weak<dyn SpeakingHost> = Arc::downgrade(self) as _;
        plane.link_desk().media().attach_speaking(speaking);
        let _ = self.me.set(Arc::downgrade(self));
        self.rooms
            .bind_spans(Arc::new(DeskBinder(Arc::downgrade(self))));
        self.rooms
            .bind_arrivals(Arc::new(DeskBinder(Arc::downgrade(self))));
        assert!(
            self.plane.set(plane).is_ok(),
            "the link plane is attached once"
        );
    }

    pub fn plane(&self) -> Option<&Arc<LinkPlane>> {
        self.plane.get()
    }

    pub fn serve_moves(&self) {
        self.moves.store(true, Ordering::Release);
        self.start_moves();
    }

    fn serves_moves(&self) -> bool {
        self.plane.get().is_some() && self.moves.load(Ordering::Acquire)
    }

    pub fn capabilities(&self) -> Vec<String> {
        self.capabilities_in(self.migrate_mode())
    }

    pub fn admit_arrival(
        &self,
        room: &str,
        claim: &MigrateClaim,
        identify: Option<&IdentifyMove>,
        ticket: &str,
        metadata: &str,
        now: Instant,
    ) -> Result<Option<Arrival>, ArrivalRefusal> {
        if !claim.is_move() && identify.is_none() {
            return Ok(None);
        }
        let mut state = self.lock();
        if identify.is_none()
            && claim.kind == MigrateClaimKind::Move
            && state.rooms.get(room).is_none_or(|record| {
                record.span.as_ref().is_none_or(|span| {
                    span.topology()
                        .owners()
                        .get(&claim.conn)
                        .is_some_and(|owner| owner.owner == self.server_id)
                })
            })
        {
            return Ok(None);
        }
        let record = state.rooms.get_mut(room).ok_or(ArrivalRefusal::NoSpan)?;
        let span = record.span.as_ref().ok_or(ArrivalRefusal::NoSpan)?;
        let (owner, owner_epoch) = span
            .topology()
            .owners()
            .get(&claim.conn)
            .map(|owner| (Arc::clone(&owner.owner), owner.owner_epoch))
            .ok_or(ArrivalRefusal::UnknownPeer)?;
        if let Some(identify) = identify
            && claim.is_move()
            && (owner == self.server_id
                || (claim.kind == MigrateClaimKind::Move
                    && identify.source_server_id != owner.as_ref()))
        {
            return Err(ArrivalRefusal::WrongSource);
        }
        let user_id = record
            .arrivals_mut()
            .peer(&claim.conn)
            .map(|peer| peer.user_id.clone())
            .ok_or(ArrivalRefusal::UnknownPeer)?;
        let dave = match record.replica.as_ref() {
            Some(replica) => Some(
                ready_move(replica.dave.call().room(), &user_id, &claim.conn)
                    .ok_or(ArrivalRefusal::NotInGroup)?,
            ),
            None => None,
        };
        let arrivals = record.arrivals_mut();
        arrivals.reown(&claim.conn, &owner, owner_epoch);
        let Some(plan) =
            arrivals.admit_ticket(&claim.conn, Some(claim), identify, None, ticket, now)?
        else {
            return Ok(None);
        };
        let peer = arrivals
            .peer(&claim.conn)
            .cloned()
            .expect("an admitted arrival refers to an imported peer");
        Ok(Some(Arrival {
            plan,
            peer: Box::new(peer),
            dave,
            metadata: switched_metadata(metadata, &self.server_id),
        }))
    }

    pub fn release_arrival(&self, room: &str, conn: &str, attachment: u64) {
        if let Some(record) = self.lock().rooms.get_mut(room) {
            record.arrivals_mut().detach(conn, attachment);
        }
    }

    fn capabilities_in(&self, mode: MigrateMode) -> Vec<String> {
        if self.serves_moves() && mode != MigrateMode::Off {
            vec![
                VOICE_MIGRATE_CAPABILITY.to_owned(),
                LinkProto::CURRENT.capability(),
            ]
        } else {
            Vec::new()
        }
    }

    fn touched(&self) {
        if !self.called.swap(true, Ordering::AcqRel) {
            self.activity.notify_waiters();
        }
    }

    pub fn called(&self) -> bool {
        self.called.load(Ordering::Acquire)
    }

    pub async fn wait_called(&self, within: Duration) -> bool {
        let notified = self.activity.notified();
        if self.called() {
            return true;
        }
        tokio::time::timeout(within, notified).await.is_ok() || self.called()
    }

    fn record(state: &mut DeskState, at_ms: u64, event: MigEvent) {
        state.next_seq += 1;
        let mut event = event;
        event.seq = state.next_seq;
        event.at_ms = at_ms;
        if state.events.len() >= MIG_EVENTS_RING_MAX {
            state.events.pop_front();
        }
        state.events.push_back(event);
    }

    fn event(&self, kind: MigEventKind, room: &str) -> MigEvent {
        MigEvent {
            seq: 0,
            at_ms: 0,
            kind,
            room: room.to_owned(),
            move_id: None,
            conn: None,
            node: Some(self.server_id.to_string()),
            owner_epoch: None,
            home_epoch: None,
            outcome: None,
        }
    }

    fn release_role(&self, state: &mut DeskState, room: &str, now: Instant) {
        let Some(task) = self.rooms.find(&RoomId(room.to_owned())) else {
            return;
        };
        state.released.retain(|release| release.until > now);
        if state.released.len() >= ROLE_RELEASES_MAX {
            state.released.pop_front();
        }
        state.released.push_back(RoleRelease {
            room: room.to_owned(),
            task,
            until: now + ROLE_RELEASE_TTL,
        });
    }

    fn take_role_release(&self, room: &RoomId) -> bool {
        let now = crate::clock::now();
        let hosted = self.rooms.find(room);
        let mut state = self.lock();
        state.released.retain(|release| release.until > now);
        let Some(index) = state
            .released
            .iter()
            .position(|release| release.room == room.0)
        else {
            return false;
        };
        let release = state
            .released
            .remove(index)
            .expect("the index was found a moment ago");
        hosted.is_none_or(|current| {
            current.same_room_task(&release.task) || !release.task.is_closed()
        })
    }

    fn prune(state: &mut DeskState, room: &str) {
        let idle = state.rooms.get(room).is_some_and(|record| {
            record.span.is_none()
                && record.preparing.is_none()
                && record.hand_home.is_none()
                && record.links.is_empty()
                && record.crossed.is_empty()
                && record.replica.is_none()
                && record.linking.is_empty()
                && record.replication.is_none()
        });
        if idle
            && !state
                .legacy_closes
                .iter()
                .any(|(queued, _, _)| queued.0 == room)
        {
            state.rooms.remove(room);
            state.movers.forget_room(room);
        }
    }

    fn room_epochs(&self, room: &RoomId, conn: &str) -> ParticipantEventEpochs {
        let state = self.lock();
        let Some(span) = state
            .rooms
            .get(&room.0)
            .and_then(|record| record.span.as_ref())
        else {
            return ParticipantEventEpochs::default();
        };
        ParticipantEventEpochs {
            topology_epoch: Some(span.topology().topology_epoch()),
            owner_epoch: span
                .topology()
                .owners()
                .get(conn)
                .map(|record| record.owner_epoch),
        }
    }

    fn mode_allows(state: &DeskState) -> MigResult<()> {
        if state.migrate_mode == MigrateMode::Off {
            Err(MigRefusal::MigrateOff)
        } else {
            Ok(())
        }
    }

    pub fn node_state(&self, body: MigNodeState) -> MigNodeState {
        self.touched();
        let mut state = self.lock();
        if state.nv.is_none_or(|current| body.nv > current) {
            state.nv = Some(body.nv);
            state.admin_state = body.admin_state;
            state.migrate_mode = body.migrate_mode;
        }
        MigNodeState {
            nv: state.nv.unwrap_or(body.nv),
            admin_state: state.admin_state,
            migrate_mode: state.migrate_mode,
        }
    }

    pub fn admin_state(&self) -> AdminState {
        self.lock().admin_state
    }

    pub fn migrate_mode(&self) -> MigrateMode {
        self.lock().migrate_mode
    }

    pub fn prepare(
        &self,
        body: MigPrepare,
        sessions: u64,
        sessions_max: u64,
    ) -> MigResult<MigPrepared> {
        self.touched();
        let now = crate::clock::now();
        let mut state = self.lock();
        Self::mode_allows(&state)?;
        if !state.admin_state.accepts_moves() {
            return Err(MigRefusal::NotActive {
                admin_state: state.admin_state,
            });
        }
        let reserved: u64 = state
            .rooms
            .values()
            .filter_map(|room| room.preparing.as_ref())
            .filter(|preparing| preparing.until > now && preparing.move_id != body.move_id)
            .map(|preparing| u64::from(preparing.reservation.sessions))
            .sum();
        if sessions + reserved + u64::from(body.reservation.sessions) > sessions_max {
            return Err(MigRefusal::Capacity);
        }
        let clashes: Vec<u32> = body
            .ssrcs
            .iter()
            .copied()
            .filter(|ssrc| {
                state
                    .span_ssrcs
                    .get(ssrc)
                    .is_some_and(|room| *room != body.room)
            })
            .collect();
        if !clashes.is_empty() {
            self.metrics.ssrc_clash();
            return Err(MigRefusal::SsrcClash { ssrcs: clashes });
        }
        let name = body.room.clone();
        let prepared = Self::prepare_room(&mut state, body, now);
        Self::prune(&mut state, &name);
        prepared
    }

    fn prepare_room(
        state: &mut DeskState,
        body: MigPrepare,
        now: Instant,
    ) -> MigResult<MigPrepared> {
        let room = state
            .rooms
            .entry(body.room.clone())
            .or_insert_with(DeskRoom::new);
        fenced(room, body.fence)?;
        epoch_current(room, body.topology_epoch)?;
        if let Some(span) = room.span.as_ref() {
            let local = span.topology().local().as_ref() == body.source;
            match span.topology().role() {
                RoomRole::Satellite { home }
                    if home.as_ref() == body.source && room.link_to(home).is_some() =>
                {
                    return Ok(MigPrepared {
                        hpke_public_key: HandoverKeyPair::generate().public_key(),
                    });
                }
                RoomRole::Satellite { .. } if !local && span.topology().contains(&body.source) => {}
                _ => {
                    return Err(MigRefusal::StaleEpoch {
                        topology_epoch: room.topology_epoch,
                    });
                }
            }
        }
        if let Some(preparing) = &mut room.preparing
            && preparing.move_id == body.move_id
        {
            preparing.until = now + Duration::from_millis(u64::from(body.expires_in_ms));
            return Ok(MigPrepared {
                hpke_public_key: preparing.keys.public_key(),
            });
        }
        let keys = HandoverKeyPair::generate();
        let hpke_public_key = keys.public_key();
        room.topology_epoch = body.topology_epoch;
        room.move_id = Some(body.move_id.clone());
        room.preparing = Some(Preparing {
            move_id: body.move_id,
            source: body.source,
            reservation: body.reservation,
            until: now + Duration::from_millis(u64::from(body.expires_in_ms)),
            keys,
        });
        Ok(MigPrepared { hpke_public_key })
    }

    pub async fn prepare_linked(
        &self,
        body: MigPrepare,
        sessions: u64,
        sessions_max: u64,
    ) -> MigResult<MigPrepared> {
        if body.cross {
            return self.prepare_cross(body).await;
        }
        {
            let state = self.lock();
            Self::mode_allows(&state)?;
        }
        let plane = self
            .plane
            .get()
            .filter(|_| self.serves_moves())
            .ok_or(MigRefusal::LinkIncompatible)?;
        let joins = self
            .lock()
            .rooms
            .get(&body.room)
            .is_none_or(|room| room.span.is_none());
        if joins && !plane.link_desk().media().link_headroom(&body.room) {
            return Err(MigRefusal::Capacity);
        }
        plane
            .announce(&body.link)
            .await
            .map_err(|_| MigRefusal::LinkIncompatible)?;
        self.prepare(body, sessions, sessions_max)
    }

    async fn prepare_cross(&self, body: MigPrepare) -> MigResult<MigPrepared> {
        self.touched();
        let plane = self
            .plane
            .get()
            .filter(|_| self.serves_moves())
            .ok_or(MigRefusal::LinkIncompatible)?;
        let source: Arc<str> = Arc::from(body.source.as_str());
        let linked = {
            let mut state = self.lock();
            Self::mode_allows(&state)?;
            let room = state
                .rooms
                .get_mut(&body.room)
                .ok_or(MigRefusal::UnknownRoom)?;
            fenced(room, body.fence)?;
            epoch_current(room, body.topology_epoch)?;
            room.cross_peer(&source, &self.server_id)?;
            room.media_linked(&source)
        };
        if !linked && !plane.link_desk().media().link_headroom(&body.room) {
            return Err(MigRefusal::Capacity);
        }
        plane
            .announce(&body.link)
            .await
            .map_err(|_| MigRefusal::LinkIncompatible)?;
        let mut state = self.lock();
        let room = state
            .rooms
            .get_mut(&body.room)
            .ok_or(MigRefusal::UnknownRoom)?;
        room.cross_peer(&source, &self.server_id)?;
        room.crossing.insert(
            source,
            Crossing {
                move_id: body.move_id,
                until: crate::clock::now() + Duration::from_millis(u64::from(body.expires_in_ms)),
            },
        );
        Ok(MigPrepared {
            hpke_public_key: HandoverKeyPair::generate().public_key(),
        })
    }

    async fn cross_link(self: &Arc<Self>, body: &MigLink) -> MigResult<MigSpanReady> {
        self.touched();
        let plane = self
            .plane
            .get()
            .filter(|_| self.serves_moves())
            .ok_or(MigRefusal::LinkIncompatible)?;
        let peer: Arc<str> = Arc::from(body.link.peer.server_id.as_str());
        let ready = |snapshot_schema| MigSpanReady {
            topology_epoch: body.topology_epoch,
            snapshot_schema,
            snapshot_bytes: 0,
        };
        {
            let mut state = self.lock();
            Self::mode_allows(&state)?;
            let room = state
                .rooms
                .get_mut(&body.room)
                .ok_or(MigRefusal::UnknownRoom)?;
            fenced(room, body.fence)?;
            epoch_current(room, body.topology_epoch)?;
            room.cross_peer(&peer, &self.server_id)?;
            if room.media_linked(&peer) {
                return Ok(ready(
                    fluxer_voice_protocol::link::snapshot::LINK_SNAPSHOT_SCHEMA,
                ));
            }
        }
        if !plane.link_desk().media().link_headroom(&body.room) {
            return Err(MigRefusal::Capacity);
        }
        let deadline = tokio::time::Instant::now() + LINK_BUDGET;
        let crossed = tokio::time::timeout_at(deadline, async {
            let link = plane
                .connect(&body.link)
                .await
                .map_err(|_| MigRefusal::LinkIncompatible)?;
            if !link.agreement().crosses() || !link.agreement().has_room(&body.room) {
                return Err(MigRefusal::LinkIncompatible);
            }
            let room_tag = plane.next_tag();
            let stream = link
                .open_room(
                    &body.room,
                    room_tag,
                    body.topology_epoch,
                    Some(body.move_id.clone()),
                    true,
                )
                .await
                .map_err(|_| MigRefusal::LinkIncompatible)?;
            let (mut sender, mut receiver) = stream.split();
            match receiver.recv().await {
                Ok(Some(RoomMessage::SpanReady { topology_epoch }))
                    if topology_epoch == body.topology_epoch =>
                {
                    Ok((link, room_tag, sender, receiver))
                }
                _ => {
                    sender.finish();
                    Err(MigRefusal::LinkIncompatible)
                }
            }
        })
        .await
        .unwrap_or(Err(MigRefusal::Expired));
        let (link, room_tag, mut sender, receiver) = crossed?;
        let schema = link.agreement().snapshot_schema;
        let mut state = self.lock();
        let member = state
            .rooms
            .get(&body.room)
            .map_or(Err(MigRefusal::UnknownRoom), |room| {
                room.cross_peer(&peer, &self.server_id)
            });
        if let Err(refusal) = member {
            drop(state);
            sender.finish();
            return Err(refusal);
        }
        let room_link = self.spawn_room_link(&body.room, &link, room_tag, sender, receiver);
        if let Some(room) = state.rooms.get_mut(&body.room) {
            room.add_cross(room_link);
        }
        let mut event = self.event(MigEventKind::LinkState, &body.room);
        event.move_id = Some(body.move_id.clone());
        event.node = Some(peer.to_string());
        event.outcome = Some("crossed".to_owned());
        Self::record(&mut state, (self.clock_ms)(), event);
        drop(state);
        self.sync_room_media(&body.room);
        Ok(ready(schema))
    }

    async fn accept_cross(
        self: Arc<Self>,
        link: Arc<LinkConnection>,
        opened: OpenedRoom,
        stream: RoomStream,
    ) {
        let peer = Arc::clone(link.peer());
        let (mut sender, receiver) = stream.split();
        let now = crate::clock::now();
        let accepted = {
            let mut state = self.lock();
            state
                .rooms
                .get_mut(&opened.room)
                .ok_or(MigRefusal::UnknownRoom)
                .and_then(|room| {
                    let granted = room.crossing.remove(&peer).is_some_and(|crossing| {
                        crossing.until > now
                            && opened.move_id.as_deref() == Some(crossing.move_id.as_str())
                    });
                    let recrossed = room.uncrossed.contains(&peer);
                    if !(granted || recrossed) || !link.agreement().crosses() {
                        return Err(MigRefusal::UnknownMove);
                    }
                    room.cross_peer(&peer, &self.server_id)
                })
        };
        if accepted.is_err() {
            let _ = sender
                .send(&RoomMessage::Abort {
                    move_id: opened
                        .move_id
                        .clone()
                        .unwrap_or_else(|| "mv_unknown".to_owned()),
                    reason: fluxer_voice_protocol::migrate::control::AbortReason::TargetFailed,
                })
                .await;
            sender.finish();
            return;
        }
        if sender
            .send(&RoomMessage::SpanReady {
                topology_epoch: opened.topology_epoch,
            })
            .await
            .is_err()
        {
            sender.finish();
            return;
        }
        let room_link =
            self.spawn_room_link(&opened.room, &link, opened.room_tag, sender, receiver);
        let mut state = self.lock();
        let Some(room) = state
            .rooms
            .get_mut(&opened.room)
            .filter(|room| room.cross_peer(&peer, &self.server_id).is_ok())
        else {
            return;
        };
        room.add_cross(room_link);
        let mut event = self.event(MigEventKind::LinkState, &opened.room);
        event.move_id.clone_from(&opened.move_id);
        event.node = Some(peer.to_string());
        event.outcome = Some("crossed".to_owned());
        Self::record(&mut state, (self.clock_ms)(), event);
        drop(state);
        self.sync_room_media(&opened.room);
    }

    async fn open_relinked(
        link: &Arc<LinkConnection>,
        room: &str,
        room_tag: u32,
        topology_epoch: u64,
        move_id: Option<String>,
    ) -> Option<(RoomSender, RoomReceiver)> {
        let cross = move_id.is_some();
        let opened = async {
            let stream = link
                .open_room(room, room_tag, topology_epoch, move_id, cross)
                .await
                .ok()?;
            let (mut sender, mut receiver) = stream.split();
            match receiver.recv().await {
                Ok(Some(RoomMessage::SpanReady {
                    topology_epoch: ready,
                })) if ready == topology_epoch => Some((sender, receiver)),
                _ => {
                    sender.finish();
                    None
                }
            }
        };
        tokio::time::timeout(SPAN_READY_TIMEOUT, opened)
            .await
            .ok()
            .flatten()
    }

    fn record_relink(&self, state: &mut DeskState, room: &str, peer: &str, outcome: &str) {
        let mut event = self.event(MigEventKind::LinkState, room);
        event.node = Some(peer.to_owned());
        event.outcome = Some(outcome.to_owned());
        Self::record(state, (self.clock_ms)(), event);
    }

    async fn relink_satellite(self: Arc<Self>, room: String, link: Arc<LinkConnection>) {
        let Some(plane) = self.plane.get() else {
            return;
        };
        let peer = Arc::clone(link.peer());
        let Some(topology_epoch) = self
            .lock()
            .rooms
            .get(&room)
            .and_then(|record| record.span.as_ref())
            .map(|span| span.topology().topology_epoch())
        else {
            return;
        };
        let room_tag = plane.next_tag();
        let opened = Self::open_relinked(&link, &room, room_tag, topology_epoch, None).await;
        let mut state = self.lock();
        let Some((sender, receiver)) = opened else {
            self.record_relink(&mut state, &room, &peer, "relink_refused");
            return;
        };
        let now = crate::clock::now();
        let relinks = link.connection().close_reason().is_none()
            && state
                .rooms
                .get(&room)
                .is_some_and(|record| record.relinks_satellite(&link, now));
        if !relinks {
            drop(state);
            let mut sender = sender;
            sender.finish();
            return;
        }
        let room_link = self.spawn_room_link(&room, &link, room_tag, sender, receiver);
        if let Some(record) = state.rooms.get_mut(&room) {
            record.add_link(room_link);
            record.resyncs.remove(&peer);
            if let Some(span) = record.span.as_mut() {
                span.mark_lagging(&peer);
            }
        }
        self.record_relink(&mut state, &room, &peer, "relinked");
        drop(state);
        self.sync_room_media(&room);
        self.resync_lagging();
    }

    async fn accept_relink(
        self: Arc<Self>,
        link: Arc<LinkConnection>,
        opened: OpenedRoom,
        stream: RoomStream,
    ) {
        let peer = Arc::clone(link.peer());
        let (mut sender, receiver) = stream.split();
        let follows = |state: &DeskState| {
            state
                .rooms
                .get(&opened.room)
                .is_some_and(|room| room.follows_home(&peer, opened.topology_epoch))
        };
        let followed = follows(&self.lock());
        if !followed {
            let _ = sender
                .send(&RoomMessage::Abort {
                    move_id: "mv_unknown".to_owned(),
                    reason: fluxer_voice_protocol::migrate::control::AbortReason::TargetFailed,
                })
                .await;
            sender.finish();
            return;
        }
        if sender
            .send(&RoomMessage::SpanReady {
                topology_epoch: opened.topology_epoch,
            })
            .await
            .is_err()
        {
            sender.finish();
            return;
        }
        let room_link =
            self.spawn_room_link(&opened.room, &link, opened.room_tag, sender, receiver);
        let mut state = self.lock();
        if !follows(&state) {
            return;
        }
        if let Some(room) = state.rooms.get_mut(&opened.room) {
            room.add_link(room_link);
        }
        self.record_relink(&mut state, &opened.room, &peer, "relinked");
        drop(state);
        self.sync_room_media(&opened.room);
    }

    async fn recross(self: Arc<Self>, room: String, link: Arc<LinkConnection>) {
        let Some(plane) = self.plane.get() else {
            return;
        };
        let peer = Arc::clone(link.peer());
        let Some((topology_epoch, move_id)) = self.lock().rooms.get(&room).and_then(|record| {
            let span = record.span.as_ref()?;
            Some((span.topology().topology_epoch(), record.move_id.clone()?))
        }) else {
            return;
        };
        let room_tag = plane.next_tag();
        let opened =
            Self::open_relinked(&link, &room, room_tag, topology_epoch, Some(move_id)).await;
        let mut state = self.lock();
        let Some((sender, receiver)) = opened else {
            self.record_relink(&mut state, &room, &peer, "recross_refused");
            return;
        };
        let recrosses = link.connection().close_reason().is_none()
            && state
                .rooms
                .get(&room)
                .is_some_and(|record| record.recrosses(&link, &self.server_id));
        if !recrosses {
            drop(state);
            let mut sender = sender;
            sender.finish();
            return;
        }
        let room_link = self.spawn_room_link(&room, &link, room_tag, sender, receiver);
        if let Some(record) = state.rooms.get_mut(&room) {
            record.add_cross(room_link);
        }
        self.record_relink(&mut state, &room, &peer, "crossed");
        drop(state);
        self.sync_room_media(&room);
    }

    fn span_growth(
        &self,
        room: &str,
        peer: &Arc<str>,
        link: &LinkConnection,
    ) -> MigResult<Option<VoiceSpanLimits>> {
        let state = self.lock();
        let record = state.rooms.get(room);
        let span = record.and_then(|record| record.span.as_ref());
        if span.is_some_and(|span| span.topology().contains(peer)) {
            return Ok(None);
        }
        let joining = link.agreement().span_limits();
        let Some((record, span)) = record.zip(span) else {
            return Ok(Some(joining));
        };
        let limits = span
            .topology()
            .peers()
            .map(|member| {
                record
                    .link_to(member)
                    .and_then(|room_link| room_link.link.upgrade())
                    .map_or(VoiceSpanLimits::LEGACY, |member_link| {
                        member_link.agreement().span_limits()
                    })
            })
            .fold(joining, VoiceSpanLimits::min);
        if span.topology().nodes().count() < limits.nodes {
            Ok(Some(limits))
        } else {
            Err(MigRefusal::LinkIncompatible)
        }
    }

    fn link_checks(&self, body: &MigLink, now: Instant) -> MigResult<LinkClaim> {
        let mut state = self.lock();
        Self::mode_allows(&state)?;
        let hosted = self.rooms.find(&RoomId(body.room.clone())).is_some();
        state.next_attempt += 1;
        let attempt = state.next_attempt;
        let room = state
            .rooms
            .entry(body.room.clone())
            .or_insert_with(DeskRoom::new);
        let checked = fenced(room, body.fence)
            .and_then(|()| epoch_current(room, body.topology_epoch))
            .and_then(|()| room.not_home(now).map_or(Ok(()), Err))
            .and_then(|()| {
                if !hosted && room.span.is_none() {
                    Err(MigRefusal::UnknownRoom)
                } else {
                    Ok(())
                }
            })
            .map(|()| {
                if let Some(spanned) = room.span_ready.as_ref().filter(|spanned| {
                    spanned.move_id == body.move_id
                        && spanned.ready.topology_epoch == body.topology_epoch
                        && room.link_to(&body.link.peer.server_id).is_some()
                }) {
                    return LinkClaim::Ready(spanned.ready);
                }
                let peer = body.link.peer.server_id.as_str();
                if let Some(linking) = room
                    .linking
                    .get(peer)
                    .filter(|linking| linking.move_id == body.move_id)
                {
                    return LinkClaim::Joined(linking.done.subscribe());
                }
                room.end_linking(
                    |linking| linking.move_id != body.move_id,
                    &Err(MigRefusal::UnknownMove),
                );
                if room.span.is_none()
                    && let Some(first) = room.linking.values().next()
                {
                    return LinkClaim::Behind(first.done.subscribe());
                }
                room.linking.insert(
                    Arc::from(peer),
                    Linking {
                        move_id: body.move_id.clone(),
                        attempt,
                        done: watch::Sender::new(None),
                    },
                );
                LinkClaim::Claimed(attempt)
            });
        Self::prune(&mut state, &body.room);
        checked
    }

    pub async fn link(self: &Arc<Self>, body: &MigLink) -> MigResult<MigSpanReady> {
        let outcome = if body.cross {
            self.cross_link(body).await.map_err(LinkRefused::from)
        } else {
            self.home_link(body).await
        };
        outcome.map_err(|refused| self.link_refused(body, refused))
    }

    fn link_refused(&self, body: &MigLink, refused: LinkRefused) -> MigRefusal {
        let reason = refused.reason.label();
        self.metrics.link_refused(refused.reason);
        tracing::info!(
            event = "voice_mig_link_refused",
            reason,
            refusal = ?refused.refusal,
            room_hash = %room_hash(&body.room),
            peer = body.link.peer.server_id.as_str(),
            move_id = body.move_id.as_str(),
            cross = body.cross,
            "voice migration refused a mig_link"
        );
        let mut state = self.lock();
        let mut event = self.event(MigEventKind::LinkState, &body.room);
        event.move_id = Some(body.move_id.clone());
        event.node = Some(body.link.peer.server_id.clone());
        event.outcome = Some(format!("refused_{reason}"));
        Self::record(&mut state, (self.clock_ms)(), event);
        refused.refusal
    }

    async fn home_link(self: &Arc<Self>, body: &MigLink) -> Result<MigSpanReady, LinkRefused> {
        self.touched();
        let deadline = tokio::time::Instant::now() + LINK_BUDGET;
        let attempt = loop {
            match self.link_checks(body, crate::clock::now())? {
                LinkClaim::Ready(ready) => return Ok(ready),
                LinkClaim::Joined(mut done) => {
                    return match tokio::time::timeout_at(deadline, done.wait_for(Option::is_some))
                        .await
                    {
                        Ok(Ok(outcome)) => outcome
                            .clone()
                            .unwrap_or(Err(MigRefusal::Expired))
                            .map_err(|refusal| LinkRefusal::Joined.with(refusal)),
                        Ok(Err(_)) => Err(LinkRefusal::Superseded.with(MigRefusal::UnknownMove)),
                        Err(_) => Err(LinkRefusal::Expired.with(MigRefusal::Expired)),
                    };
                }
                LinkClaim::Behind(mut done) => {
                    if tokio::time::timeout_at(deadline, done.wait_for(Option::is_some))
                        .await
                        .is_err()
                    {
                        return Err(LinkRefusal::Expired.with(MigRefusal::Expired));
                    }
                }
                LinkClaim::Claimed(attempt) => break attempt,
            }
        };
        let outcome =
            match tokio::time::timeout_at(deadline, self.link_attempt(body, attempt)).await {
                Ok(outcome) => outcome,
                Err(_) => Err(LinkRefusal::Expired.with(MigRefusal::Expired)),
            };
        let answered = outcome.clone().map_err(|refused| refused.refusal);
        let mut state = self.lock();
        if let Some(room) = state.rooms.get_mut(&body.room)
            && room.links_for(&body.move_id, attempt)
        {
            room.stop_attempt(attempt, &answered);
        }
        Self::prune(&mut state, &body.room);
        outcome
    }

    async fn link_attempt(
        self: &Arc<Self>,
        body: &MigLink,
        attempt: u64,
    ) -> Result<MigSpanReady, LinkRefused> {
        let plane = self
            .plane
            .get()
            .filter(|_| self.serves_moves())
            .ok_or(LinkRefusal::NoPlane.incompatible())?;
        let peer: Arc<str> = Arc::from(body.link.peer.server_id.as_str());
        if peer == self.server_id {
            return Err(LinkRefusal::SelfPeer.with(MigRefusal::BadRequest));
        }
        if let Some(followed) = self
            .lock()
            .rooms
            .get(&body.room)
            .and_then(|room| room.span.as_ref())
            .map(|span| span.topology().home_epoch())
            .filter(|followed| *followed != body.home_epoch)
        {
            return Err(LinkRefusal::NotHome.with(MigRefusal::NotHome {
                home: self.server_id.to_string(),
                home_epoch: followed,
            }));
        }
        let handle = self
            .rooms
            .find(&RoomId(body.room.clone()))
            .ok_or(LinkRefusal::RoomGone.with(MigRefusal::UnknownRoom))?;
        let link = plane
            .connect(&body.link)
            .await
            .map_err(|_| LinkRefusal::Connect.incompatible())?;
        if !link.agreement().has_room(&body.room) {
            return Err(LinkRefusal::AgreementRoom.incompatible());
        }
        let limits = self
            .span_growth(&body.room, &peer, &link)
            .map_err(|refusal| LinkRefusal::SpanFull.with(refusal))?;
        if limits.is_some() && !plane.link_desk().media().link_headroom(&body.room) {
            return Err(LinkRefusal::Capacity.with(MigRefusal::Capacity));
        }
        let pin = self.pin(&body.room);
        let (deltas_in, deltas_out) = mpsc::unbounded_channel();
        let (replicates, home_epoch, owners, forward_set) = {
            let state = self.lock();
            let replicates = state
                .rooms
                .get(&body.room)
                .is_none_or(|room| room.span.is_none());
            let (home_epoch, owners, forward_set) = state
                .rooms
                .get(&body.room)
                .and_then(|room| room.span.as_ref())
                .map_or_else(
                    || (body.home_epoch, BTreeMap::new(), ForwardSet::default()),
                    |span| {
                        let owners = span
                            .topology()
                            .owners()
                            .iter()
                            .map(|(conn, record)| {
                                (
                                    conn.to_owned(),
                                    (record.owner.to_string(), record.owner_epoch),
                                )
                            })
                            .collect();
                        (span.topology().home_epoch(), owners, span.forward_set())
                    },
                );
            (replicates, home_epoch, owners, forward_set)
        };
        let request = SnapshotRequest {
            home: self.server_id.to_string(),
            topology_epoch: body.topology_epoch,
            home_epoch,
            owners,
            forward_set: forward_set.clone(),
            seal: Some(SnapshotSeal {
                recipient: body.target_hpke_pub,
                move_id: body.move_id.clone(),
            }),
            now_ms: (self.clock_ms)(),
            replicate: replicates.then_some(deltas_in),
            mark: (!replicates).then_some(pin.pin),
        };
        let snapshot = handle
            .call(
                |reply| {
                    ChannelCommand::Migrate(MigRoomCommand::Snapshot {
                        request: Box::new(request),
                        reply,
                    })
                },
                ROOM_REPLY_TIMEOUT,
            )
            .await
            .map_err(|_| LinkRefusal::SnapshotReply.with(MigRefusal::UnknownRoom))?
            .map_err(|_| LinkRefusal::Snapshot.incompatible())?;
        if !snapshot.fits(limits.unwrap_or_else(|| link.agreement().span_limits())) {
            return Err(LinkRefusal::SnapshotLimits.incompatible());
        }
        let export = export_snapshot(
            &snapshot,
            link.agreement().snapshot_schema,
            link.peer_frames_with_limits(),
        )
        .map_err(|_| LinkRefusal::Export.incompatible())?;
        let mut offered = SpanOffer::default();
        let answered = self
            .offer_and_wait(plane, &link, &peer, body, &export, &mut offered)
            .await;
        let stream = match answered {
            Ok(stream) => stream,
            Err(refusal) => {
                if let Some(sender) = offered.sender.as_mut() {
                    sender.finish();
                }
                return Err(refusal);
            }
        };
        let ready = MigSpanReady {
            topology_epoch: body.topology_epoch,
            snapshot_schema: export.schema,
            snapshot_bytes: export.bytes.len() as u64,
        };
        let install = SpanInstall {
            body,
            attempt,
            peer: &peer,
            home_epoch,
            snapshot: &snapshot,
            forward_set: &forward_set,
            ready,
        };
        self.install_home_span(&install, stream)
            .map_err(|refusal| LinkRefusal::Install.with(refusal))?;
        drop(pin);
        if replicates {
            self.start_replication(&body.room, deltas_out);
        }
        Ok(ready)
    }

    fn start_replication(
        self: &Arc<Self>,
        room: &str,
        mut deltas: mpsc::UnboundedReceiver<Tapped>,
    ) {
        let mut state = self.lock();
        state.next_pump += 1;
        let pump = state.next_pump;
        let Some(record) = state.rooms.get_mut(room).filter(|record| {
            record.replication.is_none()
                && record
                    .span
                    .as_ref()
                    .is_some_and(|span| span.topology().role().is_home())
        }) else {
            return;
        };
        let stop = CancellationToken::new();
        record.replication = Some((pump, stop.clone().drop_guard()));
        let desk = Arc::downgrade(self);
        let name = room.to_owned();
        tokio::spawn(async move {
            let mut queued = VecDeque::new();
            let mut open = true;
            while open || !queued.is_empty() {
                let delta = tokio::select! {
                    () = stop.cancelled() => break,
                    delta = deltas.recv(), if open => {
                        open = delta.is_some();
                        delta
                    }
                    () = tokio::time::sleep(REPLICATION_HELD_RETRY), if !queued.is_empty() => None,
                };
                queued.extend(delta);
                let Some(desk) = desk.upgrade() else { break };
                if !desk.replicate_deltas(&name, &mut queued) {
                    break;
                }
            }
            if let Some(desk) = desk.upgrade() {
                desk.pump_ended(&name, pump);
            }
        });
    }

    fn pump_ended(&self, room: &str, pump: u64) {
        let mut state = self.lock();
        if let Some(record) = state.rooms.get_mut(room)
            && record
                .replication
                .as_ref()
                .is_some_and(|(current, _)| *current == pump)
        {
            record.replication = None;
            Self::prune(&mut state, room);
        }
    }

    fn replicate_deltas(&self, room: &str, queued: &mut VecDeque<Tapped>) -> bool {
        let now = crate::clock::now();
        let mut state = self.lock();
        let DeskState { rooms, movers, .. } = &mut *state;
        let Some(record) = rooms.get_mut(room) else {
            return false;
        };
        let DeskRoom {
            span,
            pins,
            links,
            log,
            resync_marks,
            arrivals,
            ..
        } = &mut *record;
        let Some(span) = span.as_mut() else {
            return false;
        };
        if let RoomRole::Satellite { home } = span.topology().role() {
            Self::forward_demoted(links, home, queued);
            return true;
        }
        let mut messages = Vec::new();
        let mut replicating = true;
        while let Some(tapped) = queued.pop_front() {
            let delta = match tapped {
                Tapped::Delta(delta) => delta,
                Tapped::Relay { conn, message } => {
                    self.send_sequenced(links, log, &mut messages);
                    if let RoomMessage::DaveFanout { conns, op, payload } = &message {
                        let mut by_owner: BTreeMap<Arc<str>, Vec<String>> = BTreeMap::new();
                        for fanned in conns {
                            if let Some(owner) = span.topology().owners().get(fanned) {
                                by_owner
                                    .entry(Arc::clone(&owner.owner))
                                    .or_default()
                                    .push(fanned.clone());
                            }
                        }
                        let routed = by_owner.len() == 1
                            && by_owner.values().all(|part| part.len() == conns.len());
                        if !routed {
                            for part in by_owner.into_values().rev() {
                                queued.push_front(Tapped::Relay {
                                    conn: part[0].clone(),
                                    message: RoomMessage::DaveFanout {
                                        conns: part,
                                        op: *op,
                                        payload: payload.clone(),
                                    },
                                });
                            }
                            continue;
                        }
                    }
                    let Some(owner) = span
                        .topology()
                        .owners()
                        .get(&conn)
                        .map(|owner| Arc::clone(&owner.owner))
                    else {
                        continue;
                    };
                    let Some(link) = links.iter().find(|link| link.peer == owner) else {
                        continue;
                    };
                    if let RoomMessage::DaveWelcomes { conns, .. } = &message
                        && !(link.has(LINK_FEATURE_DAVE_WELCOMES)
                            && conns.iter().all(|welcomed| {
                                span.topology()
                                    .owners()
                                    .get(welcomed)
                                    .is_some_and(|record| record.owner == owner)
                            }))
                    {
                        let Some(relays) = welcomes_as_relays(message) else {
                            tracing::warn!(
                                event = "voice_mig_relay_refused",
                                room,
                                node = owner.as_ref(),
                                "voice migration could not split DAVE welcomes into relays"
                            );
                            continue;
                        };
                        for relay in relays.into_iter().rev() {
                            if let RoomMessage::DaveRelay { conn, .. } = &relay {
                                queued.push_front(Tapped::Relay {
                                    conn: conn.clone(),
                                    message: relay,
                                });
                            }
                        }
                        continue;
                    }
                    if link.send(message) && link.outbound.newly_stalled(now, RELAY_STALL_MAX) {
                        self.metrics.lagging();
                        drop(span.mark_lagging(&owner));
                        tracing::warn!(
                            event = "voice_mig_relay_stalled",
                            room,
                            node = owner.as_ref(),
                            conn = conn.as_str(),
                            pending = link.outbound.pending(),
                            "voice migration marked a satellite lagging after its room link stopped draining"
                        );
                    }
                    continue;
                }
                Tapped::Barrier(release) => {
                    self.send_sequenced(links, log, &mut messages);
                    let seq = span.last_seq();
                    if let Ok(Some(release)) = span.deliver(seq, release) {
                        drop(release);
                    }
                    continue;
                }
                Tapped::Snapshot {
                    mut snapshot,
                    pin,
                    reply,
                } => {
                    self.send_sequenced(links, log, &mut messages);
                    let seq = span.last_seq();
                    for peer in &mut snapshot.peers {
                        if let Some(owner) = span.topology().owners().get(&peer.conn) {
                            peer.owner = owner.owner.to_string();
                            peer.owner_epoch = owner.owner_epoch;
                        }
                    }
                    let listed: BTreeSet<String> = snapshot
                        .peers
                        .iter()
                        .map(|peer| peer.conn.clone())
                        .collect();
                    let unlisted: Vec<_> = span
                        .topology()
                        .owners()
                        .iter()
                        .filter(|(conn, _)| !listed.contains(*conn))
                        .filter_map(|(conn, owner)| {
                            let mut peer = span.topology().remote(conn)?.peer.as_ref().clone();
                            peer.owner = owner.owner.to_string();
                            peer.owner_epoch = owner.owner_epoch;
                            Some(peer)
                        })
                        .collect();
                    snapshot.peers.extend(unlisted);
                    snapshot.replication_seq = seq;
                    if let Some(mark) = resync_marks.get_mut(&pin) {
                        mark.export = Self::announce_resync(span, links, mark, &snapshot);
                    }
                    pins.insert(pin, seq);
                    if reply.send(Ok(*snapshot)).is_err() {
                        pins.remove(&pin);
                    }
                    continue;
                }
            };
            if matches!(delta, RoomDelta::Dave { .. })
                && span.authority(now) != Some(Authority::Acting)
            {
                queued.push_front(Tapped::Delta(delta));
                break;
            }
            if let RoomDelta::PeerJoined(peer) = &delta
                && span.topology().owners().get(&peer.conn).is_none()
                && let Ok(owner) =
                    span.assign_owner(&peer.user_id, &peer.conn, &self.server_id, now)
            {
                messages.push(owner);
            } else if let RoomDelta::PeerJoined(peer) = &delta
                && *peer.owner == *self.server_id
                && let Some(current) = span
                    .topology()
                    .owners()
                    .get(&peer.conn)
                    .filter(|current| {
                        current.owner != self.server_id && current.user_id == peer.user_id
                    })
                    .cloned()
                && !movers.moving(room, &peer.conn)
                && let Ok(SwapAnswer::Written { message, .. }) = span.swap_owner(
                    &peer.user_id,
                    &peer.conn,
                    &self.server_id,
                    current.owner_epoch,
                    now,
                )
            {
                messages.push(message);
            }
            let mut delta = delta;
            if let RoomDelta::PeerJoined(peer) = &mut delta
                && let Some(owner) = span.topology().owners().get(&peer.conn)
            {
                owner.owner.as_ref().clone_into(&mut peer.owner);
                peer.owner_epoch = owner.owner_epoch;
            }
            match &delta {
                RoomDelta::PeerJoined(peer) => arrivals.import(peer.as_ref().clone()),
                RoomDelta::PeerLeft { conn, .. } => arrivals.forget(conn),
                RoomDelta::PeerGrants { conn, grants } => arrivals.regrant(conn, *grants),
                RoomDelta::PeerState { conn, frames } => arrivals.restate(conn, frames),
                RoomDelta::QosPeer { conn, claim } => arrivals.requalify(conn, claim),
                _ => {}
            }
            match span.replicate(delta, now) {
                Ok(message) => messages.push(message),
                Err(_) => {
                    replicating = false;
                    break;
                }
            }
        }
        self.send_sequenced(links, log, &mut messages);
        record.trim_log();
        replicating
    }

    fn forward_demoted(links: &[RoomLink], home: &Arc<str>, queued: &mut VecDeque<Tapped>) {
        let Some(link) = links.iter().find(|link| link.peer == *home) else {
            *queued = std::mem::take(queued)
                .into_iter()
                .filter_map(|tapped| match tapped {
                    Tapped::Delta(
                        RoomDelta::PeerJoined(_)
                        | RoomDelta::PeerLeft { .. }
                        | RoomDelta::PeerState { .. },
                    ) => Some(tapped),
                    Tapped::Snapshot { reply, .. } => {
                        let _ =
                            reply.send(Err(crate::channel::migrate::SnapshotError::NotReplicating));
                        None
                    }
                    Tapped::Delta(_) | Tapped::Barrier(_) | Tapped::Relay { .. } => None,
                })
                .collect();
            return;
        };
        while let Some(tapped) = queued.pop_front() {
            let change = match tapped {
                Tapped::Delta(RoomDelta::PeerJoined(peer)) => RosterChange::Joined(peer),
                Tapped::Delta(RoomDelta::PeerLeft { conn, reason, .. }) => {
                    RosterChange::Left { conn, reason }
                }
                Tapped::Delta(RoomDelta::PeerState { conn, frames }) => {
                    RosterChange::State { conn, frames }
                }
                Tapped::Snapshot { reply, .. } => {
                    let _ = reply.send(Err(crate::channel::migrate::SnapshotError::NotReplicating));
                    continue;
                }
                Tapped::Delta(_) | Tapped::Barrier(_) | Tapped::Relay { .. } => continue,
            };
            link.send(RoomMessage::Roster(change));
        }
    }

    fn send_sequenced(
        &self,
        links: &[RoomLink],
        log: &mut VecDeque<RoomMessage>,
        messages: &mut Vec<RoomMessage>,
    ) {
        for message in messages.drain(..) {
            for link in links {
                if !link.send(message.clone()) {
                    self.metrics.lagging();
                }
            }
            if sequenced_seq(&message).is_some() {
                log.push_back(message);
            }
        }
    }

    fn announce_resync(
        span: &mut RoomSpan<DeliveryRelease>,
        links: &[RoomLink],
        mark: &ResyncMark,
        snapshot: &fluxer_voice_protocol::link::snapshot::RoomSnapshot,
    ) -> Option<SnapshotExport> {
        let link = links
            .iter()
            .find(|link| link.peer == mark.node && link.room_tag == mark.room_tag)?;
        if span.replica_state(&mark.node) != Some(ReplicaState::Lagging) {
            return None;
        }
        let export = export_snapshot(snapshot, mark.schema, mark.peer_frames_with_limits).ok()?;
        if !matches!(
            span.begin_resync_at(&mark.node, snapshot.replication_seq),
            Ok(Some(_))
        ) {
            return None;
        }
        if !link.send(export.announcement.clone()) {
            span.mark_lagging(&mark.node);
            return None;
        }
        Some(export)
    }

    async fn offer_and_wait(
        &self,
        plane: &LinkPlane,
        link: &Arc<LinkConnection>,
        peer: &Arc<str>,
        body: &MigLink,
        export: &crate::migrate::snapshot::SnapshotExport,
        offered: &mut SpanOffer,
    ) -> Result<OfferedStream, LinkRefused> {
        let (link, room_tag, sender, mut receiver) =
            match Self::offer_span(plane, link, body, export).await {
                Ok(offered) => offered,
                Err(refusal) => {
                    let replacement = plane
                        .link(peer)
                        .filter(|current| !Arc::ptr_eq(current, link))
                        .ok_or(refusal)?;
                    Self::offer_span(plane, &replacement, body, export).await?
                }
            };
        offered.sender = Some(sender);
        let answered = receiver.recv().await;
        match answered {
            Ok(Some(RoomMessage::SpanReady { topology_epoch }))
                if topology_epoch == body.topology_epoch =>
            {
                let sender = offered.sender.take().expect("the offer kept its sender");
                Ok(OfferedStream {
                    link,
                    room_tag,
                    sender,
                    receiver,
                })
            }
            Ok(Some(RoomMessage::Abort { reason, .. })) => {
                let mut state = self.lock();
                let mut event = self.event(MigEventKind::LinkState, &body.room);
                event.move_id = Some(body.move_id.clone());
                event.node = Some(peer.to_string());
                event.outcome = Some(reason.wire_value().to_owned());
                Self::record(&mut state, (self.clock_ms)(), event);
                Err(LinkRefusal::PeerAbort.incompatible())
            }
            _ => Err(LinkRefusal::PeerAnswer.incompatible()),
        }
    }

    async fn offer_span(
        plane: &LinkPlane,
        link: &Arc<LinkConnection>,
        body: &MigLink,
        export: &crate::migrate::snapshot::SnapshotExport,
    ) -> Result<(Arc<LinkConnection>, u32, RoomSender, RoomReceiver), LinkRefused> {
        let room_tag = plane.next_tag();
        let stream = link
            .open_room(
                &body.room,
                room_tag,
                body.topology_epoch,
                Some(body.move_id.clone()),
                false,
            )
            .await
            .map_err(|_| LinkRefusal::OfferOpen.incompatible())?;
        let (mut sender, receiver) = stream.split();
        link.send_snapshot(room_tag, export.schema, &export.bytes)
            .await
            .map_err(|_| LinkRefusal::OfferSnapshot.incompatible())?;
        sender
            .send(&export.announcement)
            .await
            .map_err(|_| LinkRefusal::OfferAnnounce.incompatible())?;
        Ok((Arc::clone(link), room_tag, sender, receiver))
    }

    fn install_home_span(
        self: &Arc<Self>,
        install: &SpanInstall<'_>,
        stream: OfferedStream,
    ) -> MigResult<()> {
        let mut state = self.lock();
        let OfferedStream {
            link,
            room_tag,
            mut sender,
            receiver,
        } = stream;
        if let Err(refusal) = self.install_span_locked(&mut state, install) {
            drop(state);
            sender.finish();
            return Err(refusal);
        }
        let room_link = self.spawn_room_link(&install.body.room, &link, room_tag, sender, receiver);
        if let Some(room) = state.rooms.get_mut(&install.body.room) {
            let missed = room.span.as_ref().and_then(|span| {
                room.replay_after(install.snapshot.replication_seq, span.last_seq())
            });
            match missed {
                Some(missed) => {
                    for message in missed {
                        if !room_link.send(message) {
                            self.metrics.lagging();
                        }
                    }
                }
                None => {
                    if let Some(span) = room.span.as_mut() {
                        drop(span.mark_lagging(install.peer));
                    }
                    self.metrics.lagging();
                }
            }
            room.add_link(room_link);
            let DeskRoom {
                span, links, log, ..
            } = &mut *room;
            if let Some(announced) = span
                .as_mut()
                .and_then(|span| span.announce_topology(crate::clock::now()).ok())
            {
                self.send_sequenced(links, log, &mut vec![announced]);
            }
        }
        let mut event = self.event(MigEventKind::LinkState, &install.body.room);
        event.move_id = Some(install.body.move_id.clone());
        event.node = Some(install.peer.to_string());
        event.outcome = Some("span_ready".to_owned());
        Self::record(&mut state, (self.clock_ms)(), event);
        drop(state);
        self.sync_room_media(&install.body.room);
        Ok(())
    }

    fn install_span_locked(
        &self,
        state: &mut DeskState,
        install: &SpanInstall<'_>,
    ) -> MigResult<()> {
        let SpanInstall {
            body,
            attempt,
            peer,
            home_epoch,
            snapshot,
            forward_set,
            ready,
        } = *install;
        let now = crate::clock::now();
        let room = state
            .rooms
            .get_mut(&body.room)
            .filter(|room| room.links_for(&body.move_id, attempt))
            .ok_or(MigRefusal::UnknownMove)?;
        fenced(room, body.fence)?;
        epoch_current(room, body.topology_epoch)?;
        if room.span.is_none() {
            let nodes = [Arc::clone(&self.server_id), Arc::clone(peer)];
            let mut topology = RoomTopology::new(
                Arc::clone(&self.server_id),
                RoomRole::Home,
                home_epoch,
                body.topology_epoch,
                nodes,
            )
            .map_err(|_| MigRefusal::BadRequest)?;
            for peer_snapshot in &snapshot.peers {
                topology.import_owner(
                    &peer_snapshot.conn,
                    OwnerRecord {
                        user_id: peer_snapshot.user_id.clone(),
                        owner: Arc::clone(&self.server_id),
                        owner_epoch: peer_snapshot.owner_epoch,
                    },
                );
            }
            room.span = Some(RoomSpan::home(topology, 0, forward_set, now));
        }
        for peer_snapshot in &snapshot.peers {
            room.arrivals.import(peer_snapshot.clone());
        }
        let span = room.span.as_mut().expect("the span was installed above");
        let contained = span.topology().contains(peer);
        if !contained || span.topology().topology_epoch() < body.topology_epoch {
            let nodes: Vec<Arc<str>> = std::iter::once(Arc::clone(&self.server_id))
                .chain(span.topology().peers().cloned())
                .chain((!contained).then(|| Arc::clone(peer)))
                .collect();
            let refusal = span.rearrange(
                body.topology_epoch,
                nodes,
                &body.room,
                &mut DeskSsrcs(&mut BTreeMap::new()),
            );
            if refusal.is_err() {
                return Err(MigRefusal::StaleEpoch {
                    topology_epoch: room.topology_epoch,
                });
            }
        }
        span.attach_satellite_at(Arc::clone(peer), snapshot.replication_seq)
            .map_err(|refusal| span_refusal(&refusal, room))?;
        room.resyncs.remove(peer);
        room.topology_epoch = room.topology_epoch.max(body.topology_epoch);
        room.move_id = Some(body.move_id.clone());
        room.span_ready = Some(SpannedMove {
            move_id: body.move_id.clone(),
            peer: Arc::clone(peer),
            ready,
        });
        Ok(())
    }

    fn spawn_room_link(
        self: &Arc<Self>,
        room: &str,
        link: &Arc<LinkConnection>,
        room_tag: u32,
        mut sender: RoomSender,
        mut receiver: RoomReceiver,
    ) -> RoomLink {
        let (outbound, mut queued) = room_outbound();
        let stop = CancellationToken::new();
        let peer = Arc::clone(link.peer());
        let desk = Arc::downgrade(self);
        let name = room.to_owned();
        let stopped = stop.clone();
        let from = Arc::clone(&peer);
        tokio::spawn(async move {
            let (replied, mut replies) = mpsc::unbounded_channel::<RoomMessage>();
            let mut roster_sender = sender.take_roster();
            let roster_receiver = receiver.take_roster();
            let (roster_seen, mut seen) = tokio::sync::watch::channel(0u64);
            {
                let (ordered_queue, mut ordered_queued) =
                    mpsc::unbounded_channel::<(u64, RoomMessage, bool)>();
                let ordered_written = queued.written_by();
                let writer = async {
                    let mut rosters_sent = 0u64;
                    loop {
                        let (message, from_queue) = tokio::select! {
                            biased;
                            reply = replies.recv() => (reply, false),
                            message = queued.recv() => (message, true),
                        };
                        let Some(message) = message else { break };
                        if let Some(roster) = roster_sender.as_mut()
                            && message.is_membership()
                        {
                            if roster.send(&message).await.is_err() {
                                break;
                            }
                            rosters_sent += 1;
                            if from_queue {
                                queued.written();
                            }
                            continue;
                        }
                        if ordered_queue
                            .send((rosters_sent, message, from_queue))
                            .is_err()
                        {
                            break;
                        }
                    }
                };
                let ordered_writer = async {
                    while let Some((after, message, from_queue)) = ordered_queued.recv().await {
                        if sender.send_after(after, &message).await.is_err() {
                            break;
                        }
                        if from_queue {
                            ordered_written.written();
                        }
                    }
                };
                let roster_reader = async {
                    let Some(mut roster) = roster_receiver else {
                        return std::future::pending().await;
                    };
                    let mut rosters_read = 0u64;
                    while let Ok(Some(message)) = roster.recv().await {
                        let Some(desk) = desk.upgrade() else { return };
                        for answer in desk.room_message(&name, &from, room_tag, message) {
                            if replied.send(answer).is_err() {
                                return;
                            }
                        }
                        rosters_read += 1;
                        roster_seen.send_replace(rosters_read);
                    }
                };
                let reader = async {
                    while let Ok(Some((after, message))) = receiver.recv_ordered().await {
                        let caught_up = seen.wait_for(|read| *read >= after).await.is_ok();
                        if !caught_up {
                            break;
                        }
                        let Some(desk) = desk.upgrade() else { break };
                        let answers = match message {
                            RoomMessage::SnapshotSent {
                                schema,
                                bytes,
                                digest,
                            } => {
                                let announced = Announced {
                                    schema,
                                    bytes,
                                    digest,
                                };
                                desk.resync_replica(&name, &from, room_tag, announced).await
                            }
                            message => desk.room_message(&name, &from, room_tag, message),
                        };
                        for answer in answers {
                            if replied.send(answer).is_err() {
                                return;
                            }
                        }
                    }
                };
                tokio::select! {
                    () = stopped.cancelled() => {}
                    () = writer => {}
                    () = ordered_writer => {}
                    () = reader => {}
                    () = roster_reader => {}
                }
            }
            sender.finish();
            if let Some(roster) = roster_sender.as_mut() {
                roster.finish();
            }
            if let Some(desk) = desk.upgrade() {
                desk.room_link_ended(&name, &from, room_tag);
            }
        });
        RoomLink {
            peer,
            room_tag,
            link: Arc::downgrade(link),
            outbound,
            stop,
        }
    }

    fn room_link_ended(&self, room: &str, peer: &str, room_tag: u32) {
        let mut state = self.lock();
        let Some(record) = state.rooms.get_mut(room) else {
            return;
        };
        record
            .crossed
            .retain(|link| !(link.peer.as_ref() == peer && link.room_tag == room_tag));
        let before = record.links.len();
        record
            .links
            .retain(|link| !(link.peer.as_ref() == peer && link.room_tag == room_tag));
        if record.links.len() == before {
            return;
        }
        let now = crate::clock::now();
        record.link_lapsed(&Arc::from(peer), now);
        if record.orphaned_satellite(&self.server_id, now) {
            self.release_satellite(&mut state, room, "unlinked");
        }
    }

    fn release_satellite(&self, state: &mut DeskState, name: &str, outcome: &str) {
        self.redirect_standbys(state, name, crate::clock::now());
        let DeskState {
            rooms, span_ssrcs, ..
        } = &mut *state;
        let Some(room) = rooms.get_mut(name) else {
            return;
        };
        if room.span.is_some()
            && let Some(handle) = self.rooms.find(&RoomId(name.to_owned()))
        {
            handle.post(ChannelCommand::Span(SpanCommand::Release { rejoin: true }));
        }
        let move_id = room.move_id.take();
        let deferred = room.deferred_promote.take();
        room.span = None;
        room.hand_home = None;
        room.span_ready = None;
        room.replication = None;
        room.links.clear();
        room.crossed.clear();
        room.crossing.clear();
        room.bound = None;
        room.early.clear();
        room.promoting = false;
        room.demoting = None;
        room.lapsed.clear();
        room.pending_resume = None;
        room.handoff_point = None;
        if let Some(replica) = room.replica.take() {
            DeskSsrcs(span_ssrcs).release_room_ssrcs(name, &replica.ssrcs);
        }
        DeskSsrcs(span_ssrcs).release_room_ssrcs(name, &std::mem::take(&mut room.kept_ssrcs));
        if let Some(deferred) = deferred {
            self.abandon_promote(state, name, &deferred, "failed");
        }
        self.release_role(state, name, crate::clock::now());
        Self::prune(state, name);
        let mut event = self.event(MigEventKind::LinkState, name);
        event.move_id = move_id;
        event.outcome = Some(outcome.to_owned());
        Self::record(state, (self.clock_ms)(), event);
    }

    fn room_message(
        &self,
        room: &str,
        from: &Arc<str>,
        room_tag: u32,
        message: RoomMessage,
    ) -> Vec<RoomMessage> {
        let rearranges = rearranges_media(&message);
        let replies = self.room_message_at(room, from, room_tag, message, false);
        self.promote_caught_up(room, None);
        if rearranges {
            self.sync_room_media(room);
        }
        replies
    }

    fn room_message_at(
        &self,
        room: &str,
        from: &Arc<str>,
        room_tag: u32,
        message: RoomMessage,
        replaying: bool,
    ) -> Vec<RoomMessage> {
        if mig_moves::is_move_message(&message) {
            self.move_link_message(room, from, message);
            return Vec::new();
        }
        let now = crate::clock::now();
        let mut state = self.lock();
        let DeskState {
            rooms,
            span_ssrcs,
            movers,
            ..
        } = &mut *state;
        let Some(record) = rooms.get_mut(room) else {
            return Vec::new();
        };
        if let RoomMessage::ReplicationAck { seq } = message {
            return self.acknowledged(record, from, seq, now);
        }
        let Some(span) = record.span.as_mut() else {
            return Vec::new();
        };
        let from_home =
            matches!(span.topology().role(), RoomRole::Satellite { home } if home == from);
        if !replaying
            && from_home
            && matches!(
                message,
                RoomMessage::Delta { .. }
                    | RoomMessage::OwnerChange { .. }
                    | RoomMessage::Topology { .. }
                    | RoomMessage::ForwardSet(_)
            )
            && let Some(queue) = record.demoting.as_mut()
        {
            if queue.len() < SPAN_EARLY_MAX {
                queue.push_back((Arc::clone(from), room_tag, message));
            } else {
                self.metrics.lagging();
            }
            return Vec::new();
        }
        match message {
            RoomMessage::HandoffSeq { home_epoch, seq }
                if from_home && home_epoch == span.topology().home_epoch() =>
            {
                if span.applying() {
                    match &mut record.handoff_point {
                        Some(point) if point.home_epoch == home_epoch => {
                            point.seq = point.seq.max(seq)
                        }
                        _ => record.handoff_point = Some(HandoffPoint::new(home_epoch, seq)),
                    }
                    Vec::new()
                } else {
                    Self::resume_replication(record, from, home_epoch, seq)
                }
            }
            RoomMessage::Demote { home_epoch } | RoomMessage::HandoffSeq { home_epoch, .. } => {
                let was_home = span.topology().role().is_home();
                let handing = record
                    .hand_home
                    .as_ref()
                    .and_then(HandHome::target)
                    .is_some_and(|to| to == from);
                let serving = movers.serving();
                let observed = span.observe_home(Arc::clone(from), home_epoch);
                if was_home && observed == Ok(true) {
                    if serving && !handing {
                        self.stale_home(&mut state, room, home_epoch);
                    } else {
                        drop(state);
                        self.demote_room(room);
                    }
                }
                Vec::new()
            }
            message @ RoomMessage::DaveRelay {
                direction: RelayDirection::ToClient,
                ..
            } => {
                match deliver_at_satellite(span.topology(), from, message) {
                    Ok(input) => {
                        if let Some(bound) = &record.bound {
                            bound.post(ChannelCommand::Span(SpanCommand::Deliver(input)));
                        }
                    }
                    Err(refusal) => tracing::warn!(
                        event = "voice_mig_relay_refused",
                        room,
                        refusal = %refusal,
                        "voice migration refused a DAVE relay from the home"
                    ),
                }
                Vec::new()
            }
            message @ RoomMessage::DaveWelcomes { .. } => {
                match welcomes_at_satellite(span.topology(), from, message) {
                    Ok((inputs, unowned)) => {
                        for conn in unowned {
                            tracing::warn!(
                                event = "voice_mig_relay_refused",
                                room,
                                conn = conn.as_str(),
                                refusal = %RelayRefusal::NotOwner,
                                "voice migration refused a DAVE welcome from the home for a connection it does not own"
                            );
                        }
                        if let Some(bound) = &record.bound {
                            for input in inputs {
                                bound.post(ChannelCommand::Span(SpanCommand::Deliver(input)));
                            }
                        }
                    }
                    Err(refusal) => tracing::warn!(
                        event = "voice_mig_relay_refused",
                        room,
                        refusal = %refusal,
                        "voice migration refused DAVE welcomes from the home"
                    ),
                }
                Vec::new()
            }
            message @ RoomMessage::DaveFanout { .. } => {
                match fanout_at_satellite(span.topology(), from, message) {
                    Ok(mut fanout) => {
                        for conn in std::mem::take(&mut fanout.unowned) {
                            tracing::warn!(
                                event = "voice_mig_relay_refused",
                                room,
                                conn = conn.as_str(),
                                refusal = %RelayRefusal::NotOwner,
                                "voice migration refused a DAVE fanout from the home for a connection it does not own"
                            );
                        }
                        if !fanout.peers.is_empty()
                            && let Some(bound) = &record.bound
                        {
                            bound.post(ChannelCommand::Span(SpanCommand::DeliverFanout(fanout)));
                        }
                    }
                    Err(refusal) => tracing::warn!(
                        event = "voice_mig_relay_refused",
                        room,
                        refusal = %refusal,
                        "voice migration refused a DAVE fanout from the home"
                    ),
                }
                Vec::new()
            }
            message @ (RoomMessage::DaveRelay { .. } | RoomMessage::Roster(_)) => {
                if span.topology().role().is_home() && !record.promoting {
                    self.sequence_satellite(room, record, movers, from, message, now);
                } else if from_home || record.promoting {
                    if record.early.len() < SPAN_EARLY_MAX {
                        record.early.push_back((Arc::clone(from), message));
                    } else {
                        tracing::warn!(
                            event = "voice_mig_early_full",
                            room,
                            node = from.as_ref(),
                            "voice migration found the early queue full before the room switched"
                        );
                    }
                }
                Vec::new()
            }
            RoomMessage::Unlink { .. }
                if record
                    .crossed
                    .iter()
                    .any(|link| link.peer == *from && link.room_tag == room_tag) =>
            {
                record
                    .crossed
                    .retain(|link| !(link.peer == *from && link.room_tag == room_tag));
                Vec::new()
            }
            RoomMessage::Unlink { topology_epoch } => {
                if topology_epoch >= record.topology_epoch {
                    record
                        .links
                        .retain(|link| !(link.peer == *from && link.room_tag == room_tag));
                    record.link_lapsed(from, now);
                    if record.unlinked_satellite(&self.server_id) {
                        self.release_satellite(&mut state, room, "unlinked");
                    }
                }
                Vec::new()
            }
            message @ (RoomMessage::Wants { .. } | RoomMessage::Feedback { .. }) => {
                if span.topology().contains(from) {
                    self.media_message(room, from, message);
                }
                Vec::new()
            }
            RoomMessage::SpeakingEdge { conn, flags, .. } => {
                if let Some(owner) = span.topology().owners().get(&conn)
                    && owner.owner == *from
                    && (span.topology().role().is_home() || from_home)
                {
                    let class = span
                        .topology()
                        .remote(&conn)
                        .map_or(crate::sfu::qos::QosClass::STANDARD.get(), |remote| {
                            replicated_class(&remote.peer)
                        });
                    let edge = SpeakingEdge {
                        flags,
                        class,
                        at: now,
                    };
                    if from_home {
                        if let Some(point) = &mut record.handoff_point
                            && point.home_epoch == span.topology().home_epoch()
                        {
                            if point.speaking.len() < SPAN_EARLY_MAX {
                                point.speaking.push((owner.clone(), conn, edge));
                            } else {
                                self.metrics.lagging();
                            }
                        }
                        return Vec::new();
                    }
                    if let Ok(SpeakingOutcome::Home(Some(message))) =
                        span.speaking_edge(&conn, edge, now)
                    {
                        for link in &record.links {
                            if !link.send(message.clone()) {
                                self.metrics.lagging();
                            }
                        }
                    }
                    let forward = Self::forward_view(span);
                    self.set_media_forward(room, forward);
                }
                Vec::new()
            }
            message @ RoomMessage::ForwardSet(_) => {
                if matches!(span.apply(from, message), Ok(Applied::ForwardSet)) {
                    let forward = Self::forward_view(span);
                    self.set_media_forward(room, forward);
                }
                Vec::new()
            }
            message @ (RoomMessage::Delta { .. }
            | RoomMessage::OwnerChange { .. }
            | RoomMessage::Topology { .. }) => {
                let moved = match &message {
                    RoomMessage::OwnerChange { conn, owner, .. } => {
                        Some((conn.clone(), owner.clone()))
                    }
                    _ => None,
                };
                match span.apply(from, message) {
                    Ok(Applied::Delta { ack, delta }) => {
                        let forwarded = record.bound.as_ref().map(|bound| (bound, delta.clone()));
                        let applied = record
                            .replica
                            .as_mut()
                            .map_or(Err(()), |replica| replica.apply(room, delta, span_ssrcs));
                        match applied {
                            Ok(restore) => {
                                if let Some((bound, delta)) = forwarded {
                                    bound.post(ChannelCommand::Span(SpanCommand::Delta(delta)));
                                }
                                if let Some(restore) = restore {
                                    self.rooms.hold_restore(
                                        &RoomId(room.to_owned()),
                                        restore,
                                        (self.clock_ms)(),
                                    );
                                }
                                vec![ack]
                            }
                            Err(()) => {
                                span.diverge();
                                self.metrics.lagging();
                                Vec::new()
                            }
                        }
                    }
                    Ok(Applied::Owner { ack }) => {
                        if let Some((conn, owner)) = moved {
                            self.owner_applied(movers, record, room, &conn, &owner, now);
                        }
                        vec![ack]
                    }
                    Ok(Applied::Topology { ack, released }) => {
                        DeskSsrcs(span_ssrcs).release_room_ssrcs(room, &released.released_ssrcs);
                        record.keep_crossed_members();
                        vec![ack]
                    }
                    Ok(Applied::Repeat { ack }) => vec![ack],
                    Ok(Applied::ForwardSet) => Vec::new(),
                    Ok(Applied::Resync { .. }) | Err(_) => {
                        self.metrics.lagging();
                        Vec::new()
                    }
                }
            }
            message @ RoomMessage::MoveSeed { .. } => {
                let RoomMessage::MoveSeed { conn, .. } = &message else {
                    unreachable!("the arm matched a move seed");
                };
                let from_owner = span
                    .topology()
                    .owners()
                    .get(conn)
                    .is_some_and(|owner| owner.owner == *from);
                if from_owner && record.arrivals_mut().seed(&message, crate::clock::now()) {
                    self.deliver_move_seed(record, room, conn);
                } else {
                    tracing::debug!(
                        event = "voice_mig_move_seed_ignored",
                        room,
                        node = from.as_ref(),
                        "voice migration ignored a move seed that refers to no imported peer of the sender"
                    );
                }
                Vec::new()
            }
            RoomMessage::SsrcYield { conn, ssrc } => {
                let topology = span.topology();
                if topology.contains(from)
                    && topology.owns_locally(&conn)
                    && let Some(bound) = &record.bound
                {
                    bound.post(ChannelCommand::Stage(StageCommand::Renumber { conn, ssrc }));
                }
                Vec::new()
            }
            _ => Vec::new(),
        }
    }

    pub fn yield_remote_ssrcs(&self, room: &str, ssrcs: &[u32]) -> usize {
        let state = self.lock();
        let Some(record) = state.rooms.get(room) else {
            return 0;
        };
        let Some(span) = record.span.as_ref() else {
            return 0;
        };
        let topology = span.topology();
        let mut asked = BTreeSet::new();
        let mut sent = 0;
        for &ssrc in ssrcs {
            let Some(remote) = topology.remote_ssrc_owner(ssrc) else {
                continue;
            };
            let Some(owner) = topology.owners().get(remote.conn()) else {
                continue;
            };
            if owner.owner == *topology.local() || !asked.insert(remote.conn()) {
                continue;
            }
            let yielded = record.peer_link(&owner.owner).is_some_and(|link| {
                link.send(RoomMessage::SsrcYield {
                    conn: remote.conn().to_owned(),
                    ssrc,
                })
            });
            tracing::warn!(
                event = "voice_mig_ssrc_yield",
                room,
                owner = owner.owner.as_ref(),
                conn = remote.conn(),
                ssrc,
                yielded,
                "a stage speaker found its SSRC in use by a span peer and requested a renumber from its owner"
            );
            sent += usize::from(yielded);
        }
        sent
    }

    fn acknowledged(
        &self,
        record: &mut DeskRoom,
        from: &Arc<str>,
        seq: u64,
        now: Instant,
    ) -> Vec<RoomMessage> {
        let Some(span) = record.span.as_mut() else {
            return Vec::new();
        };
        let resyncing = matches!(
            span.replica_state(from),
            Some(ReplicaState::Resyncing { .. })
        );
        let _ = span.acknowledged(from, seq, now);
        let activated = resyncing && span.replica_state(from) == Some(ReplicaState::Active);
        let last_seq = span.last_seq();
        let mut replies = Vec::new();
        if activated {
            match record.replay_after(seq, last_seq) {
                Some(replay) => {
                    replies = replay;
                    if record.resyncs.remove(from).is_some() {
                        self.metrics.resync("applied");
                    }
                }
                None => {
                    if let Some(span) = record.span.as_mut() {
                        span.mark_lagging(from);
                    }
                    self.metrics.lagging();
                }
            }
        }
        record.trim_log();
        replies
    }

    async fn resync_replica(
        &self,
        room: &str,
        from: &Arc<str>,
        room_tag: u32,
        announced: Announced,
    ) -> Vec<RoomMessage> {
        let Some(plane) = self.plane.get() else {
            return Vec::new();
        };
        let Some(body) =
            take_announced_snapshot(plane, from, room_tag, &announced, SPAN_READY_TIMEOUT).await
        else {
            self.metrics.resync("failed");
            return Vec::new();
        };
        let mut state = self.lock();
        let ack = self.apply_resync(&mut state, room, from, &announced, &body);
        let mut event = self.event(MigEventKind::LinkState, room);
        event.node = Some(from.to_string());
        event.outcome = Some(
            if ack.is_some() {
                "resynced"
            } else {
                "resync_failed"
            }
            .to_owned(),
        );
        Self::record(&mut state, (self.clock_ms)(), event);
        self.metrics
            .resync(if ack.is_some() { "applied" } else { "failed" });
        ack.into_iter().collect()
    }

    fn apply_resync(
        &self,
        state: &mut DeskState,
        room: &str,
        from: &Arc<str>,
        announced: &Announced,
        body: &[u8],
    ) -> Option<RoomMessage> {
        let DeskState {
            rooms,
            span_ssrcs,
            movers,
            ..
        } = state;
        let record = rooms.get_mut(room)?;
        let span = record.span.as_mut()?;
        if !matches!(span.topology().role(), RoomRole::Satellite { home } if home == from) {
            return None;
        }
        let replica = record.replica.as_mut()?;
        let owned_before: BTreeMap<String, u64> = span
            .topology()
            .owners()
            .owned_by(&self.server_id)
            .filter_map(|conn| {
                span.topology()
                    .owners()
                    .get(conn)
                    .map(|record| (conn.to_owned(), record.owner_epoch))
            })
            .collect();
        DeskSsrcs(span_ssrcs).release_room_ssrcs(room, &replica.ssrcs);
        let imported = match import_snapshot(
            room,
            &self.server_id,
            announced.schema,
            body,
            &announced.digest,
            &mut DeskSsrcs(span_ssrcs),
        ) {
            Ok(imported) => imported,
            Err(_) => {
                let _ = DeskSsrcs(span_ssrcs).reserve_room_ssrcs(room, &replica.ssrcs);
                return None;
            }
        };
        let restored = replica
            .dave
            .resync(&imported.snapshot.dave)
            .ok()
            .and_then(|()| {
                span.resync_from(
                    imported.topology,
                    imported.snapshot.replication_seq,
                    imported.snapshot.forward_set.clone(),
                )
                .ok()
            });
        let Some(ack) = restored else {
            DeskSsrcs(span_ssrcs).release_room_ssrcs(room, &imported.reserved_ssrcs);
            let _ = DeskSsrcs(span_ssrcs).reserve_room_ssrcs(room, &replica.ssrcs);
            return None;
        };
        let mut arrivals = Arrivals::default();
        for peer in imported.snapshot.peers {
            arrivals.import(peer);
        }
        replica.arrivals = arrivals;
        replica.ssrcs = imported.reserved_ssrcs;
        replica.roster = None;
        replica.sink_wants = imported
            .snapshot
            .sink_wants
            .into_iter()
            .map(|entry| (entry.subscriber, entry.wants))
            .collect();
        let owned_after: BTreeSet<&str> =
            span.topology().owners().owned_by(&self.server_id).collect();
        let serving = movers.serving();
        let (removed, disowned): (Vec<String>, Vec<String>) = owned_before
            .into_iter()
            .filter(|(conn, owner_epoch)| {
                !owned_after.contains(conn.as_str())
                    && span
                        .topology()
                        .owners()
                        .get(conn)
                        .is_none_or(|record| record.owner_epoch > *owner_epoch)
            })
            .map(|(conn, _)| conn)
            .partition(|conn| !serving || span.topology().owners().get(conn).is_none());
        for conn in &disowned {
            movers.disowned(room, conn);
        }
        if let Some(bound) = &record.bound
            && let Some(peers) = Self::satellite_view(record)
        {
            bound.post(ChannelCommand::Span(SpanCommand::Reseed(Box::new(
                SatelliteReseed { peers, removed },
            ))));
        }
        Some(ack)
    }

    pub fn resync_lagging(self: &Arc<Self>) {
        let now = crate::clock::now();
        let mut due = Vec::new();
        let mut lapsed = Vec::new();
        {
            let mut state = self.lock();
            for (name, record) in &mut state.rooms {
                let Some(span) = record
                    .span
                    .as_mut()
                    .filter(|span| span.topology().role().is_home())
                else {
                    continue;
                };
                for node in span.poll(now).lagging {
                    self.metrics.lagging();
                    lapsed.push((name.clone(), node.to_string(), "lagging"));
                }
                let satellites: Vec<(Arc<str>, Option<ReplicaState>)> = span
                    .topology()
                    .peers()
                    .map(|node| (Arc::clone(node), span.replica_state(node)))
                    .collect();
                for (node, replica) in satellites {
                    let drained = record
                        .link_to(&node)
                        .is_some_and(|link| link.outbound.pending() == 0);
                    let entry = record.resyncs.entry(Arc::clone(&node));
                    match replica {
                        Some(ReplicaState::Lagging) => {
                            let resync = entry.or_insert(Resync {
                                next_at: now,
                                failures: 0,
                                running: false,
                                sent_at: None,
                            });
                            if !resync.running && resync.next_at <= now && drained {
                                resync.running = true;
                                resync.sent_at = None;
                                due.push((name.clone(), node));
                            }
                        }
                        Some(ReplicaState::Resyncing { .. }) => {
                            let std::collections::btree_map::Entry::Occupied(mut held) = entry
                            else {
                                continue;
                            };
                            let resync = held.get_mut();
                            let stale = resync.sent_at.is_some_and(|sent_at| {
                                now.saturating_duration_since(sent_at) >= SPAN_READY_TIMEOUT
                            });
                            if stale {
                                resync.failures += 1;
                                resync.sent_at = None;
                                resync.next_at = now + resync_backoff(resync.failures);
                                if let Some(span) = record.span.as_mut() {
                                    span.mark_lagging(&node);
                                }
                                self.metrics.resync("failed");
                                lapsed.push((name.clone(), node.to_string(), "resync_failed"));
                            }
                        }
                        Some(ReplicaState::Active) | None => {
                            if let std::collections::btree_map::Entry::Occupied(held) = entry
                                && !held.get().running
                            {
                                held.remove();
                            }
                        }
                    }
                }
                record.trim_log();
            }
            for (name, node, outcome) in lapsed {
                let mut event = self.event(MigEventKind::LinkState, &name);
                event.node = Some(node);
                event.outcome = Some(outcome.to_owned());
                Self::record(&mut state, (self.clock_ms)(), event);
            }
        }
        for (room, node) in due {
            tokio::spawn(Arc::clone(self).resync(room, node));
        }
    }

    async fn resync(self: Arc<Self>, room: String, node: Arc<str>) {
        let sent = tokio::time::timeout(LINK_BUDGET, self.send_resync(&room, &node))
            .await
            .unwrap_or(false);
        let now = crate::clock::now();
        let mut state = self.lock();
        let Some(record) = state.rooms.get_mut(&room) else {
            return;
        };
        let Some(resync) = record.resyncs.get_mut(&node) else {
            return;
        };
        resync.running = false;
        if sent {
            resync.sent_at = Some(now);
            self.metrics.resync("sent");
        } else {
            resync.failures += 1;
            resync.next_at = now + resync_backoff(resync.failures);
            self.metrics.resync("failed");
            if let Some(span) = record.span.as_mut() {
                span.mark_lagging(&node);
            }
            record.trim_log();
        }
        let mut event = self.event(MigEventKind::LinkState, &room);
        event.node = Some(node.to_string());
        event.outcome = Some(if sent { "resync_sent" } else { "resync_failed" }.to_owned());
        Self::record(&mut state, (self.clock_ms)(), event);
    }

    async fn send_resync(self: &Arc<Self>, room: &str, node: &Arc<str>) -> bool {
        let Some(handle) = self.rooms.find(&RoomId(room.to_owned())) else {
            return false;
        };
        let pin = self.pin(room);
        let target = {
            let mut state = self.lock();
            state.rooms.get_mut(room).and_then(|record| {
                let span = record.span.as_ref()?;
                let room_link = record.link_to(node)?;
                let link = room_link.link.upgrade()?;
                let room_tag = room_link.room_tag;
                let epochs = (
                    span.topology().home_epoch(),
                    span.topology().topology_epoch(),
                );
                record.resync_marks.insert(
                    pin.pin,
                    ResyncMark {
                        node: Arc::clone(node),
                        room_tag,
                        schema: link.agreement().snapshot_schema,
                        peer_frames_with_limits: link.peer_frames_with_limits(),
                        export: None,
                    },
                );
                Some((epochs, link, room_tag))
            })
        };
        let Some(((home_epoch, topology_epoch), link, room_tag)) = target else {
            return false;
        };
        let request = SnapshotRequest {
            home: self.server_id.to_string(),
            topology_epoch,
            home_epoch,
            owners: BTreeMap::new(),
            forward_set: ForwardSet::default(),
            seal: None,
            now_ms: (self.clock_ms)(),
            replicate: None,
            mark: Some(pin.pin),
        };
        let answered = handle
            .call(
                |reply| {
                    ChannelCommand::Migrate(MigRoomCommand::Snapshot {
                        request: Box::new(request),
                        reply,
                    })
                },
                ROOM_REPLY_TIMEOUT,
            )
            .await;
        let export = {
            let mut state = self.lock();
            state
                .rooms
                .get_mut(room)
                .and_then(|record| record.resync_marks.remove(&pin.pin))
                .and_then(|mark| mark.export)
        };
        drop(pin);
        drop(answered);
        let Some(export) = export else {
            return false;
        };
        link.send_snapshot(room_tag, export.schema, &export.bytes)
            .await
            .is_ok()
    }

    async fn accept_room(
        self: Arc<Self>,
        link: Arc<LinkConnection>,
        opened: OpenedRoom,
        stream: RoomStream,
    ) {
        if opened.cross {
            return self.accept_cross(link, opened, stream).await;
        }
        if opened.move_id.is_none() {
            return self.accept_relink(link, opened, stream).await;
        }
        let peer = Arc::clone(link.peer());
        let (mut sender, mut receiver) = stream.split();
        let accepted = self.import_room(&link, &opened, &mut receiver).await;
        let reply = match &accepted {
            Ok((topology_epoch, _)) => RoomMessage::SpanReady {
                topology_epoch: *topology_epoch,
            },
            Err(_) => RoomMessage::Abort {
                move_id: opened
                    .move_id
                    .clone()
                    .unwrap_or_else(|| "mv_unknown".to_owned()),
                reason: fluxer_voice_protocol::migrate::control::AbortReason::TargetFailed,
            },
        };
        let acknowledged = match &accepted {
            Ok((_, seq)) => {
                sender.send(&reply).await.is_ok()
                    && sender
                        .send(&RoomMessage::ReplicationAck { seq: *seq })
                        .await
                        .is_ok()
            }
            Err(_) => {
                let _ = sender.send(&reply).await;
                false
            }
        };
        if !acknowledged {
            sender.finish();
            if accepted.is_ok() {
                let mut state = self.lock();
                self.release_satellite(&mut state, &opened.room, "unlinked");
            }
            return;
        }
        let room_link =
            self.spawn_room_link(&opened.room, &link, opened.room_tag, sender, receiver);
        let hosted = self.rooms.find(&RoomId(opened.room.clone())).is_some();
        let mut state = self.lock();
        if let Some(room) = state.rooms.get_mut(&opened.room) {
            room.add_link(room_link);
            room.rereport_to(&peer);
            if !hosted {
                room.report_unhosted_left(&peer);
            }
        }
        let mut event = self.event(MigEventKind::LinkState, &opened.room);
        event.move_id.clone_from(&opened.move_id);
        event.node = Some(peer.to_string());
        event.outcome = Some("span_ready".to_owned());
        Self::record(&mut state, (self.clock_ms)(), event);
        drop(state);
        if let Some(handle) = self.rooms.find(&RoomId(opened.room.clone())) {
            self.bind_room(&opened.room, &handle);
        }
        self.sync_room_media(&opened.room);
    }

    async fn import_room(
        &self,
        link: &Arc<LinkConnection>,
        opened: &OpenedRoom,
        receiver: &mut RoomReceiver,
    ) -> Result<(u64, u64), MigRefusal> {
        let peer = Arc::clone(link.peer());
        {
            let state = self.lock();
            let room = state
                .rooms
                .get(&opened.room)
                .ok_or(MigRefusal::UnknownRoom)?;
            let preparing = room.preparing.as_ref().ok_or(MigRefusal::UnknownMove)?;
            if opened.move_id.as_deref() != Some(preparing.move_id.as_str())
                || preparing.source != *peer
                || opened.topology_epoch < room.topology_epoch
            {
                return Err(MigRefusal::UnknownMove);
            }
        }
        let plane = self.plane.get().ok_or(MigRefusal::LinkIncompatible)?;
        let announced = tokio::time::timeout(SPAN_READY_TIMEOUT, receiver.recv())
            .await
            .map_err(|_| MigRefusal::Expired)?
            .map_err(|_| MigRefusal::LinkIncompatible)?;
        let Some(RoomMessage::SnapshotSent {
            schema,
            bytes,
            digest,
        }) = announced
        else {
            return Err(MigRefusal::BadRequest);
        };
        let (header, body) = plane
            .take_snapshot(&peer, opened.room_tag, SPAN_READY_TIMEOUT)
            .await
            .ok_or(MigRefusal::Expired)?;
        if header.schema != schema || header.len != bytes {
            return Err(MigRefusal::BadRequest);
        }
        let mut state = self.lock();
        let DeskState {
            rooms,
            span_ssrcs,
            movers,
            ..
        } = &mut *state;
        let room = rooms.get_mut(&opened.room).ok_or(MigRefusal::UnknownRoom)?;
        let preparing = room.preparing.as_ref().ok_or(MigRefusal::UnknownMove)?;
        if opened.move_id.as_deref() != Some(preparing.move_id.as_str()) {
            return Err(MigRefusal::UnknownMove);
        }
        if room.span.is_some() {
            let rehoming = Rehoming {
                home: &peer,
                schema,
                body: &body,
                digest: &digest,
                topology_epoch: opened.topology_epoch,
            };
            return self.rehome(
                &opened.room,
                room,
                &mut DeskSsrcs(span_ssrcs),
                movers,
                &rehoming,
            );
        }
        let imported = import_snapshot(
            &opened.room,
            &self.server_id,
            schema,
            &body,
            &digest,
            &mut DeskSsrcs(span_ssrcs),
        )
        .map_err(|refusal| match refusal {
            crate::migrate::snapshot::ImportRefusal::SsrcClash(ssrc) => {
                self.metrics.ssrc_clash();
                MigRefusal::SsrcClash { ssrcs: vec![ssrc] }
            }
            _ => MigRefusal::BadRequest,
        })?;
        let context = HandoverContext {
            room: &opened.room,
            move_id: &preparing.move_id,
            home_epoch: imported.snapshot.home_epoch,
        };
        let dave = match DaveRoom::import(&imported.snapshot.dave, &preparing.keys, context) {
            Ok(dave) => dave,
            Err(_) => {
                self.metrics.dave("refused");
                DeskSsrcs(span_ssrcs).release_room_ssrcs(&opened.room, &imported.reserved_ssrcs);
                return Err(MigRefusal::BadRequest);
            }
        };
        let preparing = room.preparing.take().expect("a preparing room was checked");
        let mut arrivals = Arrivals::default();
        for peer_snapshot in imported.snapshot.peers.iter().cloned() {
            arrivals.import(peer_snapshot);
        }
        let replication_seq = imported.snapshot.replication_seq;
        room.span = Some(RoomSpan::satellite(
            imported.topology,
            replication_seq,
            imported.snapshot.forward_set.clone(),
        ));
        room.replica = Some(Replica {
            dave,
            arrivals,
            ssrcs: imported.reserved_ssrcs,
            imported_at: crate::clock::now(),
            roster: None,
            sink_wants: imported
                .snapshot
                .sink_wants
                .iter()
                .map(|entry| (entry.subscriber.clone(), entry.wants.clone()))
                .collect(),
        });
        room.topology_epoch = room.topology_epoch.max(opened.topology_epoch);
        room.move_id = Some(preparing.move_id);
        Ok((opened.topology_epoch, replication_seq))
    }

    fn rehome(
        &self,
        name: &str,
        room: &mut DeskRoom,
        ssrcs: &mut DeskSsrcs<'_>,
        movers: &mut mig_moves::MoveTable,
        announced: &Rehoming<'_>,
    ) -> Result<(u64, u64), MigRefusal> {
        let Rehoming {
            home,
            topology_epoch,
            ..
        } = *announced;
        let span = room.span.as_ref().ok_or(MigRefusal::UnknownRoom)?;
        if span.topology().role().is_home() {
            return Err(MigRefusal::StaleEpoch {
                topology_epoch: room.topology_epoch,
            });
        }
        let followed = span.topology().home_epoch();
        let refollows = matches!(span.topology().role(), RoomRole::Satellite { home: current } if current == home);
        let owned_before: BTreeMap<String, u64> = span
            .topology()
            .owners()
            .owned_by(&self.server_id)
            .filter_map(|conn| {
                span.topology()
                    .owners()
                    .get(conn)
                    .map(|record| (conn.to_owned(), record.owner_epoch))
            })
            .collect();
        let held: Vec<u32> = room
            .replica
            .as_ref()
            .map(|replica| replica.ssrcs.clone())
            .unwrap_or_default();
        ssrcs.release_room_ssrcs(name, &held);
        let restore = |ssrcs: &mut DeskSsrcs<'_>, taken: &[u32]| {
            ssrcs.release_room_ssrcs(name, taken);
            let _ = ssrcs.reserve_room_ssrcs(name, &held);
        };
        let imported = match import_snapshot(
            name,
            &self.server_id,
            announced.schema,
            announced.body,
            announced.digest,
            ssrcs,
        ) {
            Ok(imported) => imported,
            Err(refusal) => {
                restore(ssrcs, &[]);
                return Err(match refusal {
                    crate::migrate::snapshot::ImportRefusal::SsrcClash(ssrc) => {
                        self.metrics.ssrc_clash();
                        MigRefusal::SsrcClash { ssrcs: vec![ssrc] }
                    }
                    _ => MigRefusal::BadRequest,
                });
            }
        };
        let newer = imported.snapshot.home_epoch > followed
            || (refollows && imported.snapshot.home_epoch == followed);
        if imported.topology.home() != home || !newer {
            restore(ssrcs, &imported.reserved_ssrcs);
            return Err(MigRefusal::StaleEpoch {
                topology_epoch: room.topology_epoch,
            });
        }
        let preparing = room.preparing.as_ref().ok_or(MigRefusal::UnknownMove)?;
        let context = HandoverContext {
            room: name,
            move_id: &preparing.move_id,
            home_epoch: imported.snapshot.home_epoch,
        };
        let Ok(dave) = DaveRoom::import(&imported.snapshot.dave, &preparing.keys, context) else {
            self.metrics.dave("refused");
            restore(ssrcs, &imported.reserved_ssrcs);
            return Err(MigRefusal::BadRequest);
        };
        let preparing = room.preparing.take().expect("a preparing room was checked");
        let mut arrivals = Arrivals::default();
        for peer in imported.snapshot.peers.iter().cloned() {
            arrivals.import(peer);
        }
        let replication_seq = imported.snapshot.replication_seq;
        let span = RoomSpan::satellite(
            imported.topology,
            replication_seq,
            imported.snapshot.forward_set.clone(),
        );
        let owned_after: BTreeSet<&str> =
            span.topology().owners().owned_by(&self.server_id).collect();
        let serving = movers.serving();
        let (removed, disowned): (Vec<String>, Vec<String>) = owned_before
            .into_iter()
            .filter(|(conn, owner_epoch)| {
                !owned_after.contains(conn.as_str())
                    && span
                        .topology()
                        .owners()
                        .get(conn)
                        .is_none_or(|record| record.owner_epoch > *owner_epoch)
            })
            .map(|(conn, _)| conn)
            .partition(|conn| !serving || span.topology().owners().get(conn).is_none());
        for conn in &disowned {
            movers.disowned(name, conn);
        }
        room.span = Some(span);
        room.replica = Some(Replica {
            dave,
            arrivals,
            ssrcs: imported.reserved_ssrcs,
            imported_at: crate::clock::now(),
            roster: None,
            sink_wants: imported
                .snapshot
                .sink_wants
                .into_iter()
                .map(|entry| (entry.subscriber, entry.wants))
                .collect(),
        });
        room.handoff_point = None;
        room.pending_resume = None;
        room.early.clear();
        room.topology_epoch = room.topology_epoch.max(topology_epoch);
        room.move_id = Some(preparing.move_id);
        room.keep_crossed_members();
        if let Some(bound) = &room.bound
            && let Some(peers) = Self::satellite_view(room)
        {
            bound.post(ChannelCommand::Span(SpanCommand::Reseed(Box::new(
                SatelliteReseed { peers, removed },
            ))));
        }
        self.metrics.handoff("rehomed");
        Ok((topology_epoch, replication_seq))
    }

    pub fn handoff(&self, body: &MigHandoff) -> MigResult<MigHandedOff> {
        let outcome = self.handoff_call(body);
        self.sync_room_media(&body.room);
        outcome
    }

    fn handoff_call(&self, body: &MigHandoff) -> MigResult<MigHandedOff> {
        self.touched();
        let now = crate::clock::now();
        let mut state = self.lock();
        Self::mode_allows(&state)?;
        let room = state
            .rooms
            .get_mut(&body.room)
            .ok_or(MigRefusal::UnknownRoom)?;
        fenced(room, body.fence)?;
        epoch_current(room, body.topology_epoch)?;
        if let Some(refusal) = room.not_home(now) {
            return Err(refusal);
        }
        let span = room.span.as_ref().ok_or(MigRefusal::UnknownRoom)?;
        if !span.topology().contains(&body.to) || span.topology().local().as_ref() == body.to {
            return Err(MigRefusal::BadRequest);
        }
        let handoff_seq = span.last_seq();
        let home_epoch = span.topology().home_epoch();
        let hand_home = room
            .hand_home
            .get_or_insert_with(|| HandHome::new(home_epoch));
        let repeat = hand_home.target().is_some();
        let result = hand_home.handoff(
            Arc::from(body.move_id.as_str()),
            Arc::from(body.to.as_str()),
            body.home_epoch,
            handoff_seq,
            now,
        );
        let handoff_seq = match result {
            Ok(seq) => seq,
            Err(HandHomeRefusal::StaleEpoch | HandHomeRefusal::Demoted) => {
                self.metrics.handoff("refused");
                return Err(MigRefusal::StaleEpoch {
                    topology_epoch: room.topology_epoch,
                });
            }
            Err(_) => {
                self.metrics.handoff("refused");
                return Err(MigRefusal::BadRequest);
            }
        };
        if let Some(link) = room.links.iter().find(|link| *link.peer == *body.to)
            && !link.send(RoomMessage::HandoffSeq {
                home_epoch,
                seq: handoff_seq,
            })
        {
            self.metrics.lagging();
        }
        if repeat {
            return Ok(MigHandedOff { handoff_seq });
        }
        self.metrics.handoff("handed_off");
        self.post_room(&body.room, SpanCommand::Hold);
        let mut event = self.event(MigEventKind::Handoff, &body.room);
        event.move_id = Some(body.move_id.clone());
        event.home_epoch = Some(body.home_epoch);
        event.outcome = Some("handed_off".to_owned());
        Self::record(&mut state, (self.clock_ms)(), event);
        Ok(MigHandedOff { handoff_seq })
    }

    pub fn demote(&self, body: &MigDemote) -> MigResult<()> {
        let outcome = self.demote_call(body);
        self.sync_room_media(&body.room);
        outcome
    }

    fn demote_call(&self, body: &MigDemote) -> MigResult<()> {
        self.touched();
        let mut state = self.lock();
        Self::mode_allows(&state)?;
        let room = state
            .rooms
            .get_mut(&body.room)
            .ok_or(MigRefusal::UnknownRoom)?;
        fenced(room, body.fence)?;
        epoch_current(room, body.topology_epoch)?;
        let span = room.span.as_mut().ok_or(MigRefusal::UnknownRoom)?;
        let deposed = span
            .home_lease()
            .is_none_or(crate::migrate::lease::HomeLease::is_demoted);
        if span.fenced_epoch() >= body.home_epoch && deposed {
            return Ok(());
        }
        let handing_to = room.hand_home.as_ref().and_then(HandHome::target).cloned();
        let peers: Vec<Arc<str>> = span.topology().peers().cloned().collect();
        let successor = match (handing_to, peers.as_slice()) {
            (Some(to), _) => Some(to),
            (None, [only]) => Some(only.clone()),
            _ => None,
        };
        let mut handed = false;
        let unannounced = room
            .hand_home
            .as_ref()
            .is_none_or(|hand_home| hand_home.target().is_none());
        let point = (span.topology().home_epoch(), span.last_seq());
        let demoted = match successor.clone() {
            Some(home) if span.topology().role().is_home() => {
                handed = true;
                span.demote(home, body.home_epoch).map(drop)
            }
            _ => span.fence(body.home_epoch).map(drop),
        };
        if let Err(refusal) = demoted {
            return Err(span_refusal(&refusal, room));
        }
        if handed
            && unannounced
            && let Some(home) = successor
            && let Some(link) = room.link_to(&home)
            && !link.send(RoomMessage::HandoffSeq {
                home_epoch: point.0,
                seq: point.1,
            })
        {
            self.metrics.lagging();
        }
        if let Some(hand_home) = &mut room.hand_home {
            let _ = hand_home.demote(body.home_epoch);
        }
        room.topology_epoch = room.topology_epoch.max(body.topology_epoch);
        self.metrics.handoff("demoted");
        let mut event = self.event(MigEventKind::Handoff, &body.room);
        event.move_id.clone_from(&body.move_id);
        event.home_epoch = Some(body.home_epoch);
        event.outcome = Some("demoted".to_owned());
        Self::record(&mut state, (self.clock_ms)(), event);
        drop(state);
        if handed {
            self.demote_room(&body.room);
        }
        Ok(())
    }

    pub fn promote(&self, body: &MigPromote) -> MigResult<()> {
        let outcome = self.promote_call(body);
        self.sync_room_media(&body.room);
        outcome
    }

    fn promote_call(&self, body: &MigPromote) -> MigResult<()> {
        self.touched();
        let now = crate::clock::now();
        let mut state = self.lock();
        Self::mode_allows(&state)?;
        let room = state
            .rooms
            .get_mut(&body.room)
            .ok_or(MigRefusal::UnknownRoom)?;
        fenced(room, body.fence)?;
        epoch_current(room, body.topology_epoch)?;
        let span = room.span.as_ref().ok_or(MigRefusal::UnknownRoom)?;
        if span.topology().home_epoch() == body.home_epoch && span.topology().role().is_home() {
            return Ok(());
        }
        if body.cause == PromoteCause::Handoff
            && body.home_epoch > span.topology().home_epoch()
            && room.behind_handoff_point()
        {
            if room
                .deferred_promote
                .as_ref()
                .is_none_or(|deferred| deferred.home_epoch < body.home_epoch)
            {
                room.deferred_promote = Some(body.clone());
                room.deferrals += 1;
                room.promoting = true;
                self.promote_by_deadline(&body.room, room.deferrals);
            }
            return Err(span_refusal(&SpanRefusal::NotHome, room));
        }
        self.promote_locked(state, body, now)
    }

    fn promote_by_deadline(&self, room: &str, deferral: u64) {
        let Some(me) = self.me.get().cloned() else {
            return;
        };
        let room = room.to_owned();
        tokio::spawn(async move {
            tokio::time::sleep(crate::migrate::link::LINK_LEASE).await;
            if let Some(desk) = me.upgrade() {
                desk.promote_caught_up(&room, Some(deferral));
            }
        });
    }

    fn promote_caught_up(&self, room: &str, deadline: Option<u64>) {
        let mut state = self.lock();
        let Some(record) = state.rooms.get_mut(room) else {
            return;
        };
        if record.deferred_promote.is_none() {
            return;
        }
        let behind = record.behind_handoff_point();
        let due = match deadline {
            Some(deferral) => record.deferrals == deferral,
            None => !behind,
        };
        if !due {
            return;
        }
        let Some(body) = record.deferred_promote.take() else {
            return;
        };
        if behind {
            self.abandon_promote(&mut state, room, &body, "behind");
            return;
        }
        if self
            .promote_locked(state, &body, crate::clock::now())
            .is_err()
        {
            let mut state = self.lock();
            self.abandon_promote(&mut state, room, &body, "failed");
        }
    }

    fn abandon_promote(
        &self,
        state: &mut DeskState,
        room: &str,
        body: &MigPromote,
        outcome: &'static str,
    ) {
        if let Some(record) = state.rooms.get_mut(room) {
            record.deferred_promote = None;
            record.promoting = false;
            let home = record
                .span
                .as_ref()
                .and_then(|span| match span.topology().role() {
                    RoomRole::Satellite { home } => Some(Arc::clone(home)),
                    RoomRole::Home => None,
                });
            record
                .early
                .retain(|(from, _)| home.as_ref().is_some_and(|home| home == from));
            if record
                .deferred_lease
                .is_some_and(|(home_epoch, _)| home_epoch == body.home_epoch)
            {
                record.deferred_lease = None;
            }
        }
        self.metrics.handoff(outcome);
        let mut event = self.event(MigEventKind::Promotion, room);
        event.move_id.clone_from(&body.move_id);
        event.home_epoch = Some(body.home_epoch);
        event.outcome = Some(outcome.to_owned());
        Self::record(state, (self.clock_ms)(), event);
    }

    fn promote_locked(
        &self,
        mut state: std::sync::MutexGuard<'_, DeskState>,
        body: &MigPromote,
        now: Instant,
    ) -> MigResult<()> {
        let room = state
            .rooms
            .get_mut(&body.room)
            .ok_or(MigRefusal::UnknownRoom)?;
        room.deferred_promote = None;
        let span = room.span.as_mut().ok_or(MigRefusal::UnknownRoom)?;
        let previous_epoch = span.topology().home_epoch();
        if let Err(refusal) = span.promote(body.home_epoch, now) {
            let refusal = span_refusal(&refusal, room);
            return Err(refusal);
        }
        if let Some(point) = room.handoff_point.take()
            && point.home_epoch == previous_epoch
            && let Some(message) = point.forward_after_promotion(span, now)
        {
            for link in &room.links {
                if !link.send(message.clone()) {
                    self.metrics.lagging();
                }
            }
        }
        if let Some((home_epoch, received_at)) = room.deferred_lease.take()
            && home_epoch == body.home_epoch
        {
            let _ = span.grant_lease(home_epoch, received_at);
        }
        room.hand_home = Some(HandHome::new(body.home_epoch));
        room.topology_epoch = room.topology_epoch.max(body.topology_epoch);
        let replica = self
            .me
            .get()
            .is_some()
            .then(|| room.replica.take())
            .flatten();
        room.promoting = replica.is_some();
        let cause = match body.cause {
            PromoteCause::Handoff => "handoff",
            PromoteCause::Rescue => "rescue",
            PromoteCause::Settle => "settle",
        };
        self.metrics.promotion(cause);
        let mut event = self.event(MigEventKind::Promotion, &body.room);
        event.move_id.clone_from(&body.move_id);
        event.home_epoch = Some(body.home_epoch);
        event.outcome = Some(cause.to_owned());
        Self::record(&mut state, (self.clock_ms)(), event);
        drop(state);
        if let Some(replica) = replica {
            self.promote_room(&body.room, body.home_epoch, body.move_id.clone(), replica);
        }
        self.confirm_rescues(&body.room);
        Ok(())
    }

    pub async fn participants(
        &self,
        body: &MigParticipants,
    ) -> MigResult<MigResults<MigParticipantResult>> {
        self.touched();
        {
            let mut state = self.lock();
            Self::mode_allows(&state)?;
            let room = state
                .rooms
                .entry(body.room.clone())
                .or_insert_with(DeskRoom::new);
            let current =
                fenced(room, body.fence).and_then(|()| epoch_current(room, body.topology_epoch));
            Self::prune(&mut state, &body.room);
            current?;
        }
        let room_id = RoomId(body.room.clone());
        let handle = self.rooms.find(&room_id).ok_or(MigRefusal::UnknownRoom)?;
        let listed = handle
            .call(
                |reply| ChannelCommand::Participants {
                    reply: ParticipantsReply::Listed(reply),
                },
                ROOM_REPLY_TIMEOUT,
            )
            .await
            .map_err(|_| MigRefusal::Capacity)?;
        let present: BTreeMap<String, u64> = listed
            .iter()
            .filter_map(|participant| parse_identity(&participant.identity))
            .map(|key| (key.connection_id, key.user_id))
            .collect();
        let seamless: Vec<String> = body
            .items
            .iter()
            .filter(|item| item.mode == MoveMode::Seamless && item.token.is_some())
            .map(|item| item.conn.clone())
            .collect();
        let movers: BTreeMap<String, crate::channel::moving::Mover> = self
            .movers_of(&room_id, seamless)
            .await
            .into_iter()
            .map(|mover| (mover.key.connection_id.clone(), mover))
            .collect();
        let now = crate::clock::now();
        let mut state = self.lock();
        let local = self.server_id.clone();
        let mut results = Vec::with_capacity(body.items.len());
        let mut queued = Vec::new();
        let owners = state
            .rooms
            .get(&body.room)
            .and_then(|room| room.span.as_ref())
            .map(|span| {
                body.items
                    .iter()
                    .filter_map(|item| {
                        span.topology()
                            .owners()
                            .get(&item.conn)
                            .map(|owner| (item.conn.clone(), owner.owner.clone()))
                    })
                    .collect::<BTreeMap<_, _>>()
            })
            .unwrap_or_default();
        for item in &body.items {
            let user_matches = present
                .get(&item.conn)
                .is_some_and(|user| user.to_string() == item.user_id);
            let outcome = if owners
                .get(&item.conn)
                .is_some_and(|owner| **owner != *local)
            {
                ParticipantOutcome::NotOwner
            } else if !user_matches {
                ParticipantOutcome::Unknown
            } else if state
                .legacy_closes
                .iter()
                .any(|(room, conn, _)| room.0 == body.room && *conn == item.conn)
            {
                ParticipantOutcome::InFlight
            } else if let Some(outcome) = movers.get(&item.conn).and_then(|mover| {
                (item.mode == MoveMode::Seamless)
                    .then(|| self.offer_move(&mut state, body, item, mover, now))
                    .flatten()
            }) {
                outcome
            } else {
                let fell_back = item.mode == MoveMode::Seamless
                    && movers.get(&item.conn).is_some_and(|mover| mover.negotiated);
                let mode = if fell_back {
                    MoveMode::Seamless
                } else {
                    MoveMode::Legacy
                };
                queued.push((item.conn.clone(), mode));
                ParticipantOutcome::LegacyQueued
            };
            results.push(MigParticipantResult {
                conn: item.conn.clone(),
                outcome,
            });
        }
        if !queued.is_empty() {
            let pacer = state
                .pacer
                .get_or_insert_with(|| ClosePacer::new(CLOSES_PER_SECOND_DEFAULT, now));
            for (conn, _) in &queued {
                pacer.enqueue(conn.clone(), jitter_seed(&body.move_id, conn), now);
            }
        }
        for (conn, mode) in queued {
            state.legacy_closes.push_back((room_id.clone(), conn, mode));
        }
        Self::prune(&mut state, &body.room);
        Ok(MigResults { results })
    }

    pub async fn close_due(&self) -> usize {
        let now = crate::clock::now();
        let due: Vec<(RoomId, Vec<(String, MoveMode)>)> = {
            let mut state = self.lock();
            let DeskState {
                rooms,
                pacer,
                legacy_closes,
                rejoins,
                ..
            } = &mut *state;
            rejoins.observe(
                |room| {
                    rooms
                        .get(room)
                        .and_then(|record| record.span.as_ref())
                        .map(|span| {
                            span.topology()
                                .owners()
                                .iter()
                                .map(|(conn, record)| {
                                    (record.user_id.as_str(), conn, record.owner.as_ref())
                                })
                                .collect()
                        })
                        .unwrap_or_default()
                },
                &self.server_id,
                now,
            );
            let Some(pacer) = pacer.as_mut() else {
                return 0;
            };
            rejoins.feedback(pacer, now);
            let conns = pacer.due(now);
            let mut due: Vec<(RoomId, Vec<(String, MoveMode)>)> = Vec::new();
            for conn in conns {
                let Some(index) = legacy_closes
                    .iter()
                    .position(|(_, queued, _)| *queued == conn)
                else {
                    continue;
                };
                let (room, conn, mode) = legacy_closes
                    .remove(index)
                    .expect("the index was found a moment ago");
                match due.iter_mut().find(|(queued, _)| *queued == room) {
                    Some((_, conns)) => conns.push((conn, mode)),
                    None => due.push((room, vec![(conn, mode)])),
                }
            }
            for (room, _) in &due {
                Self::prune(&mut state, &room.0);
            }
            due
        };
        let mut closed = 0;
        for (room, conns) in due {
            let Some(handle) = self.rooms.find(&room) else {
                continue;
            };
            let listed = handle
                .call(
                    |reply| ChannelCommand::Participants {
                        reply: ParticipantsReply::Listed(reply),
                    },
                    ROOM_REPLY_TIMEOUT,
                )
                .await
                .unwrap_or_default();
            let keys: Vec<crate::channel::api::RosterKey> = listed
                .iter()
                .filter_map(|participant| parse_identity(&participant.identity))
                .collect();
            for (conn, mode) in conns {
                let Some(key) = keys.iter().find(|key| key.connection_id == conn).cloned() else {
                    continue;
                };
                let user_id = key.user_id.to_string();
                if handle
                    .call(
                        |reply| ChannelCommand::Evict { key, reply },
                        ROOM_REPLY_TIMEOUT,
                    )
                    .await
                    .unwrap_or(false)
                {
                    closed += 1;
                    let mut state = self.lock();
                    if state
                        .rooms
                        .get(&room.0)
                        .is_some_and(|record| record.span.is_some())
                    {
                        state
                            .rejoins
                            .closed(&room.0, &user_id, &conn, crate::clock::now());
                    }
                    if mode == MoveMode::Legacy {
                        self.metrics.participant(
                            MoveMode::Legacy,
                            crate::migrate::moves::MoveOutcome::Committed,
                        );
                    }
                }
            }
        }
        closed
    }

    pub fn close_rate(&self) -> Option<u32> {
        self.lock().pacer.as_ref().map(ClosePacer::per_second)
    }

    pub fn legacy_closes_queued(&self) -> usize {
        self.lock().legacy_closes.len()
    }

    pub fn abort(&self, body: &MigAbort) -> MigResult<()> {
        let cancelled = self.cancel_moves(body)?;
        let outcome = match self.abort_call(body) {
            Err(MigRefusal::UnknownMove) if cancelled => {
                let mut state = self.lock();
                let mut event = self.event(MigEventKind::Outcome, &body.room);
                event.move_id = Some(body.move_id.clone());
                event.outcome = Some(body.reason.wire_value().to_owned());
                Self::record(&mut state, (self.clock_ms)(), event);
                Ok(())
            }
            outcome => outcome,
        };
        self.sync_room_media(&body.room);
        outcome
    }

    fn abort_call(&self, body: &MigAbort) -> MigResult<()> {
        self.touched();
        let mut state = self.lock();
        Self::mode_allows(&state)?;
        let room = state
            .rooms
            .get_mut(&body.room)
            .ok_or(MigRefusal::UnknownRoom)?;
        fenced(room, body.fence)?;
        if room
            .move_id
            .as_deref()
            .is_some_and(|move_id| move_id != body.move_id)
        {
            return Err(MigRefusal::UnknownMove);
        }
        let released_preparing = room.preparing.take().is_some();
        room.stop_linking(&body.move_id, &Err(MigRefusal::UnknownMove));
        Self::collapse_aborted_span(room, &body.move_id);
        if let Some(hand_home) = &mut room.hand_home
            && hand_home.abort().is_ok()
        {
            self.metrics.handoff("resumed");
            self.post_room(&body.room, SpanCommand::Resume);
        }
        if room.idle_satellite(&self.server_id) {
            self.release_satellite(&mut state, &body.room, "aborted");
        } else {
            room.move_id = None;
        }
        if !body.finish_in_flight {
            state
                .legacy_closes
                .retain(|(queued, _, _)| queued.0 != body.room);
        }
        if released_preparing {
            self.release_role(&mut state, &body.room, crate::clock::now());
        }
        Self::prune(&mut state, &body.room);
        let mut event = self.event(MigEventKind::Outcome, &body.room);
        event.move_id = Some(body.move_id.clone());
        event.outcome = Some(body.reason.wire_value().to_owned());
        Self::record(&mut state, (self.clock_ms)(), event);
        Ok(())
    }

    fn collapse_aborted_span(room: &mut DeskRoom, move_id: &str) {
        let Some(peer) = room
            .span_ready
            .as_ref()
            .filter(|spanned| spanned.move_id == move_id)
            .map(|spanned| Arc::clone(&spanned.peer))
        else {
            return;
        };
        let Some(span) = room.span.as_ref() else {
            return;
        };
        if !span.topology().role().is_home()
            || span.topology().owners().owned_by(&peer).next().is_some()
        {
            return;
        }
        let only_peer = span.topology().peers().all(|node| *node == peer);
        for link in room.links.iter().filter(|link| link.peer == peer) {
            link.send(RoomMessage::Unlink {
                topology_epoch: room.topology_epoch,
            });
        }
        room.links.retain(|link| link.peer != peer);
        room.span_ready = None;
        if only_peer {
            room.span = None;
            room.replication = None;
        }
    }

    pub fn unlink(&self, body: &MigUnlink) -> MigResult<()> {
        let outcome = self.unlink_call(body);
        self.sync_room_media(&body.room);
        outcome
    }

    fn unlink_call(&self, body: &MigUnlink) -> MigResult<()> {
        self.touched();
        let mut state = self.lock();
        Self::mode_allows(&state)?;
        let local = self.server_id.clone();
        let room = state
            .rooms
            .get_mut(&body.room)
            .ok_or(MigRefusal::UnknownRoom)?;
        fenced(room, body.fence)?;
        epoch_current(room, body.topology_epoch)?;
        if let Some(span) = &room.span {
            let remote_owned = span
                .topology()
                .owners()
                .iter()
                .any(|(_, record)| *record.owner != *local);
            let local_owned = span.topology().owners().owned_by(&local).next().is_some();
            if remote_owned && local_owned {
                return Err(MigRefusal::BadRequest);
            }
        }
        let satellite = room
            .span
            .as_ref()
            .is_some_and(|span| !span.topology().role().is_home());
        for link in room.links.iter().chain(&room.crossed) {
            link.send(RoomMessage::Unlink {
                topology_epoch: body.topology_epoch,
            });
        }
        let rejoin = room.span.as_ref().is_some_and(|span| {
            span.authority(crate::clock::now())
                .is_none_or(|authority| authority == Authority::Demoted)
        });
        self.post_room(&body.room, SpanCommand::Release { rejoin });
        Self::forget_room(&mut state, &body.room);
        if satellite {
            self.release_role(&mut state, &body.room, crate::clock::now());
        }
        Ok(())
    }

    fn forget_room(state: &mut DeskState, name: &str) {
        let removed = state.rooms.remove(name);
        state.movers.forget_room(name);
        if let Some(room) = removed {
            DeskSsrcs(&mut state.span_ssrcs).release_room_ssrcs(name, &room.kept_ssrcs);
            if let Some(replica) = room.replica {
                DeskSsrcs(&mut state.span_ssrcs).release_room_ssrcs(name, &replica.ssrcs);
            }
        }
    }

    pub fn lease(&self, body: &MigLease) -> MigResult<MigResults<MigLeaseResult>> {
        self.touched();
        let now = crate::clock::now();
        let mut state = self.lock();
        Self::mode_allows(&state)?;
        let local = Arc::clone(&self.server_id);
        let metrics = Arc::clone(&self.metrics);
        let serving = state.movers.serving();
        let mut deposed = Vec::new();
        let results = body
            .rooms
            .iter()
            .map(|lease| {
                let Some(room) = state.rooms.get_mut(&lease.room) else {
                    return MigLeaseResult {
                        room: lease.room.clone(),
                        outcome: LeaseOutcome::NotHome,
                    };
                };
                if let Some(span) = room.span.as_mut()
                    && span.topology().role().is_home()
                    && lease.home_epoch > span.topology().home_epoch()
                    && span.observe_home_epoch(lease.home_epoch)
                    && let Some(handle) = self.rooms.find(&RoomId(lease.room.clone()))
                {
                    handle.post(ChannelCommand::Span(SpanCommand::Hold));
                    if serving {
                        deposed.push((lease.room.clone(), lease.home_epoch));
                    }
                }
                if room
                    .deferred_promote
                    .as_ref()
                    .is_some_and(|deferred| deferred.home_epoch == lease.home_epoch)
                {
                    room.deferred_lease = Some((lease.home_epoch, now));
                    return MigLeaseResult {
                        room: lease.room.clone(),
                        outcome: LeaseOutcome::Renewed,
                    };
                }
                let outcome = match room.span.as_mut() {
                    None => LeaseOutcome::NotHome,
                    Some(span) => match span.grant_lease(lease.home_epoch, now) {
                        Ok(()) => {
                            if let Some(hand_home) = room
                                .hand_home
                                .as_mut()
                                .filter(|hand_home| hand_home.holding())
                                && let StatusVerdict::Resume(_) =
                                    hand_home.status(&local, lease.home_epoch)
                            {
                                metrics.handoff("resumed");
                                if let Some(handle) = self.rooms.find(&RoomId(lease.room.clone())) {
                                    handle.post(ChannelCommand::Span(SpanCommand::Resume));
                                }
                            }
                            LeaseOutcome::Renewed
                        }
                        Err(SpanRefusal::NotHome) => {
                            let current = span.topology().home_epoch() == lease.home_epoch;
                            if let Some(satellite) = span.satellite_lease_mut().filter(|_| current)
                            {
                                satellite.grant(now);
                            }
                            LeaseOutcome::NotHome
                        }
                        Err(_) => LeaseOutcome::StaleEpoch,
                    },
                };
                MigLeaseResult {
                    room: lease.room.clone(),
                    outcome,
                }
            })
            .collect();
        for (room, home_epoch) in deposed {
            self.stale_home(&mut state, &room, home_epoch);
        }
        Ok(MigResults { results })
    }

    fn room_status(&self, name: &str, room: &DeskRoom, now: Instant) -> MigRoomStatus {
        let (held, lagging, owners) = room.span.as_ref().map_or_else(
            || (false, Vec::new(), Vec::new()),
            |span| {
                let held = matches!(span.role(now), SpanRole::Home(Authority::Held));
                let owners = span
                    .topology()
                    .owners()
                    .iter()
                    .map(|(conn, record)| OwnerEntry {
                        user_id: record.user_id.clone(),
                        conn: conn.to_owned(),
                        owner: record.owner.to_string(),
                        owner_epoch: record.owner_epoch,
                        phase: None,
                        move_id: None,
                    })
                    .collect();
                (held, span.lagging(), owners)
            },
        );
        MigRoomStatus {
            room: name.to_owned(),
            role: room.role(now),
            topology_epoch: room.topology_epoch,
            home_epoch: room.home_epoch(),
            held,
            lagging,
            owners,
            fresh_group_move: room.fresh_group.clone(),
        }
    }

    pub fn status(&self, body: &MigStatus) -> MigStatusReply {
        self.touched();
        let now = crate::clock::now();
        let state = self.lock();
        let room = body.room.as_ref().map(|name| {
            state.rooms.get(name).map_or_else(
                || MigRoomStatus {
                    room: name.clone(),
                    role: WireRole::Home,
                    topology_epoch: 0,
                    home_epoch: 0,
                    held: false,
                    lagging: Vec::new(),
                    owners: Vec::new(),
                    fresh_group_move: None,
                },
                |room| self.room_status(name, room, now),
            )
        });
        MigStatusReply {
            boot_id: self.boot_id.clone(),
            admin_state: state.admin_state,
            migrate_mode: state.migrate_mode,
            room,
            links: self
                .plane
                .get()
                .map(|plane| plane.health(body.peer.as_deref()))
                .unwrap_or_default(),
        }
    }

    pub fn events(&self, body: MigEvents) -> MigEventsPage {
        self.touched();
        let state = self.lock();
        let since = body.since_seq.unwrap_or(0);
        let limit = usize::from(body.limit.unwrap_or(MIG_EVENTS_LIMIT_MAX));
        let oldest_seq = state
            .events
            .front()
            .map_or(state.next_seq + 1, |event| event.seq);
        let events: Vec<MigEvent> = state
            .events
            .iter()
            .filter(|event| event.seq > since)
            .take(limit)
            .cloned()
            .collect();
        let next_seq = events
            .last()
            .map_or(since.max(state.next_seq), |event| event.seq);
        MigEventsPage {
            truncated: since + 1 < oldest_seq && since < state.next_seq,
            events,
            next_seq,
            oldest_seq,
        }
    }

    pub async fn inventory(&self, body: &MigInventory) -> MigInventoryPage {
        self.touched();
        let limit = usize::from(body.limit.unwrap_or(MIG_INVENTORY_LIMIT_MAX));
        let mut handles = self.rooms.hosted();
        handles.retain(|handle| voice_migrate_room_valid(&handle.room().0));
        handles.sort_by(|left, right| left.room().0.cmp(&right.room().0));
        if let Some(room) = &body.room {
            handles.retain(|handle| handle.room().0 == *room);
        }
        if let Some(cursor) = &body.cursor {
            handles.retain(|handle| handle.room().0.as_str() > cursor.as_str());
        }
        let more = handles.len() > limit;
        handles.truncate(limit);
        let mut rooms = Vec::with_capacity(handles.len());
        for handle in &handles {
            let facts = handle
                .call(
                    |reply| ChannelCommand::Migrate(MigRoomCommand::Facts { reply }),
                    ROOM_REPLY_TIMEOUT,
                )
                .await
                .unwrap_or_default();
            let mut room = self.room_inventory(&handle.room().0, facts);
            if body.room.is_none() {
                room.ssrcs.clear();
            }
            rooms.push(room);
        }
        MigInventoryPage {
            next_cursor: more
                .then(|| rooms.last().map(|room| room.room.clone()))
                .flatten(),
            rooms,
        }
    }

    fn room_inventory(&self, name: &str, facts: RoomFacts) -> MigRoomInventory {
        let now = crate::clock::now();
        let state = self.lock();
        let record = state.rooms.get(name);
        let mut digest = Sha256::new();
        let mut links = 0u8;
        if let Some(span) = record.and_then(|room| room.span.as_ref()) {
            for (conn, owner) in span.topology().owners().iter() {
                digest.update(format!("{conn}={}@{}\n", owner.owner, owner.owner_epoch));
            }
            links = u8::try_from(span.topology().peers().count()).unwrap_or(u8::MAX);
        }
        let owner_digest = hex::encode(digest.finalize());
        MigRoomInventory {
            room: name.to_owned(),
            role: record.map_or(WireRole::Home, |room| room.role(now)),
            topology_epoch: record.map_or(0, |room| room.topology_epoch),
            home_epoch: record.map_or(0, DeskRoom::home_epoch),
            sessions: facts.sessions,
            native_desktop_sessions: facts.native_desktop_sessions,
            publishers: facts.publishers,
            ingress_bps: 0,
            egress_bps: 0,
            classes: facts.classes,
            links,
            dave_epoch: facts.dave_epoch,
            dave_round: facts.dave_round,
            move_id: record.and_then(|room| room.move_id.clone()),
            owner_digest,
            ssrcs: facts.ssrcs,
        }
    }

    pub fn tick(&self) -> Vec<HoldAction> {
        let actions = self.tick_at(crate::clock::now());
        self.sync_media();
        actions
    }

    fn forward_view(span: &RoomSpan<DeliveryRelease>) -> Option<HashSet<Arc<str>>> {
        span.forwarded_speakers()
            .map(|speakers| speakers.into_iter().map(Arc::from).collect())
    }

    fn media_view(
        &self,
        name: &str,
        record: &DeskRoom,
        movers: &mig_moves::MoveTable,
    ) -> Option<MediaView> {
        let span = record.span.as_ref()?;
        if !span.topology().spanned() {
            return None;
        }
        let channel_id = RoomId(name.to_owned()).channel_id()?;
        Some(MediaView {
            room: name.to_owned(),
            channel_id,
            local: Arc::clone(&self.server_id),
            peers: record
                .links
                .iter()
                .chain(
                    record
                        .crossed
                        .iter()
                        .filter(|link| record.link_to(&link.peer).is_none()),
                )
                .map(|link| MediaPeer {
                    node: Arc::clone(&link.peer),
                    room_tag: link.room_tag,
                    link: link.link.clone(),
                    outbound: link.outbound.clone(),
                })
                .collect(),
            remotes: span
                .topology()
                .remote_peers()
                .map(|remote| remote.peer.as_ref().clone())
                .collect(),
            forward: Self::forward_view(span),
            seed_wants: self.seed_wants(name, record, span, movers),
        })
    }

    fn seed_wants(
        &self,
        name: &str,
        record: &DeskRoom,
        span: &RoomSpan<DeliveryRelease>,
        movers: &mig_moves::MoveTable,
    ) -> Vec<(String, Vec<LinkWant>)> {
        let now = crate::clock::now();
        let arrivals = record
            .replica
            .as_ref()
            .map_or(&record.arrivals, |replica| &replica.arrivals);
        let replicated = record
            .replica
            .as_ref()
            .filter(|_| record.move_id.is_some())
            .map(|replica| &replica.sink_wants);
        let remote_ssrcs: BTreeSet<u32> = span
            .topology()
            .remote_peers()
            .filter(|remote| remote.owner() != self.server_id.as_ref())
            .flat_map(|remote| remote.peer.assignment.ssrcs())
            .collect();
        arrivals
            .peers()
            .map(|peer| peer.conn.as_str())
            .filter(|conn| {
                movers.arriving(name, conn)
                    || !arrivals.attached(conn)
                        && span
                            .topology()
                            .owners()
                            .get(conn)
                            .is_none_or(|record| record.owner != self.server_id)
            })
            .filter_map(|conn| {
                let seeded = arrivals.seeded_wants(conn, now);
                let continuity = if seeded.is_empty() {
                    replicated?.get(conn)?.as_slice()
                } else {
                    seeded
                };
                let wants: Vec<LinkWant> = continuity
                    .iter()
                    .filter(|want| remote_ssrcs.contains(&want.ssrc))
                    .cloned()
                    .collect();
                (!wants.is_empty()).then(|| (conn.to_owned(), wants))
            })
            .collect()
    }

    pub fn sync_media(&self) {
        let Some(plane) = self.plane.get() else {
            return;
        };
        let media = Arc::clone(plane.link_desk().media());
        let views: Vec<MediaView> = {
            let state = self.lock();
            state
                .rooms
                .iter()
                .filter_map(|(name, record)| self.media_view(name, record, &state.movers))
                .collect()
        };
        let spanned: BTreeSet<String> = views.iter().map(|view| view.room.clone()).collect();
        for room in media.room_names() {
            if !spanned.contains(&room) {
                media.close(&room);
            }
        }
        for view in views {
            self.install_media_view(&media, view);
        }
    }

    pub(super) fn sync_room_media(&self, room: &str) {
        let Some(plane) = self.plane.get() else {
            return;
        };
        let media = Arc::clone(plane.link_desk().media());
        let view = {
            let state = self.lock();
            state
                .rooms
                .get(room)
                .and_then(|record| self.media_view(room, record, &state.movers))
        };
        match view {
            Some(view) => self.install_media_view(&media, view),
            None => media.close(room),
        }
    }

    fn install_media_view(&self, media: &Arc<LinkMedia>, view: MediaView) {
        let room = view.room.clone();
        let installed = media.sync(view);
        if !installed.is_empty() {
            self.post_room(&room, SpanCommand::RemoteInstalled(installed));
        }
    }

    fn set_media_forward(&self, room: &str, forward: Option<HashSet<Arc<str>>>) {
        if let Some(plane) = self.plane.get() {
            plane.link_desk().media().set_forward(room, forward);
        }
    }

    fn media_message(&self, room: &str, from: &Arc<str>, message: RoomMessage) {
        if let Some(plane) = self.plane.get() {
            plane.link_desk().media().room_message(room, from, message);
        }
    }

    fn speaking_at(
        &self,
        room: &str,
        conn: &str,
        ssrc: u32,
        flags: u8,
        class: u8,
        now: Instant,
    ) -> Option<Option<HashSet<Arc<str>>>> {
        let mut state = self.lock();
        let record = state.rooms.get_mut(room)?;
        let span = record.span.as_mut()?;
        let edge = SpeakingEdge {
            flags,
            class,
            at: now,
        };
        match span.speaking_edge(conn, edge, now) {
            Ok(SpeakingOutcome::Home(Some(message))) => {
                for link in &record.links {
                    if !link.send(message.clone()) {
                        self.metrics.lagging();
                    }
                }
            }
            Ok(SpeakingOutcome::Satellite { .. }) => {
                let home = span.topology().home();
                let at_ms = (self.clock_ms)();
                if let Some(link) = record.links.iter().find(|link| link.peer == *home) {
                    let _ = link.send(RoomMessage::SpeakingEdge {
                        conn: conn.to_owned(),
                        ssrc,
                        flags,
                        at_ms,
                    });
                }
            }
            Ok(SpeakingOutcome::Home(None)) | Err(_) => {}
        }
        Some(Self::forward_view(span))
    }

    fn tick_at(&self, now: Instant) -> Vec<HoldAction> {
        let mut state = self.lock();
        state.tombstones.sweep(now);
        let mut expired = Vec::new();
        for (name, room) in &mut state.rooms {
            if room
                .preparing
                .as_ref()
                .is_some_and(|preparing| preparing.until <= now)
            {
                room.preparing = None;
                expired.push(name.clone());
            }
        }
        for name in &expired {
            self.release_role(&mut state, name, now);
            Self::prune(&mut state, name);
        }
        let orphaned: Vec<String> = state
            .rooms
            .iter()
            .filter(|(_, room)| {
                room.unlinked_satellite(&self.server_id)
                    && room.lapsed.is_empty()
                    && room.replica.as_ref().is_some_and(|replica| {
                        now.saturating_duration_since(replica.imported_at) >= SPAN_READY_TIMEOUT
                    })
            })
            .map(|(name, _)| name.clone())
            .collect();
        for name in &orphaned {
            self.release_satellite(&mut state, name, "expired");
        }
        let lapsed = self.lapsed_satellites(&mut state, now);
        for name in &lapsed {
            self.release_satellite(&mut state, name, "lapsed");
        }
        for (name, nodes, single) in Self::lapsed_peers(&mut state, now) {
            for node in nodes {
                self.post_room(&name, SpanCommand::Lapsed(Arc::clone(&node)));
                let mut event = self.event(MigEventKind::LinkState, &name);
                event.node = Some(node.to_string());
                event.outcome = Some("lapsed".to_owned());
                Self::record(&mut state, (self.clock_ms)(), event);
            }
            if let Some(rejoin) = single {
                if rejoin {
                    self.redirect_standbys(&mut state, &name, now);
                }
                self.post_room(&name, SpanCommand::Release { rejoin });
                Self::forget_room(&mut state, &name);
            }
        }
        if state.movers.serving() {
            self.sweep_ghosts(&mut state, now);
            self.refresh_standbys(&mut state, now);
        }
        for room in state.rooms.values_mut() {
            let Some(published) = room.span.as_mut().and_then(|span| span.speakers_tick(now))
            else {
                continue;
            };
            for link in &room.links {
                if !link.send(published.clone()) {
                    self.metrics.lagging();
                }
            }
        }
        let mut actions = Vec::new();
        for room in state.rooms.values_mut() {
            let Some(hand_home) = &mut room.hand_home else {
                continue;
            };
            if let Some(action) = hand_home.poll(now) {
                self.metrics.hold();
                actions.push(action);
            }
            if hand_home.long_hold(now) {
                self.metrics.long_hold();
            }
        }
        actions
    }

    fn lapsed_satellites(&self, state: &mut DeskState, now: Instant) -> Vec<String> {
        state
            .rooms
            .iter_mut()
            .filter_map(|(name, room)| {
                let home = match room.span.as_ref()?.topology().role() {
                    RoomRole::Satellite { home } => Arc::clone(home),
                    RoomRole::Home => return None,
                };
                if room.link_to(&home).is_some() || room.prepared_by_span_peer(now) {
                    return None;
                }
                let elapsed = now.saturating_duration_since(*room.lapsed.get(&home)?);
                let leased = room
                    .span
                    .as_mut()
                    .and_then(RoomSpan::satellite_lease_mut)
                    .is_some_and(|lease| lease.api_lease_valid(now));
                (elapsed >= SPAN_LAPSE_HOLD || (elapsed >= SPAN_LAPSE_GRACE && !leased))
                    .then(|| name.clone())
            })
            .collect()
    }

    fn lapsed_peers(
        state: &mut DeskState,
        now: Instant,
    ) -> Vec<(String, Vec<Arc<str>>, Option<bool>)> {
        let mut lapsed = Vec::new();
        for (name, room) in &mut state.rooms {
            if !room
                .span
                .as_ref()
                .is_some_and(|span| span.topology().role().is_home())
            {
                continue;
            }
            let due: Vec<Arc<str>> = room
                .lapsed
                .iter()
                .filter(|(node, since)| {
                    now.saturating_duration_since(**since) >= SPAN_LAPSE_HOLD
                        && room.link_to(node).is_none()
                })
                .map(|(node, _)| Arc::clone(node))
                .collect();
            if due.is_empty() {
                continue;
            }
            for node in &due {
                room.lapsed.remove(node);
            }
            let single = room.links.is_empty().then(|| {
                room.span
                    .as_ref()
                    .is_some_and(|span| span.authority(now) == Some(Authority::Demoted))
            });
            lapsed.push((name.clone(), due, single));
        }
        lapsed
    }

    pub fn hold_status(&self, room: &str, home: &str, home_epoch: u64) -> bool {
        let mut state = self.lock();
        let Some(record) = state.rooms.get_mut(room) else {
            return false;
        };
        let Some(hand_home) = &mut record.hand_home else {
            return false;
        };
        match hand_home.status(home, home_epoch) {
            StatusVerdict::Resume(_) => {
                self.metrics.handoff("resumed");
                true
            }
            StatusVerdict::Wait => false,
        }
    }

    fn gauges(&self, state: &DeskState) -> MigGauges {
        let now = crate::clock::now();
        let mut gauges = MigGauges {
            admin_state: Some(state.admin_state),
            ..MigGauges::default()
        };
        if let Some(plane) = self.plane.get() {
            gauges.links[1] = plane.links() as u64;
            for rates in plane.rates() {
                gauges.link_send_bps = gauges.link_send_bps.saturating_add(rates.send_bps);
                gauges.link_receive_bps = gauges.link_receive_bps.saturating_add(rates.receive_bps);
                gauges.link_loss_permille = gauges
                    .link_loss_permille
                    .max(u64::from(rates.loss_permille));
            }
        }
        for room in state.rooms.values() {
            match room.role(now) {
                WireRole::Home if room.span.is_some() => gauges.rooms_home += 1,
                WireRole::Home => {}
                WireRole::Satellite => gauges.rooms_satellite += 1,
                WireRole::Preparing => gauges.rooms_preparing += 1,
            }
            if room
                .preparing
                .as_ref()
                .is_some_and(|preparing| preparing.until > now)
            {
                gauges.reservations_held += 1;
            }
        }
        gauges
    }

    pub fn render(&self, out: &mut crate::metrics::Exposition) {
        let gauges = self.gauges(&self.lock());
        self.metrics.render(&gauges, out);
    }

    pub fn reservations(&self) -> Vec<(String, Reservation)> {
        let now = crate::clock::now();
        self.lock()
            .rooms
            .iter()
            .filter_map(|(name, room)| {
                room.preparing
                    .as_ref()
                    .filter(|preparing| preparing.until > now)
                    .map(|preparing| (name.clone(), preparing.reservation))
            })
            .collect()
    }

    pub fn ping(&self, rooms: u32) -> MigPing {
        let state = self.lock();
        let gauges = self.gauges(&state);
        let spanned = u32::try_from(
            state
                .rooms
                .values()
                .filter(|room| {
                    room.span
                        .as_ref()
                        .is_some_and(|span| span.topology().spanned())
                })
                .count(),
        )
        .unwrap_or(u32::MAX);
        MigPing {
            boot_id: self.boot_id.clone(),
            build: self.build.clone(),
            admin_state: state.admin_state,
            migrate_mode: state.migrate_mode,
            rooms,
            spanned_rooms: spanned,
            links: self
                .plane
                .get()
                .map_or(0, |plane| u32::try_from(plane.links()).unwrap_or(u32::MAX)),
            reservations: u32::try_from(gauges.reservations_held).unwrap_or(u32::MAX),
        }
    }

    pub fn ops(&self) -> OpsView {
        let now = crate::clock::now();
        let state = self.lock();
        OpsView {
            server_id: self.server_id.to_string(),
            boot_id: self.boot_id.clone(),
            admin_state: state.admin_state,
            migrate_mode: state.migrate_mode,
            capabilities: self.capabilities_in(state.migrate_mode),
            rooms: state
                .rooms
                .iter()
                .map(|(name, room)| {
                    let status = self.room_status(name, room, now);
                    OpsRoom {
                        room: name.clone(),
                        role: status.role,
                        topology_epoch: status.topology_epoch,
                        home_epoch: status.home_epoch,
                        fence: room.fence,
                        owners: status.owners,
                        links: room
                            .links
                            .iter()
                            .map(|link| link.peer.to_string())
                            .collect(),
                        crossed: room
                            .crossed
                            .iter()
                            .map(|link| link.peer.to_string())
                            .collect(),
                        replica: room.replica.as_ref().map(|replica| OpsReplica {
                            dave_epoch: replica.dave.call().room().epoch(),
                            arrivals: replica.arrivals.len(),
                            reserved_ssrcs: replica.ssrcs.len(),
                        }),
                    }
                })
                .collect(),
            reservations: u32::try_from(self.gauges(&state).reservations_held).unwrap_or(u32::MAX),
            tombstones: state.tombstones.len(),
            legacy_closes_queued: state.legacy_closes.len(),
        }
    }
}

#[derive(Debug)]
struct DeskBinder(Weak<MigDesk>);

impl SpanBinder for DeskBinder {
    fn bind(&self, room: &RoomId, handle: &ChannelHandle) {
        if let Some(desk) = self.0.upgrade() {
            desk.bind_room(&room.0, handle);
        }
    }
}

impl ArrivalDesk for DeskBinder {
    fn serves_moves(&self) -> bool {
        self.0
            .upgrade()
            .is_some_and(|desk| !desk.capabilities().is_empty())
    }

    fn admit_arrival(
        &self,
        room: &str,
        claim: &MigrateClaim,
        identify: Option<&IdentifyMove>,
        ticket: &str,
        metadata: &str,
        now: Instant,
    ) -> Result<Option<Arrival>, ArrivalRefusal> {
        let desk = self.0.upgrade().ok_or(ArrivalRefusal::NoSpan)?;
        desk.admit_arrival(room, claim, identify, ticket, metadata, now)
    }

    fn release_arrival(&self, room: &str, conn: &str, attachment: u64) {
        if let Some(desk) = self.0.upgrade() {
            desk.release_arrival(room, conn, attachment);
        }
    }

    fn routes_client_ops(&self, room: &str, conn: &str) -> bool {
        self.0
            .upgrade()
            .is_some_and(|desk| desk.routes_client_ops(room, conn))
    }

    fn route_client_op(
        &self,
        room: &str,
        conn: &str,
        op: u8,
        frame: fluxer_voice_protocol::link::room::ForwardedFrame,
    ) -> crate::migrate::arrival::ClientRoute {
        match self.0.upgrade() {
            Some(desk) => desk.route_client_op(room, conn, op, frame),
            None => crate::migrate::arrival::ClientRoute::Local(frame),
        }
    }

    fn move_status(
        &self,
        room: &str,
        conn: &str,
        status: &fluxer_voice_protocol::migrate::wire::MoveStatus,
    ) {
        if let Some(desk) = self.0.upgrade() {
            desk.move_status(room, conn, status);
        }
    }

    fn move_tracks(
        &self,
        room: &str,
        conn: &str,
        tracks: &fluxer_voice_protocol::migrate::wire::MoveTracks,
    ) {
        if let Some(desk) = self.0.upgrade() {
            desk.move_tracks(room, conn, tracks);
        }
    }

    fn arrival_bound(&self, room: &str, conn: &str, move_id: &Arc<str>) {
        if let Some(desk) = self.0.upgrade() {
            desk.arrival_bound(room, conn, move_id);
        }
    }

    fn session_ended(&self, room: &str, conn: &str, resumable: bool) {
        if let Some(desk) = self.0.upgrade() {
            desk.session_ended(room, conn, resumable);
        }
    }

    fn late_resume(
        &self,
        conn: &str,
        negotiated: bool,
        now: Instant,
    ) -> Option<crate::migrate::tombstone::LateResume> {
        self.0
            .upgrade()
            .and_then(|desk| desk.late_resume(conn, negotiated, now))
    }
}

type SatelliteView = Vec<fluxer_voice_protocol::link::snapshot::PeerSnapshot>;

impl MigDesk {
    pub fn not_home(&self, room: &str) -> Option<MigRefusal> {
        let state = self.lock();
        state.rooms.get(room)?.not_home(crate::clock::now())
    }

    fn post_room(&self, room: &str, command: SpanCommand) {
        if let Some(handle) = self.rooms.find(&RoomId(room.to_owned())) {
            handle.post(ChannelCommand::Span(command));
        }
    }

    fn satellite_view(record: &DeskRoom) -> Option<SatelliteView> {
        let span = record.span.as_ref()?;
        if span.topology().role().is_home() {
            return None;
        }
        let replica = record.replica.as_ref()?;
        let peers = replica
            .arrivals
            .peers()
            .cloned()
            .map(|mut peer| {
                if let Some(owner) = span.topology().owners().get(&peer.conn) {
                    peer.owner = owner.owner.to_string();
                    peer.owner_epoch = owner.owner_epoch;
                }
                peer
            })
            .collect();
        Some(peers)
    }

    fn bind_room(self: &Arc<Self>, room: &str, handle: &ChannelHandle) {
        let mut state = self.lock();
        let Some(record) = state.rooms.get_mut(room).filter(|record| {
            !record
                .bound
                .as_ref()
                .is_some_and(|bound| bound.same_room_task(handle))
        }) else {
            return;
        };
        let Some(peers) = Self::satellite_view(record) else {
            return;
        };
        let uplink = self.spawn_uplink(room);
        let (continuity, continuity_rx) = tokio::sync::oneshot::channel();
        self.await_continuity(room, record.move_id.clone(), continuity_rx);
        handle.post(ChannelCommand::Span(SpanCommand::Seed(Box::new(
            SatelliteSeed {
                local: Arc::clone(&self.server_id),
                uplink,
                peers,
                continuity,
            },
        ))));
        record.bound = Some(handle.clone());
    }

    fn await_continuity(
        self: &Arc<Self>,
        room: &str,
        move_id: Option<String>,
        continuity_rx: tokio::sync::oneshot::Receiver<GroupContinuity>,
    ) {
        let desk = Arc::downgrade(self);
        let room = room.to_owned();
        tokio::spawn(async move {
            if let Ok(continuity) = continuity_rx.await
                && let Some(desk) = desk.upgrade()
            {
                desk.group_continued(&room, move_id, continuity);
            }
        });
    }

    fn group_continued(&self, room: &str, move_id: Option<String>, continuity: GroupContinuity) {
        self.metrics.dave(continuity.label());
        if continuity != GroupContinuity::FreshGroup {
            return;
        }
        let mut state = self.lock();
        if let Some(record) = state.rooms.get_mut(room)
            && move_id.is_some()
        {
            record.fresh_group = move_id;
        }
    }

    fn spawn_uplink(self: &Arc<Self>, room: &str) -> mpsc::UnboundedSender<RoomMessage> {
        let (uplink, mut queued) = mpsc::unbounded_channel::<RoomMessage>();
        let desk = Arc::downgrade(self);
        let name = room.to_owned();
        tokio::spawn(async move {
            let mut parked = Parked::new();
            let mut held = Held::new();
            let mut open = true;
            while open || !parked.is_empty() || !held.is_empty() {
                let message = if parked.is_empty() && held.is_empty() {
                    let Some(message) = queued.recv().await else {
                        break;
                    };
                    Some(message)
                } else {
                    tokio::select! {
                        message = queued.recv(), if open => {
                            open = message.is_some();
                            message
                        }
                        () = tokio::time::sleep(UPLINK_PARK_RETRY) => None,
                    }
                };
                let Some(desk) = desk.upgrade() else { break };
                let sends = desk.uplink_plan(&name, &mut parked, &mut held, message);
                let metrics = Arc::clone(&desk.metrics);
                drop(desk);
                for (outbound, message) in sends {
                    if !outbound.send(message) {
                        metrics.lagging();
                    }
                }
            }
        });
        uplink
    }

    fn uplink_plan(
        &self,
        room: &str,
        parked: &mut Parked,
        held: &mut Held,
        message: Option<RoomMessage>,
    ) -> Vec<(RoomOutbound, RoomMessage)> {
        let now = crate::clock::now();
        let state = self.lock();
        let record = state.rooms.get(room);
        if record.is_none_or(|record| record.span.is_none()) {
            parked.clear();
            held.clear();
        }
        let mut sends = Vec::new();
        let conns: Vec<String> = parked.keys().cloned().collect();
        for conn in conns {
            let Some(waiting) = parked.get_mut(&conn) else {
                continue;
            };
            while let Some((since, message)) = waiting.pop_front() {
                match Self::uplinked(record, message) {
                    Uplinked::Send(outbound, message) => sends.push((outbound, message)),
                    Uplinked::Hold(message) => {
                        waiting.push_front((now, message));
                        break;
                    }
                    Uplinked::Park(message)
                        if now.saturating_duration_since(since) < SPAN_READY_TIMEOUT =>
                    {
                        waiting.push_front((since, message));
                        break;
                    }
                    Uplinked::Park(_) | Uplinked::Drop => {
                        tracing::warn!(
                            event = "voice_mig_relay_refused",
                            room,
                            conn = conn.as_str(),
                            "voice migration dropped a DAVE relay for a connection this node does not own"
                        );
                    }
                }
            }
            if waiting.is_empty() {
                parked.remove(&conn);
            }
        }
        while let Some((since, message)) = held.pop_front() {
            if now.saturating_duration_since(since) >= SPAN_LAPSE_HOLD {
                self.metrics.lagging();
                tracing::warn!(
                    event = "voice_mig_uplink_expired",
                    room,
                    "voice migration dropped a message held for the home past the lapse hold"
                );
                continue;
            }
            if let Some(message) = self.uplink_route(record, parked, message, now, &mut sends) {
                held.push_front((since, message));
                break;
            }
        }
        let Some(message) = message else {
            return sends;
        };
        if !held.is_empty() {
            if held.len() < SPAN_EARLY_MAX {
                held.push_back((now, message));
            } else {
                self.metrics.lagging();
                tracing::warn!(
                    event = "voice_mig_uplink_full",
                    room,
                    "voice migration found the uplink hold full while the home link is missing"
                );
            }
            return sends;
        }
        if let Some(message) = self.uplink_route(record, parked, message, now, &mut sends) {
            held.push_back((now, message));
        }
        sends
    }

    fn uplink_route(
        &self,
        record: Option<&DeskRoom>,
        parked: &mut Parked,
        message: RoomMessage,
        now: Instant,
        sends: &mut Vec<(RoomOutbound, RoomMessage)>,
    ) -> Option<RoomMessage> {
        if let RoomMessage::DaveRelay { conn, .. } = &message
            && let Some(waiting) = parked.get_mut(conn)
        {
            waiting.push_back((now, message));
            return None;
        }
        match Self::uplinked(record, message) {
            Uplinked::Send(outbound, message) => sends.push((outbound, message)),
            Uplinked::Hold(message) => return Some(message),
            Uplinked::Park(message) => {
                if let RoomMessage::DaveRelay { conn, .. } = &message
                    && parked.values().map(VecDeque::len).sum::<usize>() < SPAN_EARLY_MAX
                {
                    parked
                        .entry(conn.clone())
                        .or_default()
                        .push_back((now, message));
                }
            }
            Uplinked::Drop => self.metrics.lagging(),
        }
        None
    }

    fn uplinked(record: Option<&DeskRoom>, message: RoomMessage) -> Uplinked {
        let Some(record) = record else {
            return Uplinked::Drop;
        };
        let Some(span) = record.span.as_ref() else {
            return Uplinked::Drop;
        };
        let topology = span.topology();
        let RoomRole::Satellite { home } = topology.role() else {
            return Uplinked::Drop;
        };
        if !matches!(
            message,
            RoomMessage::DaveRelay {
                direction: RelayDirection::ToHome,
                ..
            } | RoomMessage::Roster(_)
        ) {
            return Uplinked::Drop;
        }
        let Some(outbound) = record.link_to(home).map(|link| link.outbound.clone()) else {
            return Uplinked::Hold(message);
        };
        let message = match message {
            RoomMessage::DaveRelay {
                conn,
                direction: RelayDirection::ToHome,
                op,
                payload,
            } => {
                if topology.owners().get(&conn).is_none() {
                    return Uplinked::Park(RoomMessage::DaveRelay {
                        conn,
                        direction: RelayDirection::ToHome,
                        op,
                        payload,
                    });
                }
                let bytes = payload.len();
                match relay_to_home(topology, &conn, op, payload) {
                    Ok(message) => message,
                    Err(refusal) => {
                        tracing::warn!(
                            event = "voice_mig_relay_refused",
                            conn = conn.as_str(),
                            op,
                            bytes,
                            refusal = %refusal,
                            "voice migration refused a DAVE relay toward the home"
                        );
                        return Uplinked::Drop;
                    }
                }
            }
            message @ RoomMessage::Roster(_) => message,
            _ => return Uplinked::Drop,
        };
        Uplinked::Send(outbound, message)
    }

    fn sequence_satellite(
        &self,
        room: &str,
        record: &mut DeskRoom,
        movers: &mig_moves::MoveTable,
        from: &Arc<str>,
        message: RoomMessage,
        now: Instant,
    ) {
        let DeskRoom {
            span, links, log, ..
        } = record;
        let Some(span) = span.as_mut().filter(|span| {
            span.topology().role().is_home()
                && span.topology().contains(from)
                && **from != *self.server_id
        }) else {
            return;
        };
        let command = match message {
            message @ RoomMessage::DaveRelay { .. } => {
                match accept_at_home(span.topology(), from, message) {
                    Ok(input) => SpanCommand::Relayed(input),
                    Err(refusal) => {
                        tracing::warn!(
                            event = "voice_mig_relay_refused",
                            room,
                            node = from.as_ref(),
                            refusal = %refusal,
                            "voice migration refused a DAVE relay from a satellite"
                        );
                        return;
                    }
                }
            }
            RoomMessage::Roster(change) => {
                let conn = change.conn().to_owned();
                let owner = span.topology().owners().get(&conn).cloned();
                let mut legacy = false;
                let owner_epoch = match (&change, owner) {
                    (RosterChange::Joined(peer), None) => {
                        let Ok(message) = span.assign_owner(&peer.user_id, &conn, from, now) else {
                            return;
                        };
                        let RoomMessage::OwnerChange { owner_epoch, .. } = &message else {
                            return;
                        };
                        let owner_epoch = *owner_epoch;
                        let mut remote = peer.as_ref().clone();
                        remote.owner = from.to_string();
                        remote.owner_epoch = owner_epoch;
                        span.delocalize(remote);
                        let mut messages = vec![message];
                        self.send_sequenced(links, log, &mut messages);
                        owner_epoch
                    }
                    (_, Some(owner)) if owner.owner == *from => owner.owner_epoch,
                    (RosterChange::Joined(peer), Some(owner))
                        if owner.user_id == peer.user_id && !movers.moving(room, &conn) =>
                    {
                        match span.swap_owner(&peer.user_id, &conn, from, owner.owner_epoch, now) {
                            Ok(SwapAnswer::Written { message, record }) => {
                                let mut messages = vec![message];
                                self.send_sequenced(links, log, &mut messages);
                                tracing::info!(
                                    event = "voice_mig_legacy_arrival",
                                    room,
                                    node = from.as_ref(),
                                    "voice migration gave a legacy connection to the satellite it reconnected to"
                                );
                                legacy = true;
                                record.owner_epoch
                            }
                            Ok(SwapAnswer::Settled(record)) if record.owner == *from => {
                                record.owner_epoch
                            }
                            answer => {
                                tracing::warn!(
                                    event = "voice_mig_legacy_arrival_refused",
                                    room,
                                    node = from.as_ref(),
                                    answer = ?answer,
                                    "voice migration kept the owner of a legacy connection that reconnected to a satellite"
                                );
                                return;
                            }
                        }
                    }
                    _ => {
                        tracing::warn!(
                            event = "voice_mig_roster_refused",
                            room,
                            node = from.as_ref(),
                            "voice migration refused a roster change for a connection the satellite does not own"
                        );
                        return;
                    }
                };
                match change {
                    RosterChange::Joined(peer) if legacy => SpanCommand::LegacyArrival {
                        from: Arc::clone(from),
                        owner_epoch,
                        peer,
                    },
                    change => SpanCommand::Remote {
                        from: Arc::clone(from),
                        owner_epoch,
                        change,
                    },
                }
            }
            _ => return,
        };
        self.post_room(room, command);
    }

    fn resume_replication(
        record: &mut DeskRoom,
        from: &Arc<str>,
        home_epoch: u64,
        seq: u64,
    ) -> Vec<RoomMessage> {
        if record.replica.is_none() {
            record.pending_resume = Some((Arc::clone(from), home_epoch, seq));
            return Vec::new();
        }
        let Some(span) = record.span.as_mut() else {
            return Vec::new();
        };
        if span.last_seq() != seq {
            return Vec::new();
        }
        let forward_set = span.forward_set();
        span.resync(seq, forward_set)
            .map(|ack| vec![ack])
            .unwrap_or_default()
    }

    fn demote_room(&self, room: &str) {
        let Some(me) = self.me.get().and_then(Weak::upgrade) else {
            return;
        };
        let Some(handle) = self.rooms.find(&RoomId(room.to_owned())) else {
            return;
        };
        let uplink = me.spawn_uplink(room);
        let (reply, answer) = tokio::sync::oneshot::channel();
        {
            let mut state = self.lock();
            if let Some(record) = state.rooms.get_mut(room) {
                record.bound = Some(handle.clone());
                record.demoting.get_or_insert_with(VecDeque::new);
            }
            handle.post(ChannelCommand::Span(SpanCommand::Demote {
                local: Arc::clone(&self.server_id),
                uplink,
                reply,
            }));
        }
        let name = room.to_owned();
        tokio::spawn(async move {
            if let Ok(demoted) = answer.await {
                me.install_demoted(&name, &handle, demoted);
            }
            me.replay_demoting(&name);
        });
    }

    fn replay_demoting(&self, room: &str) {
        loop {
            let (from, room_tag, message) = {
                let mut state = self.lock();
                let Some(record) = state.rooms.get_mut(room) else {
                    return;
                };
                let Some(queue) = record.demoting.as_mut() else {
                    return;
                };
                let Some(next) = queue.pop_front() else {
                    record.demoting = None;
                    return;
                };
                next
            };
            let replies = self.room_message_at(room, &from, room_tag, message, true);
            let state = self.lock();
            let link = state.rooms.get(room).and_then(|record| {
                record
                    .links
                    .iter()
                    .find(|link| link.peer == from && link.room_tag == room_tag)
            });
            for reply in replies {
                if !link.is_some_and(|link| link.send(reply)) {
                    self.metrics.lagging();
                }
            }
        }
    }

    fn install_demoted(&self, room: &str, handle: &ChannelHandle, demoted: Demoted) {
        let mut state = self.lock();
        let DeskState {
            rooms, span_ssrcs, ..
        } = &mut *state;
        let Some(record) = rooms.get_mut(room).filter(|record| {
            record
                .span
                .as_ref()
                .is_some_and(|span| !span.topology().role().is_home())
        }) else {
            return;
        };
        let mut arrivals = std::mem::take(&mut record.arrivals);
        let mut ssrcs = Vec::new();
        for peer in demoted.peers {
            let owned: Vec<u32> = peer.assignment.ssrcs().collect();
            if DeskSsrcs(span_ssrcs)
                .reserve_room_ssrcs(room, &owned)
                .is_ok()
            {
                ssrcs.extend(owned);
            }
            arrivals.import(peer);
        }
        ssrcs.sort_unstable();
        ssrcs.dedup();
        record.replica = Some(Replica {
            dave: demoted.dave,
            arrivals,
            ssrcs,
            imported_at: crate::clock::now(),
            roster: demoted.roster,
            sink_wants: BTreeMap::new(),
        });
        record.bound = Some(handle.clone());
        if let Some((from, home_epoch, seq)) = record.pending_resume.take() {
            let replies = Self::resume_replication(record, &from, home_epoch, seq);
            if let Some(link) = record.link_to(&from) {
                for reply in replies {
                    link.send(reply);
                }
            }
        }
    }

    fn promote_room(&self, room: &str, home_epoch: u64, move_id: Option<String>, replica: Replica) {
        let Some(me) = self.me.get().and_then(Weak::upgrade) else {
            return;
        };
        let handle = self.rooms.start(&RoomId(room.to_owned()));
        let now = crate::clock::now();
        let mut state = self.lock();
        let DeskState { rooms, movers, .. } = &mut *state;
        let Some(record) = rooms.get_mut(room) else {
            return;
        };
        let current = record.span.as_ref().is_some_and(|span| {
            span.topology().role().is_home() && span.topology().home_epoch() == home_epoch
        });
        record.promoting = false;
        let Some(handle) = handle.filter(|_| current) else {
            record.replica = Some(replica);
            return;
        };
        let span = record
            .span
            .as_mut()
            .expect("the promoted span was checked above");
        let last_seq = span.last_seq();
        let satellites: Vec<Arc<str>> = span.topology().peers().cloned().collect();
        for node in &satellites {
            let _ = span.attach_satellite_at(Arc::clone(node), last_seq);
        }
        let Replica {
            dave,
            arrivals,
            ssrcs,
            roster,
            ..
        } = replica;
        let peers = arrivals
            .peers()
            .cloned()
            .map(|mut peer| {
                if let Some(owner) = span.topology().owners().get(&peer.conn) {
                    peer.owner = owner.owner.to_string();
                    peer.owner_epoch = owner.owner_epoch;
                }
                peer
            })
            .collect();
        record.arrivals.merge(arrivals);
        for node in &satellites {
            record.link_lapsed(node, now);
        }
        for link in &record.links {
            if satellites.contains(&link.peer) {
                link.send(RoomMessage::HandoffSeq {
                    home_epoch,
                    seq: last_seq,
                });
            }
        }
        let (tap, tapped) = mpsc::unbounded_channel();
        let (continuity, continuity_rx) = tokio::sync::oneshot::channel();
        me.await_continuity(
            room,
            move_id.or_else(|| record.move_id.clone()),
            continuity_rx,
        );
        handle.post(ChannelCommand::Span(SpanCommand::Promote(Box::new(
            Promotion {
                local: Arc::clone(&self.server_id),
                dave,
                peers,
                roster,
                replicate: tap,
                now_ms: (self.clock_ms)(),
                continuity,
            },
        ))));
        record.kept_ssrcs = ssrcs;
        record.bound = None;
        record.pending_resume = None;
        let early: Vec<(Arc<str>, RoomMessage)> = record.early.drain(..).collect();
        for (from, message) in early {
            self.sequence_satellite(room, record, movers, &from, message, now);
        }
        drop(state);
        me.start_replication(room, tapped);
    }
}

impl SpeakingHost for MigDesk {
    fn speaking(&self, room: &str, conn: &str, ssrc: u32, flags: u8, class: u8) {
        if let Some(forward) = self.speaking_at(room, conn, ssrc, flags, class, crate::clock::now())
        {
            self.set_media_forward(room, forward);
        }
    }

    fn installed(&self, room: &str, conns: Vec<String>) {
        self.post_room(room, SpanCommand::RemoteInstalled(conns));
    }
}

impl LinkHost for MigDesk {
    fn heartbeat_vouch(&self, peer: &str, seq: u64, sent_at: Instant) -> Option<u32> {
        let mut state = self.lock();
        state
            .rooms
            .values_mut()
            .filter_map(|room| room.span.as_mut())
            .filter(|span| {
                matches!(span.topology().role(), RoomRole::Satellite { home } if home.as_ref() == peer)
            })
            .filter_map(|span| span.satellite_lease_mut()?.vouch_for_heartbeat(seq, sent_at))
            .min()
    }

    fn heard_heartbeat(
        &self,
        peer: &Arc<str>,
        vouch_ms: Option<u32>,
        received_at: Instant,
    ) -> bool {
        let mut state = self.lock();
        let mut counted = false;
        for span in state
            .rooms
            .values_mut()
            .filter_map(|room| room.span.as_mut())
        {
            match span.topology().role() {
                RoomRole::Satellite { home } if home == peer => {
                    if let Some(lease) = span.satellite_lease_mut() {
                        lease.heard(received_at);
                    }
                }
                RoomRole::Home if span.topology().contains(peer) => {
                    if let Some(vouch_ms) = vouch_ms {
                        counted |= span.vouch(peer, vouch_ms, received_at);
                    }
                }
                _ => {}
            }
        }
        counted
    }

    fn heard_ack(
        &self,
        peer: &str,
        ack: LinkHeartbeatAck,
        rtt: Option<Duration>,
        received_at: Instant,
    ) {
        if let Some(rtt) = rtt {
            self.metrics.link_rtt(rtt.as_secs_f64());
        }
        let mut state = self.lock();
        for span in state
            .rooms
            .values_mut()
            .filter_map(|room| room.span.as_mut())
        {
            if matches!(span.topology().role(), RoomRole::Satellite { home } if home.as_ref() == peer)
                && let Some(lease) = span.satellite_lease_mut()
            {
                lease.acknowledged(ack.seq, ack.vouch_acknowledged, received_at);
            }
        }
    }

    fn room_opened(
        self: Arc<Self>,
        link: Arc<LinkConnection>,
        opened: OpenedRoom,
        stream: RoomStream,
    ) {
        tokio::spawn(self.accept_room(link, opened, stream));
    }

    fn link_installed(self: Arc<Self>, link: Arc<LinkConnection>) {
        let now = crate::clock::now();
        let (satellites, crosses): (Vec<String>, Vec<String>) = {
            let state = self.lock();
            (
                state
                    .rooms
                    .iter()
                    .filter(|(_, room)| room.relinks_satellite(&link, now))
                    .map(|(name, _)| name.clone())
                    .collect(),
                state
                    .rooms
                    .iter()
                    .filter(|(_, room)| room.recrosses(&link, &self.server_id))
                    .map(|(name, _)| name.clone())
                    .collect(),
            )
        };
        for room in satellites {
            tokio::spawn(Arc::clone(&self).relink_satellite(room, Arc::clone(&link)));
        }
        for room in crosses {
            tokio::spawn(Arc::clone(&self).recross(room, Arc::clone(&link)));
        }
    }

    fn spans_with(&self, peer: &str) -> bool {
        self.lock().rooms.values().any(|room| {
            room.span
                .as_ref()
                .is_some_and(|span| span.topology().contains(peer))
        })
    }

    fn link_lost(&self, link: &Arc<LinkConnection>) {
        let lost_link = Arc::downgrade(link);
        let now = crate::clock::now();
        let mut state = self.lock();
        let mut lost = Vec::new();
        let mut unlinked = Vec::new();
        for (name, room) in &mut state.rooms {
            let crossed = room.crossed.len();
            room.crossed
                .retain(|room_link| !Weak::ptr_eq(&room_link.link, &lost_link));
            if room.crossed.len() != crossed
                && !room.crossed.iter().any(|kept| kept.peer == *link.peer())
            {
                room.uncrossed.insert(Arc::clone(link.peer()));
            }
            let before = room.links.len();
            room.links
                .retain(|room_link| !Weak::ptr_eq(&room_link.link, &lost_link));
            if room.links.len() != before {
                room.link_lapsed(link.peer(), now);
                lost.push((name.clone(), room.orphaned_satellite(&self.server_id, now)));
            }
            if !room
                .links
                .iter()
                .chain(&room.crossed)
                .any(|kept| kept.peer == *link.peer())
            {
                unlinked.push(name.clone());
            }
        }
        for name in unlinked {
            self.source_unlinked(&mut state, &name, link.peer());
        }
        for (name, orphaned) in lost {
            let mut event = self.event(MigEventKind::LinkState, &name);
            event.node = Some(link.peer().to_string());
            event.outcome = Some("lapsed".to_owned());
            Self::record(&mut state, (self.clock_ms)(), event);
            if orphaned {
                self.release_satellite(&mut state, &name, "unlinked");
            }
        }
    }

    fn snapshot_dropped(&self, peer: &str, room_tag: u32) {
        self.metrics.snapshot_dropped();
        let mut state = self.lock();
        let room = state
            .rooms
            .iter()
            .find(|(_, room)| {
                room.links
                    .iter()
                    .any(|link| link.peer.as_ref() == peer && link.room_tag == room_tag)
                    || room
                        .preparing
                        .as_ref()
                        .is_some_and(|preparing| preparing.source == peer)
            })
            .map(|(name, room)| {
                let move_id = room.move_id.clone().or_else(|| {
                    room.preparing
                        .as_ref()
                        .map(|preparing| preparing.move_id.clone())
                });
                (name.clone(), move_id)
            });
        if let Some((name, move_id)) = room {
            let mut event = self.event(MigEventKind::LinkState, &name);
            event.move_id = move_id;
            event.node = Some(peer.to_owned());
            event.outcome = Some("snapshot_dropped".to_owned());
            Self::record(&mut state, (self.clock_ms)(), event);
        }
    }
}

impl EventGate for MigDesk {
    fn finishes_room(&self, room: &RoomId) -> bool {
        !self.take_role_release(room)
    }

    fn epochs(&self, room: &RoomId, identity: &str) -> ParticipantEventEpochs {
        if !self.api.migrate() {
            return ParticipantEventEpochs::default();
        }
        parse_identity(identity).map_or_else(ParticipantEventEpochs::default, |key| {
            self.room_epochs(room, &key.connection_id)
        })
    }
}

fn jitter_seed(move_id: &str, conn: &str) -> u64 {
    let digest = Sha256::digest(format!("{move_id}\0{conn}").as_bytes());
    u64::from_be_bytes(digest[..8].try_into().expect("a digest has eight bytes"))
}
