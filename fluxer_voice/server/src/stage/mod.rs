// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod relay_sink;
pub mod report;
pub mod reroot;
pub mod roster;
pub mod tree;
pub mod uplink;

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Arc, OnceLock, Weak};
use std::time::{Duration, Instant};

use bytes::Bytes;
use fluxer_voice_protocol::link::datagram::{LinkDatagramHeader, LinkDatagramKind};
use fluxer_voice_protocol::link::frame::{LinkFrameDecoder, LinkKeyframeHeader, link_frame};
use fluxer_voice_protocol::link::room::{Feedback, PeerLeftReason, RoomMessage};
use fluxer_voice_protocol::link::snapshot::ForwardSet;
use fluxer_voice_protocol::link::stage::{
    ALPN_STAGE_LINK, STAGE_SPEAKING_EDGES_MAX, SpeakerChange, SpeakerRefusal, SpeakerRequest,
    SpeakerRosterDelta, SpeakerYield, StageDetachReason, StageHello, StageMessage, StageSpeaker,
    StageSpeakingEdge,
};
use fluxer_voice_protocol::link::{LinkControl, LinkHeartbeat, LinkHeartbeatAck};
use fluxer_voice_protocol::migrate::control::{LinkGrant, MigRefusal};
use fluxer_voice_protocol::quic::framing::parse_keyframe_stream;
use fluxer_voice_protocol::stage::{
    StageAttach, StageDetach, StageNodeRole, StageParentFault, StageParentFaultKind, StageStatus,
    VOICE_STAGE_CAPABILITY,
};
use quinn::{RecvStream, SendStream};
use tokio::sync::mpsc;
use tokio_util::sync::CancellationToken;

use crate::channel::api::RoomId;
use crate::channel::stage::{StageCounts, StagePresence};
use crate::migrate::link::{
    Keepalive, KeepaliveAction, LINK_HEARTBEAT, LinkAuthority, LinkConnection, LinkDesk, LinkUni,
    dial_resolved, read_uni, resolve_grant_addresses,
};
use crate::migrate::link_media::{ChannelGraphs, LinkMedia, MediaPeer, SpeakingHost};
use crate::migrate::speakers::{HomeSpeakers, SatelliteSpeakers, SpeakingEdge};
use crate::sfu::egress_budget::EGRESS_BPS_MAX_DEFAULT;
use crate::sfu::forward::SharedChannelGraph;
use crate::sfu::qos::QosClass;
use crate::sfu::session::SessionKey;

use relay_sink::{RelaySink, RelayTarget, RembSender, Routed};
use report::Reports;
use reroot::{DEPOSED_CLOSE_CODE, LateHandover, Takeover};
use roster::{Applied, RosterEffect, Sequenced, SpeakerRoster};
use tree::{Epochs, RootChange, RootObservation, StageTree, TreeLink, TreeRefusal};

pub const STAGE_TICK: Duration = Duration::from_millis(100);
pub const STAGE_DIAL_WINDOW: Duration = Duration::from_secs(5);
pub const STAGE_DIAL_RETRY: Duration = Duration::from_millis(100);
pub const STAGE_STREAM_QUEUE: usize = 1_024;
pub const STAGE_PENDING_STREAM_TTL: Duration = Duration::from_secs(5);
pub const STAGE_PENDING_STREAMS_MAX: usize = 256;
pub const STAGE_EVENTS_MAX: usize = 256;
pub const STAGE_QUEUED_REQUESTS_MAX: usize = 1_024;
pub const STAGE_SSRC_CLASH_RESYNC: Duration = Duration::from_millis(500);
pub const STAGE_SSRC_YIELD_RETRY: Duration = Duration::from_secs(5);
const STAGE_READ_CHUNK_BYTES: usize = 64 * 1024;

pub trait StageHost: Send + Sync {
    fn channel_graph(&self, channel_id: u64) -> Option<SharedChannelGraph>;
    fn census(&self, room: &str) -> StageCounts;
    fn roster(&self, room: &str, effects: Vec<RosterEffect>);
    fn tree(&self, room: &str);
    fn installed(&self, room: &str, conns: Vec<String>);
    fn close_room(&self, room: &str, code: u16);
    fn refused(&self, room: &str, conn: &str);
    fn yield_ssrcs(&self, room: &str, channel_id: u64, ssrcs: Vec<u32>);
    fn renumber(&self, room: &str, conn: &str, ssrc: u32);
    fn speaking(&self, room: &str);
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum StageEventKind {
    ParentLapsed,
    ParentUnreachable,
    SsrcYield,
    ParentDetached,
    ChildLeft,
    Deposed,
    HandedOver,
    TookOver,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct StageEvent {
    pub room: String,
    pub kind: StageEventKind,
    pub peer: Option<String>,
    pub tree_epoch: u64,
    pub root_epoch: u64,
}

struct StageReader {
    recv: RecvStream,
    decoder: LinkFrameDecoder,
}

impl StageReader {
    fn new(recv: RecvStream) -> Self {
        Self {
            recv,
            decoder: LinkFrameDecoder::new(),
        }
    }

    async fn next<T: serde::de::DeserializeOwned>(&mut self) -> Option<T> {
        loop {
            match self.decoder.next_frame() {
                Ok(Some(frame)) => return Some(frame),
                Ok(None) => {}
                Err(_) => return None,
            }
            let chunk = self
                .recv
                .read_chunk(STAGE_READ_CHUNK_BYTES, true)
                .await
                .ok()??;
            self.decoder.extend_from_slice(&chunk.bytes).ok()?;
        }
    }
}

struct PendingStream {
    peer: Arc<str>,
    room: String,
    tag: u32,
    link: Weak<LinkConnection>,
    send: SendStream,
    reader: StageReader,
    hello: StageHello,
    at: Instant,
}

struct LinkSlot {
    link: Arc<LinkConnection>,
    stop: CancellationToken,
    paths: Paths,
}

struct RoomPath {
    room: String,
    relay: Arc<parking_lot::Mutex<RelaySink>>,
}

type Paths = Arc<parking_lot::Mutex<HashMap<u32, Arc<RoomPath>>>>;

struct StreamSlot {
    tag: u32,
    link: Weak<LinkConnection>,
    writer: mpsc::Sender<StageMessage>,
    outbound: crate::migrate::link::RoomOutbound,
    stop: CancellationToken,
    ready: bool,
}

impl Drop for StreamSlot {
    fn drop(&mut self) {
        self.stop.cancel();
    }
}

struct StageRoom {
    channel_id: u64,
    tree: StageTree,
    roster: SpeakerRoster,
    home: HomeSpeakers,
    satellite: SatelliteSpeakers,
    streams: BTreeMap<Arc<str>, StreamSlot>,
    retiring: BTreeSet<Arc<str>>,
    path: Arc<RoomPath>,
    reports: Reports,
    flags: BTreeMap<u32, StageSpeakingEdge>,
    routes: BTreeMap<String, Arc<str>>,
    takeover: Option<Takeover>,
    late: Option<LateHandover>,
    handover: Option<(Arc<str>, Vec<StageMessage>)>,
    queued: VecDeque<SpeakerRequest>,
    dirty: bool,
    egress: BTreeMap<Arc<str>, u64>,
    egress_bps: u64,
    egress_at: Instant,
    total: Option<fluxer_voice_protocol::link::stage::AudienceCount>,
    unreachable: Option<(Arc<str>, Instant)>,
    refused: Vec<String>,
    renumbers: Vec<(String, u32)>,
    clashes: BTreeMap<u32, Instant>,
    clash_synced: Instant,
}

impl StageRoom {
    fn forward_set(&self) -> ForwardSet {
        if self.roster.authority() {
            self.home.current().cloned().unwrap_or_default()
        } else {
            self.satellite.current().clone()
        }
    }

    fn forwarded(&self) -> Option<HashSet<String>> {
        if self.roster.authority() {
            return self
                .home
                .current()
                .and_then(|set| uplink::forwarded(set, Vec::new()));
        }
        uplink::forwarded(
            self.satellite.current(),
            self.satellite.provisional().cloned().collect::<Vec<_>>(),
        )
    }

    fn direction(&self, local: &str, node: &str) -> Option<Arc<str>> {
        if node == local {
            return None;
        }
        if let Some(route) = self.routes.get(node)
            && self.tree.is_neighbour(route)
            && self.streams.contains_key(route)
        {
            return Some(Arc::clone(route));
        }
        self.tree.parent().cloned()
    }

    fn hello(&self, room: &str) -> Option<StageHello> {
        hello_of(&self.tree, room)
    }

    fn sequence(&mut self, room: &str, origin: &str, change: SpeakerChange) -> Vec<RosterEffect> {
        let conn = change.conn().to_owned();
        if matches!(change, SpeakerChange::Remove { .. })
            && let Some(late) = self.late.as_mut()
            && !late.depart(&conn)
        {
            self.late = None;
        }
        match self.roster.sequence_from(origin, change) {
            Sequenced::Applied(delta, effects) => {
                self.to_children(None, &StageMessage::Roster(delta));
                self.dirty = true;
                effects
            }
            Sequenced::Unchanged => Vec::new(),
            Sequenced::Clash { ssrc, holder } => {
                tracing::warn!(
                    event = "voice_stage_speaker_ssrc_clash",
                    room,
                    origin,
                    conn = conn.as_str(),
                    holder = holder.as_str(),
                    ssrc,
                    "the stage root refused a speaker whose SSRC another speaker uses"
                );
                let refusal = SpeakerRefusal {
                    root_epoch: self.tree.epochs().root,
                    origin: origin.to_owned(),
                    conn,
                    ssrc,
                };
                self.refuse(None, refusal);
                Vec::new()
            }
        }
    }

    fn drop_speakers_of(&mut self, room: &str, node: &str) -> Vec<RosterEffect> {
        if !self.roster.authority() || self.tree.is_neighbour(node) {
            return Vec::new();
        }
        let gone: Vec<String> = self
            .roster
            .remote()
            .filter(|speaker| speaker.node == node)
            .map(|speaker| speaker.conn.clone())
            .collect();
        let mut effects = Vec::new();
        for conn in gone {
            let change = SpeakerChange::Remove {
                conn,
                reason: PeerLeftReason::MediaLost,
            };
            effects.extend(self.sequence(room, node, change));
        }
        effects
    }

    fn merge_late(&mut self, room: &str, snapshot: &SpeakerRosterDelta) -> Vec<RosterEffect> {
        let Some(late) = self.late.as_ref() else {
            return Vec::new();
        };
        let missing: Vec<StageSpeaker> = late
            .missing(self.tree.local(), &self.roster, snapshot)
            .into_iter()
            .cloned()
            .collect();
        let mut effects = Vec::new();
        for speaker in missing {
            let origin = speaker.node.clone();
            effects.extend(self.sequence(room, &origin, SpeakerChange::Add(Box::new(speaker))));
        }
        effects
    }

    fn refuse(&mut self, from: Option<&str>, refusal: SpeakerRefusal) {
        if refusal.origin.as_str() == self.tree.local().as_ref() {
            self.refused.push(refusal.conn);
            return;
        }
        let origin = refusal.origin.clone();
        self.toward(&origin, from, &StageMessage::SpeakerRefused(refusal));
    }

    fn speaker_yield(&mut self, from: Option<&str>, request: SpeakerYield) {
        let from_parent = from.is_some_and(|from| self.tree.is_parent(from));
        if !from_parent {
            if !self.roster.authority() {
                if let Some(parent) = self.parent_ready().cloned() {
                    self.send(&parent, StageMessage::SpeakerYield(request));
                }
                return;
            }
            let holds = self.roster.speaker(&request.conn).is_some_and(|speaker| {
                speaker.node == request.origin
                    && speaker.assignment.ssrcs().any(|ssrc| ssrc == request.ssrc)
            });
            if !holds {
                return;
            }
        }
        if request.origin.as_str() == self.tree.local().as_ref() {
            self.renumbers.push((request.conn, request.ssrc));
            return;
        }
        let origin = request.origin.clone();
        self.toward(&origin, from, &StageMessage::SpeakerYield(request));
    }

    fn toward(&self, origin: &str, from: Option<&str>, message: &StageMessage) {
        let route = self.routes.get(origin).filter(|route| {
            self.tree.is_child(route)
                && self.streams.contains_key(*route)
                && Some(route.as_ref()) != from
        });
        match route {
            Some(route) => self.send(route, message.clone()),
            None => self.to_children(from, message),
        }
    }

    fn parent_fault(&self, now: Instant) -> Option<StageParentFault> {
        let parent = self.tree.parent()?;
        let lapsed = self.tree.lapsed()?;
        let (kind, peer, since) = match &self.unreachable {
            Some((peer, at)) if *at >= lapsed && !self.tree.is_child(peer) => {
                (StageParentFaultKind::Unreachable, peer, *at)
            }
            _ => (StageParentFaultKind::Lapsed, parent, lapsed),
        };
        Some(StageParentFault {
            kind,
            peer: peer.to_string(),
            for_ms: u64::try_from(now.saturating_duration_since(since).as_millis())
                .unwrap_or(u64::MAX),
        })
    }

    fn send(&self, peer: &str, message: StageMessage) {
        if let Some(slot) = self.streams.get(peer)
            && slot.writer.try_send(message).is_err()
        {
            tracing::warn!(
                event = "voice_stage_message_dropped",
                peer,
                "a stage message found the link stream queue full"
            );
        }
    }

    fn to_children(&self, except: Option<&str>, message: &StageMessage) {
        for child in self.tree.children() {
            if Some(child.as_ref()) != except {
                self.send(child, message.clone());
            }
        }
    }

    fn announce(&self, room: &str, peer: &str) {
        if let Some(hello) = self.hello(room) {
            self.send(peer, StageMessage::Hello(hello));
        }
        if let Some(snapshot) = self.roster.snapshot_delta() {
            self.send(peer, StageMessage::Roster(snapshot));
        }
        self.send(
            peer,
            StageMessage::ForwardSet {
                root_epoch: self.tree.epochs().root,
                set: self.forward_set(),
            },
        );
        let flags: Vec<StageSpeakingEdge> = self.flags.values().cloned().collect();
        for chunk in flags.chunks(STAGE_SPEAKING_EDGES_MAX) {
            self.send(peer, StageMessage::SpeakingFlags(chunk.to_vec()));
        }
    }

    fn announce_children(&self, room: &str) {
        for child in self.tree.children() {
            self.announce(room, child);
        }
    }

    fn speaks_as(&self, edge: &StageSpeakingEdge) -> bool {
        speaks_as(&self.roster, edge)
    }

    fn newer_flags(&self, edge: &StageSpeakingEdge) -> bool {
        self.flags.get(&edge.ssrc).is_none_or(|held| {
            held.origin != edge.origin || held.conn != edge.conn || held.at_ms <= edge.at_ms
        })
    }

    fn admit_flags(&mut self, flags: Vec<StageSpeakingEdge>) -> Vec<StageSpeakingEdge> {
        let mut admitted = Vec::with_capacity(flags.len());
        for edge in flags {
            if self.speaks_as(&edge) && self.newer_flags(&edge) {
                self.flags.insert(edge.ssrc, edge.clone());
                admitted.push(edge);
            }
        }
        self.prune_flags();
        admitted
    }

    fn prune_flags(&mut self) {
        let stale: Vec<u32> = self
            .flags
            .values()
            .filter(|edge| !self.speaks_as(edge))
            .map(|edge| edge.ssrc)
            .collect();
        for ssrc in stale {
            self.flags.remove(&ssrc);
        }
    }

    fn report_flags(&mut self) {
        let parent = if self.roster.authority() {
            None
        } else {
            let Some(parent) = self.parent_ready().cloned() else {
                return;
            };
            Some(parent)
        };
        let roster = &self.roster;
        let flags = self.reports.take_flags(|edge| speaks_as(roster, edge));
        if flags.is_empty() {
            return;
        }
        if let Some(parent) = parent {
            self.send(&parent, StageMessage::SpeakingFlags(flags));
            return;
        }
        let admitted = self.admit_flags(flags);
        if !admitted.is_empty() {
            self.to_children(None, &StageMessage::SpeakingFlags(admitted));
        }
    }

    fn parent_ready(&self) -> Option<&Arc<str>> {
        let parent = self.tree.parent()?;
        self.streams
            .get(parent)
            .is_some_and(|slot| slot.ready)
            .then_some(parent)
    }

    fn flush_requests(&mut self) {
        let Some(parent) = self.parent_ready().cloned() else {
            return;
        };
        while let Some(request) = self.queued.pop_front() {
            self.send(&parent, StageMessage::SpeakerRequest(request));
        }
    }
}

fn speaks_as(roster: &SpeakerRoster, edge: &StageSpeakingEdge) -> bool {
    roster.speaker(&edge.conn).is_some_and(|speaker| {
        speaker.node == edge.origin
            && edge.ssrc != 0
            && (speaker.assignment.audio_ssrc == edge.ssrc
                || speaker.assignment.screen_audio_ssrc == edge.ssrc)
    })
}

fn queue_request(queued: &mut VecDeque<SpeakerRequest>, request: SpeakerRequest) {
    if queued.len() >= STAGE_QUEUED_REQUESTS_MAX {
        let removal = |old: &SpeakerRequest| matches!(old.change, SpeakerChange::Remove { .. });
        let superseded = queued.iter().position(|old| {
            old.origin == request.origin
                && old.change.conn() == request.change.conn()
                && (!removal(old) || removal(&request))
        });
        if let Some(index) = superseded.or_else(|| queued.iter().position(|old| !removal(old))) {
            queued.remove(index);
        }
    }
    queued.push_back(request);
}

fn hello_of(tree: &StageTree, room: &str) -> Option<StageHello> {
    let epochs = tree.epochs();
    let hello = StageHello {
        room: room.to_owned(),
        tree_epoch: epochs.tree,
        root_epoch: epochs.root,
        role: tree.role(),
        parent: tree.parent().map(ToString::to_string),
    };
    hello.validate().is_ok().then_some(hello)
}

struct OpenedStream {
    peer: Arc<str>,
    hello: StageHello,
    tag: u32,
    link: Arc<LinkConnection>,
    send: SendStream,
    recv: RecvStream,
}

impl OpenedStream {
    fn abandon(mut self) {
        let _ = self.send.reset(quinn::VarInt::from_u32(0));
        let _ = self.recv.stop(quinn::VarInt::from_u32(0));
    }
}

#[derive(Default)]
struct DeskState {
    rooms: BTreeMap<String, StageRoom>,
    links: BTreeMap<Arc<str>, LinkSlot>,
    pending: Vec<PendingStream>,
    events: VecDeque<StageEvent>,
}

#[derive(Clone)]
struct StageNet {
    endpoint: quinn::Endpoint,
    desk: Arc<LinkDesk>,
}

pub struct StageDesk {
    local: Arc<str>,
    host: Weak<dyn StageHost>,
    net: OnceLock<StageNet>,
    state: parking_lot::Mutex<DeskState>,
    next_tag: AtomicU32,
    me: OnceLock<Weak<Self>>,
    stop: CancellationToken,
    dialling: tokio::sync::Mutex<()>,
}

impl std::fmt::Debug for StageDesk {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("StageDesk")
            .field("local", &self.local)
            .finish_non_exhaustive()
    }
}

impl Drop for StageDesk {
    fn drop(&mut self) {
        self.stop.cancel();
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Observed {
    Proceed,
    Drop,
}

struct Registration<'a> {
    name: &'a str,
    peer: &'a Arc<str>,
    tag: u32,
    link: &'a Arc<LinkConnection>,
    paths: Option<Paths>,
    ready: bool,
}

impl StageDesk {
    pub fn new(local: &str, host: Weak<dyn StageHost>) -> Arc<Self> {
        let desk = Arc::new(Self {
            local: Arc::from(local),
            host,
            net: OnceLock::new(),
            state: parking_lot::Mutex::new(DeskState::default()),
            next_tag: AtomicU32::new(1),
            me: OnceLock::new(),
            stop: CancellationToken::new(),
            dialling: tokio::sync::Mutex::new(()),
        });
        let _ = desk.me.set(Arc::downgrade(&desk));
        desk
    }

    pub fn local(&self) -> &Arc<str> {
        &self.local
    }

    pub fn serving(&self) -> bool {
        self.net().is_some()
    }

    fn net(&self) -> Option<&StageNet> {
        self.net.get().filter(|_| !self.stop.is_cancelled())
    }

    pub fn capabilities(&self) -> Vec<String> {
        if self.serving() {
            vec![VOICE_STAGE_CAPABILITY.to_owned()]
        } else {
            Vec::new()
        }
    }

    fn host(&self) -> Option<Arc<dyn StageHost>> {
        self.host.upgrade()
    }

    fn media(&self) -> Option<Arc<LinkMedia>> {
        self.net.get().map(|net| Arc::clone(net.desk.media()))
    }

    pub fn serve(
        self: &Arc<Self>,
        endpoint: quinn::Endpoint,
        desk: Arc<LinkDesk>,
        mut established: mpsc::Receiver<LinkConnection>,
    ) {
        let graphs: Weak<dyn ChannelGraphs> = Arc::downgrade(self) as _;
        desk.media().attach_graphs(graphs);
        let speaking: Weak<dyn SpeakingHost> = Arc::downgrade(self) as _;
        desk.media().attach_speaking(speaking);
        assert!(
            self.net.set(StageNet { endpoint, desk }).is_ok(),
            "the stage net is attached once"
        );
        let stop = self.stop.clone();
        let this = Arc::downgrade(self);
        tokio::spawn(async move {
            loop {
                let link = tokio::select! {
                    () = stop.cancelled() => return,
                    link = established.recv() => match link {
                        Some(link) => link,
                        None => return,
                    },
                };
                let Some(desk) = this.upgrade() else { return };
                desk.install(link);
            }
        });
        let stop = self.stop.clone();
        let this = Arc::downgrade(self);
        tokio::spawn(async move {
            let mut interval = tokio::time::interval(STAGE_TICK);
            interval.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
            loop {
                tokio::select! {
                    () = stop.cancelled() => return,
                    _ = interval.tick() => {}
                }
                let Some(desk) = this.upgrade() else { return };
                desk.tick(Instant::now());
            }
        });
    }

    pub fn stop(&self) {
        self.stop.cancel();
        let slots: Vec<LinkSlot> = {
            let mut state = self.state.lock();
            state.rooms.clear();
            std::mem::take(&mut state.links).into_values().collect()
        };
        for slot in slots {
            slot.stop.cancel();
            slot.link.close();
        }
    }

    pub fn rooms(&self) -> usize {
        self.state.lock().rooms.len()
    }

    pub fn links(&self) -> usize {
        self.state.lock().links.len()
    }

    pub fn events(&self) -> Vec<StageEvent> {
        self.state.lock().events.iter().cloned().collect()
    }

    pub fn total(&self, room: &str) -> Option<fluxer_voice_protocol::link::stage::AudienceCount> {
        self.state
            .lock()
            .rooms
            .get(room)
            .and_then(|room| room.total)
    }

    pub fn forwarded(&self, room: &str) -> Option<HashSet<String>> {
        self.state.lock().rooms.get(room)?.forwarded()
    }

    pub fn speakers(&self, room: &str) -> Vec<String> {
        self.state
            .lock()
            .rooms
            .get(room)
            .map_or_else(Vec::new, |room| {
                room.roster
                    .speakers()
                    .map(|speaker| speaker.conn.clone())
                    .collect()
            })
    }

    pub fn authority(&self, room: &str) -> bool {
        self.state
            .lock()
            .rooms
            .get(room)
            .is_some_and(|room| room.roster.authority())
    }

    fn record(state: &mut DeskState, room: &str, kind: StageEventKind, peer: Option<&str>) {
        let Some(epochs) = state.rooms.get(room).map(|room| room.tree.epochs()) else {
            return;
        };
        tracing::info!(
            event = "voice_stage_node_event",
            room,
            kind = ?kind,
            peer,
            tree_epoch = epochs.tree,
            root_epoch = epochs.root,
            "a stage tree node changed state"
        );
        if state.events.len() >= STAGE_EVENTS_MAX {
            state.events.pop_front();
        }
        state.events.push_back(StageEvent {
            room: room.to_owned(),
            kind,
            peer: peer.map(str::to_owned),
            tree_epoch: epochs.tree,
            root_epoch: epochs.root,
        });
    }

    fn status_of(&self, name: &str, room: &StageRoom) -> StageStatus {
        let epochs = room.tree.epochs();
        let census = self
            .host()
            .map(|host| host.census(name))
            .unwrap_or_default();
        StageStatus {
            room: name.to_owned(),
            tree_epoch: epochs.tree,
            root_epoch: epochs.root,
            role: room.tree.role(),
            parent: room.tree.parent().map(ToString::to_string),
            children: room.tree.children().map(ToString::to_string).collect(),
            listeners: census.audience as u64,
            speakers: u32::try_from(room.roster.len()).unwrap_or(u32::MAX),
            local_speakers: u32::try_from(census.speakers).unwrap_or(u32::MAX),
            egress_bps: room.egress_bps,
            parent_fault: room.parent_fault(Instant::now()),
        }
    }

    pub fn status(&self, room: &str) -> Result<StageStatus, MigRefusal> {
        let state = self.state.lock();
        let entry = state.rooms.get(room).ok_or(MigRefusal::UnknownRoom)?;
        Ok(self.status_of(room, entry))
    }

    fn refusal(refusal: TreeRefusal) -> MigRefusal {
        match refusal {
            TreeRefusal::StaleTree { tree_epoch } => MigRefusal::StaleEpoch {
                topology_epoch: tree_epoch,
            },
            TreeRefusal::StaleRoot { root_epoch } => MigRefusal::StaleFence { fence: root_epoch },
            TreeRefusal::TooManyChildren => MigRefusal::Capacity,
            TreeRefusal::SelfLink => MigRefusal::BadRequest,
        }
    }

    fn new_room(&self, name: &str, body: &StageAttach, channel_id: u64) -> StageRoom {
        let epochs = Epochs {
            tree: body.tree_epoch,
            root: body.root_epoch,
        };
        let root = matches!(body.role, StageNodeRole::Root);
        let roster = if root {
            SpeakerRoster::root(Arc::clone(&self.local), body.root_epoch)
        } else {
            SpeakerRoster::replica(Arc::clone(&self.local), body.root_epoch)
        };
        StageRoom {
            channel_id,
            tree: StageTree::new(Arc::clone(&self.local), body.role, epochs),
            roster,
            home: HomeSpeakers::new(),
            satellite: SatelliteSpeakers::new(body.root_epoch, ForwardSet::default()),
            streams: BTreeMap::new(),
            retiring: BTreeSet::new(),
            path: Arc::new(RoomPath {
                room: name.to_owned(),
                relay: Arc::new(parking_lot::Mutex::new(RelaySink::new())),
            }),
            reports: Reports::new(),
            flags: BTreeMap::new(),
            routes: BTreeMap::new(),
            takeover: None,
            late: (root && body.root_epoch > 1).then(|| LateHandover::new(Instant::now())),
            handover: None,
            queued: VecDeque::new(),
            dirty: true,
            egress: BTreeMap::new(),
            egress_bps: 0,
            egress_at: Instant::now(),
            total: None,
            unreachable: None,
            refused: Vec::new(),
            renumbers: Vec::new(),
            clashes: BTreeMap::new(),
            clash_synced: Instant::now(),
        }
    }

    pub async fn attach(self: &Arc<Self>, body: StageAttach) -> Result<StageStatus, MigRefusal> {
        let net = self.net().cloned().ok_or(MigRefusal::LinkIncompatible)?;
        let name = body.room.clone();
        let channel_id = RoomId(name.clone())
            .channel_id()
            .ok_or(MigRefusal::BadRequest)?;
        let link = match (&body.parent, &body.child) {
            (Some(grant), _) => TreeLink::Parent(Arc::from(grant.peer.server_id.as_str())),
            (None, Some(grant)) => TreeLink::Child(Arc::from(grant.peer.server_id.as_str())),
            (None, None) => TreeLink::None,
        };
        let parent_stream = self.prospect(&name, &body, channel_id, &link)?;
        if let Some(child) = &body.child {
            let addresses = resolve_grant_addresses(&child.peer.address)
                .await
                .map_err(|_| MigRefusal::LinkIncompatible)?;
            let authority = LinkAuthority::from_grant(child, addresses, Instant::now())
                .map_err(|_| MigRefusal::LinkIncompatible)?;
            net.desk.announce(authority);
        }
        let mut opened = None;
        if let (Some(grant), Some((parent, hello))) = (&body.parent, parent_stream) {
            match self.dial_parent(&net, grant, &name, hello).await {
                Ok(stream) => opened = Some(stream),
                Err(refusal) => {
                    self.parent_unreachable(&name, &parent);
                    return Err(refusal);
                }
            }
        }
        let applied = self.apply_attach(&name, &body, channel_id, &link, &mut opened);
        if let Some(stream) = opened {
            stream.abandon();
        }
        self.emit(&name, applied?);
        self.sync_room(&name);
        if let Some(host) = self.host() {
            host.tree(&name);
        }
        self.status(&name)
    }

    fn prospect(
        &self,
        name: &str,
        body: &StageAttach,
        channel_id: u64,
        link: &TreeLink,
    ) -> Result<Option<(Arc<str>, StageHello)>, MigRefusal> {
        let epochs = Epochs {
            tree: body.tree_epoch,
            root: body.root_epoch,
        };
        let state = self.state.lock();
        let existing = state.rooms.get(name);
        if existing.is_some_and(|room| room.channel_id != channel_id) {
            return Err(MigRefusal::BadRequest);
        }
        let mut tree = existing.map_or_else(
            || StageTree::new(Arc::clone(&self.local), body.role, epochs),
            |room| room.tree.clone(),
        );
        tree.attach(epochs, body.role, link.clone())
            .map_err(Self::refusal)?;
        let Some(parent) = tree.parent().filter(|_| body.parent.is_some()) else {
            return Ok(None);
        };
        if existing.is_some_and(|room| room.streams.contains_key(parent)) {
            return Ok(None);
        }
        let hello = hello_of(&tree, name).ok_or(MigRefusal::BadRequest)?;
        Ok(Some((Arc::clone(parent), hello)))
    }

    async fn dial_parent(
        self: &Arc<Self>,
        net: &StageNet,
        grant: &LinkGrant,
        name: &str,
        hello: StageHello,
    ) -> Result<OpenedStream, MigRefusal> {
        let link = self.ensure_link(net, grant).await?;
        self.open_stream(name, hello, link).await
    }

    fn parent_unreachable(&self, name: &str, parent: &Arc<str>) {
        let mut state = self.state.lock();
        let Some(entry) = state.rooms.get_mut(name) else {
            return;
        };
        entry.unreachable = Some((Arc::clone(parent), Instant::now()));
        tracing::warn!(
            event = "voice_stage_parent_unreachable",
            room = name,
            peer = parent.as_ref(),
            kept = entry.tree.parent().map(AsRef::as_ref),
            lapsed = entry.tree.lapsed().is_some(),
            "a stage node could not reach its new parent and kept its tree"
        );
        Self::record(
            &mut state,
            name,
            StageEventKind::ParentUnreachable,
            Some(parent),
        );
    }

    fn apply_attach(
        &self,
        name: &str,
        body: &StageAttach,
        channel_id: u64,
        link: &TreeLink,
        opened: &mut Option<OpenedStream>,
    ) -> Result<Vec<RosterEffect>, MigRefusal> {
        let mut effects = Vec::new();
        let mut state = self.state.lock();
        if self.stop.is_cancelled() {
            return Err(MigRefusal::LinkIncompatible);
        }
        let fresh = !state.rooms.contains_key(name);
        if fresh {
            let room = self.new_room(name, body, channel_id);
            state.rooms.insert(name.to_owned(), room);
        }
        let entry = state.rooms.get_mut(name).expect("inserted above");
        if entry.channel_id != channel_id {
            return Err(MigRefusal::BadRequest);
        }
        let epochs = Epochs {
            tree: body.tree_epoch,
            root: body.root_epoch,
        };
        let pinned: Vec<(String, Arc<str>)> = entry
            .roster
            .remote()
            .filter_map(|speaker| {
                entry
                    .direction(&self.local, &speaker.node)
                    .map(|direction| (speaker.node.clone(), direction))
            })
            .collect();
        let attached = match entry.tree.attach(epochs, body.role, link.clone()) {
            Ok(attached) => attached,
            Err(refusal) => {
                if fresh {
                    state.rooms.remove(name);
                }
                return Err(Self::refusal(refusal));
            }
        };
        entry.routes.extend(pinned);
        entry.dirty = true;
        if matches!(link, TreeLink::Parent(_)) || !entry.tree.role().has_parent() {
            entry.unreachable = None;
        }
        let now = Instant::now();
        match attached.root {
            RootChange::HandOver => {
                let new_root = entry
                    .tree
                    .parent()
                    .cloned()
                    .expect("a transferred root has a parent");
                let forward = entry.forward_set();
                let messages = reroot::handover(&new_root, epochs.root, &entry.roster, &forward);
                entry.roster.hand_over(epochs.root);
                entry.late = None;
                entry.satellite = SatelliteSpeakers::new(epochs.root, forward);
                entry.handover = Some((new_root, messages));
                Self::record(&mut state, name, StageEventKind::HandedOver, None);
            }
            RootChange::TakeOver => {
                let from = attached.replaced_parent.clone().or_else(|| match link {
                    TreeLink::Child(peer) => Some(Arc::clone(peer)),
                    _ => None,
                });
                let handing = matches!(link, TreeLink::Child(peer) if from.as_ref() == Some(peer));
                let live = handing
                    && from
                        .as_ref()
                        .is_some_and(|from| entry.streams.get(from).is_some_and(|slot| slot.ready));
                if live {
                    entry.takeover = Some(Takeover::Awaiting {
                        from,
                        root_epoch: epochs.root,
                        since: now,
                    });
                } else {
                    let late = LateHandover::replacing(now, from);
                    effects = Self::take_authority(&mut state, name, epochs.root, Some(late), now);
                }
            }
            RootChange::Advanced => {
                entry.roster.adopt_root_epoch(epochs.root);
            }
            RootChange::Kept => {}
        }
        if let Some(stream) = opened.take() {
            let paths = state
                .links
                .get(&stream.peer)
                .map(|slot| Arc::clone(&slot.paths));
            let entry = state.rooms.get_mut(name).expect("present above");
            if entry.tree.is_parent(&stream.peer) && !entry.streams.contains_key(&stream.peer) {
                let OpenedStream {
                    peer,
                    hello,
                    tag,
                    link,
                    send,
                    recv,
                } = stream;
                self.register(
                    entry,
                    Registration {
                        name,
                        peer: &peer,
                        tag,
                        link: &link,
                        paths,
                        ready: false,
                    },
                    send,
                    StageReader::new(recv),
                );
                if let Some(current) = entry.hello(name)
                    && current != hello
                {
                    entry.send(&peer, StageMessage::Hello(current));
                }
            } else {
                *opened = Some(stream);
            }
        }
        let entry = state.rooms.get_mut(name).expect("present above");
        if let Some(old) = attached.replaced_parent.clone()
            && entry.streams.contains_key(&old)
            && !entry.tree.is_neighbour(&old)
        {
            Self::retire(entry, &old);
        }
        self.rejoin_retiring(entry);
        if let Some(handover) = entry.handover.take() {
            if entry
                .streams
                .get(&handover.0)
                .is_some_and(|slot| slot.ready)
            {
                for message in handover.1 {
                    entry.send(&handover.0, message);
                }
            } else {
                entry.handover = Some(handover);
            }
        }
        if let TreeLink::Child(child) = link {
            self.adopt_pending(&mut state, name, child);
        }
        Ok(effects)
    }

    fn retire(entry: &mut StageRoom, old: &Arc<str>) {
        let version = entry.path.relay.lock().retire(old);
        if let Some(version) = version {
            entry.send(
                old,
                StageMessage::Wants {
                    version,
                    wants: Vec::new(),
                },
            );
        }
        entry.retiring.insert(Arc::clone(old));
    }

    fn rejoin_retiring(&self, entry: &mut StageRoom) {
        let rejoined: Vec<Arc<str>> = entry
            .retiring
            .iter()
            .filter(|peer| entry.tree.is_neighbour(peer))
            .cloned()
            .collect();
        for peer in rejoined {
            entry.retiring.remove(&peer);
            let Some(slot) = entry.streams.get(&peer) else {
                continue;
            };
            let budget = self.egress_budget(entry.channel_id);
            entry.path.relay.lock().link(
                &peer,
                slot.tag,
                slot.link.clone(),
                budget,
                Instant::now(),
            );
            entry.dirty = true;
        }
    }

    fn finish_retiring(entry: &mut StageRoom) {
        let tree_epoch = entry.tree.epochs().tree;
        for old in std::mem::take(&mut entry.retiring) {
            if entry.tree.is_neighbour(&old) {
                continue;
            }
            entry.send(
                &old,
                StageMessage::Detach {
                    tree_epoch,
                    reason: StageDetachReason::Reparented,
                },
            );
            entry.streams.remove(&old);
            entry.path.relay.lock().unlink(&old);
        }
    }

    pub fn detach(&self, body: &StageDetach) -> Result<StageStatus, MigRefusal> {
        let (status, removed) = {
            let mut state = self.state.lock();
            let entry = state.rooms.get(&body.room).ok_or(MigRefusal::UnknownRoom)?;
            let epochs = entry.tree.epochs();
            if body.tree_epoch < epochs.tree {
                return Err(MigRefusal::StaleEpoch {
                    topology_epoch: epochs.tree,
                });
            }
            let status = self.status_of(&body.room, entry);
            let entry = state.rooms.remove(&body.room).expect("present above");
            (status, entry)
        };
        for peer in removed.streams.keys() {
            removed.send(
                peer,
                StageMessage::Detach {
                    tree_epoch: body.tree_epoch,
                    reason: StageDetachReason::Closed,
                },
            );
        }
        self.forget_paths(&body.room);
        if let Some(media) = self.media() {
            media.close(&body.room);
        }
        drop(removed);
        if let Some(host) = self.host() {
            host.tree(&body.room);
        }
        Ok(status)
    }

    fn forget_paths(&self, room: &str) {
        let state = self.state.lock();
        for slot in state.links.values() {
            slot.paths.lock().retain(|_, path| path.room != room);
        }
    }

    fn take_authority(
        state: &mut DeskState,
        name: &str,
        root_epoch: u64,
        late: Option<LateHandover>,
        now: Instant,
    ) -> Vec<RosterEffect> {
        let Some(entry) = state.rooms.get_mut(name) else {
            return Vec::new();
        };
        entry.takeover = None;
        entry.late = late;
        entry.roster.take_authority(root_epoch);
        let set = entry.satellite.current().clone();
        entry.home = HomeSpeakers::seeded(&set, Vec::new(), now);
        entry.dirty = true;
        let queued: Vec<SpeakerRequest> = entry.queued.drain(..).collect();
        let mut effects = Vec::new();
        for request in queued {
            effects.extend(entry.sequence(name, &request.origin, request.change));
        }
        let peers: Vec<Arc<str>> = entry.streams.keys().cloned().collect();
        for peer in peers {
            if entry.tree.is_child(&peer) {
                entry.announce(name, &peer);
            } else if let Some(hello) = entry.hello(name) {
                entry.send(&peer, StageMessage::Hello(hello));
            }
        }
        Self::record(state, name, StageEventKind::TookOver, None);
        effects
    }

    fn adopt_pending(&self, state: &mut DeskState, name: &str, child: &Arc<str>) {
        let now = Instant::now();
        state
            .pending
            .retain(|pending| now.saturating_duration_since(pending.at) < STAGE_PENDING_STREAM_TTL);
        let Some(index) = state
            .pending
            .iter()
            .position(|pending| pending.room == name && pending.peer == *child)
        else {
            return;
        };
        let pending = state.pending.swap_remove(index);
        self.bind_stream(state, pending);
    }

    async fn ensure_link(
        self: &Arc<Self>,
        net: &StageNet,
        grant: &LinkGrant,
    ) -> Result<Arc<LinkConnection>, MigRefusal> {
        let peer = grant.peer.server_id.as_str();
        let _dialling = self.dialling.lock().await;
        if let Some(link) = self.live_link(peer) {
            return Ok(link);
        }
        let addresses = resolve_grant_addresses(&grant.peer.address)
            .await
            .map_err(|_| MigRefusal::LinkIncompatible)?;
        let authority = LinkAuthority::from_grant(grant, addresses, Instant::now())
            .map_err(|_| MigRefusal::LinkIncompatible)?;
        net.desk.announce(authority.clone());
        let deadline = Instant::now() + STAGE_DIAL_WINDOW;
        loop {
            match dial_resolved(
                &net.endpoint,
                net.desk.identity(),
                &authority,
                ALPN_STAGE_LINK,
            )
            .await
            {
                Ok(link) => return Ok(self.install(link)),
                Err(error) => {
                    if let Some(link) = self.live_link(peer) {
                        return Ok(link);
                    }
                    if Instant::now() >= deadline {
                        tracing::warn!(
                            event = "voice_stage_link_failed",
                            peer,
                            %error,
                            "a stage link to the parent could not be opened"
                        );
                        return Err(MigRefusal::LinkIncompatible);
                    }
                    tokio::time::sleep(STAGE_DIAL_RETRY).await;
                }
            }
        }
    }

    fn live_link(&self, peer: &str) -> Option<Arc<LinkConnection>> {
        let state = self.state.lock();
        let slot = state.links.get(peer)?;
        slot.link
            .connection()
            .close_reason()
            .is_none()
            .then(|| Arc::clone(&slot.link))
    }

    fn install(self: &Arc<Self>, link: LinkConnection) -> Arc<LinkConnection> {
        let peer = Arc::clone(link.peer());
        let mut state = self.state.lock();
        if let Some(current) = state.links.get(&peer)
            && current.link.connection().close_reason().is_none()
        {
            let kept = Arc::clone(&current.link);
            drop(state);
            link.close();
            return kept;
        }
        let link = Arc::new(link);
        let stop = self.stop.child_token();
        let paths = Arc::new(parking_lot::Mutex::new(HashMap::new()));
        if let Some(replaced) = state.links.insert(
            Arc::clone(&peer),
            LinkSlot {
                link: Arc::clone(&link),
                stop: stop.clone(),
                paths: Arc::clone(&paths),
            },
        ) {
            replaced.stop.cancel();
            replaced.link.close();
        }
        drop(state);
        tokio::spawn(Arc::clone(self).supervise(Arc::clone(&link), paths, stop));
        link
    }

    async fn supervise(
        self: Arc<Self>,
        link: Arc<LinkConnection>,
        paths: Paths,
        stop: CancellationToken,
    ) {
        let this = Arc::downgrade(&self);
        drop(self);
        let control = keepalive(Arc::clone(&link));
        let datagrams = datagram_loop(this.clone(), Arc::clone(&link), Arc::clone(&paths));
        let unis = uni_loop(this.clone(), Arc::clone(&link), Arc::clone(&paths));
        let streams = stream_loop(this.clone(), Arc::clone(&link));
        tokio::select! {
            () = stop.cancelled() => {}
            () = control => {}
            () = datagrams => {}
            () = unis => {}
            () = streams => {}
        }
        link.close();
        if let Some(desk) = this.upgrade() {
            desk.link_lost(&link);
        }
    }

    fn link_lost(&self, link: &Arc<LinkConnection>) {
        let peer = Arc::clone(link.peer());
        let mut state = self.state.lock();
        if state
            .links
            .get(&peer)
            .is_some_and(|slot| Arc::ptr_eq(&slot.link, link))
        {
            state.links.remove(&peer);
        }
        let names: Vec<String> = state
            .rooms
            .iter()
            .filter(|(_, room)| {
                room.streams.get(&peer).is_some_and(|slot| {
                    slot.link
                        .upgrade()
                        .is_none_or(|own| Arc::ptr_eq(&own, link))
                })
            })
            .map(|(name, _)| name.clone())
            .collect();
        for name in names {
            self.stream_lost(&mut state, &name, &peer);
        }
    }

    fn stream_lost(&self, state: &mut DeskState, name: &str, peer: &Arc<str>) {
        let Some(entry) = state.rooms.get_mut(name) else {
            return;
        };
        entry.streams.remove(peer);
        entry.retiring.remove(peer);
        entry.path.relay.lock().unlink(peer);
        entry.reports.forget(peer);
        entry.dirty = true;
        let now = Instant::now();
        if entry.tree.parent_lost(peer, now) {
            tracing::warn!(
                event = "voice_stage_parent_lapsed",
                room = name,
                peer = peer.as_ref(),
                "a stage node lost its parent link and keeps serving its own speakers"
            );
            Self::record(state, name, StageEventKind::ParentLapsed, Some(peer));
        } else if entry.tree.is_child(peer) {
            Self::record(state, name, StageEventKind::ChildLeft, Some(peer));
        }
    }

    fn stream_ended(&self, name: &str, peer: &Arc<str>, tag: u32) {
        let mut state = self.state.lock();
        let owned = state
            .rooms
            .get(name)
            .and_then(|room| room.streams.get(peer))
            .is_some_and(|slot| slot.tag == tag);
        if owned {
            self.stream_lost(&mut state, name, peer);
        }
    }

    async fn open_stream(
        &self,
        name: &str,
        hello: StageHello,
        link: Arc<LinkConnection>,
    ) -> Result<OpenedStream, MigRefusal> {
        let tag = self.next_tag();
        let (mut send, recv) = link
            .connection()
            .open_bi()
            .await
            .map_err(|_| MigRefusal::LinkIncompatible)?;
        let open = LinkControl::RoomOpen {
            room: name.to_owned(),
            room_tag: tag,
            topology_epoch: hello.tree_epoch,
            move_id: None,
            cross: false,
        };
        let mut frames = link_frame(&open).map_err(|_| MigRefusal::BadRequest)?;
        frames.extend(
            link_frame(&StageMessage::Hello(hello.clone())).map_err(|_| MigRefusal::BadRequest)?,
        );
        send.write_all(&frames)
            .await
            .map_err(|_| MigRefusal::LinkIncompatible)?;
        Ok(OpenedStream {
            peer: Arc::clone(link.peer()),
            hello,
            tag,
            link,
            send,
            recv,
        })
    }

    fn next_tag(&self) -> u32 {
        loop {
            let tag = self.next_tag.fetch_add(1, Ordering::Relaxed);
            if tag != 0 {
                return tag;
            }
        }
    }

    fn egress_budget(&self, channel_id: u64) -> u64 {
        self.host()
            .and_then(|host| host.channel_graph(channel_id))
            .map_or(EGRESS_BPS_MAX_DEFAULT, |graph| {
                graph.lock().egress_budget_bps()
            })
    }

    fn register(
        &self,
        entry: &mut StageRoom,
        registration: Registration<'_>,
        send: SendStream,
        reader: StageReader,
    ) {
        let Registration {
            name,
            peer,
            tag,
            link,
            paths,
            ready,
        } = registration;
        let stop = self.stop.child_token();
        let (writer, queued) = mpsc::channel(STAGE_STREAM_QUEUE);
        let (outbound, media_out) = crate::migrate::link::room_outbound();
        tokio::spawn(write_loop(send, queued));
        let this = self.me.get().cloned().unwrap_or_default();
        tokio::spawn(read_loop(
            this.clone(),
            name.to_owned(),
            Arc::clone(peer),
            tag,
            reader,
            stop.clone(),
        ));
        tokio::spawn(outbound_loop(
            this,
            name.to_owned(),
            Arc::clone(peer),
            media_out,
            stop.clone(),
        ));
        if let Some(replaced) = entry.streams.insert(
            Arc::clone(peer),
            StreamSlot {
                tag,
                link: Arc::downgrade(link),
                writer,
                outbound,
                stop,
                ready,
            },
        ) {
            drop(replaced);
        }
        entry.retiring.remove(peer);
        let budget = self.egress_budget(entry.channel_id);
        entry
            .path
            .relay
            .lock()
            .link(peer, tag, Arc::downgrade(link), budget, Instant::now());
        entry.dirty = true;
        if let Some(paths) = paths {
            paths.lock().insert(tag, Arc::clone(&entry.path));
        }
    }

    fn bind_stream(&self, state: &mut DeskState, pending: PendingStream) {
        let Some(link) = pending.link.upgrade() else {
            return;
        };
        let paths = state
            .links
            .get(&pending.peer)
            .map(|slot| Arc::clone(&slot.paths));
        let Some(entry) = state.rooms.get_mut(&pending.room) else {
            return;
        };
        self.register(
            entry,
            Registration {
                name: &pending.room,
                peer: &pending.peer,
                tag: pending.tag,
                link: &link,
                paths,
                ready: true,
            },
            pending.send,
            pending.reader,
        );
        let name = pending.room.clone();
        self.on_hello(state, &name, &pending.peer, &pending.hello);
    }

    fn accept_stream(&self, pending: PendingStream) {
        let name = pending.room.clone();
        let mut state = self.state.lock();
        let known = state
            .rooms
            .get(&pending.room)
            .is_some_and(|room| room.tree.is_neighbour(&pending.peer));
        if known {
            self.bind_stream(&mut state, pending);
            drop(state);
            self.sync_room(&name);
            return;
        }
        let now = Instant::now();
        state
            .pending
            .retain(|pending| now.saturating_duration_since(pending.at) < STAGE_PENDING_STREAM_TTL);
        if state.pending.len() >= STAGE_PENDING_STREAMS_MAX {
            return;
        }
        state.pending.push(pending);
    }

    fn sync_room(&self, name: &str) {
        let Some(media) = self.media() else {
            return;
        };
        let mut wanted: Vec<(SessionKey, Vec<u32>)> = Vec::new();
        let channel_id;
        let view = {
            let mut state = self.state.lock();
            let Some(entry) = state.rooms.get_mut(name) else {
                return;
            };
            entry.dirty = false;
            entry.prune_flags();
            let peers: Vec<MediaPeer> = entry
                .streams
                .iter()
                .filter(|(peer, _)| entry.tree.is_neighbour(peer))
                .map(|(peer, slot)| MediaPeer {
                    node: Arc::clone(peer),
                    room_tag: slot.tag,
                    link: slot.link.clone(),
                    outbound: slot.outbound.clone(),
                })
                .collect();
            let mut relay = entry.path.relay.lock();
            let remotes: Vec<_> = entry
                .roster
                .remote()
                .map(|speaker| {
                    let direction = entry.direction(&self.local, &speaker.node).or_else(|| {
                        relay
                            .upstream(speaker.assignment.audio_ssrc)
                            .filter(|upstream| entry.tree.is_neighbour(upstream))
                            .cloned()
                    });
                    (speaker, direction)
                })
                .collect();
            channel_id = entry.channel_id;
            for (speaker, dir) in &remotes {
                if dir.is_some() {
                    wanted.push((
                        SessionKey::new(speaker.user_id.as_str(), speaker.conn.as_str()),
                        speaker.assignment.ssrcs().collect(),
                    ));
                }
            }
            let forward = entry.forwarded();
            relay.set_speakers(remotes.iter().map(|(speaker, dir)| (*speaker, dir.clone())));
            relay.set_forward(forward.clone());
            drop(relay);
            uplink::media_view(
                name,
                entry.channel_id,
                &self.local,
                peers,
                remotes
                    .iter()
                    .filter_map(|(speaker, dir)| dir.clone().map(|dir| (*speaker, dir))),
                forward.as_ref(),
            )
        };
        let installed = media.sync(view);
        let host = self.host();
        if !installed.is_empty()
            && let Some(host) = &host
        {
            host.installed(name, installed);
        }
        let Some(host) = host else {
            return;
        };
        let clashes = host
            .channel_graph(channel_id)
            .map(|graph| ssrc_clashes(&graph.lock(), channel_id, &wanted))
            .unwrap_or_default();
        for (holder, ssrcs) in self.claim_yields(name, clashes, Instant::now()) {
            let ssrcs = self.yield_in_tree(name, holder, ssrcs);
            if !ssrcs.is_empty() {
                host.yield_ssrcs(name, holder, ssrcs);
            }
        }
    }

    fn yield_in_tree(&self, asking: &str, holder: u64, ssrcs: Vec<u32>) -> Vec<u32> {
        let mut state = self.state.lock();
        let Some((tree, entry)) = state
            .rooms
            .iter_mut()
            .find(|(tree, entry)| entry.channel_id == holder && tree.as_str() != asking)
        else {
            return ssrcs;
        };
        let mut rest = Vec::new();
        let mut asked = BTreeSet::new();
        for ssrc in ssrcs {
            let speaker = entry
                .roster
                .ssrc_holder(ssrc)
                .and_then(|conn| entry.roster.speaker(conn))
                .filter(|speaker| speaker.node.as_str() != self.local.as_ref());
            let Some(speaker) = speaker else {
                rest.push(ssrc);
                continue;
            };
            if !asked.insert(speaker.conn.clone()) {
                continue;
            }
            tracing::warn!(
                event = "voice_stage_ssrc_yield_tree",
                room = asking,
                tree = tree.as_str(),
                origin = speaker.node.as_str(),
                conn = speaker.conn.as_str(),
                ssrc,
                "a stage speaker found its SSRC in use by a speaker of another tree and requested a renumber"
            );
            let request = SpeakerYield {
                origin: speaker.node.clone(),
                conn: speaker.conn.clone(),
                ssrc,
            };
            entry.speaker_yield(None, request);
        }
        rest
    }

    fn claim_yields(
        &self,
        name: &str,
        clashes: Vec<(u64, u32)>,
        now: Instant,
    ) -> BTreeMap<u64, Vec<u32>> {
        let mut state = self.state.lock();
        let Some(entry) = state.rooms.get_mut(name) else {
            return BTreeMap::new();
        };
        entry
            .clashes
            .retain(|ssrc, _| clashes.iter().any(|(_, clash)| clash == ssrc));
        if clashes.is_empty() {
            return BTreeMap::new();
        }
        entry.clash_synced = now;
        let mut yields: BTreeMap<u64, Vec<u32>> = BTreeMap::new();
        for (holder, ssrc) in clashes {
            let due = entry
                .clashes
                .get(&ssrc)
                .is_none_or(|at| now.saturating_duration_since(*at) >= STAGE_SSRC_YIELD_RETRY);
            if due {
                entry.clashes.insert(ssrc, now);
                yields.entry(holder).or_default().push(ssrc);
            }
        }
        for (holder, ssrcs) in &yields {
            tracing::warn!(
                event = "voice_stage_ssrc_yield",
                room = name,
                holder,
                ssrcs = ?ssrcs,
                "a stage speaker found its SSRCs in use here and requested a rejoin from the other speaker"
            );
        }
        if !yields.is_empty() {
            Self::record(&mut state, name, StageEventKind::SsrcYield, None);
        }
        yields
    }

    pub fn local_speaker(&self, name: &str, change: SpeakerChange) -> bool {
        let effects = {
            let mut state = self.state.lock();
            let Some(entry) = state.rooms.get_mut(name) else {
                return false;
            };
            if change.validate().is_err() {
                return false;
            }
            if let Some(speaker) = change.speaker()
                && speaker.node.as_str() != self.local.as_ref()
            {
                return false;
            }
            match change.speaker() {
                Some(speaker) => entry.reports.local_ssrcs(
                    &speaker.conn,
                    [
                        speaker.assignment.audio_ssrc,
                        speaker.assignment.screen_audio_ssrc,
                    ],
                ),
                None => entry.reports.forget_local(change.conn()),
            }
            if entry.roster.authority() && entry.takeover.is_none() {
                let local = Arc::clone(&self.local);
                let effects = entry.sequence(name, &local, change);
                entry.report_flags();
                effects
            } else {
                let request = if entry.roster.authority() {
                    SpeakerRequest {
                        request: 1,
                        origin: self.local.to_string(),
                        change,
                    }
                } else {
                    entry.roster.request(change)
                };
                queue_request(&mut entry.queued, request);
                if entry.takeover.is_none() {
                    entry.flush_requests();
                }
                Vec::new()
            }
        };
        self.emit(name, effects);
        self.sync_room(name);
        true
    }

    fn emit(&self, name: &str, effects: Vec<RosterEffect>) {
        let (refused, renumbers) = self
            .state
            .lock()
            .rooms
            .get_mut(name)
            .map(|entry| {
                (
                    std::mem::take(&mut entry.refused),
                    std::mem::take(&mut entry.renumbers),
                )
            })
            .unwrap_or_default();
        if effects.is_empty() && refused.is_empty() && renumbers.is_empty() {
            return;
        }
        let Some(host) = self.host() else {
            return;
        };
        if !effects.is_empty() {
            host.roster(name, effects);
        }
        for conn in refused {
            host.refused(name, &conn);
        }
        for (conn, ssrc) in renumbers {
            host.renumber(name, &conn, ssrc);
        }
    }

    fn depose(state: &mut DeskState, name: &str, host: Option<&Arc<dyn StageHost>>) {
        let Some(entry) = state.rooms.get_mut(name) else {
            return;
        };
        entry.tree.depose();
        entry.roster.drop_authority();
        entry.takeover = None;
        tracing::warn!(
            event = "voice_stage_root_deposed",
            room = name,
            root_epoch = entry.tree.epochs().root,
            "a stage root saw a newer root and closes its sessions"
        );
        if let Some(host) = host {
            host.close_room(name, DEPOSED_CLOSE_CODE);
        }
        Self::record(state, name, StageEventKind::Deposed, None);
    }

    fn observe(&self, state: &mut DeskState, name: &str, root_epoch: u64) -> bool {
        self.observed(state, name, root_epoch) == Observed::Proceed
    }

    fn observed(&self, state: &mut DeskState, name: &str, root_epoch: u64) -> Observed {
        let Some(entry) = state.rooms.get_mut(name) else {
            return Observed::Drop;
        };
        let handing = entry.handover.is_some()
            || entry
                .takeover
                .as_ref()
                .is_some_and(|takeover| takeover.root_epoch() >= root_epoch);
        match entry.tree.observe_root_epoch(root_epoch) {
            RootObservation::Older => Observed::Drop,
            RootObservation::Same => Observed::Proceed,
            RootObservation::Newer { deposed } => {
                if deposed && !handing {
                    let host = self.host();
                    Self::depose(state, name, host.as_ref());
                    return Observed::Drop;
                }
                entry.roster.adopt_root_epoch(root_epoch);
                Observed::Proceed
            }
        }
    }

    fn on_hello(&self, state: &mut DeskState, name: &str, from: &Arc<str>, hello: &StageHello) {
        if !self.observe(state, name, hello.root_epoch) {
            return;
        }
        let Some(entry) = state.rooms.get_mut(name) else {
            return;
        };
        if let Some(slot) = entry.streams.get_mut(from) {
            slot.ready = true;
        }
        if entry.tree.is_child(from) {
            entry.announce(name, from);
            entry.dirty = true;
        } else if entry.tree.is_parent(from) {
            entry.roster.begin_snapshot();
            entry.flush_requests();
            if let Some((to, messages)) = entry.handover.take() {
                if to == *from {
                    for message in messages {
                        entry.send(from, message);
                    }
                } else {
                    entry.handover = Some((to, messages));
                }
            }
            entry.dirty = true;
        }
    }

    fn on_message(&self, name: &str, from: &Arc<str>, message: StageMessage) {
        let mut effects = Vec::new();
        let mut presented = false;
        let mut media_message = None;
        let mut resend: Vec<(RelayTarget, Vec<Bytes>)> = Vec::new();
        {
            let mut state = self.state.lock();
            if !state.rooms.contains_key(name) {
                return;
            }
            if let Some(root_epoch) = message.root_epoch()
                && !self.observe(&mut state, name, root_epoch)
            {
                return;
            }
            let now = Instant::now();
            match message {
                StageMessage::Hello(hello) => self.on_hello(&mut state, name, from, &hello),
                StageMessage::Roster(delta) => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    let handing = entry
                        .takeover
                        .as_ref()
                        .is_some_and(|takeover| takeover.hands_from(from));
                    let late = entry.late.as_ref().is_some_and(|late| late.from_peer(from));
                    if late {
                        effects = entry.merge_late(name, &delta);
                    } else if handing {
                        entry.roster.begin_snapshot();
                        effects = entry.roster.snapshot(&delta);
                        entry.dirty = true;
                    } else if entry.tree.is_parent(from) {
                        let snapshot = entry.roster.awaiting_snapshot();
                        match entry.roster.apply(&delta) {
                            Applied::Applied(applied) => {
                                effects = applied;
                                if snapshot {
                                    entry.announce_children(name);
                                } else {
                                    entry.to_children(Some(from), &StageMessage::Roster(delta));
                                }
                                entry.dirty = true;
                                Self::finish_retiring(entry);
                                entry.report_flags();
                            }
                            Applied::Gap { .. } => {
                                if let Some(hello) = entry.hello(name) {
                                    entry.send(from, StageMessage::Hello(hello));
                                }
                            }
                            Applied::Duplicate | Applied::Stale => {}
                        }
                    }
                }
                StageMessage::ForwardSet { root_epoch, set } => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    let handing = entry
                        .takeover
                        .as_ref()
                        .is_some_and(|takeover| takeover.hands_from(from));
                    if let Some(late) = entry.late.take_if(|late| late.from_peer(from)) {
                        entry.roster.continue_after(late.seq());
                        entry.announce_children(name);
                        entry.dirty = true;
                    } else if handing {
                        entry.satellite = SatelliteSpeakers::new(root_epoch, set);
                        if entry.roster.awaiting_snapshot() {
                            effects = entry.roster.snapshot_empty();
                        }
                        if !entry.tree.is_root() {
                            let epochs = Epochs {
                                tree: entry.tree.epochs().tree,
                                root: root_epoch,
                            };
                            let _ = entry.tree.attach(
                                epochs,
                                StageNodeRole::Root,
                                TreeLink::Child(Arc::clone(from)),
                            );
                        }
                        effects.extend(Self::take_authority(
                            &mut state, name, root_epoch, None, now,
                        ));
                    } else if entry.tree.is_parent(from) {
                        let snapshot = entry.roster.awaiting_snapshot();
                        if snapshot {
                            effects = entry.roster.snapshot_empty();
                        }
                        let message = StageMessage::ForwardSet {
                            root_epoch,
                            set: set.clone(),
                        };
                        let changed = entry.satellite.apply(root_epoch, set);
                        if snapshot {
                            entry.announce_children(name);
                        } else if changed {
                            entry.to_children(Some(from), &message);
                        }
                        entry.dirty = true;
                        Self::finish_retiring(entry);
                    }
                }
                StageMessage::SpeakerRequest(request) => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    if !entry.tree.is_child(from) {
                        return;
                    }
                    entry
                        .routes
                        .insert(request.origin.clone(), Arc::clone(from));
                    entry.dirty = true;
                    if entry.roster.authority() && entry.takeover.is_none() {
                        effects = entry.sequence(name, &request.origin, request.change);
                    } else {
                        queue_request(&mut entry.queued, request);
                        if entry.takeover.is_none() {
                            entry.flush_requests();
                        }
                    }
                }
                StageMessage::SpeakerRefused(refusal) => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    if entry.tree.is_parent(from) {
                        entry.refuse(Some(from), refusal);
                    }
                }
                StageMessage::SpeakerYield(request) => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    if entry.tree.is_neighbour(from) {
                        entry.speaker_yield(Some(from), request);
                    }
                }
                StageMessage::SpeakingEdges(edges) => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    if !entry.tree.is_child(from) {
                        return;
                    }
                    for edge in &edges {
                        if let Some(speaker) = entry.roster.speaker(&edge.conn)
                            && speaker.node == edge.origin
                            && speaker.node.as_str() != self.local.as_ref()
                            && entry.routes.get(&speaker.node) != Some(from)
                        {
                            entry.routes.insert(speaker.node.clone(), Arc::clone(from));
                            entry.dirty = true;
                        }
                    }
                    if entry.roster.authority() {
                        let mut published = None;
                        for edge in edges {
                            let speaking = SpeakingEdge {
                                flags: edge.flags,
                                class: QosClass::STANDARD.get(),
                                at: now,
                            };
                            if let Some(RoomMessage::ForwardSet(set)) =
                                entry.home.edge(&edge.conn, speaking, now)
                            {
                                published = Some(set);
                            }
                        }
                        if let Some(set) = published {
                            let root_epoch = entry.tree.epochs().root;
                            entry.to_children(None, &StageMessage::ForwardSet { root_epoch, set });
                            entry.dirty = true;
                        }
                    } else if let Some(parent) = entry.parent_ready().cloned() {
                        entry.send(&parent, StageMessage::SpeakingEdges(edges));
                    }
                }
                StageMessage::SpeakingFlags(flags) => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    let down = if entry.tree.is_parent(from) {
                        entry.admit_flags(flags)
                    } else if !entry.tree.is_child(from) {
                        return;
                    } else if entry.roster.authority() {
                        entry.admit_flags(flags)
                    } else {
                        if let Some(parent) = entry.parent_ready().cloned() {
                            entry.send(&parent, StageMessage::SpeakingFlags(flags));
                        }
                        Vec::new()
                    };
                    if !down.is_empty() {
                        presented = down
                            .iter()
                            .any(|edge| edge.origin.as_str() != self.local.as_ref());
                        entry.to_children(None, &StageMessage::SpeakingFlags(down));
                    }
                }
                StageMessage::AudienceCount(count) => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    if entry.tree.is_child(from) {
                        entry.reports.child(from, count);
                    }
                }
                StageMessage::Wants { version, wants } => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    if !entry.tree.is_neighbour(from) {
                        return;
                    }
                    entry
                        .path
                        .relay
                        .lock()
                        .apply_wants(from, version, wants.clone());
                    media_message = Some(RoomMessage::Wants { version, wants });
                }
                StageMessage::Feedback { ssrc, kind } => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    if !entry.tree.is_neighbour(from) {
                        return;
                    }
                    let mut relay = entry.path.relay.lock();
                    if !relay.is_remote(ssrc) {
                        drop(relay);
                        media_message = Some(RoomMessage::Feedback { ssrc, kind });
                    } else {
                        let upward = match kind {
                            Feedback::Pli | Feedback::Fir => relay.keyframe_request(
                                Some(from),
                                ssrc,
                                matches!(kind, Feedback::Fir),
                                now,
                            ),
                            Feedback::Nack(sequences) => {
                                let answer = relay.answer_nack(from, ssrc, &sequences, now);
                                if let Some(target) = answer.target
                                    && !answer.answered.is_empty()
                                {
                                    resend.push((target, answer.answered));
                                }
                                answer
                                    .upstream
                                    .map(|(upstream, missing)| (upstream, Feedback::Nack(missing)))
                            }
                            Feedback::Remb(bitrate) => relay.remb(
                                RembSender::Peer(Arc::clone(from)),
                                ssrc,
                                u32::try_from(bitrate).unwrap_or(u32::MAX),
                                now,
                            ),
                        };
                        drop(relay);
                        if let Some((upstream, kind)) = upward {
                            entry.send(&upstream, StageMessage::Feedback { ssrc, kind });
                        }
                    }
                }
                StageMessage::Reroot(reroot) => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    let taken = entry.roster.authority()
                        && entry.takeover.is_none()
                        && entry.roster.root_epoch() >= reroot.root_epoch;
                    let ours = reroot.new_root.as_str() == self.local.as_ref();
                    if ours && taken {
                        if let Some(late) = entry.late.as_mut() {
                            late.rerooted(from, reroot.seq);
                        }
                    } else if ours {
                        entry.takeover = Some(Takeover::Handing {
                            from: Arc::clone(from),
                            root_epoch: reroot.root_epoch,
                        });
                        entry.roster.begin_snapshot();
                    }
                }
                StageMessage::Detach { tree_epoch, reason } => {
                    let entry = state.rooms.get_mut(name).expect("checked above");
                    if tree_epoch < entry.tree.epochs().tree
                        && !matches!(reason, StageDetachReason::Closed)
                    {
                        return;
                    }
                    if entry.tree.is_parent(from) {
                        entry.streams.remove(from);
                        entry.path.relay.lock().unlink(from);
                        entry.dirty = true;
                        entry.tree.parent_lost(from, now);
                        Self::record(&mut state, name, StageEventKind::ParentDetached, Some(from));
                    } else if entry.tree.child_left(from) {
                        entry.streams.remove(from);
                        entry.reports.forget(from);
                        entry.path.relay.lock().unlink(from);
                        entry.dirty = true;
                        Self::record(&mut state, name, StageEventKind::ChildLeft, Some(from));
                    }
                }
            }
        }
        for (target, packets) in resend {
            if let Some(link) = target.link.upgrade() {
                for packet in packets {
                    let _ =
                        link.send_media(target.room_tag, LinkDatagramKind::Media, false, &packet);
                }
            }
        }
        if let Some(message) = media_message
            && let Some(media) = self.media()
        {
            media.room_message(name, from, message);
        }
        self.emit(name, effects);
        if presented && let Some(host) = self.host() {
            host.speaking(name);
        }
        let dirty = self
            .state
            .lock()
            .rooms
            .get(name)
            .is_some_and(|room| room.dirty);
        if dirty {
            self.sync_room(name);
        }
    }

    fn on_media_outbound(&self, name: &str, to: &Arc<str>, message: RoomMessage) {
        let RoomMessage::Feedback { ssrc, kind } = message else {
            return;
        };
        let state = self.state.lock();
        let Some(entry) = state.rooms.get(name) else {
            return;
        };
        let now = Instant::now();
        let mut relay = entry.path.relay.lock();
        let upward = match kind {
            Feedback::Pli | Feedback::Fir => {
                relay.keyframe_request(None, ssrc, matches!(kind, Feedback::Fir), now)
            }
            Feedback::Nack(sequences) => Some((Arc::clone(to), Feedback::Nack(sequences))),
            Feedback::Remb(bitrate) => relay.remb(
                RembSender::Local,
                ssrc,
                u32::try_from(bitrate).unwrap_or(u32::MAX),
                now,
            ),
        };
        drop(relay);
        if let Some((upstream, kind)) = upward {
            entry.send(&upstream, StageMessage::Feedback { ssrc, kind });
        }
    }

    fn moved(&self, name: &str, from: &Arc<str>, conn: &str) {
        {
            let mut state = self.state.lock();
            let Some(entry) = state.rooms.get_mut(name) else {
                return;
            };
            if !entry.tree.is_neighbour(from) {
                return;
            }
            let Some(node) = entry
                .roster
                .speaker(conn)
                .map(|speaker| speaker.node.clone())
            else {
                return;
            };
            if entry.routes.get(&node) == Some(from) {
                return;
            }
            entry.routes.insert(node, Arc::clone(from));
        }
        self.sync_room(name);
    }

    fn prune_paths(&self) {
        let state = self.state.lock();
        let live: HashSet<(&Arc<str>, u32)> = state
            .rooms
            .values()
            .flat_map(|room| room.streams.iter().map(|(peer, slot)| (peer, slot.tag)))
            .collect();
        for (peer, slot) in &state.links {
            slot.paths
                .lock()
                .retain(|tag, _| live.contains(&(peer, *tag)));
        }
    }

    fn tick(&self, now: Instant) {
        self.prune_paths();
        let names: Vec<String> = self.state.lock().rooms.keys().cloned().collect();
        for name in names {
            self.tick_room(&name, now);
        }
    }

    fn tick_room(&self, name: &str, now: Instant) {
        let graph = {
            let state = self.state.lock();
            let Some(entry) = state.rooms.get(name) else {
                return;
            };
            self.host()
                .and_then(|host| host.channel_graph(entry.channel_id))
        };
        let channel = graph.as_ref().map(|_| {
            let state = self.state.lock();
            state
                .rooms
                .get(name)
                .map(|room| room.channel_id.to_string())
                .unwrap_or_default()
        });
        let local_wants = match (&graph, &channel) {
            (Some(graph), Some(channel)) => graph.lock().link_wants(channel),
            _ => Vec::new(),
        };
        let census = self
            .host()
            .map(|host| host.census(name))
            .unwrap_or_default();
        let mut effects = Vec::new();
        let dirty = {
            let mut state = self.state.lock();
            let expired = state
                .rooms
                .get(name)
                .and_then(|room| room.takeover.as_ref())
                .is_some_and(|takeover| takeover.expired(now));
            if expired {
                let takeover = state
                    .rooms
                    .get(name)
                    .and_then(|room| room.takeover.as_ref());
                let root_epoch = takeover.map_or(1, Takeover::root_epoch);
                let replaced = takeover.and_then(Takeover::from).cloned();
                let late = LateHandover::replacing(now, replaced);
                effects = Self::take_authority(&mut state, name, root_epoch, Some(late), now);
            }
            let Some(entry) = state.rooms.get_mut(name) else {
                return;
            };
            if let Some(late) = entry.late.take_if(|late| late.expired(now))
                && let Some(replaced) = late.replaced()
            {
                effects.extend(entry.drop_speakers_of(name, replaced));
            }
            let peers: Vec<Arc<str>> = entry
                .streams
                .keys()
                .filter(|peer| entry.tree.is_neighbour(peer))
                .cloned()
                .collect();
            {
                let mut relay = entry.path.relay.lock();
                relay.prune(now);
                let wants: Vec<(Arc<str>, (u64, Vec<_>))> = peers
                    .iter()
                    .filter_map(|peer| {
                        relay
                            .wants_for(peer, &local_wants)
                            .map(|wants| (Arc::clone(peer), wants))
                    })
                    .collect();
                drop(relay);
                for (peer, (version, wants)) in wants {
                    entry.send(&peer, StageMessage::Wants { version, wants });
                }
            }
            let edges = entry.reports.take_pending();
            if !edges.is_empty()
                && !entry.roster.authority()
                && let Some(parent) = entry.parent_ready().cloned()
            {
                entry.send(&parent, StageMessage::SpeakingEdges(edges));
            }
            entry.report_flags();
            if entry.reports.due(now) {
                let epochs = entry.tree.epochs();
                let speakers = u32::try_from(entry.roster.len()).unwrap_or(u32::MAX);
                let count = entry
                    .reports
                    .subtree(epochs.tree, census.audience as u64, speakers);
                if entry.tree.is_root() {
                    entry.total = Some(count);
                } else if let Some(parent) = entry.parent_ready().cloned() {
                    entry.send(&parent, StageMessage::AudienceCount(count));
                }
                let edges = entry.reports.take_pending();
                if !edges.is_empty()
                    && !entry.roster.authority()
                    && let Some(parent) = entry.parent_ready().cloned()
                {
                    entry.send(&parent, StageMessage::SpeakingEdges(edges));
                }
                entry.report_flags();
                let elapsed = now.saturating_duration_since(entry.egress_at).as_secs_f64();
                let mut sent = 0u64;
                for (peer, slot) in &entry.streams {
                    let Some(link) = slot.link.upgrade() else {
                        continue;
                    };
                    let total = link.connection().stats().udp_tx.bytes;
                    let before = entry
                        .egress
                        .insert(Arc::clone(peer), total)
                        .unwrap_or(total);
                    sent = sent.saturating_add(total.saturating_sub(before));
                }
                if elapsed > 0.0 {
                    entry.egress_bps = (sent as f64 * 8.0 / elapsed) as u64;
                }
                entry.egress_at = now;
            }
            if !entry.clashes.is_empty()
                && now.saturating_duration_since(entry.clash_synced) >= STAGE_SSRC_CLASH_RESYNC
            {
                entry.dirty = true;
            }
            if entry.roster.authority()
                && let Some(RoomMessage::ForwardSet(set)) = entry.home.tick(now)
            {
                let root_epoch = entry.tree.epochs().root;
                entry.to_children(None, &StageMessage::ForwardSet { root_epoch, set });
                entry.dirty = true;
            }
            entry.dirty
        };
        self.emit(name, effects);
        if dirty {
            self.sync_room(name);
        }
    }
}

impl StagePresence for StageDesk {
    fn node(&self) -> Arc<str> {
        Arc::clone(&self.local)
    }

    fn media_opened(&self, room: &str) {
        self.sync_room(room);
    }

    fn holders_yielded(&self, room: &str) {
        self.sync_room(room);
    }

    fn speaker(&self, room: &str, change: SpeakerChange) -> bool {
        self.local_speaker(room, change)
    }

    fn speakers(&self, room: &str) -> Option<Vec<StageSpeaker>> {
        let state = self.state.lock();
        state
            .rooms
            .get(room)
            .map(|entry| entry.roster.remote().cloned().collect())
    }

    fn local_speaking(&self, room: &str, conn: &str, ssrc: u32, flags: u8) {
        let mut state = self.state.lock();
        let Some(entry) = state.rooms.get_mut(room) else {
            return;
        };
        entry.reports.local_flags(StageSpeakingEdge {
            origin: self.local.to_string(),
            conn: conn.to_owned(),
            ssrc,
            flags,
            at_ms: crate::auth::unix_now_ms(),
        });
        if entry.roster.authority() {
            entry.report_flags();
        }
    }

    fn speaking(&self, room: &str) -> Vec<StageSpeakingEdge> {
        let state = self.state.lock();
        state
            .rooms
            .get(room)
            .map(|entry| {
                entry
                    .flags
                    .values()
                    .filter(|edge| {
                        edge.origin.as_str() != self.local.as_ref() && entry.speaks_as(edge)
                    })
                    .cloned()
                    .collect()
            })
            .unwrap_or_default()
    }
}

impl ChannelGraphs for StageDesk {
    fn channel_graph(&self, channel_id: u64) -> Option<SharedChannelGraph> {
        self.host()?.channel_graph(channel_id)
    }
}

impl SpeakingHost for StageDesk {
    fn speaking(&self, room: &str, conn: &str, ssrc: u32, flags: u8, class: u8) {
        let now = Instant::now();
        let forward = {
            let mut state = self.state.lock();
            let Some(entry) = state.rooms.get_mut(room) else {
                return;
            };
            if ssrc != 0 {
                entry.reports.local_edge(StageSpeakingEdge {
                    origin: self.local.to_string(),
                    conn: conn.to_owned(),
                    ssrc,
                    flags,
                    at_ms: crate::auth::unix_now_ms(),
                });
            }
            let edge = SpeakingEdge {
                flags,
                class,
                at: now,
            };
            if entry.roster.authority() {
                if let Some(RoomMessage::ForwardSet(set)) = entry.home.edge(conn, edge, now) {
                    let root_epoch = entry.tree.epochs().root;
                    entry.to_children(None, &StageMessage::ForwardSet { root_epoch, set });
                    true
                } else {
                    false
                }
            } else {
                let before = entry.satellite.provisional().count();
                let _ = entry.satellite.edge(conn, edge);
                before != entry.satellite.provisional().count()
            }
        };
        if forward {
            self.sync_room(room);
        }
    }

    fn installed(&self, room: &str, conns: Vec<String>) {
        if let Some(host) = self.host() {
            host.installed(room, conns);
        }
    }
}

fn ssrc_clashes(
    graph: &crate::sfu::forward::ChannelGraph,
    channel_id: u64,
    wanted: &[(SessionKey, Vec<u32>)],
) -> Vec<(u64, u32)> {
    if wanted.is_empty() {
        return Vec::new();
    }
    let channel = channel_id.to_string();
    wanted
        .iter()
        .filter(|(key, _)| graph.session_generation(&channel, key).is_none())
        .flat_map(|(_, ssrcs)| ssrcs.iter().copied())
        .filter_map(|ssrc| {
            let holder = graph.channel_for_ssrc(ssrc)?;
            Some((holder.parse().ok()?, ssrc))
        })
        .collect()
}

async fn write_loop(mut send: SendStream, mut queued: mpsc::Receiver<StageMessage>) {
    while let Some(message) = queued.recv().await {
        if message.validate().is_err() {
            continue;
        }
        let Ok(frame) = link_frame(&message) else {
            continue;
        };
        if send.write_all(&frame).await.is_err() {
            break;
        }
    }
    let _ = send.finish();
}

async fn read_loop(
    desk: Weak<StageDesk>,
    room: String,
    peer: Arc<str>,
    tag: u32,
    mut reader: StageReader,
    stop: CancellationToken,
) {
    loop {
        let message = tokio::select! {
            () = stop.cancelled() => return,
            message = reader.next::<StageMessage>() => message,
        };
        let Some(message) = message else { break };
        if message.validate().is_err() {
            continue;
        }
        let Some(desk) = desk.upgrade() else { return };
        desk.on_message(&room, &peer, message);
    }
    if let Some(desk) = desk.upgrade() {
        desk.stream_ended(&room, &peer, tag);
    }
}

async fn outbound_loop(
    desk: Weak<StageDesk>,
    room: String,
    peer: Arc<str>,
    mut outbound: crate::migrate::link::RoomQueue,
    stop: CancellationToken,
) {
    loop {
        let message = tokio::select! {
            () = stop.cancelled() => return,
            message = outbound.recv() => match message {
                Some(message) => message,
                None => return,
            },
        };
        let Some(desk) = desk.upgrade() else { return };
        desk.on_media_outbound(&room, &peer, message);
        outbound.written();
    }
}

async fn keepalive(link: Arc<LinkConnection>) {
    let keepalive = Arc::new(parking_lot::Mutex::new(Keepalive::new(Instant::now())));
    let reader = {
        let link = Arc::clone(&link);
        let keepalive = Arc::clone(&keepalive);
        async move {
            loop {
                let control = match link.recv_control().await {
                    Ok(Some(control)) => control,
                    Ok(None) | Err(_) => return,
                };
                keepalive.lock().heard(Instant::now());
                if let LinkControl::Heartbeat(heartbeat) = control {
                    let ack = LinkControl::HeartbeatAck(LinkHeartbeatAck {
                        seq: heartbeat.seq,
                        vouch_acknowledged: false,
                    });
                    if link.send_control(&ack).await.is_err() {
                        return;
                    }
                }
            }
        }
    };
    let beater = async {
        loop {
            let action = keepalive.lock().poll(Instant::now());
            match action {
                KeepaliveAction::Lapsed => return,
                KeepaliveAction::SendHeartbeat(seq) => {
                    let heartbeat = LinkControl::Heartbeat(LinkHeartbeat {
                        seq,
                        vouch_ms: None,
                    });
                    if link.send_control(&heartbeat).await.is_err() {
                        return;
                    }
                }
                KeepaliveAction::Idle => {}
            }
            let deadline = keepalive.lock().deadline();
            let wait = deadline
                .saturating_duration_since(Instant::now())
                .min(LINK_HEARTBEAT);
            tokio::time::sleep(wait.max(Duration::from_millis(1))).await;
        }
    };
    tokio::select! {
        () = reader => {}
        () = beater => {}
    }
}

fn path(
    paths: &parking_lot::Mutex<HashMap<u32, Arc<RoomPath>>>,
    tag: u32,
) -> Option<Arc<RoomPath>> {
    paths.lock().get(&tag).cloned()
}

fn relay_datagram(targets: &mut Vec<RelayTarget>, payload: &Bytes) {
    for target in targets.drain(..) {
        if let Some(link) = target.link.upgrade() {
            let _ = link.send_media(target.room_tag, LinkDatagramKind::Media, false, payload);
        }
    }
}

async fn datagram_loop(desk: Weak<StageDesk>, link: Arc<LinkConnection>, paths: Paths) {
    let peer = Arc::clone(link.peer());
    let mut routed = Routed::default();
    loop {
        let (header, payload): (LinkDatagramHeader, Bytes) = match link.recv_media().await {
            Ok(received) => received,
            Err(crate::migrate::link::LinkError::Wire(_)) => continue,
            Err(_) => return,
        };
        if header.kind != LinkDatagramKind::Media || header.alternate {
            continue;
        }
        let Some(path) = path(&paths, header.room_tag) else {
            continue;
        };
        let Some(desk) = desk.upgrade() else { return };
        path.relay
            .lock()
            .route(&peer, &payload, Instant::now(), &mut routed);
        relay_datagram(&mut routed.targets, &payload);
        if let Some(conn) = routed.moved.take() {
            desk.moved(&path.room, &peer, &conn);
        }
        if let Some(media) = desk.media() {
            media.datagram(&peer, header, payload);
        }
    }
}

async fn uni_loop(desk: Weak<StageDesk>, link: Arc<LinkConnection>, paths: Paths) {
    let peer = Arc::clone(link.peer());
    loop {
        let recv = match link.accept_uni_stream().await {
            Ok(recv) => recv,
            Err(_) if link.connection().close_reason().is_none() => continue,
            Err(_) => return,
        };
        let desk = desk.clone();
        let paths = Arc::clone(&paths);
        let peer = Arc::clone(&peer);
        tokio::spawn(async move {
            let Ok(LinkUni::Keyframe { header, bytes }) = read_uni(recv).await else {
                return;
            };
            let Some(path) = path(&paths, header.room_tag) else {
                return;
            };
            let Ok((stream, packets)) = parse_keyframe_stream(Bytes::from(bytes.clone())) else {
                return;
            };
            if stream.ssrc != header.ssrc || stream.group_id != header.group_id {
                return;
            }
            let mut routed = Routed::default();
            path.relay.lock().route_keyframe(
                &peer,
                header.ssrc,
                &packets,
                Instant::now(),
                &mut routed,
            );
            for target in routed.targets {
                let Some(link) = target.link.upgrade() else {
                    continue;
                };
                let header = LinkKeyframeHeader {
                    room_tag: target.room_tag,
                    ssrc: header.ssrc,
                    group_id: header.group_id,
                };
                let body = bytes.clone();
                tokio::spawn(async move {
                    let _ = link.send_keyframe(header, &body).await;
                });
            }
            let Some(desk) = desk.upgrade() else { return };
            if let Some(conn) = routed.moved {
                desk.moved(&path.room, &peer, &conn);
            }
            if let Some(media) = desk.media() {
                media.keyframe(&peer, header, bytes);
            }
        });
    }
}

async fn stream_loop(desk: Weak<StageDesk>, link: Arc<LinkConnection>) {
    let peer = Arc::clone(link.peer());
    loop {
        let Ok((send, recv)) = link.connection().accept_bi().await else {
            return;
        };
        let desk = desk.clone();
        let link = Arc::downgrade(&link);
        let peer = Arc::clone(&peer);
        tokio::spawn(async move {
            let mut reader = StageReader::new(recv);
            let Some(LinkControl::RoomOpen { room, room_tag, .. }) =
                reader.next::<LinkControl>().await
            else {
                return;
            };
            let Some(StageMessage::Hello(hello)) = reader.next::<StageMessage>().await else {
                return;
            };
            if hello.validate().is_err() || hello.room != room {
                return;
            }
            let Some(desk) = desk.upgrade() else { return };
            desk.accept_stream(PendingStream {
                peer,
                room,
                tag: room_tag,
                link,
                send,
                reader,
                hello,
                at: Instant::now(),
            });
        });
    }
}
