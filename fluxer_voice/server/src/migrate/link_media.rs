// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};
use std::sync::{Arc, OnceLock, Weak};
use std::time::{Duration, Instant};

use bytes::{BufMut, Bytes, BytesMut};
use fluxer_voice_protocol::link::datagram::{LinkDatagramHeader, LinkDatagramKind};
use fluxer_voice_protocol::link::frame::LinkKeyframeHeader;
use fluxer_voice_protocol::link::room::{Feedback, RoomMessage};
use fluxer_voice_protocol::link::snapshot::{LinkWant, PeerSnapshot};
use fluxer_voice_protocol::quic::framing::{
    KeyframeStreamHeader, encode_keyframe_header, parse_keyframe_stream, write_varint,
};
use fluxer_voice_protocol::rtp::rtcp_feedback::{
    RtcpFeedbackRef, RtcpFeedbackScratch, RtcpFeedbackVisit, visit_feedback_with_transport_cc,
};
use fluxer_voice_protocol::signalling::VoiceMediaSource;
use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;
use tokio::sync::{OwnedSemaphorePermit, Semaphore, mpsc};
use tokio_util::sync::CancellationToken;

use super::feedback::{LinkKeyframeRequests, LinkLossDetector, LinkRembs, NackRouter};
use super::link::LinkConnection;
use super::link_egress::{LinkCongestion, LinkEgressMeter, LinkLoad};
use super::mesh::AggregateWants;
use crate::sfu::forward::KeyframeRelayDecision;
use crate::sfu::forward::remote_publisher::{
    LINK_EGRESS_QUEUE, LINK_EVENT_QUEUE, LinkEgress, LinkEvent, RemoteCodecs, RemotePublisher,
    RemoteRefusal,
};
use crate::sfu::forward::{ChannelGraphGuard, SharedChannelGraph};
use crate::sfu::session::{SessionKey, SessionPermissions, TrackSource, VideoLayerAssignment};
use crate::sfu::transport_quic::{LinkFeedback, LinkFeedbackDrain, LinkIngress};

pub const LINK_INGRESS_QUEUE: usize = 4_096;
pub const LINK_KEYFRAME_SENDS_MAX: usize = 8;
pub const LINK_RELIABLE_KEYFRAMES_MAX: usize = 4 * LINK_KEYFRAME_SENDS_MAX;
const LINK_KEYFRAMES_QUEUED_MAX: usize = LINK_RELIABLE_KEYFRAMES_MAX - LINK_KEYFRAME_SENDS_MAX;
pub const LINK_CONGESTION_WINDOW: Duration = Duration::from_secs(1);
const LINK_FEEDBACK_QUEUE: usize = 1_024;
const LINK_STATE_PRUNE_INTERVAL: Duration = Duration::from_secs(1);
const LOCAL_WANTS: &str = "local";
const SEED_WANTS: &str = "seed:";

pub trait ChannelGraphs: Send + Sync {
    fn channel_graph(&self, channel_id: u64) -> Option<SharedChannelGraph>;
}

pub trait SpeakingHost: Send + Sync {
    fn speaking(&self, room: &str, conn: &str, ssrc: u32, flags: u8, class: u8);
    fn installed(&self, room: &str, conns: Vec<String>);
}

#[derive(Clone, Debug)]
pub struct MediaPeer {
    pub node: Arc<str>,
    pub room_tag: u32,
    pub link: Weak<LinkConnection>,
    pub outbound: super::link::RoomOutbound,
}

#[derive(Clone, Debug)]
pub struct MediaView {
    pub room: String,
    pub channel_id: u64,
    pub local: Arc<str>,
    pub peers: Vec<MediaPeer>,
    pub remotes: Vec<PeerSnapshot>,
    pub forward: Option<HashSet<Arc<str>>>,
    pub seed_wants: Vec<(String, Vec<LinkWant>)>,
}

enum Ingress {
    Media {
        from: Arc<str>,
        packet: Bytes,
        rtx: bool,
        alternate: bool,
    },
    Keyframe {
        from: Arc<str>,
        packets: Vec<Bytes>,
    },
}

enum PeerWork {
    Nack { ssrc: u32, sequences: Vec<u16> },
}

struct PeerState {
    room_tag: u32,
    link: Weak<LinkConnection>,
    outbound: super::link::RoomOutbound,
    egress: mpsc::Sender<LinkEgress>,
    work: mpsc::Sender<PeerWork>,
    stop: CancellationToken,
}

impl Drop for PeerState {
    fn drop(&mut self) {
        self.stop.cancel();
    }
}

#[derive(Clone, PartialEq, Eq)]
struct RemoteMedia {
    owner: String,
    assignment: fluxer_voice_protocol::link::snapshot::MediaAssignment,
    codecs: fluxer_voice_protocol::link::snapshot::CodecState,
}

struct RoomEntry {
    channel: Arc<str>,
    channel_id: u64,
    local: Arc<str>,
    graph: Option<SharedChannelGraph>,
    peers: BTreeMap<Arc<str>, PeerState>,
    remotes: BTreeMap<String, RemoteMedia>,
    installed: HashSet<String>,
    refused: HashMap<String, Instant>,
    ingress: mpsc::Sender<Ingress>,
    feedback: Option<LinkFeedback>,
    events: mpsc::Sender<LinkEvent>,
    wants: AggregateWants,
    seeded: BTreeSet<String>,
    sent_wants: Option<RoomMessage>,
    pending_wants: BTreeMap<Arc<str>, (u64, Vec<LinkWant>)>,
    forward: Option<HashSet<Arc<str>>>,
    stop: CancellationToken,
}

impl Drop for RoomEntry {
    fn drop(&mut self) {
        self.stop.cancel();
    }
}

#[derive(Default)]
pub struct LinkMedia {
    graphs: OnceLock<Weak<dyn ChannelGraphs>>,
    speaking: OnceLock<Weak<dyn SpeakingHost>>,
    budget: OnceLock<Arc<crate::sfu::egress_budget::EgressBudget>>,
    rooms: parking_lot::Mutex<HashMap<String, RoomEntry>>,
    tags: parking_lot::Mutex<HashMap<(Arc<str>, u32), String>>,
    egress: LinkEgressMeter,
}

impl std::fmt::Debug for LinkMedia {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkMedia")
            .field("rooms", &self.rooms.lock().len())
            .finish_non_exhaustive()
    }
}

const fn track_source(source: VoiceMediaSource) -> TrackSource {
    match source {
        VoiceMediaSource::Camera => TrackSource::Camera,
        VoiceMediaSource::Screen => TrackSource::ScreenVideo,
    }
}

pub fn layer_quality(rid: &str, index: usize, count: usize) -> u8 {
    match rid.parse::<u8>() {
        Ok(quality) if (1..=100).contains(&quality) => quality,
        _ => {
            let step = 100 / count.max(1);
            u8::try_from((index + 1) * step)
                .unwrap_or(100)
                .clamp(1, 100)
        }
    }
}

fn video_codec(name: Option<&str>) -> Option<VideoRtpCodec> {
    let name = name?;
    VideoRtpCodec::from_protocol_name(name).or_else(|| VideoRtpCodec::from_internal_name(name))
}

pub fn remote_publisher(
    peer: &PeerSnapshot,
    ceiling: crate::sfu::caps::VideoEncodeCeiling,
) -> RemotePublisher {
    let grants = peer.grants;
    let mut layers = Vec::new();
    for source in [VoiceMediaSource::Camera, VoiceMediaSource::Screen] {
        let assigned: Vec<_> = peer
            .assignment
            .video
            .iter()
            .filter(|layer| layer.source == source)
            .collect();
        let track = track_source(source);
        let limit = ceiling.for_source(track);
        for (index, layer) in assigned.iter().enumerate() {
            layers.push((
                track,
                VideoLayerAssignment {
                    rid: Arc::from(layer.rid.as_str()),
                    ssrc: layer.ssrc,
                    rtx_ssrc: layer.rtx_ssrc,
                    quality: layer_quality(&layer.rid, index, assigned.len()),
                    active: layer.active,
                    max_bitrate_bps: limit.bitrate_bps,
                    max_framerate: limit.framerate,
                },
            ));
        }
    }
    RemotePublisher {
        key: SessionKey::new(peer.user_id.as_str(), peer.conn.as_str()),
        node: Arc::from(peer.owner.as_str()),
        audio_ssrc: peer.assignment.audio_ssrc,
        screen_audio_ssrc: peer.assignment.screen_audio_ssrc,
        layers,
        permissions: SessionPermissions {
            publish_mic: grants.speak && !grants.server_mute,
            publish_camera: grants.video,
            publish_screen: grants.stream,
            receive: false,
        },
        codecs: RemoteCodecs {
            camera: video_codec(peer.codecs.video.as_deref()),
            screen: video_codec(peer.codecs.screen_video.as_deref()),
            backup: video_codec(peer.codecs.backup_video.as_deref()),
        },
    }
}

fn prune_link_loss(
    loss: &mut HashMap<(Arc<str>, u32), LinkLossDetector>,
    graph: &SharedChannelGraph,
    channel: &str,
) {
    if loss.is_empty() {
        return;
    }
    let graph = graph.lock();
    loss.retain(|(from, ssrc), _| {
        graph
            .remote_publisher_for_ssrc(channel, *ssrc)
            .is_some_and(|(_, node)| node == *from)
    });
}

pub fn keyframe_body(ssrc: u32, group_id: u32, packets: &[Bytes]) -> Bytes {
    let mut body = BytesMut::new();
    encode_keyframe_header(&mut body, &KeyframeStreamHeader { ssrc, group_id });
    for packet in packets {
        write_varint(&mut body, packet.len() as u64);
        body.put_slice(packet);
    }
    body.freeze()
}

impl LinkMedia {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn attach_graphs(&self, graphs: Weak<dyn ChannelGraphs>) {
        assert!(
            self.graphs.set(graphs).is_ok(),
            "the channel graphs are attached once"
        );
    }

    pub fn attach_egress(&self, budget: Arc<crate::sfu::egress_budget::EgressBudget>) {
        assert!(
            self.budget.set(budget).is_ok(),
            "the node egress budget is attached once"
        );
    }

    pub fn attach_speaking(&self, host: Weak<dyn SpeakingHost>) {
        assert!(
            self.speaking.set(host).is_ok(),
            "the speaking host is attached once"
        );
    }

    fn graph(&self, channel_id: u64) -> Option<SharedChannelGraph> {
        self.graphs.get()?.upgrade()?.channel_graph(channel_id)
    }

    pub fn room_names(&self) -> Vec<String> {
        self.rooms.lock().keys().cloned().collect()
    }

    pub fn set_forward(&self, room: &str, forward: Option<HashSet<Arc<str>>>) {
        let mut rooms = self.rooms.lock();
        let Some(entry) = rooms.get_mut(room) else {
            return;
        };
        entry.forward.clone_from(&forward);
        if let Some(graph) = &entry.graph {
            graph.lock().set_forward_view(&entry.channel, forward);
        }
    }

    pub fn spanned(&self, room: &str) -> bool {
        self.rooms.lock().contains_key(room)
    }

    pub fn close(&self, room: &str) {
        let Some(entry) = self.rooms.lock().remove(room) else {
            return;
        };
        self.tags.lock().retain(|_, name| name != room);
        if let Some(graph) = &entry.graph {
            graph.lock().remove_channel_remote(&entry.channel);
        }
    }

    pub fn sync(self: &Arc<Self>, view: MediaView) -> Vec<String> {
        let graph = self.graph(view.channel_id);
        let mut rooms = self.rooms.lock();
        let entry = rooms
            .entry(view.room.clone())
            .or_insert_with(|| self.open_room(&view));
        if entry.channel_id != view.channel_id || entry.local != view.local {
            drop(rooms);
            self.close(&view.room);
            return self.sync(view);
        }
        entry.forward.clone_from(&view.forward);
        if entry.graph.as_ref().map(Arc::as_ptr) != graph.as_ref().map(Arc::as_ptr) {
            Self::adopt_graph(entry, graph);
        }
        let peers_changed = self.sync_peers(entry, &view);
        let previous = std::mem::take(&mut entry.remotes);
        entry.remotes = view
            .remotes
            .iter()
            .filter(|peer| peer.owner.as_str() != view.local.as_ref())
            .map(|peer| {
                (
                    peer.conn.clone(),
                    RemoteMedia {
                        owner: peer.owner.clone(),
                        assignment: peer.assignment.clone(),
                        codecs: peer.codecs.clone(),
                    },
                )
            })
            .collect();
        let remotes: BTreeMap<String, PeerSnapshot> = view
            .remotes
            .into_iter()
            .filter(|peer| peer.owner.as_str() != view.local.as_ref())
            .map(|peer| (peer.conn.clone(), peer))
            .collect();
        let tags: Vec<(Arc<str>, u32)> = entry
            .peers
            .iter()
            .map(|(node, peer)| (Arc::clone(node), peer.room_tag))
            .collect();
        let room = view.room.clone();
        for (conn, prior) in &previous {
            if entry.remotes.get(conn).is_some_and(|next| {
                next.owner != prior.owner
                    || next.assignment != prior.assignment
                    || next.codecs != prior.codecs
            }) {
                entry.installed.remove(conn);
            }
        }
        let installed = self.reconcile_graph(&room, entry, &remotes);
        Self::apply_pending_wants(entry);
        let wants = entry
            .graph
            .as_ref()
            .map(|graph| graph.lock().link_wants(&entry.channel))
            .unwrap_or_default();
        let mut wants_changed = entry.wants.set(LOCAL_WANTS, wants).is_some();
        let seeds: BTreeMap<String, Vec<LinkWant>> = view
            .seed_wants
            .into_iter()
            .map(|(conn, wants)| (format!("{SEED_WANTS}{conn}"), wants))
            .collect();
        for gone in entry.seeded.difference(&seeds.keys().cloned().collect()) {
            wants_changed |= entry.wants.set(gone, Vec::new()).is_some();
        }
        wants_changed |= entry.wants.seed(seeds.clone()).is_some();
        entry.seeded = seeds.into_keys().collect();
        if wants_changed {
            entry.sent_wants = Some(RoomMessage::Wants {
                version: entry.wants.version(),
                wants: entry.wants.current().to_vec(),
            });
        }
        if (wants_changed || peers_changed)
            && let Some(message) = entry.sent_wants.clone()
        {
            for peer in entry.peers.values() {
                peer.outbound.send(message.clone());
            }
        }
        drop(rooms);
        let mut known = self.tags.lock();
        known.retain(|_, name| name != &room);
        for tag in tags {
            known.insert(tag, room.clone());
        }
        installed
    }

    fn open_room(self: &Arc<Self>, view: &MediaView) -> RoomEntry {
        let stop = CancellationToken::new();
        let (ingress, ingress_rx) = mpsc::channel(LINK_INGRESS_QUEUE);
        let (events, events_rx) = mpsc::channel(LINK_EVENT_QUEUE);
        tokio::spawn(Self::ingress_loop(
            Arc::downgrade(self),
            view.room.clone(),
            ingress_rx,
            stop.clone(),
        ));
        tokio::spawn(Self::event_loop(
            Arc::downgrade(self),
            view.room.clone(),
            events_rx,
            stop.clone(),
        ));
        RoomEntry {
            channel: Arc::from(view.channel_id.to_string()),
            channel_id: view.channel_id,
            local: Arc::clone(&view.local),
            graph: None,
            peers: BTreeMap::new(),
            remotes: BTreeMap::new(),
            installed: HashSet::new(),
            refused: HashMap::new(),
            ingress,
            feedback: None,
            events,
            wants: AggregateWants::new(),
            seeded: BTreeSet::new(),
            sent_wants: None,
            pending_wants: BTreeMap::new(),
            forward: None,
            stop,
        }
    }

    fn sync_peers(self: &Arc<Self>, entry: &mut RoomEntry, view: &MediaView) -> bool {
        let wanted: BTreeMap<&Arc<str>, &MediaPeer> =
            view.peers.iter().map(|peer| (&peer.node, peer)).collect();
        let before = entry.peers.len();
        let pending = &mut entry.pending_wants;
        entry.peers.retain(|node, state| {
            let kept = wanted.get(node).is_some_and(|peer| {
                peer.room_tag == state.room_tag
                    && peer.link.ptr_eq(&state.link)
                    && state.link.upgrade().is_some()
            });
            if !kept {
                pending.remove(node);
            }
            kept
        });
        let mut changed = entry.peers.len() != before;
        for (node, peer) in wanted {
            if entry.peers.contains_key(node) || peer.link.upgrade().is_none() {
                continue;
            }
            let stop = entry.stop.child_token();
            let (egress, egress_rx) = mpsc::channel(LINK_EGRESS_QUEUE);
            let (work, work_rx) = mpsc::channel(LINK_FEEDBACK_QUEUE);
            tokio::spawn(egress_loop(EgressLoop {
                media: Arc::downgrade(self),
                room: view.room.clone(),
                link: peer.link.clone(),
                room_tag: peer.room_tag,
                egress: egress_rx,
                work: work_rx,
                stop: stop.clone(),
            }));
            entry.peers.insert(
                Arc::clone(node),
                PeerState {
                    room_tag: peer.room_tag,
                    link: peer.link.clone(),
                    outbound: peer.outbound.clone(),
                    egress,
                    work,
                    stop,
                },
            );
            changed = true;
        }
        if changed && let Some(graph) = &entry.graph {
            graph.lock().set_link_targets(
                &entry.channel,
                entry
                    .peers
                    .iter()
                    .map(|(node, peer)| (Arc::clone(node), peer.egress.clone())),
            );
        }
        changed
    }

    fn adopt_graph(entry: &mut RoomEntry, graph: Option<SharedChannelGraph>) {
        entry.graph = graph;
        entry.installed.clear();
        entry.feedback = None;
    }

    fn apply_pending_wants(entry: &mut RoomEntry) {
        let Some(graph) = &entry.graph else {
            return;
        };
        if entry.pending_wants.is_empty() {
            return;
        }
        let mut graph = graph.lock();
        entry.pending_wants.retain(|node, (version, wants)| {
            !graph.apply_link_wants(&entry.channel, node, *version, wants.clone())
        });
    }

    fn open_channel_remote(entry: &mut RoomEntry, guard: &mut ChannelGraphGuard<'_>) -> bool {
        if !guard.channel_remote_installed(&entry.channel) {
            if !guard.install_channel_remote(
                &entry.channel,
                Arc::clone(&entry.local),
                entry.events.clone(),
            ) {
                return false;
            }
            entry.installed.clear();
            guard.set_link_targets(
                &entry.channel,
                entry
                    .peers
                    .iter()
                    .map(|(node, peer)| (Arc::clone(node), peer.egress.clone())),
            );
        }
        guard.set_forward_view(&entry.channel, entry.forward.clone());
        true
    }

    fn reconcile_graph(
        self: &Arc<Self>,
        room: &str,
        entry: &mut RoomEntry,
        remotes: &BTreeMap<String, PeerSnapshot>,
    ) -> Vec<String> {
        let mut installed = Vec::new();
        let Some(graph) = entry.graph.clone() else {
            return installed;
        };
        let mut guard = graph.lock();
        if !Self::open_channel_remote(entry, &mut guard) {
            return installed;
        }
        let feedback = match &entry.feedback {
            Some(feedback) => feedback.clone(),
            None => {
                let (feedback, drain) = LinkFeedback::new();
                tokio::spawn(Self::feedback_loop(
                    Arc::downgrade(self),
                    room.to_owned(),
                    drain,
                    entry.stop.clone(),
                ));
                entry.feedback = Some(feedback.clone());
                feedback
            }
        };
        let ceiling = guard.video_encode_ceiling();
        guard.forget_shadowed_remotes(&entry.channel, |key| {
            remotes.contains_key(key.session_id.as_ref())
        });
        let current = guard.remote_publishers(&entry.channel);
        for (key, _) in &current {
            if !remotes.contains_key(key.session_id.as_ref()) {
                guard.remove_remote_publisher(&entry.channel, key);
                entry.installed.remove(key.session_id.as_ref());
            }
        }
        entry.refused.retain(|conn, _| remotes.contains_key(conn));
        let current: HashSet<&str> = current
            .iter()
            .map(|(key, _)| key.session_id.as_ref())
            .collect();
        for (conn, peer) in remotes {
            let publisher = remote_publisher(peer, ceiling);
            let present = current.contains(conn.as_str());
            if present
                && !entry.installed.contains(conn)
                && guard.remote_publisher_installed(&entry.channel, &publisher)
            {
                entry.installed.insert(conn.clone());
            }
            if entry.installed.contains(conn) && present {
                guard.regrant_remote_publisher(
                    &entry.channel,
                    &publisher.key,
                    publisher.permissions,
                );
                continue;
            }
            if present
                && guard.retarget_remote_publisher(
                    &entry.channel,
                    publisher.clone(),
                    feedback.handle(),
                )
            {
                entry.installed.insert(conn.clone());
                continue;
            }
            if present {
                guard.remove_remote_publisher(&entry.channel, &publisher.key);
            }
            match guard.add_remote_publisher(&entry.channel, publisher, feedback.handle()) {
                Ok(()) => {
                    if let Some(since) = entry.refused.remove(conn) {
                        tracing::info!(
                            event = "voice_link_remote_publisher_installed",
                            room,
                            conn = conn.as_str(),
                            refused_ms =
                                u64::try_from(since.elapsed().as_millis()).unwrap_or(u64::MAX),
                            "a refused remote publisher joined the local SFU graph"
                        );
                    }
                    entry.installed.insert(conn.clone());
                    installed.push(conn.clone());
                }
                Err(refusal) => {
                    if !matches!(refusal, RemoteRefusal::NotSpanned | RemoteRefusal::Local) {
                        entry
                            .refused
                            .entry(conn.clone())
                            .or_insert_with(Instant::now);
                        tracing::warn!(
                            event = "voice_link_remote_publisher_refused",
                            room,
                            conn = conn.as_str(),
                            refusal = ?refusal,
                            "a remote publisher could not join the local SFU graph"
                        );
                    }
                }
            }
        }
        installed
    }

    fn lookup(&self, peer: &Arc<str>, room_tag: u32) -> Option<String> {
        self.tags.lock().get(&(Arc::clone(peer), room_tag)).cloned()
    }

    pub fn datagram(&self, peer: &Arc<str>, header: LinkDatagramHeader, payload: Bytes) {
        let rtx = match header.kind {
            LinkDatagramKind::Media => false,
            LinkDatagramKind::Rtx if header.alternate => true,
            LinkDatagramKind::Rtx | LinkDatagramKind::Rtcp => return,
        };
        let Some(room) = self.lookup(peer, header.room_tag) else {
            return;
        };
        let rooms = self.rooms.lock();
        let Some(entry) = rooms.get(&room) else {
            return;
        };
        let _ = entry.ingress.try_send(Ingress::Media {
            from: Arc::clone(peer),
            packet: payload,
            rtx,
            alternate: header.alternate,
        });
    }

    pub fn keyframe(&self, peer: &Arc<str>, header: LinkKeyframeHeader, bytes: Vec<u8>) {
        let Some(room) = self.lookup(peer, header.room_tag) else {
            return;
        };
        let Ok((stream, packets)) = parse_keyframe_stream(Bytes::from(bytes)) else {
            return;
        };
        if stream.ssrc != header.ssrc || stream.group_id != header.group_id {
            return;
        }
        let rooms = self.rooms.lock();
        let Some(entry) = rooms.get(&room) else {
            return;
        };
        let _ = entry.ingress.try_send(Ingress::Keyframe {
            from: Arc::clone(peer),
            packets,
        });
    }

    pub fn room_message(&self, room: &str, from: &Arc<str>, message: RoomMessage) {
        let mut rooms = self.rooms.lock();
        let Some(entry) = rooms.get_mut(room) else {
            return;
        };
        if let RoomMessage::Wants { version, wants } = message {
            let applied = entry.graph.as_ref().is_some_and(|graph| {
                graph
                    .lock()
                    .apply_link_wants(&entry.channel, from, version, wants.clone())
            });
            if applied {
                entry.pending_wants.remove(from);
            } else if entry
                .pending_wants
                .get(from)
                .is_none_or(|(pending, _)| version > *pending)
            {
                entry
                    .pending_wants
                    .insert(Arc::clone(from), (version, wants));
            }
            return;
        }
        let RoomMessage::Feedback { ssrc, kind } = message else {
            return;
        };
        if let Feedback::Nack(sequences) = kind {
            if let Some(peer) = entry.peers.get(from) {
                let _ = peer.work.try_send(PeerWork::Nack { ssrc, sequences });
            }
            return;
        }
        drop(rooms);
        let Some((graph, channel)) = self.room_graph(room) else {
            return;
        };
        match kind {
            Feedback::Pli | Feedback::Fir => {
                let relay =
                    graph
                        .lock()
                        .relay_remote_keyframe_request(&channel, ssrc, crate::clock::now());
                if let KeyframeRelayDecision::Deliver(rtcp) = relay {
                    rtcp.deliver();
                }
            }
            Feedback::Nack(_) => {}
            Feedback::Remb(bitrate) => {
                let bitrate = u32::try_from(bitrate).unwrap_or(u32::MAX);
                let rtcp = graph.lock().observe_link_remb(
                    &channel,
                    from,
                    ssrc,
                    bitrate,
                    crate::clock::now(),
                );
                if let Some(rtcp) = rtcp {
                    rtcp.deliver();
                }
            }
        }
    }

    pub fn egress_budget_bps(&self) -> u64 {
        self.budget.get().map_or(
            crate::sfu::egress_budget::EGRESS_BPS_MAX_DEFAULT,
            |budget| budget.budget_bps(),
        )
    }

    pub fn link_load(&self, room: &str) -> LinkLoad {
        self.egress.load(room, crate::clock::now())
    }

    pub fn link_headroom(&self, room: &str) -> bool {
        self.link_load(room).admits_link(self.egress_budget_bps())
    }

    pub(crate) fn room_graph(&self, room: &str) -> Option<(SharedChannelGraph, Arc<str>)> {
        let channel_id = {
            let rooms = self.rooms.lock();
            let entry = rooms.get(room)?;
            if let Some(graph) = entry.graph.as_ref().filter(|graph| !graph.retired()) {
                return Some((Arc::clone(graph), Arc::clone(&entry.channel)));
            }
            entry.channel_id
        };
        let opened = self.graph(channel_id).filter(|graph| !graph.retired());
        let mut rooms = self.rooms.lock();
        let entry = rooms
            .get_mut(room)
            .filter(|entry| entry.channel_id == channel_id)?;
        if entry.graph.as_ref().is_some_and(|graph| graph.retired()) {
            Self::adopt_graph(entry, None);
        }
        let opened = opened?;
        if entry.graph.is_none() {
            Self::adopt_graph(entry, Some(Arc::clone(&opened)));
            Self::open_channel_remote(entry, &mut opened.lock());
            Self::apply_pending_wants(entry);
        }
        Some((entry.graph.clone()?, Arc::clone(&entry.channel)))
    }

    fn outbound(&self, room: &str, node: &str) -> Option<super::link::RoomOutbound> {
        let rooms = self.rooms.lock();
        rooms
            .get(room)?
            .peers
            .get(node)
            .map(|peer| peer.outbound.clone())
    }

    fn link_nack(&self, room: &str, from: &Arc<str>, ssrc: u32, lost: Vec<u16>) {
        if lost.is_empty() {
            return;
        }
        if let Some(outbound) = self.outbound(room, from) {
            outbound.send(RoomMessage::Feedback {
                ssrc,
                kind: Feedback::Nack(lost),
            });
        }
    }

    async fn ingress_loop(
        this: Weak<Self>,
        room: String,
        mut ingress: mpsc::Receiver<Ingress>,
        stop: CancellationToken,
    ) {
        let mut link = LinkIngress::new();
        let mut loss: HashMap<(Arc<str>, u32), LinkLossDetector> = HashMap::new();
        let mut pruned = crate::clock::now();
        loop {
            let item = tokio::select! {
                () = stop.cancelled() => return,
                index = link.mic_ready() => {
                    let Some(media) = this.upgrade() else { return; };
                    if let Some((graph, channel)) = media.room_graph(&room) {
                        link.drain_mic(&graph, &channel, index).await;
                    } else {
                        link = LinkIngress::new();
                    }
                    continue;
                }
                item = ingress.recv() => match item {
                    Some(item) => item,
                    None => return,
                },
            };
            let Some(media) = this.upgrade() else {
                return;
            };
            let Some((graph, channel)) = media.room_graph(&room) else {
                continue;
            };
            let now = crate::clock::now();
            if now.saturating_duration_since(pruned) >= LINK_STATE_PRUNE_INTERVAL {
                pruned = now;
                prune_link_loss(&mut loss, &graph, &channel);
            }
            match item {
                Ingress::Media {
                    from,
                    packet,
                    rtx,
                    alternate,
                } => {
                    if alternate {
                        link.alternate(&graph, &channel, packet, rtx).await;
                        continue;
                    }
                    if packet.len() >= 12 {
                        let sequence = u16::from_be_bytes([packet[2], packet[3]]);
                        let ssrc =
                            u32::from_be_bytes([packet[8], packet[9], packet[10], packet[11]]);
                        let video = graph
                            .lock()
                            .remote_source_for_ssrc(&channel, ssrc)
                            .is_some_and(TrackSource::is_video);
                        if video {
                            let lost = loss
                                .entry((Arc::clone(&from), ssrc))
                                .or_default()
                                .observe(sequence, crate::clock::now());
                            media.link_nack(&room, &from, ssrc, lost);
                        }
                    }
                    link.media(&graph, &channel, &from, packet).await;
                }
                Ingress::Keyframe { from, packets } => {
                    if let Some(first) = packets.first().filter(|packet| packet.len() >= 12) {
                        let ssrc = u32::from_be_bytes([first[8], first[9], first[10], first[11]]);
                        let detector = loss.entry((Arc::clone(&from), ssrc)).or_default();
                        let now = crate::clock::now();
                        let mut lost = Vec::new();
                        for packet in &packets {
                            if packet.len() >= 12 {
                                lost.extend(
                                    detector
                                        .observe(u16::from_be_bytes([packet[2], packet[3]]), now),
                                );
                            }
                        }
                        media.link_nack(&room, &from, ssrc, lost);
                    }
                    link.keyframe(&graph, &channel, &from, packets).await;
                }
            }
        }
    }

    async fn event_loop(
        this: Weak<Self>,
        room: String,
        mut events: mpsc::Receiver<LinkEvent>,
        stop: CancellationToken,
    ) {
        loop {
            let event = tokio::select! {
                () = stop.cancelled() => return,
                event = events.recv() => match event {
                    Some(event) => event,
                    None => return,
                },
            };
            let Some(media) = this.upgrade() else {
                return;
            };
            let Some(host) = media.speaking.get().and_then(Weak::upgrade) else {
                continue;
            };
            match event {
                LinkEvent::Speaking {
                    conn,
                    ssrc,
                    flags,
                    class,
                } => host.speaking(&room, &conn, ssrc, flags, class),
                LinkEvent::Installed { conn } => host.installed(&room, vec![conn]),
            }
        }
    }

    async fn feedback_loop(
        this: Weak<Self>,
        room: String,
        mut drain: LinkFeedbackDrain,
        stop: CancellationToken,
    ) {
        let mut keyframes = LinkKeyframeRequests::new();
        let mut rembs = LinkRembs::new();
        let mut scratch = RtcpFeedbackScratch::default();
        let mut pruned = crate::clock::now();
        loop {
            let woke = tokio::select! {
                () = stop.cancelled() => return,
                woke = drain.wait() => woke,
            };
            if !woke {
                return;
            }
            let Some(media) = this.upgrade() else {
                return;
            };
            let Some((graph, channel)) = media.room_graph(&room) else {
                continue;
            };
            let now = crate::clock::now();
            if now.saturating_duration_since(pruned) >= LINK_STATE_PRUNE_INTERVAL {
                pruned = now;
                keyframes.prune(now);
                rembs.prune(now);
            }
            for datagram in drain.take_rtcp() {
                let mut requests: Vec<(u32, Feedback)> = Vec::new();
                let mut keyframe_asks: Vec<(u32, bool)> = Vec::new();
                let _ = visit_feedback_with_transport_cc(&datagram, &mut scratch, |visit| {
                    let RtcpFeedbackVisit::Feedback(feedback) = visit else {
                        return;
                    };
                    match feedback {
                        RtcpFeedbackRef::Pli { media_ssrc, .. } => {
                            keyframe_asks.push((media_ssrc, false));
                        }
                        RtcpFeedbackRef::Fir { entries, .. } => {
                            for entry in entries {
                                if entry.media_ssrc != 0 {
                                    keyframe_asks.push((entry.media_ssrc, true));
                                }
                            }
                        }
                        RtcpFeedbackRef::Nack {
                            media_ssrc, lost, ..
                        } if !lost.is_empty() => {
                            requests.push((media_ssrc, Feedback::Nack(lost.to_vec())));
                        }
                        RtcpFeedbackRef::Remb {
                            sender_ssrc,
                            media_ssrc,
                            bitrate_bps,
                        } if bitrate_bps > 0 => {
                            if let Some(aggregate) =
                                rembs.observe(media_ssrc, sender_ssrc, bitrate_bps, now)
                            {
                                requests.push((media_ssrc, Feedback::Remb(u64::from(aggregate))));
                            }
                        }
                        _ => {}
                    }
                });
                for (ssrc, full) in keyframe_asks {
                    if graph
                        .lock()
                        .defers_remote_keyframe_request(&channel, ssrc, now)
                    {
                        continue;
                    }
                    let r = keyframes.request(ssrc, full, now);
                    if let Some(RoomMessage::Feedback { ssrc, kind }) = r {
                        requests.push((ssrc, kind));
                    }
                }
                for (ssrc, kind) in requests {
                    let owner = graph.lock().remote_feedback_node_for_ssrc(&channel, ssrc);
                    let Some(node) = owner else {
                        continue;
                    };
                    if let Some(outbound) = media.outbound(&room, &node) {
                        outbound.send(RoomMessage::Feedback { ssrc, kind });
                    }
                }
            }
        }
    }
}

struct EgressLoop {
    media: Weak<LinkMedia>,
    room: String,
    link: Weak<LinkConnection>,
    room_tag: u32,
    egress: mpsc::Receiver<LinkEgress>,
    work: mpsc::Receiver<PeerWork>,
    stop: CancellationToken,
}

struct KeyframeSent {
    id: u64,
    packets: Option<Vec<Bytes>>,
}

#[derive(Debug)]
struct ReliableKeyframe {
    id: u64,
    ssrc: u32,
    sequences: Vec<u16>,
    covered_until: Option<Instant>,
}

pub const LINK_RETRANSMIT_SPACING_MIN: Duration = Duration::from_millis(10);

struct LinkSender {
    congestion: Option<LinkCongestion>,
    history: NackRouter,
    resent: HashMap<(u32, u16), Instant>,
    reliable: VecDeque<ReliableKeyframe>,
    next_keyframe: u64,
    window_start: Instant,
    sent_bytes: u64,
    sent_packets: u32,
    nacked: u32,
    pruned: Instant,
}

impl LinkSender {
    fn new(now: Instant) -> Self {
        Self {
            congestion: None,
            history: NackRouter::new(),
            resent: HashMap::new(),
            reliable: VecDeque::new(),
            next_keyframe: 0,
            window_start: now,
            sent_bytes: 0,
            sent_packets: 0,
            nacked: 0,
            pruned: now,
        }
    }

    fn prune(&mut self, now: Instant) {
        if now.saturating_duration_since(self.pruned) < LINK_STATE_PRUNE_INTERVAL {
            return;
        }
        self.pruned = now;
        self.history.prune(now);
        self.resent.retain(|_, at| {
            now.saturating_duration_since(*at) < super::feedback::RETRANSMIT_WINDOW
        });
    }

    fn prune_reliable(&mut self, now: Instant) {
        self.reliable
            .retain(|sent| sent.covered_until.is_none_or(|until| now < until));
    }

    fn reliable_sent(&mut self, ssrc: u32, packets: &[Bytes], now: Instant) -> u64 {
        self.prune_reliable(now);
        if self.reliable.len() >= LINK_RELIABLE_KEYFRAMES_MAX {
            let evicted = self
                .reliable
                .iter()
                .enumerate()
                .filter_map(|(index, sent)| sent.covered_until.map(|until| (until, index)))
                .min()
                .map_or(0, |(_, index)| index);
            self.reliable.remove(evicted);
        }
        self.next_keyframe = self.next_keyframe.wrapping_add(1);
        let id = self.next_keyframe;
        self.reliable.push_back(ReliableKeyframe {
            id,
            ssrc,
            sequences: packets
                .iter()
                .filter(|packet| packet.len() >= 4)
                .map(|packet| u16::from_be_bytes([packet[2], packet[3]]))
                .collect(),
            covered_until: None,
        });
        assert!(self.reliable.len() <= LINK_RELIABLE_KEYFRAMES_MAX);
        id
    }

    fn reliable_landed(&mut self, id: u64, landed: bool, now: Instant, margin: Duration) {
        self.prune_reliable(now);
        let Some(index) = self.reliable.iter().position(|sent| sent.id == id) else {
            return;
        };
        if landed {
            self.reliable[index].covered_until = Some(now + margin);
        } else {
            self.reliable.remove(index);
        }
    }

    fn screen_nack(&mut self, ssrc: u32, sequences: &[u16], now: Instant) -> Vec<u16> {
        self.prune_reliable(now);
        let uncovered: Vec<u16> = sequences
            .iter()
            .copied()
            .filter(|sequence| {
                !self
                    .reliable
                    .iter()
                    .any(|sent| sent.ssrc == ssrc && sent.sequences.contains(sequence))
            })
            .collect();
        self.nacked = self
            .nacked
            .saturating_add(u32::try_from(uncovered.len()).unwrap_or(u32::MAX));
        uncovered
    }

    fn roll(&mut self, now: Instant) -> Option<u64> {
        self.prune_reliable(now);
        let elapsed = now.saturating_duration_since(self.window_start);
        if elapsed < LINK_CONGESTION_WINDOW {
            return None;
        }
        let millis = u64::try_from(elapsed.as_millis().max(1)).unwrap_or(u64::MAX);
        let bps = self.sent_bytes.saturating_mul(8_000) / millis;
        if let Some(congestion) = self.congestion.as_mut() {
            congestion.observe_throughput(u32::try_from(bps).unwrap_or(u32::MAX));
            let fraction = if self.sent_packets == 0 {
                0
            } else {
                u8::try_from(
                    (u64::from(self.nacked.min(self.sent_packets)) * 255)
                        / u64::from(self.sent_packets),
                )
                .unwrap_or(u8::MAX)
            };
            congestion.observe_loss(fraction);
        }
        self.window_start = now;
        self.sent_bytes = 0;
        self.sent_packets = 0;
        self.nacked = 0;
        Some(bps)
    }
}

struct KeyframeSends {
    permits: Arc<Semaphore>,
    sent: mpsc::Sender<KeyframeSent>,
    queued: VecDeque<QueuedKeyframe>,
}

struct QueuedKeyframe {
    id: u64,
    header: LinkKeyframeHeader,
    body: Bytes,
    packets: Vec<Bytes>,
}

impl KeyframeSends {
    fn start(
        &self,
        link: &Arc<LinkConnection>,
        permit: OwnedSemaphorePermit,
        keyframe: QueuedKeyframe,
    ) {
        let QueuedKeyframe {
            id,
            header,
            body,
            packets,
        } = keyframe;
        let link = Arc::clone(link);
        let sent = self.sent.clone();
        tokio::spawn(async move {
            let landed = link.deliver_keyframe(header, &body).await.is_ok();
            drop(permit);
            let packets = (!landed).then_some(packets);
            let _ = sent.send(KeyframeSent { id, packets }).await;
        });
    }

    fn supersede(&mut self, ssrc: u32) -> Vec<u64> {
        let mut superseded = Vec::new();
        self.queued.retain(|queued| {
            let stale = queued.header.ssrc == ssrc;
            if stale {
                superseded.push(queued.id);
            }
            !stale
        });
        superseded
    }

    fn start_queued(&mut self, link: &Arc<LinkConnection>) {
        while !self.queued.is_empty() {
            let Ok(permit) = Arc::clone(&self.permits).try_acquire_owned() else {
                return;
            };
            let keyframe = self
                .queued
                .pop_front()
                .expect("checked above that one is queued");
            self.start(link, permit, keyframe);
        }
    }
}

async fn egress_loop(task: EgressLoop) {
    let media = task.media.clone();
    let room = task.room.clone();
    let peer = task.link.upgrade().map(|link| Arc::clone(link.peer()));
    run_egress(task).await;
    if let (Some(media), Some(peer)) = (media.upgrade(), peer) {
        media.egress.forget(&room, &peer);
    }
}

async fn run_egress(mut task: EgressLoop) {
    let (sent, mut landed) = mpsc::channel(LINK_KEYFRAME_SENDS_MAX);
    let mut keyframe_sends = KeyframeSends {
        permits: Arc::new(Semaphore::new(LINK_KEYFRAME_SENDS_MAX)),
        sent,
        queued: VecDeque::new(),
    };
    let mut sender = LinkSender::new(crate::clock::now());
    loop {
        tokio::select! {
            () = task.stop.cancelled() => return,
            item = task.egress.recv() => {
                let Some(item) = item else { return };
                let Some(link) = task.link.upgrade() else { return };
                send_egress(&mut task, &link, &mut sender, &mut keyframe_sends, item);
            }
            work = task.work.recv() => {
                let Some(PeerWork::Nack { ssrc, sequences }) = work else { return };
                let Some(link) = task.link.upgrade() else { return };
                answer_nack(&task, &link, &mut sender, ssrc, &sequences);
            }
            done = landed.recv() => {
                let Some(KeyframeSent { id, packets }) = done else { return };
                let Some(link) = task.link.upgrade() else { return };
                let margin = link.connection().rtt().max(LINK_RETRANSMIT_SPACING_MIN);
                sender.reliable_landed(id, packets.is_none(), crate::clock::now(), margin);
                for packet in packets.iter().flatten() {
                    let _ = link.send_media(task.room_tag, LinkDatagramKind::Media, false, packet);
                }
                keyframe_sends.start_queued(&link);
            }
        }
    }
}

fn budget_bps(task: &EgressLoop) -> u64 {
    task.media
        .upgrade()
        .map_or(crate::sfu::egress_budget::EGRESS_BPS_MAX_DEFAULT, |media| {
            media.egress_budget_bps()
        })
}

fn send_egress(
    task: &mut EgressLoop,
    link: &Arc<LinkConnection>,
    sender: &mut LinkSender,
    keyframe_sends: &mut KeyframeSends,
    item: LinkEgress,
) {
    let now = crate::clock::now();
    sender.prune(now);
    if sender.congestion.is_none() {
        sender.congestion = Some(LinkCongestion::new(budget_bps(task), now));
    }
    if let Some(bps) = sender.roll(now)
        && let Some(media) = task.media.upgrade()
    {
        media.egress.report(&task.room, link.peer(), bps, now);
    }
    match item {
        LinkEgress::Media {
            ssrc,
            sequence,
            packet,
            sheddable,
        } => {
            let admitted = sender
                .congestion
                .as_mut()
                .is_none_or(|congestion| congestion.try_send(packet.len(), now));
            if !admitted && sheddable {
                return;
            }
            sender.history.record(ssrc, sequence, packet.clone(), now);
            sender.sent_bytes = sender.sent_bytes.saturating_add(packet.len() as u64);
            sender.sent_packets = sender.sent_packets.saturating_add(1);
            let _ = link.send_media(task.room_tag, LinkDatagramKind::Media, false, &packet);
        }
        LinkEgress::Recovered {
            ssrc,
            sequence,
            packet,
        } => {
            if sender.history.holds(ssrc, sequence, now) {
                return;
            }
            if let Some(congestion) = sender.congestion.as_mut() {
                let _ = congestion.try_send(packet.len(), now);
            }
            sender.history.record(ssrc, sequence, packet.clone(), now);
            sender.sent_bytes = sender.sent_bytes.saturating_add(packet.len() as u64);
            sender.sent_packets = sender.sent_packets.saturating_add(1);
            let _ = link.send_media(task.room_tag, LinkDatagramKind::Media, false, &packet);
        }
        LinkEgress::Alternate { rtx, packet } => {
            if let Some(congestion) = sender.congestion.as_mut() {
                let _ = congestion.try_send(packet.len(), now);
            }
            sender.sent_bytes = sender.sent_bytes.saturating_add(packet.len() as u64);
            sender.sent_packets = sender.sent_packets.saturating_add(1);
            let kind = if rtx {
                LinkDatagramKind::Rtx
            } else {
                LinkDatagramKind::Media
            };
            let _ = link.send_media(task.room_tag, kind, true, &packet);
        }
        LinkEgress::Keyframe {
            ssrc,
            group_id,
            packets,
        } => {
            for packet in &packets {
                if packet.len() >= 4 {
                    let sequence = u16::from_be_bytes([packet[2], packet[3]]);
                    sender.history.record(ssrc, sequence, packet.clone(), now);
                }
                sender.sent_bytes = sender.sent_bytes.saturating_add(packet.len() as u64);
                sender.sent_packets = sender.sent_packets.saturating_add(1);
            }
            if let Some(congestion) = sender.congestion.as_mut() {
                let bytes: usize = packets.iter().map(Bytes::len).sum();
                let _ = congestion.try_send(bytes, now);
            }
            for superseded in keyframe_sends.supersede(ssrc) {
                sender.reliable_landed(superseded, false, now, Duration::ZERO);
            }
            let permit = Arc::clone(&keyframe_sends.permits).try_acquire_owned().ok();
            if permit.is_none() && keyframe_sends.queued.len() >= LINK_KEYFRAMES_QUEUED_MAX {
                tracing::warn!(
                    event = "voice_link_keyframe_unreliable",
                    room = task.room.as_str(),
                    ssrc,
                    "a keyframe found every link keyframe stream busy and its queue full and went as datagrams"
                );
                for packet in &packets {
                    let _ = link.send_media(task.room_tag, LinkDatagramKind::Media, false, packet);
                }
                return;
            }
            let keyframe = QueuedKeyframe {
                id: sender.reliable_sent(ssrc, &packets, now),
                header: LinkKeyframeHeader {
                    room_tag: task.room_tag,
                    ssrc,
                    group_id,
                },
                body: keyframe_body(ssrc, group_id, &packets),
                packets,
            };
            match permit {
                Some(permit) => keyframe_sends.start(link, permit, keyframe),
                None => keyframe_sends.queued.push_back(keyframe),
            }
        }
    }
}

fn answer_nack(
    task: &EgressLoop,
    link: &Arc<LinkConnection>,
    sender: &mut LinkSender,
    ssrc: u32,
    sequences: &[u16],
) {
    let now = crate::clock::now();
    let sequences = sender.screen_nack(ssrc, sequences, now);
    if sequences.is_empty() {
        return;
    }
    let spacing = link.connection().rtt().max(LINK_RETRANSMIT_SPACING_MIN);
    sender
        .resent
        .retain(|_, at| now.saturating_duration_since(*at) < super::feedback::RETRANSMIT_WINDOW);
    let fresh: Vec<u16> = sequences
        .iter()
        .copied()
        .filter(|sequence| {
            sender
                .resent
                .get(&(ssrc, *sequence))
                .is_none_or(|at| now.saturating_duration_since(*at) >= spacing)
        })
        .collect();
    if fresh.is_empty() {
        return;
    }
    let plan = sender.history.answer(ssrc, &fresh, now);
    for packet in &plan.answered {
        if packet.len() >= 4 {
            let sequence = u16::from_be_bytes([packet[2], packet[3]]);
            sender.resent.insert((ssrc, sequence), now);
        }
        let _ = link.send_media(task.room_tag, LinkDatagramKind::Media, false, packet);
    }
    let Some(RoomMessage::Feedback {
        kind: Feedback::Nack(missing),
        ..
    }) = plan.relay
    else {
        return;
    };
    let Some(media) = task.media.upgrade() else {
        return;
    };
    let Some((graph, channel)) = media.room_graph(&task.room) else {
        return;
    };
    let relay = graph.lock().relay_link_nack(&channel, ssrc, &missing);
    if let Some(rtcp) = relay {
        rtcp.deliver();
    }
}
