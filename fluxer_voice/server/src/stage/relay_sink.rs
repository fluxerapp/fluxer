// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::{Arc, Weak};
use std::time::{Duration, Instant};

use bytes::Bytes;
use fluxer_voice_protocol::link::room::{Feedback, LINK_ROOM_WANTS_MAX, RoomMessage};
use fluxer_voice_protocol::link::snapshot::LinkWant;
use fluxer_voice_protocol::link::stage::StageSpeaker;
use fluxer_voice_protocol::signalling::VoiceMediaSource;

use crate::migrate::feedback::{
    LinkKeyframeRequests, LinkRembs, NackRouter, RETRANSMIT_PACKETS_MAX, RETRANSMIT_WINDOW,
};
use crate::migrate::link::LinkConnection;
use crate::migrate::link_egress::LinkCongestion;
use crate::migrate::link_media::{LINK_RETRANSMIT_SPACING_MIN, layer_quality};
use crate::migrate::mesh::merge_want;

const RTP_HEADER_BYTES: usize = 12;

#[derive(Clone, Debug, Eq, PartialEq)]
struct VideoLayer {
    media_ssrc: u32,
    source: VoiceMediaSource,
    quality: u8,
}

#[derive(Clone, Debug, Eq, PartialEq)]
struct RelayLayer {
    conn: Arc<str>,
    video: Option<VideoLayer>,
}

impl RelayLayer {
    fn media_ssrc(&self, ssrc: u32) -> u32 {
        self.video.as_ref().map_or(ssrc, |video| video.media_ssrc)
    }
}

struct Downlink {
    room_tag: u32,
    link: Weak<LinkConnection>,
    history: NackRouter,
    congestion: LinkCongestion,
    version: u64,
    wants: BTreeMap<u32, LinkWant>,
    sent_version: u64,
    sent: Vec<LinkWant>,
    bytes: u64,
    highest: HashMap<u32, u16>,
    recent: HashMap<(u32, u16), Instant>,
}

impl Downlink {
    fn spacing(&self) -> Duration {
        self.link
            .upgrade()
            .map_or(LINK_RETRANSMIT_SPACING_MIN, |link| {
                link.connection().rtt().max(LINK_RETRANSMIT_SPACING_MIN)
            })
    }

    fn resent(&mut self, ssrc: u32, sequence: u16, now: Instant) {
        if self.recent.len() < RETRANSMIT_PACKETS_MAX {
            self.recent.insert((ssrc, sequence), now);
        }
    }

    fn forget_departed(&mut self, layers: &HashMap<u32, RelayLayer>) {
        self.history.retain(|ssrc| layers.contains_key(&ssrc));
        self.highest.retain(|ssrc, _| layers.contains_key(ssrc));
        self.recent.retain(|(ssrc, _), _| layers.contains_key(ssrc));
    }

    fn prune(&mut self, now: Instant) {
        self.history.prune(now);
        self.recent
            .retain(|_, at| now.saturating_duration_since(*at) < RETRANSMIT_WINDOW);
        let history = &self.history;
        self.highest.retain(|ssrc, _| history.tracks(*ssrc));
    }

    fn sent(&mut self, ssrc: u32, sequence: u16, now: Instant) {
        match self.highest.get(&ssrc) {
            Some(highest) if sequence.wrapping_sub(*highest) >= 0x8000 => {
                self.resent(ssrc, sequence, now);
            }
            _ => {
                self.highest.insert(ssrc, sequence);
            }
        }
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub enum RembSender {
    Local,
    Peer(Arc<str>),
}

pub struct RelayTarget {
    pub peer: Arc<str>,
    pub link: Weak<LinkConnection>,
    pub room_tag: u32,
}

#[derive(Default)]
pub struct Routed {
    pub targets: Vec<RelayTarget>,
    pub moved: Option<Arc<str>>,
}

#[derive(Default)]
pub struct NackAnswer {
    pub target: Option<RelayTarget>,
    pub answered: Vec<Bytes>,
    pub upstream: Option<(Arc<str>, Vec<u16>)>,
}

type SourceLayers = HashMap<(Arc<str>, VoiceMediaSource), Vec<(u32, u8)>>;

#[derive(Default)]
pub struct RelaySink {
    layers: HashMap<u32, RelayLayer>,
    sources: SourceLayers,
    forward: Option<HashSet<String>>,
    links: BTreeMap<Arc<str>, Downlink>,
    retired: BTreeMap<Arc<str>, Downlink>,
    upstream: HashMap<u32, Arc<str>>,
    keyframes: LinkKeyframeRequests,
    rembs: LinkRembs<RembSender>,
    relayed: u64,
}

fn rtp_ids(packet: &[u8]) -> Option<(u32, u16)> {
    if packet.len() < RTP_HEADER_BYTES {
        return None;
    }
    let sequence = u16::from_be_bytes([packet[2], packet[3]]);
    let ssrc = u32::from_be_bytes([packet[8], packet[9], packet[10], packet[11]]);
    Some((ssrc, sequence))
}

fn allowed(forward: Option<&HashSet<String>>, layer: &RelayLayer, down: &Downlink) -> bool {
    match &layer.video {
        None => forward.is_none_or(|forward| forward.contains(layer.conn.as_ref())),
        Some(video) => down.wants.contains_key(&video.media_ssrc),
    }
}

fn sheddable(sources: &SourceLayers, layer: &RelayLayer, down: &Downlink) -> bool {
    let Some(video) = layer.video.as_ref() else {
        return false;
    };
    let Some(qualities) = sources.get(&(Arc::clone(&layer.conn), video.source)) else {
        return false;
    };
    let floor = qualities
        .iter()
        .filter(|(ssrc, _)| down.wants.contains_key(ssrc))
        .map(|(_, quality)| *quality)
        .min()
        .or_else(|| qualities.iter().map(|(_, quality)| *quality).min());
    floor.is_some_and(|floor| video.quality > floor)
}

fn learn(upstream: &mut HashMap<u32, Arc<str>>, media_ssrc: u32, from: &Arc<str>) -> bool {
    match upstream.get(&media_ssrc) {
        Some(known) if known == from => false,
        _ => {
            upstream.insert(media_ssrc, Arc::clone(from));
            true
        }
    }
}

impl RelaySink {
    pub fn new() -> Self {
        Self::default()
    }

    pub const fn relayed(&self) -> u64 {
        self.relayed
    }

    pub fn is_remote(&self, ssrc: u32) -> bool {
        self.layers.contains_key(&ssrc)
    }

    pub fn conn_of(&self, ssrc: u32) -> Option<&Arc<str>> {
        self.layers.get(&ssrc).map(|layer| &layer.conn)
    }

    pub fn upstream(&self, ssrc: u32) -> Option<&Arc<str>> {
        let media = self
            .layers
            .get(&ssrc)
            .map_or(ssrc, |layer| layer.media_ssrc(ssrc));
        self.upstream.get(&media)
    }

    pub fn set_speakers<'a>(
        &mut self,
        speakers: impl IntoIterator<Item = (&'a StageSpeaker, Option<Arc<str>>)>,
    ) {
        let previous = std::mem::take(&mut self.layers);
        self.sources.clear();
        let mut upstream = HashMap::new();
        for (speaker, direction) in speakers {
            let conn: Arc<str> = Arc::from(speaker.conn.as_str());
            for audio in [
                speaker.assignment.audio_ssrc,
                speaker.assignment.screen_audio_ssrc,
            ] {
                self.layers.insert(
                    audio,
                    RelayLayer {
                        conn: Arc::clone(&conn),
                        video: None,
                    },
                );
            }
            for source in VoiceMediaSource::ALL {
                let layers: Vec<_> = speaker
                    .assignment
                    .video
                    .iter()
                    .filter(|layer| layer.source == *source)
                    .collect();
                let mut qualities = Vec::with_capacity(layers.len());
                for (index, layer) in layers.iter().enumerate() {
                    let quality = layer_quality(&layer.rid, index, layers.len());
                    qualities.push((layer.ssrc, quality));
                    for ssrc in [layer.ssrc, layer.rtx_ssrc] {
                        self.layers.insert(
                            ssrc,
                            RelayLayer {
                                conn: Arc::clone(&conn),
                                video: Some(VideoLayer {
                                    media_ssrc: layer.ssrc,
                                    source: *source,
                                    quality,
                                }),
                            },
                        );
                    }
                }
                if !qualities.is_empty() {
                    self.sources.insert((Arc::clone(&conn), *source), qualities);
                }
            }
            for ssrc in speaker.assignment.ssrcs() {
                let media = self
                    .layers
                    .get(&ssrc)
                    .map_or(ssrc, |layer| layer.media_ssrc(ssrc));
                let known = self.upstream.get(&media).cloned();
                if let Some(peer) = known.or_else(|| direction.clone()) {
                    upstream.insert(media, peer);
                }
            }
        }
        self.upstream = upstream;
        for (ssrc, layer) in &previous {
            if self.layers.contains_key(ssrc) {
                continue;
            }
            let media = layer.media_ssrc(*ssrc);
            if !self.layers.contains_key(&media) {
                self.keyframes.forget(media);
                self.rembs.forget(media);
            }
        }
        let layers = &self.layers;
        for down in self.links.values_mut().chain(self.retired.values_mut()) {
            down.forget_departed(layers);
        }
    }

    pub fn set_forward(&mut self, forward: Option<HashSet<String>>) {
        self.forward = forward;
    }

    pub fn link(
        &mut self,
        peer: &Arc<str>,
        room_tag: u32,
        link: Weak<LinkConnection>,
        budget_bps: u64,
        now: Instant,
    ) {
        if self
            .links
            .get(peer)
            .is_some_and(|down| down.room_tag == room_tag && down.link.ptr_eq(&link))
        {
            return;
        }
        let sent_version = match self.retired.remove(peer) {
            Some(down) if down.room_tag == room_tag && down.link.ptr_eq(&link) => {
                self.links.insert(Arc::clone(peer), down);
                return;
            }
            retired => retired.map_or(0, |down| down.sent_version),
        };
        self.links.insert(
            Arc::clone(peer),
            Downlink {
                room_tag,
                link,
                history: NackRouter::new(),
                congestion: LinkCongestion::new(budget_bps, now),
                version: 0,
                wants: BTreeMap::new(),
                sent_version,
                sent: Vec::new(),
                bytes: 0,
                highest: HashMap::new(),
                recent: HashMap::new(),
            },
        );
    }

    pub fn retire(&mut self, peer: &str) -> Option<u64> {
        let (peer, mut down) = self.links.remove_entry(peer)?;
        self.departed(&peer);
        down.sent_version += 1;
        down.sent.clear();
        let version = down.sent_version;
        self.retired.insert(peer, down);
        Some(version)
    }

    pub fn unlink(&mut self, peer: &str) {
        self.links.remove(peer);
        self.retired.remove(peer);
        self.departed(peer);
    }

    fn departed(&mut self, peer: &str) {
        self.upstream
            .retain(|_, upstream| upstream.as_ref() != peer);
        self.rembs.forget_sender(&RembSender::Peer(Arc::from(peer)));
    }

    pub fn linked(&self) -> impl Iterator<Item = &Arc<str>> {
        self.links.keys()
    }

    pub fn take_bytes(&mut self) -> u64 {
        self.links
            .values_mut()
            .map(|down| std::mem::take(&mut down.bytes))
            .sum()
    }

    pub fn apply_wants(&mut self, from: &str, version: u64, wants: Vec<LinkWant>) -> bool {
        let Some(down) = self.links.get_mut(from) else {
            return false;
        };
        if version <= down.version {
            return false;
        }
        down.version = version;
        down.wants = wants.into_iter().map(|want| (want.ssrc, want)).collect();
        true
    }

    pub fn route(&mut self, from: &Arc<str>, packet: &Bytes, now: Instant, routed: &mut Routed) {
        routed.targets.clear();
        routed.moved = None;
        let Some((ssrc, sequence)) = rtp_ids(packet) else {
            return;
        };
        if !self.links.contains_key(from) {
            return;
        }
        let Some(layer) = self.layers.get(&ssrc) else {
            return;
        };
        if learn(&mut self.upstream, layer.media_ssrc(ssrc), from) {
            routed.moved = Some(Arc::clone(&layer.conn));
        }
        for (peer, down) in &mut self.links {
            if peer == from || !allowed(self.forward.as_ref(), layer, down) {
                continue;
            }
            if down.history.holds(ssrc, sequence, now) {
                continue;
            }
            let admitted = down.congestion.try_send(packet.len(), now);
            if !admitted && sheddable(&self.sources, layer, down) {
                continue;
            }
            down.history.record(ssrc, sequence, packet.clone(), now);
            down.sent(ssrc, sequence, now);
            down.bytes = down.bytes.saturating_add(packet.len() as u64);
            self.relayed = self.relayed.saturating_add(1);
            routed.targets.push(RelayTarget {
                peer: Arc::clone(peer),
                link: down.link.clone(),
                room_tag: down.room_tag,
            });
        }
    }

    pub fn route_keyframe(
        &mut self,
        from: &Arc<str>,
        ssrc: u32,
        packets: &[Bytes],
        now: Instant,
        routed: &mut Routed,
    ) {
        routed.targets.clear();
        routed.moved = None;
        if !self.links.contains_key(from) {
            return;
        }
        let Some(layer) = self.layers.get(&ssrc) else {
            return;
        };
        if layer.video.is_none() {
            return;
        }
        let media_ssrc = layer.media_ssrc(ssrc);
        if learn(&mut self.upstream, media_ssrc, from) {
            routed.moved = Some(Arc::clone(&layer.conn));
        }
        self.keyframes.keyframe_arrived(media_ssrc);
        let bytes: usize = packets.iter().map(Bytes::len).sum();
        for (peer, down) in &mut self.links {
            if peer == from || !allowed(self.forward.as_ref(), layer, down) {
                continue;
            }
            let _ = down.congestion.try_send(bytes, now);
            for packet in packets {
                if let Some((packet_ssrc, sequence)) = rtp_ids(packet) {
                    down.history
                        .record(packet_ssrc, sequence, packet.clone(), now);
                }
            }
            down.bytes = down.bytes.saturating_add(bytes as u64);
            self.relayed = self.relayed.saturating_add(packets.len() as u64);
            routed.targets.push(RelayTarget {
                peer: Arc::clone(peer),
                link: down.link.clone(),
                room_tag: down.room_tag,
            });
        }
    }

    pub fn answer_nack(
        &mut self,
        to: &str,
        ssrc: u32,
        sequences: &[u16],
        now: Instant,
    ) -> NackAnswer {
        let upstream = self.upstream(ssrc).cloned();
        let Some((peer, down)) = self.links.iter_mut().find(|(peer, _)| peer.as_ref() == to) else {
            return NackAnswer::default();
        };
        let spacing = down.spacing();
        let fresh: Vec<u16> = sequences
            .iter()
            .copied()
            .filter(|sequence| {
                down.recent
                    .get(&(ssrc, *sequence))
                    .is_none_or(|at| now.saturating_duration_since(*at) >= spacing)
            })
            .collect();
        let plan = down.history.answer(ssrc, &fresh, now);
        let target = Some(RelayTarget {
            peer: Arc::clone(peer),
            link: down.link.clone(),
            room_tag: down.room_tag,
        });
        for packet in &plan.answered {
            down.bytes = down.bytes.saturating_add(packet.len() as u64);
            if let Some((_, sequence)) = rtp_ids(packet) {
                down.resent(ssrc, sequence, now);
            }
        }
        let upstream = match plan.relay {
            Some(RoomMessage::Feedback {
                kind: Feedback::Nack(missing),
                ..
            }) => upstream
                .filter(|upstream| upstream.as_ref() != to)
                .map(|upstream| (upstream, missing)),
            _ => None,
        };
        NackAnswer {
            target,
            answered: plan.answered,
            upstream,
        }
    }

    pub fn keyframe_request(
        &mut self,
        from: Option<&str>,
        ssrc: u32,
        full: bool,
        now: Instant,
    ) -> Option<(Arc<str>, Feedback)> {
        let upstream = self.upstream(ssrc)?.clone();
        if from == Some(upstream.as_ref()) {
            return None;
        }
        match self.keyframes.request(ssrc, full, now)? {
            RoomMessage::Feedback { kind, .. } => Some((upstream, kind)),
            _ => None,
        }
    }

    pub fn remb(
        &mut self,
        from: RembSender,
        ssrc: u32,
        bitrate_bps: u32,
        now: Instant,
    ) -> Option<(Arc<str>, Feedback)> {
        if bitrate_bps == 0 {
            return None;
        }
        if let RembSender::Peer(peer) = &from
            && !self.links.contains_key(peer)
        {
            return None;
        }
        let upstream = self.upstream(ssrc)?.clone();
        let aggregate = self.rembs.observe(ssrc, from, bitrate_bps, now)?;
        Some((upstream, Feedback::Remb(u64::from(aggregate))))
    }

    pub fn wants_for(&mut self, to: &str, local: &[LinkWant]) -> Option<(u64, Vec<LinkWant>)> {
        let mut union: BTreeMap<u32, LinkWant> = BTreeMap::new();
        let others = self
            .links
            .iter()
            .filter(|(peer, _)| peer.as_ref() != to)
            .flat_map(|(_, down)| down.wants.values());
        for want in local.iter().chain(others) {
            if !self.layers.contains_key(&want.ssrc)
                || self
                    .upstream
                    .get(&want.ssrc)
                    .is_some_and(|upstream| upstream.as_ref() != to)
            {
                continue;
            }
            match union.get_mut(&want.ssrc) {
                Some(merged) => merge_want(merged, want),
                None => {
                    union.insert(want.ssrc, want.clone());
                }
            }
        }
        let wants: Vec<LinkWant> = union.into_values().take(LINK_ROOM_WANTS_MAX).collect();
        let down = self.links.get_mut(to)?;
        if down.sent_version > 0 && down.sent == wants {
            return None;
        }
        down.sent_version += 1;
        down.sent.clone_from(&wants);
        Some((down.sent_version, wants))
    }

    pub fn prune(&mut self, now: Instant) {
        self.keyframes.prune(now);
        self.rembs.prune(now);
        for down in self.links.values_mut().chain(self.retired.values_mut()) {
            down.prune(now);
        }
    }
}
