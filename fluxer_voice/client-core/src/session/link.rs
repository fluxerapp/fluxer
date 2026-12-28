// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::time::Duration;

use bytes::{Bytes, BytesMut};
use fluxer_voice_protocol::direct::{
    DirectControlMessage, DirectGrantEntry, DirectPeerGrant, DirectSource, DirectWants,
    VOICE_DIRECT_INGRESS_BUCKET_PERMILLE, VOICE_DIRECT_INGRESS_VIOLATIONS_MAX,
    VOICE_DIRECT_INGRESS_WINDOW_MS, VOICE_DIRECT_WANTS_PER_SECOND_MAX,
    encode_direct_control_framed, try_decode_direct_control_framed,
};
use fluxer_voice_protocol::media_contract::{
    DATAGRAM_RTCP, MEDIA_DATAGRAM_KIND_LEN, MEDIA_DATAGRAM_LEN_MAX,
};
use fluxer_voice_protocol::qos::{MaxResolution, VOICE_QOS_RESOLUTION_TOLERANCE_PERCENT};
use fluxer_voice_protocol::quic::framing::{CONTROL_FRAME_LEN_MAX, classify_media_datagram};
use fluxer_voice_protocol::quic::protocol::MediaDatagramKind;
use fluxer_voice_protocol::rtp::RTP_VIDEO_CLOCK_RATE_HZ;
use fluxer_voice_protocol::rtp::packet::rtp_media_payload_len;
use fluxer_voice_protocol::rtp::parse_header_view;
use fluxer_voice_protocol::video_inspect::{
    InspectScratch, KeyframeKind, VideoInspector, packet_keyframe_kind,
};
use zeroize::Zeroizing;

use super::{
    AudioSource, CONTROL_KEYFRAME_REQUEST_WINDOW, CONTROL_KEYFRAME_REQUESTS_PER_WINDOW_MAX,
    ClientSession, KeyframeRequestWindow, PeerConnection, Phase, SsrcKind, VideoTrack,
};
use crate::clock::{Micros, deadline_after};
use crate::migrate::merge::MediaClass;
use crate::migrate::{LINK_SLOTS, PathRole};
use crate::recv::{codec_for_payload_type, media_payload_type_for_rtx};
use crate::transport::keyframe::{InboundKeyframeStreams, KeyframeChunkOutcome};
use crate::transport::queue::{SendFailure, TransmitQueue};
use crate::transport::{EcnCounts, PathInfo, SendError, Transmit};

pub const LINK_CONTROL_BUFFER_MAX: usize = 4 * CONTROL_FRAME_LEN_MAX;
const INGRESS_WINDOW: Duration = Duration::from_millis(VOICE_DIRECT_INGRESS_WINDOW_MS as u64);
const INGRESS_BURST: Duration = Duration::from_millis(500);
const INGRESS_BURST_BYTES_MIN: u64 = 32 * 1024;
const INGRESS_STRIKE_SPACING: Duration = Duration::from_millis(250);
const INGRESS_AUDIO_FLOOR_BPS: u64 = 64_000;
const WANTS_WINDOW: Duration = Duration::from_secs(1);
const SOURCES: usize = DirectSource::ALL.len();
const FRAME_SOURCES: [DirectSource; 2] = [DirectSource::Camera, DirectSource::Screen];
const ARRIVAL_WINDOW: Duration = Duration::from_secs(1);
const ARRIVAL_FPS_FACTOR: u32 = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum DirectModeError {
    #[error("media session ended")]
    SessionEnded,
    #[error("direct link is not the live one")]
    Stale,
    #[error("direct link is not connected")]
    NotConnected,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LinkFailure {
    Transport,
    Protocol,
    Moving,
    Ingress,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LinkWantLayer {
    pub ssrc: u32,
    pub quality: u8,
    pub pixel_count: Option<u64>,
    pub max_fps: Option<u16>,
}

pub const LINK_WANT_LAYERS_MAX: usize = 64;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LinkOpen {
    pub token: u64,
    pub slot: u8,
    pub peer: Option<PeerConnection>,
    pub relay: bool,
    pub mesh: bool,
    pub ceiling_bps: u32,
}

struct IngressGuard {
    rate_bps: u64,
    tokens: u64,
    debt: u64,
    refilled: Option<Micros>,
    last_strike: Option<Micros>,
    strikes: VecDeque<Micros>,
}

impl IngressGuard {
    fn new() -> Self {
        Self {
            rate_bps: 0,
            tokens: 0,
            debt: 0,
            refilled: None,
            last_strike: None,
            strikes: VecDeque::with_capacity(VOICE_DIRECT_INGRESS_VIOLATIONS_MAX as usize),
        }
    }

    fn set_grant(&mut self, peer_grant: &[DirectPeerGrant]) {
        let granted: u64 = peer_grant
            .iter()
            .filter(|grant| grant.allowed)
            .map(|grant| grant.max_bitrate)
            .fold(0, u64::saturating_add);
        self.rate_bps = granted
            .max(INGRESS_AUDIO_FLOOR_BPS)
            .saturating_mul(VOICE_DIRECT_INGRESS_BUCKET_PERMILLE)
            / 1_000;
        self.tokens = self.tokens.min(self.burst());
    }

    fn burst(&self) -> u64 {
        let window = u64::try_from(INGRESS_BURST.as_millis()).unwrap_or(u64::MAX);
        (self.rate_bps / 8)
            .saturating_mul(window)
            .checked_div(1_000)
            .unwrap_or(0)
            .max(INGRESS_BURST_BYTES_MIN)
    }

    fn refill(&mut self, now: Micros) {
        let burst = self.burst();
        match self.refilled {
            None => self.tokens = burst,
            Some(last) => {
                let elapsed = now.checked_duration_since(last).unwrap_or_default();
                let earned = u64::try_from(elapsed.as_micros())
                    .unwrap_or(u64::MAX)
                    .saturating_mul(self.rate_bps / 8)
                    / 1_000_000;
                let repaid = earned.min(self.debt);
                self.debt -= repaid;
                self.tokens = self.tokens.saturating_add(earned - repaid).min(burst);
            }
        }
        self.refilled = Some(now);
    }

    fn admit(&mut self, len: usize, now: Micros) -> bool {
        self.refill(now);
        let cost = u64::try_from(len).unwrap_or(u64::MAX);
        if self.debt > 0 || self.tokens < cost {
            return false;
        }
        self.tokens -= cost;
        true
    }

    fn admit_stream(&mut self, len: usize, now: Micros) -> bool {
        self.refill(now);
        let cost = u64::try_from(len).unwrap_or(u64::MAX);
        let burst = self.burst();
        let paid = cost.min(self.tokens);
        let owed = self.debt.saturating_add(cost - paid);
        if owed > burst {
            return false;
        }
        self.tokens -= paid;
        self.debt = owed;
        true
    }

    fn strike(&mut self, now: Micros) -> bool {
        if self
            .last_strike
            .is_some_and(|last| now < deadline_after(last, INGRESS_STRIKE_SPACING))
        {
            return false;
        }
        self.last_strike = Some(now);
        while self
            .strikes
            .front()
            .is_some_and(|at| now >= deadline_after(*at, INGRESS_WINDOW))
        {
            self.strikes.pop_front();
        }
        self.strikes.push_back(now);
        self.strikes.len() >= VOICE_DIRECT_INGRESS_VIOLATIONS_MAX as usize
    }
}

fn tolerated(limit: u64) -> u64 {
    limit.saturating_add(limit.saturating_mul(VOICE_QOS_RESOLUTION_TOLERANCE_PERCENT) / 100)
}

fn resolution_within(max: MaxResolution, pixels: u64, long_edge: u32) -> bool {
    let box_pixels = u64::from(max.width()).saturating_mul(u64::from(max.height()));
    let box_long = max.width().max(max.height());
    pixels <= tolerated(box_pixels) && u64::from(long_edge) <= tolerated(u64::from(box_long))
}

fn frame_slot(source: DirectSource) -> Option<usize> {
    FRAME_SOURCES.iter().position(|known| *known == source)
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum FrameVerdict {
    Admit,
    Refuse,
    Over,
}

struct FrameCap {
    inspector: Option<VideoInspector>,
    span_start: Option<u32>,
    span_frames: u32,
    arrival_start: Option<Micros>,
    arrival_frames: u32,
    last: Option<(u32, u32, bool)>,
}

impl FrameCap {
    const fn new() -> Self {
        Self {
            inspector: None,
            span_start: None,
            span_frames: 0,
            arrival_start: None,
            arrival_frames: 0,
            last: None,
        }
    }

    fn frame(&mut self, ssrc: u32, timestamp: u32, fps: Option<u32>, now: Micros) -> FrameVerdict {
        if let Some((last_ssrc, last_timestamp, admitted)) = self.last
            && last_ssrc == ssrc
            && last_timestamp == timestamp
        {
            return if admitted {
                FrameVerdict::Admit
            } else {
                FrameVerdict::Refuse
            };
        }
        let Some(fps) = fps.filter(|fps| *fps > 0) else {
            self.last = Some((ssrc, timestamp, true));
            return FrameVerdict::Admit;
        };
        let span_limit = u32::try_from(tolerated(u64::from(fps)))
            .unwrap_or(u32::MAX)
            .saturating_add(1);
        let arrival_limit = fps.saturating_mul(ARRIVAL_FPS_FACTOR).saturating_add(1);
        let span_open = self.span_start.is_some_and(|start| {
            let elapsed = timestamp.wrapping_sub(start);
            i32::try_from(elapsed).is_ok() && elapsed < RTP_VIDEO_CLOCK_RATE_HZ
        });
        if !span_open {
            self.span_start = Some(timestamp);
            self.span_frames = 0;
        }
        if self
            .arrival_start
            .is_none_or(|start| now >= deadline_after(start, ARRIVAL_WINDOW))
        {
            self.arrival_start = Some(now);
            self.arrival_frames = 0;
        }
        self.span_frames = self.span_frames.saturating_add(1);
        self.arrival_frames = self.arrival_frames.saturating_add(1);
        let admitted = self.span_frames <= span_limit && self.arrival_frames <= arrival_limit;
        self.last = Some((ssrc, timestamp, admitted));
        if admitted {
            FrameVerdict::Admit
        } else {
            FrameVerdict::Over
        }
    }

    fn resolution_admits(
        &mut self,
        scratch: &mut InspectScratch,
        packets: &[Bytes],
        max: Option<MaxResolution>,
    ) -> bool {
        let Some(max) = max else {
            return true;
        };
        let mut codec = None;
        let mut payloads = Vec::with_capacity(packets.len());
        for packet in packets {
            let Ok((view, header_len)) = parse_header_view(packet) else {
                return true;
            };
            let body = &packet[header_len..];
            let Ok(len) = rtp_media_payload_len(body, view.padding) else {
                return true;
            };
            let Some(packet_codec) = codec_for_payload_type(view.payload_type) else {
                return true;
            };
            if codec.is_some_and(|known| known != packet_codec) {
                return true;
            }
            codec = Some(packet_codec);
            payloads.push(&body[..len]);
        }
        let Some(codec) = codec else {
            return true;
        };
        if self
            .inspector
            .as_ref()
            .is_none_or(|known| known.codec() != codec)
        {
            self.inspector = Some(VideoInspector::new(codec));
        }
        let Some(inspector) = self.inspector.as_mut() else {
            return true;
        };
        let inspection = inspector.inspect(scratch, payloads);
        inspection
            .resolution
            .billed()
            .is_none_or(|(pixels, long_edge)| resolution_within(max, pixels, long_edge))
    }
}

struct WantsOut {
    desired: [Option<DirectWants>; SOURCES],
    sent: [Option<DirectWants>; SOURCES],
    window: VecDeque<Micros>,
}

impl WantsOut {
    fn new() -> Self {
        Self {
            desired: [None; SOURCES],
            sent: [None; SOURCES],
            window: VecDeque::with_capacity(VOICE_DIRECT_WANTS_PER_SECOND_MAX as usize),
        }
    }

    fn trim(&mut self, now: Micros) {
        while self
            .window
            .front()
            .is_some_and(|at| now >= deadline_after(*at, WANTS_WINDOW))
        {
            self.window.pop_front();
        }
    }

    fn pending(&self) -> bool {
        self.desired
            .iter()
            .zip(&self.sent)
            .any(|(desired, sent)| desired.is_some() && desired != sent)
    }

    fn deadline(&self, now: Micros) -> Option<Micros> {
        if !self.pending() {
            return None;
        }
        if self.window.len() < VOICE_DIRECT_WANTS_PER_SECOND_MAX as usize {
            return Some(now);
        }
        self.window
            .front()
            .map(|at| deadline_after(*at, WANTS_WINDOW))
    }

    fn next(&mut self, now: Micros) -> Option<DirectWants> {
        self.trim(now);
        if self.window.len() >= VOICE_DIRECT_WANTS_PER_SECOND_MAX as usize {
            return None;
        }
        let index = self
            .desired
            .iter()
            .zip(&self.sent)
            .position(|(desired, sent)| desired.is_some() && desired != sent)?;
        let wants = self.desired[index]?;
        self.sent[index] = Some(wants);
        self.window.push_back(now);
        Some(wants)
    }
}

pub(super) struct LinkPath {
    token: u64,
    slot: u8,
    peer: Option<PeerConnection>,
    control: BytesMut,
    keyframe_streams: InboundKeyframeStreams,
    keyframe_requests: KeyframeRequestWindow,
    pub(super) transmits: TransmitQueue,
    rtt: Option<Duration>,
    relay: bool,
    pub(super) mesh: bool,
    peer_grant: Vec<DirectPeerGrant>,
    ingress: IngressGuard,
    wants_out: WantsOut,
    wants_in: VecDeque<Micros>,
    wants_held: [Option<DirectWants>; SOURCES],
    frame_caps: [FrameCap; FRAME_SOURCES.len()],
    inspect_scratch: Box<InspectScratch>,
}

impl LinkPath {
    fn new(open: LinkOpen, now: Micros) -> Self {
        Self {
            token: open.token,
            slot: open.slot,
            peer: open.peer,
            control: BytesMut::new(),
            keyframe_streams: InboundKeyframeStreams::new(),
            keyframe_requests: KeyframeRequestWindow {
                started: now,
                count: 0,
            },
            transmits: TransmitQueue::new(),
            rtt: None,
            relay: open.relay,
            mesh: open.mesh,
            peer_grant: Vec::new(),
            ingress: IngressGuard::new(),
            wants_out: WantsOut::new(),
            wants_in: VecDeque::with_capacity(VOICE_DIRECT_WANTS_PER_SECOND_MAX as usize),
            wants_held: [None; SOURCES],
            frame_caps: [FrameCap::new(), FrameCap::new()],
            inspect_scratch: Box::default(),
        }
    }

    fn peer_limit(&self, source: DirectSource) -> Option<&DirectPeerGrant> {
        self.peer_grant
            .iter()
            .find(|grant| grant.source == source && grant.allowed)
    }

    fn frame_verdict(
        &mut self,
        source: DirectSource,
        ssrc: u32,
        timestamp: u32,
        now: Micros,
    ) -> FrameVerdict {
        let Some(index) = frame_slot(source) else {
            return FrameVerdict::Admit;
        };
        let fps = self
            .peer_limit(source)
            .and_then(|grant| grant.max_framerate);
        self.frame_caps[index].frame(ssrc, timestamp, fps, now)
    }

    fn keyframe_within_caps(&mut self, source: DirectSource, packets: &[Bytes]) -> bool {
        let Some(index) = frame_slot(source) else {
            return true;
        };
        let max = self
            .peer_limit(source)
            .and_then(|grant| grant.max_resolution);
        self.frame_caps[index].resolution_admits(&mut self.inspect_scratch, packets, max)
    }

    pub(super) fn keyframe_deadline(&self, now: Micros) -> Option<Micros> {
        [
            self.keyframe_streams.next_deadline(),
            self.wants_out.deadline(now),
            self.held_wants_deadline(),
        ]
        .into_iter()
        .flatten()
        .min()
    }

    fn granted(&self, source: DirectSource) -> bool {
        self.peer_grant
            .iter()
            .any(|grant| grant.source == source && grant.allowed)
    }

    fn held_wants_deadline(&self) -> Option<Micros> {
        if self.wants_held.iter().all(Option::is_none) {
            return None;
        }
        self.wants_in
            .front()
            .map(|at| deadline_after(*at, WANTS_WINDOW))
    }

    fn take_held_wants(&mut self, now: Micros) -> Option<DirectWants> {
        let index = self.wants_held.iter().position(Option::is_some)?;
        if !self.admit_wants(now) {
            return None;
        }
        self.wants_held[index].take()
    }

    fn admit_wants(&mut self, now: Micros) -> bool {
        while self
            .wants_in
            .front()
            .is_some_and(|at| now >= deadline_after(*at, WANTS_WINDOW))
        {
            self.wants_in.pop_front();
        }
        if self.wants_in.len() >= VOICE_DIRECT_WANTS_PER_SECOND_MAX as usize {
            return false;
        }
        self.wants_in.push_back(now);
        true
    }
}

fn kind_source(kind: SsrcKind) -> DirectSource {
    match kind {
        SsrcKind::Audio(AudioSource::Microphone) => DirectSource::Mic,
        SsrcKind::Audio(AudioSource::ScreenAudio) => DirectSource::ScreenAudio,
        SsrcKind::Video {
            track: VideoTrack::Camera,
            ..
        }
        | SsrcKind::Rtx {
            track: VideoTrack::Camera,
            ..
        } => DirectSource::Camera,
        SsrcKind::Video {
            track: VideoTrack::Screen,
            ..
        }
        | SsrcKind::Rtx {
            track: VideoTrack::Screen,
            ..
        } => DirectSource::Screen,
    }
}

fn datagram_keyframe(rtx: bool, packet: &[u8]) -> bool {
    let Ok((view, header_len)) = parse_header_view(packet) else {
        return false;
    };
    let body = &packet[header_len..];
    let Ok(len) = rtp_media_payload_len(body, view.padding) else {
        return false;
    };
    let body = &body[..len];
    let (payload_type, body) = if rtx {
        match (media_payload_type_for_rtx(view.payload_type), body.get(2..)) {
            (Some(payload_type), Some(body)) => (payload_type, body),
            _ => return false,
        }
    } else {
        (view.payload_type, body)
    };
    codec_for_payload_type(payload_type)
        .is_some_and(|codec| packet_keyframe_kind(codec, body) == KeyframeKind::Key)
}

fn rtp_ssrc_timestamp(packet: &[u8]) -> Option<(u32, u32)> {
    let header = packet.get(..12)?;
    (header[0] >> 6 == 2).then(|| {
        (
            u32::from_be_bytes([header[8], header[9], header[10], header[11]]),
            u32::from_be_bytes([header[4], header[5], header[6], header[7]]),
        )
    })
}

fn rtp_ssrc(packet: &[u8]) -> Option<u32> {
    let header = packet.get(..12)?;
    (header[0] >> 6 == 2)
        .then(|| u32::from_be_bytes([header[8], header[9], header[10], header[11]]))
}

enum Ingress {
    Admit,
    Drop,
    Strike,
}

impl ClientSession {
    fn slot_of(&self, token: u64) -> Option<usize> {
        self.links
            .iter()
            .position(|link| link.as_ref().is_some_and(|link| link.token == token))
    }

    fn link_at(&mut self, token: u64) -> Option<&mut LinkPath> {
        let slot = self.slot_of(token)?;
        self.links[slot].as_mut()
    }

    fn any_link(&self) -> bool {
        self.links.iter().any(Option::is_some)
    }

    #[must_use]
    pub fn link_live(&self, token: u64) -> bool {
        self.slot_of(token).is_some()
    }

    #[must_use]
    pub fn link_routed(&self, token: u64) -> bool {
        self.slot_of(token).is_some_and(|slot| {
            self.send
                .link_routed(u8::try_from(slot).expect("link slots fit u8"))
        })
    }

    #[must_use]
    pub fn migrating(&self) -> bool {
        self.migration.is_some() || self.moving.is_some() || self.rescuing
    }

    pub fn set_direct_mesh(&mut self, mesh: bool) {
        self.send.set_mesh_room(mesh);
    }

    pub fn take_link_failure(&mut self) -> Option<(u64, LinkFailure)> {
        self.link_failure.pop()
    }

    pub fn open_link(&mut self, open: LinkOpen, path: PathInfo, now: Micros) -> bool {
        self.advance(now);
        let slot = usize::from(open.slot);
        if slot >= LINK_SLOTS
            || self.ended()
            || self.connected_capabilities().is_none()
            || (!open.mesh && self.migrating())
        {
            return false;
        }
        if path
            .max_datagram_size
            .is_some_and(|size| size <= MEDIA_DATAGRAM_KIND_LEN)
        {
            return false;
        }
        if self.links[slot].is_some() {
            self.release_link(slot);
        }
        let role = PathRole::Link(open.slot);
        self.links[slot] = Some(LinkPath::new(open, self.now));
        self.send.open_link(open.slot, open.ceiling_bps, self.now);
        self.send.set_datagram_len_max(role, path.max_datagram_size);
        self.recv.open_link_path(slot);
        self.apply_receive_wants();
        true
    }

    pub fn close_link(&mut self, token: u64, now: Micros) {
        self.advance(now);
        if let Some(slot) = self.slot_of(token) {
            self.release_link(slot);
        }
    }

    fn release_link(&mut self, slot: usize) {
        let Some(link) = self.links[slot].take() else {
            return;
        };
        let now = self.now;
        let role = PathRole::Link(link.slot);
        self.send.close_link(link.slot, now);
        self.recv.close_link_path(slot);
        let mut streams = link.keyframe_streams;
        for header in streams.drain().flatten() {
            self.stats.keyframe_streams_dropped += 1;
            self.recv.abandon_keyframe_stream(header);
        }
        let on_link: Vec<u32> = self
            .link_lanes
            .iter()
            .filter(|(_, lane)| **lane == role)
            .map(|(ssrc, _)| *ssrc)
            .collect();
        let mut outputs = Vec::new();
        for ssrc in on_link {
            self.link_lanes.remove(&ssrc);
            if matches!(self.recv.media_class(ssrc, false), MediaClass::Video { .. }) {
                self.recv.rebase_video(ssrc);
                outputs.push(crate::recv::RecvOutput::KeyframeRequest { ssrc });
            }
        }
        self.take_recv_outputs(&mut outputs);
    }

    fn fail_slot(&mut self, slot: usize, failure: LinkFailure) {
        let Some(token) = self.links[slot].as_ref().map(|link| link.token) else {
            return;
        };
        self.release_link(slot);
        self.link_failure.push((token, failure));
    }

    pub(super) fn fail_link_role(&mut self, role: PathRole, failure: LinkFailure) {
        if let Some(slot) = role.link_slot() {
            self.fail_slot(slot, failure);
        }
    }

    pub(super) fn fail_pair_links(&mut self, failure: LinkFailure) {
        for slot in 0..LINK_SLOTS {
            if self.links[slot].as_ref().is_some_and(|link| !link.mesh) {
                self.fail_slot(slot, failure);
            }
        }
    }

    pub fn set_direct_mode(
        &mut self,
        token: u64,
        direct: bool,
        now: Micros,
    ) -> Result<(), DirectModeError> {
        self.advance(now);
        if self.ended() {
            return Err(DirectModeError::SessionEnded);
        }
        let Some(slot) = self.slot_of(token) else {
            return Err(if direct {
                DirectModeError::NotConnected
            } else {
                DirectModeError::Stale
            });
        };
        if direct && !matches!(self.phase, Phase::Connected { .. }) {
            return Err(DirectModeError::NotConnected);
        }
        let slot = u8::try_from(slot).expect("link slots fit u8");
        if !self.send.set_link_routed(slot, direct, self.now) {
            return Err(DirectModeError::NotConnected);
        }
        self.report_targets();
        Ok(())
    }

    pub fn apply_link_grant(
        &mut self,
        token: u64,
        grant_rev: u32,
        entries: &[DirectGrantEntry],
        peer_grant: &[DirectPeerGrant],
        now: Micros,
    ) -> bool {
        self.advance(now);
        if self.ended() {
            return false;
        }
        let Some(link) = self.link_at(token) else {
            return false;
        };
        link.peer_grant = peer_grant.to_vec();
        link.ingress.set_grant(peer_grant);
        let slot = link.slot;
        let applied = self
            .send
            .apply_link_grant(slot, grant_rev, entries, self.now);
        if applied {
            self.report_targets();
        }
        applied
    }

    pub fn set_link_receive_wants(
        &mut self,
        layers: &[LinkWantLayer],
        audio_paused: bool,
        now: Micros,
    ) {
        self.advance(now);
        self.link_wants.clear();
        self.link_wants
            .extend(layers.iter().take(LINK_WANT_LAYERS_MAX).copied());
        self.link_audio_paused = audio_paused;
        self.apply_receive_wants();
    }

    fn apply_receive_wants(&mut self) {
        let audio_paused = self.link_audio_paused;
        let owned: Vec<(PeerConnection, DirectSource, LinkWantLayer)> = self
            .link_wants
            .iter()
            .filter_map(|layer| {
                let (peer, kind) = self.recv.ssrc_owner(layer.ssrc, false)?;
                let source = kind_source(kind);
                (!source.audio()).then_some((peer, source, *layer))
            })
            .collect();
        for link in self.links.iter_mut().flatten() {
            let Some(peer) = link.peer else {
                continue;
            };
            let mut desired = [None; SOURCES];
            desired[usize::from(DirectSource::Mic.index())] = Some(DirectWants {
                source: DirectSource::Mic,
                max_width: 0,
                max_height: 0,
                max_fps: 0,
                paused: false,
                audio_paused,
            });
            for source in [DirectSource::Camera, DirectSource::Screen] {
                let mine: Vec<&LinkWantLayer> = owned
                    .iter()
                    .filter(|(owner, layer_source, _)| *owner == peer && *layer_source == source)
                    .map(|(_, _, layer)| layer)
                    .collect();
                if mine.is_empty() {
                    continue;
                }
                let paused = mine.iter().all(|layer| layer.quality == 0);
                let pixels = mine
                    .iter()
                    .filter(|layer| layer.quality > 0)
                    .map(|layer| layer.pixel_count)
                    .try_fold(0u64, |most, pixels| pixels.map(|pixels| most.max(pixels)));
                let max_fps = mine
                    .iter()
                    .filter(|layer| layer.quality > 0)
                    .map(|layer| layer.max_fps)
                    .try_fold(0u16, |most, fps| fps.map(|fps| most.max(fps)))
                    .unwrap_or(0);
                let (max_width, max_height) =
                    pixels
                        .filter(|pixels| *pixels > 0)
                        .map_or((0, 0), |pixels| {
                            let height = (pixels.saturating_mul(9) / 16).isqrt().max(1);
                            let width = height.saturating_mul(16).div_ceil(9);
                            (
                                u16::try_from(width).unwrap_or(u16::MAX),
                                u16::try_from(height).unwrap_or(u16::MAX),
                            )
                        });
                desired[usize::from(source.index())] = Some(DirectWants {
                    source,
                    max_width,
                    max_height,
                    max_fps,
                    paused,
                    audio_paused,
                });
            }
            link.wants_out.desired = desired;
        }
    }

    pub fn link_path_changed(&mut self, token: u64, relay: bool, now: Micros) {
        self.advance(now);
        let Some(link) = self.link_at(token) else {
            return;
        };
        link.relay = relay;
        let slot = link.slot;
        self.send.link_path_changed(slot, self.now);
    }

    pub(super) fn link_lane(&self, ssrc: u32) -> PathRole {
        self.link_lanes
            .get(&ssrc)
            .copied()
            .unwrap_or(PathRole::Primary)
    }

    pub(super) fn lane_admits(&mut self, role: PathRole, rtx: bool, payload: &[u8]) -> bool {
        if !self.any_link() {
            return true;
        }
        let Some(ssrc) = rtp_ssrc(payload) else {
            return true;
        };
        match self.recv.media_class(ssrc, rtx) {
            MediaClass::Video { media_ssrc } => {
                if self.link_lane(media_ssrc) == role {
                    return true;
                }
                self.stats.direct_lane_dropped += 1;
                false
            }
            MediaClass::Audio => {
                if role.is_link() {
                    self.link_lanes.insert(ssrc, role);
                } else {
                    self.link_lanes.remove(&ssrc);
                }
                true
            }
            MediaClass::Other => true,
        }
    }

    pub(super) fn cut_video_lane(&mut self, ssrc: u32, role: PathRole) {
        if !self.any_link() || self.link_lane(ssrc) == role {
            return;
        }
        self.recv.rebase_video(ssrc);
        if role.is_link() {
            self.link_lanes.insert(ssrc, role);
        } else {
            self.link_lanes.remove(&ssrc);
        }
    }

    pub(super) fn link_queue(&mut self, slot: usize) -> Option<&mut TransmitQueue> {
        self.links
            .get_mut(slot)
            .and_then(Option::as_mut)
            .map(|link| &mut link.transmits)
    }

    pub(super) fn push_link_keyframe_request(&mut self, slot: usize, ssrc: u32) -> bool {
        let mut frame = Zeroizing::new(Vec::new());
        encode_direct_control_framed(&mut *frame, &DirectControlMessage::RequestKeyframe { ssrc });
        self.link_queue(slot)
            .is_some_and(|queue| queue.push_control(frame))
    }

    fn link_ingress(&mut self, slot: usize, rtx: bool, payload: &[u8]) -> Ingress {
        let now = self.now;
        let owner = rtp_ssrc(payload).and_then(|ssrc| self.recv.ssrc_owner(ssrc, rtx));
        let link = self.links[slot].as_mut().expect("the live link exists");
        if payload.len() + MEDIA_DATAGRAM_KIND_LEN > MEDIA_DATAGRAM_LEN_MAX {
            self.stats.direct_ingress_dropped += 1;
            return Ingress::Strike;
        }
        let Some((peer, kind)) = owner else {
            self.stats.direct_foreign_dropped += 1;
            return Ingress::Drop;
        };
        if link.peer.is_some_and(|expected| expected != peer) {
            self.stats.direct_foreign_dropped += 1;
            return Ingress::Drop;
        }
        let source = kind_source(kind);
        if !link.granted(source) {
            self.stats.direct_grant_dropped += 1;
            return Ingress::Drop;
        }
        if matches!(source, DirectSource::Camera | DirectSource::Screen)
            && datagram_keyframe(rtx, payload)
        {
            self.stats.direct_ingress_dropped += 1;
            return if rtx { Ingress::Drop } else { Ingress::Strike };
        }
        if !rtx && let Some((ssrc, timestamp)) = rtp_ssrc_timestamp(payload) {
            match link.frame_verdict(source, ssrc, timestamp, now) {
                FrameVerdict::Admit => {}
                FrameVerdict::Refuse => {
                    self.stats.direct_ingress_dropped += 1;
                    return Ingress::Drop;
                }
                FrameVerdict::Over => {
                    self.stats.direct_ingress_dropped += 1;
                    return Ingress::Strike;
                }
            }
        }
        if !link
            .ingress
            .admit(payload.len() + MEDIA_DATAGRAM_KIND_LEN, now)
        {
            self.stats.direct_ingress_dropped += 1;
            return Ingress::Strike;
        }
        Ingress::Admit
    }

    fn ingress_strike(&mut self, slot: usize) {
        let now = self.now;
        let closes = self.links[slot]
            .as_mut()
            .is_some_and(|link| link.ingress.strike(now));
        if closes {
            self.fail_slot(slot, LinkFailure::Ingress);
        }
    }

    pub fn on_link_datagram(&mut self, token: u64, bytes: &[u8], now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        let Some(slot) = self.slot_of(token) else {
            return;
        };
        let role = PathRole::Link(u8::try_from(slot).expect("link slots fit u8"));
        let Ok((kind, payload)) = classify_media_datagram(bytes) else {
            self.stats.datagrams_dropped_malformed += 1;
            return;
        };
        self.stats.direct_datagrams_received += 1;
        let mut outputs = std::mem::take(&mut self.recv_outputs);
        match kind {
            MediaDatagramKind::Rtcp => {
                let now = self.now;
                let lanes = &self.link_lanes;
                let recv = &mut self.recv;
                let parsed =
                    self.send
                        .on_rtcp(role, payload, now, &mut self.stats, &mut |report| {
                            if lanes.get(&report.ssrc) == Some(&role) {
                                recv.on_sender_report_input(report, now);
                            }
                        });
                if !parsed {
                    self.recv.on_malformed_rtcp();
                }
                if let Some(rtt) = self.send.feedback_rtt(role)
                    && let Some(link) = self.links[slot].as_mut()
                {
                    link.rtt = Some(rtt);
                }
                self.report_keyframe_requests();
                self.report_targets();
            }
            MediaDatagramKind::Rtp | MediaDatagramKind::Rtx => {
                let rtx = kind == MediaDatagramKind::Rtx;
                match self.link_ingress(slot, rtx, payload) {
                    Ingress::Admit => {
                        if self.lane_admits(role, rtx, payload) {
                            let mut sink = |output| outputs.push(output);
                            if rtx {
                                self.recv.on_rtx_via(role, payload, true, now, &mut sink);
                            } else {
                                self.recv.on_rtp_via(role, payload, true, now, &mut sink);
                            }
                        }
                    }
                    Ingress::Drop => {
                        let mut sink = |output| outputs.push(output);
                        if rtx {
                            self.recv.on_rtx_via(role, payload, false, now, &mut sink);
                        } else {
                            self.recv.on_rtp_via(role, payload, false, now, &mut sink);
                        }
                    }
                    Ingress::Strike => self.ingress_strike(slot),
                }
            }
            MediaDatagramKind::Fec => self.stats.direct_lane_dropped += 1,
        }
        self.take_recv_outputs(&mut outputs);
        self.recv_outputs = outputs;
    }

    pub fn on_link_control_bytes(&mut self, token: u64, chunk: &[u8], now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        let Some(slot) = self.slot_of(token) else {
            return;
        };
        let mut requests = Vec::new();
        let mut wants = Vec::new();
        let mut violated = false;
        {
            let now = self.now;
            let link = self.links[slot].as_mut().expect("the live link exists");
            if link.control.len() + chunk.len() > LINK_CONTROL_BUFFER_MAX {
                violated = true;
            } else {
                link.control.extend_from_slice(chunk);
                loop {
                    match try_decode_direct_control_framed(&mut link.control) {
                        Ok(Some(DirectControlMessage::RequestKeyframe { ssrc })) => {
                            let window = &mut link.keyframe_requests;
                            let window_end =
                                deadline_after(window.started, CONTROL_KEYFRAME_REQUEST_WINDOW);
                            if window.count == 0 || now >= window_end {
                                *window = KeyframeRequestWindow {
                                    started: now,
                                    count: 0,
                                };
                            }
                            if window.count >= CONTROL_KEYFRAME_REQUESTS_PER_WINDOW_MAX {
                                violated = true;
                                break;
                            }
                            window.count += 1;
                            requests.push(ssrc);
                        }
                        Ok(Some(DirectControlMessage::Wants(received))) => {
                            let index = usize::from(received.source.index());
                            if link.admit_wants(now) {
                                link.wants_held[index] = None;
                                wants.push(received);
                            } else {
                                if link.wants_held[index].is_some() {
                                    self.stats.direct_wants_dropped += 1;
                                }
                                link.wants_held[index] = Some(received);
                            }
                        }
                        Ok(None) => break,
                        Ok(Some(
                            DirectControlMessage::Hello(_) | DirectControlMessage::HelloAck(_),
                        ))
                        | Err(_) => {
                            violated = true;
                            break;
                        }
                    }
                }
            }
        }
        if violated {
            self.fail_slot(slot, LinkFailure::Protocol);
            return;
        }
        let slot = u8::try_from(slot).expect("link slots fit u8");
        for received in wants {
            self.send.apply_link_wants(slot, received, self.now);
        }
        for ssrc in requests {
            self.stats.keyframe_requests_received += 1;
            self.send.request_link_keyframe(slot, ssrc, self.now);
        }
        self.report_keyframe_requests();
        self.report_targets();
    }

    pub fn on_link_keyframe_stream(
        &mut self,
        token: u64,
        id: u32,
        chunk: &[u8],
        fin: bool,
        now: Micros,
    ) {
        self.advance(now);
        if self.ended() {
            return;
        }
        let Some(slot) = self.slot_of(token) else {
            return;
        };
        let role = PathRole::Link(u8::try_from(slot).expect("link slots fit u8"));
        let now = self.now;
        let link = self.links[slot].as_mut().expect("the live link exists");
        let mut expired = Vec::new();
        link.keyframe_streams.expire(now, &mut |id, header| {
            link.transmits.push_stop(id);
            expired.extend(header);
        });
        let outcome = link.keyframe_streams.on_chunk(id, chunk, fin, now);
        for header in expired {
            self.stats.keyframe_streams_dropped += 1;
            self.recv.abandon_keyframe_stream(header);
        }
        let mut outputs = Vec::new();
        match outcome {
            KeyframeChunkOutcome::Buffered | KeyframeChunkOutcome::Ignored => {}
            KeyframeChunkOutcome::Opened(header) => {
                if self.link_lane(header.ssrc) == role {
                    self.recv.keyframe_stream_opened(header, now);
                }
            }
            KeyframeChunkOutcome::Received(header, packets) => {
                let source = self.keyframe_source(slot, header.ssrc);
                let admitted = source.is_some();
                let length = packets
                    .iter()
                    .map(Bytes::len)
                    .fold(0, usize::saturating_add);
                let charged = admitted
                    && self.links[slot]
                        .as_mut()
                        .is_some_and(|link| link.ingress.admit_stream(length, now));
                let capped = charged
                    && source.is_some_and(|source| {
                        self.links[slot].as_mut().is_some_and(|link| {
                            link.frame_verdict(source, header.ssrc, header.group_id, now)
                                == FrameVerdict::Admit
                                && link.keyframe_within_caps(source, &packets)
                        })
                    });
                if admitted && !(charged && capped) {
                    self.stats.direct_ingress_dropped += 1;
                    self.stats.keyframe_streams_dropped += 1;
                    self.ingress_strike(slot);
                } else if admitted {
                    self.stats.keyframe_streams_received += 1;
                    self.cut_video_lane(header.ssrc, role);
                    self.recv
                        .on_keyframe_stream(header, &packets, now, &mut |output| {
                            outputs.push(output);
                        });
                } else {
                    self.stats.keyframe_streams_dropped += 1;
                }
            }
            KeyframeChunkOutcome::Invalid(_) => {
                self.stats.keyframe_streams_dropped += 1;
            }
            KeyframeChunkOutcome::Refused(_) => {
                self.stats.keyframe_streams_dropped += 1;
                if !fin && let Some(link) = self.links[slot].as_mut() {
                    link.transmits.push_stop(id);
                }
            }
        }
        self.take_recv_outputs(&mut outputs);
    }

    fn keyframe_source(&mut self, slot: usize, ssrc: u32) -> Option<DirectSource> {
        let owner = self.recv.ssrc_owner(ssrc, false);
        let link = self.links[slot].as_ref()?;
        let Some((peer, kind)) = owner else {
            self.stats.direct_foreign_dropped += 1;
            return None;
        };
        if link.peer.is_some_and(|expected| expected != peer) {
            self.stats.direct_foreign_dropped += 1;
            return None;
        }
        let source = kind_source(kind);
        if !link.granted(source) {
            self.stats.direct_grant_dropped += 1;
            return None;
        }
        Some(source)
    }

    pub fn poll_link_transmit(&mut self, token: u64) -> Option<Transmit<'_>> {
        let now = self.now;
        let ended = self.ended();
        let slot = self.slot_of(token)?;
        let link = self.links[slot].as_mut()?;
        let role = PathRole::Link(link.slot);
        if !ended {
            while let Some(wants) = link.wants_out.next(now) {
                let mut frame = Zeroizing::new(Vec::new());
                encode_direct_control_framed(&mut *frame, &DirectControlMessage::Wants(wants));
                if !link.transmits.push_control(frame) {
                    let index = usize::from(wants.source.index());
                    link.wants_out.sent[index] = None;
                    break;
                }
            }
            self.send
                .release_paced(role, now, &mut link.transmits, &mut self.stats);
            self.send
                .release_probes(role, now, &mut link.transmits, &mut self.stats);
        }
        link.transmits.poll()
    }

    pub fn report_link_send_failure(&mut self, token: u64, error: SendError) {
        let now = self.now;
        let Some(link) = self.link_at(token) else {
            return;
        };
        let role = PathRole::Link(link.slot);
        if link.transmits.report_failure(error) == SendFailure::DatagramDropped {
            self.send.on_uplink_blocked(role, now);
            self.stats.datagrams_dropped_send_full += 1;
        }
    }

    pub fn set_link_datagram_room(&mut self, token: u64, room: Option<usize>) {
        if let Some(link) = self.link_at(token) {
            link.transmits.set_host_datagram_room(room);
        }
    }

    pub fn link_pacing_bps(&mut self, token: u64) -> Option<u32> {
        if self.ended() {
            return None;
        }
        let slot = self.slot_of(token)?;
        let role = PathRole::Link(u8::try_from(slot).expect("link slots fit u8"));
        self.send.pacing_bps(role, self.now)
    }

    pub fn on_link_ecn(&mut self, token: u64, ecn: EcnCounts) {
        let Some((relay, slot)) = self.link_at(token).map(|link| (link.relay, link.slot)) else {
            return;
        };
        if self.ended() || relay {
            return;
        }
        self.send.on_ecn(PathRole::Link(slot), ecn, self.now);
    }

    pub fn set_link_rtt(&mut self, token: u64, rtt: Duration) {
        let Some(link) = self.link_at(token) else {
            return;
        };
        link.rtt = Some(rtt);
        let slot = link.slot;
        self.send.set_link_rtt(slot, rtt);
    }

    pub(super) fn copy_report_to_link(&mut self, datagram: &[u8]) {
        for slot in 0..LINK_SLOTS {
            if let Some(queue) = self.link_queue(slot)
                && !queue.push_datagram(datagram.to_vec())
            {
                self.stats.datagrams_dropped_send_full += 1;
            }
        }
    }

    pub(super) fn push_link_rtcp(&mut self, slot: u8, packet: &[u8]) {
        let mut datagram = Vec::with_capacity(MEDIA_DATAGRAM_KIND_LEN + packet.len());
        datagram.push(DATAGRAM_RTCP);
        datagram.extend_from_slice(packet);
        if let Some(queue) = self.link_queue(usize::from(slot))
            && !queue.push_datagram(datagram)
        {
            self.stats.datagrams_dropped_send_full += 1;
        }
    }

    pub(super) fn link_rooms(&self) -> [bool; LINK_SLOTS] {
        std::array::from_fn(|slot| {
            self.links[slot]
                .as_ref()
                .is_some_and(|link| link.transmits.datagram_room())
        })
    }

    pub(super) fn release_held_link_wants(&mut self) {
        let now = self.now;
        for slot in 0..self.links.len() {
            while let Some(wants) = self.links[slot]
                .as_mut()
                .and_then(|link| link.take_held_wants(now))
            {
                let slot = u8::try_from(slot).expect("link slots fit u8");
                self.send.apply_link_wants(slot, wants, now);
            }
        }
    }

    pub(super) fn link_keyframe_deadline(&self) -> Option<Micros> {
        self.links
            .iter()
            .flatten()
            .filter_map(|link| link.keyframe_deadline(self.now))
            .min()
    }
}
