// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::media_contract::AUDIO_RED_TIMESTAMP_OFFSET;
use fluxer_voice_protocol::qos::{
    VOICE_QOS_DENY_CAMERA, VOICE_QOS_DENY_MIC, VOICE_QOS_DENY_SCREEN, VOICE_QOS_DENY_SCREEN_AUDIO,
};
use fluxer_voice_protocol::video_inspect::{
    DaveConformance, DaveNonceOrder, FrameInspection, Layering, NonceOrder, ResolutionReading,
    VideoInspector, parse_dave_trailer,
};
use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;

use crate::qos::SourceSample;
use crate::sfu::ingress_limit::{AudioPrimaryLimit, IngressDecision};
use crate::sfu::session::TrackSource;

pub const QOS_WINDOW: Duration = Duration::from_secs(1);
pub const QOS_EWMA_ALPHA_PERMILLE: u64 = 393;
pub const QOS_EWMA_IDLE_WINDOWS_MAX: u64 = 8;
pub const NODE_KEYFRAME_TAG: Duration = Duration::from_secs(1);
pub const AUDIO_PRIMARY_RING: usize = 8;
pub const KEYFRAME_NOT_KEY_CHARGE_FACTOR: u64 = 3;
pub const QOS_LEVEL_PAUSE: u8 = 5;
pub const QOS_SOURCES: usize = 4;
pub const QOS_TEMPORAL_IDS_MAX: u8 = 8;
pub const TEMPORAL_RATE_IDS: usize = 4;
const TEMPORAL_FPS_SLACK_DIVISOR: u64 = 8;

const PERMILLE: u64 = 1_000;
const BITS_PER_BYTE: u64 = 8;

const FRAME_BOUNDARY_MISORDER_MAX: u16 = 100;

fn sequence_newer(candidate: u16, last: u16) -> bool {
    let distance = candidate.wrapping_sub(last);
    distance != 0 && distance < 1 << 15
}

pub const fn qos_source_index(source: TrackSource) -> Option<usize> {
    match source {
        TrackSource::Mic => Some(0),
        TrackSource::Camera => Some(1),
        TrackSource::ScreenVideo => Some(2),
        TrackSource::ScreenAudio => Some(3),
        TrackSource::Rtx => None,
    }
}

pub const fn qos_deny_bit(source: TrackSource) -> u8 {
    match source {
        TrackSource::Mic => VOICE_QOS_DENY_MIC,
        TrackSource::Camera => VOICE_QOS_DENY_CAMERA,
        TrackSource::ScreenVideo => VOICE_QOS_DENY_SCREEN,
        TrackSource::ScreenAudio => VOICE_QOS_DENY_SCREEN | VOICE_QOS_DENY_SCREEN_AUDIO,
        TrackSource::Rtx => 0,
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct FrameBoundary {
    latest: Option<u32>,
    closed_at: Option<u16>,
    highest_sequence: Option<u16>,
}

impl FrameBoundary {
    pub fn observe(&mut self, timestamp: u32, sequence: u16, marker: bool) -> bool {
        let in_order = self.highest_sequence.is_none_or(|highest| {
            sequence_newer(sequence, highest)
                || highest.wrapping_sub(sequence) > FRAME_BOUNDARY_MISORDER_MAX
        });
        if in_order {
            self.highest_sequence = Some(sequence);
        }
        let start = match self.latest {
            None => true,
            Some(latest) if latest == timestamp => self
                .closed_at
                .is_some_and(|closed| sequence_newer(sequence, closed)),
            Some(_) if in_order => true,
            Some(_) => return false,
        };
        if start {
            self.latest = Some(timestamp);
            self.closed_at = None;
        }
        if marker
            && self
                .closed_at
                .is_none_or(|closed| sequence_newer(sequence, closed))
        {
            self.closed_at = Some(sequence);
        }
        start
    }
}

pub fn packet_dave_nonce(payload: &[u8], frame_bytes: usize) -> Option<(u32, usize)> {
    let trailer = parse_dave_trailer(payload, frame_bytes.max(payload.len()))?;
    Some((trailer.nonce, usize::from(trailer.supplemental_bytes)))
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct FrameCounts {
    pub nonces: u32,
    pub timestamps: u32,
    pub markers: u32,
    pub frames: u32,
    pub dropped: u32,
}

impl FrameCounts {
    pub fn framerate(self) -> u32 {
        if self.nonces > 0 {
            return self.nonces;
        }
        self.timestamps.max(self.markers)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FramePacket {
    pub timestamp: u32,
    pub frame_start: bool,
    pub marker: bool,
    pub sequence: u16,
    pub nonce: Option<u32>,
    pub now: Instant,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct FrameObservation {
    pub newer_nonce: bool,
    pub hidden_frame: bool,
    pub closed_by_marker: bool,
}

const FRAME_START_HISTORY: usize = 8;

#[derive(Debug, Clone, Copy)]
struct FrameStart {
    timestamp: u32,
    matched: bool,
}

#[derive(Debug, Clone)]
struct FrameStarts {
    entries: [Option<FrameStart>; FRAME_START_HISTORY],
    next: usize,
}

impl FrameStarts {
    const fn new() -> Self {
        Self {
            entries: [None; FRAME_START_HISTORY],
            next: 0,
        }
    }

    fn record(&mut self, timestamp: u32) {
        self.entries[self.next] = Some(FrameStart {
            timestamp,
            matched: false,
        });
        self.next = (self.next + 1) % FRAME_START_HISTORY;
    }

    fn claim(&mut self, timestamp: u32) -> bool {
        let unmatched = self
            .entries
            .iter_mut()
            .flatten()
            .find(|start| start.timestamp == timestamp && !start.matched);
        match unmatched {
            Some(start) => {
                start.matched = true;
                true
            }
            None => false,
        }
    }
}

#[derive(Debug, Clone)]
pub struct LayerFrames {
    nonces: DaveNonceOrder,
    last_marker: Option<u16>,
    starts: FrameStarts,
    frame_bytes: usize,
    window_start: Option<Instant>,
    current: FrameCounts,
    last: FrameCounts,
}

impl Default for LayerFrames {
    fn default() -> Self {
        Self::new()
    }
}

impl LayerFrames {
    pub const fn new() -> Self {
        Self {
            nonces: DaveNonceOrder::new(),
            last_marker: None,
            starts: FrameStarts::new(),
            frame_bytes: 0,
            window_start: None,
            current: FrameCounts {
                nonces: 0,
                timestamps: 0,
                markers: 0,
                frames: 0,
                dropped: 0,
            },
            last: FrameCounts {
                nonces: 0,
                timestamps: 0,
                markers: 0,
                frames: 0,
                dropped: 0,
            },
        }
    }

    fn roll(&mut self, now: Instant) {
        let Some(start) = self.window_start else {
            self.window_start = Some(now);
            return;
        };
        let elapsed = now
            .checked_duration_since(start)
            .expect("frame window time moved backwards");
        if elapsed < QOS_WINDOW {
            return;
        }
        self.last = if elapsed < QOS_WINDOW * 2 {
            self.current
        } else {
            FrameCounts::default()
        };
        self.current = FrameCounts::default();
        self.window_start = Some(now);
    }

    pub fn frame_bytes(&self) -> usize {
        self.frame_bytes
    }

    pub fn add_frame_bytes(&mut self, frame_start: bool, bytes: usize) {
        if frame_start {
            self.frame_bytes = 0;
        }
        self.frame_bytes = self.frame_bytes.saturating_add(bytes);
    }

    pub fn observe(&mut self, packet: FramePacket) -> FrameObservation {
        let FramePacket {
            timestamp,
            frame_start,
            marker,
            sequence,
            nonce,
            now,
        } = packet;
        self.roll(now);
        let mut observation = FrameObservation::default();
        if frame_start {
            self.current.timestamps = self.current.timestamps.saturating_add(1);
            self.starts.record(timestamp);
        }
        if marker
            && self
                .last_marker
                .is_none_or(|last| sequence_newer(sequence, last))
        {
            self.last_marker = Some(sequence);
            self.current.markers = self.current.markers.saturating_add(1);
            observation.closed_by_marker = true;
        }
        if let Some(nonce) = nonce
            && self.nonces.observe(nonce) == NonceOrder::Newer
        {
            self.current.nonces = self.current.nonces.saturating_add(1);
            observation.newer_nonce = true;
            observation.hidden_frame = !self.starts.claim(timestamp);
        }
        observation
    }

    pub fn record_frame(&mut self, decision: IngressDecision, now: Instant) {
        self.roll(now);
        self.current.frames = self.current.frames.saturating_add(1);
        if !decision.admitted() {
            self.current.dropped = self.current.dropped.saturating_add(1);
        }
    }

    pub fn last_window(&mut self, now: Instant) -> FrameCounts {
        self.roll(now);
        self.last
    }

    pub fn settled_framerate(&self, now: Instant) -> u32 {
        let Some(start) = self.window_start else {
            return 0;
        };
        match now.checked_duration_since(start) {
            Some(elapsed) if elapsed >= QOS_WINDOW * 2 => 0,
            Some(elapsed) if elapsed >= QOS_WINDOW => self.current.framerate(),
            _ => self.last.framerate(),
        }
    }
}

#[derive(Debug, Clone, Default)]
pub struct TemporalBytes {
    frame: Option<usize>,
    window_start: Option<Instant>,
    current: [u64; TEMPORAL_RATE_IDS],
    last: [u64; TEMPORAL_RATE_IDS],
    current_frames: [u32; TEMPORAL_RATE_IDS],
    last_frames: [u32; TEMPORAL_RATE_IDS],
}

impl TemporalBytes {
    pub fn observe(
        &mut self,
        frame_start: bool,
        layering: Option<Layering>,
        bytes: usize,
        now: Instant,
    ) {
        self.roll(now);
        if frame_start {
            self.frame = match layering {
                Some(Layering::TemporalId(temporal_id)) => {
                    Some(usize::from(temporal_id).min(TEMPORAL_RATE_IDS - 1))
                }
                Some(Layering::ReferenceIdc(0)) => Some(1),
                Some(Layering::ReferenceIdc(_)) => Some(0),
                Some(Layering::Unknown) | None => None,
            };
            if let Some(index) = self.frame {
                self.current_frames[index] = self.current_frames[index].saturating_add(1);
            }
        }
        if let Some(index) = self.frame {
            let bytes = u64::try_from(bytes).expect("a packet size fits u64");
            self.current[index] = self.current[index].saturating_add(bytes);
        }
    }

    fn roll(&mut self, now: Instant) {
        let Some(start) = self.window_start else {
            self.window_start = Some(now);
            return;
        };
        let elapsed = now.saturating_duration_since(start);
        if elapsed < QOS_WINDOW {
            return;
        }
        let adjacent = elapsed < QOS_WINDOW * 2;
        self.last = if adjacent {
            self.current
        } else {
            [0; TEMPORAL_RATE_IDS]
        };
        self.last_frames = if adjacent {
            self.current_frames
        } else {
            [0; TEMPORAL_RATE_IDS]
        };
        self.current = [0; TEMPORAL_RATE_IDS];
        self.current_frames = [0; TEMPORAL_RATE_IDS];
        self.window_start = Some(now);
    }

    fn settled(&self, now: Instant) -> Option<&[u64; TEMPORAL_RATE_IDS]> {
        let elapsed = now.saturating_duration_since(self.window_start?);
        if elapsed < QOS_WINDOW {
            Some(&self.last)
        } else if elapsed < QOS_WINDOW * 2 {
            Some(&self.current)
        } else {
            None
        }
    }

    fn settled_frames(&self, now: Instant) -> Option<&[u32; TEMPORAL_RATE_IDS]> {
        let elapsed = now.saturating_duration_since(self.window_start?);
        if elapsed < QOS_WINDOW {
            Some(&self.last_frames)
        } else if elapsed < QOS_WINDOW * 2 {
            Some(&self.current_frames)
        } else {
            None
        }
    }

    pub fn temporal_id_for_fps(&self, max_fps: u16, now: Instant) -> Option<u8> {
        let frames = self.settled_frames(now)?;
        let top = frames.iter().rposition(|frames| *frames > 0)?;
        let fps = u64::from(max_fps) + u64::from(max_fps) / TEMPORAL_FPS_SLACK_DIVISOR;
        let window_ms = u64::try_from(QOS_WINDOW.as_millis()).expect("the QoS window fits u64");
        let limit = u32::try_from(fps * window_ms / 1_000).unwrap_or(u32::MAX);
        let mut through = 0u32;
        let mut chosen = 0;
        for (temporal_id, frames) in frames.iter().enumerate().take(top + 1) {
            through = through.saturating_add(*frames);
            if through > limit {
                break;
            }
            chosen = temporal_id;
        }
        (chosen < top).then(|| u8::try_from(chosen).expect("a temporal rate index fits u8"))
    }

    pub fn top_temporal_id(&self, now: Instant) -> Option<u8> {
        let bytes = self.settled(now)?;
        let top = bytes.iter().rposition(|bytes| *bytes > 0)?;
        (top > 0).then(|| u8::try_from(top).expect("a temporal rate index fits u8"))
    }

    pub fn rate_through(&self, temporal_id: u8, layer_bps: u32, now: Instant) -> Option<u32> {
        let bytes = self.settled(now)?;
        let total: u64 = bytes.iter().sum();
        if total == 0 {
            return None;
        }
        let through = usize::from(temporal_id).min(TEMPORAL_RATE_IDS - 1);
        let included: u64 = bytes[..=through].iter().sum();
        let rate = u128::from(layer_bps) * u128::from(included) / u128::from(total);
        Some(u32::try_from(rate).expect("a share of a u32 rate fits u32"))
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ResolutionOutcome {
    Within,
    Over,
    Hidden,
    Unknown,
}

impl ResolutionOutcome {
    pub const fn label(self) -> &'static str {
        match self {
            Self::Within => "within",
            Self::Over => "over",
            Self::Hidden => "hidden",
            Self::Unknown => "unknown",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VerifiedLayer {
    pub pixels: u64,
    pub long_edge: u32,
    pub height: u32,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct LayerGrantSize {
    pub max_pixels: u64,
    pub max_long_edge: u32,
}

#[derive(Clone)]
pub struct LayerIngress {
    pub source: TrackSource,
    pub frames: LayerFrames,
    pub size: LayerGrantSize,
    pub shed: bool,
    pub granted_zero: bool,
    pub verified: Option<VerifiedLayer>,
    pub conformance: Option<DaveConformance>,
    pub temporal_ids: u8,
    pub droppable_seen: bool,
    pub keyframe_violations: u64,
    pub temporal_bytes: TemporalBytes,
    inspector: Option<VideoInspector>,
}

impl std::fmt::Debug for LayerIngress {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LayerIngress")
            .field("source", &self.source)
            .field("frames", &self.frames)
            .field("size", &self.size)
            .field("shed", &self.shed)
            .field("granted_zero", &self.granted_zero)
            .field("verified", &self.verified)
            .field("conformance", &self.conformance)
            .field("temporal_ids", &self.temporal_ids)
            .field("droppable_seen", &self.droppable_seen)
            .field("keyframe_violations", &self.keyframe_violations)
            .field("temporal_bytes", &self.temporal_bytes)
            .field("codec", &self.inspector.as_ref().map(VideoInspector::codec))
            .finish()
    }
}

impl LayerIngress {
    pub fn new(source: TrackSource) -> Self {
        assert!(source.is_video());
        Self {
            source,
            frames: LayerFrames::new(),
            size: LayerGrantSize::default(),
            shed: false,
            granted_zero: false,
            verified: None,
            conformance: None,
            temporal_ids: 0,
            droppable_seen: false,
            keyframe_violations: 0,
            temporal_bytes: TemporalBytes::default(),
            inspector: None,
        }
    }

    pub fn inspector(&mut self, codec: VideoRtpCodec) -> &mut VideoInspector {
        if self
            .inspector
            .as_ref()
            .is_none_or(|inspector| inspector.codec() != codec)
        {
            self.inspector = Some(VideoInspector::new(codec));
            self.verified = None;
            self.conformance = None;
        }
        self.inspector
            .as_mut()
            .expect("layer inspector exists after codec selection")
    }

    pub fn record_layering(&mut self, layering: Layering) {
        match layering {
            Layering::TemporalId(temporal_id) => {
                if temporal_id < QOS_TEMPORAL_IDS_MAX {
                    self.temporal_ids |= 1 << temporal_id;
                }
                self.droppable_seen |= temporal_id > 0;
            }
            Layering::ReferenceIdc(reference_idc) => {
                self.droppable_seen |= reference_idc == 0;
            }
            Layering::Unknown => {}
        }
    }

    pub fn record_inspection(&mut self, inspection: &FrameInspection) {
        self.conformance = Some(inspection.conformance);
        self.record_layering(inspection.layering);
        match inspection.resolution {
            ResolutionReading::Verified(resolution) => {
                self.verified = Some(VerifiedLayer {
                    pixels: resolution.pixels(),
                    long_edge: resolution.long_edge(),
                    height: resolution.height,
                });
            }
            ResolutionReading::BilledMaximum {
                resolution,
                pixels,
                long_edge,
            } => {
                self.verified = Some(VerifiedLayer {
                    pixels,
                    long_edge,
                    height: resolution.height,
                });
            }
            ResolutionReading::Opaque | ResolutionReading::Hidden => self.verified = None,
        }
    }

    pub fn resolution_outcome(&self, reading: ResolutionReading) -> ResolutionOutcome {
        match reading.billed() {
            Some((pixels, long_edge)) => {
                let over_pixels = self.size.max_pixels > 0 && pixels > self.size.max_pixels;
                let over_edge = self.size.max_long_edge > 0 && long_edge > self.size.max_long_edge;
                if over_pixels || over_edge {
                    ResolutionOutcome::Over
                } else {
                    ResolutionOutcome::Within
                }
            }
            None if reading == ResolutionReading::Hidden => ResolutionOutcome::Hidden,
            None => ResolutionOutcome::Unknown,
        }
    }

    pub fn opaque(&self) -> bool {
        self.conformance
            .is_some_and(|conformance| !conformance.readable())
    }
}

pub const fn qos_codec_label(codec: VideoRtpCodec) -> &'static str {
    match codec {
        VideoRtpCodec::Vp8 => "vp8",
        VideoRtpCodec::Vp9 => "vp9",
        VideoRtpCodec::H264 => "h264",
        VideoRtpCodec::H265 => "h265",
        VideoRtpCodec::Av1 => "av1",
    }
}

pub const fn qos_conformance_label(conformance: DaveConformance) -> &'static str {
    match conformance {
        DaveConformance::Conformant => "conformant",
        DaveConformance::Passthrough => "passthrough",
        DaveConformance::OpaqueFallback => "opaque_fallback",
        DaveConformance::Nonconformant | DaveConformance::Hidden => "nonconformant",
    }
}

#[derive(Debug, Clone, Copy, Default)]
pub struct SourceMeter {
    window_start: Option<Instant>,
    window_bytes: u64,
    ewma_bps: u64,
    primed: bool,
}

impl SourceMeter {
    pub fn add(&mut self, bytes: u64, now: Instant) {
        self.roll(now);
        self.window_bytes = self.window_bytes.saturating_add(bytes);
    }

    pub fn bps(&mut self, now: Instant) -> u64 {
        self.roll(now);
        self.ewma_bps
    }

    fn fold(&mut self, sample_bps: u64) {
        if !self.primed {
            self.ewma_bps = sample_bps;
            self.primed = true;
            return;
        }
        let kept = u128::from(self.ewma_bps) * u128::from(PERMILLE - QOS_EWMA_ALPHA_PERMILLE);
        let added = u128::from(sample_bps) * u128::from(QOS_EWMA_ALPHA_PERMILLE);
        self.ewma_bps = u64::try_from((kept + added) / u128::from(PERMILLE)).unwrap_or(u64::MAX);
    }

    fn roll(&mut self, now: Instant) {
        let Some(start) = self.window_start else {
            self.window_start = Some(now);
            return;
        };
        let elapsed = now
            .checked_duration_since(start)
            .expect("source meter time moved backwards");
        let windows = elapsed.as_nanos() / QOS_WINDOW.as_nanos();
        if windows == 0 {
            return;
        }
        self.fold(self.window_bytes.saturating_mul(BITS_PER_BYTE));
        let idle = u64::try_from(windows - 1)
            .unwrap_or(u64::MAX)
            .min(QOS_EWMA_IDLE_WINDOWS_MAX);
        for _ in 0..idle {
            self.fold(0);
        }
        self.window_bytes = 0;
        let advanced = u32::try_from(windows).unwrap_or(u32::MAX);
        self.window_start = Some(
            start
                .checked_add(QOS_WINDOW.saturating_mul(advanced))
                .unwrap_or(now)
                .min(now),
        );
    }
}

#[derive(Debug, Clone, Copy)]
pub struct AudioRedCheck {
    pub timestamp: u32,
    pub primary_len: usize,
    pub redundant_len: usize,
}

#[derive(Debug, Clone, Default)]
pub struct AudioIngress {
    limit: Option<AudioPrimaryLimit>,
    pending: Option<(u32, Instant)>,
    ring: [(u32, usize); AUDIO_PRIMARY_RING],
    ring_len: usize,
    ring_next: usize,
    pub stripped: u64,
    pub policed: u64,
}

impl AudioIngress {
    pub fn set_cap(&mut self, cap_bps: u32, grace_until: Option<Instant>, now: Instant) {
        let current = self.cap_bps();
        let decrease = match current {
            None => cap_bps != 0,
            Some(current) => cap_bps != 0 && cap_bps < current,
        };
        match grace_until {
            Some(until) if decrease && until > now => {
                let until = match self.pending {
                    Some((pending_bps, pending_until)) if pending_bps == cap_bps => {
                        pending_until.min(until)
                    }
                    _ => until,
                };
                self.pending = Some((cap_bps, until));
            }
            _ => {
                self.pending = None;
                self.install_cap(cap_bps, now);
            }
        }
    }

    fn install_cap(&mut self, cap_bps: u32, now: Instant) {
        if cap_bps == 0 {
            self.limit = None;
            return;
        }
        match self.limit.as_mut() {
            Some(limit) => limit.retune(cap_bps, now),
            None => self.limit = Some(AudioPrimaryLimit::new(cap_bps, now)),
        }
    }

    fn settle(&mut self, now: Instant) {
        if let Some((cap_bps, until)) = self.pending
            && now >= until
        {
            self.pending = None;
            self.install_cap(cap_bps, now);
        }
    }

    pub fn cap_bps(&self) -> Option<u32> {
        self.limit.as_ref().map(AudioPrimaryLimit::cap_bps)
    }

    pub fn police(&mut self, codec_bytes: u64, now: Instant) -> IngressDecision {
        self.settle(now);
        let Some(limit) = self.limit.as_mut() else {
            return IngressDecision::Allow;
        };
        let decision = limit.charge(codec_bytes, now);
        if !decision.admitted() {
            self.policed = self.policed.saturating_add(1);
        }
        decision
    }

    fn primary_len_at(&self, timestamp: u32) -> Option<usize> {
        self.ring[..self.ring_len]
            .iter()
            .find(|(at, _)| *at == timestamp)
            .map(|(_, len)| *len)
    }

    fn record_primary(&mut self, timestamp: u32, len: usize) {
        if let Some(entry) = self.ring[..self.ring_len]
            .iter_mut()
            .find(|(at, _)| *at == timestamp)
        {
            entry.1 = len;
            return;
        }
        self.ring[self.ring_next] = (timestamp, len);
        self.ring_next = (self.ring_next + 1) % AUDIO_PRIMARY_RING;
        self.ring_len = (self.ring_len + 1).min(AUDIO_PRIMARY_RING);
    }

    fn largest_primary(&self) -> Option<usize> {
        self.ring[..self.ring_len].iter().map(|(_, len)| *len).max()
    }

    pub fn redundancy_matches_primary_only(&mut self, timestamp: u32, primary_len: usize) {
        self.record_primary(timestamp, primary_len);
    }

    pub fn redundancy_matches(&mut self, check: AudioRedCheck) -> bool {
        let AudioRedCheck {
            timestamp,
            primary_len,
            redundant_len,
        } = check;
        let redundant_at = timestamp.wrapping_sub(u32::from(AUDIO_RED_TIMESTAMP_OFFSET));
        let keep = match self.primary_len_at(redundant_at) {
            Some(len) => len == redundant_len,
            None => self
                .largest_primary()
                .is_some_and(|largest| redundant_len <= largest),
        };
        if keep && self.primary_len_at(redundant_at).is_none() {
            self.record_primary(redundant_at, redundant_len);
        }
        self.record_primary(timestamp, primary_len);
        if !keep {
            self.stripped = self.stripped.saturating_add(1);
        }
        keep
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct SourceQosLevel {
    pub level: u8,
    pub shed_layers: u8,
    pub pace_permille: u16,
    pub thin_framerate: u32,
}

#[derive(Debug, Clone, Default)]
pub struct SessionIngressQos {
    pub applied: bool,
    pub deny: u8,
    pub levels: [SourceQosLevel; QOS_SOURCES],
    pub layers: HashMap<u32, LayerIngress>,
    pub meters: [SourceMeter; QOS_SOURCES],
    pub mic: AudioIngress,
    pub screen_audio: AudioIngress,
}

impl SessionIngressQos {
    pub fn denies(&self, source: TrackSource) -> bool {
        let bit = qos_deny_bit(source);
        bit != 0 && self.deny & bit != 0
    }

    pub fn level(&self, source: TrackSource) -> SourceQosLevel {
        qos_source_index(source).map_or_else(SourceQosLevel::default, |index| self.levels[index])
    }

    pub fn paused(&self, source: TrackSource) -> bool {
        self.level(source).level >= QOS_LEVEL_PAUSE
    }

    pub fn audio_mut(&mut self, source: TrackSource) -> Option<&mut AudioIngress> {
        match source {
            TrackSource::Mic => Some(&mut self.mic),
            TrackSource::ScreenAudio => Some(&mut self.screen_audio),
            TrackSource::Camera | TrackSource::ScreenVideo | TrackSource::Rtx => None,
        }
    }

    pub fn layer(&self, ssrc: u32) -> Option<&LayerIngress> {
        self.layers.get(&ssrc)
    }

    pub fn layer_mut(&mut self, source: TrackSource, ssrc: u32) -> &mut LayerIngress {
        self.layers
            .entry(ssrc)
            .or_insert_with(|| LayerIngress::new(source))
    }

    pub fn meter(&mut self, source: TrackSource, bytes: u64, now: Instant) {
        if let Some(index) = qos_source_index(source) {
            self.meters[index].add(bytes, now);
        }
    }

    pub fn ingress_bps(&mut self, source: TrackSource, now: Instant) -> u64 {
        qos_source_index(source).map_or(0, |index| self.meters[index].bps(now))
    }

    pub fn retain_layers(&mut self, live: impl Fn(u32) -> bool) {
        self.layers.retain(|ssrc, _| live(*ssrc));
    }

    pub fn sample(
        &mut self,
        source: TrackSource,
        layer_ssrcs: &[u32],
        now: Instant,
    ) -> SourceSample {
        let ingress_bps = self.ingress_bps(source, now);
        let mut sample = SourceSample {
            ingress_bps,
            ..SourceSample::default()
        };
        let mut frames = 0u64;
        let mut dropped = 0u64;
        for ssrc in layer_ssrcs {
            let Some(layer) = self.layers.get_mut(ssrc) else {
                continue;
            };
            let counts = layer.frames.last_window(now);
            if counts.frames == 0 && counts.nonces == 0 {
                continue;
            }
            sample.active_layers = sample.active_layers.saturating_add(1);
            sample.framerate = sample.framerate.max(counts.framerate());
            sample.droppable_frames |= layer.droppable_seen;
            sample.opaque |= layer.opaque();
            frames += u64::from(counts.frames);
            dropped += u64::from(counts.dropped);
            if let Some(verified) = layer.verified {
                sample.verified_pixels = Some(
                    sample
                        .verified_pixels
                        .map_or(verified.pixels, |pixels| pixels.max(verified.pixels)),
                );
                sample.verified_long_edge = Some(
                    sample
                        .verified_long_edge
                        .map_or(verified.long_edge, |edge| edge.max(verified.long_edge)),
                );
                sample.verified_height = Some(
                    sample
                        .verified_height
                        .map_or(verified.height, |height| height.max(verified.height)),
                );
            }
        }
        if let Some(permille) = (dropped * PERMILLE).checked_div(frames) {
            sample.dropped_permille = u32::try_from(permille).unwrap_or(u32::MAX);
        }
        sample
    }
}
