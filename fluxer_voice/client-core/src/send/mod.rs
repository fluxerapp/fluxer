// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod ladder;
mod link;
mod pacer;
mod red;
mod reports;
mod uplink;
pub mod voice;
pub mod wire;

use std::time::Duration;

use bytes::{Bytes, BytesMut};
use fluxer_voice_protocol::direct::DirectGrantEntry;
use fluxer_voice_protocol::media_contract::{
    AUDIO_PAYLOAD_TYPE, AUDIO_RED_BLOCK_LEN_MAX, MEDIA_DATAGRAM_KIND_LEN, MEDIA_DATAGRAM_LEN_MAX,
    RTP_AUDIO_LEVEL_EXTENSION_ID, RTP_AUDIO_RED_PAYLOAD_TYPE,
    RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID, RTP_HEADER_MIN_LEN, RTP_PROBE_PAYLOAD_TYPE,
    RTP_TRANSPORT_CC_EXTENSION_ID, RTP_TRANSPORT_CC_EXTENSION_LEN, RTP_VIDEO_FEC_PAYLOAD_TYPE,
    VOICE_VIDEO_CODECS, VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX,
    VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX,
};
use fluxer_voice_protocol::quic::framing::{
    KeyframeStreamHeader, encode_keyframe_header, write_varint,
};
use fluxer_voice_protocol::quic::protocol::MediaDatagramKind;
use fluxer_voice_protocol::rtp::av1_dd::{
    Av1DependencyDescriptor, av1_dependency_descriptor_extension,
};
use fluxer_voice_protocol::rtp::fec::{
    FEC_HEADER_LEN, FecController, FecEncoder, FecMediaPacket, ProtectionMeter,
};
use fluxer_voice_protocol::rtp::probe_controller::ProbeSend;
use fluxer_voice_protocol::rtp::rtcp_feedback::{
    RtcpFeedbackRef, RtcpFeedbackScratch, RtcpFeedbackVisit, visit_feedback_with_transport_cc,
};
use fluxer_voice_protocol::rtp::{
    RTP_AUDIO_CLOCK_RATE_HZ, RTP_VIDEO_CLOCK_RATE_HZ, RTX_ORIGINAL_SEQUENCE_LEN, RtpFrame,
    RtpOneByteHeaderExtension, RtpRetransmitCache, SenderReportInput, build_sender_report,
    parse_header_view, repaired_rid_extension, retransmit_history, rid_extension,
    transport_cc_extension,
};
use fluxer_voice_protocol::video_rtp::av1_dependency_descriptor::{
    Av1DependencyTracker, Av1FrameDependency, Av1TemplateStructure,
};
use fluxer_voice_protocol::video_rtp::codec::{VideoPacketizationScratch, VideoRtpCodec};
use fluxer_voice_protocol::video_rtp::temporal::{TemporalLayer, TemporalPictureTracker};
pub use ladder::{
    CAMERA_BACKUP_LAYER, CAMERA_FRAMERATE_MAX, LadderRung, LayerPlan, ReadyStream,
    SCREEN_FRAMERATE_MAX, VIDEO_LAYERS_PER_PUBLISHER_MAX, framerate_max, is_camera_backup_layer,
    ladder, layer_for_rid, layer_rid, local_media_from_ready, plan_layers,
};
pub use pacer::{PACE_INTERVAL, PACED_DATAGRAMS_MAX};
use pacer::{PacedDatagrams, Released, Repair, RetransmitBudget};
use reports::SenderClock;
pub use reports::{SENDER_REPORT_ACTIVE_WINDOW, SENDER_REPORT_INTERVAL};
use uplink::UplinkReports;
use voice::{Current, VoiceSend};
use wire::{RtpPacketParts, encode_media_datagram, encode_red_payload, encode_rtp_packet};

use crate::ClientConfig;
use crate::bwe::{
    STREAM_BITRATE_MAX_BPS, TrackTarget, UPLINK_PROBE_DATAGRAM_LEN, UPLINK_PROBE_HEADER_LEN,
    UplinkBwe,
};
use crate::clock::{Micros, deadline_after};
use crate::migrate::{LINK_SLOTS, PathRole};
use crate::recv::budget::CpuPressure;
use crate::session::{
    AudioLimits, AudioSource, LayerLimit, MediaError, SessionStats, SinkWant, SourceLimit,
    SsrcKind, UplinkStats, VIDEO_LAYERS_MAX, VideoFrame, VideoTrack,
};
use crate::transport::EcnCounts;
use crate::transport::queue::TransmitQueue;
use crate::voice::{LossPolicy, OpusSettings, VoiceGate, complexity_for};
#[cfg(feature = "direct")]
pub(crate) use link::MESH_UPLINK_SEED_BPS;
use link::{
    LinkAdmit, LinkSend, LinkSent, MESH_OVERUSE_WINDOW, MESH_QUIET_RAISE, MESH_RAISE_PERMILLE,
    MESH_SHARED_KEEP_PERMILLE, MESH_SHARED_LINKS_MIN, MESH_STEP_SPACING, MeshCeiling, audio_index,
    video_index,
};
pub(crate) use red::FeedbackLoss;
use red::{RedHold, write_backlog_blocks};

pub(crate) const NO_SEAL: Option<FrameSeal> = None;

type FrameSeal = fn(&[u8]) -> Result<&'static [u8], MediaError>;

pub const OPUS_DTX_FRAME_BYTES_MAX: usize = 2;

pub(crate) const AUDIO_LEVEL_VOICE_BIT: u8 = 0x80;

pub const AUDIO_FRAME_TIMESTAMP_STEP: u32 = 960;

const AUDIO_FRAME_DURATION: Duration = Duration::from_millis(20);

pub const MOVE_PROBE_INTERVAL: Duration = AUDIO_FRAME_DURATION;

pub const MOVE_PROBE_PADDING_LEN: u8 = 255;

const RTP_PADDING_BIT: u8 = 0x20;

pub const AUDIO_LEVEL_SILENCE_DBOV: u8 = 127;

pub const LOCAL_KEYFRAME_REQUEST_INTERVAL: Duration = Duration::from_millis(500);

const LINK_AUDIO_RESERVE_BPS: u32 = 64_000;

const LOCAL_VIDEO_LAYERS_MAX: usize = 2 * VIDEO_LAYERS_MAX as usize;

const RTP_ONE_BYTE_EXTENSION_HEADER_LEN: usize = 4;

const FEC_RTP_HEADER_LEN: usize = RTP_HEADER_MIN_LEN + 2 * RTP_ONE_BYTE_EXTENSION_HEADER_LEN;

const _: () = assert!(LOCAL_VIDEO_LAYERS_MAX <= u8::BITS as usize);

struct AudioSender {
    source: AudioSource,
    ssrc: Option<u32>,
    sequence: u16,
    timestamp: Option<u32>,
    stepped_at: Option<Micros>,
    resumed: bool,
    previous: Option<Bytes>,
    level_dbov: u8,
    report: Option<SenderClock>,
}

impl AudioSender {
    fn new(source: AudioSource, config: &ClientConfig) -> Self {
        let ssrc = local_ssrc(config, SsrcKind::Audio(source));
        Self {
            source,
            ssrc,
            sequence: 0,
            timestamp: None,
            stepped_at: None,
            resumed: false,
            previous: None,
            level_dbov: AUDIO_LEVEL_SILENCE_DBOV,
            report: ssrc.map(|ssrc| SenderClock::new(ssrc, RTP_AUDIO_CLOCK_RATE_HZ)),
        }
    }

    fn step(&mut self, now: Micros) -> u32 {
        let frames = if core::mem::take(&mut self.resumed) {
            self.stepped_at
                .and_then(|at| now.checked_duration_since(at))
                .map_or(1, |idle| {
                    (idle.as_micros() / AUDIO_FRAME_DURATION.as_micros()).max(1)
                })
        } else {
            1
        };
        let timestamp = self.timestamp.map_or_else(
            || rtp_timestamp(now),
            |timestamp| {
                timestamp.wrapping_add((frames as u32).wrapping_mul(AUDIO_FRAME_TIMESTAMP_STEP))
            },
        );
        self.timestamp = Some(timestamp);
        self.stepped_at = Some(now);
        if let Some(report) = &mut self.report {
            let captured_at = Micros(
                now.0
                    .saturating_sub(AUDIO_FRAME_DURATION.as_micros() as u64),
            );
            report.on_capture(timestamp, captured_at);
        }
        timestamp
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct AudioPacket {
    pub(crate) timestamp: u32,
    pub(crate) marker: bool,
    pub(crate) level: u8,
}

impl AudioPacket {
    pub(crate) fn voice(timestamp: u32, marker: bool, level_dbov: u8, voice: bool) -> Self {
        assert!(level_dbov <= AUDIO_LEVEL_SILENCE_DBOV);
        let level = if voice {
            level_dbov | AUDIO_LEVEL_VOICE_BIT
        } else {
            level_dbov
        };
        Self {
            timestamp,
            marker,
            level,
        }
    }
}

fn transport_cc_value_offset(extensions: &[RtpOneByteHeaderExtension]) -> usize {
    let last = extensions.last().expect("a paced packet has transport-cc");
    assert_eq!(last.id, RTP_TRANSPORT_CC_EXTENSION_ID);
    let elements: usize = extensions
        .iter()
        .flat_map(|set| (0..set.extension_count()).filter_map(move |index| set.extension_at(index)))
        .map(|extension| 1 + extension.value_len())
        .sum();
    RTP_HEADER_MIN_LEN + RTP_ONE_BYTE_EXTENSION_HEADER_LEN + elements
        - RTP_TRANSPORT_CC_EXTENSION_LEN
}

fn rtp_timestamp(now: Micros) -> u32 {
    (u128::from(now.0) * 48 / 1_000) as u32
}

struct VideoLayerSender {
    track: VideoTrack,
    layer: u8,
    ssrc: u32,
    rtx_ssrc: Option<u32>,
    rid: Option<RtpOneByteHeaderExtension>,
    repaired_rid: Option<RtpOneByteHeaderExtension>,
    sequence: u16,
    link_packets: u16,
    hosted_floor: Option<(u16, u32)>,
    rtx_sequence: u16,
    codec: Option<VideoRtpCodec>,
    continuous: bool,
    temporal_layers: u8,
    pictures: TemporalPictureTracker,
    dependencies: Av1DependencyTracker,
    keyframe_requested_at: Option<Micros>,
    report: SenderClock,
    fec: FecEncoder,
    last_timestamp: Option<u32>,
    frame_rate: f64,
    framed_at: Option<Micros>,
}

const FEC_FRAME_RATE_DEFAULT: f64 = 30.0;
const FEC_FRAME_RATE_SMOOTHING: f64 = 0.9;

impl VideoLayerSender {
    fn observe_frame(&mut self, timestamp: u32) {
        if let Some(last) = self.last_timestamp {
            let step = timestamp.wrapping_sub(last);
            if step > 0 && step < RTP_VIDEO_CLOCK_RATE_HZ {
                let rate = f64::from(RTP_VIDEO_CLOCK_RATE_HZ) / f64::from(step);
                self.frame_rate = FEC_FRAME_RATE_SMOOTHING * self.frame_rate
                    + (1.0 - FEC_FRAME_RATE_SMOOTHING) * rate;
            }
        }
        self.last_timestamp = Some(timestamp);
    }
}

fn local_ssrc(config: &ClientConfig, kind: SsrcKind) -> Option<u32> {
    config
        .local_ssrcs
        .iter()
        .find(|assignment| assignment.kind == kind)
        .map(|assignment| assignment.ssrc)
}

fn codec_payload_types(codec: VideoRtpCodec) -> (u8, u8) {
    let reference = VOICE_VIDEO_CODECS
        .iter()
        .find(|reference| reference.codec_id == codec as u8)
        .expect("every video codec has a payload type");
    (reference.payload_type, reference.rtx_payload_type)
}

fn rtx_payload_type(payload_type: u8) -> Option<u8> {
    VOICE_VIDEO_CODECS
        .iter()
        .find(|reference| reference.payload_type == payload_type)
        .map(|reference| reference.rtx_payload_type)
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct LayerSet(u8);

impl LayerSet {
    fn insert(&mut self, index: usize) {
        assert!(index < LOCAL_VIDEO_LAYERS_MAX);
        self.0 |= 1 << index;
    }

    fn take(&mut self) -> Self {
        std::mem::take(self)
    }

    fn indices(self) -> impl Iterator<Item = usize> {
        (0..LOCAL_VIDEO_LAYERS_MAX).filter(move |index| self.0 & (1 << index) != 0)
    }
}

struct Lane {
    paced: PacedDatagrams,
    retransmit_budget: RetransmitBudget,
    transport_cc_sequence: u16,
    datagram_len_max: usize,
    last_sent: Option<Micros>,
    red: RedHold,
}

impl Lane {
    fn new(pacing_bps: u32) -> Self {
        Self {
            paced: PacedDatagrams::new(pacing_bps),
            retransmit_budget: RetransmitBudget::new(),
            transport_cc_sequence: 0,
            datagram_len_max: MEDIA_DATAGRAM_LEN_MAX,
            last_sent: None,
            red: RedHold::new(),
        }
    }

    fn peek_transport_cc(&self) -> RtpOneByteHeaderExtension {
        transport_cc_extension(self.transport_cc_sequence)
            .expect("every sequence fits the transport-cc extension")
    }

    fn commit_transport_cc(&mut self) {
        self.transport_cc_sequence = self.transport_cc_sequence.wrapping_add(1);
    }
}

#[derive(Debug, Clone, Copy)]
struct TrackRoute {
    role: PathRole,
    pending: bool,
    last_timestamp: Option<u32>,
}

impl TrackRoute {
    const PRIMARY: Self = Self {
        role: PathRole::Primary,
        pending: false,
        last_timestamp: None,
    };
}

pub(crate) struct LaneQueues<'q> {
    pub(crate) primary: &'q mut TransmitQueue,
    pub(crate) moving: Option<&'q mut TransmitQueue>,
    pub(crate) links: [Option<&'q mut TransmitQueue>; LINK_SLOTS],
}

impl LaneQueues<'_> {
    fn get(&mut self, role: PathRole) -> Option<&mut TransmitQueue> {
        match role {
            PathRole::Primary => Some(&mut *self.primary),
            PathRole::Moving => self.moving.as_deref_mut(),
            PathRole::Link(slot) => self
                .links
                .get_mut(usize::from(slot))
                .and_then(|queue| queue.as_deref_mut()),
        }
    }
}

fn link_role(slot: usize) -> PathRole {
    PathRole::Link(u8::try_from(slot).expect("link slots fit u8"))
}

struct VideoOut {
    role: PathRole,
    ssrc: u32,
    payload_type: u8,
    first: u16,
    timestamp: u32,
    switching: bool,
    stream: Vec<u8>,
}

pub(crate) struct SendPath {
    audio: [AudioSender; 2],
    video: Vec<VideoLayerSender>,
    retransmit: RtpRetransmitCache,
    primary: Lane,
    moving: Option<Lane>,
    links: [Option<LinkSend>; LINK_SLOTS],
    mesh_room: bool,
    mesh: MeshCeiling,
    dual_audio: bool,
    routes: [TrackRoute; 2],
    switched: Vec<VideoTrack>,
    bwe: UplinkBwe,
    uplink: UplinkReports,
    probe_sequence: u16,
    local_ssrcs: Vec<u32>,
    packetization: VideoPacketizationScratch,
    rtcp: Box<RtcpFeedbackScratch>,
    rtx_payload: BytesMut,
    keyframe_requests: LayerSet,
    publishing: bool,
    voice: VoiceSend,
    loss: LossPolicy,
    pressure: CpuPressure,
    opus_reported: Option<OpusSettings>,
    fec: FecController,
    video_fec: bool,
    protection: ProtectionMeter,
}

fn track_index(track: VideoTrack) -> usize {
    match track {
        VideoTrack::Camera => 0,
        VideoTrack::Screen => 1,
    }
}

const VIDEO_TRACKS: [VideoTrack; 2] = [VideoTrack::Camera, VideoTrack::Screen];

impl SendPath {
    pub(crate) fn new(config: &ClientConfig) -> Self {
        let mut video = Vec::with_capacity(LOCAL_VIDEO_LAYERS_MAX);
        for assignment in &config.local_ssrcs {
            let SsrcKind::Video { track, layer } = assignment.kind else {
                continue;
            };
            let rid = ladder::layer_rid(track, layer).map(|rid| {
                rid_extension(rid.as_bytes()).expect("every ladder RID fits the RID extension")
            });
            let repaired_rid = ladder::layer_rid(track, layer).map(|rid| {
                repaired_rid_extension(rid.as_bytes())
                    .expect("every ladder RID fits the repaired RID extension")
            });
            video.push(VideoLayerSender {
                track,
                layer,
                ssrc: assignment.ssrc,
                rtx_ssrc: local_ssrc(config, SsrcKind::Rtx { track, layer }),
                rid,
                repaired_rid,
                sequence: 0,
                link_packets: 0,
                hosted_floor: None,
                rtx_sequence: 0,
                codec: None,
                continuous: false,
                temporal_layers: TemporalLayer::SINGLE.count(),
                pictures: TemporalPictureTracker::new(),
                dependencies: Av1DependencyTracker::new(),
                keyframe_requested_at: None,
                report: SenderClock::new(assignment.ssrc, RTP_VIDEO_CLOCK_RATE_HZ),
                fec: FecEncoder::new(),
                last_timestamp: None,
                frame_rate: FEC_FRAME_RATE_DEFAULT,
                framed_at: None,
            });
        }
        assert!(video.len() <= LOCAL_VIDEO_LAYERS_MAX);
        let bwe = UplinkBwe::new(config);
        Self {
            audio: [
                AudioSender::new(AudioSource::Microphone, config),
                AudioSender::new(AudioSource::ScreenAudio, config),
            ],
            video,
            retransmit: RtpRetransmitCache::new(),
            primary: Lane::new(bwe.initial_pacing_bps()),
            moving: None,
            links: [const { None }; LINK_SLOTS],
            mesh_room: false,
            mesh: MeshCeiling::new(),
            dual_audio: false,
            routes: [TrackRoute::PRIMARY; 2],
            switched: Vec::with_capacity(VIDEO_TRACKS.len()),
            bwe,
            uplink: UplinkReports::new(config),
            probe_sequence: 0,
            local_ssrcs: config
                .local_ssrcs
                .iter()
                .map(|assignment| assignment.ssrc)
                .collect(),
            packetization: VideoPacketizationScratch::new(VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX),
            rtcp: Box::default(),
            rtx_payload: BytesMut::with_capacity(MEDIA_DATAGRAM_LEN_MAX),
            keyframe_requests: LayerSet::default(),
            publishing: !config.receive_only(),
            voice: VoiceSend::new(),
            loss: LossPolicy::default(),
            pressure: CpuPressure::Nominal,
            opus_reported: Some(OpusSettings::default()),
            fec: FecController::new(),
            video_fec: false,
            protection: ProtectionMeter::new(),
        }
    }

    pub(crate) fn set_video_fec(&mut self, negotiated: bool) {
        self.video_fec = negotiated;
        if !negotiated {
            for sender in &mut self.video {
                sender.fec.set_params(None);
                sender.fec.reset();
            }
            self.reset_protection();
        }
    }

    fn reset_protection(&mut self) {
        self.protection = ProtectionMeter::new();
        self.bwe.set_protection_share(0.0);
    }

    pub(crate) fn opus_settings(&self) -> OpusSettings {
        OpusSettings {
            complexity: complexity_for(self.pressure),
            packet_loss_perc: self.loss.packet_loss_perc(),
            dtx: self.voice.dtx(),
        }
    }

    pub(crate) fn set_cpu_pressure(&mut self, pressure: CpuPressure) {
        self.pressure = pressure;
    }

    pub(crate) fn take_opus_settings(&mut self) -> Option<OpusSettings> {
        let settings = self.opus_settings();
        if self.opus_reported == Some(settings) {
            return None;
        }
        self.opus_reported = Some(settings);
        Some(settings)
    }

    pub(crate) fn set_round_trip_time(&mut self, rtt: Option<Duration>) {
        if let Some(rtt) = rtt {
            self.bwe.set_rtt(PathRole::Primary, rtt);
        }
        self.fec.set_round_trip_time(rtt);
        let history = retransmit_history(rtt);
        if history == self.retransmit.history() {
            return;
        }
        self.retransmit.set_history(history);
        self.size_retransmit_history();
    }

    fn size_retransmit_history(&mut self) {
        for index in 0..self.video.len() {
            let sender = &self.video[index];
            let wanted = self.publishing && self.bwe.viewer_wants_layer(sender.track, sender.layer);
            if wanted || self.retransmit.capacity_of(sender.ssrc).is_some() {
                self.reserve_retransmit_history(index);
            }
        }
    }

    fn reserve_retransmit_history(&mut self, index: usize) {
        let sender = &self.video[index];
        let ceiling = self
            .bwe
            .layer_ceiling_bps(sender.track, sender.layer)
            .unwrap_or(STREAM_BITRATE_MAX_BPS);
        self.retransmit
            .reserve(sender.ssrc, u64::from(ceiling))
            .expect("a local video ssrc is never zero");
    }

    pub(crate) fn uplink_stats(&self) -> UplinkStats {
        self.uplink.stats()
    }

    pub(crate) fn publishing(&self) -> bool {
        self.publishing
    }

    pub(crate) fn stop_publishing(&mut self, now: Micros) {
        assert!(self.publishing);
        self.publishing = false;
        self.primary.paced.clear();
        if let Some(lane) = self.moving.as_mut() {
            lane.paced.clear();
        }
        for link in self.links.iter_mut().flatten() {
            link.lane.paced.clear();
        }
        self.retransmit.empty();
        self.keyframe_requests = LayerSet::default();
        self.bwe.end_suspensions(now);
        for sender in &mut self.audio {
            sender.previous = None;
            sender.timestamp = None;
            if let Some(report) = &mut sender.report {
                report.stop();
            }
        }
        for sender in &mut self.video {
            sender.continuous = false;
            sender.keyframe_requested_at = None;
            sender.report.stop();
        }
        self.reset_protection();
    }

    pub(crate) fn resume_publishing(&mut self) {
        assert!(!self.publishing);
        assert!(self.video.iter().all(|sender| !sender.continuous));
        self.publishing = true;
        self.size_retransmit_history();
    }

    fn lane(&self, role: PathRole) -> Option<&Lane> {
        match role {
            PathRole::Primary => Some(&self.primary),
            PathRole::Moving => self.moving.as_ref(),
            PathRole::Link(slot) => self.link(slot).map(|link| &link.lane),
        }
    }

    fn link(&self, slot: u8) -> Option<&LinkSend> {
        self.links.get(usize::from(slot)).and_then(Option::as_ref)
    }

    fn link_mut(&mut self, slot: u8) -> Option<&mut LinkSend> {
        self.links
            .get_mut(usize::from(slot))
            .and_then(Option::as_mut)
    }

    fn lane_mut(&mut self, role: PathRole) -> Option<&mut Lane> {
        match role {
            PathRole::Primary => Some(&mut self.primary),
            PathRole::Moving => self.moving.as_mut(),
            PathRole::Link(slot) => self.link_mut(slot).map(|link| &mut link.lane),
        }
    }

    pub(crate) fn set_datagram_len_max(&mut self, role: PathRole, len: Option<usize>) {
        if let Some(lane) = self.lane_mut(role) {
            lane.datagram_len_max = len.map_or(MEDIA_DATAGRAM_LEN_MAX, |len| {
                len.min(MEDIA_DATAGRAM_LEN_MAX)
            });
        }
    }

    pub(crate) fn advance(&mut self, now: Micros) {
        if self.protection.idle(now) {
            self.reset_protection();
        }
        self.primary.paced.advance(now);
        if let Some(moving) = &mut self.moving {
            moving.paced.advance(now);
        }
        for link in self.links.iter_mut().flatten() {
            link.lane.paced.advance(now);
        }
    }

    pub(crate) fn open_moving(&mut self, now: Micros) {
        assert!(self.moving.is_none());
        self.bwe.open_moving(now);
        let pacing = self
            .bwe
            .pacing_bps(PathRole::Moving, now)
            .expect("the moving estimate was just opened");
        let mut lane = Lane::new(pacing);
        lane.paced.advance(now);
        self.moving = Some(lane);
    }

    pub(crate) fn start_dual_audio(&mut self) {
        assert!(self.moving.is_some());
        self.dual_audio = true;
        self.bwe.start_moving_probes();
    }

    pub(crate) fn request_uplink_switch(&mut self) {
        assert!(self.moving.is_some());
        for route in &mut self.routes {
            if route.role == PathRole::Primary {
                route.pending = true;
            }
        }
    }

    pub(crate) fn switch_idle_tracks(&mut self, now: Micros) {
        for track in VIDEO_TRACKS {
            let route = self.routes[track_index(track)];
            if route.pending && !self.bwe.track_sending(track, now) {
                self.route_to_moving(track);
            }
        }
    }

    pub(crate) fn force_uplink_switch(&mut self) {
        for track in VIDEO_TRACKS {
            if self.routes[track_index(track)].pending {
                self.route_to_moving(track);
            }
        }
    }

    fn route_to_moving(&mut self, track: VideoTrack) {
        let route = &mut self.routes[track_index(track)];
        route.role = PathRole::Moving;
        route.pending = false;
        self.switched.push(track);
    }

    pub(crate) fn uplink_switched(&self) -> bool {
        self.moving.is_some()
            && self
                .routes
                .iter()
                .all(|route| route.role == PathRole::Moving)
    }

    pub(crate) fn take_uplink_switches(&mut self) -> std::vec::Drain<'_, VideoTrack> {
        self.switched.drain(..)
    }

    pub(crate) fn on_write_backlog(
        &mut self,
        role: PathRole,
        oldest: Duration,
        rtt: Option<Duration>,
        now: Micros,
    ) {
        if write_backlog_blocks(oldest, rtt) {
            self.on_uplink_blocked(role, now);
        }
    }

    pub(crate) fn on_uplink_blocked(&mut self, role: PathRole, now: Micros) {
        if let Some(lane) = self.lane_mut(role) {
            lane.red.on_blocked(now);
        }
    }

    pub(crate) fn promote_moving(&mut self) {
        self.primary = self
            .moving
            .take()
            .expect("a cut promotes an open moving lane");
        self.bwe.promote_moving();
        self.uplink.rebaseline();
        self.end_move_routes();
    }

    pub(crate) fn close_moving(&mut self) {
        self.moving = None;
        self.bwe.close_moving();
        self.end_move_routes();
    }

    pub(crate) fn reset_primary(&mut self, now: Micros) {
        self.bwe.reset_primary(now);
        self.uplink.rebaseline();
        let pacing = self
            .bwe
            .pacing_bps(PathRole::Primary, now)
            .expect("the primary estimate always exists");
        self.primary = Lane::new(pacing);
        self.primary.paced.advance(now);
        for sender in &mut self.audio {
            sender.previous = None;
        }
        for sender in &mut self.video {
            sender.continuous = false;
        }
    }

    fn end_move_routes(&mut self) {
        self.dual_audio = false;
        self.routes = [TrackRoute::PRIMARY; 2];
        self.switched.clear();
    }

    pub(crate) fn clear(&mut self) {
        self.primary.paced.clear();
        self.moving = None;
        self.bwe.close_moving();
        self.links = [const { None }; LINK_SLOTS];
        self.bwe.close_links(Micros::ZERO);
        self.mesh = MeshCeiling::new();
        self.end_move_routes();
        self.retransmit.empty();
        self.keyframe_requests = LayerSet::default();
        for sender in &mut self.audio {
            sender.previous = None;
        }
    }

    pub(crate) fn set_audio_level(&mut self, source: AudioSource, level_dbov: u8) {
        assert!(level_dbov <= AUDIO_LEVEL_SILENCE_DBOV);
        self.audio_sender(source).level_dbov = level_dbov;
    }

    pub(crate) fn audio_assigned(&self, source: AudioSource) -> bool {
        self.audio
            .iter()
            .any(|sender| sender.source == source && sender.ssrc.is_some())
    }

    pub(crate) fn resume_audio(&mut self, source: AudioSource) {
        let sender = self.audio_sender(source);
        sender.resumed = true;
        sender.previous = None;
        if source == AudioSource::Microphone {
            self.voice.skip();
        }
    }

    pub(crate) fn skip_audio(&mut self, source: AudioSource, now: Micros) {
        let sender = self.audio_sender(source);
        if sender.ssrc.is_some() {
            sender.step(now);
            sender.previous = None;
        }
        if source == AudioSource::Microphone {
            self.voice.skip();
        }
    }

    fn audio_sender(&mut self, source: AudioSource) -> &mut AudioSender {
        self.audio
            .iter_mut()
            .find(|sender| sender.source == source)
            .expect("one sender per audio source")
    }

    fn layer_index(&self, track: VideoTrack, layer: u8) -> Option<usize> {
        self.video
            .iter()
            .position(|sender| sender.track == track && sender.layer == layer)
    }

    pub(crate) fn take_keyframe_requests(
        &mut self,
        now: Micros,
    ) -> impl Iterator<Item = (VideoTrack, u8)> + '_ {
        self.keyframe_requests.take().indices().map(move |index| {
            let sender = &mut self.video[index];
            sender.keyframe_requested_at = Some(now);
            (sender.track, sender.layer)
        })
    }

    fn request_keyframe_at(&mut self, index: usize, now: Micros) {
        let sender = &self.video[index];
        let due = sender.keyframe_requested_at.is_none_or(|requested| {
            now.checked_duration_since(requested)
                .is_some_and(|elapsed| elapsed >= LOCAL_KEYFRAME_REQUEST_INTERVAL)
        });
        if !due {
            return;
        }
        self.keyframe_requests.insert(index);
    }

    pub(crate) fn request_keyframe(&mut self, ssrc: u32, now: Micros) {
        if !self.publishing {
            return;
        }
        if let Some(index) = self.video.iter().position(|sender| sender.ssrc == ssrc) {
            self.request_keyframe_at(index, now);
        }
    }

    pub(crate) fn push_audio<'s>(
        &mut self,
        source: AudioSource,
        opus: &[u8],
        seal: Option<impl FnOnce(&[u8]) -> Result<&'s [u8], MediaError>>,
        now: Micros,
        queues: &mut LaneQueues<'_>,
        stats: &mut SessionStats,
    ) -> Result<(), MediaError> {
        if !self.publishing {
            return Err(MediaError::ReceiveOnly);
        }
        if opus.is_empty() {
            return Err(MediaError::InvalidFrame);
        }
        let sender = self.audio_sender(source);
        sender.ssrc.ok_or(MediaError::UnassignedSource)?;
        let timestamp = sender.step(now);
        if opus.len() <= OPUS_DTX_FRAME_BYTES_MAX {
            sender.previous = None;
            return Ok(());
        }
        let packet = AudioPacket {
            timestamp,
            marker: false,
            level: sender.level_dbov,
        };
        self.send_audio(source, opus, seal, packet, now, queues, stats)
    }

    pub(crate) fn plan_voice(
        &mut self,
        gate: VoiceGate,
        opus: &[u8],
        level_dbov: u8,
        now: Micros,
    ) -> Result<(u32, usize, Current), MediaError> {
        if !self.publishing {
            return Err(MediaError::ReceiveOnly);
        }
        if opus.is_empty() {
            return Err(MediaError::InvalidFrame);
        }
        assert!(level_dbov <= AUDIO_LEVEL_SILENCE_DBOV);
        let sender = self.audio_sender(AudioSource::Microphone);
        sender.ssrc.ok_or(MediaError::UnassignedSource)?;
        let timestamp = sender.step(now);
        let (preroll, current) = self.voice.plan(gate, opus, timestamp, level_dbov, now);
        if current == Current::Held {
            self.audio_sender(AudioSource::Microphone).previous = None;
        }
        Ok((timestamp, preroll, current))
    }

    pub(crate) fn voice(&self) -> &VoiceSend {
        &self.voice
    }

    pub(crate) fn voice_mut(&mut self) -> &mut VoiceSend {
        &mut self.voice
    }

    #[allow(clippy::too_many_arguments)]
    pub(crate) fn send_audio<'s>(
        &mut self,
        source: AudioSource,
        opus: &[u8],
        seal: Option<impl FnOnce(&[u8]) -> Result<&'s [u8], MediaError>>,
        packet: AudioPacket,
        now: Micros,
        queues: &mut LaneQueues<'_>,
        stats: &mut SessionStats,
    ) -> Result<(), MediaError> {
        let mut roles = [PathRole::Primary; LINK_SLOTS];
        let mut count = 0;
        for (slot, link) in self.links.iter().enumerate() {
            if queues.links[slot].is_some()
                && link.as_ref().is_some_and(|link| link.routes_audio(source))
            {
                roles[count] = link_role(slot);
                count += 1;
            }
        }
        if count == 0 {
            if self.mesh_room {
                self.audio_sender(source).previous = None;
                return Ok(());
            }
            count = 1;
        }
        let roles = &roles[..count];
        let datagram_len_max = roles
            .iter()
            .filter_map(|role| self.lane(*role))
            .map(|lane| lane.datagram_len_max)
            .min()
            .expect("an audio lane exists");
        let sender = self.audio_sender(source);
        let ssrc = sender.ssrc.ok_or(MediaError::UnassignedSource)?;
        let sealed: &[u8] = match seal.map(|seal| seal(opus)) {
            None => opus,
            Some(Ok(sealed)) => sealed,
            Some(Err(error)) => {
                sender.previous = None;
                return Err(error);
            }
        };
        let yielded = self.bwe.red_yielded();
        let mut wants_red = [false; LINK_SLOTS];
        for (index, role) in roles.iter().enumerate() {
            wants_red[index] =
                !yielded && self.lane(*role).is_some_and(|lane| lane.red.has_red(now));
        }
        let any_red = wants_red[..count].iter().any(|red| *red);
        let transport_cc = self
            .lane(roles[0])
            .expect("the audio lane exists")
            .peek_transport_cc();
        let sender = self.audio_sender(source);
        let previous = sender
            .previous
            .take()
            .filter(|previous| any_red && previous.len() <= AUDIO_RED_BLOCK_LEN_MAX);
        let parts = RtpPacketParts {
            payload_type: RTP_AUDIO_RED_PAYLOAD_TYPE,
            sequence: sender.sequence,
            timestamp: packet.timestamp,
            ssrc,
            marker: packet.marker,
        };
        let extensions = [
            RtpOneByteHeaderExtension::new(RTP_AUDIO_LEVEL_EXTENSION_ID, &[packet.level])
                .expect("one byte fits the audio level extension"),
            transport_cc,
        ];
        let encode = |previous: Option<&[u8]>, datagram: &mut Vec<u8>| {
            datagram.clear();
            let payload = encode_red_payload(AUDIO_PAYLOAD_TYPE, sealed, previous)
                .map_err(|_| MediaError::InvalidFrame)?;
            encode_media_datagram(
                MediaDatagramKind::Rtp,
                parts,
                &extensions,
                &[&payload],
                datagram,
            )
            .map_err(|_| MediaError::InvalidFrame)?;
            Ok::<usize, MediaError>(payload.len())
        };
        let mut plain = Vec::with_capacity(datagram_len_max);
        let plain_len = encode(None, &mut plain)?;
        if plain.len() > datagram_len_max {
            return Err(MediaError::InvalidFrame);
        }
        let mut redundant = None;
        if let Some(previous) = previous.as_deref() {
            let mut datagram = Vec::with_capacity(datagram_len_max);
            let payload_len = encode(Some(previous), &mut datagram)?;
            if datagram.len() <= datagram_len_max {
                redundant = Some((datagram, payload_len));
            }
        }
        let red = redundant.is_some();
        sender.sequence = sender.sequence.wrapping_add(1);
        let previous_len = previous.as_ref().filter(|_| red).map_or(0, Bytes::len);
        sender.previous = Some(Bytes::copy_from_slice(sealed));
        let wire_len = redundant
            .as_ref()
            .map_or(plain.len(), |(datagram, _)| datagram.len());
        self.bwe.on_audio_sent(
            source,
            wire_len.saturating_sub(sealed.len() + previous_len),
            red,
        );
        let offset = MEDIA_DATAGRAM_KIND_LEN + transport_cc_value_offset(&extensions);
        let copy = (self.dual_audio && roles == [PathRole::Primary]).then(|| {
            redundant
                .as_ref()
                .map_or_else(|| plain.clone(), |(datagram, _)| datagram.clone())
        });
        let mut sent = false;
        let mut payload_len = plain_len;
        for (index, role) in roles.iter().enumerate() {
            let use_red = wants_red[index] && redundant.is_some();
            let mut datagram = match (&redundant, use_red) {
                (Some((datagram, len)), true) => {
                    payload_len = payload_len.max(*len);
                    datagram.clone()
                }
                _ => plain.clone(),
            };
            let len = datagram.len();
            let Some(queue) = queues.get(*role) else {
                continue;
            };
            let lane = match *role {
                PathRole::Primary => &mut self.primary,
                PathRole::Moving => continue,
                PathRole::Link(slot) => match self
                    .links
                    .get_mut(usize::from(slot))
                    .and_then(Option::as_mut)
                {
                    Some(link) => &mut link.lane,
                    None => continue,
                },
            };
            let sequence = lane.transport_cc_sequence;
            datagram[offset..offset + 2].copy_from_slice(&sequence.to_be_bytes());
            if use_red {
                lane.red.on_red_sent(len);
            }
            if queue.push_audio(datagram).is_ok() {
                lane.commit_transport_cc();
                self.bwe.on_sent(*role, sequence, now, len);
                sent = true;
            } else {
                lane.red.on_blocked(now);
                stats.datagrams_dropped_send_full += 1;
            }
        }
        if let Some(copy) = copy {
            sent |= self.send_moving_copy(copy, offset, now, queues, stats);
        }
        if !sent {
            return Ok(());
        }
        stats.audio_packets_sent += 1;
        if let Some(report) = &mut self.audio_sender(source).report {
            report.on_sent(1, payload_len, now);
        }
        Ok(())
    }

    fn send_moving_copy(
        &mut self,
        mut datagram: Vec<u8>,
        transport_cc_offset: usize,
        now: Micros,
        queues: &mut LaneQueues<'_>,
        stats: &mut SessionStats,
    ) -> bool {
        let (Some(lane), Some(queue)) = (self.moving.as_mut(), queues.moving.as_deref_mut()) else {
            return false;
        };
        if datagram.len() > lane.datagram_len_max {
            stats.move_audio_copies_dropped_oversize += 1;
            return false;
        }
        let sequence = lane.transport_cc_sequence;
        datagram[transport_cc_offset..transport_cc_offset + 2]
            .copy_from_slice(&sequence.to_be_bytes());
        let len = datagram.len();
        if queue.push_audio(datagram).is_err() {
            lane.red.on_blocked(now);
            stats.datagrams_dropped_send_full += 1;
            return false;
        }
        self.bwe.on_sent(PathRole::Moving, sequence, now, len);
        lane.commit_transport_cc();
        lane.last_sent = Some(now);
        true
    }

    fn moving_probe_due(&self, now: Micros) -> Option<Micros> {
        let lane = self.moving.as_ref()?;
        if !self.publishing || !self.dual_audio {
            return None;
        }
        self.audio
            .iter()
            .find(|sender| sender.source == AudioSource::Microphone)?
            .ssrc?;
        let waiting = VIDEO_TRACKS.into_iter().any(|track| {
            self.routes[track_index(track)].role == PathRole::Primary
                && self.bwe.track_sending(track, now)
                && !self.bwe.moving_covers(self.bwe.encoder_bps(track))
        });
        if !waiting {
            return None;
        }
        Some(
            lane.last_sent
                .map_or(now, |last| deadline_after(last, MOVE_PROBE_INTERVAL)),
        )
    }

    pub(crate) fn probe_moving(
        &mut self,
        now: Micros,
        queues: &mut LaneQueues<'_>,
        stats: &mut SessionStats,
    ) {
        if self.moving_probe_due(now).is_none_or(|due| now < due) {
            return;
        }
        let ssrc = self
            .audio
            .iter()
            .find(|sender| sender.source == AudioSource::Microphone)
            .and_then(|sender| sender.ssrc)
            .expect("a due probe has a microphone ssrc");
        let (Some(lane), Some(queue)) = (self.moving.as_mut(), queues.moving.as_deref_mut()) else {
            return;
        };
        if !queue.datagram_room() {
            return;
        }
        let sequence = lane.transport_cc_sequence;
        let mut padding = [0u8; MOVE_PROBE_PADDING_LEN as usize];
        padding[usize::from(MOVE_PROBE_PADDING_LEN) - 1] = MOVE_PROBE_PADDING_LEN;
        let mut datagram = Vec::with_capacity(MEDIA_DATAGRAM_LEN_MAX);
        encode_media_datagram(
            MediaDatagramKind::Rtp,
            RtpPacketParts {
                payload_type: RTP_PROBE_PAYLOAD_TYPE,
                sequence: self.probe_sequence,
                timestamp: 0,
                ssrc,
                marker: false,
            },
            &[lane.peek_transport_cc()],
            &[&padding],
            &mut datagram,
        )
        .expect("a padding probe encodes");
        datagram[MEDIA_DATAGRAM_KIND_LEN] |= RTP_PADDING_BIT;
        lane.last_sent = Some(now);
        let len = datagram.len();
        if len > lane.datagram_len_max {
            return;
        }
        if queue.push_paced(datagram).is_err() {
            stats.datagrams_dropped_send_full += 1;
            return;
        }
        self.probe_sequence = self.probe_sequence.wrapping_add(1);
        self.bwe.on_sent(PathRole::Moving, sequence, now, len);
        lane.commit_transport_cc();
        stats.move_probes_sent += 1;
    }

    fn links_route_video(&self, track: VideoTrack) -> bool {
        self.mesh_room
            || self
                .links
                .iter()
                .flatten()
                .any(|link| link.routes_video(track))
    }

    fn video_route(&mut self, track: VideoTrack, timestamp: u32) -> PathRole {
        let index = track_index(track);
        let route = self.routes[index];
        if route.pending
            && route.last_timestamp != Some(timestamp)
            && self.bwe.moving_covers(self.bwe.encoder_bps(track))
        {
            self.route_to_moving(track);
        }
        self.routes[index].last_timestamp = Some(timestamp);
        self.routes[index].role
    }

    fn video_payload_len_max(
        &self,
        index: usize,
        codec: VideoRtpCodec,
        temporal: TemporalLayer,
        role: PathRole,
    ) -> Option<usize> {
        let datagram_len_max = self.lane(role)?.datagram_len_max;
        let sender = &self.video[index];
        let mut extensions = [transport_cc_extension(0).expect("transport-cc probe"); 3];
        let mut count = 0;
        if codec == VideoRtpCodec::Av1 {
            extensions[count] = av1_dependency_descriptor_extension(Av1DependencyDescriptor {
                extension_id: RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID,
                start_of_frame: true,
                end_of_frame: true,
                dependency: Av1FrameDependency {
                    structure: Some(Av1TemplateStructure::for_layer(temporal)),
                    ..Av1FrameDependency::single_layer(0, true, true)
                },
            })
            .expect("the largest dependency descriptor fits");
            count += 1;
        }
        if let Some(rid) = sender.rid {
            extensions[count] = rid;
            count += 1;
        }
        count += 1;
        let mut header = Vec::with_capacity(MEDIA_DATAGRAM_LEN_MAX);
        encode_rtp_packet(
            RtpPacketParts {
                payload_type: codec_payload_types(codec).0,
                sequence: 0,
                timestamp: 0,
                ssrc: sender.ssrc,
                marker: false,
            },
            &extensions[..count],
            &[&[0]],
            &mut header,
        )
        .expect("the probe header encodes");
        let media = datagram_len_max
            .checked_sub(MEDIA_DATAGRAM_KIND_LEN + header.len() - 1 + RTX_ORIGINAL_SEQUENCE_LEN)?;
        if !self.video_fec {
            return Some(media);
        }
        let protected_extensions: usize = extensions[..count - 1]
            .iter()
            .map(|extension| 1 + extension.value_len())
            .sum();
        let fec = datagram_len_max.checked_sub(
            MEDIA_DATAGRAM_KIND_LEN
                + FEC_RTP_HEADER_LEN
                + FEC_HEADER_LEN
                + 1
                + protected_extensions,
        )?;
        Some(media.min(fec))
    }

    pub(crate) fn push_video<'s>(
        &mut self,
        frame: VideoFrame<'_>,
        seal: Option<impl FnOnce(&[u8]) -> Result<&'s [u8], MediaError>>,
        now: Micros,
        queues: &mut LaneQueues<'_>,
        stats: &mut SessionStats,
    ) -> Result<(), MediaError> {
        if !self.publishing {
            return Err(MediaError::ReceiveOnly);
        }
        let index = self
            .layer_index(frame.track, frame.layer)
            .ok_or(MediaError::UnassignedSource)?;
        self.video[index].framed_at = Some(now);
        let mut outs: Vec<VideoOut> = Vec::with_capacity(LINK_SLOTS);
        if self.links_route_video(frame.track) {
            for (slot, link) in self.links.iter().enumerate() {
                let Some(link) = link.as_ref().filter(|link| link.routes_video(frame.track)) else {
                    continue;
                };
                if queues.links[slot].is_none() {
                    continue;
                }
                let Some(track) = link.track(frame.track) else {
                    continue;
                };
                let LinkAdmit::Send { switching } = track.admit(frame.layer, frame.keyframe) else {
                    continue;
                };
                outs.push(VideoOut {
                    role: link_role(slot),
                    ssrc: track.egress_ssrc,
                    payload_type: track.payload_type,
                    first: track.next_sequence,
                    timestamp: frame.rtp_timestamp,
                    switching,
                    stream: Vec::new(),
                });
            }
            if outs.is_empty() {
                self.video[index].observe_frame(frame.rtp_timestamp);
                self.bwe.on_video_frame(frame.track, now);
                return Ok(());
            }
        } else {
            let role = self.video_route(frame.track, frame.rtp_timestamp);
            let sender = &self.video[index];
            outs.push(VideoOut {
                role,
                ssrc: sender.ssrc,
                payload_type: codec_payload_types(frame.codec).0,
                first: sender.sequence.wrapping_sub(sender.link_packets),
                timestamp: frame.rtp_timestamp,
                switching: false,
                stream: Vec::new(),
            });
        }
        let linked = outs.iter().any(|out| out.role.is_link());
        let sender = &self.video[index];
        if frame.keyframe && frame.temporal.id() != 0 {
            stats.video_frames_dropped += 1;
            return Err(MediaError::InvalidFrame);
        }
        let structure_changed = sender.temporal_layers != frame.temporal.count();
        if !frame.keyframe
            && (!sender.continuous || sender.codec != Some(frame.codec) || structure_changed)
        {
            self.request_keyframe_at(index, now);
            stats.video_frames_dropped += 1;
            return Err(MediaError::KeyframeRequired);
        }
        let frame_rate = sender.frame_rate;
        for out in &mut outs {
            let PathRole::Link(slot) = out.role else {
                continue;
            };
            if let Some(track) = self
                .link_mut(slot)
                .and_then(|link| link.track_mut(frame.track))
            {
                out.timestamp = track.begin_frame(frame.rtp_timestamp, frame_rate, out.switching);
            }
        }
        if frame.keyframe
            && !outs.iter().all(|out| {
                queues
                    .get(out.role)
                    .is_some_and(|transmits| transmits.accepts_keyframe(out.ssrc))
            })
        {
            self.video[index].continuous = false;
            self.request_keyframe_at(index, now);
            stats.video_frames_dropped += 1;
            return Err(MediaError::QueueFull);
        }
        let plaintext = frame.access_unit;
        let sealed: &[u8] = match seal.map(|seal| seal(plaintext)) {
            None => plaintext,
            Some(Ok(sealed)) => sealed,
            Some(Err(error)) => {
                self.video[index].continuous = false;
                self.request_keyframe_at(index, now);
                stats.video_frames_dropped += 1;
                return Err(error);
            }
        };
        let frame = VideoFrame {
            access_unit: sealed,
            ..frame
        };
        let sized = !frame.access_unit.is_empty()
            && frame.access_unit.len() <= VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX;
        let payload_len_max = outs
            .iter()
            .filter_map(|out| {
                self.video_payload_len_max(index, frame.codec, frame.temporal, out.role)
            })
            .min()
            .filter(|_| sized && outs.iter().all(|out| self.lane(out.role).is_some()));
        let picture = match frame.codec {
            VideoRtpCodec::Vp8 | VideoRtpCodec::Vp9 => {
                self.video[index].pictures.next(frame.temporal)
            }
            VideoRtpCodec::H264 | VideoRtpCodec::H265 | VideoRtpCodec::Av1 => None,
        };
        let packetized = payload_len_max.is_some_and(|payload_len_max| {
            let access_unit = Bytes::copy_from_slice(frame.access_unit);
            self.packetization
                .packetize_layered(
                    frame.codec,
                    plaintext,
                    &access_unit,
                    payload_len_max,
                    picture,
                )
                .is_ok()
        });
        if !packetized {
            self.video[index].continuous = false;
            self.request_keyframe_at(index, now);
            stats.video_frames_dropped += 1;
            return Err(MediaError::InvalidFrame);
        }
        let packet_count = self.packetization.packet_count();
        let dependency = (frame.codec == VideoRtpCodec::Av1).then(|| {
            self.video[index]
                .dependencies
                .next(frame.keyframe, frame.temporal)
        });
        let (payload_type, _) = codec_payload_types(frame.codec);
        self.video[index].observe_frame(frame.rtp_timestamp);
        let hosted_only = outs.len() == 1 && outs[0].role == PathRole::Primary;
        let fec_params = (self.video_fec && hosted_only && !frame.keyframe)
            .then(|| self.fec.params(self.video[index].frame_rate, now))
            .flatten();
        self.video[index].fec.set_params(fec_params);
        if frame.keyframe {
            self.video[index].fec.reset();
        }
        let (ssrc, first_sequence, sender_rid) = {
            let sender = &self.video[index];
            (sender.ssrc, sender.sequence, sender.rid)
        };
        if frame.keyframe {
            for out in &mut outs {
                out.stream
                    .reserve(frame.access_unit.len() + packet_count * (MEDIA_DATAGRAM_LEN_MAX / 8));
                encode_keyframe_header(
                    &mut out.stream,
                    &KeyframeStreamHeader {
                        ssrc: out.ssrc,
                        group_id: out.timestamp,
                    },
                );
            }
        }
        let mut packet = Vec::with_capacity(MEDIA_DATAGRAM_LEN_MAX);
        let mut body = Vec::with_capacity(MEDIA_DATAGRAM_LEN_MAX);
        let mut payload_octets = 0usize;
        for packet_index in 0..packet_count {
            let payload = self.packetization.take_packet(packet_index);
            let last = packet_index + 1 == packet_count;
            let dd = dependency.map(|dependency| {
                av1_dependency_descriptor_extension(Av1DependencyDescriptor {
                    extension_id: RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID,
                    start_of_frame: packet_index == 0,
                    end_of_frame: last,
                    dependency,
                })
                .expect("a dependency descriptor fits its extension")
            });
            let step = u16::try_from(packet_index).expect("a frame has fewer packets than u16");
            let sequence = first_sequence.wrapping_add(step);
            body.clear();
            body.resize(payload.len(), 0);
            payload.copy_to_slice(&mut body);
            payload_octets += body.len();
            self.retransmit
                .store_packetized_video_payload(
                    &RtpFrame {
                        payload_type,
                        sequence,
                        timestamp: frame.rtp_timestamp,
                        ssrc,
                        marker: last,
                        header_extension: dd,
                        payload: Bytes::new(),
                    },
                    &payload,
                    now,
                )
                .expect("a sent video payload fits the retransmit cache");
            for out in &mut outs {
                let rid = sender_rid.filter(|_| !out.role.is_link());
                let wire_sequence = out.first.wrapping_add(step);
                if let PathRole::Link(slot) = out.role
                    && let Some(track) = self
                        .links
                        .get_mut(usize::from(slot))
                        .and_then(Option::as_mut)
                        .and_then(|link| link.track_mut(frame.track))
                {
                    track.record(LinkSent {
                        sequence: wire_sequence,
                        layer: frame.layer,
                        raw: sequence,
                        timestamp: out.timestamp,
                    });
                }
                let lane = match out.role {
                    PathRole::Primary => &mut self.primary,
                    PathRole::Moving => self
                        .moving
                        .as_mut()
                        .expect("a source routes to the moving lane only while it is open"),
                    PathRole::Link(slot) => {
                        &mut self
                            .links
                            .get_mut(usize::from(slot))
                            .and_then(Option::as_mut)
                            .expect("a source routes to a link lane only while it is open")
                            .lane
                    }
                };
                let transport_cc = lane.peek_transport_cc();
                let mut extensions = [transport_cc; 3];
                let mut count = 0;
                for extension in [dd, rid].into_iter().flatten() {
                    extensions[count] = extension;
                    count += 1;
                }
                if !frame.keyframe {
                    extensions[count] = transport_cc;
                    count += 1;
                }
                let parts = RtpPacketParts {
                    payload_type: out.payload_type,
                    sequence: wire_sequence,
                    timestamp: out.timestamp,
                    ssrc: out.ssrc,
                    marker: last,
                };
                packet.clear();
                encode_rtp_packet(parts, &extensions[..count], &[&body], &mut packet)
                    .expect("a packetised payload encodes");
                assert!(packet.len() < lane.datagram_len_max);
                if frame.keyframe {
                    write_varint(
                        &mut out.stream,
                        u64::try_from(packet.len()).expect("a packet length fits u64"),
                    );
                    out.stream.extend_from_slice(&packet);
                    continue;
                }
                let mut datagram = Vec::with_capacity(packet.len() + MEDIA_DATAGRAM_KIND_LEN);
                datagram.push(MediaDatagramKind::Rtp.value());
                datagram.extend_from_slice(&packet);
                let offset =
                    MEDIA_DATAGRAM_KIND_LEN + transport_cc_value_offset(&extensions[..count]);
                if !lane.paced.push(now, offset, datagram) {
                    stats.datagrams_dropped_paced += 1;
                }
                if !hosted_only {
                    continue;
                }
                let protected = FecMediaPacket {
                    sequence: wire_sequence,
                    payload_type,
                    marker: last,
                    timestamp: frame.rtp_timestamp,
                    extensions: extensions[..count - 1]
                        .iter()
                        .try_fold(
                            None::<RtpOneByteHeaderExtension>,
                            |set, extension| match set {
                                None => Ok(Some(*extension)),
                                Some(set) => set.append(*extension).map(Some),
                            },
                        )
                        .expect("the packet's extensions form one set"),
                    payload: &body,
                };
                self.video[index].fec.push(&protected, &mut |generated| {
                    let mut datagram = Vec::with_capacity(MEDIA_DATAGRAM_LEN_MAX);
                    encode_media_datagram(
                        MediaDatagramKind::Fec,
                        RtpPacketParts {
                            payload_type: RTP_VIDEO_FEC_PAYLOAD_TYPE,
                            sequence: generated.sequence,
                            timestamp: generated.timestamp,
                            ssrc,
                            marker: false,
                        },
                        &[transport_cc],
                        &[generated.body],
                        &mut datagram,
                    )
                    .expect("an FEC packet encodes");
                    if datagram.len() > lane.datagram_len_max {
                        return;
                    }
                    let offset =
                        MEDIA_DATAGRAM_KIND_LEN + transport_cc_value_offset(&[transport_cc]);
                    if lane.paced.push(now, offset, datagram) {
                        stats.fec_packets_sent += 1;
                    } else {
                        stats.datagrams_dropped_paced += 1;
                    }
                });
            }
        }
        self.packetization.finish_frame();
        self.bwe.on_video_frame(frame.track, now);
        let sender = &mut self.video[index];
        let sent = u16::try_from(packet_count).expect("a frame has fewer packets than u16");
        sender.sequence = first_sequence.wrapping_add(sent);
        if linked {
            sender.link_packets = sender.link_packets.wrapping_add(sent);
            sender.hosted_floor = Some((sender.sequence.wrapping_sub(sender.link_packets), 0));
        } else if let Some((floor, since)) = sender.hosted_floor {
            let since = since.saturating_add(u32::from(sent));
            sender.hosted_floor = (since <= u32::from(u16::MAX)).then_some((floor, since));
        }
        sender.report.on_capture(frame.rtp_timestamp, now);
        sender.report.on_sent(
            u32::try_from(packet_count).expect("a packet count fits u32"),
            payload_octets,
            now,
        );
        for out in &outs {
            let PathRole::Link(slot) = out.role else {
                continue;
            };
            if let Some(track) = self
                .link_mut(slot)
                .and_then(|link| link.track_mut(frame.track))
            {
                track.finish_frame(frame.layer, sent, out.timestamp, out.switching);
            }
        }
        if frame.keyframe {
            for out in outs {
                let queued = queues
                    .get(out.role)
                    .is_some_and(|transmits| transmits.push_keyframe(out.ssrc, out.stream));
                assert!(queued);
            }
            stats.video_packets_sent +=
                u64::try_from(packet_count).expect("a packet count fits u64");
            stats.keyframe_streams_queued += 1;
            let sender = &mut self.video[index];
            sender.continuous = true;
            sender.codec = Some(frame.codec);
            sender.temporal_layers = frame.temporal.count();
            sender.keyframe_requested_at = None;
        }
        Ok(())
    }

    pub(crate) fn feedback_rtt(&self, role: PathRole) -> Option<Duration> {
        self.bwe.feedback_rtt(role)
    }

    pub(crate) fn on_rtcp(
        &mut self,
        role: PathRole,
        payload: &[u8],
        now: Micros,
        stats: &mut SessionStats,
        sender_report: &mut impl FnMut(SenderReportInput),
    ) -> bool {
        let mut lost = Vec::new();
        let mut link_lost = Vec::new();
        let mut link_keyframes = Vec::new();
        let mut keyframes = LayerSet::default();
        let mut fraction_lost = None;
        let mut feedback_loss = FeedbackLoss::default();
        let video = &self.video;
        let local_ssrcs = &self.local_ssrcs;
        let routes = self.routes;
        let bwe = &mut self.bwe;
        let uplink = &mut self.uplink;
        let loss = &mut self.loss;
        let parsed = visit_feedback_with_transport_cc(payload, &mut self.rtcp, |visit| {
            let feedback = match visit {
                RtcpFeedbackVisit::TransportCc(feedback) => {
                    feedback_loss.merge(bwe.on_transport_cc(role, &feedback, now));
                    return;
                }
                RtcpFeedbackVisit::Feedback(feedback) => feedback,
            };
            let index_of = |ssrc: u32| video.iter().position(|sender| sender.ssrc == ssrc);
            match feedback {
                RtcpFeedbackRef::SenderReport(report) => sender_report(report),
                RtcpFeedbackRef::ReceiverReport { reports, .. } => {
                    if role == PathRole::Primary {
                        for report in reports {
                            if let Some((lost, expected)) = uplink.on_report(report) {
                                loss.on_report(lost, expected, now);
                            }
                        }
                    }
                    let worst = reports
                        .iter()
                        .filter(|report| local_ssrcs.contains(&report.source_ssrc))
                        .map(|report| report.fraction_lost)
                        .max();
                    fraction_lost = fraction_lost.max(worst);
                }
                RtcpFeedbackRef::Nack {
                    media_ssrc,
                    lost: sequences,
                    ..
                } => {
                    if role.is_link() {
                        link_lost.extend(sequences.iter().map(|sequence| (media_ssrc, *sequence)));
                    } else if let Some(index) = index_of(media_ssrc) {
                        lost.extend(sequences.iter().map(|sequence| (index, *sequence)));
                    }
                }
                RtcpFeedbackRef::Remb {
                    media_ssrc,
                    bitrate_bps,
                    ..
                } => {
                    let routed = bwe
                        .track_of(media_ssrc)
                        .is_some_and(|track| routes[track_index(track)].role == role);
                    if routed {
                        bwe.on_remb(media_ssrc, bitrate_bps, now);
                    }
                }
                RtcpFeedbackRef::Pli { media_ssrc, .. } => {
                    if role.is_link() {
                        link_keyframes.push(media_ssrc);
                    } else if let Some(index) = index_of(media_ssrc) {
                        keyframes.insert(index);
                    }
                }
                RtcpFeedbackRef::Fir { entries, .. } => {
                    for entry in entries {
                        if role.is_link() {
                            link_keyframes.push(entry.media_ssrc);
                        } else if let Some(index) = index_of(entry.media_ssrc) {
                            keyframes.insert(index);
                        }
                    }
                }
                _ => {}
            }
        });
        if parsed.is_err() {
            return false;
        }
        if role == PathRole::Primary {
            let (lost, received) = self.bwe.take_primary_packets();
            if lost + received > 0 {
                self.fec.observe_packets(lost, received, now);
            }
        }
        if let Some(fraction_lost) = fraction_lost {
            self.bwe.on_loss(role, fraction_lost);
        }
        if feedback_loss != FeedbackLoss::default() {
            let estimate_bps = self.bwe.target_bps(role);
            if let Some(lane) = self.lane_mut(role) {
                lane.red.on_feedback(feedback_loss, estimate_bps, now);
            }
        }
        if !self.publishing {
            return true;
        }
        if role == PathRole::Moving
            && feedback_loss.received > 0
            && let Some(bps) = VIDEO_TRACKS
                .into_iter()
                .filter(|&track| {
                    self.routes[track_index(track)].pending && self.bwe.track_sending(track, now)
                })
                .map(|track| self.bwe.encoder_bps(track))
                .max()
        {
            self.bwe.probe_pending_track(now, bps);
        }
        for index in keyframes.indices() {
            self.request_keyframe_at(index, now);
        }
        if let PathRole::Link(slot) = role {
            for ssrc in link_keyframes {
                self.request_link_keyframe(slot, ssrc, now);
            }
        }
        for (index, sequence) in lost {
            self.retransmit(index, sequence, now, role, stats);
        }
        if let PathRole::Link(slot) = role {
            for (ssrc, sequence) in link_lost {
                self.retransmit_link(slot, ssrc, sequence, now, stats);
            }
        }
        true
    }

    pub(crate) fn request_link_keyframe(&mut self, slot: u8, egress_ssrc: u32, now: Micros) {
        if !self.publishing {
            return;
        }
        let Some((track, layer)) = self.link(slot).and_then(|link| {
            let (track, link_track) = link.track_by_egress(egress_ssrc)?;
            Some((track, link_track.requested_layer()?))
        }) else {
            return;
        };
        if let Some(index) = self.layer_index(track, layer) {
            self.request_keyframe_at(index, now);
        }
    }

    fn retransmit_link(
        &mut self,
        slot: u8,
        egress_ssrc: u32,
        sequence: u16,
        now: Micros,
        stats: &mut SessionStats,
    ) {
        let Some(link) = self.links.get(usize::from(slot)).and_then(Option::as_ref) else {
            return;
        };
        let Some((track, link_track)) = link.track_by_egress(egress_ssrc) else {
            return;
        };
        let Some(rtx_ssrc) = link_track.egress_rtx else {
            return;
        };
        let Some(sent) = link_track.lookup(sequence) else {
            return;
        };
        let Some(index) = self.layer_index(track, sent.layer) else {
            return;
        };
        let repair = Repair {
            ssrc: egress_ssrc,
            sequence,
        };
        if link.lane.paced.retransmit_waits(repair) {
            return;
        }
        let transport_cc = link.lane.peek_transport_cc();
        let media_ssrc = self.video[index].ssrc;
        self.rtx_payload.clear();
        let Some(cached) =
            self.retransmit
                .copy_payload_into(media_ssrc, sent.raw, now, &mut self.rtx_payload)
        else {
            return;
        };
        let Some(payload_type) = rtx_payload_type(link_track.payload_type) else {
            return;
        };
        let mut extensions = [transport_cc; 2];
        let mut count = 0;
        let cached_extensions = cached
            .header_extension
            .map_or(0, |set| set.extension_count());
        for position in 0..cached_extensions.min(1) {
            extensions[count] = cached
                .header_extension
                .and_then(|set| set.extension_at(position))
                .expect("a cached extension index is in range");
            count += 1;
        }
        extensions[count] = transport_cc;
        count += 1;
        let parts = RtpPacketParts {
            payload_type,
            sequence: link_track.rtx_sequence,
            timestamp: sent.timestamp,
            ssrc: rtx_ssrc,
            marker: cached.marker,
        };
        let mut datagram = Vec::with_capacity(MEDIA_DATAGRAM_LEN_MAX);
        let original = sequence.to_be_bytes();
        if encode_media_datagram(
            MediaDatagramKind::Rtx,
            parts,
            &extensions[..count],
            &[&original, &self.rtx_payload],
            &mut datagram,
        )
        .is_err()
            || datagram.len() > link.lane.datagram_len_max
        {
            return;
        }
        let offset = MEDIA_DATAGRAM_KIND_LEN + transport_cc_value_offset(&extensions[..count]);
        let target_bps = self.bwe.target_bps(PathRole::Link(slot));
        let Some(link) = self.link_mut(slot) else {
            return;
        };
        if !link
            .lane
            .retransmit_budget
            .try_spend(now, datagram.len(), target_bps)
        {
            stats.retransmits_refused_budget += 1;
            return;
        }
        if !link
            .lane
            .paced
            .push_retransmit(now, offset, repair, datagram)
        {
            stats.datagrams_dropped_paced += 1;
            return;
        }
        if let Some(link_track) = link.track_mut(track) {
            link_track.rtx_sequence = link_track.rtx_sequence.wrapping_add(1);
        }
    }

    fn layer_live(&self, track: VideoTrack, layer: u8, now: Micros) -> bool {
        self.layer_index(track, layer).is_some_and(|index| {
            self.video[index].framed_at.is_some_and(|at| {
                now.checked_duration_since(at)
                    .is_none_or(|idle| idle <= link::LINK_LAYER_LIVE)
            })
        })
    }

    fn link_audio_bps(&self, link: &LinkSend) -> u32 {
        [AudioSource::Microphone, AudioSource::ScreenAudio]
            .into_iter()
            .filter(|source| link.routes_audio(*source))
            .map(|_| LINK_AUDIO_RESERVE_BPS)
            .sum()
    }

    fn link_load_bps(&self, link: &LinkSend) -> u32 {
        let video: u32 = VIDEO_TRACKS
            .into_iter()
            .filter(|track| link.routes_video(*track))
            .filter_map(|track| link.track(track))
            .map(link::LinkTrack::rung_bps)
            .fold(0, u32::saturating_add);
        self.link_audio_bps(link).saturating_add(video)
    }

    fn link_video_budget(&self, slot: u8, track: VideoTrack) -> u32 {
        let Some(link) = self.link(slot) else {
            return 0;
        };
        let target = self.bwe.target_bps(PathRole::Link(slot));
        let other = match track {
            VideoTrack::Camera => VideoTrack::Screen,
            VideoTrack::Screen => VideoTrack::Camera,
        };
        let audio_bps = self.link_audio_bps(link);
        let other_bps = link
            .track(other)
            .filter(|_| link.routes_video(other))
            .map_or(0, link::LinkTrack::rung_bps);
        let own = target.saturating_sub(audio_bps).saturating_sub(other_bps);
        if !self.mesh_room {
            return own;
        }
        let elsewhere: u32 = self
            .links
            .iter()
            .enumerate()
            .filter(|(index, _)| *index != usize::from(slot))
            .filter_map(|(_, link)| link.as_ref().filter(|link| link.routed))
            .map(|link| self.link_load_bps(link))
            .fold(0, u32::saturating_add);
        let shared = self
            .mesh
            .bps
            .saturating_sub(elsewhere)
            .saturating_sub(audio_bps)
            .saturating_sub(other_bps);
        own.min(shared)
    }

    pub(crate) fn open_link(&mut self, slot: u8, ceiling_bps: u32, now: Micros) {
        let Some(entry) = self.links.get(usize::from(slot)) else {
            return;
        };
        if entry.is_some() {
            self.close_link(slot, now);
        }
        self.bwe.open_link(slot, ceiling_bps, now);
        let pacing = self
            .bwe
            .pacing_bps(PathRole::Link(slot), now)
            .expect("the link estimate was just opened");
        let mut lane = Lane::new(pacing);
        lane.paced.advance(now);
        self.links[usize::from(slot)] = Some(LinkSend::new(lane));
    }

    pub(crate) fn mesh_room(&self) -> bool {
        self.mesh_room
    }

    pub(crate) fn set_mesh_room(&mut self, mesh: bool) {
        if mesh && !self.mesh_room {
            self.mesh = MeshCeiling::new();
        }
        self.mesh_room = mesh;
    }

    pub(crate) fn link_routed(&self, slot: u8) -> bool {
        self.link(slot).is_some_and(|link| link.routed)
    }

    pub(crate) fn close_link(&mut self, slot: u8, now: Micros) {
        if self.link_routed(slot) {
            self.set_link_routed(slot, false, now);
        }
        if let Some(entry) = self.links.get_mut(usize::from(slot)) {
            *entry = None;
        }
        self.bwe.close_link(slot, now);
        self.pick_mesh_media(now);
        self.update_layer_caps(now);
    }

    pub(crate) fn apply_link_wants(
        &mut self,
        slot: u8,
        wants: fluxer_voice_protocol::direct::DirectWants,
        now: Micros,
    ) {
        let Some(link) = self.link_mut(slot) else {
            return;
        };
        let audio_before = [AudioSource::Microphone, AudioSource::ScreenAudio]
            .map(|source| link.routes_audio(source));
        let video_before = VIDEO_TRACKS.map(|track| link.routes_video(track));
        link.apply_wants(wants);
        let routed = link.routed;
        let audio_after = [AudioSource::Microphone, AudioSource::ScreenAudio]
            .map(|source| link.routes_audio(source));
        let video_after = VIDEO_TRACKS.map(|track| link.routes_video(track));
        for source in [AudioSource::Microphone, AudioSource::ScreenAudio] {
            if audio_before[audio_index(source)] != audio_after[audio_index(source)] {
                self.audio_sender(source).previous = None;
            }
        }
        if !routed {
            return;
        }
        for track in VIDEO_TRACKS {
            let index = video_index(track);
            if video_after[index] && !video_before[index] {
                self.restart_link_track(slot, track, now);
            } else if video_after[index] {
                let budget = self.link_video_budget(slot, track);
                let live: Vec<u8> = (0..LOCAL_VIDEO_LAYERS_MAX as u8)
                    .filter(|layer| self.layer_live(track, *layer, now))
                    .collect();
                let stepped = self
                    .link_mut(slot)
                    .and_then(|link| link.track_mut(track))
                    .and_then(|link_track| {
                        link_track.step(budget, &|layer| live.contains(&layer), now)
                    });
                if let Some(layer) = stepped
                    && let Some(layer_index) = self.layer_index(track, layer)
                {
                    self.request_keyframe_at(layer_index, now);
                }
            }
        }
        self.update_layer_caps(now);
    }

    pub(crate) fn apply_link_grant(
        &mut self,
        slot: u8,
        grant_rev: u32,
        entries: &[DirectGrantEntry],
        now: Micros,
    ) -> bool {
        let local_audio = [AudioSource::Microphone, AudioSource::ScreenAudio].map(|source| {
            self.audio
                .iter()
                .find(|sender| sender.source == source)
                .and_then(|sender| sender.ssrc)
        });
        let seeds = VIDEO_TRACKS.map(|track| {
            self.video
                .iter()
                .find(|sender| sender.track == track)
                .map_or(0, |sender| sender.sequence)
        });
        let Some(link) = self.link_mut(slot) else {
            return false;
        };
        let routed = link.routed;
        let before = VIDEO_TRACKS.map(|track| link.routes_video(track));
        let audio_before = [AudioSource::Microphone, AudioSource::ScreenAudio]
            .map(|source| link.routes_audio(source));
        if !link.apply_grant(grant_rev, entries, local_audio, seeds) {
            return false;
        }
        if !routed {
            return true;
        }
        for track in VIDEO_TRACKS {
            let now_routed = self.link(slot).is_some_and(|link| link.routes_video(track));
            if now_routed && !before[video_index(track)] {
                self.restart_link_track(slot, track, now);
            } else if !now_routed && before[video_index(track)] {
                self.force_track_keyframes(track, now);
            } else if now_routed {
                let pending = self.link(slot).and_then(|link| {
                    let link_track = link.track(track)?;
                    (link_track.requested_layer().is_none()).then_some(())
                });
                if pending.is_some() {
                    self.restart_link_track(slot, track, now);
                }
            }
        }
        for source in [AudioSource::Microphone, AudioSource::ScreenAudio] {
            let now_routed = self
                .link(slot)
                .is_some_and(|link| link.routes_audio(source));
            if now_routed != audio_before[audio_index(source)] {
                let sender = self.audio_sender(source);
                sender.previous = None;
            }
        }
        self.update_layer_caps(now);
        self.force_reports(now);
        true
    }

    fn restart_link_track(&mut self, slot: u8, track: VideoTrack, now: Micros) {
        let budget = self.link_video_budget(slot, track);
        let live: Vec<u8> = (0..LOCAL_VIDEO_LAYERS_MAX as u8)
            .filter(|layer| self.layer_live(track, *layer, now))
            .collect();
        let chosen = self
            .link_mut(slot)
            .and_then(|link| link.track_mut(track))
            .and_then(|link_track| link_track.restart(budget, &|layer| live.contains(&layer)));
        if let Some(layer) = chosen
            && let Some(index) = self.layer_index(track, layer)
        {
            self.keyframe_requests.insert(index);
        }
    }

    fn force_track_keyframes(&mut self, track: VideoTrack, now: Micros) {
        let indices: Vec<usize> = self
            .video
            .iter()
            .enumerate()
            .filter(|(_, sender)| sender.track == track)
            .map(|(index, _)| index)
            .collect();
        for index in indices {
            if self.layer_live(track, self.video[index].layer, now) {
                self.keyframe_requests.insert(index);
            }
        }
    }

    pub(crate) fn set_link_routed(&mut self, slot: u8, routed: bool, now: Micros) -> bool {
        let Some(link) = self.link_mut(slot) else {
            return false;
        };
        if link.routed == routed {
            return true;
        }
        link.routed = routed;
        for sender in &mut self.audio {
            sender.previous = None;
        }
        if routed {
            if !self.mesh_room || !self.bwe.media_role().is_link() {
                self.bwe.set_media(PathRole::Link(slot), now);
            }
            for track in VIDEO_TRACKS {
                if self.link(slot).is_some_and(|link| link.routes_video(track)) {
                    self.restart_link_track(slot, track, now);
                }
            }
        } else {
            if self.bwe.media_role() == PathRole::Link(slot) {
                self.bwe.set_media(PathRole::Primary, now);
                let pacing = self
                    .bwe
                    .pacing_bps(PathRole::Primary, now)
                    .expect("the primary estimate always exists");
                self.primary.paced.set_rate(now, pacing);
            }
            for track in VIDEO_TRACKS {
                self.force_track_keyframes(track, now);
                if let Some(link_track) = self.link_mut(slot).and_then(|link| link.track_mut(track))
                {
                    link_track.selected = None;
                    link_track.pending = None;
                }
            }
            if let Some(link) = self.link_mut(slot) {
                link.lane.paced.clear();
            }
            self.pick_mesh_media(now);
        }
        self.update_layer_caps(now);
        self.force_reports(now);
        true
    }

    fn pick_mesh_media(&mut self, now: Micros) {
        if !self.mesh_room {
            return;
        }
        let best = self
            .links
            .iter()
            .enumerate()
            .filter(|(_, link)| link.as_ref().is_some_and(|link| link.routed))
            .map(|(slot, _)| link_role(slot))
            .max_by_key(|role| self.bwe.target_bps(*role));
        if let Some(best) = best
            && !self.bwe.media_role().is_link()
        {
            self.bwe.set_media(best, now);
        }
    }

    pub(crate) fn link_path_changed(&mut self, slot: u8, now: Micros) {
        if self.link(slot).is_none() {
            return;
        }
        self.bwe.restart_link(slot, now);
        if let Some(pacing) = self.bwe.pacing_bps(PathRole::Link(slot), now)
            && let Some(link) = self.link_mut(slot)
        {
            link.lane.paced.set_rate(now, pacing);
        }
        if self.link_routed(slot) {
            for track in VIDEO_TRACKS {
                if self.link(slot).is_some_and(|link| link.routes_video(track)) {
                    self.restart_link_track(slot, track, now);
                }
            }
        }
        self.update_layer_caps(now);
    }

    fn update_mesh_ceiling(&mut self, now: Micros) {
        if !self.mesh_room {
            return;
        }
        let routed: Vec<u8> = self
            .links
            .iter()
            .enumerate()
            .filter(|(_, link)| link.as_ref().is_some_and(|link| link.routed))
            .map(|(slot, _)| u8::try_from(slot).expect("link slots fit u8"))
            .collect();
        if routed.is_empty() {
            return;
        }
        let load: u32 = routed
            .iter()
            .filter_map(|slot| self.link(*slot))
            .map(|link| self.link_load_bps(link))
            .fold(0, u32::saturating_add);
        let overusing = routed
            .iter()
            .filter(|slot| self.bwe.link_overusing(**slot, MESH_OVERUSE_WINDOW, now))
            .count();
        if overusing >= MESH_SHARED_LINKS_MIN {
            if !self.mesh.spaced(now, MESH_STEP_SPACING) {
                return;
            }
            let kept = u32::try_from(u64::from(load) * MESH_SHARED_KEEP_PERMILLE / 1_000)
                .unwrap_or(u32::MAX);
            self.mesh.lower_to(kept.min(self.mesh.bps), now);
            self.step_down_highest(&routed, now);
            return;
        }
        let quiet = routed.iter().all(|slot| {
            self.bwe
                .link_quiet_for(*slot, now)
                .is_some_and(|quiet| quiet >= MESH_QUIET_RAISE)
        });
        if !quiet || !self.mesh.spaced(now, MESH_QUIET_RAISE) {
            return;
        }
        let capacity: u32 = routed
            .iter()
            .map(|slot| self.bwe.target_bps(PathRole::Link(*slot)))
            .fold(0, u32::saturating_add);
        let raised = u32::try_from(u64::from(self.mesh.bps) * MESH_RAISE_PERMILLE / 1_000)
            .unwrap_or(u32::MAX)
            .min(capacity);
        self.mesh.raise_to(raised, now);
    }

    fn step_down_highest(&mut self, routed: &[u8], now: Micros) {
        let mut highest: Option<(u8, VideoTrack, u32)> = None;
        for slot in routed {
            let Some(link) = self.link(*slot) else {
                continue;
            };
            for track in VIDEO_TRACKS {
                if !link.routes_video(track) {
                    continue;
                }
                let bps = link.track(track).map_or(0, link::LinkTrack::rung_bps);
                if highest.is_none_or(|(_, _, best)| bps > best) {
                    highest = Some((*slot, track, bps));
                }
            }
        }
        let Some((slot, track, _)) = highest else {
            return;
        };
        let live: Vec<u8> = (0..LOCAL_VIDEO_LAYERS_MAX as u8)
            .filter(|layer| self.layer_live(track, *layer, now))
            .collect();
        let stepped = self
            .link_mut(slot)
            .and_then(|link| link.track_mut(track))
            .and_then(|link_track| link_track.step_down_now(&|layer| live.contains(&layer)));
        if let Some(layer) = stepped
            && let Some(index) = self.layer_index(track, layer)
        {
            self.request_keyframe_at(index, now);
        }
    }

    fn update_layer_caps(&mut self, now: Micros) {
        let caps = VIDEO_TRACKS.map(|track| {
            let mut cap: Option<u8> = None;
            for link in self.links.iter().flatten() {
                if !link.routes_video(track) {
                    continue;
                }
                let layer = link.track(track)?.requested_layer()?;
                cap = Some(cap.map_or(layer, |cap| cap.max(layer)));
            }
            cap.map(|cap| cap.saturating_add(1))
        });
        self.bwe.set_link_layer_caps(caps, now);
    }

    fn update_link_rungs(&mut self, now: Micros) {
        self.update_mesh_ceiling(now);
        self.pick_mesh_media(now);
        let mut changed = false;
        for slot in 0..LINK_SLOTS {
            let slot = u8::try_from(slot).expect("link slots fit u8");
            if !self.link_routed(slot) {
                continue;
            }
            for track in VIDEO_TRACKS {
                if !self.link(slot).is_some_and(|link| link.routes_video(track)) {
                    continue;
                }
                let budget = self.link_video_budget(slot, track);
                let live: Vec<u8> = (0..LOCAL_VIDEO_LAYERS_MAX as u8)
                    .filter(|layer| self.layer_live(track, *layer, now))
                    .collect();
                let stepped = self
                    .link_mut(slot)
                    .and_then(|link| link.track_mut(track))
                    .and_then(|link_track| {
                        link_track.step(budget, &|layer| live.contains(&layer), now)
                    });
                if let Some(layer) = stepped
                    && let Some(index) = self.layer_index(track, layer)
                {
                    self.request_keyframe_at(index, now);
                    changed = true;
                }
            }
        }
        if changed {
            self.update_layer_caps(now);
        }
    }

    fn force_reports(&mut self, now: Micros) {
        for clock in self.report_clocks_mut() {
            clock.report_now(now);
        }
    }

    fn retransmit(
        &mut self,
        index: usize,
        sequence: u16,
        now: Micros,
        role: PathRole,
        stats: &mut SessionStats,
    ) {
        let Some(lane) = self.lane(role) else {
            return;
        };
        let transport_cc = lane.peek_transport_cc();
        let sender = &self.video[index];
        let Some(rtx_ssrc) = sender.rtx_ssrc else {
            return;
        };
        let media_ssrc = sender.ssrc;
        if sender
            .hosted_floor
            .is_some_and(|(floor, since)| u32::from(sequence.wrapping_sub(floor)) >= since)
        {
            return;
        }
        let raw = sequence.wrapping_add(sender.link_packets);
        let repair = Repair {
            ssrc: media_ssrc,
            sequence,
        };
        if lane.paced.retransmit_waits(repair) {
            return;
        }
        let repaired_rid = sender.repaired_rid;
        self.rtx_payload.clear();
        let Some(cached) =
            self.retransmit
                .copy_payload_into(media_ssrc, raw, now, &mut self.rtx_payload)
        else {
            return;
        };
        let Some(payload_type) = rtx_payload_type(cached.payload_type) else {
            return;
        };
        let mut extensions = [transport_cc; 3];
        let mut count = 0;
        let cached_extensions = cached
            .header_extension
            .map_or(0, |set| set.extension_count());
        for position in 0..cached_extensions {
            extensions[count] = cached
                .header_extension
                .and_then(|set| set.extension_at(position))
                .expect("a cached extension index is in range");
            count += 1;
        }
        if let Some(repaired_rid) = repaired_rid {
            extensions[count] = repaired_rid;
            count += 1;
        }
        extensions[count] = transport_cc;
        count += 1;
        let parts = RtpPacketParts {
            payload_type,
            sequence: self.video[index].rtx_sequence,
            timestamp: cached.timestamp,
            ssrc: rtx_ssrc,
            marker: cached.marker,
        };
        let mut datagram = Vec::with_capacity(MEDIA_DATAGRAM_LEN_MAX);
        let original = sequence.to_be_bytes();
        encode_media_datagram(
            MediaDatagramKind::Rtx,
            parts,
            &extensions[..count],
            &[&original, &self.rtx_payload],
            &mut datagram,
        )
        .expect("a cached packet encodes as RTX");
        let offset = MEDIA_DATAGRAM_KIND_LEN + transport_cc_value_offset(&extensions[..count]);
        let target_bps = self.bwe.target_bps(role);
        let lane = self.lane_mut(role).expect("the lane was found above");
        if !lane
            .retransmit_budget
            .try_spend(now, datagram.len(), target_bps)
        {
            stats.retransmits_refused_budget += 1;
            return;
        }
        if !lane.paced.push_retransmit(now, offset, repair, datagram) {
            stats.datagrams_dropped_paced += 1;
            return;
        }
        let sender = &mut self.video[index];
        sender.rtx_sequence = sender.rtx_sequence.wrapping_add(1);
    }

    pub(crate) fn release_paced(
        &mut self,
        role: PathRole,
        now: Micros,
        transmits: &mut TransmitQueue,
        stats: &mut SessionStats,
    ) {
        let Some(pacing_bps) = self.bwe.pacing_bps(role, now) else {
            return;
        };
        let lane = match role {
            PathRole::Primary => &mut self.primary,
            PathRole::Moving => match self.moving.as_mut() {
                Some(lane) => lane,
                None => return,
            },
            PathRole::Link(slot) => match self
                .links
                .get_mut(usize::from(slot))
                .and_then(Option::as_mut)
            {
                Some(link) => &mut link.lane,
                None => return,
            },
        };
        stats.datagrams_dropped_paced += lane.paced.expire(now);
        lane.paced.set_rate(now, pacing_bps);
        while transmits.datagram_room()
            && !lane.paced.is_empty()
            && !self.bwe.waiting_for_camera_feedback(role, now)
        {
            let Some(Released {
                transport_cc_offset: offset,
                repair,
                mut datagram,
            }) = lane.paced.pop_ready()
            else {
                break;
            };
            let sequence = lane.transport_cc_sequence;
            datagram[offset..offset + 2].copy_from_slice(&sequence.to_be_bytes());
            let fec = datagram[0] == MediaDatagramKind::Fec.value();
            let protection = fec || repair.is_some();
            assert_eq!(
                repair.is_some(),
                datagram[0] == MediaDatagramKind::Rtx.value()
            );
            let rtp = &datagram[MEDIA_DATAGRAM_KIND_LEN..];
            if !protection && !role.is_link() {
                if let Ok((_, header_len)) = parse_header_view(rtp) {
                    self.bwe
                        .on_video_overhead(MEDIA_DATAGRAM_KIND_LEN + header_len);
                }
                self.retransmit.mark_sent(
                    u32::from_be_bytes([rtp[8], rtp[9], rtp[10], rtp[11]]),
                    u16::from_be_bytes([rtp[2], rtp[3]]),
                    now,
                );
            }
            let len = datagram.len();
            if self.video_fec
                && role == PathRole::Primary
                && let Some(share) = self.protection.on_sent(protection, len, now)
            {
                self.bwe.set_protection_share(share);
            }
            let queued = transmits.push_paced(datagram).is_ok();
            assert!(queued);
            self.bwe.on_sent(role, sequence, now, len);
            lane.commit_transport_cc();
            if repair.is_some() {
                stats.retransmits_sent += 1;
            } else if !fec {
                stats.video_packets_sent += 1;
            }
        }
    }

    pub(crate) fn release_probes(
        &mut self,
        role: PathRole,
        now: Micros,
        transmits: &mut TransmitQueue,
        stats: &mut SessionStats,
    ) {
        let Some(ssrc) = self.probe_ssrc(role) else {
            self.bwe.clear_probe_due(role);
            return;
        };
        while transmits.datagram_room() {
            if self.bwe.next_probe(role, now) != ProbeSend::Send {
                return;
            }
            let probe_len = self.bwe.probe_len(role);
            assert!(probe_len > UPLINK_PROBE_HEADER_LEN);
            assert!(probe_len <= UPLINK_PROBE_DATAGRAM_LEN);
            let padding_len = u8::try_from(probe_len - UPLINK_PROBE_HEADER_LEN)
                .expect("a probe's padding fits one RTP padding run");
            let probe_sequence = self.probe_sequence;
            let lane = self.lane_mut(role).expect("a probe ssrc needs the lane");
            let sequence = lane.transport_cc_sequence;
            let mut padding = [0u8; MOVE_PROBE_PADDING_LEN as usize];
            padding[usize::from(padding_len) - 1] = padding_len;
            let padding = &padding[..usize::from(padding_len)];
            let mut datagram = Vec::with_capacity(probe_len);
            encode_media_datagram(
                MediaDatagramKind::Rtp,
                RtpPacketParts {
                    payload_type: RTP_PROBE_PAYLOAD_TYPE,
                    sequence: probe_sequence,
                    timestamp: 0,
                    ssrc,
                    marker: false,
                },
                &[lane.peek_transport_cc()],
                &[padding],
                &mut datagram,
            )
            .expect("a padding probe encodes");
            datagram[MEDIA_DATAGRAM_KIND_LEN] |= RTP_PADDING_BIT;
            let len = datagram.len();
            assert_eq!(len, probe_len);
            if transmits.push_paced(datagram).is_err() {
                stats.datagrams_dropped_send_full += 1;
                return;
            }
            lane.last_sent = Some(now);
            lane.commit_transport_cc();
            self.probe_sequence = self.probe_sequence.wrapping_add(1);
            self.bwe.on_sent(role, sequence, now, len);
            match role {
                PathRole::Primary | PathRole::Link(_) => stats.uplink_probes_sent += 1,
                PathRole::Moving => stats.move_probes_sent += 1,
            }
        }
    }

    fn probe_ssrc(&self, role: PathRole) -> Option<u32> {
        let lane = self.lane(role)?;
        if !lane.paced.is_empty() || lane.datagram_len_max < UPLINK_PROBE_DATAGRAM_LEN {
            return None;
        }
        self.audio
            .iter()
            .find(|sender| sender.source == AudioSource::Microphone)
            .and_then(|sender| sender.ssrc)
    }

    pub(crate) fn next_deadline(
        &self,
        now: Micros,
        host_room: bool,
        moving_room: bool,
        link_rooms: [bool; LINK_SLOTS],
        realtime_room: bool,
    ) -> Option<Micros> {
        let links = self.links.iter().enumerate().flat_map(|(slot, link)| {
            let room = link_rooms[slot];
            [
                link.as_ref()
                    .and_then(|link| link.lane.paced.next_deadline(now, room)),
                self.bwe
                    .probe_due(link_role(slot))
                    .filter(|_| room && link.is_some())
                    .map(|due| due.max(now)),
            ]
        });
        [
            self.primary.paced.next_deadline(now, host_room),
            self.moving
                .as_ref()
                .and_then(|lane| lane.paced.next_deadline(now, moving_room)),
            self.moving_probe_due(now)
                .filter(|_| moving_room)
                .map(|due| due.max(now)),
            self.bwe
                .probe_due(PathRole::Moving)
                .filter(|_| moving_room)
                .map(|due| due.max(now)),
            self.bwe
                .probe_due(PathRole::Primary)
                .filter(|_| host_room)
                .map(|due| due.max(now)),
            self.bwe.next_deadline(),
            self.next_sender_report().filter(|_| realtime_room),
        ]
        .into_iter()
        .chain(links)
        .flatten()
        .min()
    }

    fn report_clocks_mut(&mut self) -> impl Iterator<Item = &mut SenderClock> + '_ {
        self.audio
            .iter_mut()
            .filter_map(|sender| sender.report.as_mut())
            .chain(self.video.iter_mut().map(|sender| &mut sender.report))
    }

    fn next_sender_report(&self) -> Option<Micros> {
        self.audio
            .iter()
            .filter_map(|sender| sender.report.as_ref())
            .chain(self.video.iter().map(|sender| &sender.report))
            .filter_map(SenderClock::next_report)
            .min()
    }

    pub(crate) fn send_reports(
        &mut self,
        now: Micros,
        queues: &mut LaneQueues<'_>,
        stats: &mut SessionStats,
    ) {
        if !queues.primary.realtime_room() {
            return;
        }
        let reports: Vec<SenderReportInput> = self
            .report_clocks_mut()
            .filter_map(|clock| clock.report_due(now))
            .collect();
        let moving_len_max = queues
            .moving
            .as_ref()
            .and(self.moving.as_ref())
            .map(|lane| lane.datagram_len_max);
        let datagram_len_max = moving_len_max.map_or(self.primary.datagram_len_max, |moving| {
            moving.min(self.primary.datagram_len_max)
        });
        let mut datagram: Vec<u8> = Vec::new();
        for report in reports.iter().filter(|_| !self.mesh_room) {
            let packet = build_sender_report(report).expect("an assigned SSRC is never zero");
            if !datagram.is_empty() && datagram.len() + packet.len() > datagram_len_max {
                push_rtcp_datagrams(std::mem::take(&mut datagram), queues, stats);
            }
            if datagram.is_empty() {
                datagram.reserve(datagram_len_max);
                datagram.push(MediaDatagramKind::Rtcp.value());
            }
            datagram.extend_from_slice(&packet);
        }
        if !datagram.is_empty() {
            push_rtcp_datagrams(datagram, queues, stats);
        }
        for slot in 0..LINK_SLOTS {
            self.send_link_reports(slot, &reports, queues, stats);
        }
    }

    fn send_link_reports(
        &self,
        slot: usize,
        reports: &[SenderReportInput],
        queues: &mut LaneQueues<'_>,
        stats: &mut SessionStats,
    ) {
        let (Some(link), Some(queue)) =
            (self.links[slot].as_ref(), queues.links[slot].as_deref_mut())
        else {
            return;
        };
        if !link.routed {
            return;
        }
        let mut datagram: Vec<u8> = Vec::new();
        for report in reports {
            let audio = self
                .audio
                .iter()
                .find(|sender| sender.ssrc == Some(report.ssrc));
            let translated = if let Some(sender) = audio {
                link.routes_audio(sender.source).then_some(*report)
            } else {
                self.video
                    .iter()
                    .find(|sender| sender.ssrc == report.ssrc)
                    .and_then(|sender| {
                        let link_track = link.track(sender.track)?;
                        (link_track.selected == Some(sender.layer)).then_some(SenderReportInput {
                            ssrc: link_track.egress_ssrc,
                            rtp_time: report.rtp_time.wrapping_add(link_track.ts_offset),
                            ..*report
                        })
                    })
            };
            let Some(translated) = translated else {
                continue;
            };
            let packet = build_sender_report(&translated).expect("an assigned SSRC is never zero");
            if !datagram.is_empty()
                && datagram.len() + packet.len() > link.lane.datagram_len_max
                && !queue.push_datagram(std::mem::take(&mut datagram))
            {
                stats.datagrams_dropped_send_full += 1;
            }
            if datagram.is_empty() {
                datagram.push(MediaDatagramKind::Rtcp.value());
            }
            datagram.extend_from_slice(&packet);
        }
        if !datagram.is_empty() && !queue.push_datagram(datagram) {
            stats.datagrams_dropped_send_full += 1;
        }
    }

    pub(crate) fn set_sink_wants(&mut self, wants: &[SinkWant], now: Micros) {
        self.bwe.set_sink_wants(wants, now);
        self.size_retransmit_history();
    }

    pub(crate) fn set_camera_backup(&mut self, rung: Option<u8>, now: Micros) {
        self.bwe.set_camera_backup(rung, now);
        self.size_retransmit_history();
    }

    pub(crate) fn set_video_published(&mut self, track: VideoTrack, published: bool, now: Micros) {
        self.bwe.video_published(track, published, now);
    }

    pub(crate) fn replace_grants(
        &mut self,
        limits: &[LayerLimit],
        sources: &[SourceLimit],
        now: Micros,
    ) {
        self.bwe.replace_grants(limits, sources, now);
        self.size_retransmit_history();
    }

    pub(crate) fn set_audio_ceiling(&mut self, source: AudioSource, bps: u32, now: Micros) {
        self.bwe.set_audio_ceiling(source, bps, now);
    }

    pub(crate) fn set_audio_limits(&mut self, limits: AudioLimits, now: Micros) {
        let limits =
            [AudioSource::Microphone, AudioSource::ScreenAudio].map(|source| limits.get(source));
        self.bwe.set_audio_limits(limits, now);
    }

    pub(crate) fn video_track_of(&self, ssrc: u32) -> Option<VideoTrack> {
        self.bwe.track_of(ssrc)
    }

    pub(crate) fn request_layer_keyframe(&mut self, track: VideoTrack, layer: u8, now: Micros) {
        if !self.publishing {
            return;
        }
        if let Some(index) = self.layer_index(track, layer) {
            self.request_keyframe_at(index, now);
        }
    }

    pub(crate) fn pacing_bps(&mut self, role: PathRole, now: Micros) -> Option<u32> {
        self.bwe.pacing_bps(role, now)
    }

    pub(crate) fn set_link_rtt(&mut self, slot: u8, rtt: Duration) {
        self.bwe.set_rtt(PathRole::Link(slot), rtt);
    }

    pub(crate) fn poll_feedback(&mut self, now: Micros) -> Option<PathRole> {
        self.bwe.poll_feedback(now)
    }

    pub(crate) fn on_ecn(&mut self, role: PathRole, ecn: EcnCounts, now: Micros) {
        self.bwe.on_ecn(role, ecn.ce_marks, ecn.acked_packets, now);
    }

    pub(crate) fn refresh_targets(&mut self, now: Micros) {
        self.bwe.refresh(now);
        self.update_link_rungs(now);
    }

    pub(crate) fn take_targets(&mut self) -> impl Iterator<Item = TrackTarget> + '_ {
        self.bwe.take_targets()
    }
}

fn push_rtcp_datagrams(datagram: Vec<u8>, queues: &mut LaneQueues<'_>, stats: &mut SessionStats) {
    if let Some(moving) = queues.moving.as_deref_mut()
        && !moving.push_datagram(datagram.clone())
    {
        stats.datagrams_dropped_send_full += 1;
    }
    if !queues.primary.push_datagram(datagram) {
        stats.datagrams_dropped_send_full += 1;
    }
}
