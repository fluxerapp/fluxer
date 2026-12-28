// SPDX-License-Identifier: AGPL-3.0-or-later

mod audio;
pub mod budget;
mod nack;
mod received;
pub mod sync;
mod timing;
mod video;

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::time::Duration;

use bytes::Bytes;
use fluxer_voice_protocol::media_contract::{
    ACTIVE_AUDIO_DECODERS_MAX, ACTIVE_VIDEO_DECODERS_MAX, RTCP_REPORTS_MAX,
    RTP_AUDIO_LEVEL_EXTENSION_ID, RTP_TRANSPORT_CC_EXTENSION_ID, RTP_VIDEO_FEC_PAYLOAD_TYPE,
};
use fluxer_voice_protocol::quic::framing::KeyframeStreamHeader;
use fluxer_voice_protocol::rtp::fec::{FecDecoder, FecMediaPacket};
use fluxer_voice_protocol::rtp::packet::rtp_media_payload_len;
use fluxer_voice_protocol::rtp::rtcp_transport_cc::TransportCcReceiver;
use fluxer_voice_protocol::rtp::rtp_header_extension::transport_cc_sequence;
use fluxer_voice_protocol::rtp::{
    JitterPacket, RTP_AUDIO_CLOCK_RATE_HZ, RTP_VIDEO_CLOCK_RATE_HZ, RtpFrame, RtpReceptionStart,
    RtpReceptionStats, SenderReportInput, build_nack, build_receiver_report, ntp_to_compact,
    parse_header_view, restore_rtx_frame,
};
use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;
use fluxer_voice_protocol::video_rtp::depacketizer_payload_arena::{
    DepacketizerPayloadArena, DepacketizerPayloadArenaConfig,
};

pub use nack::{
    NACK_GAP_MAX, NACK_GAP_SPAN, NACK_PENDING_MAX, NACK_REORDER_SAMPLES, NACK_REPAIR_WINDOW_MIN,
    NACK_RESEND_DELAY_MIN, NACK_RETRIES_MAX, NACK_ROUND_TRIP_TIME, NACK_TRACKERS_MAX,
    repair_window,
};
pub use timing::{
    RECOVERY_DELAY_MAX, RECOVERY_DELAY_QUANTILE, RECOVERY_DELAY_SAMPLES, RECOVERY_DELAY_WINDOW,
    RELEASE_DELAY_DECAY_PER_SECOND, RELEASE_LATE_SLACK, RENDER_JITTER_DELAY_MAX,
    RENDER_JITTER_QUANTILE, RENDER_JITTER_WINDOW,
};
pub use video::{
    DECODED_SIZE_TOLERANCE_PERCENT, KEYFRAME_REQUEST_INTERVAL, VIDEO_ASSEMBLER_FRAMES_MAX,
    VIDEO_ASSEMBLER_PACKETS_MAX, VIDEO_FRAME_RATE_MAX, VIDEO_REORDER_BYTES_MAX,
    VIDEO_REORDER_FRAMES_MAX, VIDEO_UNREPAIRED_ROUND_TRIPS, VIDEO_UNREPAIRED_WAIT_MIN,
    exceeds_grant,
};
pub(crate) use video::{DecodedVerdict, DecodedVideo};

use self::audio::{AudioArrival, AudioStream};
use self::nack::NackScheduler;
use self::received::ReceivedWindow;
use self::sync::{
    SYNC_INTERVAL, StreamSynchronization, SyncDelays, SyncMeasurements, compute_relative_delay,
};
use self::video::{AssembledFrame, VideoPacket, VideoStream, packet_marks_keyframe};
pub(crate) use self::video::{codec_for_payload_type, media_payload_type_for_rtx};
use crate::clock::{Micros, deadline_after};
use crate::migrate::merge::MediaClass;
use crate::migrate::{LINK_SLOTS, PathRole};
use crate::session::{
    AudioSource, PeerConnection, PlayoutStream, SsrcAssignment, SsrcKind, VideoTrack,
};

pub const AUDIO_JITTER_FLOOR_PACKETS_MAX: usize = 23;

pub const AUDIO_PACKET_DURATION: Duration = Duration::from_millis(20);

pub const AUDIO_STREAMS_MAX: usize = ACTIVE_AUDIO_DECODERS_MAX;

pub const VIDEO_STREAMS_MAX: usize = ACTIVE_VIDEO_DECODERS_MAX;

pub const RTCP_FEEDBACK_INTERVAL: Duration = Duration::from_millis(50);

pub const RTCP_NACK_BATCHES_PER_INTERVAL_MAX: usize = 8;

pub const KEYFRAME_REQUESTS_PER_INTERVAL_MAX: usize = 16;

pub const RTCP_REPORT_INTERVAL: Duration = Duration::from_secs(5);

pub const JITTER_FLOOR_STEP_INTERVAL: Duration = Duration::from_secs(1);

const RTCP_FEEDBACK_PAYLOAD_TYPE: u8 = 205;
const RTCP_FEEDBACK_NACK_FORMAT: u8 = 1;
const RTCP_FEEDBACK_TRANSPORT_CC_FORMAT: u8 = 15;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RtcpPurpose {
    Nack { media_ssrc: u32 },
    TransportCc,
    Report,
}

#[must_use]
pub fn rtcp_purpose(packet: &[u8]) -> RtcpPurpose {
    if packet.len() < 12 || packet[1] != RTCP_FEEDBACK_PAYLOAD_TYPE {
        return RtcpPurpose::Report;
    }
    match packet[0] & 0x1f {
        RTCP_FEEDBACK_NACK_FORMAT => RtcpPurpose::Nack {
            media_ssrc: u32::from_be_bytes([packet[8], packet[9], packet[10], packet[11]]),
        },
        RTCP_FEEDBACK_TRANSPORT_CC_FORMAT => RtcpPurpose::TransportCc,
        _ => RtcpPurpose::Report,
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct RecvStats {
    pub packets_dropped_malformed: u64,
    pub packets_dropped_unrouted: u64,
    pub audio_frames_concealed: u64,
    pub video_frames_dropped: u64,
    pub video_frames_skipped: u64,
    pub nacks_sent: u64,
    pub keyframe_requests_sent: u64,
    pub transport_cc_feedback_sent: u64,
    pub video_packets_recovered: u64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Arrival {
    Original,
    Streamed,
    Retransmitted,
    Recovered,
}

impl Arrival {
    fn counted(self) -> bool {
        matches!(self, Self::Original | Self::Streamed)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RecvStreamStats {
    pub peer: PeerConnection,
    pub ssrc: u32,
    pub kind: SsrcKind,
    pub packets_received: u64,
    pub packets_lost: i32,
    pub jitter_micros: u64,
    pub frames_received: u64,
    pub frames_concealed: u64,
    pub frames_dropped: u64,
    pub decrypt_failures: u64,
    pub av_offset_ms: Option<i32>,
    pub transit_micros: Option<u64>,
}

#[derive(Clone, Copy)]
struct ReportAnchor {
    arrival: Micros,
    rtp_time: u32,
}

struct StreamReception {
    rtp: RtpReceptionStats,
    report: Option<ReportAnchor>,
    transit_micros: Option<u64>,
    received: ReceivedWindow,
    sync: SyncMeasurements,
    frames_received: u64,
    frames_concealed: u64,
    frames_dropped: u64,
    decrypt_failures: u64,
}

const TRANSIT_SMOOTHING_SHIFT: u32 = 4;

impl StreamReception {
    fn observe_transit(&mut self, rtp_time: u32, now: Micros, half_round_trip: Option<Duration>) {
        let (Some(anchor), Some(half)) = (self.report, half_round_trip) else {
            return;
        };
        let since_report = i128::from(now.0) - i128::from(anchor.arrival.0);
        let media_after_report = i128::from(rtp_time.wrapping_sub(anchor.rtp_time) as i32)
            * 1_000_000
            / i128::from(RTP_AUDIO_CLOCK_RATE_HZ);
        let transit = since_report - media_after_report
            + i128::try_from(half.as_micros()).expect("a half round trip fits i128");
        let Ok(transit) = u64::try_from(transit) else {
            return;
        };
        self.transit_micros = Some(match self.transit_micros {
            None => transit,
            Some(previous) => {
                let previous = i128::from(previous);
                let step = (i128::from(transit) - previous) >> TRANSIT_SMOOTHING_SHIFT;
                u64::try_from(previous + step).unwrap_or(transit)
            }
        });
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RecvOutput {
    Audio {
        peer: PeerConnection,
        source: AudioSource,
        ssrc: u32,
        sequence: u16,
        timestamp: u32,
        marker: bool,
        voice_activity: Option<bool>,
        payload: Bytes,
    },
    Video {
        peer: PeerConnection,
        track: VideoTrack,
        layer: u8,
        ssrc: u32,
        codec: VideoRtpCodec,
        keyframe: bool,
        rtp_timestamp: u32,
        first_sequence: u16,
        last_sequence: u16,
        data: Bytes,
    },
    Rtcp(Bytes),
    MovingRtcp(Bytes),
    LinkRtcp(u8, Bytes),
    KeyframeRequest {
        ssrc: u32,
    },
    PlayoutDelay {
        peer: PeerConnection,
        track: VideoTrack,
        audio_ms: u32,
        video_ms: u32,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Route {
    peer: PeerConnection,
    kind: SsrcKind,
}

#[derive(Default)]
struct DueIndex {
    by_ssrc: BTreeMap<u32, Micros>,
    order: BTreeSet<(Micros, u32)>,
}

impl DueIndex {
    fn set(&mut self, ssrc: u32, due: Option<Micros>) {
        if self.by_ssrc.get(&ssrc).copied() == due {
            return;
        }
        if let Some(previous) = self.by_ssrc.remove(&ssrc) {
            self.order.remove(&(previous, ssrc));
        }
        if let Some(due) = due {
            self.by_ssrc.insert(ssrc, due);
            self.order.insert((due, ssrc));
        }
        assert_eq!(self.by_ssrc.len(), self.order.len());
    }

    fn earliest(&self) -> Option<Micros> {
        self.order.first().map(|&(due, _)| due)
    }

    fn due_by(&self, now: Micros, ssrcs: &mut Vec<u32>) {
        ssrcs.extend(
            self.order
                .iter()
                .take_while(|&&(due, _)| due <= now)
                .map(|&(_, ssrc)| ssrc),
        );
    }

    fn clear(&mut self) {
        self.by_ssrc.clear();
        self.order.clear();
    }
}

#[derive(Debug, Clone)]
struct PairSync {
    peer: PeerConnection,
    track: VideoTrack,
    sync: StreamSynchronization,
    audio_delay_ms: Option<i32>,
    video_delay_ms: Option<i32>,
    last_video_receive_ms: Option<i64>,
    emitted: Option<SyncDelays>,
    offset_ms: Option<i32>,
}

impl PairSync {
    fn has_delay(&self) -> bool {
        self.emitted
            .is_some_and(|delays| delays.audio_ms > 0 || delays.video_ms > 0)
    }

    fn expire_camera(&mut self, now_ms: i64) -> Option<SyncDelays> {
        if now_ms - self.last_video_receive_ms? < AV_OFFSET_FRESH_MS {
            return None;
        }
        self.sync = StreamSynchronization::default();
        self.last_video_receive_ms = None;
        self.has_delay().then_some(SyncDelays {
            audio_ms: 0,
            video_ms: 0,
        })
    }
}

fn pair_audio_source(track: VideoTrack) -> AudioSource {
    match track {
        VideoTrack::Camera => AudioSource::Microphone,
        VideoTrack::Screen => AudioSource::ScreenAudio,
    }
}

fn delay_ms(delay: Duration) -> i32 {
    i32::try_from(delay.as_millis()).unwrap_or(i32::MAX)
}

fn emitted_ms(ms: i32) -> u32 {
    u32::try_from(ms).unwrap_or(0)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct PlayoutTarget {
    peer: PeerConnection,
    source: AudioSource,
    target: Duration,
    round: u64,
}

const AV_OFFSET_FRESH_MS: i64 = 2_000;

fn micros_ms(now: Micros) -> i64 {
    i64::try_from(now.0 / 1_000).unwrap_or(i64::MAX)
}

pub struct Receiver {
    reporter_ssrc: u32,
    routes: BTreeMap<u32, Route>,
    peers: BTreeMap<PeerConnection, Vec<u32>>,
    rtx: BTreeMap<u32, u32>,
    audio: BTreeMap<u32, AudioStream>,
    video: BTreeMap<u32, VideoStream>,
    video_due: DueIndex,
    due_scratch: Vec<u32>,
    reception: BTreeMap<u32, StreamReception>,
    nack: NackScheduler,
    transport_cc: TransportCcReceiver,
    moving_transport_cc: Option<TransportCcReceiver>,
    link_transport_cc: [Option<Box<TransportCcReceiver>>; LINK_SLOTS],
    jitter_floor: usize,
    jitter_floor_target: usize,
    jitter_floor_stepped: Option<Micros>,
    playout_targets: Vec<PlayoutTarget>,
    playout_round: u64,
    arena: Option<DepacketizerPayloadArena>,
    last_feedback: Option<Micros>,
    feedback_base_rtt: Option<(Micros, Duration)>,
    next_report: Option<Micros>,
    sync_pairs: Vec<PairSync>,
    sync_resets: Vec<(PeerConnection, VideoTrack)>,
    next_sync: Option<Micros>,
    stats: RecvStats,
    padding_packets_dropped: u64,
    duplicate_rtx_packets_dropped: u64,
    rtt: Option<Duration>,
    fec: BTreeMap<u32, FecDecoder>,
    fec_recovered: VecDeque<RtpFrame>,
    video_fec: bool,
}

impl Receiver {
    #[must_use]
    pub fn new(reporter_ssrc: u32) -> Self {
        assert!(reporter_ssrc != 0);
        Self {
            reporter_ssrc,
            routes: BTreeMap::new(),
            peers: BTreeMap::new(),
            rtx: BTreeMap::new(),
            audio: BTreeMap::new(),
            video: BTreeMap::new(),
            video_due: DueIndex::default(),
            due_scratch: Vec::with_capacity(AUDIO_STREAMS_MAX.max(VIDEO_STREAMS_MAX)),
            reception: BTreeMap::new(),
            nack: NackScheduler::default(),
            transport_cc: TransportCcReceiver::new(),
            moving_transport_cc: None,
            link_transport_cc: [const { None }; LINK_SLOTS],
            jitter_floor: 0,
            jitter_floor_target: 0,
            jitter_floor_stepped: None,
            playout_targets: Vec::with_capacity(AUDIO_STREAMS_MAX),
            playout_round: 0,
            arena: None,
            last_feedback: None,
            feedback_base_rtt: None,
            next_report: None,
            sync_pairs: Vec::new(),
            sync_resets: Vec::new(),
            next_sync: None,
            stats: RecvStats::default(),
            padding_packets_dropped: 0,
            duplicate_rtx_packets_dropped: 0,
            rtt: None,
            fec: BTreeMap::new(),
            fec_recovered: VecDeque::new(),
            video_fec: false,
        }
    }

    #[must_use]
    pub fn stats(&self) -> RecvStats {
        self.stats
    }

    #[must_use]
    pub fn padding_packets_dropped(&self) -> u64 {
        self.padding_packets_dropped
    }

    #[must_use]
    pub fn duplicate_rtx_packets_dropped(&self) -> u64 {
        self.duplicate_rtx_packets_dropped
    }

    pub fn stream_stats(&self, out: &mut Vec<RecvStreamStats>) {
        out.clear();
        for (&ssrc, reception) in &self.reception {
            let Some(route) = self.routes.get(&ssrc) else {
                continue;
            };
            if matches!(route.kind, SsrcKind::Rtx { .. }) {
                continue;
            }
            let av_offset_ms = match route.kind {
                SsrcKind::Video { track, .. } => self
                    .sync_pairs
                    .iter()
                    .find(|pair| pair.peer == route.peer && pair.track == track)
                    .and_then(|pair| pair.offset_ms),
                _ => None,
            };
            out.push(RecvStreamStats {
                peer: route.peer,
                ssrc,
                kind: route.kind,
                packets_received: reception.rtp.packets_received(),
                packets_lost: reception.rtp.packets_lost(),
                jitter_micros: reception.rtp.jitter_micros(),
                frames_received: reception.frames_received,
                frames_concealed: reception.frames_concealed,
                frames_dropped: reception.frames_dropped,
                decrypt_failures: reception.decrypt_failures,
                av_offset_ms,
                transit_micros: reception.transit_micros,
            });
        }
    }

    pub fn frame_delivered(&mut self, ssrc: u32) {
        if let Some(reception) = self.reception.get_mut(&ssrc) {
            reception.frames_received += 1;
        }
    }

    pub fn frame_undecrypted(&mut self, ssrc: u32) {
        if let Some(reception) = self.reception.get_mut(&ssrc) {
            reception.decrypt_failures += 1;
        }
    }

    fn video_frames_dropped(&mut self, ssrc: u32, dropped: u64) {
        if dropped == 0 {
            return;
        }
        self.stats.video_frames_dropped += dropped;
        if let Some(reception) = self.reception.get_mut(&ssrc) {
            reception.frames_dropped += dropped;
        }
    }

    #[must_use]
    pub fn buffered_packets(&self, ssrc: u32) -> Option<usize> {
        self.video.get(&ssrc).map(VideoStream::buffered_packets)
    }

    #[must_use]
    pub fn buffered_frames(&self, ssrc: u32) -> Option<usize> {
        self.video.get(&ssrc).map(VideoStream::buffered_frames)
    }

    #[must_use]
    pub fn needs_keyframe(&self, ssrc: u32) -> Option<bool> {
        self.video.get(&ssrc).map(VideoStream::needs_keyframe)
    }

    pub fn keyframe_unopened(
        &mut self,
        ssrc: u32,
        last_sequence: u16,
        keyed: bool,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let Some(stream) = self.video.get_mut(&ssrc) else {
            return;
        };
        stream.keyframe_unopened(last_sequence, keyed);
        self.request_keyframe(ssrc, now, out);
    }

    pub fn held_keyframe_ssrcs(&self, held: &mut Vec<(u32, VideoTrack)>) {
        for (&ssrc, stream) in &self.video {
            if let Some(Route {
                kind: SsrcKind::Video { track, .. },
                ..
            }) = self.routes.get(&ssrc)
                && stream.keyframe_held()
            {
                held.push((ssrc, *track));
            }
        }
    }

    pub fn release_held_keyframe(
        &mut self,
        ssrc: u32,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let Some(stream) = self.video.get_mut(&ssrc) else {
            return;
        };
        stream.release_held_keyframe();
        self.request_keyframe(ssrc, now, out);
    }

    pub fn keyframe_request_refused(&mut self, ssrc: u32) {
        let Some(stream) = self.video.get_mut(&ssrc) else {
            return;
        };
        stream.keyframe_request_refused();
        self.index_video(ssrc);
        self.stats.keyframe_requests_sent = self
            .stats
            .keyframe_requests_sent
            .checked_sub(1)
            .expect("a refused keyframe request was counted as sent");
    }

    pub fn decoder_needs_keyframe(
        &mut self,
        peer: PeerConnection,
        track: VideoTrack,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let Some(ssrcs) = self.peers.get(&peer) else {
            return;
        };
        let latest = ssrcs
            .iter()
            .filter(|&&ssrc| {
                matches!(
                    self.route_kind(ssrc),
                    Some(SsrcKind::Video { track: routed, .. }) if routed == track
                )
            })
            .filter_map(|&ssrc| {
                let stream = self.video.get(&ssrc)?;
                stream.codec()?;
                Some((stream.last_heard(), ssrc))
            })
            .max();
        let Some((_, ssrc)) = latest else {
            return;
        };
        let stream = self.video.get_mut(&ssrc).expect("the stream was found");
        stream.declare_loss();
        self.request_keyframe(ssrc, now, out);
    }

    pub fn video_frame_unopened(&mut self, ssrc: u32) {
        self.video_frames_dropped(ssrc, 1);
    }

    pub fn map_peer(&mut self, peer: PeerConnection, ssrcs: &[SsrcAssignment]) {
        let previous = self.peers.remove(&peer).unwrap_or_default();
        for ssrc in previous {
            let kept = ssrcs.iter().any(|assignment| {
                assignment.ssrc == ssrc && self.route_kind(ssrc) == Some(assignment.kind)
            });
            if !kept {
                self.unroute(ssrc, peer);
            }
        }
        if ssrcs.is_empty() {
            self.forget_unpaired(peer);
            self.forget_unrouted_playout_targets();
            return;
        }
        for assignment in ssrcs {
            if let Some(route) = self.routes.get(&assignment.ssrc)
                && route.peer != peer
            {
                let owner = route.peer;
                self.unroute(assignment.ssrc, owner);
                if let Some(owned) = self.peers.get_mut(&owner) {
                    owned.retain(|ssrc| *ssrc != assignment.ssrc);
                }
            }
            self.routes.insert(
                assignment.ssrc,
                Route {
                    peer,
                    kind: assignment.kind,
                },
            );
        }
        for assignment in ssrcs {
            if let SsrcKind::Rtx { track, layer } = assignment.kind
                && let Some(primary) = ssrcs
                    .iter()
                    .find(|other| other.kind == SsrcKind::Video { track, layer })
            {
                self.rtx.insert(assignment.ssrc, primary.ssrc);
            }
        }
        self.peers.insert(
            peer,
            ssrcs.iter().map(|assignment| assignment.ssrc).collect(),
        );
        self.forget_unpaired(peer);
        self.forget_unrouted_playout_targets();
    }

    pub fn unmap_peer(&mut self, peer: PeerConnection) {
        self.map_peer(peer, &[]);
    }

    pub fn clear(&mut self) {
        self.routes.clear();
        self.peers.clear();
        self.rtx.clear();
        self.audio.clear();
        self.video.clear();
        self.fec.clear();
        self.video_due.clear();
        self.reception.clear();
        self.nack.clear();
        self.transport_cc = TransportCcReceiver::new();
        self.moving_transport_cc = None;
        self.link_transport_cc = [const { None }; LINK_SLOTS];
        self.jitter_floor = 0;
        self.jitter_floor_target = 0;
        self.jitter_floor_stepped = None;
        self.playout_targets.clear();
        self.playout_round = 0;
        self.next_report = None;
        self.sync_pairs.clear();
        self.sync_resets.clear();
        self.next_sync = None;
    }

    fn route_kind(&self, ssrc: u32) -> Option<SsrcKind> {
        self.routes.get(&ssrc).map(|route| route.kind)
    }

    fn unroute(&mut self, ssrc: u32, peer: PeerConnection) {
        if self
            .routes
            .get(&ssrc)
            .is_some_and(|route| route.peer == peer)
        {
            self.routes.remove(&ssrc);
        }
        self.rtx.remove(&ssrc);
        self.rtx.retain(|_, primary| *primary != ssrc);
        self.audio.remove(&ssrc);
        if self.video.remove(&ssrc).is_some() {
            self.nack.forget(ssrc);
        }
        self.fec.remove(&ssrc);
        self.video_due.set(ssrc, None);
        self.reception.remove(&ssrc);
        if self.reception.is_empty() {
            self.next_report = None;
        }
    }

    pub fn on_rtp(&mut self, payload: &[u8], now: Micros, out: &mut impl FnMut(RecvOutput)) {
        self.on_rtp_via(PathRole::Primary, payload, true, now, out);
    }

    pub fn on_rtx(&mut self, payload: &[u8], now: Micros, out: &mut impl FnMut(RecvOutput)) {
        self.on_rtx_via(PathRole::Primary, payload, true, now, out);
    }

    pub fn set_video_fec(&mut self, negotiated: bool) {
        self.video_fec = negotiated;
        if !negotiated {
            self.fec.clear();
        }
    }

    pub fn on_fec(&mut self, payload: &[u8], now: Micros, out: &mut impl FnMut(RecvOutput)) {
        self.on_fec_via(PathRole::Primary, payload, true, now, out);
    }

    pub fn on_rtp_via(
        &mut self,
        path: PathRole,
        payload: &[u8],
        deliver: bool,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        match parse_rtp(payload) {
            Some(ParsedRtp::Media(frame)) => {
                self.observe_transport_cc(path, &frame, now, out);
                if deliver {
                    self.on_media(frame, Arrival::Original, now, out);
                    self.deliver_recovered(now, out);
                }
            }
            Some(ParsedRtp::Padding(frame)) => self.on_probe(path, &frame, now, out),
            None => self.stats.packets_dropped_malformed += 1,
        }
    }

    pub fn on_rtx_via(
        &mut self,
        path: PathRole,
        payload: &[u8],
        deliver: bool,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        match parse_rtp(payload) {
            Some(ParsedRtp::Media(frame)) => {
                self.observe_transport_cc(path, &frame, now, out);
                if deliver {
                    self.on_rtx_frame(&frame, now, out);
                    self.deliver_recovered(now, out);
                }
            }
            Some(ParsedRtp::Padding(frame)) => self.on_probe(path, &frame, now, out),
            None => self.stats.packets_dropped_malformed += 1,
        }
    }

    pub(crate) fn on_released(
        &mut self,
        rtx: bool,
        payload: &[u8],
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let Some(ParsedRtp::Media(frame)) = parse_rtp(payload) else {
            return;
        };
        if rtx {
            self.on_rtx_frame(&frame, now, out);
        } else {
            self.on_media(frame, Arrival::Original, now, out);
        }
        self.deliver_recovered(now, out);
    }

    pub fn on_fec_via(
        &mut self,
        path: PathRole,
        payload: &[u8],
        deliver: bool,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let Some(ParsedRtp::Media(frame)) = parse_rtp(payload) else {
            self.stats.packets_dropped_malformed += 1;
            return;
        };
        if frame.payload_type != RTP_VIDEO_FEC_PAYLOAD_TYPE {
            self.stats.packets_dropped_malformed += 1;
            return;
        }
        self.observe_transport_cc(path, &frame, now, out);
        if !deliver || !self.video_fec {
            return;
        }
        if !matches!(self.route_kind(frame.ssrc), Some(SsrcKind::Video { .. })) {
            self.stats.packets_dropped_unrouted += 1;
            return;
        }
        let ssrc = frame.ssrc;
        let decoder = self.fec.entry(ssrc).or_default();
        let recovered = &mut self.fec_recovered;
        let decoded = decoder.on_fec(&frame.payload, &mut |packet| {
            recovered.push_back(RtpFrame {
                payload_type: packet.payload_type,
                sequence: packet.sequence,
                timestamp: packet.timestamp,
                ssrc,
                marker: packet.marker,
                header_extension: packet.extensions,
                payload: Bytes::copy_from_slice(packet.payload),
            });
        });
        if decoded.is_err() {
            self.stats.packets_dropped_malformed += 1;
        }
        self.deliver_recovered(now, out);
    }

    fn deliver_recovered(&mut self, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        while let Some(frame) = self.fec_recovered.pop_front() {
            if self.already_received(frame.ssrc, frame.sequence) {
                continue;
            }
            self.stats.video_packets_recovered += 1;
            self.on_media(frame, Arrival::Recovered, now, out);
        }
    }

    pub fn open_moving_path(&mut self) {
        self.moving_transport_cc = Some(TransportCcReceiver::new());
    }

    pub fn close_moving_path(&mut self) {
        self.moving_transport_cc = None;
    }

    pub fn promote_moving_path(&mut self) {
        self.feedback_base_rtt = None;
        self.transport_cc = self
            .moving_transport_cc
            .take()
            .expect("a cut promotes an open moving path");
    }

    pub fn open_link_path(&mut self, slot: usize) {
        if let Some(recorder) = self.link_transport_cc.get_mut(slot) {
            *recorder = Some(Box::new(TransportCcReceiver::new()));
        }
    }

    pub fn close_link_path(&mut self, slot: usize) {
        if let Some(recorder) = self.link_transport_cc.get_mut(slot) {
            *recorder = None;
        }
    }

    fn link_feedback_pending(&self) -> bool {
        self.link_transport_cc
            .iter()
            .flatten()
            .any(|recorder| recorder.has_feedback())
    }

    pub(crate) fn rebase_video(&mut self, ssrc: u32) {
        if self.video.remove(&ssrc).is_some() {
            self.nack.forget(ssrc);
        }
        self.fec.remove(&ssrc);
        self.video_due.set(ssrc, None);
        self.reception.remove(&ssrc);
        if self.reception.is_empty() {
            self.next_report = None;
        }
    }

    pub fn reset_primary_path(&mut self) {
        self.feedback_base_rtt = None;
        self.transport_cc = TransportCcReceiver::new();
    }

    pub fn set_jitter_floor_target(&mut self, packets: usize, now: Micros) {
        self.jitter_floor_target = packets.min(AUDIO_JITTER_FLOOR_PACKETS_MAX);
        self.step_jitter_floor(now);
    }

    pub fn clear_jitter_floor(&mut self, now: Micros) {
        self.jitter_floor_target = 0;
        if self.jitter_floor == 0 {
            return;
        }
        self.jitter_floor = 0;
        self.jitter_floor_stepped = Some(now);
    }

    #[must_use]
    pub fn jitter_floor(&self) -> usize {
        self.jitter_floor
    }

    #[must_use]
    pub fn jitter_floor_stepped(&self) -> Option<Micros> {
        self.jitter_floor_stepped
    }

    fn jitter_floor_due(&self) -> Option<Micros> {
        if self.jitter_floor == self.jitter_floor_target {
            return None;
        }
        Some(self.jitter_floor_stepped.map_or(Micros::ZERO, |stepped| {
            deadline_after(stepped, JITTER_FLOOR_STEP_INTERVAL)
        }))
    }

    fn step_jitter_floor(&mut self, now: Micros) {
        self.raise_jitter_floor_to_held();
        if self.jitter_floor_due().is_none_or(|due| now < due) {
            return;
        }
        if self.jitter_floor < self.jitter_floor_target {
            self.jitter_floor += 1;
        } else {
            self.jitter_floor -= 1;
        }
        self.jitter_floor_stepped = Some(now);
    }

    fn raise_jitter_floor_to_held(&mut self) {
        if self.jitter_floor >= self.jitter_floor_target {
            return;
        }
        let held = self.playout_held_floor();
        if held > self.jitter_floor {
            self.jitter_floor = held.min(self.jitter_floor_target);
        }
    }

    fn playout_held_floor(&self) -> usize {
        let mut held: Option<usize> = None;
        for (ssrc, route) in &self.routes {
            let SsrcKind::Audio(source) = route.kind else {
                continue;
            };
            if !self.audio.contains_key(ssrc) {
                continue;
            }
            let Some(target) = self.fresh_playout_target(route.peer, source) else {
                return 0;
            };
            let floor = target.saturating_sub(self.lip_sync_audio_delay(route.peer, source));
            let packets = usize::try_from(floor.as_micros() / AUDIO_PACKET_DURATION.as_micros())
                .unwrap_or(usize::MAX);
            held = Some(held.map_or(packets, |held| held.min(packets)));
        }
        match held {
            Some(packets) => packets.min(AUDIO_JITTER_FLOOR_PACKETS_MAX),
            None => 0,
        }
    }

    fn fresh_playout_target(&self, peer: PeerConnection, source: AudioSource) -> Option<Duration> {
        self.playout_targets
            .iter()
            .find(|reported| reported.peer == peer && reported.source == source)
            .filter(|reported| reported.round + 1 >= self.playout_round)
            .map(|reported| reported.target)
    }

    fn lip_sync_audio_delay(&self, peer: PeerConnection, source: AudioSource) -> Duration {
        let track = match source {
            AudioSource::Microphone => VideoTrack::Camera,
            AudioSource::ScreenAudio => VideoTrack::Screen,
        };
        let emitted = self
            .sync_pairs
            .iter()
            .find(|pair| pair.peer == peer && pair.track == track)
            .and_then(|pair| pair.emitted);
        match emitted {
            Some(delays) => Duration::from_millis(u64::from(emitted_ms(delays.audio_ms))),
            None => Duration::ZERO,
        }
    }

    fn audio_routed(&self, peer: PeerConnection, source: AudioSource) -> bool {
        self.peers.get(&peer).is_some_and(|ssrcs| {
            ssrcs
                .iter()
                .any(|ssrc| self.route_kind(*ssrc) == Some(SsrcKind::Audio(source)))
        })
    }

    fn forget_unrouted_playout_targets(&mut self) {
        let mut index = 0;
        while index < self.playout_targets.len() {
            let reported = self.playout_targets[index];
            if self.audio_routed(reported.peer, reported.source) {
                index += 1;
            } else {
                self.playout_targets.swap_remove(index);
            }
        }
    }

    pub fn report_audio_playout_target(
        &mut self,
        peer: PeerConnection,
        source: AudioSource,
        target: Duration,
    ) {
        if !self.audio_routed(peer, source) {
            return;
        }
        let round = self.playout_round;
        match self
            .playout_targets
            .iter_mut()
            .find(|reported| reported.peer == peer && reported.source == source)
        {
            Some(reported) => {
                reported.target = target;
                reported.round = round;
            }
            None => {
                self.playout_targets.push(PlayoutTarget {
                    peer,
                    source,
                    target,
                    round,
                });
            }
        }
        self.raise_jitter_floor_to_held();
    }

    pub fn next_playout_round(&mut self) {
        self.playout_round += 1;
    }

    pub(crate) fn ssrc_owner(&self, ssrc: u32, rtx: bool) -> Option<(PeerConnection, SsrcKind)> {
        let media = if rtx { *self.rtx.get(&ssrc)? } else { ssrc };
        self.routes
            .get(&media)
            .map(|route| (route.peer, route.kind))
    }

    pub(crate) fn media_class(&self, ssrc: u32, rtx: bool) -> MediaClass {
        let media = if rtx {
            match self.rtx.get(&ssrc) {
                Some(&primary) => primary,
                None => return MediaClass::Other,
            }
        } else {
            ssrc
        };
        match self.route_kind(media) {
            Some(SsrcKind::Audio(_)) => MediaClass::Audio,
            Some(SsrcKind::Video { .. }) => MediaClass::Video { media_ssrc: media },
            Some(SsrcKind::Rtx { .. }) | None => MediaClass::Other,
        }
    }

    pub fn active_video_tracks(&self, now: Micros, window: Duration, out: &mut Vec<(u32, Micros)>) {
        out.clear();
        out.extend(
            self.video
                .iter()
                .map(|(&ssrc, stream)| (ssrc, stream.last_heard()))
                .filter(|&(_, heard)| now < deadline_after(heard, window)),
        );
    }

    pub(crate) fn active_audio_arrivals(
        &self,
        now: Micros,
        window: Duration,
        out: &mut Vec<(u32, u16, Micros)>,
    ) {
        out.clear();
        out.extend(self.audio.iter().filter_map(|(&ssrc, stream)| {
            let at = stream.last_arrival();
            let newest = stream.newest()?;
            (now < deadline_after(at, window)).then_some((ssrc, newest, at))
        }));
    }

    pub fn keyframe_stream_opened(&mut self, header: KeyframeStreamHeader, now: Micros) {
        if !matches!(self.route_kind(header.ssrc), Some(SsrcKind::Video { .. }))
            || !self.ensure_video(header.ssrc, now)
        {
            return;
        }
        let stream = self
            .video
            .get_mut(&header.ssrc)
            .expect("ensured video stream");
        stream.keyframe_stream_opened(header.group_id);
        self.account_video(header.ssrc);
        self.index_video(header.ssrc);
    }

    pub(crate) fn abandon_keyframe_stream(&mut self, header: KeyframeStreamHeader) {
        if let Some(stream) = self.video.get_mut(&header.ssrc) {
            stream.keyframe_stream_ended(header.group_id, false);
            self.account_video(header.ssrc);
            self.index_video(header.ssrc);
        }
    }

    pub fn keyframe_stream_failed(
        &mut self,
        header: KeyframeStreamHeader,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let Some(stream) = self.video.get_mut(&header.ssrc) else {
            return;
        };
        stream.keyframe_stream_ended(header.group_id, false);
        self.settle_keyframe_read(header.ssrc, now, out);
    }

    pub(crate) fn keyframe_stream_retired(
        &mut self,
        header: KeyframeStreamHeader,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let Some(stream) = self.video.get_mut(&header.ssrc) else {
            return;
        };
        stream.keyframe_stream_retired(header.group_id);
        self.settle_keyframe_read(header.ssrc, now, out);
    }

    fn settle_keyframe_read(&mut self, ssrc: u32, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        self.drain_video(ssrc, now, out);
        self.account_video(ssrc);
        self.request_keyframe(ssrc, now, out);
    }

    pub fn on_keyframe_stream(
        &mut self,
        header: KeyframeStreamHeader,
        packets: &[Bytes],
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let _ = self.receive_keyframe(header, packets, now, out);
    }

    pub(crate) fn receive_keyframe(
        &mut self,
        header: KeyframeStreamHeader,
        packets: &[Bytes],
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) -> Option<u16> {
        let Some(Route {
            peer,
            kind: SsrcKind::Video { track, layer },
        }) = self.routes.get(&header.ssrc).copied()
        else {
            self.stats.packets_dropped_unrouted += 1;
            self.keyframe_stream_failed(header, now, out);
            return None;
        };
        let Some((codec, parsed)) = parse_keyframe_packets(header, packets) else {
            self.stats.packets_dropped_malformed += 1;
            self.keyframe_stream_failed(header, now, out);
            return None;
        };
        if !self.ensure_video(header.ssrc, now) {
            self.stats.packets_dropped_unrouted += 1;
            return None;
        }
        for frame in &parsed {
            self.observe_video(
                header.ssrc,
                frame.sequence,
                frame.timestamp,
                Arrival::Streamed,
                now,
            );
        }
        let source = VideoSource { peer, track, layer };
        let Self { video, nack, .. } = self;
        let stream = video.get_mut(&header.ssrc).expect("ensured video stream");
        let parsed: Vec<VideoPacket> = parsed
            .into_iter()
            .map(|frame| VideoPacket {
                sequence: frame.sequence,
                timestamp: frame.timestamp,
                marker: frame.marker,
                keyframe: true,
                retransmitted: false,
                dependency: stream.describe(codec, &frame),
                payload: frame.payload,
            })
            .collect();
        stream.keyframe_stream_ended(header.group_id, true);
        let mut dropped = 0;
        let mut released = None;
        let landed = stream.insert_keyframe(codec, &parsed, now, &mut dropped, &mut |frame| {
            released = Some(frame.timestamp);
            out(source.output(header.ssrc, codec, frame));
        });
        let last_sequence = parsed.last().filter(|_| landed).map(|p| p.sequence);
        if let Some(sequence) = last_sequence {
            nack.keyframe_landed(header.ssrc, sequence);
        }
        if let Some(timestamp) = released {
            self.record_release(header.ssrc, timestamp, now);
        }
        self.video_frames_dropped(header.ssrc, dropped);
        self.account_video(header.ssrc);
        self.request_keyframe(header.ssrc, now, out);
        last_sequence
    }

    #[must_use]
    pub fn next_deadline(&self, now: Micros) -> Option<Micros> {
        let pending = self.transport_cc.has_feedback()
            || self
                .moving_transport_cc
                .as_ref()
                .is_some_and(TransportCcReceiver::has_feedback)
            || self.link_feedback_pending();
        let feedback = pending.then(|| self.feedback_deadline(now));
        let recovery = if self.nack.has_keyframe_requests() {
            Some(now)
        } else {
            self.nack.next_due().map(|due| due.max(now))
        };
        let reorder = self.video_due.earliest().map(|due| due.max(now));
        debug_assert_eq!(
            reorder,
            self.video
                .values()
                .filter_map(VideoStream::due)
                .min()
                .map(|due| due.max(now))
        );
        let floor = self.jitter_floor_due().map(|due| due.max(now));
        [
            feedback,
            recovery,
            reorder,
            self.next_report,
            self.next_sync,
            floor,
        ]
        .into_iter()
        .flatten()
        .min()
    }

    pub fn on_timeout(&mut self, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        self.step_jitter_floor(now);
        self.flush_feedback(now, out);
        let mut ssrcs = std::mem::take(&mut self.due_scratch);
        self.video_due.due_by(now, &mut ssrcs);
        for &ssrc in &ssrcs {
            self.drain_video(ssrc, now, out);
        }
        ssrcs.clear();
        self.due_scratch = ssrcs;
        if self.next_report.is_some_and(|due| now >= due) {
            self.send_reports(now, out);
        }
        if self.next_sync.is_some_and(|due| now >= due) {
            self.synchronise(now, out);
        }
    }

    pub fn on_sender_report(&mut self, ssrc: u32, ntp_time: u64, now: Micros) {
        if let Some(reception) = self.reception.get_mut(&ssrc) {
            reception
                .rtp
                .observe_sender_report(ntp_to_compact(ntp_time), now);
        }
    }

    pub fn on_sender_report_input(&mut self, report: SenderReportInput, now: Micros) {
        self.on_sender_report(report.ssrc, report.ntp_time, now);
        if let Some(reception) = self.reception.get_mut(&report.ssrc) {
            reception.report = Some(ReportAnchor {
                arrival: now,
                rtp_time: report.rtp_time,
            });
        }
        let synchronised = matches!(
            self.route_kind(report.ssrc),
            Some(SsrcKind::Audio(_) | SsrcKind::Video { .. })
        );
        if !synchronised {
            return;
        }
        let Some(reception) = self.reception.get_mut(&report.ssrc) else {
            return;
        };
        reception
            .sync
            .rtp_to_ntp
            .update(report.ntp_time, report.rtp_time);
        if self.next_sync.is_none() {
            self.next_sync = now.checked_add(SYNC_INTERVAL);
        }
    }

    pub fn report_playout_delay(
        &mut self,
        peer: PeerConnection,
        stream: PlayoutStream,
        delay: Duration,
    ) {
        let (track, audio) = match stream {
            PlayoutStream::Audio(AudioSource::Microphone) => (VideoTrack::Camera, true),
            PlayoutStream::Audio(AudioSource::ScreenAudio) => (VideoTrack::Screen, true),
            PlayoutStream::Video(track) => (track, false),
        };
        if !self.pair_routed(peer, track) {
            return;
        }
        let pair = self.pair_mut(peer, track);
        if audio {
            pair.audio_delay_ms = Some(delay_ms(delay));
        } else {
            pair.video_delay_ms = Some(delay_ms(delay));
        }
    }

    fn pair_mut(&mut self, peer: PeerConnection, track: VideoTrack) -> &mut PairSync {
        let index = match self
            .sync_pairs
            .iter()
            .position(|pair| pair.peer == peer && pair.track == track)
        {
            Some(index) => index,
            None => {
                self.sync_pairs.push(PairSync {
                    peer,
                    track,
                    sync: StreamSynchronization::default(),
                    audio_delay_ms: None,
                    video_delay_ms: None,
                    last_video_receive_ms: None,
                    emitted: None,
                    offset_ms: None,
                });
                self.sync_pairs.len() - 1
            }
        };
        &mut self.sync_pairs[index]
    }

    fn record_release(&mut self, ssrc: u32, rtp_time: u32, now: Micros) {
        if let Some(reception) = self.reception.get_mut(&ssrc) {
            reception.sync.latest_timestamp = rtp_time;
            reception.sync.latest_receive_time_ms = micros_ms(now);
        }
    }

    fn sync_measurements(&self, ssrc: u32) -> Option<&SyncMeasurements> {
        self.reception
            .get(&ssrc)
            .map(|reception| &reception.sync)
            .filter(|sync| sync.rtp_to_ntp.ready())
    }

    fn pair_ssrcs(&self, peer: PeerConnection, track: VideoTrack) -> Option<(u32, u32)> {
        let ssrcs = self.peers.get(&peer)?;
        let source = pair_audio_source(track);
        let audio = ssrcs.iter().copied().find(|ssrc| {
            self.route_kind(*ssrc) == Some(SsrcKind::Audio(source))
                && self.sync_measurements(*ssrc).is_some()
        })?;
        let video = ssrcs
            .iter()
            .copied()
            .filter(|ssrc| {
                matches!(
                    self.route_kind(*ssrc),
                    Some(SsrcKind::Video { track: routed, .. }) if routed == track
                )
            })
            .filter_map(|ssrc| Some((ssrc, self.sync_measurements(ssrc)?)))
            .max_by_key(|(_, stream)| stream.latest_receive_time_ms)
            .map(|(ssrc, _)| ssrc)?;
        Some((audio, video))
    }

    fn synchronise(&mut self, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        self.next_sync = now.checked_add(SYNC_INTERVAL);
        for (peer, track) in std::mem::take(&mut self.sync_resets) {
            out(RecvOutput::PlayoutDelay {
                peer,
                track,
                audio_ms: 0,
                video_ms: 0,
            });
        }
        let peers: Vec<PeerConnection> = self.peers.keys().copied().collect();
        for peer in peers {
            for track in [VideoTrack::Camera, VideoTrack::Screen] {
                self.synchronise_pair(peer, track, now, out);
            }
        }
    }

    fn synchronise_pair(
        &mut self,
        peer: PeerConnection,
        track: VideoTrack,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let computed = self.compute_pair_delays(peer, track, now);
        let Some(pair) = self
            .sync_pairs
            .iter_mut()
            .find(|pair| pair.peer == peer && pair.track == track)
        else {
            return;
        };
        let Some(delays) = computed else {
            return;
        };
        pair.emitted = Some(delays);
        out(RecvOutput::PlayoutDelay {
            peer,
            track,
            audio_ms: emitted_ms(delays.audio_ms),
            video_ms: u32::try_from(delays.video_ms).unwrap_or(0),
        });
    }

    fn compute_pair_delays(
        &mut self,
        peer: PeerConnection,
        track: VideoTrack,
        now: Micros,
    ) -> Option<SyncDelays> {
        let ssrcs = self.pair_ssrcs(peer, track);
        let video_fresh = ssrcs.is_some_and(|(_, video)| {
            micros_ms(now) - self.reception[&video].sync.latest_receive_time_ms < AV_OFFSET_FRESH_MS
        });
        let pair = self
            .sync_pairs
            .iter_mut()
            .find(|pair| pair.peer == peer && pair.track == track)?;
        if !video_fresh {
            pair.offset_ms = None;
            if track == VideoTrack::Camera {
                return pair.expire_camera(micros_ms(now));
            }
        }
        let (audio_ssrc, video_ssrc) = ssrcs?;
        let (Some(current_audio_ms), Some(current_video_ms)) =
            (pair.audio_delay_ms, pair.video_delay_ms)
        else {
            return None;
        };
        let audio = &self.reception[&audio_ssrc].sync;
        let video = &self.reception[&video_ssrc].sync;
        if pair.last_video_receive_ms == Some(video.latest_receive_time_ms) {
            return None;
        }
        pair.last_video_receive_ms = Some(video.latest_receive_time_ms);
        let relative_ms = compute_relative_delay(audio, video)?;
        pair.offset_ms = Some(current_video_ms - current_audio_ms + relative_ms);
        pair.sync
            .compute_delays(relative_ms, current_audio_ms, current_video_ms)
    }

    fn forget_unpaired(&mut self, peer: PeerConnection) {
        for track in [VideoTrack::Camera, VideoTrack::Screen] {
            let key = (peer, track);
            let Some(index) = self
                .sync_pairs
                .iter()
                .position(|pair| pair.peer == peer && pair.track == track)
            else {
                continue;
            };
            if self.pair_routed(peer, track) {
                continue;
            }
            let pair = &self.sync_pairs[index];
            let synchronised = pair.has_delay();
            self.sync_pairs.swap_remove(index);
            if synchronised && !self.sync_resets.contains(&key) {
                self.sync_resets.push(key);
                self.next_sync = Some(Micros::ZERO);
            }
        }
    }

    fn pair_routed(&self, peer: PeerConnection, track: VideoTrack) -> bool {
        let Some(ssrcs) = self.peers.get(&peer) else {
            return false;
        };
        let source = pair_audio_source(track);
        let audio = ssrcs
            .iter()
            .any(|ssrc| self.route_kind(*ssrc) == Some(SsrcKind::Audio(source)));
        audio && self.video_routed(peer, track)
    }

    fn video_routed(&self, peer: PeerConnection, track: VideoTrack) -> bool {
        self.peers.get(&peer).is_some_and(|ssrcs| {
            ssrcs.iter().any(|ssrc| {
                matches!(
                    self.route_kind(*ssrc),
                    Some(SsrcKind::Video { track: routed, .. }) if routed == track
                )
            })
        })
    }

    pub fn on_malformed_rtcp(&mut self) {
        self.stats.packets_dropped_malformed += 1;
    }

    fn on_rtx_frame(&mut self, frame: &RtpFrame, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        let Some(&primary) = self.rtx.get(&frame.ssrc) else {
            self.stats.packets_dropped_unrouted += 1;
            return;
        };
        let Some(payload_type) = media_payload_type_for_rtx(frame.payload_type) else {
            self.stats.packets_dropped_unrouted += 1;
            return;
        };
        match restore_rtx_frame(frame, primary, payload_type) {
            Ok(restored) if self.already_received(primary, restored.sequence) => {
                self.duplicate_rtx_packets_dropped += 1;
            }
            Ok(restored) => self.on_media(restored, Arrival::Retransmitted, now, out),
            Err(_) => self.stats.packets_dropped_malformed += 1,
        }
    }

    fn already_received(&self, ssrc: u32, sequence: u16) -> bool {
        self.reception
            .get(&ssrc)
            .is_some_and(|reception| reception.received.contains(sequence))
    }

    fn on_probe(
        &mut self,
        path: PathRole,
        frame: &RtpFrame,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        self.observe_transport_cc(path, frame, now, out);
        self.padding_packets_dropped += 1;
    }

    fn on_media(
        &mut self,
        frame: RtpFrame,
        arrival: Arrival,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let Some(route) = self.routes.get(&frame.ssrc).copied() else {
            self.stats.packets_dropped_unrouted += 1;
            return;
        };
        match route.kind {
            SsrcKind::Audio(source) if AudioStream::accepts(frame.payload_type) => {
                self.on_audio(route.peer, source, frame, now, out);
            }
            SsrcKind::Video { track, layer } => match codec_for_payload_type(frame.payload_type) {
                Some(codec) => {
                    let source = VideoSource {
                        peer: route.peer,
                        track,
                        layer,
                    };
                    self.on_video(source, codec, frame, arrival, now, out);
                }
                None => self.stats.packets_dropped_unrouted += 1,
            },
            SsrcKind::Audio(_) | SsrcKind::Rtx { .. } => self.stats.packets_dropped_unrouted += 1,
        }
    }

    fn on_audio(
        &mut self,
        peer: PeerConnection,
        source: AudioSource,
        frame: RtpFrame,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let ssrc = frame.ssrc;
        let half_round_trip = self.rtt.map(|rtt| rtt / 2);
        if !self.audio.contains_key(&ssrc) {
            if self.audio.len() >= AUDIO_STREAMS_MAX {
                self.evict_least_recently_heard_audio();
            }
            self.audio.insert(ssrc, AudioStream::new(now));
        }
        assert!(self.audio.len() <= AUDIO_STREAMS_MAX);
        if frame.marker
            && let Some(reception) = self.reception.get_mut(&ssrc)
        {
            reception.rtp.observe_spurt_start(
                frame.sequence,
                frame.timestamp,
                crate::send::AUDIO_FRAME_TIMESTAMP_STEP,
                now,
            );
            reception.received.mark(frame.sequence);
        } else {
            self.observe_reception(
                ssrc,
                RTP_AUDIO_CLOCK_RATE_HZ,
                frame.sequence,
                frame.timestamp,
                now,
            );
        }
        let Self {
            audio,
            stats,
            reception,
            ..
        } = self;
        if let Some(reception) = reception.get_mut(&ssrc) {
            reception.observe_transit(frame.timestamp, now, half_round_trip);
        }
        let stream = audio.get_mut(&ssrc).expect("audio stream inserted above");
        let voice_activity = frame
            .header_extension
            .and_then(|extensions| extensions.extension_by_id(RTP_AUDIO_LEVEL_EXTENSION_ID))
            .filter(|level| level.value_len() == 1)
            .map(|level| level.value()[0] & crate::send::AUDIO_LEVEL_VOICE_BIT != 0);
        let packet = JitterPacket {
            payload_type: frame.payload_type,
            sequence: frame.sequence,
            timestamp: frame.timestamp,
            marker: frame.marker,
            payload: frame.payload,
        };
        let mut newest = None;
        stream.push(
            packet,
            voice_activity,
            now,
            &mut stats.packets_dropped_malformed,
            &mut |arrival: AudioArrival| {
                newest = Some(arrival.timestamp);
                out(RecvOutput::Audio {
                    peer,
                    source,
                    ssrc,
                    sequence: arrival.sequence,
                    timestamp: arrival.timestamp,
                    marker: arrival.marker,
                    voice_activity: arrival.voice_activity,
                    payload: arrival.payload,
                });
            },
        );
        let lost = stream.take_lost();
        stats.audio_frames_concealed += lost;
        if let Some(reception) = reception.get_mut(&ssrc) {
            reception.frames_concealed += lost;
        }
        if let Some(timestamp) = newest {
            self.record_release(ssrc, timestamp, now);
        }
    }

    fn evict_least_recently_heard_audio(&mut self) {
        let stalest = self
            .audio
            .iter()
            .min_by_key(|(_, stream)| stream.last_arrival())
            .map(|(&ssrc, _)| ssrc);
        if let Some(ssrc) = stalest {
            self.audio.remove(&ssrc);
        }
    }

    fn evict_least_recently_heard_video(&mut self) -> bool {
        let stalest = self
            .video
            .iter()
            .min_by_key(|(_, stream)| stream.last_heard())
            .map(|(&ssrc, _)| ssrc);
        let Some(ssrc) = stalest else {
            return false;
        };
        self.video.remove(&ssrc);
        self.video_due.set(ssrc, None);
        self.nack.forget(ssrc);
        true
    }

    fn on_video(
        &mut self,
        source: VideoSource,
        codec: VideoRtpCodec,
        frame: RtpFrame,
        arrival: Arrival,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let ssrc = frame.ssrc;
        if !self.ensure_video(ssrc, now) {
            self.stats.packets_dropped_unrouted += 1;
            return;
        }
        let decoder = if self.video_fec {
            Some(self.fec.entry(ssrc).or_default())
        } else {
            self.fec.get_mut(&ssrc)
        };
        if let Some(decoder) = decoder {
            let recovered = &mut self.fec_recovered;
            decoder.on_media(
                &FecMediaPacket {
                    sequence: frame.sequence,
                    payload_type: frame.payload_type,
                    marker: frame.marker,
                    timestamp: frame.timestamp,
                    extensions: frame.header_extension,
                    payload: &frame.payload,
                },
                &mut |packet| {
                    recovered.push_back(RtpFrame {
                        payload_type: packet.payload_type,
                        sequence: packet.sequence,
                        timestamp: packet.timestamp,
                        ssrc,
                        marker: packet.marker,
                        header_extension: packet.extensions,
                        payload: Bytes::copy_from_slice(packet.payload),
                    });
                },
            );
        }
        self.observe_video(ssrc, frame.sequence, frame.timestamp, arrival, now);
        let Self { video, nack, .. } = self;
        let stream = video.get_mut(&ssrc).expect("ensured video stream");
        let packet = VideoPacket {
            sequence: frame.sequence,
            timestamp: frame.timestamp,
            marker: frame.marker,
            keyframe: packet_marks_keyframe(codec, &frame),
            retransmitted: arrival == Arrival::Retransmitted,
            dependency: stream.describe(codec, &frame),
            payload: frame.payload,
        };
        let mut keyframe_end = None;
        let mut dropped = 0;
        let mut released = None;
        stream.insert(codec, packet, now, &mut dropped, &mut |assembled| {
            if assembled.keyframe {
                keyframe_end = Some(assembled.last_sequence);
            }
            released = Some(assembled.timestamp);
            out(source.output(ssrc, codec, assembled));
        });
        if let Some(last_sequence) = keyframe_end {
            nack.keyframe_landed(ssrc, last_sequence);
        }
        if let Some(timestamp) = released {
            self.record_release(ssrc, timestamp, now);
        }
        self.video_frames_dropped(ssrc, dropped);
        self.account_video(ssrc);
        self.request_keyframe(ssrc, now, out);
    }

    fn account_video(&mut self, ssrc: u32) {
        let Some(stream) = self.video.get_mut(&ssrc) else {
            return;
        };
        self.stats.video_frames_skipped += stream.take_skipped();
        stream.set_unrepaired(self.nack.unrepaired(ssrc));
        self.nack.hold(ssrc, stream.incoming_keyframe());
        if let Some(through) = stream.accounted_through() {
            self.nack.released_through(ssrc, through);
        }
        self.index_video(ssrc);
    }

    pub fn set_round_trip_time(&mut self, rtt: Option<Duration>) {
        self.nack.set_round_trip_time(rtt);
        if self.rtt == rtt {
            return;
        }
        self.rtt = rtt;
        for (&ssrc, stream) in &mut self.video {
            stream.set_round_trip_time(rtt);
            self.video_due.set(ssrc, stream.due());
        }
    }

    fn ensure_video(&mut self, ssrc: u32, now: Micros) -> bool {
        if self.video.contains_key(&ssrc) {
            return true;
        }
        if self.video.len() >= VIDEO_STREAMS_MAX && !self.evict_least_recently_heard_video() {
            return false;
        }
        let arena = self.arena.get_or_insert_with(|| {
            DepacketizerPayloadArena::new(DepacketizerPayloadArenaConfig::native(VIDEO_STREAMS_MAX))
        });
        let Ok(lane) = arena.register_lane(ssrc) else {
            return false;
        };
        let mut stream = VideoStream::new(lane, now);
        stream.set_round_trip_time(self.rtt);
        self.video.insert(ssrc, stream);
        self.nack.register(ssrc);
        if self.next_report.is_none() {
            self.next_report = now.checked_add(RTCP_REPORT_INTERVAL);
        }
        assert!(self.video.len() <= VIDEO_STREAMS_MAX);
        true
    }

    fn observe_video(
        &mut self,
        ssrc: u32,
        sequence: u16,
        timestamp: u32,
        arrival: Arrival,
        now: Micros,
    ) {
        match self.reception.get_mut(&ssrc) {
            Some(reception) if !arrival.counted() => reception.received.mark(sequence),
            _ => self.observe_reception(ssrc, RTP_VIDEO_CLOCK_RATE_HZ, sequence, timestamp, now),
        }
        self.nack
            .observe(ssrc, sequence, timestamp, arrival != Arrival::Original, now);
    }

    fn observe_reception(
        &mut self,
        ssrc: u32,
        clock_rate_hz: u32,
        sequence: u16,
        timestamp: u32,
        now: Micros,
    ) {
        if let Some(reception) = self.reception.get_mut(&ssrc) {
            reception.rtp.observe(sequence, timestamp, now);
            reception.received.mark(sequence);
            return;
        }
        self.reception.insert(
            ssrc,
            StreamReception {
                rtp: RtpReceptionStats::new(RtpReceptionStart {
                    ssrc,
                    clock_rate_hz,
                    sequence,
                    timestamp: Some(timestamp),
                    arrival: now,
                }),
                received: ReceivedWindow::new(sequence),
                report: None,
                transit_micros: None,
                sync: SyncMeasurements::default(),
                frames_received: 0,
                frames_concealed: 0,
                frames_dropped: 0,
                decrypt_failures: 0,
            },
        );
        if self.next_report.is_none() {
            self.next_report = now.checked_add(RTCP_REPORT_INTERVAL);
        }
    }

    fn request_keyframe(&mut self, ssrc: u32, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        let Some(stream) = self.video.get_mut(&ssrc) else {
            return;
        };
        if stream.take_keyframe_request(now) {
            self.stats.keyframe_requests_sent += 1;
            out(RecvOutput::KeyframeRequest { ssrc });
        }
        self.index_video(ssrc);
    }

    fn index_video(&mut self, ssrc: u32) {
        let due = self.video.get(&ssrc).and_then(VideoStream::due);
        self.video_due.set(ssrc, due);
    }

    fn drain_video(&mut self, ssrc: u32, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        let Some(Route {
            peer,
            kind: SsrcKind::Video { track, layer },
        }) = self.routes.get(&ssrc).copied()
        else {
            return;
        };
        let Some(stream) = self.video.get_mut(&ssrc) else {
            return;
        };
        let Some(codec) = stream.codec() else {
            self.request_keyframe(ssrc, now, out);
            return;
        };
        let source = VideoSource { peer, track, layer };
        let mut dropped = 0;
        let mut released = None;
        stream.drain(now, &mut dropped, &mut |frame| {
            released = Some(frame.timestamp);
            out(source.output(ssrc, codec, frame));
        });
        if let Some(timestamp) = released {
            self.record_release(ssrc, timestamp, now);
        }
        self.video_frames_dropped(ssrc, dropped);
        self.account_video(ssrc);
        self.request_keyframe(ssrc, now, out);
    }

    fn feedback_floor(&self, now: Micros) -> Option<Duration> {
        self.feedback_base_rtt.and_then(|(at, rtt)| {
            let expires = at
                .checked_add(Duration::from_secs(90))
                .unwrap_or(Micros(u64::MAX));
            (at <= now && now < expires).then_some(rtt)
        })
    }

    fn feedback_deadline(&self, now: Micros) -> Micros {
        let Some(sent) = self.last_feedback else {
            return Micros::ZERO;
        };
        let interval = match (self.rtt, self.feedback_floor(now)) {
            (Some(rtt), Some(floor))
                if self.moving_transport_cc.is_none()
                    && rtt.saturating_sub(floor) >= Duration::from_millis(100) =>
            {
                (rtt / 4).clamp(RTCP_FEEDBACK_INTERVAL, RTCP_FEEDBACK_INTERVAL * 3)
            }
            _ => RTCP_FEEDBACK_INTERVAL,
        };
        sent.checked_add(interval).unwrap_or(Micros(u64::MAX))
    }

    fn flush_feedback(&mut self, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        self.flush_recovery(now, out);
        if now < self.feedback_deadline(now) {
            return;
        }
        let pending = self.transport_cc.has_feedback()
            || self
                .moving_transport_cc
                .as_ref()
                .is_some_and(TransportCcReceiver::has_feedback)
            || self.link_feedback_pending();
        if !pending {
            return;
        }
        self.last_feedback = Some(now);
        if let Some(rtt) = self.rtt.filter(|rtt| !rtt.is_zero())
            && self
                .feedback_floor(now)
                .is_none_or(|minimum| rtt <= minimum)
        {
            self.feedback_base_rtt = Some((now, rtt));
        }
        self.send_transport_cc_feedback(PathRole::Primary, now, out);
        self.send_transport_cc_feedback(PathRole::Moving, now, out);
        for slot in 0..LINK_SLOTS {
            let slot = u8::try_from(slot).expect("link slots fit u8");
            self.send_transport_cc_feedback(PathRole::Link(slot), now, out);
        }
    }

    fn flush_recovery(&mut self, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        for _ in 0..RTCP_NACK_BATCHES_PER_INTERVAL_MAX {
            let Some(batch) = self.nack.take_due(now) else {
                break;
            };
            if let Ok(packet) = build_nack(self.reporter_ssrc, batch.media_ssrc, &batch.sequences) {
                self.stats.nacks_sent += 1;
                out(RecvOutput::Rtcp(packet));
            }
        }
        for _ in 0..KEYFRAME_REQUESTS_PER_INTERVAL_MAX {
            let Some(ssrc) = self.nack.take_keyframe_request() else {
                break;
            };
            if let Some(stream) = self.video.get_mut(&ssrc) {
                stream.declare_loss();
            }
            self.request_keyframe(ssrc, now, out);
        }
        for _ in 0..NACK_TRACKERS_MAX {
            let Some((ssrc, through)) = self.nack.take_given_up() else {
                break;
            };
            if let Some(stream) = self.video.get_mut(&ssrc) {
                stream.gap_given_up(through);
            }
            self.request_keyframe(ssrc, now, out);
        }
    }

    fn observe_transport_cc(
        &mut self,
        path: PathRole,
        frame: &RtpFrame,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let Some(sequence) = frame
            .header_extension
            .and_then(|extensions| extensions.extension_by_id(RTP_TRANSPORT_CC_EXTENSION_ID))
            .and_then(|extension| transport_cc_sequence(extension).ok())
        else {
            return;
        };
        let recorder = match path {
            PathRole::Primary => &mut self.transport_cc,
            PathRole::Moving => match self.moving_transport_cc.as_mut() {
                Some(recorder) => recorder,
                None => return,
            },
            PathRole::Link(slot) => match self
                .link_transport_cc
                .get_mut(usize::from(slot))
                .and_then(Option::as_mut)
            {
                Some(recorder) => &mut **recorder,
                None => return,
            },
        };
        recorder.observe_at_us(sequence, now.0);
        if recorder.wants_flush() {
            self.send_transport_cc_feedback(path, now, out);
        }
    }

    fn send_transport_cc_feedback(
        &mut self,
        path: PathRole,
        now: Micros,
        out: &mut impl FnMut(RecvOutput),
    ) {
        let recorder = match path {
            PathRole::Primary => &mut self.transport_cc,
            PathRole::Moving => match self.moving_transport_cc.as_mut() {
                Some(recorder) => recorder,
                None => return,
            },
            PathRole::Link(slot) => match self
                .link_transport_cc
                .get_mut(usize::from(slot))
                .and_then(Option::as_mut)
            {
                Some(recorder) => &mut **recorder,
                None => return,
            },
        };
        while let Some(feedback) = recorder.build_feedback_at_us(self.reporter_ssrc, now.0) {
            self.stats.transport_cc_feedback_sent += 1;
            let packet = feedback.into_bytes();
            out(match path {
                PathRole::Primary => RecvOutput::Rtcp(packet),
                PathRole::Moving => RecvOutput::MovingRtcp(packet),
                PathRole::Link(slot) => RecvOutput::LinkRtcp(slot, packet),
            });
        }
    }

    fn send_reports(&mut self, now: Micros, out: &mut impl FnMut(RecvOutput)) {
        self.next_report = now.checked_add(RTCP_REPORT_INTERVAL);
        let entries: Vec<_> = self
            .reception
            .values_mut()
            .map(|reception| reception.rtp.build_report_entry(now))
            .collect();
        for chunk in entries.chunks(RTCP_REPORTS_MAX) {
            if let Ok(packet) = build_receiver_report(self.reporter_ssrc, chunk) {
                out(RecvOutput::Rtcp(packet));
            }
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct VideoSource {
    peer: PeerConnection,
    track: VideoTrack,
    layer: u8,
}

impl VideoSource {
    fn output(self, ssrc: u32, codec: VideoRtpCodec, frame: AssembledFrame) -> RecvOutput {
        RecvOutput::Video {
            peer: self.peer,
            track: self.track,
            layer: self.layer,
            ssrc,
            codec,
            keyframe: frame.keyframe,
            rtp_timestamp: frame.timestamp,
            first_sequence: frame.first_sequence,
            last_sequence: frame.last_sequence,
            data: frame.data,
        }
    }
}

enum ParsedRtp {
    Media(RtpFrame),
    Padding(RtpFrame),
}

fn parse_rtp(packet: &[u8]) -> Option<ParsedRtp> {
    let (view, header_len) = parse_header_view(packet).ok()?;
    let body = &packet[header_len..];
    let len = rtp_media_payload_len(body, view.padding).ok()?;
    if len == 0 && !view.padding {
        return None;
    }
    let frame = RtpFrame {
        payload_type: view.payload_type,
        sequence: view.sequence,
        timestamp: view.timestamp,
        ssrc: view.ssrc,
        marker: view.marker,
        header_extension: view.header_extension,
        payload: if len == 0 {
            Bytes::new()
        } else {
            Bytes::copy_from_slice(&body[..len])
        },
    };
    if len == 0 {
        return Some(ParsedRtp::Padding(frame));
    }
    Some(ParsedRtp::Media(frame))
}

fn parse_keyframe_packets(
    header: KeyframeStreamHeader,
    packets: &[Bytes],
) -> Option<(VideoRtpCodec, Vec<RtpFrame>)> {
    let mut codec = None;
    let mut parsed = Vec::with_capacity(packets.len());
    for bytes in packets {
        let ParsedRtp::Media(frame) = parse_rtp(bytes)? else {
            return None;
        };
        if frame.ssrc != header.ssrc || frame.timestamp != header.group_id {
            return None;
        }
        let packet_codec = codec_for_payload_type(frame.payload_type)?;
        if codec.is_some_and(|codec| codec != packet_codec) {
            return None;
        }
        codec = Some(packet_codec);
        parsed.push(frame);
    }
    Some((codec?, parsed))
}
