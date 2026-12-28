// SPDX-License-Identifier: AGPL-3.0-or-later

mod call_group;
#[cfg(feature = "direct")]
pub mod direct;
mod link;
mod moving;
mod protection;
mod types;

use std::collections::btree_map::Entry;
use std::collections::{BTreeMap, BTreeSet};
use std::time::Duration;

use bytes::Bytes;
use fluxer_voice_protocol::media_contract::{DATAGRAM_RTCP, MEDIA_DATAGRAM_KIND_LEN};
use fluxer_voice_protocol::qos::{MediaSinkState, MediaSinkStateKind, receive_budget_negotiated};
use fluxer_voice_protocol::quic::framing::{
    ControlMessage, KeyframeStreamHeader, classify_media_datagram, encode_client_setup_framed,
    encode_control_framed,
};
use fluxer_voice_protocol::quic::protocol::{
    MEDIA_CLIENT_LEAVE_CLOSE_CODE, MEDIA_CLIENT_MEDIA_UNREACHABLE_CLOSE_CODE,
    MEDIA_CLIENT_PROTOCOL_VIOLATION_CLOSE_CODE, MEDIA_CLIENT_TRANSPORT_FAILURE_CLOSE_CODE,
    MediaDatagramKind,
};
use fluxer_voice_protocol::signalling::{
    VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM, VOICE_MEDIA_CAP_VIDEO_FEC,
    VOICE_MEDIA_CAPABILITIES_REQUIRED, VoiceQosNegotiation,
};
pub use link::{DirectModeError, LINK_WANT_LAYERS_MAX, LinkFailure, LinkOpen, LinkWantLayer};
pub use protection::{
    DescribedVersion, MediaProtection, PublishGate, TransportFactory, described_version,
};
pub use types::{
    AUDIO_CEILING_MAX_BPS, AUDIO_CEILING_MIN_BPS, AckLayer, AudioLimits, AudioSource,
    CONNECTION_SSRCS_MAX, ConnectionId, DaveStats, DegradationPreference, EncodeLimits,
    EncoderSettings, LayerGrant, LayerLimit, LimitsAck, LimitsError, MediaError, MediaLimits,
    MediaTrack, PeerConnection, PlayoutStream, PublishError, ROSTER_CONNECTIONS_MAX, ReceiveReport,
    RemoteVideoGrant, RemoteVideoSink, RemoteVideoSinkState, ResizeKeyframe, RosterError,
    SINK_WANT_QUALITY_MAX, SINK_WANTS_SSRCS_MAX, SessionDescription, SessionDescriptionError,
    SessionEvent, SessionStats, SinkStateError, SinkWant, SinkWantsError, SourceLimit,
    SsrcAssignment, SsrcKind, UplinkStats, VIDEO_LAYERS_MAX, VideoFrame, VideoTrack, VoiceFrame,
    is_valid_grant_set, is_valid_limit_set, is_valid_ssrc_set,
};
use zeroize::Zeroizing;

use crate::ClientConfig;
use crate::clock::{Micros, deadline_after};
use crate::dave::{
    DaveBackendFactory, DaveCodec, DaveEffects, DaveGroup, DaveInbound, DaveRemoteCipher,
    EffectsError, GroupEvent, GroupFailure, MediaKind, RemoteGroup,
};
use crate::limits::{LocalLimits, sink_top_pixels};
use crate::migrate::pacer::StatusPacer;
use crate::migrate::{
    LINK_SLOTS, MoveError, MoveFailure, MoveOffer, MoveSwitch, PathRole, PathSlot, ReadyMove,
};
use crate::recv::budget::{
    BudgetWindow, CpuPressure, DecodeSample, DecodeTiming, MediaReceiveBudget,
    RECEIVE_BUDGET_WINDOW, ReceiveBudgetEstimator,
};
use crate::recv::{
    AUDIO_PACKET_DURATION, DecodedVerdict, DecodedVideo, Receiver, RecvOutput, RtcpPurpose,
    rtcp_purpose,
};
use crate::send::voice::{Current, OPUS_SILENCE_FRAME};
use crate::send::{
    AUDIO_LEVEL_SILENCE_DBOV, AudioPacket, CAMERA_BACKUP_LAYER, LaneQueues, NO_SEAL,
    OPUS_DTX_FRAME_BYTES_MAX, SendPath,
};
use crate::transport::control::ControlReader;
use crate::transport::keyframe::{InboundKeyframeStreams, KeyframeChunkOutcome};
use crate::transport::queue::{BoundedRing, SendFailure, TransmitQueue};
use crate::transport::{EcnCounts, PathInfo, SendError, Transmit, TransportEnd};
use call_group::CallGroup;

pub const TRANSPORT_READY_TIMEOUT: Duration = Duration::from_secs(5);

pub const STATS_INTERVAL: Duration = Duration::from_secs(1);

pub const CONTROL_KEYFRAME_REQUESTS_PER_WINDOW_MAX: u32 = 256;

pub const CONTROL_KEYFRAME_REQUEST_WINDOW: Duration = Duration::from_secs(1);

pub const EVENT_QUEUE_MAX: usize = 1_024;

const FRAME_BUFFERS_SPARE_MAX: usize = 8;

const FRAME_BUFFER_SPARE_BYTES_MAX: usize = 64 * 1024;

pub const RECEIVE_REPORT_INTERVAL_MIN: Duration = Duration::from_secs(1);

pub const RECEIVE_REPORT_INTERVAL_MAX: Duration = Duration::from_secs(30);

pub const DECODED_VIDEOS_MAX: usize = 2 * ROSTER_CONNECTIONS_MAX;

pub const CLIENT_CLOSE_CODE: u32 = MEDIA_CLIENT_LEAVE_CLOSE_CODE;

const CLOSE_REASON_LEAVE: &[u8] = b"";
const CLOSE_REASON_NOT_READY: &[u8] = b"media transport not ready";
const CLOSE_REASON_PROTOCOL: &[u8] = b"media protocol violation";
const CLOSE_REASON_DATAGRAMS: &[u8] = b"datagrams unavailable";
const CLOSE_REASON_PROTECTION: &[u8] = b"media protection mismatch";
const CLOSE_REASON_CIRCUIT_BREAKER: &[u8] = b"media circuit breaker";

#[must_use]
pub const fn client_close_code(end: TransportEnd) -> u32 {
    match end {
        TransportEnd::Closed => CLIENT_CLOSE_CODE,
        TransportEnd::ProtocolViolation => MEDIA_CLIENT_PROTOCOL_VIOLATION_CLOSE_CODE,
        TransportEnd::MediaUnreachable => MEDIA_CLIENT_MEDIA_UNREACHABLE_CLOSE_CODE,
        TransportEnd::TimedOut | TransportEnd::TransportFailure => {
            MEDIA_CLIENT_TRANSPORT_FAILURE_CLOSE_CODE
        }
    }
}

pub trait MediaSession {
    fn on_connected(&mut self, path: PathInfo, now: Micros);
    fn on_early_connected(&mut self, path: PathInfo, now: Micros);
    fn on_early_transport_lost(&mut self, now: Micros) -> bool;
    fn on_datagram(&mut self, bytes: &[u8], now: Micros);
    fn on_control_bytes(&mut self, chunk: &[u8], now: Micros);
    fn on_keyframe_stream(&mut self, id: u32, chunk: &[u8], fin: bool, now: Micros);
    fn on_transport_closed(&mut self, end: TransportEnd, now: Micros);
    fn poll_transmit(&mut self) -> Option<Transmit<'_>>;
    fn report_send_failure(&mut self, error: SendError);
    fn set_datagram_room(&mut self, room: Option<usize>);
    fn pacing_bps(&mut self) -> Option<u32> {
        None
    }
    fn on_ecn(&mut self, _ecn: EcnCounts) {}
    fn poll_timeout(&self) -> Option<Micros>;
    fn on_timeout(&mut self, now: Micros);
    fn poll_event(&mut self) -> Option<SessionEvent>;
    fn recycle_frame(&mut self, _frame: Vec<u8>) {}
    fn close(&mut self, now: Micros);
    fn set_audio_level(&mut self, source: AudioSource, level_dbov: u8) -> Result<(), MediaError>;
    fn push_audio_frame(
        &mut self,
        source: AudioSource,
        opus: &[u8],
        now: Micros,
    ) -> Result<(), MediaError>;
    fn push_voice_frame(&mut self, frame: VoiceFrame<'_>, now: Micros) -> Result<(), MediaError>;
    fn skip_audio(&mut self, source: AudioSource, now: Micros) -> Result<(), MediaError>;
    fn resume_audio(&mut self, source: AudioSource, now: Micros) -> Result<(), MediaError>;
    fn set_audio_dtx(&mut self, enabled: bool, now: Micros);
    fn push_video_frame(&mut self, frame: VideoFrame<'_>, now: Micros) -> Result<(), MediaError>;
    fn video_route_open(&self, track: VideoTrack, layer: u8) -> bool;
    fn media_protection(&self) -> MediaProtection;
    fn receive_only(&self) -> bool;
    fn set_receive_only(&mut self, receive_only: bool, generation: u64)
    -> Result<(), PublishError>;
    fn on_dave(&mut self, input: DaveInbound<'_>, now: Micros);
    fn on_session_description(
        &mut self,
        description: SessionDescription,
    ) -> Result<(), SessionDescriptionError>;
    fn on_early_session_description(
        &mut self,
        description: SessionDescription,
    ) -> Result<(), SessionDescriptionError>;
    fn sink_wants(&mut self, wants: &[SinkWant]) -> Result<(), SinkWantsError>;
    fn set_camera_backup(&mut self, rung: Option<u8>) -> Result<(), MediaError>;
    fn set_video_published(&mut self, track: VideoTrack, published: bool)
    -> Result<(), MediaError>;
    fn members_joined(&mut self, members: &[PeerConnection]) -> Result<(), RosterError>;
    fn member_left(&mut self, member: PeerConnection) -> Result<(), RosterError>;
    fn peer_ssrcs(
        &mut self,
        member: PeerConnection,
        ssrcs: &[SsrcAssignment],
    ) -> Result<(), RosterError>;
    fn decoder_needs_keyframe(&mut self, peer: PeerConnection, track: VideoTrack, now: Micros);
    fn report_playout_delay(
        &mut self,
        peer: PeerConnection,
        stream: PlayoutStream,
        delay: Duration,
    );
    fn report_audio_playout_target(
        &mut self,
        peer: PeerConnection,
        source: AudioSource,
        target: Duration,
        now: Micros,
    );
    fn replace_grants(
        &mut self,
        revision: u64,
        limits: &MediaLimits<'_>,
    ) -> Result<(), LimitsError>;
    fn set_audio_ceiling(&mut self, source: AudioSource, bps: u32) -> Result<(), MediaError>;
    fn encode_limits(&self, track: VideoTrack) -> EncodeLimits;
    fn encoder_configured(
        &mut self,
        track: VideoTrack,
        layer: u8,
        settings: Option<EncoderSettings>,
        resize: ResizeKeyframe,
    ) -> Result<(), MediaError>;
    fn set_remote_video_grant(
        &mut self,
        peer: PeerConnection,
        track: VideoTrack,
        grant: Option<RemoteVideoGrant>,
    ) -> Result<(), RosterError>;
    fn video_decoded(
        &mut self,
        peer: PeerConnection,
        track: VideoTrack,
        width: u32,
        height: u32,
        timing: DecodeTiming,
        now: Micros,
    ) -> bool;
    fn video_frames_dropped(&mut self, peer: PeerConnection, track: VideoTrack, frames: u32);
    fn request_receive_reports(
        &mut self,
        ssrcs: &[u32],
        interval: Duration,
    ) -> Result<(), LimitsError>;
    fn set_qos_negotiation(&mut self, negotiation: VoiceQosNegotiation, now: Micros);
    fn set_cpu_pressure(&mut self, pressure: CpuPressure, now: Micros);
    fn set_downlink_estimate(&mut self, bps: Option<u64>, now: Micros);
    fn on_media_sink_state(&mut self, state: MediaSinkState) -> Result<(), SinkStateError>;
    fn set_video_paused(&mut self, ssrc: u32, paused: bool);

    fn primary_slot(&self) -> PathSlot;
    fn begin_move(&mut self, offer: MoveOffer, now: Micros) -> Result<PathSlot, MoveError>;
    fn bind_move(&mut self, move_id: &str, ready: ReadyMove, now: Micros) -> Result<(), MoveError>;
    fn switch_move(&mut self, switch: &MoveSwitch, now: Micros) -> Result<(), MoveError>;
    fn cancel_move(&mut self, move_id: &str, now: Micros) -> Result<(), MoveError>;
    fn set_standby(&mut self, held: bool);
    fn on_path_connected(&mut self, slot: PathSlot, path: PathInfo, now: Micros);
    fn on_path_datagram(&mut self, slot: PathSlot, bytes: &[u8], now: Micros);
    fn on_path_control_bytes(&mut self, slot: PathSlot, chunk: &[u8], now: Micros);
    fn on_path_keyframe_stream(
        &mut self,
        slot: PathSlot,
        id: u32,
        chunk: &[u8],
        fin: bool,
        now: Micros,
    );
    fn on_path_closed(&mut self, slot: PathSlot, end: TransportEnd, now: Micros);
    fn poll_path_transmit(&mut self, slot: PathSlot) -> Option<Transmit<'_>>;
    fn report_path_send_failure(&mut self, slot: PathSlot, error: SendError);
    fn set_path_datagram_room(&mut self, slot: PathSlot, room: Option<usize>);
    fn set_path_write_backlog(&mut self, slot: PathSlot, oldest: Duration);
    fn set_path_rtt(&mut self, slot: PathSlot, rtt: Duration);
    fn path_pacing_bps(&mut self, _slot: PathSlot) -> Option<u32> {
        None
    }
    fn on_path_ecn(&mut self, _slot: PathSlot, _ecn: EcnCounts) {}
}

struct ReportRequest {
    ssrcs: Vec<u32>,
    interval: Duration,
    due: Micros,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Phase {
    AwaitingTransport {
        deadline: Micros,
    },
    AwaitingServerSetup {
        deadline: Micros,
        early: bool,
    },
    Connected {
        capabilities: u64,
        next_stats: Micros,
    },
    Ended,
}

pub(super) struct KeyframeRequestWindow {
    started: Micros,
    count: u32,
}

struct ProtocolViolation;

struct RosterMember {
    dave_user_id: u64,
    ssrcs: Vec<SsrcAssignment>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum DecryptFailure {
    Unkeyed,
    Undecryptable,
}

fn sealed<'s>(
    result: Result<&'s [u8], MediaError>,
    failed: &mut bool,
) -> Result<&'s [u8], MediaError> {
    if result == Err(MediaError::ProtectionFailed) {
        *failed = true;
    }
    result
}

fn dave_seal<'s>(
    seal: impl FnOnce(&[u8]) -> Result<&'s [u8], MediaError>,
) -> Option<impl FnOnce(&[u8]) -> Result<&'s [u8], MediaError>> {
    Some(seal)
}

pub struct ClientSession {
    config: ClientConfig,
    protection: MediaProtection,
    publish: PublishGate,
    call_group: Option<CallGroup>,
    local_dave_user_id: u64,
    roster: BTreeMap<PeerConnection, RosterMember>,
    description: Option<SessionDescription>,
    roster_dave_user_ids: Vec<u64>,
    group_events: Vec<GroupEvent>,
    peer_keys: BTreeMap<PeerConnection, Vec<u8>>,
    key_scratch: Vec<u8>,
    phase: Phase,
    now: Micros,
    control: ControlReader,
    keyframe_streams: InboundKeyframeStreams,
    keyframe_requests: KeyframeRequestWindow,
    recv: Receiver,
    recv_outputs: Vec<RecvOutput>,
    jitter_floor_reported: usize,
    send: SendPath,
    transmits: TransmitQueue,
    events: BoundedRing<SessionEvent>,
    frame_buffers: Vec<Vec<u8>>,
    end_report: Option<TransportEnd>,
    stats: SessionStats,
    limits: LocalLimits,
    decoded: BTreeMap<(PeerConnection, VideoTrack), DecodedVideo>,
    reports: Option<ReportRequest>,
    budget: ReceiveBudgetEstimator,
    budget_due: Option<Micros>,
    budget_window_start: Micros,
    sent_budget: Option<MediaReceiveBudget>,
    sink_revision: u64,
    sinks_paused: bool,
    paused_videos: BTreeSet<u32>,
    primary_slot: PathSlot,
    primary_rtt: Option<Duration>,
    host_path_rtt: bool,
    moving: Option<moving::MovingPath>,
    migration: Option<moving::Migration>,
    retired: Option<moving::Retired>,
    standby: bool,
    rescuing: bool,
    moves_begun: u64,
    move_statuses: StatusPacer,
    links: [Option<link::LinkPath>; LINK_SLOTS],
    link_lanes: BTreeMap<u32, PathRole>,
    link_failure: Vec<(u64, LinkFailure)>,
    link_wants: Vec<LinkWantLayer>,
    link_audio_paused: bool,
}

impl ClientSession {
    pub fn new(
        config: ClientConfig,
        mut factory: Box<dyn DaveBackendFactory>,
        now: Micros,
    ) -> Self {
        let local_dave_user_id = config
            .local
            .connection()
            .dave_user_id()
            .expect("ClientConfig::new refuses a local member without an DAVE user id");
        let identity = config.local.identity;
        let call_group = match config.media_protection {
            MediaProtection::Dave => factory.create().map(|backend| {
                CallGroup::Local(Box::new(DaveGroup::new(
                    local_dave_user_id,
                    identity,
                    backend,
                )))
            }),
            MediaProtection::Transport => None,
        };
        Self::with_call_group(config, call_group, now)
    }

    #[must_use]
    pub fn with_remote_group(
        config: ClientConfig,
        cipher: Box<dyn DaveRemoteCipher>,
        now: Micros,
    ) -> Self {
        assert_eq!(config.media_protection, MediaProtection::Dave);
        let group = CallGroup::Remote(Box::new(RemoteGroup::new(cipher)));
        Self::with_call_group(config, Some(group), now)
    }

    pub fn on_dave_effects(
        &mut self,
        effects: DaveEffects,
        now: Micros,
    ) -> Result<(), EffectsError> {
        self.advance(now);
        if self.ended() {
            return Ok(());
        }
        let Some(CallGroup::Remote(dave_group)) = self.call_group.as_mut() else {
            return Err(EffectsError::OutOfOrder);
        };
        let mut events = std::mem::take(&mut self.group_events);
        assert!(events.is_empty());
        let applied = dave_group.apply(effects, &mut events);
        self.group_events = events;
        let applied = applied?;
        if let Some((accepted, entered)) = applied.message {
            self.count_dave_message(accepted, entered);
        }
        for job in applied.jobs {
            self.push_event(SessionEvent::DaveJob { job });
        }
        self.report_group_events();
        self.release_held_keyframes();
        self.resume_dave_bind();
        Ok(())
    }

    pub fn on_dave_host_lost(&mut self, now: Micros) {
        self.advance(now);
        if self.ended() || !matches!(self.call_group, Some(CallGroup::Remote(_))) {
            return;
        }
        self.call_group = None;
        self.push_group_failed(GroupFailure::BackendUnavailable);
        self.resume_dave_bind();
    }

    #[must_use]
    pub fn local_dave_user_id(&self) -> u64 {
        self.local_dave_user_id
    }

    fn with_call_group(config: ClientConfig, call_group: Option<CallGroup>, now: Micros) -> Self {
        let local_dave_user_id = config
            .local
            .connection()
            .dave_user_id()
            .expect("ClientConfig::new refuses a local member without an DAVE user id");
        let protection = config.media_protection;
        let publish = config.publish;
        let reporter_ssrc = config
            .local_ssrcs
            .iter()
            .find(|assignment| assignment.kind == SsrcKind::Audio(AudioSource::Microphone))
            .or(config.local_ssrcs.first())
            .map(|assignment| assignment.ssrc)
            .expect("ClientConfig::new refuses empty local ssrcs");
        let send = SendPath::new(&config);
        let limits = LocalLimits::new(&config.local_ssrcs, &config.local_grants);
        let mut session = Self {
            config,
            protection,
            publish,
            call_group,
            local_dave_user_id,
            roster: BTreeMap::new(),
            description: None,
            roster_dave_user_ids: Vec::new(),
            group_events: Vec::new(),
            peer_keys: BTreeMap::new(),
            key_scratch: Vec::new(),
            phase: Phase::AwaitingTransport {
                deadline: deadline_after(now, TRANSPORT_READY_TIMEOUT),
            },
            now,
            control: ControlReader::new(),
            keyframe_streams: InboundKeyframeStreams::new(),
            keyframe_requests: KeyframeRequestWindow {
                started: now,
                count: 0,
            },
            recv: Receiver::new(reporter_ssrc),
            recv_outputs: Vec::new(),
            jitter_floor_reported: 0,
            send,
            transmits: TransmitQueue::new(),
            events: BoundedRing::new(EVENT_QUEUE_MAX),
            frame_buffers: Vec::with_capacity(FRAME_BUFFERS_SPARE_MAX),
            end_report: None,
            stats: SessionStats::default(),
            limits,
            decoded: BTreeMap::new(),
            reports: None,
            budget: ReceiveBudgetEstimator::new(),
            budget_due: None,
            budget_window_start: now,
            sent_budget: None,
            sink_revision: 0,
            sinks_paused: false,
            paused_videos: BTreeSet::new(),
            primary_slot: PathSlot::A,
            primary_rtt: None,
            host_path_rtt: false,
            moving: None,
            migration: None,
            retired: None,
            standby: false,
            rescuing: false,
            moves_begun: 0,
            move_statuses: StatusPacer::new(),
            links: [const { None }; LINK_SLOTS],
            link_lanes: BTreeMap::new(),
            link_failure: Vec::with_capacity(LINK_SLOTS),
            link_wants: Vec::new(),
            link_audio_paused: false,
        };
        if protection == MediaProtection::Dave && session.call_group.is_none() {
            session.push_group_failed(GroupFailure::BackendUnavailable);
        }
        session.assert_protection();
        assert!(session.send.publishing() != session.publish.receive_only());
        session
    }

    fn assert_protection(&self) {
        if self.protection == MediaProtection::Transport {
            assert!(self.call_group.is_none());
        }
    }

    fn transported(&self) -> bool {
        self.protection == MediaProtection::Transport
    }

    pub fn roster_len(&self) -> usize {
        self.roster.len()
    }

    pub fn knows_member(&self, peer: PeerConnection) -> bool {
        self.roster.contains_key(&peer)
    }

    fn advance(&mut self, now: Micros) {
        if now > self.now {
            self.now = now;
        }
        self.send.advance(self.now);
        self.send.set_round_trip_time(self.primary_rtt);
        self.recv.set_round_trip_time(self.primary_rtt);
    }

    fn ended(&self) -> bool {
        self.phase == Phase::Ended
    }

    fn push_event(&mut self, event: SessionEvent) {
        if self.events.push(event).is_err() {
            self.stats.events_dropped += 1;
        }
    }

    fn push_stats(&mut self) {
        self.stats.recv = self.recv.stats();
        self.recv.stream_stats(&mut self.stats.streams);
        let call = self.call_group.as_ref();
        self.stats.dave.epoch = call.map_or(0, CallGroup::epoch);
        self.stats.dave.protocol_version = call.map_or(0, CallGroup::protocol_version);
        self.stats.path_rtt_micros = self
            .primary_rtt
            .map_or(0, |rtt| u64::try_from(rtt.as_micros()).unwrap_or(u64::MAX));
        self.stats.uplink = self.send.uplink_stats();
        self.recv.next_playout_round();
        self.push_event(SessionEvent::Stats(Box::new(self.stats.clone())));
    }

    fn push_group_failed(&mut self, reason: GroupFailure) {
        if reason == GroupFailure::Reset {
            self.stats.dave.group_resets += 1;
        } else {
            self.stats.dave.group_failures += 1;
        }
        self.push_event(SessionEvent::GroupFailed { reason });
    }

    fn take_recv_output(&mut self, output: RecvOutput, unopened_keyframes: &mut Vec<u32>) {
        match output {
            RecvOutput::Rtcp(packet) => {
                let mut datagram = Vec::with_capacity(MEDIA_DATAGRAM_KIND_LEN + packet.len());
                datagram.push(DATAGRAM_RTCP);
                datagram.extend_from_slice(&packet);
                let role = match rtcp_purpose(&packet) {
                    RtcpPurpose::Nack { media_ssrc } => self.source_role(media_ssrc),
                    RtcpPurpose::TransportCc => PathRole::Primary,
                    RtcpPurpose::Report => {
                        self.copy_report_to_link(&datagram);
                        if self.send.mesh_room() {
                            return;
                        }
                        if let Some(queue) = self.queue(PathRole::Moving)
                            && !queue.push_datagram(datagram.clone())
                        {
                            self.stats.datagrams_dropped_send_full += 1;
                        }
                        PathRole::Primary
                    }
                };
                if let Some(queue) = self.queue(role)
                    && !queue.push_datagram(datagram)
                {
                    self.stats.datagrams_dropped_send_full += 1;
                }
            }
            RecvOutput::LinkRtcp(slot, packet) => self.push_link_rtcp(slot, &packet),
            RecvOutput::MovingRtcp(packet) => {
                let mut datagram = Vec::with_capacity(MEDIA_DATAGRAM_KIND_LEN + packet.len());
                datagram.push(DATAGRAM_RTCP);
                datagram.extend_from_slice(&packet);
                if let Some(queue) = self.queue(PathRole::Moving)
                    && !queue.push_datagram(datagram)
                {
                    self.stats.datagrams_dropped_send_full += 1;
                }
            }
            RecvOutput::PlayoutDelay {
                peer,
                track,
                audio_ms,
                video_ms,
            } => self.push_event(SessionEvent::PlayoutDelay {
                peer,
                track,
                audio: Duration::from_millis(u64::from(audio_ms)),
                video: Duration::from_millis(u64::from(video_ms)),
            }),
            RecvOutput::KeyframeRequest { ssrc } => {
                let role = self.source_role(ssrc);
                let queued = if let Some(slot) = role.link_slot() {
                    self.push_link_keyframe_request(slot, ssrc)
                } else {
                    let mut frame = Zeroizing::new(Vec::new());
                    encode_control_framed(&mut *frame, &ControlMessage::RequestKeyframe { ssrc });
                    self.queue(role)
                        .is_some_and(|queue| queue.push_control(frame))
                };
                if !queued {
                    self.recv.keyframe_request_refused(ssrc);
                }
            }
            RecvOutput::Audio {
                peer,
                source,
                ssrc,
                timestamp,
                marker,
                voice_activity,
                payload,
                sequence,
            } => {
                let Some(opus) = self.open(ssrc, peer, DaveCodec::Opus, payload) else {
                    return;
                };
                if source == AudioSource::Microphone
                    && let Some(migration) = self.migration.as_mut()
                {
                    migration.merge.delivered_mic(
                        ssrc,
                        sequence,
                        timestamp,
                        !marker && voice_activity == Some(false),
                    );
                }
                self.recv.frame_delivered(ssrc);
                self.push_event(SessionEvent::AudioFrame {
                    peer,
                    source,
                    timestamp,
                    marker,
                    voice_activity,
                    arrival: self.now,
                    opus,
                });
            }
            RecvOutput::Video {
                peer,
                track,
                ssrc,
                codec,
                keyframe,
                rtp_timestamp,
                last_sequence,
                data,
                ..
            } => {
                if keyframe {
                    unopened_keyframes.retain(|unopened| *unopened != ssrc);
                } else if unopened_keyframes.contains(&ssrc) {
                    self.recv.video_frame_unopened(ssrc);
                    return;
                }
                let Some(data) = self.open(ssrc, peer, DaveCodec::from(codec), data) else {
                    if keyframe {
                        unopened_keyframes.push(ssrc);
                        let keyed = self.can_open();
                        let mut requests = Vec::new();
                        self.recv.keyframe_unopened(
                            ssrc,
                            last_sequence,
                            keyed,
                            self.now,
                            &mut |output| requests.push(output),
                        );
                        for request in requests {
                            self.take_recv_output(request, unopened_keyframes);
                        }
                    }
                    return;
                };
                self.recv.frame_delivered(ssrc);
                self.note_decoded_ssrc(peer, track, ssrc);
                self.push_event(SessionEvent::VideoAccessUnit {
                    peer,
                    track,
                    codec,
                    data,
                    keyframe,
                    rtp_timestamp,
                });
            }
        }
    }

    fn can_open(&self) -> bool {
        self.transported() || self.call_group.as_ref().is_some_and(CallGroup::can_open)
    }

    fn open(
        &mut self,
        ssrc: u32,
        peer: PeerConnection,
        codec: DaveCodec,
        sealed: Bytes,
    ) -> Option<Vec<u8>> {
        if self.transported() {
            self.assert_protection();
            return Some(Vec::from(sealed));
        }
        let dave_user_id = self.roster.get(&peer).map(|entry| entry.dave_user_id);
        let (Some(dave_group), Some(dave_user_id)) = (self.call_group.as_mut(), dave_user_id)
        else {
            let known = dave_user_id.is_some();
            self.undecrypted(ssrc, known, DecryptFailure::Unkeyed);
            return None;
        };
        if !dave_group.can_open() {
            self.undecrypted(ssrc, true, DecryptFailure::Unkeyed);
            return None;
        }
        if dave_group.open(dave_user_id, codec, &sealed).is_none() {
            self.undecrypted(ssrc, true, DecryptFailure::Undecryptable);
            return None;
        }
        let spare = if codec == DaveCodec::Opus {
            self.frame_buffers.pop().unwrap_or_default()
        } else {
            Vec::with_capacity(FRAME_BUFFER_SPARE_BYTES_MAX)
        };
        Some(dave_group.swap_opened(spare))
    }

    fn undecrypted(&mut self, ssrc: u32, mapped: bool, failure: DecryptFailure) {
        let dave = &mut self.stats.dave;
        match (mapped, failure) {
            (false, _) => dave.decrypt_failures_unmapped += 1,
            (true, DecryptFailure::Unkeyed) => dave.decrypt_failures_unkeyed += 1,
            (true, DecryptFailure::Undecryptable) => dave.decrypt_failures_undecryptable += 1,
        }
        self.recv.frame_undecrypted(ssrc);
    }

    fn take_recv_outputs(&mut self, outputs: &mut Vec<RecvOutput>) {
        let mut unopened_keyframes = Vec::new();
        for output in outputs.drain(..) {
            self.take_recv_output(output, &mut unopened_keyframes);
        }
    }

    fn release_held_keyframes(&mut self) {
        let mut held = Vec::new();
        self.recv.held_keyframe_ssrcs(&mut held);
        let mut outputs = Vec::new();
        for (ssrc, _) in held {
            if self.can_open() {
                self.recv
                    .release_held_keyframe(ssrc, self.now, &mut |output| outputs.push(output));
            }
        }
        self.take_recv_outputs(&mut outputs);
    }

    fn teardown(&mut self, end: TransportEnd) {
        self.control.clear();
        self.keyframe_streams.clear();
        self.events.clear();
        self.roster.clear();
        self.recv.clear();
        self.description = None;
        self.roster_dave_user_ids.clear();
        self.group_events.clear();
        self.peer_keys.clear();
        self.send.clear();
        self.links = [const { None }; LINK_SLOTS];
        self.link_lanes.clear();
        self.link_failure.clear();
        self.moving_ended_session();
        self.call_group = None;
        self.end_report = Some(end);
        self.phase = Phase::Ended;
    }

    fn end_with_close(&mut self, end: TransportEnd, reason: &'static [u8]) {
        assert!(!self.ended());
        self.transmits.close(client_close_code(end), reason);
        self.teardown(end);
    }

    fn violate(&mut self) {
        self.end_with_close(TransportEnd::ProtocolViolation, CLOSE_REASON_PROTOCOL);
    }

    fn connected_capabilities(&self) -> Option<u64> {
        match self.phase {
            Phase::Connected { capabilities, .. } => Some(capabilities),
            _ => None,
        }
    }

    fn handle_control(&mut self, message: ControlMessage) -> Result<(), ProtocolViolation> {
        match message {
            ControlMessage::ServerSetup { capabilities } => {
                if !matches!(self.phase, Phase::AwaitingServerSetup { .. }) {
                    return Err(ProtocolViolation);
                }
                if capabilities & VOICE_MEDIA_CAPABILITIES_REQUIRED
                    != VOICE_MEDIA_CAPABILITIES_REQUIRED
                {
                    return Err(ProtocolViolation);
                }
                if capabilities & self.config.offered_capabilities != capabilities {
                    return Err(ProtocolViolation);
                }
                self.phase = Phase::Connected {
                    capabilities,
                    next_stats: deadline_after(self.now, STATS_INTERVAL),
                };
                let video_fec = capabilities & VOICE_MEDIA_CAP_VIDEO_FEC != 0;
                self.send.set_video_fec(video_fec);
                self.recv.set_video_fec(video_fec);
                if !self.reattached() {
                    self.push_event(SessionEvent::Connected { capabilities });
                }
                self.report_keyframe_requests();
                self.push_stats();
                self.report_targets();
                Ok(())
            }
            ControlMessage::RequestKeyframe { ssrc } => {
                let capabilities = self.connected_capabilities().ok_or(ProtocolViolation)?;
                if capabilities & VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM == 0 {
                    return Err(ProtocolViolation);
                }
                let window_end = deadline_after(
                    self.keyframe_requests.started,
                    CONTROL_KEYFRAME_REQUEST_WINDOW,
                );
                if self.keyframe_requests.count == 0 || self.now >= window_end {
                    self.keyframe_requests = KeyframeRequestWindow {
                        started: self.now,
                        count: 0,
                    };
                }
                if self.keyframe_requests.count >= CONTROL_KEYFRAME_REQUESTS_PER_WINDOW_MAX {
                    return Err(ProtocolViolation);
                }
                self.keyframe_requests.count += 1;
                self.stats.keyframe_requests_received += 1;
                self.send.request_keyframe(ssrc, self.now);
                self.report_keyframe_requests();
                Ok(())
            }
            ControlMessage::ClientSetup { .. } | ControlMessage::EarlyClientSetup { .. } => {
                Err(ProtocolViolation)
            }
        }
    }

    fn expire_keyframe_streams(&mut self) {
        let now = self.now;
        let mut ended = Vec::new();
        let mut expire = |streams: &mut InboundKeyframeStreams, transmits: &mut TransmitQueue| {
            streams.expire(now, &mut |id, header| {
                self.stats.keyframe_streams_dropped += 1;
                transmits.push_stop(id);
                ended.extend(header);
            });
        };
        expire(&mut self.keyframe_streams, &mut self.transmits);
        if let Some(moving) = &mut self.moving {
            expire(&mut moving.keyframe_streams, &mut moving.transmits);
        }
        for header in ended {
            self.keyframe_stream_failed(Some(header));
        }
    }

    fn retire_keyframe_streams(&mut self, mut retired: InboundKeyframeStreams) {
        for header in retired.drain() {
            self.stats.keyframe_streams_dropped += 1;
            self.end_keyframe_read(header, true);
        }
    }

    fn keyframe_stream_failed(&mut self, header: Option<KeyframeStreamHeader>) {
        self.end_keyframe_read(header, false);
    }

    fn end_keyframe_read(&mut self, header: Option<KeyframeStreamHeader>, retired: bool) {
        let Some(header) = header else {
            return;
        };
        if self.keyframe_streams.contains(header)
            || self
                .moving
                .as_ref()
                .is_some_and(|moving| moving.keyframe_streams.contains(header))
        {
            return;
        }
        let mut outputs = Vec::new();
        let mut out = |output| outputs.push(output);
        if retired {
            self.recv
                .keyframe_stream_retired(header, self.now, &mut out);
        } else {
            self.recv.keyframe_stream_failed(header, self.now, &mut out);
        }
        self.take_recv_outputs(&mut outputs);
    }

    fn check_roster_input(&self, member: PeerConnection) -> Result<(), RosterError> {
        if self.ended() {
            return Err(RosterError::SessionEnded);
        }
        if member.user_id == 0 {
            return Err(RosterError::InvalidMember);
        }
        Ok(())
    }

    fn media_gate(&self) -> Result<(), MediaError> {
        match self.phase {
            Phase::Ended => Err(MediaError::SessionEnded),
            Phase::Connected { .. } => Ok(()),
            Phase::AwaitingTransport { .. } | Phase::AwaitingServerSetup { .. } => {
                Err(MediaError::NotConnected)
            }
        }
    }

    fn local_ssrc(&self, kind: SsrcKind) -> Result<u32, MediaError> {
        self.config
            .local_ssrcs
            .iter()
            .find(|assignment| assignment.kind == kind)
            .map(|assignment| assignment.ssrc)
            .ok_or(MediaError::UnassignedSource)
    }

    fn media_keyed(&self) -> Result<(), MediaError> {
        self.media_gate()?;
        if self.publish.receive_only() {
            return Err(MediaError::ReceiveOnly);
        }
        if self.transported() {
            return Ok(());
        }
        if self.call_group.as_ref().is_some_and(CallGroup::is_keyed) {
            Ok(())
        } else {
            Err(MediaError::NotKeyed)
        }
    }

    fn refresh_roster_dave_user_ids(&mut self) {
        self.roster_dave_user_ids.clear();
        self.roster_dave_user_ids.push(self.local_dave_user_id);
        self.roster_dave_user_ids
            .extend(self.roster.values().map(|entry| entry.dave_user_id));
        self.roster_dave_user_ids.sort_unstable();
        self.roster_dave_user_ids.dedup();
        assert!(self.roster_dave_user_ids.len() <= ROSTER_CONNECTIONS_MAX + 1);
    }

    fn report_call_peer_keys(&mut self) {
        let Some(dave_group) = self.call_group.as_ref() else {
            return;
        };
        for (&member, entry) in &self.roster {
            if entry.dave_user_id == self.local_dave_user_id
                || !dave_group.peer_public_key(entry.dave_user_id, &mut self.key_scratch)
            {
                continue;
            }
            if self.peer_keys.get(&member) == Some(&self.key_scratch) {
                continue;
            }
            self.peer_keys.insert(member, self.key_scratch.clone());
            let event = SessionEvent::PeerIdentity {
                peer: member,
                public_key: self.key_scratch.clone(),
            };
            if self.events.push(event).is_err() {
                self.stats.events_dropped += 1;
            }
        }
    }

    fn count_dave_message(&mut self, accepted: bool, entered: u64) {
        self.stats.dave.transitions += entered;
        if !accepted {
            self.stats.dave.messages_rejected += 1;
        }
    }

    fn report_group_events(&mut self) {
        let mut events = std::mem::take(&mut self.group_events);
        for event in events.drain(..) {
            match event {
                GroupEvent::MembersChanged => self.report_call_peer_keys(),
                GroupEvent::Outbound(message) => {
                    self.push_event(SessionEvent::DaveOutbound { message });
                }
                GroupEvent::Keyed => {
                    self.push_event(SessionEvent::GroupKeyed);
                    self.report_keyframe_requests();
                }
                GroupEvent::Failed(reason) => self.push_group_failed(reason),
                GroupEvent::EpochAuthenticator(bytes) => {
                    self.push_event(SessionEvent::EpochAuthenticator { bytes });
                }
                GroupEvent::StreamPreviewSecret(secret) => {
                    self.push_event(SessionEvent::StreamPreviewSecret(secret));
                }
            }
        }
        self.group_events = events;
    }

    fn report_audio_encoder(&mut self) {
        if self.connected_capabilities().is_none() {
            return;
        }
        if let Some(settings) = self.send.take_opus_settings() {
            self.push_event(SessionEvent::AudioEncoder(settings));
        }
    }

    fn send_voice(
        &mut self,
        ssrc: u32,
        opus: &[u8],
        packet: AudioPacket,
    ) -> Result<(), MediaError> {
        let source = AudioSource::Microphone;
        let dtx = opus.len() <= OPUS_DTX_FRAME_BYTES_MAX;
        let sent = if self.transported() {
            self.assert_protection();
            let mut queues = moving::lane_queues!(self);
            self.send.send_audio(
                source,
                opus,
                NO_SEAL,
                packet,
                self.now,
                &mut queues,
                &mut self.stats,
            )
        } else {
            let group = self
                .call_group
                .as_mut()
                .expect("media_keyed found a keyed group");
            let mut seal_failed = false;
            let failed = &mut seal_failed;
            let mut queues = moving::lane_queues!(self);
            let sent = self.send.send_audio(
                source,
                opus,
                dave_seal(move |frame| {
                    sealed(
                        group.seal(MediaKind::Audio, ssrc, DaveCodec::Opus, frame),
                        failed,
                    )
                }),
                packet,
                self.now,
                &mut queues,
                &mut self.stats,
            );
            if seal_failed {
                self.stats.dave.encrypt_failures += 1;
            }
            sent
        };
        if sent.is_ok() {
            self.send.voice_mut().on_sent(packet.timestamp, dtx);
        }
        sent
    }

    fn report_targets(&mut self) {
        self.report_audio_encoder();
        if self.connected_capabilities().is_none() {
            return;
        }
        self.send.refresh_targets(self.now);
        let mut targets = [None; crate::bwe::TRACK_TARGETS_MAX];
        for (slot, target) in targets.iter_mut().zip(self.send.take_targets()) {
            *slot = Some(target);
        }
        for target in targets.into_iter().flatten() {
            self.push_event(SessionEvent::TargetBitrate {
                track: target.track,
                bps: target.bps,
            });
        }
    }

    fn report_limits(&mut self) {
        for (track, limits) in self.limits.take_changed().into_iter().flatten() {
            self.push_event(SessionEvent::EncodeLimits { track, limits });
        }
        if let Some(ack) = self.limits.poll_ack(self.now) {
            self.push_event(SessionEvent::LimitsAck(ack));
        }
    }

    fn note_decoded_ssrc(&mut self, peer: PeerConnection, track: VideoTrack, ssrc: u32) {
        if let Some(decoded) = self.decoded.get_mut(&(peer, track)) {
            decoded.ssrc = ssrc;
            return;
        }
        if self.decoded.len() < DECODED_VIDEOS_MAX {
            self.decoded.insert((peer, track), DecodedVideo::new(ssrc));
        }
    }

    fn peer_video_ssrcs(
        &self,
        peer: PeerConnection,
        track: VideoTrack,
    ) -> impl Iterator<Item = (u8, u32)> + '_ {
        self.roster
            .get(&peer)
            .into_iter()
            .flat_map(|member| member.ssrcs.iter())
            .filter_map(move |assignment| match assignment.kind {
                SsrcKind::Video { track: sent, layer } if sent == track => {
                    Some((layer, assignment.ssrc))
                }
                _ => None,
            })
    }

    fn report_requested(
        &self,
        request: &ReportRequest,
        (peer, track): (PeerConnection, VideoTrack),
        ssrc: u32,
    ) -> bool {
        request.ssrcs.contains(&ssrc)
            || self
                .peer_video_ssrcs(peer, track)
                .any(|(_, sent)| request.ssrcs.contains(&sent))
    }

    fn report_jitter_floor(&mut self) {
        let floor = self.recv.jitter_floor();
        if floor == self.jitter_floor_reported {
            return;
        }
        self.jitter_floor_reported = floor;
        let packets = u32::try_from(floor).expect("the floor is capped");
        self.push_event(SessionEvent::JitterFloor(AUDIO_PACKET_DURATION * packets));
    }

    fn report_receive(&mut self) {
        let Some(request) = self.reports.take() else {
            return;
        };
        if self.now < request.due {
            self.reports = Some(request);
            return;
        }
        let interval = request.interval;
        let mut reports = Vec::with_capacity(request.ssrcs.len());
        let keys: Vec<(PeerConnection, VideoTrack)> = self.decoded.keys().copied().collect();
        for key in keys {
            let mut ssrc = self.decoded[&key].ssrc;
            if ssrc == 0 {
                ssrc = self
                    .peer_video_ssrcs(key.0, key.1)
                    .min()
                    .map_or(0, |(_, primary)| primary);
                self.decoded
                    .get_mut(&key)
                    .expect("the key was just listed")
                    .ssrc = ssrc;
            }
            let requested = ssrc != 0 && self.report_requested(&request, key, ssrc);
            let decoded = self.decoded.get_mut(&key).expect("the key was just listed");
            match decoded.take_report(interval) {
                Some(report) if requested && reports.len() < request.ssrcs.len() => {
                    reports.push(report);
                }
                _ => {}
            }
        }
        if !reports.is_empty() {
            self.push_event(SessionEvent::ReceiveReports(reports));
        }
        self.reports = Some(ReportRequest {
            due: deadline_after(self.now, interval),
            ..request
        });
    }

    fn report_budget(&mut self) {
        let Some(due) = self.budget_due else {
            return;
        };
        if self.now < due {
            return;
        }
        let length = self
            .now
            .checked_duration_since(self.budget_window_start)
            .unwrap_or(RECEIVE_BUDGET_WINDOW);
        let streams: Vec<DecodeSample> = self
            .decoded
            .values_mut()
            .map(DecodedVideo::take_budget_sample)
            .collect();
        let live = streams.iter().filter(|stream| stream.frames > 0).count();
        let limited = self.sinks_paused
            || u32::try_from(live).unwrap_or(u32::MAX) >= self.budget.budget().max_live_videos;
        let published = self
            .decoded
            .values()
            .filter(|decoded| decoded.published())
            .count();
        let window = BudgetWindow {
            streams,
            length,
            limited,
            published: u32::try_from(published).unwrap_or(u32::MAX),
        };
        self.budget.sample(&window, self.now);
        self.budget_window_start = self.now;
        self.budget_due = Some(deadline_after(self.now, RECEIVE_BUDGET_WINDOW));
        self.push_budget(false);
    }

    fn fund_published(&mut self) {
        let published = self
            .decoded
            .values()
            .filter(|decoded| decoded.published())
            .count();
        self.budget
            .set_published(u32::try_from(published).unwrap_or(u32::MAX));
        self.push_budget(false);
    }

    fn push_budget(&mut self, again: bool) {
        if self.budget_due.is_none() || self.ended() {
            return;
        }
        let budget = self.budget.budget();
        if again || self.sent_budget != Some(budget) {
            self.sent_budget = Some(budget);
            self.push_event(SessionEvent::ReceiveBudget(budget));
        }
    }

    fn remote_video_of(&self, ssrc: u32) -> Option<(PeerConnection, VideoTrack)> {
        self.roster.iter().find_map(|(peer, member)| {
            member
                .ssrcs
                .iter()
                .find_map(|assignment| match assignment.kind {
                    SsrcKind::Video { track, .. } if assignment.ssrc == ssrc => {
                        Some((*peer, track))
                    }
                    _ => None,
                })
        })
    }

    fn report_keyframe_requests(&mut self) {
        if self.media_keyed().is_err() {
            return;
        }
        for (track, layer) in self.send.take_keyframe_requests(self.now) {
            let event = SessionEvent::KeyframeRequest { track, layer };
            if self.events.push(event).is_err() {
                self.stats.events_dropped += 1;
            }
        }
    }
}

impl ClientSession {
    fn transport_ready(&mut self, path: PathInfo, now: Micros, early: bool) {
        self.advance(now);
        if self.ended() {
            return;
        }
        let Phase::AwaitingTransport { deadline } = self.phase else {
            self.violate();
            return;
        };
        if path
            .max_datagram_size
            .is_some_and(|size| size <= MEDIA_DATAGRAM_KIND_LEN)
        {
            self.end_with_close(TransportEnd::TransportFailure, CLOSE_REASON_DATAGRAMS);
            return;
        }
        if !early {
            let mut setup = Zeroizing::new(Vec::new());
            encode_client_setup_framed(
                &mut *setup,
                self.config.offered_capabilities,
                self.config.connect_token.as_bytes(),
            );
            let queued = self.transmits.push_control(setup);
            assert!(queued);
        }
        self.send
            .set_datagram_len_max(PathRole::Primary, path.max_datagram_size);
        self.phase = Phase::AwaitingServerSetup { deadline, early };
    }
}

impl MediaSession for ClientSession {
    fn on_connected(&mut self, path: PathInfo, now: Micros) {
        self.transport_ready(path, now, false);
    }

    fn on_early_connected(&mut self, path: PathInfo, now: Micros) {
        self.transport_ready(path, now, true);
    }

    fn on_early_transport_lost(&mut self, now: Micros) -> bool {
        self.advance(now);
        let Phase::AwaitingServerSetup {
            deadline,
            early: true,
        } = self.phase
        else {
            return false;
        };
        self.transmits.reset_connection();
        self.control.clear();
        self.keyframe_streams.clear();
        self.phase = Phase::AwaitingTransport { deadline };
        true
    }

    fn on_datagram(&mut self, bytes: &[u8], now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        self.expire_drain_before_input();
        let Ok((kind, payload)) = classify_media_datagram(bytes) else {
            self.stats.datagrams_dropped_malformed += 1;
            return;
        };
        if self.connected_capabilities().is_none() {
            self.stats.datagrams_dropped_early += 1;
            return;
        }
        self.stats.datagrams_received += 1;
        let now = self.now;
        let mut outputs = std::mem::take(&mut self.recv_outputs);
        match kind {
            MediaDatagramKind::Rtcp => {
                let migration = self.migration.as_ref();
                let lanes = &self.link_lanes;
                let recv = &mut self.recv;
                let parsed = self.send.on_rtcp(
                    PathRole::Primary,
                    payload,
                    now,
                    &mut self.stats,
                    &mut |report| {
                        let from_target = migration.is_some_and(|migration| {
                            migration.merge.switched_to_target(report.ssrc)
                        });
                        let on_link = lanes.get(&report.ssrc).is_some_and(|lane| lane.is_link());
                        if !from_target && !on_link {
                            recv.on_sender_report_input(report, now);
                        }
                    },
                );
                if !parsed {
                    self.recv.on_malformed_rtcp();
                }
                self.observe_feedback_rtt(PathRole::Primary);
                self.report_keyframe_requests();
                self.report_targets();
            }
            MediaDatagramKind::Rtp => {
                self.receive_media(PathRole::Primary, false, payload, &mut outputs);
            }
            MediaDatagramKind::Rtx => {
                self.receive_media(PathRole::Primary, true, payload, &mut outputs);
            }
            MediaDatagramKind::Fec => {
                self.receive_fec(PathRole::Primary, payload, &mut outputs);
            }
        }
        self.take_recv_outputs(&mut outputs);
        self.recv_outputs = outputs;
        self.after_media();
    }

    fn on_control_bytes(&mut self, chunk: &[u8], now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        if matches!(self.phase, Phase::AwaitingTransport { .. }) {
            self.violate();
            return;
        }
        let mut rest = chunk;
        while !rest.is_empty() {
            let Ok(taken) = self.control.extend(rest) else {
                self.violate();
                return;
            };
            rest = &rest[taken..];
            loop {
                match self.control.next_message() {
                    Ok(Some(message)) => {
                        if self.handle_control(message).is_err() {
                            self.violate();
                            return;
                        }
                    }
                    Ok(None) => break,
                    Err(_) => {
                        self.violate();
                        return;
                    }
                }
            }
        }
    }

    fn on_keyframe_stream(&mut self, id: u32, chunk: &[u8], fin: bool, now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        let capabilities = match self.phase {
            Phase::Connected { capabilities, .. } => capabilities,
            Phase::AwaitingServerSetup { .. } => {
                if self.keyframe_streams.refuse(id, fin) {
                    self.stats.keyframe_streams_dropped += 1;
                    if !fin {
                        self.transmits.push_stop(id);
                    }
                }
                return;
            }
            Phase::AwaitingTransport { .. } | Phase::Ended => {
                self.violate();
                return;
            }
        };
        if capabilities & VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM == 0 {
            self.violate();
            return;
        }
        self.expire_keyframe_streams();
        match self.keyframe_streams.on_chunk(id, chunk, fin, self.now) {
            KeyframeChunkOutcome::Buffered | KeyframeChunkOutcome::Ignored => {}
            KeyframeChunkOutcome::Opened(header) => {
                if self.link_lane(header.ssrc) == PathRole::Primary {
                    self.recv.keyframe_stream_opened(header, self.now);
                }
            }
            KeyframeChunkOutcome::Received(header, packets) => {
                self.stats.keyframe_streams_received += 1;
                self.cut_video_lane(header.ssrc, PathRole::Primary);
                let mut outputs = Vec::new();
                self.recv
                    .on_keyframe_stream(header, &packets, self.now, &mut |output| {
                        outputs.push(output);
                    });
                self.take_recv_outputs(&mut outputs);
            }
            KeyframeChunkOutcome::Invalid(header) => {
                self.stats.keyframe_streams_dropped += 1;
                self.keyframe_stream_failed(header);
            }
            KeyframeChunkOutcome::Refused(header) => {
                self.stats.keyframe_streams_dropped += 1;
                if !fin {
                    self.transmits.push_stop(id);
                }
                self.keyframe_stream_failed(header);
            }
        }
    }

    fn on_transport_closed(&mut self, end: TransportEnd, now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        if self.primary_lost(end) {
            return;
        }
        self.transmits.finish();
        self.teardown(end);
    }

    fn poll_transmit(&mut self) -> Option<Transmit<'_>> {
        if !self.ended() && self.connected_capabilities().is_some() {
            self.send.release_paced(
                PathRole::Primary,
                self.now,
                &mut self.transmits,
                &mut self.stats,
            );
            self.send.release_probes(
                PathRole::Primary,
                self.now,
                &mut self.transmits,
                &mut self.stats,
            );
        }
        self.transmits.poll()
    }

    fn report_send_failure(&mut self, error: SendError) {
        if self.transmits.report_failure(error) == SendFailure::DatagramDropped {
            self.send.on_uplink_blocked(PathRole::Primary, self.now);
            self.stats.datagrams_dropped_send_full += 1;
        }
    }

    fn set_datagram_room(&mut self, room: Option<usize>) {
        self.transmits.set_host_datagram_room(room);
    }

    fn pacing_bps(&mut self) -> Option<u32> {
        if self.ended() || self.connected_capabilities().is_none() {
            return None;
        }
        self.send.pacing_bps(PathRole::Primary, self.now)
    }

    fn on_ecn(&mut self, ecn: EcnCounts) {
        if self.ended() || self.connected_capabilities().is_none() {
            return;
        }
        self.send.on_ecn(PathRole::Primary, ecn, self.now);
    }

    fn poll_timeout(&self) -> Option<Micros> {
        let moving_room = self
            .moving
            .as_ref()
            .is_some_and(|moving| moving.connected() && moving.transmits.datagram_room());
        let (phase_deadline, recv_deadline, send_deadline) = match self.phase {
            Phase::AwaitingTransport { deadline } | Phase::AwaitingServerSetup { deadline, .. } => {
                (Some(deadline), None, None)
            }
            Phase::Connected { next_stats, .. } => (
                Some(next_stats),
                self.recv.next_deadline(self.now),
                self.send.next_deadline(
                    self.now,
                    self.transmits.datagram_room(),
                    moving_room,
                    self.link_rooms(),
                    self.transmits.realtime_room(),
                ),
            ),
            Phase::Ended => return None,
        };
        let moving_streams = self
            .moving
            .as_ref()
            .and_then(|moving| moving.keyframe_streams.next_deadline());
        [
            phase_deadline,
            recv_deadline,
            self.keyframe_streams.next_deadline(),
            moving_streams,
            self.link_keyframe_deadline(),
            send_deadline,
            self.limits.next_deadline(),
            self.reports.as_ref().map(|request| request.due),
            self.budget_due,
            self.move_deadline(),
            self.move_status_due(),
        ]
        .into_iter()
        .flatten()
        .min()
    }

    fn on_timeout(&mut self, now: Micros) {
        self.advance(now);
        match self.phase {
            Phase::Ended => return,
            Phase::AwaitingTransport { deadline } | Phase::AwaitingServerSetup { deadline, .. }
                if self.now >= deadline =>
            {
                self.end_with_close(TransportEnd::MediaUnreachable, CLOSE_REASON_NOT_READY);
                return;
            }
            Phase::Connected {
                capabilities,
                next_stats,
            } if self.now >= next_stats => {
                self.phase = Phase::Connected {
                    capabilities,
                    next_stats: deadline_after(self.now, STATS_INTERVAL),
                };
                self.push_stats();
            }
            _ => {}
        }
        if self.connected_capabilities().is_some() {
            match self.send.poll_feedback(self.now) {
                Some(PathRole::Primary) => {
                    self.end_with_close(
                        TransportEnd::TransportFailure,
                        CLOSE_REASON_CIRCUIT_BREAKER,
                    );
                    return;
                }
                Some(PathRole::Moving) => {
                    self.moving_failed(MoveFailure::Transport, TransportEnd::TransportFailure);
                    if self.ended() {
                        return;
                    }
                }
                Some(role @ PathRole::Link(_)) => self.fail_link_role(role, LinkFailure::Transport),
                None => {}
            }
        }
        if self.connected_capabilities().is_some() {
            let mut queues = moving::lane_queues!(self);
            self.send
                .send_reports(self.now, &mut queues, &mut self.stats);
            self.send
                .probe_moving(self.now, &mut queues, &mut self.stats);
            let mut outputs = Vec::new();
            self.recv
                .on_timeout(self.now, &mut |output| outputs.push(output));
            self.take_recv_outputs(&mut outputs);
            self.release_held_link_wants();
        }
        self.report_jitter_floor();
        self.report_targets();
        self.report_limits();
        self.report_receive();
        self.report_budget();
        self.expire_keyframe_streams();
        self.move_timeout();
        self.release_move_statuses();
    }

    fn poll_event(&mut self) -> Option<SessionEvent> {
        if let Some(event) = self.events.pop() {
            return Some(event);
        }
        self.end_report.take().map(SessionEvent::Ended)
    }

    fn recycle_frame(&mut self, mut frame: Vec<u8>) {
        if self.frame_buffers.len() < FRAME_BUFFERS_SPARE_MAX
            && (1..=FRAME_BUFFER_SPARE_BYTES_MAX).contains(&frame.capacity())
        {
            frame.clear();
            self.frame_buffers.push(frame);
        }
    }

    fn close(&mut self, now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        self.end_with_close(TransportEnd::Closed, CLOSE_REASON_LEAVE);
    }

    fn set_audio_level(&mut self, source: AudioSource, level_dbov: u8) -> Result<(), MediaError> {
        if self.ended() {
            return Err(MediaError::SessionEnded);
        }
        if level_dbov > AUDIO_LEVEL_SILENCE_DBOV {
            return Err(MediaError::InvalidAudioLevel);
        }
        if !self.send.audio_assigned(source) {
            return Err(MediaError::UnassignedSource);
        }
        self.send.set_audio_level(source, level_dbov);
        Ok(())
    }

    fn push_audio_frame(
        &mut self,
        source: AudioSource,
        opus: &[u8],
        now: Micros,
    ) -> Result<(), MediaError> {
        self.advance(now);
        let ssrc = self.local_ssrc(SsrcKind::Audio(source));
        if let Err(error) = self.media_keyed() {
            if matches!(error, MediaError::NotKeyed | MediaError::NotConnected) && !opus.is_empty()
            {
                self.send.skip_audio(source, self.now);
            }
            return Err(error);
        }
        let ssrc = ssrc?;
        if self.transported() {
            self.assert_protection();
            let mut queues = moving::lane_queues!(self);
            return self.send.push_audio(
                source,
                opus,
                NO_SEAL,
                self.now,
                &mut queues,
                &mut self.stats,
            );
        }
        let group = self
            .call_group
            .as_mut()
            .expect("media_keyed found a keyed group");
        let mut seal_failed = false;
        let failed = &mut seal_failed;
        let mut queues = moving::lane_queues!(self);
        let sent = self.send.push_audio(
            source,
            opus,
            dave_seal(move |frame| {
                sealed(
                    group.seal(MediaKind::Audio, ssrc, DaveCodec::Opus, frame),
                    failed,
                )
            }),
            self.now,
            &mut queues,
            &mut self.stats,
        );
        if seal_failed {
            self.stats.dave.encrypt_failures += 1;
        }
        sent
    }

    fn push_voice_frame(&mut self, frame: VoiceFrame<'_>, now: Micros) -> Result<(), MediaError> {
        self.advance(now);
        if frame.level_dbov > AUDIO_LEVEL_SILENCE_DBOV {
            return Err(MediaError::InvalidAudioLevel);
        }
        let source = AudioSource::Microphone;
        let ssrc = self.local_ssrc(SsrcKind::Audio(source));
        if let Err(error) = self.media_keyed() {
            if matches!(error, MediaError::NotKeyed | MediaError::NotConnected)
                && !frame.opus.is_empty()
            {
                self.send.skip_audio(source, self.now);
            }
            return Err(error);
        }
        let ssrc = ssrc?;
        let (timestamp, preroll, current) =
            self.send
                .plan_voice(frame.gate, frame.opus, frame.level_dbov, self.now)?;
        let spurt_start = frame.gate == crate::voice::VoiceGate::Onset;
        for index in 0..preroll {
            let held = *self.send.voice().preroll(index);
            let marker = index == 0 && (spurt_start || self.send.voice().marker(held.timestamp));
            let packet = AudioPacket::voice(held.timestamp, marker, held.level_dbov, true);
            if let Err(error) = self.send_voice(ssrc, held.opus(), packet) {
                self.send.voice_mut().clear_preroll();
                return Err(error);
            }
        }
        if preroll > 0 {
            self.send.voice_mut().clear_preroll();
        }
        let marker = (spurt_start && preroll == 0) || self.send.voice().marker(timestamp);
        match current {
            Current::Held => Ok(()),
            Current::Frame { voice } => {
                let packet = AudioPacket::voice(timestamp, marker, frame.level_dbov, voice);
                self.send_voice(ssrc, frame.opus, packet)
            }
            Current::Dtx(toc) => {
                let packet = AudioPacket::voice(timestamp, marker, AUDIO_LEVEL_SILENCE_DBOV, false);
                self.send_voice(ssrc, &[toc], packet)
            }
            Current::Silence => {
                let packet = AudioPacket::voice(timestamp, marker, AUDIO_LEVEL_SILENCE_DBOV, false);
                self.send_voice(ssrc, &OPUS_SILENCE_FRAME, packet)
            }
        }
    }

    fn skip_audio(&mut self, source: AudioSource, now: Micros) -> Result<(), MediaError> {
        self.advance(now);
        if self.ended() {
            return Err(MediaError::SessionEnded);
        }
        if !self.send.audio_assigned(source) {
            return Err(MediaError::UnassignedSource);
        }
        self.send.skip_audio(source, self.now);
        Ok(())
    }

    fn resume_audio(&mut self, source: AudioSource, now: Micros) -> Result<(), MediaError> {
        self.advance(now);
        if self.ended() {
            return Err(MediaError::SessionEnded);
        }
        if !self.send.audio_assigned(source) {
            return Err(MediaError::UnassignedSource);
        }
        self.send.resume_audio(source);
        Ok(())
    }

    fn set_audio_dtx(&mut self, enabled: bool, now: Micros) {
        self.advance(now);
        self.send.voice_mut().set_dtx(enabled);
        self.report_audio_encoder();
    }

    fn push_video_frame(&mut self, frame: VideoFrame<'_>, now: Micros) -> Result<(), MediaError> {
        self.advance(now);
        let ssrc = self.local_ssrc(SsrcKind::Video {
            track: frame.track,
            layer: frame.layer,
        });
        self.media_keyed()?;
        let ssrc = ssrc?;
        if self.transported() {
            self.assert_protection();
            let mut queues = moving::lane_queues!(self);
            let sent = self
                .send
                .push_video(frame, NO_SEAL, self.now, &mut queues, &mut self.stats);
            self.report_keyframe_requests();
            self.after_media();
            return sent;
        }
        let group = self
            .call_group
            .as_mut()
            .expect("media_keyed found a keyed group");
        let codec = DaveCodec::from(frame.codec);
        let mut seal_failed = false;
        let failed = &mut seal_failed;
        let mut queues = moving::lane_queues!(self);
        let sent = self.send.push_video(
            frame,
            dave_seal(move |access_unit| {
                sealed(
                    group.seal(MediaKind::Video, ssrc, codec, access_unit),
                    failed,
                )
            }),
            self.now,
            &mut queues,
            &mut self.stats,
        );
        if seal_failed {
            self.stats.dave.encrypt_failures += 1;
        }
        self.report_keyframe_requests();
        self.after_media();
        sent
    }

    fn video_route_open(&self, track: VideoTrack, layer: u8) -> bool {
        self.local_ssrc(SsrcKind::Video { track, layer }).is_ok() && self.media_keyed().is_ok()
    }

    fn media_protection(&self) -> MediaProtection {
        self.protection
    }

    fn receive_only(&self) -> bool {
        self.publish.receive_only()
    }

    fn set_receive_only(
        &mut self,
        receive_only: bool,
        generation: u64,
    ) -> Result<(), PublishError> {
        if self.ended() {
            return Err(PublishError::SessionEnded);
        }
        if !self.publish.apply(receive_only, generation)? {
            return Ok(());
        }
        if receive_only {
            self.send.stop_publishing(self.now);
        } else {
            self.send.resume_publishing();
            self.report_targets();
        }
        assert!(self.send.publishing() != receive_only);
        Ok(())
    }

    fn on_dave(&mut self, input: DaveInbound<'_>, now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        if self.transported() {
            self.assert_protection();
            self.stats.dave.messages_rejected += 1;
            self.end_with_close(TransportEnd::ProtocolViolation, CLOSE_REASON_PROTECTION);
            return;
        }
        self.refresh_roster_dave_user_ids();
        let mut events = std::mem::take(&mut self.group_events);
        assert!(events.is_empty());
        let roster = std::mem::take(&mut self.roster_dave_user_ids);
        let mut job = None;
        let handled = match self.call_group.as_mut() {
            None => None,
            Some(CallGroup::Local(dave_group)) => {
                let entered = dave_group.epochs_entered();
                let accepted = dave_group.handle(input, &roster, &mut events);
                Some((accepted, dave_group.epochs_entered() - entered))
            }
            Some(CallGroup::Remote(dave_group)) => {
                job = Some(dave_group.handle(input, &roster));
                None
            }
        };
        self.roster_dave_user_ids = roster;
        self.group_events = events;
        if let Some(job) = job {
            self.push_event(SessionEvent::DaveJob { job });
            return;
        }
        if let Some((accepted, entered)) = handled {
            self.count_dave_message(accepted, entered);
        }
        self.report_group_events();
        self.release_held_keyframes();
    }

    fn on_session_description(
        &mut self,
        description: SessionDescription,
    ) -> Result<(), SessionDescriptionError> {
        if self.ended() {
            return Err(SessionDescriptionError::SessionEnded);
        }
        if description.media_session_id == 0 {
            return Err(SessionDescriptionError::InvalidMediaSessionId);
        }
        let version = description.dave_protocol_version;
        match described_version(self.protection, version) {
            DescribedVersion::Supported => {}
            DescribedVersion::Unsupported => {
                return Err(SessionDescriptionError::UnsupportedDaveVersion { version });
            }
            DescribedVersion::Downgrade => {
                self.stats.dave.messages_rejected += 1;
                self.end_with_close(TransportEnd::ProtocolViolation, CLOSE_REASON_PROTECTION);
                return Err(SessionDescriptionError::UnsupportedDaveVersion { version });
            }
        }
        match self.description {
            Some(held) if held == description => Ok(()),
            Some(_) => Err(SessionDescriptionError::Changed),
            None => {
                self.description = Some(description);
                if let Some(call_group) = self.call_group.as_mut() {
                    let (set, job) = call_group.set_call_group_id(description.media_session_id);
                    assert!(set);
                    if let Some(job) = job {
                        self.push_event(SessionEvent::DaveJob { job });
                    }
                }
                Ok(())
            }
        }
    }

    fn on_early_session_description(
        &mut self,
        description: SessionDescription,
    ) -> Result<(), SessionDescriptionError> {
        let fresh = self.description.is_none();
        self.on_session_description(description)?;
        if !fresh {
            return Ok(());
        }
        let mut events = std::mem::take(&mut self.group_events);
        assert!(events.is_empty());
        let job = self.call_group.as_mut().and_then(|call_group| {
            call_group.send_early_key_package(description.dave_protocol_version, &mut events)
        });
        self.group_events = events;
        if let Some(job) = job {
            self.push_event(SessionEvent::DaveJob { job });
        }
        self.report_group_events();
        Ok(())
    }

    fn sink_wants(&mut self, wants: &[SinkWant]) -> Result<(), SinkWantsError> {
        if self.ended() {
            return Err(SinkWantsError::SessionEnded);
        }
        if wants.len() > SINK_WANTS_SSRCS_MAX {
            return Err(SinkWantsError::TooMany);
        }
        for (index, want) in wants.iter().enumerate() {
            if want.quality > SINK_WANT_QUALITY_MAX
                || wants[..index]
                    .iter()
                    .any(|earlier| earlier.ssrc == want.ssrc)
            {
                return Err(SinkWantsError::InvalidWant);
            }
            let primary = self.config.local_ssrcs.iter().any(|assignment| {
                assignment.ssrc == want.ssrc && matches!(assignment.kind, SsrcKind::Video { .. })
            });
            if !primary {
                return Err(SinkWantsError::UnknownSsrc);
            }
        }
        self.send.set_sink_wants(wants, self.now);
        for track in [VideoTrack::Camera, VideoTrack::Screen] {
            let mut named = wants
                .iter()
                .filter(|want| self.send.video_track_of(want.ssrc) == Some(track))
                .peekable();
            if named.peek().is_none() {
                continue;
            }
            let pixels = named
                .map(|want| {
                    want.pixel_count
                        .map(|pixels| sink_top_pixels(track, want.quality, pixels))
                })
                .reduce(|left, right| left.zip(right).map(|(left, right)| left.max(right)));
            self.limits.set_sink_pixels(track, pixels.flatten());
        }
        self.report_targets();
        self.report_limits();
        Ok(())
    }

    fn set_camera_backup(&mut self, rung: Option<u8>) -> Result<(), MediaError> {
        if self.ended() {
            return Err(MediaError::SessionEnded);
        }
        self.local_ssrc(SsrcKind::Video {
            track: VideoTrack::Camera,
            layer: CAMERA_BACKUP_LAYER,
        })?;
        if let Some(rung) = rung {
            if rung >= CAMERA_BACKUP_LAYER {
                return Err(MediaError::UnassignedSource);
            }
            self.local_ssrc(SsrcKind::Video {
                track: VideoTrack::Camera,
                layer: rung,
            })?;
        }
        self.send.set_camera_backup(rung, self.now);
        self.report_targets();
        Ok(())
    }

    fn set_video_published(
        &mut self,
        track: VideoTrack,
        published: bool,
    ) -> Result<(), MediaError> {
        if self.ended() {
            return Err(MediaError::SessionEnded);
        }
        if self
            .local_ssrc(SsrcKind::Video { track, layer: 0 })
            .is_err()
        {
            return Ok(());
        }
        if published && self.publish.receive_only() {
            return Err(MediaError::ReceiveOnly);
        }
        self.send.set_video_published(track, published, self.now);
        self.report_targets();
        Ok(())
    }

    fn members_joined(&mut self, members: &[PeerConnection]) -> Result<(), RosterError> {
        for member in members {
            self.check_roster_input(*member)?;
        }
        let added: BTreeSet<&PeerConnection> = members
            .iter()
            .filter(|member| !self.roster.contains_key(member))
            .collect();
        if self.roster.len() + added.len() > ROSTER_CONNECTIONS_MAX {
            return Err(RosterError::RosterFull);
        }
        for member in members {
            if let Entry::Vacant(entry) = self.roster.entry(*member) {
                let dave_user_id = member
                    .dave_user_id()
                    .expect("check_roster_input refuses a member without an DAVE user id");
                entry.insert(RosterMember {
                    dave_user_id,
                    ssrcs: Vec::new(),
                });
            }
        }
        assert!(self.roster.len() <= ROSTER_CONNECTIONS_MAX);
        Ok(())
    }

    fn member_left(&mut self, member: PeerConnection) -> Result<(), RosterError> {
        self.check_roster_input(member)?;
        if let Some(entry) = self.roster.remove(&member) {
            let ssrcs: Vec<u32> = entry
                .ssrcs
                .iter()
                .map(|assignment| assignment.ssrc)
                .collect();
            self.forget_move_tracks(&ssrcs);
        }
        self.peer_keys.remove(&member);
        self.recv.unmap_peer(member);
        for track in [VideoTrack::Camera, VideoTrack::Screen] {
            self.decoded.remove(&(member, track));
        }
        Ok(())
    }

    fn peer_ssrcs(
        &mut self,
        member: PeerConnection,
        ssrcs: &[SsrcAssignment],
    ) -> Result<(), RosterError> {
        self.check_roster_input(member)?;
        if !is_valid_ssrc_set(ssrcs) {
            return Err(RosterError::InvalidSsrcs);
        }
        let Some(mapped) = self.roster.get_mut(&member) else {
            return Err(RosterError::UnknownMember);
        };
        mapped.ssrcs.clear();
        mapped.ssrcs.extend_from_slice(ssrcs);
        self.recv.map_peer(member, ssrcs);
        Ok(())
    }

    fn decoder_needs_keyframe(&mut self, peer: PeerConnection, track: VideoTrack, now: Micros) {
        if self.ended() {
            return;
        }
        self.advance(now);
        let mut outputs = Vec::new();
        self.recv
            .decoder_needs_keyframe(peer, track, self.now, &mut |output| outputs.push(output));
        self.take_recv_outputs(&mut outputs);
    }

    fn report_playout_delay(
        &mut self,
        peer: PeerConnection,
        stream: PlayoutStream,
        delay: Duration,
    ) {
        if self.ended() {
            return;
        }
        self.recv.report_playout_delay(peer, stream, delay);
    }

    fn report_audio_playout_target(
        &mut self,
        peer: PeerConnection,
        source: AudioSource,
        target: Duration,
        now: Micros,
    ) {
        if self.ended() {
            return;
        }
        self.advance(now);
        self.recv.report_audio_playout_target(peer, source, target);
        self.playout_target_reported();
    }

    fn replace_grants(
        &mut self,
        revision: u64,
        limits: &MediaLimits<'_>,
    ) -> Result<(), LimitsError> {
        if self.ended() {
            return Err(LimitsError::SessionEnded);
        }
        if !is_valid_limit_set(&self.config.local_ssrcs, limits) {
            return Err(LimitsError::InvalidLimits);
        }
        let switched = self.switched_limits_revision();
        let held = switched.or_else(|| {
            (self.limits.negotiated() && !self.rescuing).then(|| self.limits.revision())
        });
        if held.is_some_and(|held| revision <= held) {
            return Err(LimitsError::StaleRevision);
        }
        if switched.is_some() {
            self.take_switched_limits(revision);
        } else if self.rescuing {
            self.limits.adopt_revision(0);
        }
        self.limits.replace(revision, limits, self.now);
        self.send
            .replace_grants(limits.layers, limits.sources, self.now);
        self.send.set_audio_limits(limits.audio, self.now);
        assert!(self.limits.revision() == revision);
        self.report_targets();
        self.report_limits();
        Ok(())
    }

    fn set_audio_ceiling(&mut self, source: AudioSource, bps: u32) -> Result<(), MediaError> {
        if self.ended() {
            return Err(MediaError::SessionEnded);
        }
        if !self.send.audio_assigned(source) {
            return Err(MediaError::UnassignedSource);
        }
        let bps = bps.clamp(AUDIO_CEILING_MIN_BPS, AUDIO_CEILING_MAX_BPS);
        self.send.set_audio_ceiling(source, bps, self.now);
        self.report_targets();
        Ok(())
    }

    fn encode_limits(&self, track: VideoTrack) -> EncodeLimits {
        self.limits.encode_limits(track)
    }

    fn encoder_configured(
        &mut self,
        track: VideoTrack,
        layer: u8,
        settings: Option<EncoderSettings>,
        resize: ResizeKeyframe,
    ) -> Result<(), MediaError> {
        if self.ended() {
            return Err(MediaError::SessionEnded);
        }
        let empty = settings.is_some_and(|settings| {
            settings.width == 0 || settings.height == 0 || settings.framerate == 0
        });
        if empty {
            return Err(MediaError::InvalidFrame);
        }
        let resized = self
            .limits
            .encoder_configured(track, layer, settings)
            .ok_or(MediaError::UnassignedSource)?;
        if resized && resize == ResizeKeyframe::Request {
            self.send.request_layer_keyframe(track, layer, self.now);
            self.report_keyframe_requests();
        }
        self.report_limits();
        Ok(())
    }

    fn set_remote_video_grant(
        &mut self,
        peer: PeerConnection,
        track: VideoTrack,
        grant: Option<RemoteVideoGrant>,
    ) -> Result<(), RosterError> {
        self.check_roster_input(peer)?;
        if !self.roster.contains_key(&peer) {
            return Err(RosterError::UnknownMember);
        }
        if let Some(decoded) = self.decoded.get_mut(&(peer, track)) {
            decoded.set_grant(grant);
        } else if self.decoded.len() < DECODED_VIDEOS_MAX {
            let mut decoded = DecodedVideo::new(0);
            decoded.set_grant(grant);
            self.decoded.insert((peer, track), decoded);
        }
        self.fund_published();
        Ok(())
    }

    fn video_decoded(
        &mut self,
        peer: PeerConnection,
        track: VideoTrack,
        width: u32,
        height: u32,
        timing: DecodeTiming,
        now: Micros,
    ) -> bool {
        self.advance(now);
        let Some(decoded) = self.decoded.get_mut(&(peer, track)) else {
            return true;
        };
        decoded.sample_decoded(width, height, timing);
        let max_pixel_count = decoded.grant().map_or(0, |grant| {
            u64::from(grant.max_width) * u64::from(grant.max_height)
        });
        match decoded.decoded(width, height) {
            DecodedVerdict::Render => true,
            DecodedVerdict::Restored => {
                self.push_event(SessionEvent::RemoteVideoRestored { peer, track });
                true
            }
            DecodedVerdict::Refused => {
                assert!(max_pixel_count > 0);
                self.push_event(SessionEvent::RemoteVideoRefused {
                    peer,
                    track,
                    max_pixel_count,
                });
                false
            }
            DecodedVerdict::StillRefused => false,
        }
    }

    fn video_frames_dropped(&mut self, peer: PeerConnection, track: VideoTrack, frames: u32) {
        if let Some(decoded) = self.decoded.get_mut(&(peer, track)) {
            decoded.frames_dropped(frames);
        }
    }

    fn request_receive_reports(
        &mut self,
        ssrcs: &[u32],
        interval: Duration,
    ) -> Result<(), LimitsError> {
        if self.ended() {
            return Err(LimitsError::SessionEnded);
        }
        if ssrcs.len() > SINK_WANTS_SSRCS_MAX {
            return Err(LimitsError::InvalidLimits);
        }
        if ssrcs.is_empty() {
            self.reports = None;
            return Ok(());
        }
        let interval = interval.clamp(RECEIVE_REPORT_INTERVAL_MIN, RECEIVE_REPORT_INTERVAL_MAX);
        for decoded in self.decoded.values_mut() {
            decoded.reset_window();
        }
        self.reports = Some(ReportRequest {
            ssrcs: ssrcs.to_vec(),
            interval,
            due: deadline_after(self.now, interval),
        });
        Ok(())
    }

    fn set_qos_negotiation(&mut self, negotiation: VoiceQosNegotiation, now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        self.sink_revision = 0;
        self.sinks_paused = false;
        if !receive_budget_negotiated(negotiation) {
            self.budget_due = None;
            self.sent_budget = None;
            return;
        }
        if self.budget_due.is_none() {
            for decoded in self.decoded.values_mut() {
                decoded.take_budget_sample();
            }
            self.budget_window_start = self.now;
            self.budget_due = Some(deadline_after(self.now, RECEIVE_BUDGET_WINDOW));
        }
        self.push_budget(true);
    }

    fn set_cpu_pressure(&mut self, pressure: CpuPressure, now: Micros) {
        self.advance(now);
        self.send.set_cpu_pressure(pressure);
        self.report_audio_encoder();
        self.budget.set_cpu_pressure(pressure, self.now);
        self.push_budget(false);
    }

    fn set_downlink_estimate(&mut self, bps: Option<u64>, now: Micros) {
        self.advance(now);
        self.budget.set_downlink_estimate(bps);
        self.push_budget(false);
    }

    fn set_video_paused(&mut self, ssrc: u32, paused: bool) {
        if paused {
            self.paused_videos.insert(ssrc);
        } else {
            self.paused_videos.remove(&ssrc);
        }
    }

    fn on_media_sink_state(&mut self, state: MediaSinkState) -> Result<(), SinkStateError> {
        if self.ended() {
            return Err(SinkStateError::SessionEnded);
        }
        if self.budget_due.is_none() {
            return Err(SinkStateError::NotNegotiated);
        }
        state.validate().map_err(|_| SinkStateError::Malformed)?;
        if state.revision <= self.sink_revision {
            return Err(SinkStateError::StaleRevision);
        }
        self.sink_revision = state.revision;
        self.sinks_paused = state
            .sinks
            .iter()
            .any(|entry| entry.state == MediaSinkStateKind::Paused);
        let sinks = state
            .sinks
            .into_iter()
            .filter_map(|entry| {
                let (peer, track) = self.remote_video_of(entry.ssrc)?;
                let state = match entry.state {
                    MediaSinkStateKind::Forwarded => {
                        RemoteVideoSinkState::Forwarded { rid: entry.rid }
                    }
                    MediaSinkStateKind::Paused => RemoteVideoSinkState::Paused,
                };
                Some(RemoteVideoSink {
                    peer,
                    track,
                    ssrc: entry.ssrc,
                    state,
                })
            })
            .collect();
        self.push_event(SessionEvent::RemoteVideoSinks {
            revision: state.revision,
            sinks,
        });
        Ok(())
    }

    fn primary_slot(&self) -> PathSlot {
        self.primary_slot
    }

    fn begin_move(&mut self, offer: MoveOffer, now: Micros) -> Result<PathSlot, MoveError> {
        self.start_move(offer, now)
    }

    fn bind_move(&mut self, move_id: &str, ready: ReadyMove, now: Micros) -> Result<(), MoveError> {
        self.bind(move_id, ready, now)
    }

    fn switch_move(&mut self, switch: &MoveSwitch, now: Micros) -> Result<(), MoveError> {
        self.switch(switch, now)
    }

    fn cancel_move(&mut self, move_id: &str, now: Micros) -> Result<(), MoveError> {
        self.cancel(move_id, now)
    }

    fn set_standby(&mut self, held: bool) {
        self.standby = held;
    }

    fn on_path_connected(&mut self, slot: PathSlot, path: PathInfo, now: Micros) {
        match self.role_of(slot) {
            Some(PathRole::Primary) => self.on_early_connected(path, now),
            Some(PathRole::Moving) => self.path_connected(path, now),
            Some(PathRole::Link(_)) | None => {}
        }
    }

    fn on_path_datagram(&mut self, slot: PathSlot, bytes: &[u8], now: Micros) {
        match self.role_of(slot) {
            Some(PathRole::Primary) => self.on_datagram(bytes, now),
            Some(PathRole::Moving) => self.moving_datagram(bytes, now),
            Some(PathRole::Link(_)) | None
                if self
                    .retired
                    .as_ref()
                    .is_some_and(|retired| retired.slot == slot) =>
            {
                self.retired_datagram(bytes, now);
            }
            Some(PathRole::Link(_)) | None => {}
        }
    }

    fn on_path_control_bytes(&mut self, slot: PathSlot, chunk: &[u8], now: Micros) {
        match self.role_of(slot) {
            Some(PathRole::Primary) => self.on_control_bytes(chunk, now),
            Some(PathRole::Moving) => self.moving_control_bytes(chunk, now),
            Some(PathRole::Link(_)) | None => {}
        }
    }

    fn on_path_keyframe_stream(
        &mut self,
        slot: PathSlot,
        id: u32,
        chunk: &[u8],
        fin: bool,
        now: Micros,
    ) {
        match self.role_of(slot) {
            Some(PathRole::Primary) => self.on_keyframe_stream(id, chunk, fin, now),
            Some(PathRole::Moving) => self.moving_keyframe_stream(id, chunk, fin, now),
            Some(PathRole::Link(_)) | None => {}
        }
    }

    fn on_path_closed(&mut self, slot: PathSlot, end: TransportEnd, now: Micros) {
        match self.role_of(slot) {
            Some(PathRole::Primary) => self.on_transport_closed(end, now),
            Some(PathRole::Moving) => self.moving_closed(end, now),
            Some(PathRole::Link(_)) | None => {
                if self
                    .retired
                    .as_ref()
                    .is_some_and(|retired| retired.slot == slot)
                {
                    self.drop_retired();
                }
            }
        }
    }

    fn poll_path_transmit(&mut self, slot: PathSlot) -> Option<Transmit<'_>> {
        match self.role_of(slot) {
            Some(PathRole::Primary) => self.poll_transmit(),
            Some(PathRole::Moving) => self.poll_moving(),
            Some(PathRole::Link(_)) | None => self.poll_retired(slot),
        }
    }

    fn report_path_send_failure(&mut self, slot: PathSlot, error: SendError) {
        if slot == self.primary_slot {
            self.report_send_failure(error);
        } else {
            self.report_path_failure(slot, error);
        }
    }

    fn set_path_datagram_room(&mut self, slot: PathSlot, room: Option<usize>) {
        if slot == self.primary_slot {
            self.set_datagram_room(room);
        } else if let Some(moving) = self.moving.as_mut().filter(|moving| moving.slot == slot) {
            moving.transmits.set_host_datagram_room(room);
        }
    }

    fn set_path_write_backlog(&mut self, slot: PathSlot, oldest: Duration) {
        let Some(role) = self.role_of(slot) else {
            return;
        };
        let rtt = match role {
            PathRole::Primary => self.primary_rtt,
            PathRole::Moving => self.moving.as_ref().and_then(|moving| moving.rtt),
            PathRole::Link(_) => None,
        };
        self.send.on_write_backlog(role, oldest, rtt, self.now);
    }

    fn set_path_rtt(&mut self, slot: PathSlot, rtt: Duration) {
        if self.ended() {
            return;
        }
        self.host_path_rtt = true;
        self.set_rtt(slot, rtt);
    }

    fn path_pacing_bps(&mut self, slot: PathSlot) -> Option<u32> {
        if self.ended() || self.connected_capabilities().is_none() {
            return None;
        }
        let role = self.role_of(slot)?;
        self.send.pacing_bps(role, self.now)
    }

    fn on_path_ecn(&mut self, slot: PathSlot, ecn: EcnCounts) {
        if self.ended() || self.connected_capabilities().is_none() {
            return;
        }
        if let Some(role) = self.role_of(slot) {
            self.send.on_ecn(role, ecn, self.now);
        }
    }
}
