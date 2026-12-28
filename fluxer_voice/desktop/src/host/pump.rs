// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap, HashSet, VecDeque};
use std::net::SocketAddr;
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{Duration, Instant};

use fluxer_voice_client_core::dsp::{self, CaptureChain, CaptureConfig, Frame10ms};
use fluxer_voice_client_core::migrate::PathSlot;
use fluxer_voice_client_core::playout::{
    DECODER_COMPLEXITY_DESKTOP, PlayoutStreamConfig, SpeakingEdge,
};
use fluxer_voice_client_core::qoe::AudioPlayoutStats;
use fluxer_voice_client_core::session::direct::{DirectInput, DirectOutput};
use fluxer_voice_client_core::transport::driver::{EarlyOutcome, MoveDial, OPUS_PACKET_BYTES_MAX};
use fluxer_voice_client_core::transport::quinn::QuinnTarget;
pub use fluxer_voice_client_core::voice::audio_level_dbov;
use fluxer_voice_client_core::voice::{GateMode, MicGate as VoiceSendGate, OpusSettings};
use fluxer_voice_client_core::{
    self as core, ClientConfig, IdentityHandle, LocalMember, MediaSession, MediaTrack, Micros,
    SessionEvent, TransportEnd, VoiceFrame,
};
use fluxer_voice_dave::identity::{DAVE_PRIVATE_KEY_BYTES, validate_static_client_session_id};
use fluxer_voice_dave::sys::safe::{SignatureKey, max_supported_protocol_version};

mod moving;
mod slots;

use self::slots::{SlotClaim, claim_slot};
use super::audio::{
    AudioDevices, AudioFailure, AudioProcessing, DEVICE_FRAMES_PER_TICK_MAX, DeviceChoice,
    streams_choice,
};
use super::capture::{CaptureControl, CaptureShared, CaptureThread, DeviceFrame, FrameWaker};
use super::convert::{self, InputError};
use super::pressure::{PRESSURE_SAMPLE_INTERVAL_US, PressureProbe, send_pressure_steps};
use super::protocol::{
    AddressFamily, AudioDeviceDirection, Boxed, Bytes, ConnectRequest, DisconnectReason,
    EarlyConnectRequest, EncodedVideoMeta, EngineStats, ErrorType, Id64, IdentityPersistence,
    InputChannelSelection, LocalLayerGrant, MediaMilestone, MicGate, NsMode, ParticipantKey,
    PersistentPublicKey, PlayoutStats, PreviewColorSpace, PreviewSurfacePlane, PreviewVisibleRect,
    PumpCommand, PumpEvent, ScreenCaptureNotice, ScreenCursor, ScreenStartError, SecretBytes,
    StreamsOutputMode, VideoCodecName, VideoCodecs, VideoEncoding, VideoTrack, VoiceProcessingMode,
    WarningOperation,
};
use super::ring::Ring;
use super::screen::{
    HardwareFirst, PlatformCapture, SCREEN_LAYER, ScreenNotice, ScreenRequest, ScreenSession,
    ScreenShared, discard_export,
};
use crate::audio::enhanced::{
    EnhancedAvailability, EnhancedStage, EnhancedStatus, NoiseControl, StageSpawner,
    enhanced_noise_availability, noise_diagnostics,
};
use crate::audio::io::{
    EchoCanceller, INPUT_GAIN_MAX, InputChannels, REMOTE_PLAYOUT_STREAMS_MAX, RemotePacket,
    RemotePlayoutStats, f32_to_i16, input_gain_q12_from_volume, validate_device_id,
};
use crate::audio::opus::SAMPLES_PER_CHANNEL_20MS;
use crate::audio::reference::CaptureInput;
use crate::capture::events::CaptureCondition;
use crate::capture::linux::policy::RestoreToken;
use crate::preview::snapshot::{SnapshotOutcome, SnapshotRequest};
use crate::preview::surface::{SurfaceExport, SurfacePixelFormat};
use crate::screen_audio::{
    OpusScreenAudioEncoders, SCREEN_AUDIO_CHUNKS_QUEUED_MAX, ScreenAudioEncode,
    ScreenAudioEncoders, ScreenAudioPacket, ScreenAudioPcm,
};
use crate::stats::{self, HostCounters};
use crate::video::encode::EncoderMode;
use crate::video::format::MAX_SCREEN_FRAME_RATE;
use crate::video::lease::{ColorMatrix, ColorMetadata, ColorPrimaries, ColorRange, ColorTransfer};

pub const PACKET_PRIORITY_DEFAULT: bool = true;
pub const COMMANDS_QUEUED_MAX: usize = 1_024;
pub const ENCODED_VIDEO_QUEUED_MAX: usize = 64;
pub const ENCODED_VIDEO_BYTES_MAX: usize = 16 * 1024 * 1024;
pub const REMOTE_AUDIO_PLAYOUTS_MAX: usize = 2_048;
pub const REMOTE_AUDIO_PENDING_FRAMES_MAX: usize = 16;
const SPENT_FRAMES_MAX: usize = 8;
const REMOTE_AUDIO_GAIN_MAX: f64 = 8.0;
const OPUS_STEREO_FLAG: u8 = 0x04;
pub const REMOTE_VIDEO_SURFACES_MAX: usize = 4_096;
pub const DIRECT_INPUTS_QUEUED_MAX: usize = 256;
pub const DIRECT_MEDIA_SUPPORTED: bool = true;
pub const REMOTE_VIDEO_SURFACES_PER_TARGET_MAX: usize = 32;
pub const DAVE_IDENTITY: IdentityHandle = IdentityHandle(1);
pub const DAVE_PERSISTENT_KEY_VERSION: u32 = 2;
const SCREEN_AUDIO_PACKET_FRAMES: u64 = SAMPLES_PER_CHANNEL_20MS as u64;
const NOT_CONNECTED: &str = "media session is not connected";
const NOT_DESCRIBED: &str = "dave control before the session description";
const SCREEN_DESTROYED: &str = "the native voice engine is shutting down";
const SCREEN_RECEIVE_ONLY: &str = "the voice session is receive-only";
const PARENT_WINDOW_INVALID: &str =
    "the portal parent window is not lowercase hex of at most 8 bytes";
const SCREEN_SESSION_STOP_WAIT: Duration = Duration::from_secs(5);
pub const MIC_TEST_LEVEL_FRAMES: usize = 5;
pub const MIC_TEST_MONITOR_DELAY_MS_MAX: u32 = 2_000;
pub const MIC_TEST_MONITOR_GAIN_MAX: f64 = 4.0;
const MIC_TEST_BITRATE_BPS: u32 = 64_000;
const MIC_TEST_MONITOR_FRAME_SAMPLES_MAX: usize = dsp::FRAME_SAMPLES * 2;
const CAPTURE_FRAME_MS: u32 = 10;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct Census {
    pub tracks: usize,
    pub threads: usize,
    pub timers: usize,
}

impl Census {
    #[must_use]
    pub fn is_empty(&self) -> bool {
        *self == Self::default()
    }
}

pub trait EventSink: Send {
    fn post(&mut self, event: PumpEvent) -> bool;

    fn flush(&mut self) {}
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MicEncoderConfig {
    pub bitrate_bps: u32,
    pub channels: u16,
    pub processing_mode: VoiceProcessingMode,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[error("microphone encode failed")]
pub struct MicEncodeError;

pub trait MicEncoder: Send {
    fn encode(
        &mut self,
        pcm: &[f32],
        packet: &mut [u8; OPUS_PACKET_BYTES_MAX],
    ) -> Result<Option<usize>, MicEncodeError>;

    fn set_bitrate(&mut self, bps: u32);

    fn set_ceiling(&mut self, bps: u32);

    fn apply(&mut self, settings: OpusSettings);

    fn reset(&mut self);
}

pub trait MicEncoders: Send {
    fn create(&mut self, config: MicEncoderConfig) -> Option<Box<dyn MicEncoder>>;
}

pub trait ScreenSpawner: Send {
    fn spawn(
        &mut self,
        request: ScreenRequest,
        portal_parent: Vec<u8>,
        waker: Option<FrameWaker>,
    ) -> std::io::Result<ScreenSession>;
}

pub struct NativeScreens;

impl ScreenSpawner for NativeScreens {
    fn spawn(
        &mut self,
        request: ScreenRequest,
        portal_parent: Vec<u8>,
        waker: Option<FrameWaker>,
    ) -> std::io::Result<ScreenSession> {
        ScreenSession::spawn::<PlatformCapture>(
            request,
            portal_parent,
            Box::new(HardwareFirst::default()),
            waker,
        )
    }
}

pub enum HostInput {
    Command(Box<PumpCommand>),
    Unsupported {
        command: String,
        generation: Option<i64>,
    },
}

pub struct EncodedVideo {
    pub meta: EncodedVideoMeta,
    pub data: Vec<u8>,
}

pub struct PumpInputs {
    pub commands: Ring<HostInput>,
    pub video: Ring<EncodedVideo>,
    pub screen_audio: Ring<ScreenAudioPcm>,
    video_refused: AtomicU64,
}

impl PumpInputs {
    #[must_use]
    pub fn new() -> Self {
        Self {
            commands: Ring::new(COMMANDS_QUEUED_MAX),
            video: Ring::new(ENCODED_VIDEO_QUEUED_MAX),
            screen_audio: Ring::new(SCREEN_AUDIO_CHUNKS_QUEUED_MAX),
            video_refused: AtomicU64::new(0),
        }
    }

    pub fn push_video(&self, video: EncodedVideo) -> bool {
        let accepted = self.video.push(video);
        if !accepted {
            self.refuse_video();
        }
        accepted
    }

    pub fn refuse_video(&self) {
        self.video_refused.fetch_add(1, Ordering::Relaxed);
    }

    #[must_use]
    pub fn video_refused(&self) -> u64 {
        self.video_refused.load(Ordering::Relaxed)
    }
}

impl Default for PumpInputs {
    fn default() -> Self {
        Self::new()
    }
}

#[must_use]
pub fn encoded_video_fits(len: usize) -> bool {
    (1..=ENCODED_VIDEO_BYTES_MAX).contains(&len)
}

pub struct ConnectPlan {
    pub target: QuinnTarget,
    pub config: ClientConfig,
    pub key: Option<SignatureKey>,
}

pub struct EarlyPlan {
    pub target: QuinnTarget,
    pub setup: zeroize::Zeroizing<Vec<u8>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Connection {
    Idle,
    Planned,
    Connecting,
    Connected,
}

struct Microphone {
    generation: i64,
    channels: u16,
    capture: CaptureThread,
    encoder: Option<Box<dyn MicEncoder>>,
    encoder_config: MicEncoderConfig,
    target_bitrate_bps: Option<u32>,
    speaking: bool,
    live: bool,
    resumed: bool,
    second_half: bool,
    gate: VoiceSendGate,
    pcm: [f32; 2 * dsp::FRAME_SAMPLES],
    level_sum_squares: f64,
    level_samples: usize,
    capture_errors_seen: u64,
    noise_failure_reported: Option<Arc<EnhancedStatus>>,
}

#[derive(Debug, Clone, Copy)]
struct MicTestCapture {
    channels: u16,
    apm: dsp::ApmConfig,
    noise_mode: NsMode,
    vad: dsp::VadThresholds,
}

struct MicTest {
    generation: i64,
    capture: MicTestCapture,
    owns_microphone: bool,
    monitor: bool,
    monitor_gain: f32,
    delay_frames: usize,
    delayed: VecDeque<Vec<i16>>,
    spare: Vec<Vec<i16>>,
    level_sum_squares: f64,
    level_samples: usize,
    level_frames: usize,
}

impl MicTest {
    fn new(
        generation: i64,
        capture: MicTestCapture,
        monitor: bool,
        monitor_gain: f64,
        monitor_delay_ms: u32,
    ) -> Self {
        let delay_ms = monitor_delay_ms.min(MIC_TEST_MONITOR_DELAY_MS_MAX);
        let delay_frames = usize::try_from(delay_ms / CAPTURE_FRAME_MS).unwrap_or(0);
        let mut test = Self {
            generation,
            capture,
            owns_microphone: false,
            monitor: false,
            monitor_gain: 1.0,
            delay_frames,
            delayed: VecDeque::with_capacity(delay_frames + 1),
            spare: (0..=delay_frames)
                .map(|_| Vec::with_capacity(MIC_TEST_MONITOR_FRAME_SAMPLES_MAX))
                .collect(),
            level_sum_squares: 0.0,
            level_samples: 0,
            level_frames: 0,
        };
        test.set_monitor(monitor, monitor_gain);
        test
    }

    fn set_monitor(&mut self, monitor: bool, monitor_gain: f64) {
        let gain = if monitor_gain.is_finite() {
            monitor_gain.clamp(0.0, MIC_TEST_MONITOR_GAIN_MAX)
        } else {
            1.0
        };
        self.monitor = monitor && gain > 0.0;
        self.monitor_gain = gain as f32;
        if !self.monitor {
            self.spare.extend(self.delayed.drain(..));
        }
    }

    fn observe(&mut self, frame: &Frame10ms, audio: &mut dyn AudioDevices) -> Option<f64> {
        let pcm = frame.pcm();
        for &sample in pcm {
            let sample = f64::from(sample);
            self.level_sum_squares += if sample.is_nan() {
                0.0
            } else {
                (sample * sample).min(1.0)
            };
        }
        self.level_samples += pcm.len();
        self.level_frames += 1;
        if self.monitor {
            self.monitor_frame(frame, audio);
        }
        if self.level_frames < MIC_TEST_LEVEL_FRAMES {
            return None;
        }
        let rms = if self.level_samples == 0 {
            0.0
        } else {
            (self.level_sum_squares / self.level_samples as f64).sqrt()
        };
        self.level_sum_squares = 0.0;
        self.level_samples = 0;
        self.level_frames = 0;
        Some(rms)
    }

    fn monitor_frame(&mut self, frame: &Frame10ms, audio: &mut dyn AudioDevices) {
        let Ok(channels) = u8::try_from(frame.channels()) else {
            return;
        };
        if !(1..=2).contains(&channels) {
            return;
        }
        let mut samples = self.spare.pop().unwrap_or_default();
        samples.clear();
        let gain = self.monitor_gain;
        samples.extend(frame.pcm().iter().map(|&sample| f32_to_i16(sample * gain)));
        self.delayed.push_back(samples);
        while self.delayed.len() > self.delay_frames {
            let Some(due) = self.delayed.pop_front() else {
                break;
            };
            if due.len().is_multiple_of(usize::from(channels)) {
                let _ = audio.push_local(channels, &due);
            }
            self.spare.push(due);
        }
    }
}

struct ScreenAudio {
    generation: i64,
    encoder: Box<dyn ScreenAudioEncode>,
    encode_warned: bool,
}

type RemoteAudioKey = (ParticipantKey, core::AudioSource);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct RemoteAudioDelay {
    target: Duration,
    playout: Duration,
}

struct RemoteAudioStream {
    stream: u32,
    retired: Option<u32>,
    channels: u16,
    last_frame: Micros,
    reported: bool,
    row: AudioPlayoutStats,
    base: AudioPlayoutStats,
    retired_from: AudioPlayoutStats,
    target: Option<Duration>,
}

impl RemoteAudioStream {
    fn counters(&self) -> Option<AudioPlayoutStats> {
        self.reported.then(|| continued(&self.base, &self.row))
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
struct RemoteMix {
    gain: f32,
    pan: f32,
}

impl Default for RemoteMix {
    fn default() -> Self {
        Self {
            gain: 1.0,
            pan: 0.0,
        }
    }
}

struct PendingRemoteAudio {
    timestamp: u32,
    marker: bool,
    voice_activity: Option<bool>,
    arrival: Micros,
    opus: Vec<u8>,
}

fn continued(base: &AudioPlayoutStats, row: &AudioPlayoutStats) -> AudioPlayoutStats {
    AudioPlayoutStats {
        emitted_samples: base.emitted_samples.saturating_add(row.emitted_samples),
        concealed_samples: base.concealed_samples.saturating_add(row.concealed_samples),
        silent_concealed_samples: base
            .silent_concealed_samples
            .saturating_add(row.silent_concealed_samples),
        concealment_events: base
            .concealment_events
            .saturating_add(row.concealment_events),
        inserted_samples_for_deceleration: base
            .inserted_samples_for_deceleration
            .saturating_add(row.inserted_samples_for_deceleration),
        removed_samples_for_acceleration: base
            .removed_samples_for_acceleration
            .saturating_add(row.removed_samples_for_acceleration),
        interruptions: base.interruptions.saturating_add(row.interruptions),
        interruption_micros: base
            .interruption_micros
            .saturating_add(row.interruption_micros),
        jitter_buffer_emitted_samples: base
            .jitter_buffer_emitted_samples
            .saturating_add(row.jitter_buffer_emitted_samples),
        jitter_buffer_delay_micros: base
            .jitter_buffer_delay_micros
            .saturating_add(row.jitter_buffer_delay_micros),
        jitter_buffer_target_micros: base
            .jitter_buffer_target_micros
            .saturating_add(row.jitter_buffer_target_micros),
        jitter_buffer_minimum_micros: base
            .jitter_buffer_minimum_micros
            .saturating_add(row.jitter_buffer_minimum_micros),
    }
}

fn opus_channels(opus: &[u8]) -> u16 {
    if opus.first().is_some_and(|toc| toc & OPUS_STEREO_FLAG != 0) {
        2
    } else {
        1
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
struct VideoPublication {
    generation: i64,
    encoding: VideoEncoding,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct ScreenGrant {
    max_bitrate_bps: u32,
    max_framerate: u32,
}

struct ScreenStart {
    source_id: String,
    fps: u32,
    max_bitrate: u32,
    codecs: Vec<VideoCodecName>,
    max_size: Option<(u32, u32)>,
    portal_parent: Vec<u8>,
    restore_token: Option<RestoreToken>,
    cursor: ScreenCursor,
    encoder_mode: EncoderMode,
}

struct ScreenShare {
    generation: i64,
    start: ScreenStart,
    encoding: Option<VideoEncoding>,
    session: ScreenSession,
    requested: Option<ScreenRequest>,
    reported: Option<core::EncoderSettings>,
}

pub struct Pump {
    inputs: Arc<PumpInputs>,
    sink: Box<dyn EventSink>,
    encoders: Box<dyn MicEncoders>,
    audio: Box<dyn AudioDevices>,
    audio_running: bool,
    device_frame: Box<DeviceFrame>,
    connection: Connection,
    session_opened: bool,
    described: bool,
    milestones: u16,
    plan: Option<ConnectPlan>,
    early: Option<EarlyPlan>,
    early_milestones: u8,
    destroyed: bool,
    microphone: Option<Microphone>,
    microphone_fault: Option<(WarningOperation, Option<u64>)>,
    mic_test: Option<MicTest>,
    mic_gate: MicGate,
    noise_mode: dsp::NsMode,
    noise_generation: i64,
    fallback_reported: Option<(i64, bool)>,
    noise_spawner: StageSpawner,
    enhanced_availability: fn() -> EnhancedAvailability,
    enhanced_reported: Option<EnhancedAvailability>,
    apm: dsp::ApmConfig,
    vad: dsp::VadThresholds,
    echo_canceller: EchoCanceller,
    capture_os_effects: bool,
    self_deaf: bool,
    video_codecs: VideoCodecs,
    camera: Option<VideoPublication>,
    camera_backup: Option<u8>,
    camera_backup_synced: bool,
    video_published_told: [bool; 2],
    receive_only: bool,
    publish_generation: u64,
    receive_only_synced: bool,
    screen_audio: Option<ScreenAudio>,
    screen_audio_encoders: Box<dyn ScreenAudioEncoders>,
    screen: Option<ScreenShare>,
    retiring_screens: Vec<Arc<ScreenShared>>,
    screen_publication: Option<VideoPublication>,
    screen_grant: Option<ScreenGrant>,
    screen_grants: Vec<LocalLayerGrant>,
    screen_limits: Option<core::EncodeLimits>,
    mic_ceiling: Option<u32>,
    mic_ceiling_synced: bool,
    screens: Box<dyn ScreenSpawner>,
    screen_audio_muted: bool,
    playouts: HashSet<RemoteAudioKey>,
    remote_audio: HashMap<RemoteAudioKey, RemoteAudioStream>,
    remote_streams: HashMap<u32, RemoteAudioKey>,
    playout_holders: BTreeMap<u32, RemoteAudioKey>,
    unremoved_streams: VecDeque<u32>,
    remote_audio_pending: HashMap<RemoteAudioKey, VecDeque<PendingRemoteAudio>>,
    spent_frames: Vec<Vec<u8>>,
    remote_mixes: HashMap<RemoteAudioKey, RemoteMix>,
    remote_lip_sync: HashMap<RemoteAudioKey, Duration>,
    jitter_floor: Duration,
    remote_edges: Vec<SpeakingEdge>,
    remote_stats: Vec<RemotePlayoutStats>,
    remote_audio_delays: HashMap<RemoteAudioKey, RemoteAudioDelay>,
    remote_video_delays: HashMap<(ParticipantKey, core::VideoTrack), Duration>,
    playout_delays_due: bool,
    next_remote_stream: u32,
    surfaces: HashMap<i64, (ParticipantKey, core::VideoTrack)>,
    capture_stats: Option<dsp::CaptureStats>,
    counters: HostCounters,
    screen_video_dropped: u64,
    screen_ring_dropped: u64,
    screen_encoder_dropped: u64,
    packet: Box<[u8; OPUS_PACKET_BYTES_MAX]>,
    frames_ready: Option<FrameWaker>,
    preview_endpoint: Option<String>,
    preview_enabled: bool,
    move_dial: Option<MoveDial>,
    direct_inputs: VecDeque<DirectInput>,
    standby: Option<moving::Standby>,
    rescue_slot: Option<PathSlot>,
    packet_priority: bool,
    pressure: Option<Box<dyn PressureProbe>>,
    pressure_due: Micros,
    pressure_level: core::CpuPressure,
    pressure_synced: bool,
    power_saving: bool,
    room_dtx: bool,
    session_dtx: bool,
    opus_settings: OpusSettings,
}

impl Pump {
    #[must_use]
    pub fn new(
        inputs: Arc<PumpInputs>,
        sink: Box<dyn EventSink>,
        encoders: Box<dyn MicEncoders>,
        audio: Box<dyn AudioDevices>,
    ) -> Self {
        Self {
            inputs,
            sink,
            encoders,
            audio,
            audio_running: false,
            device_frame: Box::new(DeviceFrame::new()),
            connection: Connection::Idle,
            session_opened: false,
            described: false,
            milestones: 0,
            plan: None,
            early: None,
            early_milestones: 0,
            destroyed: false,
            microphone: None,
            microphone_fault: None,
            mic_test: None,
            mic_gate: MicGate {
                published: false,
                self_muted: true,
                speaking_intent: false,
                push_to_talk: None,
            },
            noise_mode: dsp::NsMode::Off,
            noise_generation: 0,
            fallback_reported: None,
            noise_spawner: EnhancedStage::spawn,
            enhanced_availability: enhanced_noise_availability,
            enhanced_reported: None,
            apm: dsp::ApmConfig::default(),
            vad: dsp::VadThresholds::default(),
            echo_canceller: EchoCanceller::default(),
            capture_os_effects: false,
            self_deaf: false,
            video_codecs: VideoCodecs {
                generation: 0,
                camera: VideoCodecName::Vp8,
                screen: VideoCodecName::Vp8,
                backup: None,
            },
            camera: None,
            camera_backup: None,
            camera_backup_synced: true,
            video_published_told: [false; 2],
            receive_only: false,
            publish_generation: 0,
            receive_only_synced: true,
            screen: None,
            retiring_screens: Vec::new(),
            screen_publication: None,
            screen_grant: None,
            screen_grants: Vec::new(),
            screen_limits: None,
            mic_ceiling: None,
            mic_ceiling_synced: true,
            screens: Box::new(NativeScreens),
            screen_audio: None,
            screen_audio_encoders: Box::new(OpusScreenAudioEncoders),
            screen_audio_muted: false,
            playouts: HashSet::new(),
            remote_audio: HashMap::new(),
            remote_streams: HashMap::new(),
            playout_holders: BTreeMap::new(),
            unremoved_streams: VecDeque::with_capacity(REMOTE_PLAYOUT_STREAMS_MAX),
            remote_audio_pending: HashMap::new(),
            spent_frames: Vec::with_capacity(SPENT_FRAMES_MAX),
            remote_mixes: HashMap::new(),
            remote_lip_sync: HashMap::new(),
            jitter_floor: Duration::ZERO,
            remote_edges: Vec::with_capacity(REMOTE_PLAYOUT_STREAMS_MAX * 2),
            remote_stats: Vec::with_capacity(REMOTE_PLAYOUT_STREAMS_MAX * 2),
            remote_audio_delays: HashMap::new(),
            remote_video_delays: HashMap::new(),
            playout_delays_due: false,
            next_remote_stream: 0,
            surfaces: HashMap::new(),
            capture_stats: None,
            counters: HostCounters::default(),
            screen_video_dropped: 0,
            screen_ring_dropped: 0,
            screen_encoder_dropped: 0,
            packet: Box::new([0; OPUS_PACKET_BYTES_MAX]),
            frames_ready: None,
            preview_endpoint: None,
            preview_enabled: false,
            move_dial: None,
            direct_inputs: VecDeque::new(),
            standby: None,
            packet_priority: PACKET_PRIORITY_DEFAULT,
            rescue_slot: None,
            pressure: None,
            pressure_due: Micros::ZERO,
            pressure_level: core::CpuPressure::Nominal,
            pressure_synced: true,
            power_saving: false,
            room_dtx: false,
            session_dtx: false,
            opus_settings: OpusSettings::default(),
        }
    }

    #[must_use]
    pub fn with_pressure(mut self, probe: Box<dyn PressureProbe>) -> Self {
        self.pressure = Some(probe);
        self
    }

    #[must_use]
    pub fn with_frame_waker(mut self, frames_ready: FrameWaker) -> Self {
        self.frames_ready = Some(frames_ready);
        self
    }

    #[must_use]
    pub fn with_noise_spawner(mut self, spawn: StageSpawner) -> Self {
        self.noise_spawner = spawn;
        self
    }

    #[must_use]
    pub fn with_enhanced_availability(
        mut self,
        availability: fn() -> EnhancedAvailability,
    ) -> Self {
        self.enhanced_availability = availability;
        self
    }

    #[must_use]
    pub fn with_screens(mut self, screens: Box<dyn ScreenSpawner>) -> Self {
        self.screens = screens;
        self
    }

    #[must_use]
    pub fn with_screen_audio_encoders(mut self, encoders: Box<dyn ScreenAudioEncoders>) -> Self {
        self.screen_audio_encoders = encoders;
        self
    }

    #[must_use]
    pub fn census(&self) -> Census {
        let tracks = usize::from(self.microphone.is_some())
            + usize::from(self.camera.is_some())
            + usize::from(self.screen.is_some())
            + usize::from(self.screen_publication.is_some())
            + usize::from(self.screen_audio.is_some())
            + self.playouts.len()
            + self.surfaces.len();
        Census {
            tracks,
            threads: self.microphone.as_ref().map_or(0, |microphone| {
                1 + usize::from(
                    microphone
                        .capture
                        .shared()
                        .enhanced()
                        .is_some_and(|status| status.worker_alive()),
                )
            }) + usize::from(self.screen.is_some())
                + self.audio.threads(),
            timers: usize::from(matches!(
                self.connection,
                Connection::Connecting | Connection::Connected
            )),
        }
    }

    #[must_use]
    pub fn destroyed(&self) -> bool {
        self.destroyed
    }

    #[must_use]
    pub fn video_codecs(&self) -> VideoCodecs {
        self.video_codecs
    }

    #[must_use]
    pub fn capture_input(&self) -> Option<Arc<CaptureShared>> {
        self.microphone
            .as_ref()
            .map(|microphone| Arc::clone(microphone.capture.shared()))
    }

    pub fn take_early(&mut self) -> Option<EarlyPlan> {
        self.early.take()
    }

    pub fn early_dialled(&mut self) {
        self.early_milestone(MediaMilestone::EarlyDialled);
    }

    pub fn early_outcome(&mut self, outcome: EarlyOutcome) {
        let milestone = match outcome {
            EarlyOutcome::Adopted => MediaMilestone::EarlyAdopted,
            EarlyOutcome::Mismatched | EarlyOutcome::DialFailed | EarlyOutcome::Refused => {
                MediaMilestone::EarlyRefused
            }
        };
        self.early_milestone(milestone);
    }

    fn early_milestone(&mut self, milestone: MediaMilestone) {
        let bit = 1_u8 << (milestone as u8 - MediaMilestone::EarlyDialled as u8);
        if self.destroyed || self.early_milestones & bit != 0 {
            return;
        }
        self.early_milestones |= bit;
        self.post(PumpEvent::MediaMilestone {
            milestone,
            family: None,
        });
    }

    fn early_connect(&mut self, request: &EarlyConnectRequest, has_session: bool) {
        if has_session || self.connection != Connection::Idle || self.early.is_some() {
            return;
        }
        let packet_priority = request.packet_priority.unwrap_or(PACKET_PRIORITY_DEFAULT);
        let Ok(target) = convert::quinn_target(
            &request.quic_url,
            &request.quic_tls_authentication,
            packet_priority,
        ) else {
            return;
        };
        let Ok(setup) = convert::early_client_setup(&request.binding, &request.voice_token) else {
            return;
        };
        self.packet_priority = packet_priority;
        self.early_milestones = 0;
        self.early = Some(EarlyPlan { target, setup });
    }

    pub fn take_connect(&mut self) -> Option<ConnectPlan> {
        let plan = self.plan.take()?;
        self.connection = Connection::Connecting;
        self.session_opened = false;
        self.described = false;
        self.milestones = 0;
        Some(plan)
    }

    pub fn tick<S: MediaSession + ?Sized>(
        &mut self,
        mut session: Option<&mut S>,
        now: Micros,
    ) -> bool {
        if session.is_some() && self.connection == Connection::Connecting && !self.session_opened {
            self.session_opened = true;
            self.post(PumpEvent::SessionOpened);
            self.post(PumpEvent::DirectSupported {
                supported: DIRECT_MEDIA_SUPPORTED,
            });
        }
        if let Some(session) = session.as_deref_mut() {
            for frame in self.spent_frames.drain(..) {
                session.recycle_frame(frame);
            }
        }
        while let Some(input) = self.inputs.commands.pop() {
            match input {
                HostInput::Command(command) => {
                    self.apply(*command, session.as_deref_mut(), now);
                }
                HostInput::Unsupported {
                    command,
                    generation,
                } => self.post(PumpEvent::Unsupported {
                    command,
                    generation,
                }),
            }
        }
        self.sync_receive_only(session.as_deref_mut());
        self.sync_video_published(session.as_deref_mut());
        self.sync_camera_backup(session.as_deref_mut());
        self.sync_mic_ceiling(session.as_deref_mut());
        self.sync_cpu_pressure(session.as_deref_mut(), now);
        self.sync_audio_dtx(session.as_deref_mut(), now);
        while let Some(video) = self.inputs.video.pop() {
            self.push_video(video, session.as_deref_mut(), now);
        }
        let screen_audio = self.take_screen_audio(session.as_deref_mut(), now);
        self.drain_screen(session.as_deref_mut(), now);
        self.retire_screens();
        self.report_screen_encoder(session.as_deref_mut());
        self.poll_audio();
        self.report_playout_delays(session.as_deref_mut(), now);
        let audio = self.take_microphone(session, now);
        self.take_capture_stats();
        self.report_noise_failure();
        self.report_noise_fallback();
        self.report_enhanced_availability();
        self.sink.flush();
        audio || screen_audio || self.audio_running
    }

    pub fn destroy<S: MediaSession + ?Sized>(&mut self, session: Option<&mut S>, now: Micros) {
        self.apply(PumpCommand::Destroy, session, now);
    }

    pub fn on_session_event(&mut self, event: SessionEvent) {
        match event {
            SessionEvent::Connected { .. } => {
                self.connection = Connection::Connected;
                self.post(PumpEvent::Connected);
            }
            SessionEvent::Ended(end) => self.connection_ended(Some(end)),
            SessionEvent::AudioFrame {
                peer,
                source,
                timestamp,
                marker,
                voice_activity,
                arrival,
                opus,
            } => self.remote_audio_frame(
                (convert::participant_key(peer), source),
                PendingRemoteAudio {
                    timestamp,
                    marker,
                    voice_activity,
                    arrival,
                    opus,
                },
            ),
            SessionEvent::JitterFloor(floor) => self.set_jitter_floor(floor),
            SessionEvent::VideoAccessUnit {
                peer,
                track,
                codec,
                data,
                keyframe,
                rtp_timestamp,
            } => {
                if keyframe {
                    self.reach_milestone(MediaMilestone::FirstVideoKeyframe, None);
                }
                let key = convert::participant_key(peer);
                if self.video_watched(&key, track) {
                    self.post(PumpEvent::RemoteVideoAccessUnit {
                        key,
                        track: convert::wire_video_track(track),
                        codec: u32::from(codec as u8),
                        data: Bytes(data),
                        keyframe,
                        rtp_timestamp,
                    });
                }
            }
            SessionEvent::PlayoutDelay {
                peer,
                track,
                audio,
                video,
            } => self.playout_delay(convert::participant_key(peer), track, audio, video),
            SessionEvent::TargetBitrate { track, bps } => self.target_bitrate(track, bps),
            SessionEvent::AudioEncoder(settings) => self.apply_opus_settings(settings),
            SessionEvent::LimitsAck(ack) => self.post(PumpEvent::MediaLimitsAck {
                revision: i64::try_from(ack.revision).unwrap_or(i64::MAX),
                applied: ack.applied,
                layers: ack.layers.iter().map(convert::wire_ack_layer).collect(),
            }),
            SessionEvent::EncodeLimits { track, limits } => self.encode_limits(track, limits),
            SessionEvent::RemoteVideoRefused {
                peer,
                track,
                max_pixel_count,
            } => self.post(PumpEvent::RemoteVideoRefused {
                key: convert::participant_key(peer),
                track: convert::wire_video_track(track),
                max_pixel_count: max_pixel_count as f64,
            }),
            SessionEvent::RemoteVideoRestored { peer, track } => {
                self.post(PumpEvent::RemoteVideoRestored {
                    key: convert::participant_key(peer),
                    track: convert::wire_video_track(track),
                });
            }
            SessionEvent::Move(event) => self.on_move_event(event),
            SessionEvent::ReceiveReports(reports) => self.post(PumpEvent::ReceiveReports {
                reports: reports.iter().map(convert::wire_receive_report).collect(),
            }),
            SessionEvent::ReceiveBudget(budget) => self.post(PumpEvent::ReceiveBudget {
                budget: convert::wire_receive_budget(&budget),
            }),
            SessionEvent::RemoteVideoSinks { revision, sinks } => {
                self.post(PumpEvent::RemoteVideoSinks {
                    revision: revision as f64,
                    sinks: sinks.iter().map(convert::wire_remote_video_sink).collect(),
                });
            }
            SessionEvent::KeyframeRequest { track, layer } => match track {
                core::VideoTrack::Camera if self.camera.is_some() => {
                    self.post(PumpEvent::LocalVideoKeyframeRequest {
                        track: VideoTrack::Camera,
                        layer: u32::from(layer),
                    });
                }
                core::VideoTrack::Screen if self.screen_publication.is_some() => {
                    self.post(PumpEvent::LocalVideoKeyframeRequest {
                        track: VideoTrack::Screen,
                        layer: u32::from(layer),
                    });
                }
                core::VideoTrack::Screen => {
                    if let Some(screen) = &self.screen {
                        screen.session.request_keyframe();
                    }
                }
                core::VideoTrack::Camera => {}
            },
            SessionEvent::DaveOutbound { message } => {
                if let Some(message) = convert::dave_outbound(message) {
                    self.post(PumpEvent::DaveOutbound { message });
                }
            }
            SessionEvent::EpochAuthenticator { bytes } => {
                self.post(PumpEvent::DaveEpochAuthenticator {
                    bytes: Bytes(bytes),
                });
            }
            SessionEvent::StreamPreviewSecret(secret) => {
                self.post(PumpEvent::DaveStreamPreviewSecret {
                    epoch: Id64(secret.epoch),
                    secret: SecretBytes(secret.secret),
                    members_added: secret.members_added,
                });
            }
            SessionEvent::PeerIdentity { peer, public_key } => {
                self.post(PumpEvent::DavePeerIdentity {
                    key: convert::participant_key(peer),
                    public_key: Bytes(public_key),
                });
            }
            SessionEvent::GroupKeyed => self.post(PumpEvent::DaveGroupKeyed),
            SessionEvent::GroupFailed { reason } => {
                if let Some(reason) = convert::group_failure(reason) {
                    self.post(PumpEvent::DaveGroupFailed {
                        reason,
                        detail: None,
                    });
                }
            }
            SessionEvent::Stats(session) => {
                self.playout_delays_due = true;
                self.counters.remote_audio_frames_lost = session
                    .streams
                    .iter()
                    .filter(|stream| matches!(stream.kind, core::SsrcKind::Audio(_)))
                    .map(|stream| stream.frames_concealed)
                    .sum();
                let stats = EngineStats {
                    session: stats::session(&session),
                    streams: stats::streams(&session.streams),
                    decode_drops: Vec::new(),
                    playout: self.playout_stats(),
                    output: self.audio.playout_device().map(stats::output),
                    capture: self.capture_stats.as_ref().map(stats::capture),
                    host: self.counters.wire(),
                    noise_diagnostics: self.noise_diagnostics(),
                    aec_diagnostics: self
                        .microphone
                        .as_ref()
                        .map(|_| self.echo_canceller.diagnostics()),
                    audio_diagnostics: self.microphone.as_ref().map(|_| audio_diagnostics()),
                    capture_processing: self
                        .microphone
                        .as_ref()
                        .map(|_| stats::capture_processing(self.audio.capture_processing())),
                    screen: self.screen.as_ref().and_then(|screen| {
                        let shared = screen.session.shared();
                        shared.stats().map(|mut encode| {
                            encode.encoder_drops = self.screen_encoder_dropped;
                            stats::screen(&encode, shared.preview.counters.snapshot())
                        })
                    }),
                };
                self.post(PumpEvent::Stats {
                    stats: Boxed(Box::new(stats)),
                });
            }
            _ => {}
        }
    }

    pub fn connection_finished(&mut self) {
        if self.connection != Connection::Idle {
            self.connection_ended(None);
        }
    }

    fn connection_ended(&mut self, end: Option<TransportEnd>) {
        let was_connected = self.connection == Connection::Connected;
        if self.connection == Connection::Idle {
            return;
        }
        self.connection = Connection::Idle;
        self.session_opened = false;
        self.direct_inputs.clear();
        self.described = false;
        self.milestones = 0;
        self.plan = None;
        self.reset_moves();
        self.stop_audio();
        self.camera_backup_synced = self.camera_backup.is_none();
        self.video_published_told = [false; 2];
        self.mic_ceiling_synced = self.mic_ceiling.is_none();
        self.pressure_synced = self.pressure_level == core::CpuPressure::Nominal;
        self.room_dtx = false;
        self.session_dtx = false;
        self.sync_gate_mode();
        self.opus_settings = OpusSettings::default();
        if let Some(microphone) = self.microphone.as_mut()
            && let Some(encoder) = microphone.encoder.as_mut()
        {
            encoder.apply(self.opus_settings);
        }
        self.screen_limits = None;
        if let Some(screen) = self.screen.as_mut() {
            screen.reported = None;
        }
        self.retarget_screen();
        self.inputs.video.clear();
        self.inputs.screen_audio.clear();
        let reason = end.map_or(DisconnectReason::Error, disconnect_reason);
        if was_connected {
            self.post(PumpEvent::Disconnected { reason });
        } else {
            self.post(PumpEvent::ConnectFailed {
                error_type: None,
                reason,
            });
        }
    }

    pub fn media_dialled(&mut self, remote: SocketAddr) {
        let family = if remote.ip().to_canonical().is_ipv4() {
            AddressFamily::Ipv4
        } else {
            AddressFamily::Ipv6
        };
        self.reach_milestone(MediaMilestone::Dialled, Some(family));
    }

    fn reach_milestone(&mut self, milestone: MediaMilestone, family: Option<AddressFamily>) {
        let bit = 1_u16 << (milestone as u16);
        if self.connection == Connection::Idle || self.milestones & bit != 0 {
            return;
        }
        self.milestones |= bit;
        self.post(PumpEvent::MediaMilestone { milestone, family });
    }

    fn post(&mut self, event: PumpEvent) {
        if !self.sink.post(event) {
            self.counters.events_dropped_full += 1;
        }
    }

    fn queue_direct(&mut self, input: DirectInput) {
        if self.direct_inputs.len() >= DIRECT_INPUTS_QUEUED_MAX {
            self.counters.events_dropped_full += 1;
            return;
        }
        self.direct_inputs.push_back(input);
    }

    pub fn take_direct_inputs(&mut self, inputs: &mut Vec<DirectInput>) {
        inputs.extend(self.direct_inputs.drain(..));
    }

    pub fn direct_output(&mut self, output: DirectOutput) {
        let event = match output {
            DirectOutput::Offer(payload) => PumpEvent::DirectLocalOffer { payload },
            DirectOutput::Candidate(payload) => PumpEvent::DirectLocalCandidate { payload },
            DirectOutput::Status(payload) => PumpEvent::DirectStatus { payload },
        };
        self.post(event);
    }

    fn warn(&mut self, operation: WarningOperation) {
        self.post(PumpEvent::MediaWarning {
            operation,
            error_type: ErrorType::Error,
        });
    }

    fn fail_microphone(&mut self) {
        self.fail_microphone_with(WarningOperation::MicrophoneCapture);
    }

    fn fail_microphone_with(&mut self, operation: WarningOperation) {
        assert!(matches!(
            operation,
            WarningOperation::MicrophoneCapture | WarningOperation::MicrophonePermission
        ));
        self.warn(operation);
        self.microphone_fault = Some((operation, self.audio.capture_callbacks()));
    }

    fn clear_recovered_microphone(&mut self) {
        let Some((operation, baseline)) = self.microphone_fault else {
            return;
        };
        if self.microphone.is_none() {
            return;
        }
        let Some(callbacks) = self.audio.capture_callbacks() else {
            return;
        };
        if callbacks == 0 || Some(callbacks) == baseline {
            return;
        }
        self.microphone_fault = None;
        self.post(PumpEvent::MediaWarningCleared { operation });
    }

    fn core_input<E>(&mut self, outcome: Result<(), E>) {
        if outcome.is_err() {
            self.warn(WarningOperation::CoreInput);
        }
    }

    fn result_error<E: std::fmt::Display>(outcome: Result<(), E>) -> Option<String> {
        outcome.err().map(|error| error.to_string())
    }

    fn apply<S: MediaSession + ?Sized>(
        &mut self,
        command: PumpCommand,
        session: Option<&mut S>,
        now: Micros,
    ) {
        if self.destroyed {
            self.refuse_after_destroy(&command);
            return;
        }
        match command {
            PumpCommand::Connect { request } => self.connect(&request, session.is_some()),
            PumpCommand::EarlyConnect { request } => {
                self.early_connect(&request, session.is_some());
            }
            PumpCommand::SetSessionDescription { description } => {
                let early = description.early_key_package == Some(true);
                let outcome = with_session(session, |session| {
                    let description =
                        convert::session_description(description).map_err(|e| e.to_string())?;
                    let applied = if early {
                        session.on_early_session_description(description)
                    } else {
                        session.on_session_description(description)
                    };
                    applied.map_err(|e| e.to_string())
                });
                self.described |= outcome.is_ok();
                self.core_input(outcome);
            }
            PumpCommand::SetVideoCodecs { codecs } => {
                let screen_changed = self.video_codecs.screen != codecs.screen;
                self.video_codecs = codecs;
                if screen_changed && let Some(screen) = self.screen.as_mut() {
                    screen.start.codecs = vec![codecs.screen];
                    self.update_screen(false);
                }
            }
            PumpCommand::SetCameraBackup { rung } => {
                let rung = rung.map(|rung| u8::try_from(rung).unwrap_or(u8::MAX));
                self.set_camera_backup(rung.filter(|_| self.camera.is_some()));
                self.sync_camera_backup(session);
            }
            PumpCommand::SetSinkWants { wants } => {
                let outcome = with_session(session, |session| {
                    let wants = convert::sink_wants(&wants).map_err(|e| e.to_string())?;
                    session.sink_wants(&wants).map_err(|e| e.to_string())
                });
                self.core_input(outcome);
            }
            PumpCommand::RecognizeParticipants { request_id, keys } => {
                let outcome = with_session(session, |session| {
                    let members = keys
                        .iter()
                        .map(convert::peer)
                        .collect::<Result<Vec<_>, InputError>>()
                        .map_err(|e| e.to_string())?;
                    session.members_joined(&members).map_err(|e| e.to_string())
                });
                self.participant_result(request_id, outcome);
            }
            PumpCommand::ForgetParticipant { request_id, key } => {
                let outcome = with_session(session, |session| {
                    let member = convert::peer(&key).map_err(|e| e.to_string())?;
                    session.member_left(member).map_err(|e| e.to_string())
                });
                self.release_participant(&key);
                self.participant_result(request_id, outcome);
            }
            PumpCommand::SetParticipantSsrcs {
                request_id,
                key,
                ssrcs,
            } => {
                let outcome = with_session(session, |session| {
                    let member = convert::peer(&key).map_err(|e| e.to_string())?;
                    let ssrcs = convert::ssrc_assignments(&ssrcs).map_err(|e| e.to_string())?;
                    session
                        .peer_ssrcs(member, &ssrcs)
                        .map_err(|e| e.to_string())
                });
                self.participant_result(request_id, outcome);
            }
            PumpCommand::AttachRemoteAudioPlayout { key, source } => {
                self.attach_playout(key, source)
            }
            PumpCommand::DetachRemoteAudioPlayout { key, source } => {
                let entry = (key, convert::audio_source(source));
                self.playouts.remove(&entry);
                self.discard_pending_remote_audio(&entry);
                self.release_remote_audio(&entry);
            }
            PumpCommand::SetRemoteAudioMix {
                key,
                source,
                volume,
                muted,
                pan,
            } => {
                self.set_remote_audio_mix((key, convert::audio_source(source)), volume, muted, pan)
            }
            PumpCommand::AttachRemoteVideoSurface {
                surface_id,
                key,
                source,
            } => self.attach_surface(surface_id, key, source),
            PumpCommand::DetachRemoteVideoSurface { surface_id } => {
                if let Some(target) = self.surfaces.remove(&surface_id) {
                    self.forget_unwatched_video_delay(target);
                }
            }
            PumpCommand::DecoderNeedsKeyframe { key, track } => {
                if let Some(session) = session {
                    let outcome = convert::peer(&key).map(|peer| {
                        session.decoder_needs_keyframe(peer, convert::video_track(track), now);
                    });
                    self.core_input(outcome);
                }
            }
            PumpCommand::ReportRemoteVideoDelay {
                key,
                track,
                delay_us,
            } => self.remote_video_delay(key, convert::video_track(track), delay_us),
            PumpCommand::SetReceiveOnly {
                receive_only,
                generation,
            } => self.set_receive_only(receive_only, generation, session),
            command @ (PumpCommand::PublishMicrophone { .. }
            | PumpCommand::PublishVideo { .. }
            | PumpCommand::PublishScreenAudio { .. }
            | PumpCommand::StartScreenNative { .. })
                if self.receive_only =>
            {
                self.refuse_publish(&command);
            }
            PumpCommand::PublishMicrophone {
                generation,
                bitrate_bps,
                channels,
                processing_mode,
                apm,
                noise_mode,
                vad,
            } => self.publish_microphone(
                generation,
                MicEncoderConfig {
                    bitrate_bps,
                    channels: u16::try_from(channels).unwrap_or(u16::MAX),
                    processing_mode,
                },
                convert::apm(apm),
                noise_mode,
                convert::vad(vad),
            ),
            PumpCommand::UnpublishMicrophone => self.unpublish_microphone(),
            PumpCommand::StartMicTest {
                generation,
                channels,
                apm,
                noise_mode,
                vad,
                monitor,
                monitor_gain,
                monitor_delay_ms,
            } => self.start_mic_test(MicTest::new(
                generation,
                MicTestCapture {
                    channels: u16::try_from(channels).unwrap_or(u16::MAX),
                    apm: convert::apm(apm),
                    noise_mode,
                    vad: convert::vad(vad),
                },
                monitor,
                monitor_gain,
                monitor_delay_ms,
            )),
            PumpCommand::SetMicTestMonitor {
                monitor,
                monitor_gain,
            } => {
                if let Some(test) = self.mic_test.as_mut() {
                    test.set_monitor(monitor, monitor_gain);
                }
            }
            PumpCommand::StopMicTest { generation } => self.stop_mic_test(generation),
            PumpCommand::DirectPrepare { payload } => {
                self.queue_direct(DirectInput::Prepare(payload))
            }
            PumpCommand::DirectRemoteOffer { payload } => {
                self.queue_direct(DirectInput::RemoteOffer(payload));
            }
            PumpCommand::DirectRemoteCandidate { payload } => {
                self.queue_direct(DirectInput::RemoteCandidate(payload));
            }
            PumpCommand::DirectIceServers { payload } => {
                self.queue_direct(DirectInput::IceServers(payload));
            }
            PumpCommand::DirectGrant { payload } => self.queue_direct(DirectInput::Grant(payload)),
            PumpCommand::DirectSwitch { payload } => {
                self.queue_direct(DirectInput::Switch(payload))
            }
            PumpCommand::DirectEnd { payload } => self.queue_direct(DirectInput::End(payload)),
            PumpCommand::DirectConsent {
                consent,
                relay_only,
            } => self.queue_direct(DirectInput::Consent {
                consent,
                relay_only,
            }),
            PumpCommand::DirectClose {
                direct_id,
                generation,
            } => self.queue_direct(DirectInput::Close {
                direct_id,
                generation,
            }),
            PumpCommand::DirectWants { payload } => self.queue_direct(DirectInput::Wants(payload)),
            PumpCommand::SetMicGate { gate } => {
                self.mic_gate = gate;
                self.sync_gate_mode();
            }
            PumpCommand::SetAudioDtx { enabled } => {
                self.room_dtx = enabled;
                self.sync_gate_mode();
            }
            PumpCommand::SetNoiseSuppression { mode, generation } => {
                self.noise_mode = convert::ns_mode(mode);
                self.noise_generation = generation;
                self.fallback_reported = None;
                self.capture_control(CaptureControl::Noise(self.noise_mode));
            }
            PumpCommand::SetApmConfig { apm } => {
                self.apm = convert::apm(apm);
                self.audio
                    .set_processing(audio_processing(self.apm, self.capture_os_effects));
                self.capture_control(CaptureControl::Apm(self.capture_apm()));
            }
            PumpCommand::SetVadThresholds { vad } => {
                self.vad = convert::vad(vad);
                self.capture_control(CaptureControl::Vad(self.vad));
            }
            PumpCommand::SetCaptureOsEffects { enabled } => {
                self.capture_os_effects = enabled;
                self.audio
                    .set_processing(audio_processing(self.apm, self.capture_os_effects));
            }
            PumpCommand::SetMicrophoneProcessingMode { mode } => {
                self.set_microphone_processing_mode(mode);
            }
            PumpCommand::PublishVideo {
                generation,
                source,
                encoding,
                ..
            } => self.publish_video(generation, source, encoding),
            PumpCommand::UnpublishVideo { source } => match source {
                VideoTrack::Camera => {
                    self.camera = None;
                    self.set_camera_backup(None);
                    self.sync_camera_backup(session);
                }
                VideoTrack::Screen => {
                    self.screen_publication = None;
                    self.stop_screen();
                }
            },
            PumpCommand::ReconfigureVideo {
                source,
                generation,
                encoding,
            } => {
                if let Some(publication) = self.screen_publication.as_mut().filter(|publication| {
                    source == VideoTrack::Screen && publication.generation == generation
                }) {
                    publication.encoding = encoding;
                } else if source == VideoTrack::Screen {
                    self.reconfigure_screen(generation, encoding);
                } else if let Some(camera) = self
                    .camera
                    .as_mut()
                    .filter(|camera| camera.generation == generation)
                {
                    camera.encoding = encoding;
                }
            }
            PumpCommand::PublishScreenAudio { generation } => {
                self.publish_screen_audio(generation);
            }
            PumpCommand::UnpublishScreenAudio => self.screen_audio = None,
            PumpCommand::SetScreenAudioMuted { muted } => self.screen_audio_muted = muted,
            PumpCommand::SetSelfDeaf { deaf } => {
                self.self_deaf = deaf;
                self.audio.set_deafened(deaf);
            }
            PumpCommand::SetInputGain { gain } => {
                self.audio.set_input_gain_q12(input_gain_q12(gain));
            }
            PumpCommand::DaveControl {
                request_id,
                message,
            } => {
                let described = self.described;
                let outcome = with_session(session, |session| {
                    if !described {
                        return Err(NOT_DESCRIBED.to_owned());
                    }
                    let input = convert::dave_inbound(&message).map_err(|e| e.to_string())?;
                    session.on_dave(input, now);
                    Ok(())
                });
                let error_type = outcome.is_err().then_some(ErrorType::Error);
                self.post(PumpEvent::DaveControlResult {
                    request_id,
                    error_type,
                });
            }
            PumpCommand::Destroy => self.destroy_now(session, now),
            PumpCommand::StartScreenNative {
                generation,
                source_id,
                fps,
                max_bitrate,
                codecs,
                max_width,
                max_height,
                parent_window,
                restore_token,
                cursor,
                encoder_mode,
            } => {
                self.screen_publication = None;
                match convert::native_window_handle(parent_window.as_deref()) {
                    Some(portal_parent) => self.start_screen(
                        generation,
                        ScreenStart {
                            source_id,
                            fps,
                            max_bitrate,
                            codecs,
                            max_size: max_width.zip(max_height),
                            portal_parent,
                            restore_token,
                            cursor: cursor.unwrap_or_default(),
                            encoder_mode: convert::encoder_mode(encoder_mode),
                        },
                    ),
                    None => self.post(PumpEvent::ScreenNativeStarted {
                        generation,
                        error: Some(ScreenStartError::Failed),
                        detail: Some(PARENT_WINDOW_INVALID.to_owned()),
                    }),
                }
            }
            PumpCommand::StopScreenNative => self.stop_screen(),
            PumpCommand::SnapshotScreenFrame {
                request_id,
                max_edge,
            } => self.snapshot_screen(request_id, max_edge),
            PumpCommand::SetScreenPreviewEndpoint { endpoint } => {
                self.preview_endpoint = (!endpoint.is_empty()).then_some(endpoint);
                if let Some(screen) = &self.screen {
                    screen
                        .session
                        .shared()
                        .preview
                        .set_endpoint(self.preview_endpoint.clone());
                }
            }
            PumpCommand::SetScreenPreviewSurfaces { enabled } => {
                self.preview_enabled = enabled;
                if let Some(screen) = &self.screen {
                    screen.session.shared().preview.set_enabled(enabled);
                }
            }
            PumpCommand::AckScreenPreviewSurface { seq } => {
                if let Some(screen) = &self.screen {
                    screen.session.shared().preview.acknowledge(seq);
                }
            }
            PumpCommand::RefuseScreenPreviewSurface { slot } => {
                if let Some(screen) = &self.screen {
                    screen.session.shared().preview.refuse(slot);
                }
            }
            PumpCommand::AttachReferencePort
            | PumpCommand::SetReferenceClock
            | PumpCommand::SetMicrophoneClock
            | PumpCommand::DetachReferencePort => self.unsupported(command.kind()),
            PumpCommand::SetAudioDevice {
                direction,
                device_id,
                label,
                input_channels,
            } => self.set_audio_device(direction, device_id, label, input_channels),
            PumpCommand::SetStreamsOutput {
                mode,
                device_id,
                label,
            } => self.set_streams_output(mode, device_id, label),
            PumpCommand::ReplaceMediaLimits { limits } => self.replace_limits(&limits, session),
            PumpCommand::SetMicrophoneBitrate { bitrate_bps } => {
                self.set_microphone_bitrate(bitrate_bps);
                self.sync_mic_ceiling(session);
            }
            command @ (PumpCommand::LocalVideoEncoder { .. }
            | PumpCommand::SetRemoteVideoGrant { .. }
            | PumpCommand::SetVideoPaused { .. }
            | PumpCommand::RemoteVideoDecoded { .. }
            | PumpCommand::RemoteVideoDropped { .. }
            | PumpCommand::RequestReceiveReports { .. }
            | PumpCommand::SetQosVersion { .. }
            | PumpCommand::SetDownlinkEstimate { .. }
            | PumpCommand::ApplyMediaSinkState { .. }) => {
                let outcome = with_session(session, |session| {
                    apply_quality_input(session, command, now)
                });
                self.core_input(outcome);
            }
            command @ (PumpCommand::BeginMove { .. }
            | PumpCommand::BindMove { .. }
            | PumpCommand::SwitchMoveSignalling { .. }
            | PumpCommand::SwitchMoveTracks { .. }
            | PumpCommand::CancelMove { .. }
            | PumpCommand::SetStandby { .. }) => self.apply_move(command, session, now),
        }
    }

    fn replace_limits<S: MediaSession + ?Sized>(
        &mut self,
        limits: &super::protocol::MediaLimits,
        session: Option<&mut S>,
    ) {
        let planned = convert::media_limits(limits);
        let outcome = with_session(session, |session| {
            let planned = planned.as_ref().map_err(|e| e.to_string())?;
            session
                .replace_grants(planned.revision, &planned.as_limits())
                .map_err(|e| e.to_string())
        });
        let Ok(planned) =
            planned.and_then(|planned| outcome.map(|()| planned).map_err(|_| InputError::Limits))
        else {
            self.warn(WarningOperation::CoreInput);
            return;
        };
        self.screen_grant = planned
            .layers
            .iter()
            .filter(|limit| limit.grant.track == core::VideoTrack::Screen)
            .max_by_key(|limit| limit.grant.layer)
            .map(|limit| ScreenGrant {
                max_bitrate_bps: limit.grant.max_bitrate_bps,
                max_framerate: limit.grant.max_framerate,
            });
        let camera = convert::wire_local_grants(&planned.layers, core::VideoTrack::Camera);
        if !camera.is_empty() {
            self.post(PumpEvent::LocalVideoGrants {
                track: VideoTrack::Camera,
                grants: camera,
            });
        }
        let screen = convert::wire_local_grants(&planned.layers, core::VideoTrack::Screen);
        if !screen.is_empty() {
            self.screen_grants = screen;
            self.post_screen_publication_grants();
        }
        self.retarget_screen();
    }

    fn post_screen_publication_grants(&mut self) {
        if self.screen_publication.is_some() && !self.screen_grants.is_empty() {
            self.post(PumpEvent::LocalVideoGrants {
                track: VideoTrack::Screen,
                grants: self.screen_grants.clone(),
            });
        }
    }

    fn post_screen_publication_limits(&mut self) {
        if let (Some(_), Some(limits)) = (self.screen_publication, self.screen_limits) {
            self.post(PumpEvent::LocalVideoEncodeLimits {
                track: VideoTrack::Screen,
                limits: convert::wire_encode_limits(limits),
            });
        }
    }

    fn encode_limits(&mut self, track: core::VideoTrack, limits: core::EncodeLimits) {
        match track {
            core::VideoTrack::Screen => {
                self.screen_limits = Some(limits);
                self.post_screen_publication_limits();
                self.retarget_screen();
            }
            core::VideoTrack::Camera => self.post(PumpEvent::LocalVideoEncodeLimits {
                track: VideoTrack::Camera,
                limits: convert::wire_encode_limits(limits),
            }),
        }
    }

    fn set_microphone_bitrate(&mut self, bitrate_bps: u32) {
        self.mic_ceiling = Some(bitrate_bps);
        self.mic_ceiling_synced = false;
        let Some(microphone) = self.microphone.as_mut() else {
            return;
        };
        microphone.encoder_config.bitrate_bps = bitrate_bps;
        if let Some(encoder) = microphone.encoder.as_mut() {
            encoder.set_ceiling(bitrate_bps);
            encoder.set_bitrate(microphone.target_bitrate_bps.unwrap_or(bitrate_bps));
        }
    }

    fn sync_mic_ceiling<S: MediaSession + ?Sized>(&mut self, session: Option<&mut S>) {
        if self.mic_ceiling_synced {
            return;
        }
        let (Some(session), Some(ceiling)) = (session, self.mic_ceiling) else {
            return;
        };
        self.mic_ceiling_synced = true;
        let outcome = session.set_audio_ceiling(core::AudioSource::Microphone, ceiling);
        self.core_input(outcome);
    }

    fn microphone_dtx(&self) -> bool {
        self.room_dtx
            && self.microphone.as_ref().is_none_or(|microphone| {
                microphone.encoder_config.processing_mode != VoiceProcessingMode::Studio
            })
    }

    fn gate_mode(&self) -> GateMode {
        let studio = self.microphone.as_ref().is_some_and(|microphone| {
            microphone.encoder_config.processing_mode == VoiceProcessingMode::Studio
        });
        if studio {
            GateMode::Open
        } else if self.mic_gate.push_to_talk == Some(true) {
            GateMode::PushToTalk
        } else {
            GateMode::VoiceActivity
        }
    }

    fn sync_gate_mode(&mut self) {
        let mode = self.gate_mode();
        let dtx = self.microphone_dtx();
        if let Some(microphone) = self.microphone.as_mut() {
            microphone.gate.set_mode(mode);
            microphone.gate.set_dtx(dtx);
        }
    }

    fn sync_audio_dtx<S: MediaSession + ?Sized>(&mut self, session: Option<&mut S>, now: Micros) {
        let dtx = self.microphone_dtx();
        if dtx == self.session_dtx {
            return;
        }
        let Some(session) = session else {
            return;
        };
        self.session_dtx = dtx;
        session.set_audio_dtx(dtx, now);
    }

    fn apply_opus_settings(&mut self, settings: OpusSettings) {
        self.opus_settings = settings;
        if let Some(microphone) = self.microphone.as_mut()
            && let Some(encoder) = microphone.encoder.as_mut()
        {
            encoder.apply(settings);
        }
    }

    fn sync_cpu_pressure<S: MediaSession + ?Sized>(
        &mut self,
        session: Option<&mut S>,
        now: Micros,
    ) {
        if let Some(probe) = self.pressure.as_mut()
            && now >= self.pressure_due
        {
            self.pressure_due = Micros(now.0.saturating_add(PRESSURE_SAMPLE_INTERVAL_US));
            if let Some(level) = probe.sample()
                && level != self.pressure_level
            {
                self.pressure_level = level;
                self.pressure_synced = false;
            }
            self.power_saving = probe.power_saving();
            if let Some(screen) = &self.screen {
                screen
                    .session
                    .set_send_pressure(send_pressure_steps(self.pressure_level, self.power_saving));
            }
        }
        if self.pressure_synced {
            return;
        }
        let Some(session) = session else {
            return;
        };
        self.pressure_synced = true;
        session.set_cpu_pressure(self.pressure_level, now);
    }

    fn report_screen_encoder<S: MediaSession + ?Sized>(&mut self, session: Option<&mut S>) {
        let (Some(session), Some(screen)) = (session, self.screen.as_mut()) else {
            return;
        };
        let settings = screen
            .session
            .shared()
            .stats()
            .map(|stats| core::EncoderSettings {
                width: stats.width,
                height: stats.height,
                framerate: stats.fps_encoding,
                bitrate_bps: stats.bitrate_bps,
            });
        if settings == screen.reported {
            return;
        }
        screen.reported = settings;
        let outcome = session.encoder_configured(
            core::VideoTrack::Screen,
            SCREEN_LAYER,
            settings,
            core::ResizeKeyframe::Forced,
        );
        self.core_input(outcome);
    }

    fn refuse_after_destroy(&mut self, command: &PumpCommand) {
        match command {
            PumpCommand::Connect { .. } => self.post(PumpEvent::ConnectFailed {
                error_type: Some(ErrorType::Error),
                reason: DisconnectReason::Error,
            }),
            PumpCommand::RecognizeParticipants { request_id, .. }
            | PumpCommand::ForgetParticipant { request_id, .. }
            | PumpCommand::SetParticipantSsrcs { request_id, .. } => {
                self.participant_result(*request_id, Err(NOT_CONNECTED.to_owned()));
            }
            PumpCommand::DaveControl { request_id, .. } => {
                self.post(PumpEvent::DaveControlResult {
                    request_id: *request_id,
                    error_type: Some(ErrorType::Error),
                });
            }
            PumpCommand::StartScreenNative { generation, .. } => self.refuse_screen(*generation),
            PumpCommand::SnapshotScreenFrame { request_id, .. } => self.no_snapshot(*request_id),
            PumpCommand::BeginMove { request } => {
                self.refuse_move(request.move_id.clone(), NOT_CONNECTED);
            }
            PumpCommand::BindMove { move_id, .. }
            | PumpCommand::SwitchMoveSignalling { move_id, .. }
            | PumpCommand::SwitchMoveTracks { move_id, .. }
            | PumpCommand::CancelMove { move_id } => {
                self.refuse_move(move_id.clone(), NOT_CONNECTED);
            }
            _ => {}
        }
    }

    fn refuse_screen(&mut self, generation: i64) {
        self.post(PumpEvent::ScreenNativeStarted {
            generation,
            error: Some(ScreenStartError::Failed),
            detail: Some(SCREEN_DESTROYED.to_owned()),
        });
    }

    fn screen_request(
        &self,
        generation: i64,
        start: &ScreenStart,
        encoding: Option<VideoEncoding>,
    ) -> ScreenRequest {
        let grant = self.screen_grant;
        let encoded_rate = encoding
            .and_then(|encoding| encoding.max_framerate)
            .filter(|rate| rate.is_finite() && *rate >= 1.0)
            .map_or(u32::MAX, |rate| {
                rate.floor().min(f64::from(u32::MAX)) as u32
            });
        let limits = self.screen_limits;
        let frame_rate = start
            .fps
            .min(grant.map_or(u32::MAX, |grant| grant.max_framerate))
            .min(limits.map_or(u32::MAX, |limits| limits.max_framerate))
            .min(encoded_rate)
            .clamp(1, MAX_SCREEN_FRAME_RATE);
        let bitrate_bps = start
            .max_bitrate
            .min(grant.map_or(u32::MAX, |grant| grant.max_bitrate_bps))
            .min(
                encoding
                    .and_then(|encoding| encoding.max_bitrate_bps)
                    .unwrap_or(u32::MAX),
            );
        let codecs = if start.codecs.is_empty() {
            vec![convert::codec_name(self.video_codecs.screen)]
        } else {
            start
                .codecs
                .iter()
                .copied()
                .map(convert::codec_name)
                .collect()
        };
        let scale_down_by = encoding
            .and_then(|encoding| encoding.scale_resolution_down_by)
            .filter(|scale| scale.is_finite() && *scale >= 1.0)
            .unwrap_or(1.0);
        ScreenRequest {
            generation,
            source_id: start.source_id.clone(),
            frame_rate,
            bitrate_bps,
            codecs,
            max_size: start.max_size,
            scale_down_by,
            max_pixels: limits.map(|limits| limits.max_pixels),
            max_long_edge: limits.map(|limits| limits.max_long_edge),
            degradation: limits.map_or(
                core::DegradationPreference::for_track(core::VideoTrack::Screen),
                |limits| limits.degradation,
            ),
            active: limits.is_none_or(|limits| limits.active),
            restore_token: start.restore_token.clone(),
            cursor: start.cursor,
            encoder_mode: start.encoder_mode,
        }
    }

    fn start_screen(&mut self, generation: i64, start: ScreenStart) {
        if generation <= 0 {
            self.post(PumpEvent::ScreenNativeStarted {
                generation,
                error: Some(ScreenStartError::Failed),
                detail: Some("the screen share generation must be positive".to_owned()),
            });
            return;
        }
        if let Some(shared) = self
            .screen
            .as_ref()
            .filter(|screen| screen.session.is_finished())
            .map(|screen| Arc::clone(screen.session.shared()))
        {
            while let Some(notice) = shared.notices.pop() {
                self.screen_notice(notice);
            }
            self.drop_screen();
        }
        let encoding = self.screen.as_ref().and_then(|screen| screen.encoding);
        let request = self.screen_request(generation, &start, encoding);
        if let Some(screen) = self.screen.as_mut() {
            screen
                .session
                .set_portal_parent(start.portal_parent.clone());
            screen.generation = generation;
            screen.start = start;
            screen.requested = Some(request.clone());
            screen.session.update(request, true);
            return;
        }
        let portal_parent = start.portal_parent.clone();
        let request_sent = request.clone();
        match self
            .screens
            .spawn(request, portal_parent, self.frames_ready.clone())
        {
            Ok(session) => {
                let preview = &session.shared().preview;
                preview.set_endpoint(self.preview_endpoint.clone());
                preview.set_enabled(self.preview_enabled);
                session
                    .set_send_pressure(send_pressure_steps(self.pressure_level, self.power_saving));
                self.screen_ring_dropped = 0;
                self.screen_encoder_dropped = 0;
                self.screen = Some(ScreenShare {
                    generation,
                    start,
                    encoding: None,
                    session,
                    requested: Some(request_sent),
                    reported: None,
                });
            }
            Err(error) => self.post(PumpEvent::ScreenNativeStarted {
                generation,
                error: Some(ScreenStartError::Failed),
                detail: Some(error.to_string()),
            }),
        }
    }

    fn update_screen(&mut self, answer: bool) {
        let Some(screen) = &self.screen else {
            return;
        };
        let request = self.screen_request(screen.generation, &screen.start, screen.encoding);
        let screen = self
            .screen
            .as_mut()
            .expect("the screen share was just found");
        screen.requested = Some(request.clone());
        screen.session.update(request, answer);
    }

    fn retarget_screen(&mut self) {
        let Some(screen) = &self.screen else {
            return;
        };
        let request = self.screen_request(screen.generation, &screen.start, screen.encoding);
        if screen.requested.as_ref() != Some(&request) {
            self.update_screen(false);
        }
    }

    fn reconfigure_screen(&mut self, generation: i64, encoding: VideoEncoding) {
        let Some(screen) = self
            .screen
            .as_mut()
            .filter(|screen| screen.generation == generation)
        else {
            return;
        };
        screen.encoding = Some(encoding);
        self.update_screen(false);
        self.post(PumpEvent::LocalVideoRateReset {
            source: VideoTrack::Screen,
            generation,
        });
    }

    fn drop_screen(&mut self) {
        if let Some(mut screen) = self.screen.take()
            && let Some(outcome) = screen.session.stop()
        {
            self.post_snapshot(outcome);
        }
    }

    fn stop_screen(&mut self) {
        self.end_screen(false);
    }

    fn end_screen(&mut self, discard_exports: bool) {
        let Some(screen) = &self.screen else {
            return;
        };
        let shared = Arc::clone(screen.session.shared());
        self.drop_screen();
        while let Some(notice) = shared.notices.pop() {
            match notice {
                ScreenNotice::SurfaceExported(export) if discard_exports => {
                    discard_export(&shared.preview, &export);
                }
                ScreenNotice::RestoreToken { .. }
                | ScreenNotice::Snapshot(_)
                | ScreenNotice::SurfaceExported(_)
                | ScreenNotice::SurfaceRetired { .. } => self.screen_notice(notice),
                _ => {}
            }
        }
        if !shared.finished() {
            self.retiring_screens.push(shared);
        }
    }

    fn retire_screens(&mut self) {
        let mut retiring = std::mem::take(&mut self.retiring_screens);
        retiring.retain(|shared| {
            let finished = shared.finished();
            while let Some(notice) = shared.notices.pop() {
                match notice {
                    ScreenNotice::SurfaceExported(export) => {
                        discard_export(&shared.preview, &export);
                    }
                    ScreenNotice::RestoreToken { .. } | ScreenNotice::Snapshot(_) => {
                        self.screen_notice(notice);
                    }
                    _ => {}
                }
            }
            !finished
        });
        retiring.append(&mut self.retiring_screens);
        self.retiring_screens = retiring;
    }

    fn wait_for_retiring_screens(&mut self) {
        let deadline = Instant::now() + SCREEN_SESSION_STOP_WAIT;
        while self
            .retiring_screens
            .iter()
            .any(|shared| !shared.finished())
            && Instant::now() < deadline
        {
            std::thread::sleep(Duration::from_millis(5));
        }
        self.retire_screens();
        self.retiring_screens.clear();
    }

    fn snapshot_screen(&mut self, request_id: i64, max_edge: u32) {
        let (Some(screen), Ok(id)) = (&self.screen, u64::try_from(request_id)) else {
            self.no_snapshot(request_id);
            return;
        };
        match screen.session.shared().tap.request(SnapshotRequest {
            request_id: id,
            max_edge,
        }) {
            Ok(Some(superseded)) => self.post_snapshot(superseded),
            Ok(None) => {}
            Err(_) => self.no_snapshot(request_id),
        }
    }

    fn post_snapshot(&mut self, outcome: SnapshotOutcome) {
        let request_id = i64::try_from(outcome.request_id).unwrap_or(i64::MAX);
        match outcome.result {
            Ok(snapshot) => self.post(PumpEvent::ScreenPreviewFrame {
                request_id,
                width: snapshot.width,
                height: snapshot.height,
                rgba: Some(Bytes(snapshot.rgba)),
            }),
            Err(_) => self.no_snapshot(request_id),
        }
    }

    fn drain_screen<S: MediaSession + ?Sized>(&mut self, mut session: Option<&mut S>, now: Micros) {
        let Some(shared) = self
            .screen
            .as_ref()
            .map(|screen| Arc::clone(screen.session.shared()))
        else {
            return;
        };
        while let Some(notice) = shared.notices.pop() {
            self.screen_notice(notice);
        }
        if let (Some(frame), Some(generation)) = (
            shared.preview.take_frame(),
            self.screen.as_ref().map(|screen| screen.generation),
        ) {
            self.post(PumpEvent::ScreenPreviewSurface {
                generation,
                slot: frame.slot,
                seq: frame.seq,
                timestamp_us: frame.timestamp_us as f64,
                width: frame.width,
                height: frame.height,
            });
        }
        while let Some(video) = shared.video.pop() {
            self.push_video(video, session.as_deref_mut(), now);
        }
        shared.set_route_open(session.as_deref().is_some_and(|session| {
            session.video_route_open(core::VideoTrack::Screen, SCREEN_LAYER)
        }));
        let dropped = shared.video.dropped();
        self.screen_video_dropped += dropped.saturating_sub(self.screen_ring_dropped);
        self.screen_ring_dropped = dropped;
        let encoder_dropped = shared.encoder_drops();
        self.counters.video_encode_drops +=
            encoder_dropped.saturating_sub(self.screen_encoder_dropped);
        self.screen_encoder_dropped = encoder_dropped;
        if self
            .screen
            .as_ref()
            .is_some_and(|screen| screen.session.is_finished() && shared.notices.is_empty())
        {
            self.screen = None;
        }
    }

    fn screen_notice(&mut self, notice: ScreenNotice) {
        match notice {
            ScreenNotice::Started {
                generation,
                failure,
            } => {
                let (error, detail) = match failure {
                    Some(failure) => (Some(failure.kind), Some(failure.detail)),
                    None => (None, None),
                };
                self.post(PumpEvent::ScreenNativeStarted {
                    generation,
                    error,
                    detail,
                });
            }
            ScreenNotice::Ended { generation } => {
                self.post(PumpEvent::LocalVideoReadableEnded {
                    source: VideoTrack::Screen,
                    generation,
                });
            }
            ScreenNotice::EncodeFailed {
                generation,
                detail,
                codecs,
            } => {
                self.post(PumpEvent::LocalVideoEncodeFailed {
                    source: VideoTrack::Screen,
                    generation,
                    detail,
                    codecs: codecs.into_iter().map(convert::wire_codec_name).collect(),
                });
            }
            ScreenNotice::RateLowered {
                generation,
                frame_rate,
            } => self.post(PumpEvent::LocalVideoRateLowered {
                source: VideoTrack::Screen,
                generation,
                framerate: frame_rate,
            }),
            ScreenNotice::RateReset { generation } => self.post(PumpEvent::LocalVideoRateReset {
                source: VideoTrack::Screen,
                generation,
            }),
            ScreenNotice::RestoreToken { source_id, token } => {
                self.post(PumpEvent::ScreenRestoreToken {
                    source_id,
                    restore_token: token,
                });
            }
            ScreenNotice::CaptureCondition {
                generation,
                condition,
            } => self.post(PumpEvent::ScreenCaptureNotice {
                generation,
                notice: condition.map(|condition| match condition {
                    CaptureCondition::FullscreenExclusiveStall => {
                        ScreenCaptureNotice::FullscreenExclusiveStall
                    }
                    CaptureCondition::WindowMinimized => ScreenCaptureNotice::WindowMinimized,
                }),
            }),
            ScreenNotice::Snapshot(outcome) => self.post_snapshot(outcome),
            ScreenNotice::SurfaceExported(export) => self.post(surface_exported(export)),
            ScreenNotice::SurfaceRetired { slot } => {
                self.post(PumpEvent::ScreenPreviewSurfaceRetired { slot });
            }
        }
    }

    fn no_snapshot(&mut self, request_id: i64) {
        self.post(PumpEvent::ScreenPreviewFrame {
            request_id,
            width: 0,
            height: 0,
            rgba: None,
        });
    }

    fn unsupported(&mut self, command: &str) {
        self.post(PumpEvent::Unsupported {
            command: command.to_owned(),
            generation: None,
        });
    }

    fn participant_result(&mut self, request_id: i64, outcome: Result<(), String>) {
        self.post(PumpEvent::ParticipantStateResult {
            request_id,
            error: Self::result_error(outcome),
        });
    }

    fn connect(&mut self, request: &ConnectRequest, has_session: bool) {
        if has_session || self.connection != Connection::Idle {
            self.post(PumpEvent::ConnectFailed {
                error_type: Some(ErrorType::Error),
                reason: DisconnectReason::Error,
            });
            return;
        }
        match plan_connect(request) {
            Ok((plan, public_key, persistent_public_key)) => {
                self.packet_priority = plan.target.packet_priority;
                if let Some(deaf) = request.self_deaf {
                    self.self_deaf = deaf;
                    self.audio.set_deafened(deaf);
                }
                self.receive_only = request.receive_only;
                self.publish_generation = plan.config.publish_generation();
                self.receive_only_synced = true;
                self.screen_grant = request
                    .local_grants
                    .iter()
                    .filter(|grant| grant.track == VideoTrack::Screen)
                    .max_by_key(|grant| grant.layer)
                    .map(|grant| ScreenGrant {
                        max_bitrate_bps: grant.max_bitrate_bps,
                        max_framerate: grant.max_framerate,
                    });
                self.retarget_screen();
                self.start_audio();
                if let Some(public_key) = public_key {
                    self.post(PumpEvent::DaveLocalIdentity {
                        public_key: Bytes(public_key),
                        persistent_public_key,
                    });
                }
                self.plan = Some(plan);
                self.connection = Connection::Planned;
            }
            Err(_) => self.post(PumpEvent::ConnectFailed {
                error_type: Some(ErrorType::Error),
                reason: DisconnectReason::Error,
            }),
        }
    }

    fn attach_playout(&mut self, key: ParticipantKey, source: super::protocol::AudioSource) {
        let entry = (key, convert::audio_source(source));
        let valid = convert::peer(&entry.0).is_ok();
        let room =
            self.playouts.contains(&entry) || self.playouts.len() < REMOTE_AUDIO_PLAYOUTS_MAX;
        if valid && room {
            self.playouts.insert(entry.clone());
            self.flush_pending_remote_audio(&entry);
        } else {
            self.warn(WarningOperation::CoreInput);
        }
    }

    fn attach_surface(&mut self, surface_id: i64, key: ParticipantKey, source: VideoTrack) {
        let track = convert::video_track(source);
        let per_target = self
            .surfaces
            .iter()
            .filter(|(id, (surface_key, surface_track))| {
                **id != surface_id && *surface_key == key && *surface_track == track
            })
            .count();
        let replacing = self.surfaces.contains_key(&surface_id);
        let room = (replacing || self.surfaces.len() < REMOTE_VIDEO_SURFACES_MAX)
            && per_target < REMOTE_VIDEO_SURFACES_PER_TARGET_MAX;
        if room && convert::peer(&key).is_ok() {
            if let Some(replaced) = self.surfaces.insert(surface_id, (key, track)) {
                self.forget_unwatched_video_delay(replaced);
            }
        } else {
            self.warn(WarningOperation::CoreInput);
        }
    }

    fn release_participant(&mut self, key: &ParticipantKey) {
        self.playouts.retain(|(playout_key, _)| playout_key != key);
        self.remote_video_delays
            .retain(|(delay_key, _), _| delay_key != key);
        self.remote_mixes.retain(|(mix_key, _), _| mix_key != key);
        self.remote_lip_sync
            .retain(|(sync_key, _), _| sync_key != key);
        let pending: Vec<RemoteAudioKey> = self
            .remote_audio_pending
            .keys()
            .filter(|(pending_key, _)| pending_key == key)
            .cloned()
            .collect();
        for entry in &pending {
            self.discard_pending_remote_audio(entry);
        }
        let released: Vec<RemoteAudioKey> = self
            .remote_audio
            .keys()
            .filter(|(stream_key, _)| stream_key == key)
            .cloned()
            .collect();
        for entry in &released {
            self.release_remote_audio(entry);
        }
        self.surfaces
            .retain(|_, (surface_key, _)| surface_key != key);
    }

    fn start_audio(&mut self) {
        if !self.audio_running {
            self.audio_running = true;
            self.audio.set_deafened(self.self_deaf);
            self.audio.start();
        }
    }

    fn stop_audio(&mut self) {
        let pending: usize = self.remote_audio_pending.values().map(VecDeque::len).sum();
        self.counters.remote_audio_unrouted += pending as u64;
        self.remote_audio_pending.clear();
        let holders: Vec<u32> = self.playout_holders.keys().copied().collect();
        for stream in holders {
            self.remove_decoder(stream);
        }
        self.remote_audio.clear();
        self.remote_streams.clear();
        self.playout_holders.clear();
        self.unremoved_streams.clear();
        self.remote_audio_delays.clear();
        self.microphone_fault = None;
        if self.audio_running {
            self.audio_running = false;
            self.audio.stop();
        }
        self.set_echo_canceller(EchoCanceller::default());
    }

    fn poll_audio(&mut self) {
        if !self.audio_running {
            return;
        }
        let mut microphone = None;
        let mut playout = false;
        self.audio.poll(&mut |failure| match failure {
            AudioFailure::Microphone => {
                microphone.get_or_insert(WarningOperation::MicrophoneCapture);
            }
            AudioFailure::MicrophonePermission => {
                microphone = Some(WarningOperation::MicrophonePermission);
            }
            AudioFailure::Playout => playout = true,
        });
        if let Some(operation) = microphone {
            self.fail_microphone_with(operation);
            if self
                .mic_test
                .as_ref()
                .is_some_and(|test| test.owns_microphone)
            {
                self.abort_mic_test();
            }
        } else {
            self.clear_recovered_microphone();
        }
        if playout {
            self.warn(WarningOperation::RemoteAudioPlayout);
        }
        self.retry_removals();
        self.take_remote_events();
        if !self.remote_audio_pending.is_empty() && self.audio.ready() {
            let routed: Vec<RemoteAudioKey> = self
                .remote_audio_pending
                .keys()
                .filter(|entry| self.playouts.contains(*entry))
                .cloned()
                .collect();
            for entry in &routed {
                self.flush_pending_remote_audio(entry);
            }
        }
        let canceller = self.audio.echo_canceller();
        self.set_echo_canceller(canceller);
        for _ in 0..DEVICE_FRAMES_PER_TICK_MAX {
            if !self.audio.drain_capture(&mut self.device_frame) {
                break;
            }
            if let Some(microphone) = self.microphone.as_ref()
                && self.device_frame.channels() == microphone.channels
            {
                microphone.capture.shared().push_device(&self.device_frame);
            }
        }
    }

    fn set_audio_device(
        &mut self,
        direction: AudioDeviceDirection,
        device_id: Option<String>,
        label: Option<String>,
        input_channels: Option<InputChannelSelection>,
    ) {
        let channels = match (direction, input_channels) {
            (AudioDeviceDirection::Input, selection) => {
                selection.map_or_else(InputChannels::default, convert::input_channels)
            }
            (AudioDeviceDirection::Output, None) => InputChannels::default(),
            (AudioDeviceDirection::Output, Some(_)) => {
                self.warn(WarningOperation::CoreInput);
                return;
            }
        };
        let choice = match (device_id, label) {
            (Some(id), _) if validate_device_id(&id).is_ok() => DeviceChoice::Id(id),
            (None, Some(label)) if validate_device_id(&label).is_ok() => DeviceChoice::Label(label),
            (None, None) => DeviceChoice::Default,
            _ => {
                self.warn(WarningOperation::CoreInput);
                return;
            }
        };
        match direction {
            AudioDeviceDirection::Input => self.audio.set_input_device(choice, channels),
            AudioDeviceDirection::Output => self.audio.set_output_device(choice),
        }
    }

    fn set_streams_output(
        &mut self,
        mode: StreamsOutputMode,
        device_id: Option<String>,
        label: Option<String>,
    ) {
        match streams_choice(mode, device_id, label) {
            Some(choice) => self.audio.set_streams_output(choice),
            None => self.warn(WarningOperation::CoreInput),
        }
    }

    fn set_remote_audio_mix(&mut self, entry: RemoteAudioKey, volume: f64, muted: bool, pan: f64) {
        let room = self.remote_mixes.contains_key(&entry)
            || self.remote_mixes.len() < REMOTE_AUDIO_PLAYOUTS_MAX;
        if !room || convert::peer(&entry.0).is_err() || !volume.is_finite() || !pan.is_finite() {
            self.warn(WarningOperation::CoreInput);
            return;
        }
        let mix = RemoteMix {
            gain: if muted {
                0.0
            } else {
                volume.clamp(0.0, REMOTE_AUDIO_GAIN_MAX) as f32
            },
            pan: pan.clamp(-1.0, 1.0) as f32,
        };
        if let Some(stream) = self.remote_audio.get(&entry)
            && stream.channels > 0
        {
            self.audio.set_remote_gain(stream.stream, mix.gain, mix.pan);
        }
        if mix == RemoteMix::default() {
            self.remote_mixes.remove(&entry);
        } else {
            self.remote_mixes.insert(entry, mix);
        }
    }

    fn playout_delay(
        &mut self,
        key: ParticipantKey,
        track: core::VideoTrack,
        audio: Duration,
        video: Duration,
    ) {
        self.post(PumpEvent::RemoteVideoPlayoutDelay {
            key: key.clone(),
            track: convert::wire_video_track(track),
            minimum_us: video.as_micros() as f64,
        });
        let source = match track {
            core::VideoTrack::Camera => core::AudioSource::Microphone,
            core::VideoTrack::Screen => core::AudioSource::ScreenAudio,
        };
        let entry = (key, source);
        let room = self.remote_lip_sync.contains_key(&entry)
            || self.remote_lip_sync.len() < REMOTE_AUDIO_PLAYOUTS_MAX;
        if !room {
            self.warn(WarningOperation::CoreInput);
            return;
        }
        if audio.is_zero() {
            self.remote_lip_sync.remove(&entry);
        } else {
            self.remote_lip_sync.insert(entry.clone(), audio);
        }
        self.apply_minimum_delay(&entry);
    }

    fn set_jitter_floor(&mut self, floor: Duration) {
        self.jitter_floor = floor;
        for (stream, entry) in &self.playout_holders {
            let lip_sync = self.remote_lip_sync.get(entry).copied().unwrap_or_default();
            self.audio
                .set_remote_minimum_delay(*stream, lip_sync + self.jitter_floor);
        }
    }

    fn apply_minimum_delay(&mut self, entry: &RemoteAudioKey) {
        let Some(stream) = self.remote_audio.get(entry) else {
            return;
        };
        if stream.channels == 0 {
            return;
        }
        let lip_sync = self.remote_lip_sync.get(entry).copied().unwrap_or_default();
        self.audio
            .set_remote_minimum_delay(stream.stream, lip_sync + self.jitter_floor);
    }

    fn video_watched(&self, key: &ParticipantKey, track: core::VideoTrack) -> bool {
        self.surfaces
            .values()
            .any(|(surface_key, surface_track)| surface_key == key && *surface_track == track)
    }

    fn forget_unwatched_video_delay(&mut self, target: (ParticipantKey, core::VideoTrack)) {
        if !self.video_watched(&target.0, target.1) {
            self.remote_video_delays.remove(&target);
        }
    }

    fn remote_video_delay(&mut self, key: ParticipantKey, track: core::VideoTrack, delay_us: f64) {
        if !self.video_watched(&key, track) {
            return;
        }
        let entry = (key, track);
        let room = self.remote_video_delays.contains_key(&entry)
            || self.remote_video_delays.len() < REMOTE_VIDEO_SURFACES_MAX;
        if !room || !delay_us.is_finite() || delay_us < 0.0 || convert::peer(&entry.0).is_err() {
            self.warn(WarningOperation::CoreInput);
            return;
        }
        self.remote_video_delays
            .insert(entry, Duration::from_micros(delay_us as u64));
    }

    fn report_playout_delays<S: MediaSession + ?Sized>(
        &mut self,
        session: Option<&mut S>,
        now: Micros,
    ) {
        let Some(session) = session else {
            return;
        };
        if !std::mem::take(&mut self.playout_delays_due) {
            return;
        }
        for ((key, source), delay) in &self.remote_audio_delays {
            if let Ok(peer) = convert::peer(key) {
                session.report_playout_delay(
                    peer,
                    core::PlayoutStream::Audio(*source),
                    delay.playout,
                );
                session.report_audio_playout_target(peer, *source, delay.target, now);
            }
        }
        for ((key, track), delay) in &self.remote_video_delays {
            if let Ok(peer) = convert::peer(key) {
                session.report_playout_delay(peer, core::PlayoutStream::Video(*track), *delay);
            }
        }
    }

    fn release_remote_audio(&mut self, entry: &RemoteAudioKey) {
        if let Some(stream) = self.remote_audio.remove(entry) {
            self.remote_streams.remove(&stream.stream);
            if let Some(retired) = stream.retired {
                self.remote_streams.remove(&retired);
            }
            if self.playout_holders.remove(&stream.stream).is_some() {
                self.remove_decoder(stream.stream);
            }
        }
        self.remote_audio_delays.remove(entry);
    }

    fn allocate_remote_stream(&mut self, entry: &RemoteAudioKey) -> u32 {
        self.next_remote_stream = self.next_remote_stream.wrapping_add(1).max(1);
        while self.remote_streams.contains_key(&self.next_remote_stream)
            || self.unremoved_streams.contains(&self.next_remote_stream)
        {
            self.next_remote_stream = self.next_remote_stream.wrapping_add(1).max(1);
        }
        let stream = self.next_remote_stream;
        self.remote_streams.insert(stream, entry.clone());
        stream
    }

    fn open_remote_audio(&mut self, entry: &RemoteAudioKey) -> bool {
        if self.remote_audio.contains_key(entry) {
            return true;
        }
        if self.remote_audio.len() >= REMOTE_AUDIO_PLAYOUTS_MAX {
            return false;
        }
        let stream = self.allocate_remote_stream(entry);
        self.remote_audio.insert(
            entry.clone(),
            RemoteAudioStream {
                stream,
                retired: None,
                channels: 0,
                last_frame: Micros::ZERO,
                reported: false,
                row: AudioPlayoutStats::default(),
                base: AudioPlayoutStats::default(),
                retired_from: AudioPlayoutStats::default(),
                target: None,
            },
        );
        true
    }

    fn claim_playout_slot(&mut self, now: Micros) -> bool {
        self.retry_removals();
        let capacity = REMOTE_PLAYOUT_STREAMS_MAX - self.unremoved_streams.len();
        assert!(self.playout_holders.len() <= capacity);
        let mut last_frames = [0u64; REMOTE_PLAYOUT_STREAMS_MAX];
        for (slot, entry) in last_frames.iter_mut().zip(self.playout_holders.values()) {
            *slot = self.remote_audio[entry].last_frame.0;
        }
        let holders = self.playout_holders.len();
        match claim_slot(&last_frames[..holders], capacity, now.0) {
            SlotClaim::Free => true,
            SlotClaim::Refused => false,
            SlotClaim::Evict(index) => {
                let entry = self
                    .playout_holders
                    .values()
                    .nth(index)
                    .cloned()
                    .expect("the holder was counted");
                self.retire_decoder(&entry);
                if let Some(stream) = self.remote_audio.get_mut(&entry) {
                    stream.target = None;
                }
                self.remote_audio_delays.remove(&entry);
                self.device_has_room()
            }
        }
    }

    fn device_has_room(&self) -> bool {
        self.playout_holders.len() + self.unremoved_streams.len() < REMOTE_PLAYOUT_STREAMS_MAX
    }

    fn retire_decoder(&mut self, entry: &RemoteAudioKey) {
        if !self.remote_audio.contains_key(entry) {
            return;
        }
        let fresh = self.allocate_remote_stream(entry);
        let stream = self
            .remote_audio
            .get_mut(entry)
            .expect("the stream was checked");
        let evicted = std::mem::replace(&mut stream.stream, fresh);
        let forgotten = stream.retired.replace(evicted);
        stream.channels = 0;
        stream.retired_from = stream.base;
        stream.base = continued(&stream.base, &stream.row);
        stream.row = AudioPlayoutStats::default();
        if let Some(forgotten) = forgotten {
            self.remote_streams.remove(&forgotten);
        }
        self.playout_holders.remove(&evicted);
        self.remove_decoder(evicted);
    }

    fn remove_decoder(&mut self, stream: u32) {
        if !self.audio.remove_remote(stream) {
            assert!(self.unremoved_streams.len() < REMOTE_PLAYOUT_STREAMS_MAX);
            self.unremoved_streams.push_back(stream);
        }
    }

    fn retry_removals(&mut self) {
        while let Some(&stream) = self.unremoved_streams.front() {
            if !self.audio.remove_remote(stream) {
                return;
            }
            self.unremoved_streams.pop_front();
        }
    }

    fn remote_audio_frame(&mut self, entry: RemoteAudioKey, frame: PendingRemoteAudio) {
        self.counters.remote_audio_frames += 1;
        if !self.audio_running {
            self.counters.remote_audio_unrouted += 1;
            self.spend_frame(frame.opus);
            return;
        }
        if !self.playouts.contains(&entry) || !self.audio.ready() {
            self.hold_remote_audio(entry, frame);
            return;
        }
        self.flush_pending_remote_audio(&entry);
        self.play_remote_audio(&entry, &frame);
        self.spend_frame(frame.opus);
    }

    fn spend_frame(&mut self, frame: Vec<u8>) {
        if self.spent_frames.len() < SPENT_FRAMES_MAX {
            self.spent_frames.push(frame);
        }
    }

    fn hold_remote_audio(&mut self, entry: RemoteAudioKey, frame: PendingRemoteAudio) {
        let room = self.remote_audio_pending.contains_key(&entry)
            || self.remote_audio_pending.len() < REMOTE_AUDIO_PLAYOUTS_MAX;
        if !room {
            self.counters.remote_audio_unrouted += 1;
            return;
        }
        let pending = self.remote_audio_pending.entry(entry).or_default();
        if pending.len() == REMOTE_AUDIO_PENDING_FRAMES_MAX {
            pending.pop_front();
            self.counters.remote_audio_unrouted += 1;
        }
        pending.push_back(frame);
        assert!(pending.len() <= REMOTE_AUDIO_PENDING_FRAMES_MAX);
    }

    fn discard_pending_remote_audio(&mut self, entry: &RemoteAudioKey) {
        if let Some(pending) = self.remote_audio_pending.remove(entry) {
            self.counters.remote_audio_unrouted += pending.len() as u64;
        }
    }

    fn flush_pending_remote_audio(&mut self, entry: &RemoteAudioKey) {
        if !self.audio_running || !self.audio.ready() {
            return;
        }
        let Some(pending) = self.remote_audio_pending.remove(entry) else {
            return;
        };
        for frame in pending {
            self.play_remote_audio(entry, &frame);
            self.spend_frame(frame.opus);
        }
    }

    fn play_remote_audio(&mut self, entry: &RemoteAudioKey, frame: &PendingRemoteAudio) {
        if frame.opus.is_empty() || !self.open_remote_audio(entry) {
            self.counters.remote_audio_playout_failures += 1;
            return;
        }
        let held = self.remote_audio[entry].channels;
        if held == 0 && !self.claim_playout_slot(frame.arrival) {
            self.counters.remote_audio_playout_failures += 1;
            return;
        }
        let channels = opus_channels(&frame.opus);
        if channels > held {
            if held > 0 {
                self.retire_decoder(entry);
                if !self.device_has_room() {
                    self.counters.remote_audio_playout_failures += 1;
                    return;
                }
            }
            let stream = self.remote_audio[entry].stream;
            let config = PlayoutStreamConfig {
                channels,
                music: entry.1 == core::AudioSource::ScreenAudio,
                decoder_complexity: DECODER_COMPLEXITY_DESKTOP,
                minimum_delay: Duration::ZERO,
            };
            if !self.audio.add_remote(stream, config) {
                self.counters.remote_audio_playout_failures += 1;
                return;
            }
            if let Some(remote) = self.remote_audio.get_mut(entry) {
                remote.channels = channels;
            }
            self.playout_holders.insert(stream, entry.clone());
            let mix = self.remote_mixes.get(entry).copied().unwrap_or_default();
            if mix != RemoteMix::default() {
                self.audio.set_remote_gain(stream, mix.gain, mix.pan);
            }
            self.apply_minimum_delay(entry);
        }
        let remote = self
            .remote_audio
            .get_mut(entry)
            .expect("the stream has a slot");
        remote.last_frame = remote.last_frame.max(frame.arrival);
        let stream = remote.stream;
        let pushed = self.audio.push_remote(
            stream,
            RemotePacket {
                timestamp: frame.timestamp,
                marker: frame.marker,
                voice_activity: frame.voice_activity,
                opus: &frame.opus,
            },
        );
        if !pushed {
            self.counters.remote_audio_playout_failures += 1;
            return;
        }
        self.reach_milestone(MediaMilestone::FirstAudioDecoded, None);
        self.reach_milestone(MediaMilestone::FirstAudioPlayed, None);
    }

    fn take_remote_events(&mut self) {
        self.remote_edges.clear();
        self.remote_stats.clear();
        self.audio
            .take_remote_events(&mut self.remote_edges, &mut self.remote_stats);
        for index in 0..self.remote_stats.len() {
            let update = self.remote_stats[index];
            let output_latency = self
                .audio
                .playout_device_for(update.stream)
                .map_or(Duration::ZERO, |device| {
                    Duration::from_micros(device.output_latency_micros)
                });
            let Some(entry) = self.remote_streams.get(&update.stream).cloned() else {
                continue;
            };
            let Some(stream) = self.remote_audio.get_mut(&entry) else {
                continue;
            };
            if stream.retired == Some(update.stream) {
                stream.base = continued(&stream.retired_from, &update.stats);
                stream.reported = true;
                continue;
            }
            if stream.stream != update.stream || stream.channels == 0 {
                continue;
            }
            stream.row = update.stats;
            stream.reported = true;
            stream.target = Some(update.target);
            self.remote_audio_delays.insert(
                entry,
                RemoteAudioDelay {
                    target: update.target,
                    playout: update.target + output_latency,
                },
            );
        }
        for index in 0..self.remote_edges.len() {
            let edge = self.remote_edges[index];
            let Some((key, source)) = self.remote_streams.get(&edge.stream).cloned() else {
                continue;
            };
            self.post(PumpEvent::RemoteSpeaking {
                key,
                source: convert::wire_stream_audio_source(source),
                speaking: edge.speaking,
            });
        }
    }

    fn playout_stats(&self) -> Vec<PlayoutStats> {
        let mut playout: Vec<PlayoutStats> = self
            .remote_audio
            .iter()
            .filter_map(|((key, source), stream)| {
                stream.counters().map(|counters| {
                    stats::playout(
                        key.clone(),
                        convert::wire_stream_audio_source(*source),
                        dsp::SAMPLE_RATE_HZ,
                        &counters,
                    )
                })
            })
            .collect();
        playout.sort_by(|left, right| {
            (&left.key.user_id, &left.key.session_id, left.source as u8).cmp(&(
                &right.key.user_id,
                &right.key.session_id,
                right.source as u8,
            ))
        });
        playout
    }

    fn publish_microphone(
        &mut self,
        generation: i64,
        config: MicEncoderConfig,
        apm: dsp::ApmConfig,
        noise_mode: NsMode,
        vad: dsp::VadThresholds,
    ) {
        self.release_microphone();
        if let Some(test) = self.mic_test.as_mut() {
            test.owns_microphone = false;
        }
        self.mic_ceiling = Some(config.bitrate_bps);
        self.mic_ceiling_synced = false;
        if !self.start_microphone(generation, config, apm, noise_mode, vad) {
            self.fail_microphone();
            self.ensure_mic_test_capture();
            self.stop_idle_audio();
        }
    }

    fn start_mic_test(&mut self, test: MicTest) {
        if test.generation <= 0 {
            self.warn(WarningOperation::MicrophoneCapture);
            return;
        }
        self.end_mic_test();
        self.mic_test = Some(test);
        if !self.ensure_mic_test_capture() {
            self.fail_microphone();
            self.stop_idle_audio();
        }
    }

    fn ensure_mic_test_capture(&mut self) -> bool {
        let Some(test) = self.mic_test.as_ref() else {
            return true;
        };
        if self.microphone.is_some() || self.destroyed {
            return true;
        }
        let generation = test.generation;
        let capture = test.capture;
        let config = MicEncoderConfig {
            bitrate_bps: MIC_TEST_BITRATE_BPS,
            channels: capture.channels,
            processing_mode: VoiceProcessingMode::Voice,
        };
        if self.start_microphone(
            generation,
            config,
            capture.apm,
            capture.noise_mode,
            capture.vad,
        ) {
            if let Some(test) = self.mic_test.as_mut() {
                test.owns_microphone = true;
            }
            true
        } else {
            self.abort_mic_test();
            false
        }
    }

    fn abort_mic_test(&mut self) {
        let Some(generation) = self.mic_test.as_ref().map(|test| test.generation) else {
            return;
        };
        self.end_mic_test();
        self.post(PumpEvent::MicTestEnded { generation });
    }

    fn stop_mic_test(&mut self, generation: i64) {
        if self
            .mic_test
            .as_ref()
            .is_some_and(|test| test.generation == generation)
        {
            self.end_mic_test();
        }
    }

    fn end_mic_test(&mut self) {
        let Some(test) = self.mic_test.take() else {
            return;
        };
        if test.owns_microphone
            && self
                .microphone
                .as_ref()
                .is_some_and(|microphone| microphone.generation == test.generation)
        {
            self.release_microphone();
            self.stop_idle_audio();
        }
    }

    fn start_microphone(
        &mut self,
        generation: i64,
        config: MicEncoderConfig,
        apm: dsp::ApmConfig,
        noise_mode: NsMode,
        vad: dsp::VadThresholds,
    ) -> bool {
        if generation <= 0 {
            return false;
        }
        self.apm = apm;
        self.noise_mode = convert::ns_mode(noise_mode);
        self.vad = vad;
        let Ok(mut chain) = CaptureChain::new(CaptureConfig {
            channels: config.channels,
            apm: self.capture_apm(),
            vad: self.vad,
        }) else {
            return false;
        };
        if CaptureInput::prepare(&mut chain).is_err() {
            return false;
        }
        let mut noise = NoiseControl::with_spawner(self.noise_spawner);
        if noise.apply(&mut chain, self.noise_mode).is_err() {
            self.warn(WarningOperation::MicrophoneProcessing);
        }
        let Ok(capture) = CaptureThread::spawn(generation, chain, noise, self.frames_ready.clone())
        else {
            return false;
        };
        let mut encoder = self.encoders.create(config);
        match encoder.as_mut() {
            Some(encoder) => encoder.apply(self.opus_settings),
            None => self.warn(WarningOperation::MicrophoneAudioEncoder),
        }
        self.audio
            .set_processing(audio_processing(self.apm, self.capture_os_effects));
        self.audio.set_capture(Some(config.channels));
        self.start_audio();
        self.microphone = Some(Microphone {
            generation,
            channels: config.channels,
            capture,
            encoder,
            encoder_config: config,
            target_bitrate_bps: None,
            speaking: false,
            live: false,
            resumed: false,
            second_half: false,
            gate: VoiceSendGate::new(GateMode::VoiceActivity),
            pcm: [0.0; 2 * dsp::FRAME_SAMPLES],
            level_sum_squares: 0.0,
            level_samples: 0,
            capture_errors_seen: 0,
            noise_failure_reported: None,
        });
        self.sync_gate_mode();
        true
    }

    fn set_microphone_processing_mode(&mut self, mode: VoiceProcessingMode) {
        let Some(microphone) = self.microphone.as_mut() else {
            return;
        };
        if microphone.encoder_config.processing_mode == mode {
            return;
        }
        let config = MicEncoderConfig {
            processing_mode: mode,
            ..microphone.encoder_config
        };
        let Some(mut encoder) = self.encoders.create(config) else {
            self.warn(WarningOperation::MicrophoneAudioEncoder);
            return;
        };
        if let Some(bps) = microphone.target_bitrate_bps {
            encoder.set_bitrate(bps);
        }
        encoder.apply(self.opus_settings);
        microphone.encoder_config = config;
        microphone.encoder = Some(encoder);
        microphone.live = false;
        microphone.gate.reset();
        microphone.level_sum_squares = 0.0;
        microphone.level_samples = 0;
        self.sync_gate_mode();
    }

    fn unpublish_microphone(&mut self) {
        self.release_microphone();
        if !self.ensure_mic_test_capture() {
            self.fail_microphone();
        }
        self.stop_idle_audio();
    }

    fn stop_idle_audio(&mut self) {
        if self.connection == Connection::Idle && self.plan.is_none() && self.microphone.is_none() {
            self.stop_audio();
        }
    }

    fn release_microphone(&mut self) {
        let Some(microphone) = self.microphone.take() else {
            return;
        };
        let speaking = microphone.speaking;
        self.audio.set_capture(None);
        self.counters.retire_capture(microphone.capture.shared());
        microphone.capture.stop();
        self.capture_stats = None;
        if speaking {
            self.post(PumpEvent::MicVadOpen { open: false });
        }
    }

    fn report_noise_fallback(&mut self) {
        let active = self.noise_mode == dsp::NsMode::DeepFilter
            && self.microphone.as_ref().is_some_and(|microphone| {
                microphone
                    .capture
                    .shared()
                    .enhanced()
                    .is_some_and(|status| status.suspended())
            });
        let report = (self.noise_generation, active);
        if self.fallback_reported == Some(report) || (self.fallback_reported.is_none() && !active) {
            return;
        }
        self.fallback_reported = Some(report);
        self.post(PumpEvent::NoiseSuppressionFallback {
            generation: self.noise_generation,
            active,
        });
    }

    fn report_noise_failure(&mut self) {
        if self.noise_mode != dsp::NsMode::DeepFilter {
            return;
        }
        let Some(microphone) = self.microphone.as_mut() else {
            return;
        };
        let Some(status) = microphone.capture.shared().enhanced() else {
            return;
        };
        let Some(failure) = status.failure() else {
            return;
        };
        if microphone
            .noise_failure_reported
            .as_ref()
            .is_some_and(|reported| Arc::ptr_eq(reported, &status))
        {
            return;
        }
        let reason = status.reason().map(str::to_owned);
        microphone.noise_failure_reported = Some(status);
        self.post(PumpEvent::NoiseStageFailed {
            error_type: ErrorType::Error,
            stage: convert::noise_stage_failure(failure),
            reason,
        });
    }

    fn report_enhanced_availability(&mut self) {
        let availability = (self.enhanced_availability)();
        if availability == EnhancedAvailability::Pending
            || self.enhanced_reported == Some(availability)
        {
            return;
        }
        self.enhanced_reported = Some(availability);
        self.post(PumpEvent::EnhancedNoiseAvailability {
            available: availability == EnhancedAvailability::Available,
        });
    }

    fn noise_diagnostics(&self) -> Option<String> {
        let microphone = self.microphone.as_ref()?;
        let effective = self.capture_stats.as_ref()?.noise;
        let enhanced = microphone.capture.shared().enhanced();
        Some(noise_diagnostics(
            self.noise_mode,
            effective,
            enhanced.as_deref(),
        ))
    }

    fn set_echo_canceller(&mut self, canceller: EchoCanceller) {
        if self.echo_canceller == canceller {
            return;
        }
        let apm_changed = self.capture_apm() != convert::capture_apm(self.apm, canceller);
        self.echo_canceller = canceller;
        if apm_changed {
            self.capture_control(CaptureControl::Apm(self.capture_apm()));
        }
    }

    fn capture_apm(&self) -> dsp::ApmConfig {
        convert::capture_apm(self.apm, self.echo_canceller)
    }

    fn capture_control(&mut self, control: CaptureControl) {
        let accepted = self
            .microphone
            .as_ref()
            .is_none_or(|microphone| microphone.capture.control(control));
        if !accepted {
            self.warn(WarningOperation::MicrophoneProcessing);
        }
    }

    fn publish_video(&mut self, generation: i64, source: VideoTrack, encoding: VideoEncoding) {
        match source {
            VideoTrack::Camera if generation > 0 => {
                self.camera = Some(VideoPublication {
                    generation,
                    encoding,
                });
            }
            VideoTrack::Screen if generation > 0 => {
                self.stop_screen();
                self.screen_publication = Some(VideoPublication {
                    generation,
                    encoding,
                });
                self.post_screen_publication_grants();
                self.post_screen_publication_limits();
            }
            VideoTrack::Camera | VideoTrack::Screen => self.warn(WarningOperation::VideoEncoder),
        }
    }

    fn set_camera_backup(&mut self, rung: Option<u8>) {
        if rung != self.camera_backup {
            self.camera_backup = rung;
            self.camera_backup_synced = false;
        }
    }

    fn set_receive_only<S: MediaSession + ?Sized>(
        &mut self,
        receive_only: bool,
        generation: i64,
        session: Option<&mut S>,
    ) {
        let generation = match convert::publish_generation(generation) {
            Ok(generation) if generation > self.publish_generation => generation,
            _ => {
                self.warn(WarningOperation::ReceiveOnly);
                return;
            }
        };
        self.publish_generation = generation;
        self.receive_only = receive_only;
        self.receive_only_synced = false;
        if receive_only {
            self.stop_publications();
        }
        self.sync_receive_only(session);
        assert!(self.publish_generation == generation);
    }

    fn stop_publications(&mut self) {
        assert!(self.receive_only);
        self.unpublish_microphone();
        self.stop_screen();
        self.camera = None;
        self.set_camera_backup(None);
        self.screen_audio = None;
        self.inputs.video.clear();
        self.inputs.screen_audio.clear();
        assert!(self.microphone.is_none());
        assert!(self.camera.is_none());
    }

    fn refuse_publish(&mut self, command: &PumpCommand) {
        assert!(self.receive_only);
        match command {
            PumpCommand::StartScreenNative { generation, .. } => {
                self.post(PumpEvent::ScreenNativeStarted {
                    generation: *generation,
                    error: Some(ScreenStartError::Failed),
                    detail: Some(SCREEN_RECEIVE_ONLY.to_owned()),
                });
            }
            _ => self.warn(WarningOperation::ReceiveOnly),
        }
    }

    fn sync_receive_only<S: MediaSession + ?Sized>(&mut self, session: Option<&mut S>) {
        if self.receive_only_synced {
            return;
        }
        let Some(session) = session else {
            return;
        };
        self.receive_only_synced = true;
        let outcome = session.set_receive_only(self.receive_only, self.publish_generation);
        self.core_input(outcome);
    }

    fn sync_video_published<S: MediaSession + ?Sized>(&mut self, session: Option<&mut S>) {
        let Some(session) = session else {
            return;
        };
        let published = [
            self.camera.is_some(),
            self.screen.is_some() || self.screen_publication.is_some(),
        ]
        .map(|published| published && !self.receive_only);
        let tracks = [core::VideoTrack::Camera, core::VideoTrack::Screen];
        for index in 0..tracks.len() {
            if self.video_published_told[index] == published[index] {
                continue;
            }
            self.video_published_told[index] = published[index];
            let outcome = session.set_video_published(tracks[index], published[index]);
            self.core_input(outcome);
        }
    }

    fn sync_camera_backup<S: MediaSession + ?Sized>(&mut self, session: Option<&mut S>) {
        if self.camera_backup_synced {
            return;
        }
        let Some(session) = session else {
            return;
        };
        self.camera_backup_synced = true;
        let outcome = session.set_camera_backup(self.camera_backup);
        self.core_input(outcome);
    }

    fn push_video<S: MediaSession + ?Sized>(
        &mut self,
        video: EncodedVideo,
        session: Option<&mut S>,
        now: Micros,
    ) {
        let EncodedVideo { meta, data } = video;
        let published = match meta.track {
            VideoTrack::Camera => self
                .camera
                .is_some_and(|camera| camera.generation == meta.generation),
            VideoTrack::Screen => match self.screen_publication {
                Some(publication) => publication.generation == meta.generation,
                None => self
                    .screen
                    .as_ref()
                    .is_some_and(|screen| screen.generation == meta.generation),
            },
        };
        let (Some(session), true) = (session, published) else {
            self.counters.video_encode_drops += 1;
            return;
        };
        let frame = convert::video_codec(meta.codec).and_then(|codec| {
            Ok(core::VideoFrame {
                track: convert::video_track(meta.track),
                layer: u8::try_from(meta.layer).map_err(|_| InputError::VideoFrame)?,
                codec,
                access_unit: &data,
                keyframe: meta.keyframe,
                rtp_timestamp: meta.rtp_timestamp,
                temporal: convert::temporal_layer(meta.temporal_id, meta.temporal_layers)?,
            })
        });
        let pushed = frame
            .map_err(|_| ())
            .and_then(|frame| session.push_video_frame(frame, now).map_err(|_| ()));
        if pushed.is_err() {
            self.counters.video_encode_drops += 1;
        }
    }

    fn target_bitrate(&mut self, track: MediaTrack, bps: u32) {
        match track {
            MediaTrack::Video {
                track: core::VideoTrack::Camera,
                layer,
            } if self.camera.is_some() => {
                let ceiling = self
                    .camera
                    .and_then(|camera| camera.encoding.max_bitrate_bps)
                    .unwrap_or(u32::MAX);
                self.post(PumpEvent::LocalVideoTargetBitrate {
                    track: VideoTrack::Camera,
                    layer: u32::from(layer),
                    bps: bps.min(ceiling),
                });
            }
            MediaTrack::Video {
                track: core::VideoTrack::Screen,
                layer,
            } => match self.screen_publication {
                Some(publication) => self.post(PumpEvent::LocalVideoTargetBitrate {
                    track: VideoTrack::Screen,
                    layer: u32::from(layer),
                    bps: bps.min(publication.encoding.max_bitrate_bps.unwrap_or(u32::MAX)),
                }),
                None => {
                    if let Some(screen) = &self.screen {
                        screen.session.set_target(bps);
                    }
                }
            },
            MediaTrack::Audio(core::AudioSource::Microphone) => {
                if let Some(microphone) = self.microphone.as_mut() {
                    microphone.target_bitrate_bps = Some(bps);
                    if let Some(encoder) = microphone.encoder.as_mut() {
                        encoder.set_bitrate(bps);
                    }
                }
            }
            _ => {}
        }
    }

    fn take_microphone<S: MediaSession + ?Sized>(
        &mut self,
        mut session: Option<&mut S>,
        now: Micros,
    ) -> bool {
        let Some(mut microphone) = self.microphone.take() else {
            return false;
        };
        let errors = microphone.capture.shared().errors();
        if errors > microphone.capture_errors_seen {
            microphone.capture_errors_seen = errors;
            self.warn(WarningOperation::MicrophoneProcessing);
        }
        let mut sent = false;
        let mut test_level = None;
        while let Some(captured) = microphone.capture.take_frame() {
            if captured.generation != microphone.generation {
                continue;
            }
            self.reach_milestone(MediaMilestone::MicLive, None);
            let frame = &captured.frame;
            if frame.speaking() != microphone.speaking {
                microphone.speaking = frame.speaking();
                self.post(PumpEvent::MicVadOpen {
                    open: microphone.speaking,
                });
            }
            if !microphone.resumed
                && let Some(session) = session.as_deref_mut()
            {
                microphone.resumed = true;
                let _ = session.resume_audio(core::AudioSource::Microphone, now);
            }
            if let Some(test) = self.mic_test.as_mut()
                && let Some(rms) = test.observe(frame, self.audio.as_mut())
            {
                test_level = Some((test.generation, rms));
            }
            let gate = self.mic_gate;
            let first_half = !microphone.second_half;
            microphone.second_half = first_half;
            let muted = self.mic_test.is_some()
                || !gate.published
                || gate.self_muted
                || !gate.speaking_intent;
            if muted && microphone.live {
                microphone.live = false;
                microphone.gate.reset();
                microphone.level_sum_squares = 0.0;
                microphone.level_samples = 0;
                if let Some(encoder) = microphone.encoder.as_mut() {
                    encoder.reset();
                }
            }
            if !muted && !microphone.live && first_half {
                microphone.live = true;
            }
            if !microphone.live {
                if !first_half && let Some(session) = session.as_deref_mut() {
                    let _ = session.skip_audio(core::AudioSource::Microphone, now);
                }
                continue;
            }
            sent |= self.encode_microphone(&mut microphone, frame, session.as_deref_mut(), now);
        }
        self.microphone = Some(microphone);
        if let Some((generation, rms)) = test_level {
            self.post(PumpEvent::MicTestLevel { generation, rms });
        }
        sent
    }

    fn encode_microphone<S: MediaSession + ?Sized>(
        &mut self,
        microphone: &mut Microphone,
        frame: &Frame10ms,
        session: Option<&mut S>,
        now: Micros,
    ) -> bool {
        let pcm = &mut microphone.pcm[..frame.pcm().len()];
        pcm.copy_from_slice(frame.pcm());
        let gate = microphone
            .gate
            .process(pcm, frame.channels(), frame.speaking());
        for &sample in pcm.iter() {
            let sample = f64::from(sample);
            microphone.level_sum_squares += if sample.abs() >= 1.0 {
                1.0
            } else if sample.is_nan() {
                0.0
            } else {
                sample * sample
            };
        }
        microphone.level_samples += pcm.len();
        let packet = &mut self.packet;
        let encoded = match microphone.encoder.as_mut() {
            Some(encoder) => encoder.encode(pcm, packet),
            None => Err(MicEncodeError),
        };
        let Some(gate) = gate else {
            if encoded.is_err() {
                self.counters.microphone_encode_drops += 1;
            }
            return false;
        };
        let level = audio_level_dbov(microphone.level_sum_squares, microphone.level_samples);
        microphone.level_sum_squares = 0.0;
        microphone.level_samples = 0;
        let length = match encoded {
            Ok(Some(length)) if (1..=OPUS_PACKET_BYTES_MAX).contains(&length) => Some(length),
            Ok(_) | Err(_) => None,
        };
        let Some(session) = session else {
            self.counters.microphone_frames_dropped += 1;
            return false;
        };
        let Some(length) = length else {
            self.counters.microphone_encode_drops += 1;
            let _ = session.skip_audio(core::AudioSource::Microphone, now);
            return false;
        };
        let pushed = session.push_voice_frame(
            VoiceFrame {
                opus: &packet[..length],
                level_dbov: level,
                gate,
            },
            now,
        );
        if pushed.is_err() {
            self.counters.microphone_frames_dropped += 1;
            return false;
        }
        if gate.is_open() {
            self.reach_milestone(MediaMilestone::FirstAudioSent, None);
        }
        true
    }

    fn publish_screen_audio(&mut self, generation: i64) {
        if generation <= 0 {
            self.warn(WarningOperation::ScreenAudioEncoder);
            return;
        }
        if self
            .screen_audio
            .as_ref()
            .is_some_and(|screen| screen.generation == generation)
        {
            return;
        }
        self.screen_audio = None;
        match self.screen_audio_encoders.create() {
            Ok(encoder) => {
                self.screen_audio = Some(ScreenAudio {
                    generation,
                    encoder,
                    encode_warned: false,
                });
            }
            Err(_) => self.warn(WarningOperation::ScreenAudioEncoder),
        }
    }

    fn take_screen_audio<S: MediaSession + ?Sized>(
        &mut self,
        mut session: Option<&mut S>,
        now: Micros,
    ) -> bool {
        let mut sent = false;
        while let Some(pcm) = self.inputs.screen_audio.pop() {
            let frames = u64::try_from(pcm.frames()).unwrap_or(u64::MAX);
            let Some(screen) = self.screen_audio.as_mut().filter(|screen| {
                pcm.generation()
                    .is_none_or(|generation| generation == screen.generation)
            }) else {
                self.counters.screen_audio_frames_dropped += frames;
                continue;
            };
            let counters = &mut self.counters;
            let mut session = session.as_deref_mut();
            let encoded = screen
                .encoder
                .push(&pcm, self.screen_audio_muted, &mut |packet| {
                    sent |= push_screen_audio_packet(session.as_deref_mut(), packet, counters, now);
                });
            if encoded.is_err() {
                self.counters.screen_audio_frames_dropped += frames;
                if !std::mem::replace(&mut screen.encode_warned, true) {
                    self.warn(WarningOperation::ScreenAudioEncoder);
                }
            }
        }
        sent
    }

    fn take_capture_stats(&mut self) {
        let latest = self.microphone.as_ref().and_then(|microphone| {
            let mut latest = None;
            while let Some(stats) = microphone.capture.take_stats() {
                latest = Some(stats);
            }
            latest
        });
        if latest.is_some() {
            self.capture_stats = latest;
        }
        if let Some(microphone) = &self.microphone {
            self.counters.observe_capture(microphone.capture.shared());
        }
        self.counters.commands_dropped_full = self.inputs.commands.dropped();
        self.counters.encoded_video_dropped_full =
            self.inputs.video.dropped() + self.screen_video_dropped;
        self.counters.screen_audio_dropped_full = self.inputs.screen_audio.dropped();
        self.counters.video_refused = self.inputs.video_refused();
    }

    fn destroy_now<S: MediaSession + ?Sized>(&mut self, session: Option<&mut S>, now: Micros) {
        self.destroyed = true;
        self.mic_test = None;
        self.unpublish_microphone();
        if let Some(screen) = self.screen.as_mut() {
            screen.session.stop_and_wait(SCREEN_SESSION_STOP_WAIT);
        }
        self.end_screen(true);
        self.wait_for_retiring_screens();
        self.screen_publication = None;
        self.camera = None;
        self.camera_backup = None;
        self.camera_backup_synced = true;
        self.screen_audio = None;
        self.playouts.clear();
        self.remote_mixes.clear();
        self.remote_lip_sync.clear();
        self.jitter_floor = Duration::ZERO;
        self.remote_video_delays.clear();
        self.stop_audio();
        self.surfaces.clear();
        self.inputs.video.clear();
        self.inputs.screen_audio.clear();
        self.plan = None;
        self.early = None;
        self.reset_moves();
        match session {
            Some(session) => session.close(now),
            None => self.connection_ended(Some(TransportEnd::Closed)),
        }
    }
}

fn push_screen_audio_packet<S: MediaSession + ?Sized>(
    session: Option<&mut S>,
    packet: ScreenAudioPacket<'_>,
    counters: &mut HostCounters,
    now: Micros,
) -> bool {
    let Some(session) = session else {
        if matches!(packet, ScreenAudioPacket::Opus { .. }) {
            counters.screen_audio_frames_dropped += SCREEN_AUDIO_PACKET_FRAMES;
        }
        return false;
    };
    match packet {
        ScreenAudioPacket::Opus { packet, level_dbov } => {
            let _ = session.set_audio_level(core::AudioSource::ScreenAudio, level_dbov);
            if session
                .push_audio_frame(core::AudioSource::ScreenAudio, packet, now)
                .is_err()
            {
                counters.screen_audio_frames_dropped += SCREEN_AUDIO_PACKET_FRAMES;
                return false;
            }
            true
        }
        ScreenAudioPacket::Silence => {
            let _ = session.skip_audio(core::AudioSource::ScreenAudio, now);
            false
        }
    }
}

fn apply_quality_input<S: MediaSession + ?Sized>(
    session: &mut S,
    command: PumpCommand,
    now: Micros,
) -> Result<(), String> {
    match command {
        PumpCommand::LocalVideoEncoder {
            track,
            layer,
            settings,
        } => {
            let layer = u8::try_from(layer).map_err(|_| InputError::VideoFrame.to_string())?;
            session
                .encoder_configured(
                    convert::video_track(track),
                    layer,
                    settings.map(convert::encoder_settings),
                    core::ResizeKeyframe::Request,
                )
                .map_err(|e| e.to_string())
        }
        PumpCommand::SetRemoteVideoGrant { key, track, grant } => {
            let peer = convert::peer(&key).map_err(|e| e.to_string())?;
            let grant = grant.map(convert::remote_video_grant);
            session
                .set_remote_video_grant(peer, convert::video_track(track), grant)
                .map_err(|e| e.to_string())
        }
        PumpCommand::SetVideoPaused { ssrc, paused } => {
            session.set_video_paused(ssrc, paused);
            Ok(())
        }
        PumpCommand::RemoteVideoDecoded {
            key,
            track,
            width,
            height,
            decode_us,
            hardware,
        } => {
            let peer = convert::peer(&key).map_err(|e| e.to_string())?;
            let timing = convert::decode_timing(decode_us, hardware);
            session.video_decoded(
                peer,
                convert::video_track(track),
                width,
                height,
                timing,
                now,
            );
            Ok(())
        }
        PumpCommand::RemoteVideoDropped { key, track, frames } => {
            let peer = convert::peer(&key).map_err(|e| e.to_string())?;
            session.video_frames_dropped(peer, convert::video_track(track), frames);
            Ok(())
        }
        PumpCommand::RequestReceiveReports { ssrcs, interval_ms } => session
            .request_receive_reports(&ssrcs, Duration::from_millis(u64::from(interval_ms)))
            .map_err(|e| e.to_string()),
        PumpCommand::SetQosVersion { version } => {
            session.set_qos_negotiation(convert::qos_negotiation(version), now);
            Ok(())
        }
        PumpCommand::SetDownlinkEstimate { bps } => {
            session.set_downlink_estimate(convert::downlink_estimate(bps), now);
            Ok(())
        }
        PumpCommand::ApplyMediaSinkState { payload } => {
            let state = core::MediaSinkState::from_json(&payload)
                .map_err(|_| core::SinkStateError::Malformed.to_string())?;
            session
                .on_media_sink_state(state)
                .map_err(|e| e.to_string())
        }
        other => unreachable!("{} is not a quality input", other.kind()),
    }
}

fn with_session<S: MediaSession + ?Sized>(
    session: Option<&mut S>,
    apply: impl FnOnce(&mut S) -> Result<(), String>,
) -> Result<(), String> {
    match session {
        Some(session) => apply(session),
        None => Err(NOT_CONNECTED.to_owned()),
    }
}

pub fn input_gain_q12(gain: f64) -> u32 {
    let gain = if gain.is_finite() {
        gain.clamp(0.0, f64::from(INPUT_GAIN_MAX))
    } else {
        1.0
    };
    input_gain_q12_from_volume(gain as f32)
}

fn audio_processing(apm: dsp::ApmConfig, os_effects: bool) -> AudioProcessing {
    AudioProcessing {
        os_effects,
        echo_reference: apm.aec_enabled,
        auto_gain: apm.agc_enabled,
    }
}

fn disconnect_reason(end: TransportEnd) -> DisconnectReason {
    match end {
        TransportEnd::Closed => DisconnectReason::Closed,
        TransportEnd::MediaUnreachable => DisconnectReason::MediaUnreachable,
        TransportEnd::ProtocolViolation => DisconnectReason::Error,
        TransportEnd::TimedOut | TransportEnd::TransportFailure => DisconnectReason::Transport,
    }
}

type PlannedConnect = (ConnectPlan, Option<Vec<u8>>, Option<PersistentPublicKey>);

fn plan_connect(request: &ConnectRequest) -> Result<PlannedConnect, InputError> {
    let target = convert::quinn_target(
        &request.quic_url,
        &request.quic_tls_authentication,
        request.packet_priority.unwrap_or(PACKET_PRIORITY_DEFAULT),
    )?;
    let local = convert::peer(&request.local_key)?;
    let ssrcs = convert::ssrc_assignments(&request.local_ssrcs)?;
    let grants = convert::layer_grants(&request.local_grants)?;
    let config = ClientConfig::new(
        convert::connect_token(&request.connect_token)?,
        convert::media_capabilities(request.media_capabilities)?,
        LocalMember {
            user_id: local.user_id,
            session_id: local.session_id,
            identity: DAVE_IDENTITY,
        },
        &ssrcs,
        &grants,
    )
    .map_err(|_| InputError::Ssrc)?
    .with_media_protection(convert::media_protection(request.media_protection))
    .with_receive_only(
        request.receive_only,
        convert::publish_generation(request.publish_generation)?,
    );
    if config.media_protection() == core::MediaProtection::Transport {
        if request.identity_persistence != IdentityPersistence::Ephemeral
            || request.identity_private_key.is_some()
        {
            return Err(InputError::Identity);
        }
        let plan = ConnectPlan {
            target,
            config,
            key: None,
        };
        return Ok((plan, None, None));
    }
    let version = max_supported_protocol_version();
    let (key, persistent_public_key) = match request.identity_persistence {
        IdentityPersistence::Ephemeral => (SignatureKey::generate(version), None),
        IdentityPersistence::Device => {
            let (Some(private_key), Some(static_client_session_id)) = (
                request.identity_private_key.as_ref(),
                request.static_client_session_id.as_deref(),
            ) else {
                return Err(InputError::Identity);
            };
            if private_key.0.len() != DAVE_PRIVATE_KEY_BYTES
                || validate_static_client_session_id(static_client_session_id).is_err()
            {
                return Err(InputError::Identity);
            }
            let key = SignatureKey::import(version, &private_key.0).ok_or(InputError::Identity)?;
            let signature = key
                .self_sign(static_client_session_id)
                .ok_or(InputError::Identity)?;
            let public_key = key.public_key().ok_or(InputError::Identity)?;
            (
                Some(key),
                Some(PersistentPublicKey {
                    key_version: DAVE_PERSISTENT_KEY_VERSION,
                    public_key: Bytes(public_key),
                    signature: Bytes(signature),
                }),
            )
        }
    };
    let key = key.ok_or(InputError::Dave)?;
    let public_key = key
        .public_key()
        .filter(|key| !key.is_empty())
        .ok_or(InputError::Dave)?;
    Ok((
        ConnectPlan {
            target,
            config,
            key: Some(key),
        },
        Some(public_key),
        persistent_public_key,
    ))
}

#[must_use]
pub fn preview_color_space(color: ColorMetadata, format: SurfacePixelFormat) -> PreviewColorSpace {
    let primaries = match color.primaries {
        ColorPrimaries::Bt709 => "bt709",
        ColorPrimaries::Bt601 => "smpte170m",
        ColorPrimaries::Bt2020 => "bt2020",
    };
    let transfer = match color.transfer {
        ColorTransfer::Bt709 => "bt709",
        ColorTransfer::Srgb => "srgb",
        ColorTransfer::Pq => "pq",
        ColorTransfer::Hlg => "hlg",
    };
    let (matrix, range) = match format {
        SurfacePixelFormat::Bgra | SurfacePixelFormat::Rgba => ("rgb", "full"),
        SurfacePixelFormat::Nv12 => (
            match color.matrix {
                ColorMatrix::Bt709 => "bt709",
                ColorMatrix::Bt601 => "smpte170m",
                ColorMatrix::Bt2020Ncl => "bt2020-ncl",
            },
            match color.range {
                ColorRange::Limited => "limited",
                ColorRange::Full => "full",
            },
        ),
    };
    PreviewColorSpace {
        primaries: primaries.to_owned(),
        transfer: transfer.to_owned(),
        matrix: matrix.to_owned(),
        range: range.to_owned(),
    }
}

#[must_use]
pub fn surface_exported(export: SurfaceExport) -> PumpEvent {
    PumpEvent::ScreenPreviewSurfaceExported {
        slot: export.slot,
        pixel_format: export.layout.format.as_str().to_owned(),
        width: export.layout.width,
        height: export.layout.height,
        visible_rect: PreviewVisibleRect {
            x: export.layout.visible.left,
            y: export.layout.visible.top,
            width: export.layout.visible.width(),
            height: export.layout.visible.height(),
        },
        color_space: preview_color_space(export.color, export.layout.format),
        nt_handle: export.nt_handle,
        modifier: export.modifier.map(|modifier| modifier.to_string()),
        planes: export
            .planes
            .iter()
            .map(|plane| PreviewSurfacePlane {
                fd_index: plane.fd_index,
                offset: plane.offset,
                stride: plane.stride,
                size: plane.size,
            })
            .collect(),
    }
}

fn audio_diagnostics() -> String {
    let backends = crate::napi::audio_backends();
    match backends.detail {
        Some(detail) => format!(
            "audio: input {}, output {}, screen audio {} ({detail})",
            backends.input, backends.output, backends.screen_audio
        ),
        None => format!(
            "audio: input {}, output {}, screen audio {}",
            backends.input, backends.output, backends.screen_audio
        ),
    }
}
