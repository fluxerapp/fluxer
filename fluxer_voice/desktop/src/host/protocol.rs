// SPDX-License-Identifier: AGPL-3.0-or-later

use napi::bindgen_prelude::{
    BigInt, Error, FromNapiValue, Result, Status, ToNapiValue, TypeName, Uint8Array,
    ValidateNapiValue, ValueType, sys,
};
use napi_derive::napi;
use zeroize::Zeroizing;

use crate::capture::linux::policy::RestoreToken;

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Bytes(pub Vec<u8>);

impl TypeName for Bytes {
    fn type_name() -> &'static str {
        "Uint8Array"
    }

    fn value_type() -> ValueType {
        ValueType::Object
    }
}

impl ValidateNapiValue for Bytes {}

impl FromNapiValue for Bytes {
    unsafe fn from_napi_value(env: sys::napi_env, napi_val: sys::napi_value) -> Result<Self> {
        let array = unsafe { Uint8Array::from_napi_value(env, napi_val) }?;
        Ok(Self(array.to_vec()))
    }
}

impl ToNapiValue for Bytes {
    unsafe fn to_napi_value(env: sys::napi_env, val: Self) -> Result<sys::napi_value> {
        unsafe { Uint8Array::to_napi_value(env, Uint8Array::new(val.0)) }
    }
}

#[derive(Clone, Default, PartialEq, Eq)]
pub struct SecretBytes(pub Zeroizing<Vec<u8>>);

impl std::fmt::Debug for SecretBytes {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "SecretBytes({} bytes)", self.0.len())
    }
}

impl TypeName for SecretBytes {
    fn type_name() -> &'static str {
        "Uint8Array"
    }

    fn value_type() -> ValueType {
        ValueType::Object
    }
}

impl ValidateNapiValue for SecretBytes {}

impl ToNapiValue for SecretBytes {
    unsafe fn to_napi_value(env: sys::napi_env, val: Self) -> Result<sys::napi_value> {
        unsafe { Uint8Array::to_napi_value(env, Uint8Array::new(val.0.to_vec())) }
    }
}

impl FromNapiValue for SecretBytes {
    unsafe fn from_napi_value(env: sys::napi_env, napi_val: sys::napi_value) -> Result<Self> {
        let array = unsafe { Uint8Array::from_napi_value(env, napi_val) }?;
        Ok(Self(Zeroizing::new(array.to_vec())))
    }
}

impl TypeName for RestoreToken {
    fn type_name() -> &'static str {
        "string"
    }

    fn value_type() -> ValueType {
        ValueType::String
    }
}

impl ValidateNapiValue for RestoreToken {}

impl FromNapiValue for RestoreToken {
    unsafe fn from_napi_value(env: sys::napi_env, napi_val: sys::napi_value) -> Result<Self> {
        let token = unsafe { String::from_napi_value(env, napi_val) }?;
        Self::parse(&token).map_err(|error| Error::new(Status::InvalidArg, error.to_string()))
    }
}

impl ToNapiValue for RestoreToken {
    unsafe fn to_napi_value(env: sys::napi_env, val: Self) -> Result<sys::napi_value> {
        unsafe { String::to_napi_value(env, val.into_string()) }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Boxed<T>(pub Box<T>);

impl<T: ToNapiValue> ToNapiValue for Boxed<T> {
    unsafe fn to_napi_value(env: sys::napi_env, val: Self) -> Result<sys::napi_value> {
        unsafe { T::to_napi_value(env, *val.0) }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub struct Id64(pub u64);

impl TypeName for Id64 {
    fn type_name() -> &'static str {
        "bigint"
    }

    fn value_type() -> ValueType {
        ValueType::BigInt
    }
}

impl ValidateNapiValue for Id64 {}

impl FromNapiValue for Id64 {
    unsafe fn from_napi_value(env: sys::napi_env, napi_val: sys::napi_value) -> Result<Self> {
        let value = unsafe { BigInt::from_napi_value(env, napi_val) }?;
        let (signed, id, lossless) = value.get_u64();
        if signed || !lossless {
            return Err(Error::new(
                Status::InvalidArg,
                "expected a bigint between 0 and 2^64 - 1",
            ));
        }
        Ok(Self(id))
    }
}

impl ToNapiValue for Id64 {
    unsafe fn to_napi_value(env: sys::napi_env, val: Self) -> Result<sys::napi_value> {
        unsafe { u64::to_napi_value(env, val.0) }
    }
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AudioSource {
    Microphone,
    ScreenAudio,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VideoTrack {
    Camera,
    Screen,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum StreamSource {
    Microphone,
    ScreenAudio,
    Camera,
    Screen,
}

#[napi(string_enum = "lowercase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ScreenEncoderMode {
    Auto,
    Hardware,
    Software,
}

#[napi(string_enum = "lowercase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MediaProtection {
    Dave,
    Transport,
}

#[napi(string_enum = "lowercase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VideoCodecName {
    Av1,
    H265,
    H264,
    Vp8,
    Vp9,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoCodecs {
    pub generation: i64,
    pub camera: VideoCodecName,
    pub screen: VideoCodecName,
    pub backup: Option<VideoCodecName>,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ScreenStartError {
    Cancelled,
    PermissionDenied,
    PortalUnavailable,
    SourceUnavailable,
    Failed,
}

#[napi(string_enum = "lowercase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum ScreenCursor {
    Always,
    Never,
    #[default]
    Auto,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ScreenCaptureNotice {
    FullscreenExclusiveStall,
    WindowMinimized,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum NsMode {
    Off,
    Rnnoise,
    DeepFilter,
}

#[napi(string_enum = "lowercase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VoiceProcessingMode {
    Voice,
    Studio,
    Custom,
}

#[napi(string_enum = "lowercase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IdentityPersistence {
    Ephemeral,
    Device,
}

#[napi(string_enum = "lowercase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AudioDeviceDirection {
    Input,
    Output,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum StreamsOutputMode {
    SameAsVoice,
    SystemDefault,
    Device,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum InputChannelSelection {
    First,
    Second,
    FirstTwo,
}

#[napi(string_enum = "lowercase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ReferenceSource {
    Loopback,
    Playout,
    Missing,
}

#[napi(string_enum = "kebab-case")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ErrorType {
    AggregateError,
    DomException,
    Error,
    NonError,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum NoiseStageFailure {
    Load,
    Runtime,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MediaMilestone {
    Dialled,
    MicLive,
    FirstAudioSent,
    FirstAudioPlayed,
    EarlyDialled,
    EarlyAdopted,
    EarlyRefused,
    FirstVideoKeyframe,
    FirstAudioDecoded,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AddressFamily {
    Ipv4,
    Ipv6,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DisconnectReason {
    Transport,
    MediaUnreachable,
    CspBlocked,
    Error,
    Closed,
    RejoinViaMainGateway,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum WarningOperation {
    CoreInput,
    MicrophoneAudioEncoder,
    MicrophoneCapture,
    MicrophonePermission,
    MicrophoneProcessing,
    ScreenAudioEncoder,
    VideoEncoder,
    RemoteAudioPlayout,
    ReceiveOnly,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum GroupFailure {
    BackendUnavailable,
    MlsRejected,
    Reset,
}

#[napi(object)]
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ParticipantKey {
    pub user_id: String,
    pub session_id: String,
}

#[napi(discriminant = "kind", discriminant_case = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SsrcKind {
    Audio { source: AudioSource },
    Video { track: VideoTrack, layer: u32 },
    Rtx { track: VideoTrack, layer: u32 },
}

#[napi(object)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SsrcAssignment {
    pub ssrc: u32,
    pub kind: SsrcKind,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LayerGrant {
    pub track: VideoTrack,
    pub layer: u32,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Degradation {
    MaintainResolution,
    MaintainFramerate,
    Balanced,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LayerLimit {
    pub track: VideoTrack,
    pub layer: u32,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
    pub max_pixels: Option<i64>,
    pub max_long_edge: Option<u32>,
    pub active: bool,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SourceLimit {
    pub source: VideoTrack,
    pub degradation: Degradation,
    pub active: bool,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MediaLimits {
    pub revision: i64,
    pub layers: Vec<LayerLimit>,
    pub sources: Vec<SourceLimit>,
    pub microphone_max_bps: Option<u32>,
    pub screen_audio_max_bps: Option<u32>,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EncoderSettings {
    pub width: u32,
    pub height: u32,
    pub framerate: u32,
    pub bitrate_bps: u32,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RemoteVideoGrant {
    pub max_width: u32,
    pub max_height: u32,
    pub max_framerate: Option<u32>,
}

#[napi(
    discriminant = "mode",
    discriminant_case = "snake_case",
    object_to_js = false
)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum QuicTls {
    CertificateHash {
        #[napi(js_name = "leafCertificateSHA256s")]
        leaf_certificate_sha256s: Vec<Bytes>,
    },
    WebPki,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EarlyConnectRequest {
    pub quic_url: String,
    pub quic_tls_authentication: QuicTls,
    pub voice_token: String,
    pub binding: String,
    pub packet_priority: Option<bool>,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, PartialEq)]
pub struct MoveRequest {
    pub move_id: String,
    pub deadline_ms: u32,
    pub quic_url: String,
    pub quic_tls_authentication: QuicTls,
    pub voice_token: String,
    pub binding: String,
    pub native_desktop: bool,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, PartialEq)]
pub struct StandbyRequest {
    pub quic_url: Option<String>,
    pub quic_tls_authentication: Option<QuicTls>,
    pub voice_token: String,
    pub binding: String,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MoveTrackSwitch {
    pub ssrc: u32,
    pub first_seq: u32,
    pub keyframe: bool,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, PartialEq)]
pub struct ConnectRequest {
    pub quic_url: String,
    pub connect_token: String,
    pub local_key: ParticipantKey,
    pub identity_persistence: IdentityPersistence,
    pub quic_tls_authentication: QuicTls,
    pub media_capabilities: i64,
    pub local_ssrcs: Vec<SsrcAssignment>,
    pub local_grants: Vec<LayerGrant>,
    pub static_client_session_id: Option<String>,
    pub identity_private_key: Option<SecretBytes>,
    pub media_protection: MediaProtection,
    pub receive_only: bool,
    pub publish_generation: i64,
    pub packet_priority: Option<bool>,
    pub self_deaf: Option<bool>,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SessionDescription {
    pub media_session_id: Id64,
    pub dave_protocol_version: u32,
    pub early_key_package: Option<bool>,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SinkWant {
    pub ssrc: u32,
    pub quality: u32,
    pub pixel_count: Option<i64>,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ApmConfig {
    pub aec_enabled: bool,
    pub high_pass_enabled: bool,
    pub agc_enabled: bool,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct VadThresholds {
    pub on: f64,
    pub off: f64,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MicGate {
    pub published: bool,
    pub self_muted: bool,
    pub speaking_intent: bool,
    pub push_to_talk: Option<bool>,
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct VideoEncoding {
    pub max_bitrate_bps: Option<u32>,
    pub max_framerate: Option<f64>,
    pub scale_resolution_down_by: Option<f64>,
}

#[napi(
    discriminant = "kind",
    discriminant_case = "camelCase",
    object_to_js = false
)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DaveInbound {
    ExecuteTransition {
        transition_id: u32,
    },
    PrepareEpoch {
        transition_id: u32,
        epoch_id: Id64,
        protocol_version: u32,
    },
    ExternalSenderPackage {
        bytes: Bytes,
    },
    Proposals {
        bytes: Bytes,
    },
    AnnounceCommit {
        transition_id: u32,
        commit: Bytes,
    },
    Welcome {
        transition_id: u32,
        welcome: Bytes,
    },
}

#[napi(
    discriminant = "kind",
    discriminant_case = "camelCase",
    object_to_js = false
)]
#[derive(Debug, Clone, PartialEq)]
pub enum PumpCommand {
    Connect {
        request: ConnectRequest,
    },
    EarlyConnect {
        request: EarlyConnectRequest,
    },
    SetSessionDescription {
        description: SessionDescription,
    },
    SetVideoCodecs {
        codecs: VideoCodecs,
    },
    SetCameraBackup {
        rung: Option<u32>,
    },
    SetSinkWants {
        wants: Vec<SinkWant>,
    },
    RecognizeParticipants {
        request_id: i64,
        keys: Vec<ParticipantKey>,
    },
    ForgetParticipant {
        request_id: i64,
        key: ParticipantKey,
    },
    SetParticipantSsrcs {
        request_id: i64,
        key: ParticipantKey,
        ssrcs: Vec<SsrcAssignment>,
    },
    AttachRemoteAudioPlayout {
        key: ParticipantKey,
        source: AudioSource,
    },
    DetachRemoteAudioPlayout {
        key: ParticipantKey,
        source: AudioSource,
    },
    SetRemoteAudioMix {
        key: ParticipantKey,
        source: AudioSource,
        volume: f64,
        muted: bool,
        pan: f64,
    },
    AttachRemoteVideoSurface {
        surface_id: i64,
        key: ParticipantKey,
        source: VideoTrack,
    },
    DetachRemoteVideoSurface {
        surface_id: i64,
    },
    DecoderNeedsKeyframe {
        key: ParticipantKey,
        track: VideoTrack,
    },
    ReportRemoteVideoDelay {
        key: ParticipantKey,
        track: VideoTrack,
        delay_us: f64,
    },
    PublishMicrophone {
        generation: i64,
        bitrate_bps: u32,
        channels: u32,
        processing_mode: VoiceProcessingMode,
        apm: ApmConfig,
        noise_mode: NsMode,
        vad: VadThresholds,
    },
    UnpublishMicrophone,
    SetMicGate {
        gate: MicGate,
    },
    SetAudioDtx {
        enabled: bool,
    },
    SetNoiseSuppression {
        mode: NsMode,
        generation: i64,
    },
    SetApmConfig {
        apm: ApmConfig,
    },
    SetVadThresholds {
        vad: VadThresholds,
    },
    SetCaptureOsEffects {
        enabled: bool,
    },
    SetMicrophoneProcessingMode {
        mode: VoiceProcessingMode,
    },
    AttachReferencePort,
    SetReferenceClock,
    SetMicrophoneClock,
    DetachReferencePort,
    PublishVideo {
        generation: i64,
        source: VideoTrack,
        capture_width: u32,
        capture_height: u32,
        framerate: f64,
        encoding: VideoEncoding,
    },
    UnpublishVideo {
        source: VideoTrack,
    },
    ReconfigureVideo {
        source: VideoTrack,
        generation: i64,
        encoding: VideoEncoding,
    },
    PublishScreenAudio {
        generation: i64,
    },
    UnpublishScreenAudio,
    SetScreenAudioMuted {
        muted: bool,
    },
    SetSelfDeaf {
        deaf: bool,
    },
    SetInputGain {
        gain: f64,
    },
    DaveControl {
        request_id: i64,
        message: DaveInbound,
    },
    Destroy,
    StartScreenNative {
        generation: i64,
        source_id: String,
        fps: u32,
        max_bitrate: u32,
        codecs: Vec<VideoCodecName>,
        max_width: Option<u32>,
        max_height: Option<u32>,
        parent_window: Option<String>,
        restore_token: Option<RestoreToken>,
        cursor: Option<ScreenCursor>,
        encoder_mode: Option<ScreenEncoderMode>,
    },
    StopScreenNative,
    SnapshotScreenFrame {
        request_id: i64,
        max_edge: u32,
    },
    SetScreenPreviewEndpoint {
        endpoint: String,
    },
    SetScreenPreviewSurfaces {
        enabled: bool,
    },
    AckScreenPreviewSurface {
        seq: u32,
    },
    RefuseScreenPreviewSurface {
        slot: u32,
    },
    SetAudioDevice {
        direction: AudioDeviceDirection,
        device_id: Option<String>,
        label: Option<String>,
        input_channels: Option<InputChannelSelection>,
    },
    SetStreamsOutput {
        mode: StreamsOutputMode,
        device_id: Option<String>,
        label: Option<String>,
    },
    ReplaceMediaLimits {
        limits: MediaLimits,
    },
    SetMicrophoneBitrate {
        bitrate_bps: u32,
    },
    LocalVideoEncoder {
        track: VideoTrack,
        layer: u32,
        settings: Option<EncoderSettings>,
    },
    SetRemoteVideoGrant {
        key: ParticipantKey,
        track: VideoTrack,
        grant: Option<RemoteVideoGrant>,
    },
    SetVideoPaused {
        ssrc: u32,
        paused: bool,
    },
    RemoteVideoDecoded {
        key: ParticipantKey,
        track: VideoTrack,
        width: u32,
        height: u32,
        decode_us: Option<u32>,
        hardware: Option<bool>,
    },
    RemoteVideoDropped {
        key: ParticipantKey,
        track: VideoTrack,
        frames: u32,
    },
    RequestReceiveReports {
        ssrcs: Vec<u32>,
        interval_ms: u32,
    },
    SetQosVersion {
        version: u32,
    },
    SetDownlinkEstimate {
        bps: Option<f64>,
    },
    ApplyMediaSinkState {
        payload: String,
    },
    BeginMove {
        request: MoveRequest,
    },
    BindMove {
        move_id: String,
        bound: bool,
        leaf_index: u32,
        epoch: Id64,
        transition_id: u32,
    },
    SwitchMoveSignalling {
        move_id: String,
        last_seq: u32,
    },
    SwitchMoveTracks {
        move_id: String,
        tracks: Vec<MoveTrackSwitch>,
    },
    CancelMove {
        move_id: String,
    },
    SetStandby {
        standby: Option<StandbyRequest>,
    },
    SetReceiveOnly {
        receive_only: bool,
        generation: i64,
    },
    StartMicTest {
        generation: i64,
        channels: u32,
        apm: ApmConfig,
        noise_mode: NsMode,
        vad: VadThresholds,
        monitor: bool,
        monitor_gain: f64,
        monitor_delay_ms: u32,
    },
    SetMicTestMonitor {
        monitor: bool,
        monitor_gain: f64,
    },
    StopMicTest {
        generation: i64,
    },
    DirectPrepare {
        payload: String,
    },
    DirectRemoteOffer {
        payload: String,
    },
    DirectRemoteCandidate {
        payload: String,
    },
    DirectIceServers {
        payload: String,
    },
    DirectGrant {
        payload: String,
    },
    DirectSwitch {
        payload: String,
    },
    DirectEnd {
        payload: String,
    },
    DirectConsent {
        consent: bool,
        relay_only: bool,
    },
    DirectClose {
        direct_id: String,
        generation: u32,
    },
    DirectWants {
        payload: String,
    },
}

pub const PUMP_COMMAND_KINDS: [&str; 79] = [
    "connect",
    "earlyConnect",
    "setSessionDescription",
    "setVideoCodecs",
    "setCameraBackup",
    "setSinkWants",
    "recognizeParticipants",
    "forgetParticipant",
    "setParticipantSsrcs",
    "attachRemoteAudioPlayout",
    "detachRemoteAudioPlayout",
    "setRemoteAudioMix",
    "attachRemoteVideoSurface",
    "detachRemoteVideoSurface",
    "decoderNeedsKeyframe",
    "reportRemoteVideoDelay",
    "publishMicrophone",
    "unpublishMicrophone",
    "setMicGate",
    "setAudioDtx",
    "setNoiseSuppression",
    "setApmConfig",
    "setVadThresholds",
    "setCaptureOsEffects",
    "setMicrophoneProcessingMode",
    "attachReferencePort",
    "setReferenceClock",
    "setMicrophoneClock",
    "detachReferencePort",
    "publishVideo",
    "unpublishVideo",
    "reconfigureVideo",
    "publishScreenAudio",
    "unpublishScreenAudio",
    "setScreenAudioMuted",
    "setSelfDeaf",
    "setInputGain",
    "daveControl",
    "destroy",
    "startScreenNative",
    "stopScreenNative",
    "snapshotScreenFrame",
    "setScreenPreviewEndpoint",
    "setScreenPreviewSurfaces",
    "ackScreenPreviewSurface",
    "refuseScreenPreviewSurface",
    "setAudioDevice",
    "setStreamsOutput",
    "replaceMediaLimits",
    "setMicrophoneBitrate",
    "localVideoEncoder",
    "setRemoteVideoGrant",
    "setVideoPaused",
    "remoteVideoDecoded",
    "remoteVideoDropped",
    "requestReceiveReports",
    "setQosVersion",
    "setDownlinkEstimate",
    "applyMediaSinkState",
    "beginMove",
    "bindMove",
    "switchMoveSignalling",
    "switchMoveTracks",
    "cancelMove",
    "setStandby",
    "setReceiveOnly",
    "startMicTest",
    "setMicTestMonitor",
    "stopMicTest",
    "directPrepare",
    "directRemoteOffer",
    "directRemoteCandidate",
    "directIceServers",
    "directGrant",
    "directSwitch",
    "directEnd",
    "directConsent",
    "directClose",
    "directWants",
];

impl PumpCommand {
    #[must_use]
    pub fn kind(&self) -> &'static str {
        match self {
            Self::Connect { .. } => "connect",
            Self::EarlyConnect { .. } => "earlyConnect",
            Self::SetSessionDescription { .. } => "setSessionDescription",
            Self::SetVideoCodecs { .. } => "setVideoCodecs",
            Self::SetCameraBackup { .. } => "setCameraBackup",
            Self::SetSinkWants { .. } => "setSinkWants",
            Self::RecognizeParticipants { .. } => "recognizeParticipants",
            Self::ForgetParticipant { .. } => "forgetParticipant",
            Self::SetParticipantSsrcs { .. } => "setParticipantSsrcs",
            Self::AttachRemoteAudioPlayout { .. } => "attachRemoteAudioPlayout",
            Self::DetachRemoteAudioPlayout { .. } => "detachRemoteAudioPlayout",
            Self::SetRemoteAudioMix { .. } => "setRemoteAudioMix",
            Self::AttachRemoteVideoSurface { .. } => "attachRemoteVideoSurface",
            Self::DetachRemoteVideoSurface { .. } => "detachRemoteVideoSurface",
            Self::DecoderNeedsKeyframe { .. } => "decoderNeedsKeyframe",
            Self::ReportRemoteVideoDelay { .. } => "reportRemoteVideoDelay",
            Self::PublishMicrophone { .. } => "publishMicrophone",
            Self::UnpublishMicrophone => "unpublishMicrophone",
            Self::SetMicGate { .. } => "setMicGate",
            Self::SetAudioDtx { .. } => "setAudioDtx",
            Self::SetNoiseSuppression { .. } => "setNoiseSuppression",
            Self::SetApmConfig { .. } => "setApmConfig",
            Self::SetVadThresholds { .. } => "setVadThresholds",
            Self::SetCaptureOsEffects { .. } => "setCaptureOsEffects",
            Self::SetMicrophoneProcessingMode { .. } => "setMicrophoneProcessingMode",
            Self::AttachReferencePort => "attachReferencePort",
            Self::SetReferenceClock => "setReferenceClock",
            Self::SetMicrophoneClock => "setMicrophoneClock",
            Self::DetachReferencePort => "detachReferencePort",
            Self::PublishVideo { .. } => "publishVideo",
            Self::UnpublishVideo { .. } => "unpublishVideo",
            Self::ReconfigureVideo { .. } => "reconfigureVideo",
            Self::PublishScreenAudio { .. } => "publishScreenAudio",
            Self::UnpublishScreenAudio => "unpublishScreenAudio",
            Self::SetScreenAudioMuted { .. } => "setScreenAudioMuted",
            Self::SetSelfDeaf { .. } => "setSelfDeaf",
            Self::SetInputGain { .. } => "setInputGain",
            Self::DaveControl { .. } => "daveControl",
            Self::Destroy => "destroy",
            Self::StartScreenNative { .. } => "startScreenNative",
            Self::StopScreenNative => "stopScreenNative",
            Self::SnapshotScreenFrame { .. } => "snapshotScreenFrame",
            Self::SetScreenPreviewEndpoint { .. } => "setScreenPreviewEndpoint",
            Self::SetScreenPreviewSurfaces { .. } => "setScreenPreviewSurfaces",
            Self::AckScreenPreviewSurface { .. } => "ackScreenPreviewSurface",
            Self::RefuseScreenPreviewSurface { .. } => "refuseScreenPreviewSurface",
            Self::SetAudioDevice { .. } => "setAudioDevice",
            Self::SetStreamsOutput { .. } => "setStreamsOutput",
            Self::ReplaceMediaLimits { .. } => "replaceMediaLimits",
            Self::SetMicrophoneBitrate { .. } => "setMicrophoneBitrate",
            Self::LocalVideoEncoder { .. } => "localVideoEncoder",
            Self::SetRemoteVideoGrant { .. } => "setRemoteVideoGrant",
            Self::SetVideoPaused { .. } => "setVideoPaused",
            Self::RemoteVideoDecoded { .. } => "remoteVideoDecoded",
            Self::RemoteVideoDropped { .. } => "remoteVideoDropped",
            Self::RequestReceiveReports { .. } => "requestReceiveReports",
            Self::SetQosVersion { .. } => "setQosVersion",
            Self::SetDownlinkEstimate { .. } => "setDownlinkEstimate",
            Self::ApplyMediaSinkState { .. } => "applyMediaSinkState",
            Self::BeginMove { .. } => "beginMove",
            Self::BindMove { .. } => "bindMove",
            Self::SwitchMoveSignalling { .. } => "switchMoveSignalling",
            Self::SwitchMoveTracks { .. } => "switchMoveTracks",
            Self::CancelMove { .. } => "cancelMove",
            Self::SetStandby { .. } => "setStandby",
            Self::SetReceiveOnly { .. } => "setReceiveOnly",
            Self::StartMicTest { .. } => "startMicTest",
            Self::SetMicTestMonitor { .. } => "setMicTestMonitor",
            Self::StopMicTest { .. } => "stopMicTest",
            Self::DirectPrepare { .. } => "directPrepare",
            Self::DirectRemoteOffer { .. } => "directRemoteOffer",
            Self::DirectRemoteCandidate { .. } => "directRemoteCandidate",
            Self::DirectIceServers { .. } => "directIceServers",
            Self::DirectGrant { .. } => "directGrant",
            Self::DirectSwitch { .. } => "directSwitch",
            Self::DirectEnd { .. } => "directEnd",
            Self::DirectConsent { .. } => "directConsent",
            Self::DirectClose { .. } => "directClose",
            Self::DirectWants { .. } => "directWants",
        }
    }
}

#[napi(object, object_to_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EncodedVideoMeta {
    pub track: VideoTrack,
    pub layer: u32,
    pub codec: u32,
    pub keyframe: bool,
    pub rtp_timestamp: u32,
    pub generation: i64,
    pub temporal_id: Option<u32>,
    pub temporal_layers: Option<u32>,
}

#[napi(
    discriminant = "kind",
    discriminant_case = "camelCase",
    object_from_js = false
)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DaveOutbound {
    KeyPackage { bytes: Bytes },
    CommitWelcome { bytes: Bytes },
    TransitionReady { transition_id: u32 },
    InvalidCommitWelcome { transition_id: u32 },
}

#[napi(object, object_from_js = false, use_nullable = true)]
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct SessionStats {
    pub datagrams_received: f64,
    pub datagrams_dropped_malformed: f64,
    pub datagrams_dropped_early: f64,
    pub datagrams_dropped_send_full: f64,
    pub keyframe_streams_received: f64,
    pub keyframe_streams_dropped: f64,
    pub keyframe_requests_received: f64,
    pub events_dropped: f64,
    pub audio_packets_sent: f64,
    pub video_packets_sent: f64,
    pub keyframe_streams_queued: f64,
    pub video_frames_dropped: f64,
    pub datagrams_dropped_paced: f64,
    pub retransmits_sent: f64,
    pub retransmits_refused_budget: f64,
    pub dave: DaveStats,
    pub path_rtt_ms: Option<f64>,
    pub uplink: UplinkStats,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct UplinkStats {
    pub reports_received: f64,
    pub audio_packets_expected: f64,
    pub audio_packets_lost: f64,
    pub video_packets_expected: f64,
    pub video_packets_lost: f64,
    pub audio_jitter_ms: f64,
    pub video_jitter_ms: f64,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct DaveStats {
    pub epoch: f64,
    pub protocol_version: f64,
    pub transitions: f64,
    pub group_resets: f64,
    pub group_failures: f64,
    pub messages_rejected: f64,
    pub encrypt_failures: f64,
    pub decrypt_failures_unkeyed: f64,
    pub decrypt_failures_unmapped: f64,
    pub decrypt_failures_undecryptable: f64,
}

#[napi(object, object_from_js = false, use_nullable = true)]
#[derive(Debug, Clone, PartialEq)]
pub struct StreamStats {
    pub key: ParticipantKey,
    pub source: StreamSource,
    pub ssrc: u32,
    pub layer: Option<u32>,
    pub packets_received: f64,
    pub packets_lost: f64,
    pub jitter_ms: f64,
    pub frames_received: f64,
    pub frames_concealed: f64,
    pub frames_dropped: f64,
    pub decrypt_failures: f64,
    pub av_offset_ms: Option<f64>,
    pub transit_ms: Option<f64>,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, PartialEq)]
pub struct PlayoutStats {
    pub key: ParticipantKey,
    pub source: StreamSource,
    pub emitted_samples: f64,
    pub concealed_samples: f64,
    pub silent_concealed_samples: f64,
    pub concealment_events: f64,
    pub inserted_samples_for_deceleration: f64,
    pub removed_samples_for_acceleration: f64,
    pub interruptions: f64,
    pub interruption_micros: f64,
    pub jitter_buffer_emitted_samples: f64,
    pub jitter_buffer_delay_micros: f64,
    pub jitter_buffer_target_micros: f64,
    pub jitter_buffer_minimum_micros: f64,
    pub sample_rate_hz: f64,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct OutputStats {
    pub latency_ms: f64,
    pub underrun_ms: f64,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, PartialEq)]
pub struct StreamDecodeDrops {
    pub key: ParticipantKey,
    pub source: StreamSource,
    pub drops: f64,
}

#[napi(object, object_from_js = false, use_nullable = true)]
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct AecMetrics {
    pub echo_return_loss_db: Option<f64>,
    pub echo_return_loss_enhancement_db: Option<f64>,
    pub delay_ms: Option<f64>,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct CaptureStats {
    pub frames: f64,
    pub aec: AecMetrics,
    pub reference: ReferenceSource,
    pub noise: NsMode,
    pub speaking: bool,
    pub voice_probability: f64,
    pub dropped_reference_frames: f64,
    pub dropped_output_frames: f64,
    pub sanitized_samples: f64,
    pub silenced_frames: f64,
    pub noise_stage_errors: f64,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct HostStats {
    pub datagrams_dropped_full: f64,
    pub datagram_write_failures: f64,
    pub datagram_bytes_sent: f64,
    pub datagram_bytes_received: f64,
    pub remote_audio_frames: f64,
    pub remote_audio_frames_lost: f64,
    pub microphone_frames_dropped: f64,
    pub microphone_encode_drops: f64,
    pub video_encode_drops: f64,
    pub remote_audio_playout_drops: f64,
    pub remote_video_decode_drops: f64,
    pub remote_video_paint_failures: f64,
    pub remote_video_frame_port_drops: f64,
    pub reference_frames_dropped: f64,
    pub denoise_frames_dropped: f64,
    pub commands_dropped_full: f64,
    pub events_dropped_full: f64,
    pub capture_input_dropped_full: f64,
    pub encoded_video_dropped_full: f64,
    pub screen_audio_frames_dropped: f64,
    pub screen_audio_dropped_full: f64,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct PreviewSurfaceStats {
    pub announced: f64,
    pub acked: f64,
    pub skipped_busy: f64,
    pub ack_timeouts: f64,
    pub exported: f64,
    pub export_failures: f64,
    pub retired: f64,
    pub refused: f64,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, PartialEq)]
pub struct ScreenStats {
    pub fps_requested: f64,
    pub fps_encoding: f64,
    pub fps_achieved: f64,
    pub encoder: String,
    pub codec: VideoCodecName,
    pub hardware: bool,
    pub width: f64,
    pub height: f64,
    pub preview_surfaces: PreviewSurfaceStats,
    pub encoder_drops: f64,
    pub frames_encoded: f64,
    pub total_encode_time_ms: f64,
    pub hardware_gpu_scheduling: String,
    pub gpu_scheduling_class: Option<String>,
}

#[napi(object, object_from_js = false, use_nullable = true)]
#[derive(Debug, Clone, PartialEq)]
pub struct EngineStats {
    pub session: SessionStats,
    pub streams: Vec<StreamStats>,
    pub decode_drops: Vec<StreamDecodeDrops>,
    pub playout: Vec<PlayoutStats>,
    pub output: Option<OutputStats>,
    pub capture: Option<CaptureStats>,
    pub host: HostStats,
    pub noise_diagnostics: Option<String>,
    pub aec_diagnostics: Option<String>,
    pub audio_diagnostics: Option<String>,
    pub capture_processing: Option<CaptureProcessingStats>,
    pub screen: Option<ScreenStats>,
}

#[napi(object, object_from_js = false, use_nullable = true)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CaptureProcessingStats {
    pub input_channels: String,
    pub device_channels: u32,
    pub mode: String,
    pub os_effects_requested: bool,
    pub raw_processing_supported: Option<bool>,
    pub effects_probe: String,
    pub os_echo_cancellation: bool,
    pub os_noise_suppression: bool,
    pub os_automatic_gain_control: bool,
    pub os_deep_noise_suppression: bool,
    pub ducking_other_streams: String,
    pub ducking_session: String,
    pub ducking_error_code: Option<i32>,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PersistentPublicKey {
    pub key_version: u32,
    pub public_key: Bytes,
    pub signature: Bytes,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PreviewColorSpace {
    pub primaries: String,
    pub transfer: String,
    pub matrix: String,
    pub range: String,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PreviewVisibleRect {
    pub x: u32,
    pub y: u32,
    pub width: u32,
    pub height: u32,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PreviewSurfacePlane {
    pub fd_index: u32,
    pub offset: u32,
    pub stride: u32,
    pub size: u32,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct AckLayer {
    pub track: VideoTrack,
    pub layer: u32,
    pub ssrc: u32,
    pub width: u32,
    pub height: u32,
    pub framerate: u32,
    pub bitrate_bps: u32,
}

#[napi(object, object_from_js = false, use_nullable = true)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct LocalLayerGrant {
    pub layer: u32,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
    pub max_pixels: Option<f64>,
    pub max_long_edge: Option<u32>,
    pub active: bool,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct EncodeLimits {
    pub max_pixels: f64,
    pub max_long_edge: u32,
    pub max_framerate: u32,
    pub degradation: Degradation,
    pub active: bool,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CpuPressure {
    Nominal,
    Fair,
    Serious,
    Critical,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ReceiveBudget {
    pub max_live_videos: u32,
    pub max_decoded_pixels_per_second: f64,
    pub cpu_pressure: CpuPressure,
}

#[napi(string_enum = "camelCase")]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RemoteVideoSinkState {
    Forwarded,
    Paused,
}

#[napi(object, object_from_js = false, use_nullable = true)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RemoteVideoSink {
    pub key: ParticipantKey,
    pub track: VideoTrack,
    pub ssrc: u32,
    pub state: RemoteVideoSinkState,
    pub rid: Option<String>,
}

#[napi(object, object_from_js = false)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ReceiveReport {
    pub ssrc: u32,
    pub decoded_width: u32,
    pub decoded_height: u32,
    pub decoded_fps: u32,
    pub frames_dropped: f64,
}

#[napi(
    discriminant = "kind",
    discriminant_case = "camelCase",
    object_from_js = false,
    use_nullable = true
)]
#[derive(Debug, Clone, PartialEq)]
pub enum PumpEvent {
    SessionOpened,
    MediaMilestone {
        milestone: MediaMilestone,
        family: Option<AddressFamily>,
    },
    Connected,
    ConnectFailed {
        error_type: Option<ErrorType>,
        reason: DisconnectReason,
    },
    MediaWarning {
        operation: WarningOperation,
        error_type: ErrorType,
    },
    MediaWarningCleared {
        operation: WarningOperation,
    },
    Disconnected {
        reason: DisconnectReason,
    },
    MicVadOpen {
        open: bool,
    },
    RemoteSpeaking {
        key: ParticipantKey,
        source: StreamSource,
        speaking: bool,
    },
    MicTestLevel {
        generation: i64,
        rms: f64,
    },
    MicTestEnded {
        generation: i64,
    },
    EnhancedNoiseAvailability {
        available: bool,
    },
    NoiseSuppressionFallback {
        generation: i64,
        active: bool,
    },
    NoiseStageFailed {
        error_type: ErrorType,
        stage: NoiseStageFailure,
        reason: Option<String>,
    },
    Stats {
        stats: Boxed<EngineStats>,
    },
    DaveOutbound {
        message: DaveOutbound,
    },
    DaveControlResult {
        request_id: i64,
        error_type: Option<ErrorType>,
    },
    DaveEpochAuthenticator {
        bytes: Bytes,
    },
    DaveStreamPreviewSecret {
        epoch: Id64,
        secret: SecretBytes,
        members_added: bool,
    },
    DavePeerIdentity {
        key: ParticipantKey,
        public_key: Bytes,
    },
    DaveLocalIdentity {
        public_key: Bytes,
        persistent_public_key: Option<PersistentPublicKey>,
    },
    DaveGroupKeyed,
    DaveGroupFailed {
        reason: GroupFailure,
        detail: Option<String>,
    },
    ParticipantStateResult {
        request_id: i64,
        error: Option<String>,
    },
    RemoteVideoAccessUnit {
        key: ParticipantKey,
        track: VideoTrack,
        codec: u32,
        data: Bytes,
        keyframe: bool,
        rtp_timestamp: u32,
    },
    RemoteVideoPlayoutDelay {
        key: ParticipantKey,
        track: VideoTrack,
        minimum_us: f64,
    },
    LocalVideoTargetBitrate {
        track: VideoTrack,
        layer: u32,
        bps: u32,
    },
    LocalVideoKeyframeRequest {
        track: VideoTrack,
        layer: u32,
    },
    LocalVideoReadableEnded {
        source: VideoTrack,
        generation: i64,
    },
    LocalVideoEncodeFailed {
        source: VideoTrack,
        generation: i64,
        detail: String,
        codecs: Vec<VideoCodecName>,
    },
    LocalVideoRateLowered {
        source: VideoTrack,
        generation: i64,
        framerate: u32,
    },
    LocalVideoRateReset {
        source: VideoTrack,
        generation: i64,
    },
    ScreenNativeStarted {
        generation: i64,
        error: Option<ScreenStartError>,
        detail: Option<String>,
    },
    ScreenRestoreToken {
        source_id: String,
        restore_token: Option<RestoreToken>,
    },
    ScreenCaptureNotice {
        generation: i64,
        notice: Option<ScreenCaptureNotice>,
    },
    ScreenPreviewFrame {
        request_id: i64,
        width: u32,
        height: u32,
        rgba: Option<Bytes>,
    },
    ScreenPreviewSurfaceExported {
        slot: u32,
        pixel_format: String,
        width: u32,
        height: u32,
        visible_rect: PreviewVisibleRect,
        color_space: PreviewColorSpace,
        nt_handle: Option<i64>,
        modifier: Option<String>,
        planes: Vec<PreviewSurfacePlane>,
    },
    ScreenPreviewSurfaceRetired {
        slot: u32,
    },
    ScreenPreviewSurface {
        generation: i64,
        slot: u32,
        seq: u32,
        timestamp_us: f64,
        width: u32,
        height: u32,
    },
    Unsupported {
        command: String,
        generation: Option<i64>,
    },
    MediaLimitsAck {
        revision: i64,
        applied: bool,
        layers: Vec<AckLayer>,
    },
    LocalVideoGrants {
        track: VideoTrack,
        grants: Vec<LocalLayerGrant>,
    },
    LocalVideoEncodeLimits {
        track: VideoTrack,
        limits: EncodeLimits,
    },
    RemoteVideoRefused {
        key: ParticipantKey,
        track: VideoTrack,
        max_pixel_count: f64,
    },
    RemoteVideoRestored {
        key: ParticipantKey,
        track: VideoTrack,
    },
    ReceiveReports {
        reports: Vec<ReceiveReport>,
    },
    ReceiveBudget {
        budget: ReceiveBudget,
    },
    RemoteVideoSinks {
        revision: f64,
        sinks: Vec<RemoteVideoSink>,
    },
    MoveStatus {
        move_id: String,
        state: String,
        reason: Option<String>,
        rtt_ms: Option<u32>,
        gap_audio_ms: Option<u32>,
        gap_video_ms: Option<u32>,
        overlap_ms: Option<u32>,
    },
    MoveRequestTracks {
        move_id: String,
        ssrcs: Vec<u32>,
    },
    MoveSourceSwitched {
        ssrc: u32,
    },
    MoveUplinkSwitched {
        track: VideoTrack,
    },
    MovePayloadMismatch {
        ssrc: u32,
        video: bool,
    },
    MoveCompleted {
        move_id: String,
    },
    MoveAborted {
        move_id: String,
        reason: String,
    },
    MoveDetached,
    MoveReattached,
    MoveRefused {
        move_id: String,
        error: String,
    },
    DirectLocalOffer {
        payload: String,
    },
    DirectLocalCandidate {
        payload: String,
    },
    DirectStatus {
        payload: String,
    },
    DirectSupported {
        supported: bool,
    },
}
