// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::dsp::{NsMode, ReferenceSource};
use fluxer_voice_client_core::voice::VoiceGate;
use std::time::Duration;

use fluxer_voice_client_core::{
    AudioSource, DecodeTiming, DegradationPreference, GroupFailure, LimitsError, MediaError,
    RemoteVideoSinkState, SinkStateError, SsrcKind, TemporalLayer, TransportEnd, TransportKind,
    VideoTrack,
};

const LAYER_MASK: u32 = 0x0f;
const SCREEN_BIT: u32 = 0x10;
const CLASS_MASK: u32 = 0x60;
const CLASS_AUDIO: u32 = 0x00;
const CLASS_VIDEO: u32 = 0x20;
const CLASS_RTX: u32 = 0x40;
const TEMPORAL_ID_MASK: u8 = 0x0f;
const TEMPORAL_COUNT_MASK: u8 = 0x70;
const TEMPORAL_COUNT_SHIFT: u8 = 4;
const KEYFRAME_BIT: u8 = 0x80;
const DECODED_HARDWARE_BIT: u32 = 0x8000_0000;
const DECODED_SCREEN_BIT: u32 = 0x4000_0000;
const DECODED_MICROS_MASK: u32 = !(DECODED_HARDWARE_BIT | DECODED_SCREEN_BIT);

pub(crate) const SEND_ERROR_FULL: u8 = 0;
pub(crate) const MEDIA_ERROR_INVALID_FRAME: &str = "invalidFrame";

fn audio_source_from_screen(screen: bool) -> AudioSource {
    if screen {
        AudioSource::ScreenAudio
    } else {
        AudioSource::Microphone
    }
}

pub(crate) fn track_from_screen(screen: bool) -> VideoTrack {
    if screen {
        VideoTrack::Screen
    } else {
        VideoTrack::Camera
    }
}

pub(crate) fn decoded_frame(code: u32) -> (VideoTrack, DecodeTiming) {
    let timing = DecodeTiming {
        decode_time: Duration::from_micros(u64::from(code & DECODED_MICROS_MASK)),
        hardware: code & DECODED_HARDWARE_BIT != 0,
    };
    (track_from_screen(code & DECODED_SCREEN_BIT != 0), timing)
}

fn layer_of(code: u32) -> Option<u8> {
    u8::try_from(code & LAYER_MASK).ok()
}

pub(crate) fn ssrc_kind(code: u32) -> Option<SsrcKind> {
    if code & !(LAYER_MASK | SCREEN_BIT | CLASS_MASK) != 0 {
        return None;
    }
    let screen = code & SCREEN_BIT != 0;
    let layer = layer_of(code)?;
    match code & CLASS_MASK {
        CLASS_AUDIO if layer == 0 => Some(SsrcKind::Audio(audio_source_from_screen(screen))),
        CLASS_VIDEO => Some(SsrcKind::Video {
            track: track_from_screen(screen),
            layer,
        }),
        CLASS_RTX => Some(SsrcKind::Rtx {
            track: track_from_screen(screen),
            layer,
        }),
        _ => None,
    }
}

pub(crate) fn video_layer(code: u32) -> Option<(VideoTrack, u8)> {
    match ssrc_kind(code)? {
        SsrcKind::Video { track, layer } => Some((track, layer)),
        SsrcKind::Audio(_) | SsrcKind::Rtx { .. } => None,
    }
}

pub(crate) fn video_frame_kind(code: u8) -> Option<(bool, TemporalLayer)> {
    let temporal = TemporalLayer::new(
        code & TEMPORAL_ID_MASK,
        (code & TEMPORAL_COUNT_MASK) >> TEMPORAL_COUNT_SHIFT,
    )?;
    Some((code & KEYFRAME_BIT != 0, temporal))
}

pub(crate) fn transport_kind(code: u8) -> Option<TransportKind> {
    match code {
        0 => Some(TransportKind::NativeQuic),
        1 => Some(TransportKind::WebTransport),
        _ => None,
    }
}

pub(crate) fn transport_end(code: u8) -> Option<TransportEnd> {
    match code {
        0 => Some(TransportEnd::Closed),
        1 => Some(TransportEnd::TimedOut),
        2 => Some(TransportEnd::TransportFailure),
        3 => Some(TransportEnd::MediaUnreachable),
        4 => Some(TransportEnd::ProtocolViolation),
        _ => None,
    }
}

pub(crate) fn voice_gate(code: u8) -> Option<VoiceGate> {
    match code {
        0 => Some(VoiceGate::Closed),
        1 => Some(VoiceGate::Onset),
        2 => Some(VoiceGate::Open),
        _ => None,
    }
}

pub(crate) fn voice_gate_code(gate: VoiceGate) -> u8 {
    match gate {
        VoiceGate::Closed => 0,
        VoiceGate::Onset => 1,
        VoiceGate::Open => 2,
    }
}

pub(crate) fn audio_source(code: u8) -> Option<AudioSource> {
    match code {
        0 => Some(AudioSource::Microphone),
        1 => Some(AudioSource::ScreenAudio),
        _ => None,
    }
}

pub(crate) fn reference_source(code: u8) -> Option<ReferenceSource> {
    match code {
        0 => Some(ReferenceSource::Loopback),
        1 => Some(ReferenceSource::Playout),
        2 => Some(ReferenceSource::Missing),
        _ => None,
    }
}

pub(crate) fn ns_mode(code: u8) -> Option<NsMode> {
    match code {
        0 => Some(NsMode::Off),
        1 => Some(NsMode::Rnnoise),
        2 => Some(NsMode::DeepFilter),
        _ => None,
    }
}

pub(crate) fn media_error(error: MediaError) -> &'static str {
    match error {
        MediaError::NotConnected => "notConnected",
        MediaError::NotKeyed => "notKeyed",
        MediaError::UnassignedSource => "unassignedSource",
        MediaError::ProtectionFailed => "protectionFailed",
        MediaError::InvalidFrame => MEDIA_ERROR_INVALID_FRAME,
        MediaError::InvalidAudioLevel => "invalidAudioLevel",
        MediaError::KeyframeRequired => "keyframeRequired",
        MediaError::QueueFull => "queueFull",
        MediaError::SessionEnded => "sessionEnded",
        MediaError::ReceiveOnly => "receiveOnly",
        _ => "mediaFailed",
    }
}

pub(crate) fn transport_end_name(end: TransportEnd) -> &'static str {
    match end {
        TransportEnd::Closed => "closed",
        TransportEnd::TimedOut => "timedOut",
        TransportEnd::TransportFailure => "transportFailure",
        TransportEnd::MediaUnreachable => "mediaUnreachable",
        TransportEnd::ProtocolViolation => "protocolViolation",
    }
}

pub(crate) fn audio_source_name(source: AudioSource) -> &'static str {
    match source {
        AudioSource::Microphone => "microphone",
        AudioSource::ScreenAudio => "screenAudio",
    }
}

pub(crate) fn video_track_name(track: VideoTrack) -> &'static str {
    match track {
        VideoTrack::Camera => "camera",
        VideoTrack::Screen => "screen",
    }
}

pub(crate) fn degradation(code: u8) -> Option<DegradationPreference> {
    match code {
        0 => Some(DegradationPreference::MaintainResolution),
        1 => Some(DegradationPreference::MaintainFramerate),
        2 => Some(DegradationPreference::Balanced),
        _ => None,
    }
}

pub(crate) fn degradation_name(preference: DegradationPreference) -> &'static str {
    match preference {
        DegradationPreference::MaintainResolution => "maintainResolution",
        DegradationPreference::MaintainFramerate => "maintainFramerate",
        DegradationPreference::Balanced => "balanced",
    }
}

pub(crate) fn limits_error(error: LimitsError) -> &'static str {
    match error {
        LimitsError::InvalidLimits => "invalidLimits",
        LimitsError::StaleRevision => "staleRevision",
        LimitsError::SessionEnded => "sessionEnded",
        _ => "invalidLimits",
    }
}

pub(crate) fn sink_state_error(error: SinkStateError) -> &'static str {
    match error {
        SinkStateError::Malformed => "malformedSinkState",
        SinkStateError::NotNegotiated => "sinkStateNotNegotiated",
        SinkStateError::StaleRevision => "staleRevision",
        SinkStateError::SessionEnded => "sessionEnded",
        _ => "malformedSinkState",
    }
}

pub(crate) fn sink_state_name(state: &RemoteVideoSinkState) -> &'static str {
    match state {
        RemoteVideoSinkState::Forwarded { .. } => "forwarded",
        RemoteVideoSinkState::Paused => "paused",
    }
}

pub(crate) fn group_failure_name(reason: GroupFailure) -> &'static str {
    match reason {
        GroupFailure::BackendUnavailable => "backendUnavailable",
        GroupFailure::MlsRejected => "mlsRejected",
        GroupFailure::Reset => "reset",
        _ => "mlsRejected",
    }
}

pub(crate) fn reference_name(source: ReferenceSource) -> &'static str {
    match source {
        ReferenceSource::Loopback => "loopback",
        ReferenceSource::Playout => "playout",
        ReferenceSource::Missing => "missing",
    }
}

pub(crate) fn ns_mode_name(mode: NsMode) -> &'static str {
    match mode {
        NsMode::Off => "off",
        NsMode::Rnnoise => "rnnoise",
        NsMode::DeepFilter => "deepFilter",
    }
}
