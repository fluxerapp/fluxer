// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use base64::Engine as _;
use base64::engine::general_purpose::STANDARD;
use fluxer_voice_client_core::dsp;
use fluxer_voice_client_core::transport::quinn::QuinnTarget;
use fluxer_voice_client_core::{
    self as core, ConnectToken, ConnectionId, PeerConnection, VideoRtpCodec,
};
use fluxer_voice_protocol::quic::endpoint::QuicTlsAuthentication;

use super::protocol::{
    self as wire, ApmConfig, AudioSource, Bytes, DaveInbound, LayerGrant, NsMode, ParticipantKey,
    QuicTls, SessionDescription, SinkWant, SsrcAssignment, SsrcKind, StreamSource, VadThresholds,
    VideoTrack,
};
use crate::audio::enhanced::EnhancedFailure;
use crate::audio::io::{EchoCanceller, InputChannels};
use crate::video::encode::EncoderMode;

const HTTPS_SCHEME: &str = "https://";
const HTTPS_DEFAULT_PORT: u16 = 443;
const CERTIFICATE_SHA256_BYTES: usize = 32;
pub const NATIVE_WINDOW_HANDLE_BYTES_MAX: usize = 8;

#[must_use]
pub fn input_channels(selection: wire::InputChannelSelection) -> InputChannels {
    match selection {
        wire::InputChannelSelection::First => InputChannels::First,
        wire::InputChannelSelection::Second => InputChannels::Second,
        wire::InputChannelSelection::FirstTwo => InputChannels::FirstTwo,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum InputError {
    #[error("invalid participant key")]
    ParticipantKey,
    #[error("invalid ssrc assignment")]
    Ssrc,
    #[error("invalid layer grant")]
    Grant,
    #[error("invalid sink want")]
    SinkWant,
    #[error("invalid session description")]
    SessionDescription,
    #[error("invalid dave message")]
    Dave,
    #[error("invalid quic url")]
    QuicUrl,
    #[error("invalid quic tls authentication")]
    QuicTls,
    #[error("invalid connect token")]
    ConnectToken,
    #[error("invalid media capabilities")]
    MediaCapabilities,
    #[error("invalid video frame")]
    VideoFrame,
    #[error("invalid dave identity")]
    Identity,
    #[error("invalid early media request")]
    EarlyMedia,
    #[error("invalid media limits")]
    Limits,
    #[error("invalid publish generation")]
    PublishGeneration,
}

pub fn peer(key: &ParticipantKey) -> Result<PeerConnection, InputError> {
    let user_id = parse_user_id(&key.user_id).ok_or(InputError::ParticipantKey)?;
    let session_id = ConnectionId::new(&key.session_id).ok_or(InputError::ParticipantKey)?;
    Ok(PeerConnection {
        user_id,
        session_id,
    })
}

fn parse_user_id(value: &str) -> Option<u64> {
    let canonical = value.bytes().all(|byte| byte.is_ascii_digit())
        && !value.starts_with('0')
        && !value.is_empty();
    canonical.then(|| value.parse().ok()).flatten()
}

#[must_use]
pub fn participant_key(peer: PeerConnection) -> ParticipantKey {
    ParticipantKey {
        user_id: peer.user_id.to_string(),
        session_id: peer.session_id.as_str().to_owned(),
    }
}

pub fn audio_source(source: AudioSource) -> core::AudioSource {
    match source {
        AudioSource::Microphone => core::AudioSource::Microphone,
        AudioSource::ScreenAudio => core::AudioSource::ScreenAudio,
    }
}

pub fn wire_audio_source(source: core::AudioSource) -> AudioSource {
    match source {
        core::AudioSource::Microphone => AudioSource::Microphone,
        core::AudioSource::ScreenAudio => AudioSource::ScreenAudio,
    }
}

pub fn wire_stream_audio_source(source: core::AudioSource) -> StreamSource {
    match source {
        core::AudioSource::Microphone => StreamSource::Microphone,
        core::AudioSource::ScreenAudio => StreamSource::ScreenAudio,
    }
}

pub fn wire_stream_video_track(track: core::VideoTrack) -> StreamSource {
    match track {
        core::VideoTrack::Camera => StreamSource::Camera,
        core::VideoTrack::Screen => StreamSource::Screen,
    }
}

pub fn video_track(track: VideoTrack) -> core::VideoTrack {
    match track {
        VideoTrack::Camera => core::VideoTrack::Camera,
        VideoTrack::Screen => core::VideoTrack::Screen,
    }
}

pub fn wire_video_track(track: core::VideoTrack) -> VideoTrack {
    match track {
        core::VideoTrack::Camera => VideoTrack::Camera,
        core::VideoTrack::Screen => VideoTrack::Screen,
    }
}

fn layer(layer: u32) -> Result<u8, InputError> {
    u8::try_from(layer).map_err(|_| InputError::Ssrc)
}

pub fn ssrc_assignment(assignment: &SsrcAssignment) -> Result<core::SsrcAssignment, InputError> {
    let kind = match assignment.kind {
        SsrcKind::Audio { source } => core::SsrcKind::Audio(audio_source(source)),
        SsrcKind::Video {
            track,
            layer: index,
        } => core::SsrcKind::Video {
            track: video_track(track),
            layer: layer(index)?,
        },
        SsrcKind::Rtx {
            track,
            layer: index,
        } => core::SsrcKind::Rtx {
            track: video_track(track),
            layer: layer(index)?,
        },
    };
    Ok(core::SsrcAssignment {
        ssrc: assignment.ssrc,
        kind,
    })
}

pub fn ssrc_assignments(
    assignments: &[SsrcAssignment],
) -> Result<Vec<core::SsrcAssignment>, InputError> {
    assignments.iter().map(ssrc_assignment).collect()
}

pub fn layer_grants(grants: &[LayerGrant]) -> Result<Vec<core::LayerGrant>, InputError> {
    grants
        .iter()
        .map(|grant| {
            Ok(core::LayerGrant {
                track: video_track(grant.track),
                layer: u8::try_from(grant.layer).map_err(|_| InputError::Grant)?,
                max_bitrate_bps: grant.max_bitrate_bps,
                max_framerate: grant.max_framerate,
            })
        })
        .collect()
}

pub struct PlannedLimits {
    pub revision: u64,
    pub layers: Vec<core::LayerLimit>,
    pub sources: Vec<core::SourceLimit>,
    pub audio: core::AudioLimits,
}

impl PlannedLimits {
    #[must_use]
    pub fn as_limits(&self) -> core::MediaLimits<'_> {
        core::MediaLimits {
            layers: &self.layers,
            sources: &self.sources,
            audio: self.audio,
        }
    }
}

pub fn media_limits(limits: &wire::MediaLimits) -> Result<PlannedLimits, InputError> {
    let revision = u64::try_from(limits.revision).map_err(|_| InputError::Limits)?;
    let layers = limits
        .layers
        .iter()
        .map(|limit| {
            let size = |value: Option<i64>| -> Result<Option<u64>, InputError> {
                value
                    .map(|value| u64::try_from(value).map_err(|_| InputError::Limits))
                    .transpose()
            };
            Ok(core::LayerLimit {
                grant: core::LayerGrant {
                    track: video_track(limit.track),
                    layer: u8::try_from(limit.layer).map_err(|_| InputError::Limits)?,
                    max_bitrate_bps: limit.max_bitrate_bps,
                    max_framerate: limit.max_framerate,
                },
                max_pixels: size(limit.max_pixels)?,
                max_long_edge: limit.max_long_edge,
                active: limit.active,
            })
        })
        .collect::<Result<Vec<_>, InputError>>()?;
    let sources = limits
        .sources
        .iter()
        .map(|source| core::SourceLimit {
            track: video_track(source.source),
            degradation: degradation(source.degradation),
            active: source.active,
        })
        .collect();
    Ok(PlannedLimits {
        revision,
        layers,
        sources,
        audio: core::AudioLimits {
            microphone_max_bps: limits.microphone_max_bps,
            screen_audio_max_bps: limits.screen_audio_max_bps,
        },
    })
}

#[must_use]
pub fn degradation(degradation: wire::Degradation) -> core::DegradationPreference {
    match degradation {
        wire::Degradation::MaintainResolution => core::DegradationPreference::MaintainResolution,
        wire::Degradation::MaintainFramerate => core::DegradationPreference::MaintainFramerate,
        wire::Degradation::Balanced => core::DegradationPreference::Balanced,
    }
}

#[must_use]
pub fn wire_degradation(preference: core::DegradationPreference) -> wire::Degradation {
    match preference {
        core::DegradationPreference::MaintainResolution => wire::Degradation::MaintainResolution,
        core::DegradationPreference::MaintainFramerate => wire::Degradation::MaintainFramerate,
        core::DegradationPreference::Balanced => wire::Degradation::Balanced,
    }
}

#[must_use]
pub fn encoder_settings(settings: wire::EncoderSettings) -> core::EncoderSettings {
    core::EncoderSettings {
        width: settings.width,
        height: settings.height,
        framerate: settings.framerate,
        bitrate_bps: settings.bitrate_bps,
    }
}

#[must_use]
pub fn remote_video_grant(grant: wire::RemoteVideoGrant) -> core::RemoteVideoGrant {
    core::RemoteVideoGrant {
        max_width: grant.max_width,
        max_height: grant.max_height,
        max_framerate: grant.max_framerate.unwrap_or(0),
    }
}

#[must_use]
pub fn wire_encode_limits(limits: core::EncodeLimits) -> wire::EncodeLimits {
    wire::EncodeLimits {
        max_pixels: limits.max_pixels as f64,
        max_long_edge: limits.max_long_edge,
        max_framerate: limits.max_framerate,
        degradation: wire_degradation(limits.degradation),
        active: limits.active,
    }
}

#[must_use]
pub fn wire_ack_layer(layer: &core::AckLayer) -> wire::AckLayer {
    wire::AckLayer {
        track: wire_video_track(layer.track),
        layer: u32::from(layer.layer),
        ssrc: layer.ssrc,
        width: layer.settings.width,
        height: layer.settings.height,
        framerate: layer.settings.framerate,
        bitrate_bps: layer.settings.bitrate_bps,
    }
}

#[must_use]
pub fn wire_receive_report(report: &core::ReceiveReport) -> wire::ReceiveReport {
    wire::ReceiveReport {
        ssrc: report.ssrc,
        decoded_width: report.decoded_width,
        decoded_height: report.decoded_height,
        decoded_fps: report.decoded_fps,
        frames_dropped: report.frames_dropped as f64,
    }
}

#[must_use]
pub fn decode_timing(decode_us: Option<u32>, hardware: Option<bool>) -> core::DecodeTiming {
    core::DecodeTiming {
        decode_time: Duration::from_micros(u64::from(decode_us.unwrap_or(0))),
        hardware: hardware.unwrap_or(false),
    }
}

#[must_use]
pub fn cpu_pressure(pressure: core::CpuPressure) -> wire::CpuPressure {
    match pressure {
        core::CpuPressure::Nominal => wire::CpuPressure::Nominal,
        core::CpuPressure::Fair => wire::CpuPressure::Fair,
        core::CpuPressure::Serious => wire::CpuPressure::Serious,
        core::CpuPressure::Critical => wire::CpuPressure::Critical,
    }
}

#[must_use]
pub fn wire_receive_budget(budget: &core::MediaReceiveBudget) -> wire::ReceiveBudget {
    wire::ReceiveBudget {
        max_live_videos: budget.max_live_videos,
        max_decoded_pixels_per_second: budget.max_decoded_pixels_per_second as f64,
        cpu_pressure: cpu_pressure(budget.cpu_pressure),
    }
}

#[must_use]
pub fn wire_remote_video_sink(sink: &core::RemoteVideoSink) -> wire::RemoteVideoSink {
    let (state, rid) = match &sink.state {
        core::RemoteVideoSinkState::Forwarded { rid } => {
            (wire::RemoteVideoSinkState::Forwarded, rid.clone())
        }
        core::RemoteVideoSinkState::Paused => (wire::RemoteVideoSinkState::Paused, None),
    };
    wire::RemoteVideoSink {
        key: participant_key(sink.peer),
        track: wire_video_track(sink.track),
        ssrc: sink.ssrc,
        state,
        rid,
    }
}

#[must_use]
pub fn qos_negotiation(version: u32) -> core::VoiceQosNegotiation {
    match u16::try_from(version) {
        Ok(0) => core::VoiceQosNegotiation::Legacy,
        Ok(version) => core::VoiceQosNegotiation::Negotiated { version },
        Err(_) => core::VoiceQosNegotiation::Negotiated { version: u16::MAX },
    }
}

#[must_use]
pub fn downlink_estimate(bps: Option<f64>) -> Option<u64> {
    bps.filter(|bps| bps.is_finite() && *bps >= 0.0)
        .map(|bps| bps as u64)
}

#[must_use]
pub fn wire_local_grants(
    limits: &[core::LayerLimit],
    track: core::VideoTrack,
) -> Vec<wire::LocalLayerGrant> {
    limits
        .iter()
        .filter(|limit| limit.grant.track == track)
        .map(|limit| wire::LocalLayerGrant {
            layer: u32::from(limit.grant.layer),
            max_bitrate_bps: limit.grant.max_bitrate_bps,
            max_framerate: limit.grant.max_framerate,
            max_pixels: limit.max_pixels.map(|pixels| pixels as f64),
            max_long_edge: limit.max_long_edge,
            active: limit.active,
        })
        .collect()
}

pub fn sink_wants(wants: &[SinkWant]) -> Result<Vec<core::SinkWant>, InputError> {
    wants
        .iter()
        .map(|want| {
            Ok(core::SinkWant {
                ssrc: want.ssrc,
                quality: u8::try_from(want.quality).map_err(|_| InputError::SinkWant)?,
                pixel_count: want
                    .pixel_count
                    .and_then(|pixels| u64::try_from(pixels).ok()),
            })
        })
        .collect()
}

pub fn session_description(
    description: SessionDescription,
) -> Result<core::SessionDescription, InputError> {
    Ok(core::SessionDescription {
        media_session_id: description.media_session_id.0,
        dave_protocol_version: u16::try_from(description.dave_protocol_version)
            .map_err(|_| InputError::SessionDescription)?,
    })
}

fn transition(id: u32) -> Result<u16, InputError> {
    u16::try_from(id).map_err(|_| InputError::Dave)
}

pub fn dave_inbound(message: &DaveInbound) -> Result<core::DaveInbound<'_>, InputError> {
    Ok(match message {
        DaveInbound::ExecuteTransition { transition_id } => core::DaveInbound::ExecuteTransition {
            transition_id: transition(*transition_id)?,
        },
        DaveInbound::PrepareEpoch {
            transition_id,
            epoch_id,
            protocol_version,
        } => core::DaveInbound::PrepareEpoch {
            transition_id: transition(*transition_id)?,
            epoch_id: epoch_id.0,
            protocol_version: u16::try_from(*protocol_version).map_err(|_| InputError::Dave)?,
        },
        DaveInbound::ExternalSenderPackage { bytes } => {
            core::DaveInbound::ExternalSenderPackage(&bytes.0)
        }
        DaveInbound::Proposals { bytes } => core::DaveInbound::Proposals(&bytes.0),
        DaveInbound::AnnounceCommit {
            transition_id,
            commit,
        } => core::DaveInbound::AnnounceCommit {
            transition_id: transition(*transition_id)?,
            commit: &commit.0,
        },
        DaveInbound::Welcome {
            transition_id,
            welcome,
        } => core::DaveInbound::Welcome {
            transition_id: transition(*transition_id)?,
            welcome: &welcome.0,
        },
    })
}

pub fn dave_outbound(message: core::DaveOutbound) -> Option<wire::DaveOutbound> {
    Some(match message {
        core::DaveOutbound::KeyPackage(bytes) => wire::DaveOutbound::KeyPackage {
            bytes: Bytes(bytes),
        },
        core::DaveOutbound::CommitWelcome(bytes) => wire::DaveOutbound::CommitWelcome {
            bytes: Bytes(bytes),
        },
        core::DaveOutbound::TransitionReady { transition_id } => {
            wire::DaveOutbound::TransitionReady {
                transition_id: u32::from(transition_id),
            }
        }
        core::DaveOutbound::InvalidCommitWelcome { transition_id } => {
            wire::DaveOutbound::InvalidCommitWelcome {
                transition_id: u32::from(transition_id),
            }
        }
        _ => return None,
    })
}

pub fn group_failure(reason: core::GroupFailure) -> Option<wire::GroupFailure> {
    Some(match reason {
        core::GroupFailure::BackendUnavailable => wire::GroupFailure::BackendUnavailable,
        core::GroupFailure::MlsRejected => wire::GroupFailure::MlsRejected,
        core::GroupFailure::Reset => wire::GroupFailure::Reset,
        _ => return None,
    })
}

pub fn apm(config: ApmConfig) -> dsp::ApmConfig {
    dsp::ApmConfig {
        aec_enabled: config.aec_enabled,
        high_pass_enabled: config.high_pass_enabled,
        agc_enabled: config.agc_enabled,
    }
}

pub fn vad(thresholds: VadThresholds) -> dsp::VadThresholds {
    dsp::VadThresholds {
        on: thresholds.on as f32,
        off: thresholds.off as f32,
    }
}

pub fn capture_apm(requested: dsp::ApmConfig, canceller: EchoCanceller) -> dsp::ApmConfig {
    match canceller {
        EchoCanceller::AppleVoiceProcessing => dsp::ApmConfig {
            aec_enabled: false,
            agc_enabled: false,
            ..requested
        },
        EchoCanceller::Sonora(_) | EchoCanceller::Off => requested,
    }
}

pub fn ns_mode(mode: NsMode) -> dsp::NsMode {
    match mode {
        NsMode::Off => dsp::NsMode::Off,
        NsMode::Rnnoise => dsp::NsMode::Rnnoise,
        NsMode::DeepFilter => dsp::NsMode::DeepFilter,
    }
}

pub fn wire_ns_mode(mode: dsp::NsMode) -> NsMode {
    match mode {
        dsp::NsMode::Off => NsMode::Off,
        dsp::NsMode::Rnnoise => NsMode::Rnnoise,
        dsp::NsMode::DeepFilter => NsMode::DeepFilter,
    }
}

pub fn noise_stage_failure(failure: EnhancedFailure) -> wire::NoiseStageFailure {
    match failure {
        EnhancedFailure::Load => wire::NoiseStageFailure::Load,
        EnhancedFailure::Runtime => wire::NoiseStageFailure::Runtime,
    }
}

pub fn wire_reference(source: dsp::ReferenceSource) -> wire::ReferenceSource {
    match source {
        dsp::ReferenceSource::Loopback => wire::ReferenceSource::Loopback,
        dsp::ReferenceSource::Playout => wire::ReferenceSource::Playout,
        dsp::ReferenceSource::Missing => wire::ReferenceSource::Missing,
    }
}

pub fn wire_codec_name(codec: VideoRtpCodec) -> wire::VideoCodecName {
    match codec {
        VideoRtpCodec::Av1 => wire::VideoCodecName::Av1,
        VideoRtpCodec::H265 => wire::VideoCodecName::H265,
        VideoRtpCodec::H264 => wire::VideoCodecName::H264,
        VideoRtpCodec::Vp8 => wire::VideoCodecName::Vp8,
        VideoRtpCodec::Vp9 => wire::VideoCodecName::Vp9,
    }
}

pub fn encoder_mode(mode: Option<wire::ScreenEncoderMode>) -> EncoderMode {
    match mode {
        None | Some(wire::ScreenEncoderMode::Auto) => EncoderMode::Auto,
        Some(wire::ScreenEncoderMode::Hardware) => EncoderMode::Hardware,
        Some(wire::ScreenEncoderMode::Software) => EncoderMode::Software,
    }
}

pub fn codec_name(name: wire::VideoCodecName) -> VideoRtpCodec {
    match name {
        wire::VideoCodecName::Av1 => VideoRtpCodec::Av1,
        wire::VideoCodecName::H265 => VideoRtpCodec::H265,
        wire::VideoCodecName::H264 => VideoRtpCodec::H264,
        wire::VideoCodecName::Vp8 => VideoRtpCodec::Vp8,
        wire::VideoCodecName::Vp9 => VideoRtpCodec::Vp9,
    }
}

pub fn video_codec(id: u32) -> Result<VideoRtpCodec, InputError> {
    u8::try_from(id)
        .ok()
        .and_then(VideoRtpCodec::from_id)
        .ok_or(InputError::VideoFrame)
}

pub fn temporal_layer(
    id: Option<u32>,
    count: Option<u32>,
) -> Result<core::TemporalLayer, InputError> {
    let (id, count) = match (id, count) {
        (None, None) => return Ok(core::TemporalLayer::SINGLE),
        (Some(id), Some(count)) => (id, count),
        _ => return Err(InputError::VideoFrame),
    };
    u8::try_from(id)
        .ok()
        .zip(u8::try_from(count).ok())
        .and_then(|(id, count)| core::TemporalLayer::new(id, count))
        .ok_or(InputError::VideoFrame)
}

pub fn quinn_target(
    url: &str,
    tls: &QuicTls,
    packet_priority: bool,
) -> Result<QuinnTarget, InputError> {
    let authority = url
        .strip_prefix(HTTPS_SCHEME)
        .map(|rest| rest.strip_suffix('/').unwrap_or(rest))
        .ok_or(InputError::QuicUrl)?;
    if authority.contains(['/', '?', '#', '@']) {
        return Err(InputError::QuicUrl);
    }
    let (hostname, port) = match authority.strip_prefix('[') {
        Some(bracketed) => {
            let (host, rest) = bracketed.split_once(']').ok_or(InputError::QuicUrl)?;
            (host, port_suffix(rest)?)
        }
        None => match authority.rsplit_once(':') {
            Some((host, port)) => (host, parse_port(port)?),
            None => (authority, HTTPS_DEFAULT_PORT),
        },
    };
    if hostname.is_empty() {
        return Err(InputError::QuicUrl);
    }
    Ok(QuinnTarget {
        hostname: hostname.to_owned(),
        port,
        tls: quic_tls(tls)?,
        packet_priority,
    })
}

fn port_suffix(rest: &str) -> Result<u16, InputError> {
    if rest.is_empty() {
        return Ok(HTTPS_DEFAULT_PORT);
    }
    parse_port(rest.strip_prefix(':').ok_or(InputError::QuicUrl)?)
}

fn parse_port(port: &str) -> Result<u16, InputError> {
    match port.parse::<u16>() {
        Ok(0) | Err(_) => Err(InputError::QuicUrl),
        Ok(port) => Ok(port),
    }
}

fn quic_tls(tls: &QuicTls) -> Result<QuicTlsAuthentication, InputError> {
    Ok(match tls {
        QuicTls::WebPki => QuicTlsAuthentication::WebPki,
        QuicTls::CertificateHash {
            leaf_certificate_sha256s,
        } => {
            if leaf_certificate_sha256s.is_empty() {
                return Err(InputError::QuicTls);
            }
            let hashes = leaf_certificate_sha256s
                .iter()
                .map(|hash| {
                    <[u8; CERTIFICATE_SHA256_BYTES]>::try_from(hash.0.as_slice())
                        .map_err(|_| InputError::QuicTls)
                })
                .collect::<Result<Vec<_>, _>>()?;
            QuicTlsAuthentication::CertificateHash {
                leaf_certificate_sha256s: hashes,
            }
        }
    })
}

pub fn connect_token(token: &str) -> Result<ConnectToken, InputError> {
    let bytes = STANDARD
        .decode(token)
        .map_err(|_| InputError::ConnectToken)?;
    ConnectToken::from_slice(&bytes).map_err(|_| InputError::ConnectToken)
}

pub fn early_client_setup(
    binding: &str,
    voice_token: &str,
) -> Result<zeroize::Zeroizing<Vec<u8>>, InputError> {
    let binding = zeroize::Zeroizing::new(
        STANDARD
            .decode(binding)
            .map_err(|_| InputError::EarlyMedia)?,
    );
    fluxer_voice_client_core::early_client_setup(&binding, voice_token.as_bytes())
        .map_err(|_| InputError::EarlyMedia)
}

#[must_use]
pub const fn media_protection(protection: wire::MediaProtection) -> core::MediaProtection {
    match protection {
        wire::MediaProtection::Dave => core::MediaProtection::Dave,
        wire::MediaProtection::Transport => core::MediaProtection::Transport,
    }
}

pub fn publish_generation(value: i64) -> Result<u64, InputError> {
    u64::try_from(value).map_err(|_| InputError::PublishGeneration)
}

pub fn media_capabilities(value: i64) -> Result<u64, InputError> {
    u64::try_from(value).map_err(|_| InputError::MediaCapabilities)
}

#[must_use]
pub fn native_window_handle(hex: Option<&str>) -> Option<Vec<u8>> {
    let hex = hex.unwrap_or_default().as_bytes();
    if !hex.len().is_multiple_of(2) || hex.len() > NATIVE_WINDOW_HANDLE_BYTES_MAX * 2 {
        return None;
    }
    hex.as_chunks::<2>()
        .0
        .iter()
        .map(|&[high, low]| Some((lower_hex_digit(high)? << 4) | lower_hex_digit(low)?))
        .collect()
}

fn lower_hex_digit(digit: u8) -> Option<u8> {
    match digit {
        b'0'..=b'9' => Some(digit - b'0'),
        b'a'..=b'f' => Some(digit - b'a' + 10),
        _ => None,
    }
}
