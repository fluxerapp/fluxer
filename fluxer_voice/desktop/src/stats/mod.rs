// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::qoe::AudioPlayoutStats;
use fluxer_voice_client_core::{
    DaveStats, RecvStreamStats, SessionStats, SsrcKind, UplinkStats, dsp,
};

use crate::audio::io::{CaptureProcessingState, PlayoutDevice};

use crate::host::capture::CaptureShared;
use crate::host::convert;
use crate::host::protocol::{self as wire, AecMetrics, HostStats};
use crate::host::screen::ScreenEncodeStats;
use crate::preview::surface::PreviewCountersSnapshot;
use crate::video::codec::EncodePath;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct HostCounters {
    pub remote_audio_frames: u64,
    pub remote_audio_frames_lost: u64,
    pub remote_audio_unrouted: u64,
    pub remote_audio_playout_failures: u64,
    pub microphone_frames_dropped: u64,
    pub microphone_encode_drops: u64,
    pub video_encode_drops: u64,
    pub video_refused: u64,
    pub events_dropped_full: u64,
    pub commands_dropped_full: u64,
    pub encoded_video_dropped_full: u64,
    pub screen_audio_frames_dropped: u64,
    pub screen_audio_dropped_full: u64,
    retired_capture_input_dropped: u64,
    retired_capture_output_dropped: u64,
    live_capture_input_dropped: u64,
    live_capture_output_dropped: u64,
}

impl HostCounters {
    pub fn observe_capture(&mut self, capture: &CaptureShared) {
        self.live_capture_input_dropped = capture.input_dropped();
        self.live_capture_output_dropped = capture.output_dropped();
    }

    pub fn retire_capture(&mut self, capture: &CaptureShared) {
        self.retired_capture_input_dropped += capture.input_dropped();
        self.retired_capture_output_dropped += capture.output_dropped();
        self.live_capture_input_dropped = 0;
        self.live_capture_output_dropped = 0;
    }

    #[must_use]
    pub fn capture_input_dropped(&self) -> u64 {
        self.retired_capture_input_dropped + self.live_capture_input_dropped
    }

    #[must_use]
    pub fn capture_output_dropped(&self) -> u64 {
        self.retired_capture_output_dropped + self.live_capture_output_dropped
    }

    #[must_use]
    pub fn wire(&self) -> HostStats {
        HostStats {
            remote_audio_frames: count(self.remote_audio_frames),
            remote_audio_frames_lost: count(self.remote_audio_frames_lost),
            remote_audio_playout_drops: count(
                self.remote_audio_unrouted + self.remote_audio_playout_failures,
            ),
            microphone_frames_dropped: count(
                self.microphone_frames_dropped + self.capture_output_dropped(),
            ),
            microphone_encode_drops: count(self.microphone_encode_drops),
            video_encode_drops: count(self.video_encode_drops + self.video_refused),
            events_dropped_full: count(self.events_dropped_full),
            commands_dropped_full: count(self.commands_dropped_full),
            capture_input_dropped_full: count(self.capture_input_dropped()),
            encoded_video_dropped_full: count(self.encoded_video_dropped_full),
            screen_audio_frames_dropped: count(self.screen_audio_frames_dropped),
            screen_audio_dropped_full: count(self.screen_audio_dropped_full),
            ..HostStats::default()
        }
    }
}

fn count(value: u64) -> f64 {
    value as f64
}

#[must_use]
pub fn session(stats: &SessionStats) -> wire::SessionStats {
    wire::SessionStats {
        datagrams_received: count(stats.datagrams_received),
        datagrams_dropped_malformed: count(stats.datagrams_dropped_malformed),
        datagrams_dropped_early: count(stats.datagrams_dropped_early),
        datagrams_dropped_send_full: count(stats.datagrams_dropped_send_full),
        keyframe_streams_received: count(stats.keyframe_streams_received),
        keyframe_streams_dropped: count(stats.keyframe_streams_dropped),
        keyframe_requests_received: count(stats.keyframe_requests_received),
        events_dropped: count(stats.events_dropped),
        audio_packets_sent: count(stats.audio_packets_sent),
        video_packets_sent: count(stats.video_packets_sent),
        keyframe_streams_queued: count(stats.keyframe_streams_queued),
        video_frames_dropped: count(stats.video_frames_dropped),
        datagrams_dropped_paced: count(stats.datagrams_dropped_paced),
        retransmits_sent: count(stats.retransmits_sent),
        retransmits_refused_budget: count(stats.retransmits_refused_budget),
        dave: dave(&stats.dave),
        path_rtt_ms: (stats.path_rtt_micros > 0).then(|| stats.path_rtt_micros as f64 / 1_000.0),
        uplink: uplink(&stats.uplink),
    }
}

fn uplink(uplink: &UplinkStats) -> wire::UplinkStats {
    wire::UplinkStats {
        reports_received: count(uplink.reports_received),
        audio_packets_expected: count(uplink.audio_packets_expected),
        audio_packets_lost: count(uplink.audio_packets_lost),
        video_packets_expected: count(uplink.video_packets_expected),
        video_packets_lost: count(uplink.video_packets_lost),
        audio_jitter_ms: uplink.audio_jitter_micros as f64 / 1_000.0,
        video_jitter_ms: uplink.video_jitter_micros as f64 / 1_000.0,
    }
}

fn dave(dave: &DaveStats) -> wire::DaveStats {
    wire::DaveStats {
        epoch: count(dave.epoch),
        protocol_version: f64::from(dave.protocol_version),
        transitions: count(dave.transitions),
        group_resets: count(dave.group_resets),
        group_failures: count(dave.group_failures),
        messages_rejected: count(dave.messages_rejected),
        encrypt_failures: count(dave.encrypt_failures),
        decrypt_failures_unkeyed: count(dave.decrypt_failures_unkeyed),
        decrypt_failures_unmapped: count(dave.decrypt_failures_unmapped),
        decrypt_failures_undecryptable: count(dave.decrypt_failures_undecryptable),
    }
}

#[must_use]
pub fn streams(streams: &[RecvStreamStats]) -> Vec<wire::StreamStats> {
    streams
        .iter()
        .map(|stream| {
            let (source, layer) = match stream.kind {
                SsrcKind::Audio(source) => (convert::wire_stream_audio_source(source), None),
                SsrcKind::Video { track, layer } | SsrcKind::Rtx { track, layer } => (
                    convert::wire_stream_video_track(track),
                    Some(u32::from(layer)),
                ),
            };
            wire::StreamStats {
                key: convert::participant_key(stream.peer),
                source,
                ssrc: stream.ssrc,
                layer,
                packets_received: count(stream.packets_received),
                packets_lost: f64::from(stream.packets_lost),
                jitter_ms: stream.jitter_micros as f64 / 1_000.0,
                frames_received: count(stream.frames_received),
                frames_concealed: count(stream.frames_concealed),
                frames_dropped: count(stream.frames_dropped),
                decrypt_failures: count(stream.decrypt_failures),
                av_offset_ms: stream.av_offset_ms.map(f64::from),
                transit_ms: stream.transit_micros.map(|micros| micros as f64 / 1_000.0),
            }
        })
        .collect()
}

#[must_use]
pub fn capture(stats: &dsp::CaptureStats) -> wire::CaptureStats {
    wire::CaptureStats {
        frames: count(stats.frames),
        aec: AecMetrics {
            echo_return_loss_db: stats.aec.echo_return_loss_db.map(f64::from),
            echo_return_loss_enhancement_db: stats
                .aec
                .echo_return_loss_enhancement_db
                .map(f64::from),
            delay_ms: stats.aec.delay_ms.map(f64::from),
        },
        reference: convert::wire_reference(stats.reference),
        noise: convert::wire_ns_mode(stats.noise),
        speaking: stats.speaking,
        voice_probability: f64::from(stats.voice_probability),
        dropped_reference_frames: count(stats.dropped_reference_frames),
        dropped_output_frames: count(stats.dropped_output_frames),
        sanitized_samples: count(stats.sanitized_samples),
        silenced_frames: count(stats.silenced_frames),
        noise_stage_errors: count(stats.noise_stage_errors),
    }
}

#[must_use]
pub fn capture_processing(state: CaptureProcessingState) -> wire::CaptureProcessingStats {
    wire::CaptureProcessingStats {
        input_channels: state.input_channels.as_str().to_owned(),
        device_channels: u32::from(state.device_channels),
        mode: state.mode.as_str().to_owned(),
        os_effects_requested: state.os_effects_requested,
        raw_processing_supported: state.raw_processing_supported,
        effects_probe: state.effects_probe.as_str().to_owned(),
        os_echo_cancellation: state.os_effects.acoustic_echo_cancellation,
        os_noise_suppression: state.os_effects.noise_suppression,
        os_automatic_gain_control: state.os_effects.automatic_gain_control,
        os_deep_noise_suppression: state.os_effects.deep_noise_suppression,
        ducking_other_streams: state.ducking.other_streams.as_str().to_owned(),
        ducking_session: state.ducking.session.as_str().to_owned(),
        ducking_error_code: state.ducking.error_code(),
    }
}

#[must_use]
pub fn preview_surfaces(counters: PreviewCountersSnapshot) -> wire::PreviewSurfaceStats {
    wire::PreviewSurfaceStats {
        announced: count(counters.announced),
        acked: count(counters.acked),
        skipped_busy: count(counters.skipped_busy),
        ack_timeouts: count(counters.ack_timeouts),
        exported: count(counters.exported),
        export_failures: count(counters.export_failures),
        retired: count(counters.retired),
        refused: count(counters.refused),
    }
}

#[must_use]
pub fn screen(stats: &ScreenEncodeStats, preview: PreviewCountersSnapshot) -> wire::ScreenStats {
    wire::ScreenStats {
        fps_requested: f64::from(stats.fps_requested),
        fps_encoding: f64::from(stats.fps_encoding),
        fps_achieved: stats.fps_achieved,
        encoder: stats.encoder.to_owned(),
        codec: convert::wire_codec_name(stats.codec),
        hardware: stats.path == EncodePath::Hardware,
        width: f64::from(stats.width),
        height: f64::from(stats.height),
        preview_surfaces: preview_surfaces(preview),
        encoder_drops: count(stats.encoder_drops),
        frames_encoded: count(stats.frames_encoded),
        total_encode_time_ms: stats.encode_micros as f64 / 1_000.0,
        hardware_gpu_scheduling: stats.gpu_scheduling.hardware_scheduling.as_str().to_owned(),
        gpu_scheduling_class: stats
            .gpu_scheduling
            .scheduling_class
            .map(|class| class.as_str().to_owned()),
    }
}

#[must_use]
pub fn playout(
    key: wire::ParticipantKey,
    source: wire::StreamSource,
    sample_rate_hz: u32,
    stats: &AudioPlayoutStats,
) -> wire::PlayoutStats {
    wire::PlayoutStats {
        key,
        source,
        emitted_samples: count(stats.emitted_samples),
        concealed_samples: count(stats.concealed_samples),
        silent_concealed_samples: count(stats.silent_concealed_samples),
        concealment_events: count(stats.concealment_events),
        inserted_samples_for_deceleration: count(stats.inserted_samples_for_deceleration),
        removed_samples_for_acceleration: count(stats.removed_samples_for_acceleration),
        interruptions: count(stats.interruptions),
        interruption_micros: count(stats.interruption_micros),
        jitter_buffer_emitted_samples: count(stats.jitter_buffer_emitted_samples),
        jitter_buffer_delay_micros: count(stats.jitter_buffer_delay_micros),
        jitter_buffer_target_micros: count(stats.jitter_buffer_target_micros),
        jitter_buffer_minimum_micros: count(stats.jitter_buffer_minimum_micros),
        sample_rate_hz: f64::from(sample_rate_hz),
    }
}

#[must_use]
pub fn output(device: PlayoutDevice) -> wire::OutputStats {
    wire::OutputStats {
        latency_ms: device.output_latency_micros.max(device.period_micros) as f64 / 1_000.0,
        underrun_ms: device.underrun_micros as f64 / 1_000.0,
    }
}
