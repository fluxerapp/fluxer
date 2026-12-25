// SPDX-License-Identifier: AGPL-3.0-or-later

use super::audio::AudioPlayoutStats;
use super::histogram::{LogHistogram, SignedHistogram};
use super::video::VideoRenderStats;

pub const CLIENT_PIPELINE_MICROS: u64 = 47_500;

pub const AV_OFFSET_AUDIO_LEAD_MAX_MS: i32 = 45;

pub const AV_OFFSET_AUDIO_LAG_MAX_MS: i32 = 125;

const MICROS_PER_MINUTE: f64 = 60e6;

#[must_use]
pub fn estimate_mouth_to_ear_micros(
    path_rtt_micros: u64,
    jitter_buffer_micros: u64,
    output_latency_micros: u64,
) -> u64 {
    CLIENT_PIPELINE_MICROS
        .saturating_add(path_rtt_micros)
        .saturating_add(jitter_buffer_micros)
        .saturating_add(output_latency_micros)
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct CallQoeSample {
    pub mouth_to_ear_micros: Option<u64>,
    pub av_offset_ms: Option<i32>,
}

#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub struct CallQoeSummary {
    pub mouth_to_ear_p50_ms: Option<u32>,
    pub mouth_to_ear_p95_ms: Option<u32>,
    pub concealment_ratio: Option<f64>,
    pub interruptions_per_minute: Option<f64>,
    pub freezes_per_minute: Option<f64>,
    pub harmonic_fps: Option<f64>,
    pub av_offset_p50_ms: Option<i32>,
    pub av_out_of_sync_ratio: Option<f64>,
}

#[derive(Debug, Clone, Default)]
pub struct CallQoe {
    audio: AudioPlayoutStats,
    audio_sample_rate_hz: u64,
    video: VideoRenderStats,
    mouth_to_ear: LogHistogram,
    av_offset: SignedHistogram,
    av_out_of_sync: u64,
}

impl CallQoe {
    #[must_use]
    pub fn new(audio_sample_rate_hz: u32) -> Self {
        assert!(audio_sample_rate_hz > 0);
        Self {
            audio_sample_rate_hz: u64::from(audio_sample_rate_hz),
            ..Self::default()
        }
    }

    pub fn add_video(&mut self, delta: &VideoRenderStats) {
        let video = &mut self.video;
        video.frames_rendered += delta.frames_rendered;
        video.freeze_count += delta.freeze_count;
        video.freeze_micros += delta.freeze_micros;
        video.pause_count += delta.pause_count;
        video.pause_micros += delta.pause_micros;
        video.inter_frame_delay_micros += delta.inter_frame_delay_micros;
        video.squared_inter_frame_delay_micros += delta.squared_inter_frame_delay_micros;
    }

    pub fn sample(&mut self, sample: CallQoeSample) {
        if let Some(micros) = sample.mouth_to_ear_micros {
            self.mouth_to_ear.record(micros);
        }
        if let Some(ms) = sample.av_offset_ms {
            self.av_offset.record(ms);
            if !(-AV_OFFSET_AUDIO_LAG_MAX_MS..=AV_OFFSET_AUDIO_LEAD_MAX_MS).contains(&ms) {
                self.av_out_of_sync += 1;
            }
        }
    }

    #[must_use]
    pub fn summary(&self) -> CallQoeSummary {
        let audio = &self.audio;
        let voiced_emitted = audio
            .emitted_samples
            .saturating_sub(audio.silent_concealed_samples);
        let voiced_concealed = audio
            .concealed_samples
            .saturating_sub(audio.silent_concealed_samples);
        let audio_minutes = audio.emitted_samples as f64 * 1e6
            / self.audio_sample_rate_hz.max(1) as f64
            / MICROS_PER_MINUTE;
        let video = &self.video;
        let video_minutes = video
            .inter_frame_delay_micros
            .saturating_sub(video.pause_micros) as f64
            / MICROS_PER_MINUTE;
        CallQoeSummary {
            mouth_to_ear_p50_ms: self.mouth_to_ear.quantile(0.5).map(millis),
            mouth_to_ear_p95_ms: self.mouth_to_ear.quantile(0.95).map(millis),
            concealment_ratio: (voiced_emitted > 0)
                .then(|| voiced_concealed as f64 / voiced_emitted as f64),
            interruptions_per_minute: (audio_minutes > 0.0)
                .then(|| audio.interruptions as f64 / audio_minutes),
            freezes_per_minute: (video_minutes > 0.0)
                .then(|| video.freeze_count as f64 / video_minutes),
            harmonic_fps: video.harmonic_fps(),
            av_offset_p50_ms: self.av_offset.quantile(0.5),
            av_out_of_sync_ratio: (self.av_offset.count() > 0)
                .then(|| self.av_out_of_sync as f64 / self.av_offset.count() as f64),
        }
    }
}

fn millis(micros: u64) -> u32 {
    u32::try_from(micros / 1_000).unwrap_or(u32::MAX)
}
