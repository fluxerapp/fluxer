// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_protocol::rtp::ntp_to_micros;

use crate::playout::TARGET_MAX;

pub const SYNC_INTERVAL: Duration = Duration::from_secs(1);

pub const SYNC_SENDER_REPORTS_MAX: usize = 20;

pub const SYNC_DELAY_STEP_MAX_MS: i32 = 80;

pub const SYNC_DELAY_MAX_MS: i32 = 10_000;

pub const SYNC_AUDIO_DELAY_MAX_MS: i32 = TARGET_MAX.as_millis() as i32;

pub const SYNC_DEADBAND_MS: i32 = 30;

const SYNC_FILTER_LENGTH: i32 = 4;

const SENDER_REPORTS_INVALID_MAX: u32 = 3;

const NTP_INTERVAL_MAX: u64 = (60 * 60) << 32;

const RTP_JUMP_MAX: i64 = 1 << 25;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SenderReportUpdate {
    New,
    Same,
    Invalid,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Measurement {
    ntp_time: u64,
    rtp_time: i64,
}

#[derive(Debug, Clone)]
pub struct RtpToNtpEstimator {
    measurements: [Measurement; SYNC_SENDER_REPORTS_MAX],
    count: usize,
    last_unwrapped: Option<i64>,
    consecutive_invalid: u32,
    params: Option<(f64, f64)>,
}

impl Default for RtpToNtpEstimator {
    fn default() -> Self {
        Self {
            measurements: [Measurement {
                ntp_time: 0,
                rtp_time: 0,
            }; SYNC_SENDER_REPORTS_MAX],
            count: 0,
            last_unwrapped: None,
            consecutive_invalid: 0,
            params: None,
        }
    }
}

fn unwrap_from(last: Option<i64>, rtp_time: u32) -> i64 {
    match last {
        None => i64::from(rtp_time),
        Some(last) => last + i64::from(rtp_time.wrapping_sub(last as u32) as i32),
    }
}

impl RtpToNtpEstimator {
    fn held(&self) -> &[Measurement] {
        &self.measurements[..self.count]
    }

    pub fn update(&mut self, ntp_time: u64, rtp_time: u32) -> SenderReportUpdate {
        let unwrapped = unwrap_from(self.last_unwrapped, rtp_time);
        self.last_unwrapped = Some(unwrapped);
        if self.held().iter().any(|measurement| {
            measurement.ntp_time == ntp_time || measurement.rtp_time == unwrapped
        }) {
            return SenderReportUpdate::Same;
        }
        if ntp_time == 0 {
            return SenderReportUpdate::Invalid;
        }
        let invalid = self.held().first().is_some_and(|newest| {
            ntp_time <= newest.ntp_time
                || ntp_time > newest.ntp_time.saturating_add(NTP_INTERVAL_MAX)
                || unwrapped <= newest.rtp_time
                || unwrapped - newest.rtp_time > RTP_JUMP_MAX
        });
        if invalid {
            self.consecutive_invalid += 1;
            if self.consecutive_invalid < SENDER_REPORTS_INVALID_MAX {
                return SenderReportUpdate::Invalid;
            }
            self.count = 0;
            self.params = None;
        }
        self.consecutive_invalid = 0;
        let kept = self.count.min(SYNC_SENDER_REPORTS_MAX - 1);
        self.measurements.copy_within(..kept, 1);
        self.measurements[0] = Measurement {
            ntp_time,
            rtp_time: unwrapped,
        };
        self.count = kept + 1;
        self.fit();
        SenderReportUpdate::New
    }

    fn fit(&mut self) {
        let count = self.count;
        if count < 2 {
            return;
        }
        let origin = self.measurements[count - 1];
        let point = |measurement: &Measurement| {
            (
                (measurement.rtp_time - origin.rtp_time) as f64,
                measurement.ntp_time.wrapping_sub(origin.ntp_time) as f64,
            )
        };
        let (mut sum_x, mut sum_y) = (0.0, 0.0);
        for measurement in self.held() {
            let (x, y) = point(measurement);
            sum_x += x;
            sum_y += y;
        }
        let average_x = sum_x / count as f64;
        let average_y = sum_y / count as f64;
        let (mut variance_x, mut covariance) = (0.0, 0.0);
        for measurement in self.held() {
            let (x, y) = point(measurement);
            variance_x += (x - average_x) * (x - average_x);
            covariance += (x - average_x) * (y - average_y);
        }
        if variance_x.abs() < 1e-8 {
            return;
        }
        let slope = covariance / variance_x;
        let offset = average_y - slope * average_x;
        self.params = Some((slope, offset));
    }

    #[must_use]
    pub fn estimate(&self, rtp_time: u32) -> Option<u64> {
        let (slope, offset) = self.params?;
        let origin = self.held().last()?;
        let unwrapped = unwrap_from(self.last_unwrapped, rtp_time);
        let estimate = (unwrapped - origin.rtp_time) as f64 * slope + offset + 0.5;
        let estimate = estimate as i64;
        Some(origin.ntp_time.wrapping_add_signed(estimate))
    }

    #[must_use]
    pub fn ready(&self) -> bool {
        self.params.is_some()
    }
}

#[derive(Debug, Clone, Default)]
pub struct SyncMeasurements {
    pub rtp_to_ntp: RtpToNtpEstimator,
    pub latest_receive_time_ms: i64,
    pub latest_timestamp: u32,
}

fn ntp_ms(ntp_time: u64) -> i64 {
    i64::try_from(ntp_to_micros(ntp_time).saturating_add(500) / 1_000).unwrap_or(i64::MAX)
}

#[must_use]
pub fn compute_relative_delay(audio: &SyncMeasurements, video: &SyncMeasurements) -> Option<i32> {
    let audio_capture = ntp_ms(audio.rtp_to_ntp.estimate(audio.latest_timestamp)?);
    let video_capture = ntp_ms(video.rtp_to_ntp.estimate(video.latest_timestamp)?);
    let relative = video.latest_receive_time_ms
        - audio.latest_receive_time_ms
        - (video_capture - audio_capture);
    if relative.abs() > i64::from(SYNC_DELAY_MAX_MS) {
        return None;
    }
    i32::try_from(relative).ok()
}

#[derive(Debug, Clone, Default)]
pub struct StreamSynchronization {
    audio_minus_video_ms: i32,
    last_ms: i32,
    average_diff_ms: i32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SyncDelays {
    pub audio_ms: i32,
    pub video_ms: i32,
}

impl StreamSynchronization {
    pub fn compute_delays(
        &mut self,
        relative_delay_ms: i32,
        current_audio_delay_ms: i32,
        current_video_delay_ms: i32,
    ) -> Option<SyncDelays> {
        let current_diff_ms = current_video_delay_ms - current_audio_delay_ms + relative_delay_ms;
        self.average_diff_ms = ((SYNC_FILTER_LENGTH - 1) * self.average_diff_ms + current_diff_ms)
            / SYNC_FILTER_LENGTH;
        if self.average_diff_ms.abs() < SYNC_DEADBAND_MS {
            return None;
        }
        let diff_ms =
            (self.average_diff_ms / 2).clamp(-SYNC_DELAY_STEP_MAX_MS, SYNC_DELAY_STEP_MAX_MS);
        self.average_diff_ms = 0;
        let previous = self.audio_minus_video_ms;
        let next = previous + diff_ms;
        self.audio_minus_video_ms = match previous.cmp(&0) {
            std::cmp::Ordering::Greater => next.clamp(0, SYNC_AUDIO_DELAY_MAX_MS),
            std::cmp::Ordering::Less => next.clamp(-SYNC_DELAY_MAX_MS, 0),
            std::cmp::Ordering::Equal => diff_ms,
        };
        if self.audio_minus_video_ms != 0 {
            self.last_ms = self.audio_minus_video_ms;
        }
        Some(SyncDelays {
            audio_ms: self.last_ms.max(0),
            video_ms: (-self.last_ms).max(0),
        })
    }
}
