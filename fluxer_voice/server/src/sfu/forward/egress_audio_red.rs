// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::rtp::red::audio_red_primary_offset;

use super::*;

const AUDIO_RED_LOSS_TIME_CONSTANT_MS: f64 = 10_000.0;
const AUDIO_RED_RESTORE_HEADROOM_PERCENT: u64 = 120;

#[derive(Debug, Clone, Copy)]
struct AudioRedLossCurve {
    low_bandwidth_bps: u32,
    low_bandwidth_loss: f64,
    high_bandwidth_bps: u32,
    high_bandwidth_loss: f64,
}

impl AudioRedLossCurve {
    fn threshold(self, bandwidth_bps: u32) -> Option<f64> {
        if bandwidth_bps < self.low_bandwidth_bps {
            return None;
        }
        if bandwidth_bps >= self.high_bandwidth_bps {
            return Some(self.high_bandwidth_loss);
        }
        let span = f64::from(self.high_bandwidth_bps - self.low_bandwidth_bps);
        let position = f64::from(bandwidth_bps - self.low_bandwidth_bps) / span;
        Some(
            self.low_bandwidth_loss
                + (self.high_bandwidth_loss - self.low_bandwidth_loss) * position,
        )
    }
}

const AUDIO_RED_ENABLE_CURVE: AudioRedLossCurve = AudioRedLossCurve {
    low_bandwidth_bps: 17_000,
    low_bandwidth_loss: 0.10,
    high_bandwidth_bps: 64_000,
    high_bandwidth_loss: 0.05,
};

const AUDIO_RED_DISABLE_CURVE: AudioRedLossCurve = AudioRedLossCurve {
    low_bandwidth_bps: 15_000,
    low_bandwidth_loss: 0.08,
    high_bandwidth_bps: 64_000,
    high_bandwidth_loss: 0.01,
};

fn loss_enables_red(bandwidth_bps: u32, loss: f64) -> bool {
    AUDIO_RED_ENABLE_CURVE
        .threshold(bandwidth_bps)
        .is_some_and(|threshold| loss >= threshold)
}

fn loss_disables_red(bandwidth_bps: u32, loss: f64) -> bool {
    AUDIO_RED_DISABLE_CURVE
        .threshold(bandwidth_bps)
        .is_none_or(|threshold| loss < threshold)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum AudioRedMode {
    Red,
    Strip,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct AudioRedInputs {
    pub(super) estimate_bps: u32,
    pub(super) audio: AudioReserve,
    pub(super) video_floor_bps: u32,
}

pub(super) struct AudioRedPolicy {
    mode: AudioRedMode,
    smoothed_loss: Option<f64>,
    last_loss_at: Option<Instant>,
    last_report_clean: bool,
}

impl AudioRedPolicy {
    pub(super) const fn new() -> Self {
        Self {
            mode: AudioRedMode::Red,
            smoothed_loss: None,
            last_loss_at: None,
            last_report_clean: false,
        }
    }

    pub(super) fn clean(&self, now: Instant) -> bool {
        self.last_report_clean
            && self.smoothed_loss.is_some_and(|loss| loss < 0.001)
            && self
                .last_loss_at
                .and_then(|last| now.checked_duration_since(last))
                .is_some_and(|age| age < Duration::from_secs(1))
    }

    pub(super) const fn strips(&self) -> bool {
        matches!(self.mode, AudioRedMode::Strip)
    }

    pub(super) fn observe_loss(&mut self, received: u32, lost: u32, now: Instant) {
        let total = u64::from(received) + u64::from(lost);
        if total == 0 {
            return;
        }
        let sample = u64_ratio(u64::from(lost), total);
        let smoothed = match (self.smoothed_loss, self.last_loss_at) {
            (Some(previous), Some(last)) => {
                let elapsed_ms = now.saturating_duration_since(last).as_secs_f64() * 1_000.0;
                let keep = (-elapsed_ms / AUDIO_RED_LOSS_TIME_CONSTANT_MS).exp();
                keep * previous + (1.0 - keep) * sample
            }
            _ => sample,
        };
        assert!((0.0..=1.0).contains(&smoothed));
        self.smoothed_loss = Some(smoothed);
        self.last_loss_at = Some(now);
        self.last_report_clean = lost == 0;
    }

    pub(super) fn decide(&mut self, inputs: AudioRedInputs) -> AudioRedMode {
        let Some(loss) = self.smoothed_loss else {
            return self.mode;
        };
        let AudioRedInputs {
            estimate_bps,
            audio,
            video_floor_bps,
        } = inputs;
        let estimate_bps = u64::from(estimate_bps);
        let need_bps = u64::from(audio.red_bps) + u64::from(video_floor_bps);
        let per_stream_bps =
            u32::try_from(estimate_bps / u64::from(audio.streams.max(1))).unwrap_or(u32::MAX);
        let red_bps = u64::from(audio.red_bps);
        self.mode = match self.mode {
            AudioRedMode::Red
                if estimate_bps < red_bps
                    || (estimate_bps < need_bps && loss_disables_red(per_stream_bps, loss)) =>
            {
                AudioRedMode::Strip
            }
            AudioRedMode::Strip
                if estimate_bps * 100 >= need_bps * AUDIO_RED_RESTORE_HEADROOM_PERCENT
                    || (estimate_bps * 100 >= red_bps * AUDIO_RED_RESTORE_HEADROOM_PERCENT
                        && loss_enables_red(per_stream_bps, loss)) =>
            {
                AudioRedMode::Red
            }
            mode => mode,
        };
        self.mode
    }
}

fn u64_ratio(numerator: u64, denominator: u64) -> f64 {
    assert!(denominator > 0);
    assert!(numerator <= denominator);
    let numerator = u32::try_from(numerator).unwrap_or(u32::MAX);
    let denominator = u32::try_from(denominator).unwrap_or(u32::MAX);
    f64::from(numerator) / f64::from(denominator)
}

pub(super) fn audio_red_primary_len(
    payload: &[u8],
    payload_type: u8,
    opus_payload_type: u8,
) -> usize {
    if payload_type != RTP_AUDIO_RED_PAYLOAD_TYPE || opus_payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE
    {
        return payload.len();
    }
    audio_red_primary_offset(payload, opus_payload_type)
        .map_or(payload.len(), |offset| payload.len() - offset)
}

pub(super) fn audio_red_egress_media(
    payload_type: u8,
    publisher_opus_payload_type: u8,
    payload: EgressPayloadView<'_>,
    primary_offset: usize,
    strip_red: bool,
) -> Option<SubscriberEgressMedia<'_>> {
    if payload_type == publisher_opus_payload_type && !strip_red {
        return Some(SubscriberEgressMedia {
            payload_type: RTP_AUDIO_RED_PAYLOAD_TYPE,
            payload,
        });
    }
    Some(SubscriberEgressMedia {
        payload_type,
        payload: payload.slice_from(primary_offset)?,
    })
}

pub(super) struct AudioRedSettlement<'a> {
    pub(super) subscriber: &'a SessionKey,
    pub(super) audio: AudioReserve,
    pub(super) plans: &'a [VideoAllocationPlan],
    pub(super) now: Instant,
    pub(super) estimate_bps: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct SettledAudio {
    pub(super) sent_bps: u32,
    pub(super) probe_bps: u32,
}

impl SettledAudio {
    fn sent(sent_bps: u32) -> Self {
        Self {
            sent_bps,
            probe_bps: sent_bps,
        }
    }
}

fn red_restore_bps(red_bps: u32) -> u32 {
    let restore = u64::from(red_bps) * AUDIO_RED_RESTORE_HEADROOM_PERCENT / 100;
    u32::try_from(restore).unwrap_or(u32::MAX)
}

impl Channel {
    pub(super) fn settle_audio_red_policy(
        &mut self,
        settlement: AudioRedSettlement<'_>,
    ) -> SettledAudio {
        let AudioRedSettlement {
            subscriber,
            audio,
            plans,
            estimate_bps,
            now,
        } = settlement;
        let video_floor_bps = plans
            .iter()
            .filter_map(|plan| plan.minimum_bps)
            .fold(0u32, u32::saturating_add);
        let Some(downlink) = self
            .sessions
            .handle_for_key(subscriber)
            .and_then(|handle| self.feedback.downlink.get_mut(&handle))
        else {
            return SettledAudio::sent(audio.red_bps);
        };
        if audio.primary_bps < audio.red_bps
            && downlink.needs_primary_audio(self.video.egress.conserve_audio, now)
        {
            return SettledAudio::sent(audio.primary_bps);
        }
        let mode = downlink.audio_red.decide(AudioRedInputs {
            estimate_bps: downlink.audio_reserve_budget_bps(
                estimate_bps,
                u64::from(audio.red_bps) + u64::from(video_floor_bps),
            ),
            audio,
            video_floor_bps,
        });
        match mode {
            AudioRedMode::Red => SettledAudio::sent(audio.red_bps),
            AudioRedMode::Strip => SettledAudio {
                sent_bps: audio.primary_bps,
                probe_bps: red_restore_bps(audio.red_bps).max(audio.primary_bps),
            },
        }
    }
}
