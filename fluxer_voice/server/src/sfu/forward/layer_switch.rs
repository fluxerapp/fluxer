// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::media_contract::MEDIA_DATAGRAM_LEN_MAX;

use crate::sfu::session::TrackSource;
use crate::sfu::session_table::SessionHandle;

const LAYER_RATE_WINDOW: Duration = Duration::from_millis(250);
pub(super) const LAYER_RATE_STALE: Duration = Duration::from_secs(2);
pub(super) const LAYER_RATE_HEADROOM_NUM: u64 = 11;
pub(super) const LAYER_RATE_HEADROOM_DEN: u64 = 10;
const LAYER_LIVENESS_CYCLE_PACKETS_MIN: u32 = 1;
const CAMERA_LIVENESS: LivenessProfile = LivenessProfile {
    cycle: Duration::from_millis(500),
    cycles_min: 4,
};
const SCREEN_LIVENESS: LivenessProfile = LivenessProfile {
    cycle: Duration::from_secs(2),
    cycles_min: 1,
};
const _: () = assert!(CAMERA_LIVENESS.cycle.as_millis() * 2 <= LAYER_RATE_STALE.as_millis());
const _: () = assert!(SCREEN_LIVENESS.cycle.as_millis() <= LAYER_RATE_STALE.as_millis());

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct SessionMediaKey {
    pub(super) publisher: SessionHandle,
    pub(super) subscriber: SessionHandle,
    pub(super) source: TrackSource,
}

impl SessionMediaKey {
    pub(super) fn new(
        publisher: SessionHandle,
        subscriber: SessionHandle,
        source: TrackSource,
    ) -> Self {
        assert_ne!(publisher, subscriber);
        Self {
            publisher,
            subscriber,
            source,
        }
    }

    pub(super) fn publisher_media(self) -> PublisherMediaHandleKey {
        PublisherMediaHandleKey {
            publisher: self.publisher,
            source: self.source,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct PublisherMediaHandleKey {
    pub(super) publisher: SessionHandle,
    pub(super) source: TrackSource,
}

#[derive(Debug, Clone)]
pub(super) struct LayerSwitch {
    pub(super) forwarding: Arc<str>,
    pub(super) pending: Option<Arc<str>>,
    pub(super) pending_generation: Option<u64>,
    pub(super) camera_reduction: Option<CameraReduction>,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct CameraReduction {
    at: Instant,
    quality: u8,
    reductions: u8,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct LayerSwitchKeyframeSweep {
    pub(super) after: Option<SessionMediaKey>,
    pub(super) upper_bound: SessionMediaKey,
}

pub(super) struct AutoLayerDecision {
    pub(super) candidate: Arc<str>,
    pub(super) since: Instant,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum LayerLiveness {
    Warming,
    Live,
    Stalled,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct LivenessProfile {
    cycle: Duration,
    cycles_min: u32,
}

impl LivenessProfile {
    fn for_source(source: TrackSource) -> Self {
        if source == TrackSource::ScreenVideo {
            SCREEN_LIVENESS
        } else {
            CAMERA_LIVENESS
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct KeyframeSample {
    timestamp: u32,
    started: Instant,
    bytes: usize,
    recent_peak: (Instant, usize),
}

impl KeyframeSample {
    fn next_peak(&self, now: Instant) -> (Instant, usize) {
        let (at, peak) = self.recent_peak;
        if now.duration_since(self.started) >= LAYER_RATE_STALE {
            (now, MEDIA_DATAGRAM_LEN_MAX)
        } else if self.bytes >= peak || now.duration_since(at) >= LAYER_RATE_STALE {
            (self.started, self.bytes.max(MEDIA_DATAGRAM_LEN_MAX))
        } else {
            self.recent_peak
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct LayerCycles {
    profile: LivenessProfile,
    start: Instant,
    packets: u32,
    good_streak: u32,
    missed: bool,
}

impl LayerCycles {
    fn new(profile: LivenessProfile, now: Instant) -> Self {
        assert!(profile.cycle > Duration::ZERO);
        assert!(profile.cycles_min > 0);
        Self {
            profile,
            start: now,
            packets: 0,
            good_streak: 0,
            missed: false,
        }
    }

    fn rolled(self, now: Instant) -> Self {
        let elapsed = now
            .checked_duration_since(self.start)
            .expect("layer liveness time moved backwards");
        let completed = elapsed.as_nanos() / self.profile.cycle.as_nanos();
        if completed == 0 {
            return self;
        }
        let completed_u32 = u32::try_from(completed).unwrap_or(u32::MAX);
        let start = self.start
            + self
                .profile
                .cycle
                .checked_mul(completed_u32)
                .unwrap_or(elapsed);
        let first_good = self.packets >= LAYER_LIVENESS_CYCLE_PACKETS_MIN;
        let (good_streak, missed) = if first_good && completed == 1 {
            (
                self.good_streak
                    .saturating_add(1)
                    .min(self.profile.cycles_min),
                self.missed,
            )
        } else {
            (0, true)
        };
        Self {
            profile: self.profile,
            start,
            packets: 0,
            good_streak,
            missed,
        }
    }

    fn liveness(self) -> LayerLiveness {
        if self.good_streak >= self.profile.cycles_min {
            LayerLiveness::Live
        } else if self.missed {
            LayerLiveness::Stalled
        } else {
            LayerLiveness::Warming
        }
    }
}

pub(super) struct ObservedLayerRate {
    keyframe: Option<KeyframeSample>,
    window_start: Instant,
    bytes: u64,
    primary_bytes: u64,
    overhead_bytes: u64,
    bitrate_bps: u32,
    primary_bitrate_bps: u32,
    overhead_bitrate_bps: u32,
    ceiling_bps: u32,
    cycles: LayerCycles,
    resumed_at: Instant,
    averaging: bool,
    pub(super) last_seen: Instant,
}

impl ObservedLayerRate {
    pub(super) fn new(ceiling_bps: u32, source: TrackSource, now: Instant) -> Self {
        Self {
            keyframe: None,
            window_start: now,
            bytes: 0,
            primary_bytes: 0,
            overhead_bytes: 0,
            bitrate_bps: 0,
            primary_bitrate_bps: 0,
            overhead_bitrate_bps: 0,
            ceiling_bps: super::channel_ceiling_bps(ceiling_bps),
            cycles: LayerCycles::new(LivenessProfile::for_source(source), now),
            resumed_at: now,
            averaging: false,
            last_seen: now,
        }
    }

    pub(super) fn add_overhead(&mut self, overhead: usize) {
        let overhead = u64::try_from(overhead).expect("observed packet overhead fits u64");
        self.overhead_bytes = self
            .overhead_bytes
            .checked_add(overhead)
            .expect("observed overhead byte count overflow");
    }

    pub(super) fn observe(&mut self, bytes: usize, now: Instant) {
        self.observe_with_primary(bytes, bytes, now);
    }

    pub(super) fn observe_camera_keyframe(&mut self, bytes: usize, timestamp: u32, now: Instant) {
        let mut sample = match self.keyframe {
            Some(previous) if previous.timestamp == timestamp => previous,
            previous => KeyframeSample {
                timestamp,
                started: now,
                bytes: 0,
                recent_peak: previous
                    .map_or((now, MEDIA_DATAGRAM_LEN_MAX), |last| last.next_peak(now)),
            },
        };
        let limit = if now.duration_since(self.resumed_at) < LAYER_RATE_WINDOW {
            MEDIA_DATAGRAM_LEN_MAX
        } else if now.duration_since(sample.started) < LAYER_RATE_STALE {
            sample.recent_peak.1
        } else {
            usize::MAX
        };
        let running = bytes.min(limit.saturating_sub(sample.bytes));
        sample.bytes = sample.bytes.saturating_add(bytes);
        self.keyframe = Some(sample);
        self.observe_with_primary(bytes, running, now);
    }

    pub(super) fn observe_with_primary(
        &mut self,
        bytes: usize,
        primary_bytes: usize,
        now: Instant,
    ) {
        assert!(now >= self.last_seen);
        assert!(now >= self.window_start);
        assert!(primary_bytes <= bytes);
        let bytes = u64::try_from(bytes).expect("observed layer packet size fits u64");
        let primary_bytes =
            u64::try_from(primary_bytes).expect("observed primary block size fits u64");
        let resumes = now.duration_since(self.last_seen) > LAYER_RATE_STALE;
        self.last_seen = now;
        self.cycles = self.cycles.rolled(now);
        self.cycles.packets = self.cycles.packets.saturating_add(1);
        if resumes {
            self.resumed_at = now;
            self.window_start = now;
            self.bytes = 0;
            self.primary_bytes = 0;
            self.overhead_bytes = 0;
            return;
        }
        self.bytes = self
            .bytes
            .checked_add(bytes)
            .expect("observed layer byte count overflow");
        self.primary_bytes = self
            .primary_bytes
            .checked_add(primary_bytes)
            .expect("observed primary byte count overflow");
        let elapsed = now.duration_since(self.window_start);
        if elapsed < LAYER_RATE_WINDOW {
            return;
        }
        let sample = bitrate_for_bytes(self.bytes, elapsed, self.ceiling_bps);
        let primary_sample = bitrate_for_bytes(self.primary_bytes, elapsed, self.ceiling_bps);
        let overhead_sample = bitrate_for_bytes(
            self.overhead_bytes.min(self.bytes),
            elapsed,
            self.ceiling_bps,
        );
        if self.averaging {
            self.bitrate_bps = averaged_layer_bitrate(self.bitrate_bps, sample);
            self.primary_bitrate_bps =
                averaged_layer_bitrate(self.primary_bitrate_bps, primary_sample);
            self.overhead_bitrate_bps =
                averaged_layer_bitrate(self.overhead_bitrate_bps, overhead_sample);
        } else {
            self.bitrate_bps = sample;
            self.primary_bitrate_bps = primary_sample;
            self.overhead_bitrate_bps = overhead_sample;
            self.averaging = true;
        }
        assert!(self.primary_bitrate_bps <= self.bitrate_bps);
        assert!(self.overhead_bitrate_bps <= self.bitrate_bps);
        self.window_start = now;
        self.bytes = 0;
        self.primary_bytes = 0;
        self.overhead_bytes = 0;
    }

    pub(super) fn overhead_estimate(&self, now: Instant) -> Option<u32> {
        self.estimate(now).map(|_| self.overhead_bitrate_bps)
    }

    pub(super) fn primary_estimate(&self, now: Instant) -> Option<u32> {
        self.estimate(now).map(|_| self.primary_bitrate_bps)
    }

    pub(super) fn retained_primary_estimate(&self) -> Option<u32> {
        self.retained_estimate().map(|_| self.primary_bitrate_bps)
    }

    pub(super) fn estimate(&self, now: Instant) -> Option<u32> {
        assert!(now >= self.last_seen);
        assert!(now >= self.window_start);
        if now.duration_since(self.last_seen) > LAYER_RATE_STALE {
            return None;
        }
        (self.bitrate_bps > 0).then_some(self.bitrate_bps)
    }

    pub(super) fn liveness(&self, now: Instant) -> LayerLiveness {
        assert!(now >= self.last_seen);
        self.cycles.rolled(now).liveness()
    }

    pub(super) fn silent(&self, now: Instant) -> bool {
        assert!(now >= self.last_seen);
        now.duration_since(self.last_seen) > self.cycles.profile.cycle
    }

    pub(super) fn waking(&self, now: Instant) -> bool {
        assert!(now >= self.last_seen);
        if now.duration_since(self.last_seen) > LAYER_RATE_STALE {
            return true;
        }
        let profile = self.cycles.profile;
        let warmup = profile
            .cycle
            .checked_mul(profile.cycles_min + 1)
            .expect("layer warm-up fits a duration");
        now.duration_since(self.resumed_at) <= warmup && self.liveness(now) != LayerLiveness::Live
    }

    pub(super) fn retained_estimate(&self) -> Option<u32> {
        (self.bitrate_bps > 0).then_some(self.bitrate_bps)
    }
}

fn averaged_layer_bitrate(previous_bps: u32, sample_bps: u32) -> u32 {
    u32::try_from((u64::from(previous_bps) * 3 + u64::from(sample_bps)) / 4)
        .expect("averaged layer bitrate must fit u32")
}

fn bitrate_for_bytes(bytes: u64, elapsed: Duration, ceiling_bps: u32) -> u32 {
    let nanos = elapsed.as_nanos().max(1);
    let bits_per_second = u128::from(bytes)
        .checked_mul(8_000_000_000)
        .expect("observed layer bitrate numerator overflow")
        / nanos;
    u32::try_from(bits_per_second.min(u128::from(ceiling_bps)))
        .expect("bounded observed layer bitrate fits u32")
}

pub(super) fn layer_allocation_bps(observed_bps: u32) -> u32 {
    let required = u64::from(observed_bps) * LAYER_RATE_HEADROOM_NUM;
    let rounded = required.div_ceil(LAYER_RATE_HEADROOM_DEN);
    u32::try_from(rounded).expect("bounded layer allocation fits u32")
}

impl LayerSwitch {
    fn recent_camera_reduction(&self, quality: u8, now: Instant) -> Option<CameraReduction> {
        self.camera_reduction.filter(|last| {
            last.quality == quality
                && now
                    .checked_duration_since(last.at)
                    .is_some_and(|age| age < Duration::from_secs(12))
        })
    }

    pub(super) fn note_camera_reduction(&mut self, quality: u8, now: Instant) {
        self.camera_reduction = Some(CameraReduction {
            at: now,
            quality,
            reductions: self
                .recent_camera_reduction(quality, now)
                .map_or(1, |last| last.reductions.saturating_add(1)),
        });
    }

    pub(super) fn camera_recovery_hold(&self, quality: u8, now: Instant) -> Option<Duration> {
        let last = self.recent_camera_reduction(quality, now)?;
        Some(match last.reductions {
            1 => LAYER_RATE_WINDOW,
            2 => LAYER_RATE_WINDOW * 4,
            _ => LAYER_RATE_WINDOW * 8,
        })
    }

    pub(super) fn target(&self) -> &Arc<str> {
        assert_eq!(self.pending.is_some(), self.pending_generation.is_some());
        self.pending.as_ref().unwrap_or(&self.forwarding)
    }
}
