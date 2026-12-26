// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::{Duration, Instant};

use fluxer_voice_protocol::media_contract::MEDIA_DATAGRAM_LEN_MAX;

use crate::sfu::session::TrackSource;

pub const AUDIO_BYTES_PER_SEC: u64 = 250_000;
pub const AUDIO_PACKETS_PER_SEC: u64 = 100;

pub const CAMERA_BYTES_PER_SEC: u64 = 1_000_000;
pub const CAMERA_PACKETS_PER_SEC: u64 = 1_500;

pub const SCREEN_VIDEO_BYTES_PER_SEC: u64 = 18_750_000;
pub const SCREEN_VIDEO_PACKETS_PER_SEC: u64 = 18_000;

pub const RTX_SHARE_DIVISOR: u64 = 4;

pub const TOTAL_BYTES_PER_SEC: u64 = 21_250_000;
pub const TOTAL_PACKETS_PER_SEC: u64 = 25_000;

pub const FEEDBACK_BYTES_PER_SEC: u64 = 64 * 1024;
pub const FEEDBACK_PACKETS_PER_SEC: u64 = 256;

pub const UNKNOWN_BYTES_PER_SEC: u64 = 512 * 1024;
pub const UNKNOWN_PACKETS_PER_SEC: u64 = 256;

pub const BYTES_BUCKET_DEPTH_MILLIS: u64 = 1_000;
pub const PACKETS_BUCKET_DEPTH_MILLIS: u64 = 250;
pub const FRAMES_BUCKET_DEPTH_MILLIS: u64 = 1_000;

pub const ASSIGNED_RATE_HEADROOM_PERCENT: u64 = 150;
pub const ASSIGNED_POLICE_HEADROOM_PERCENT: u64 = 110;
pub const ASSIGNED_FRAME_HISTORY: usize = 8;
pub const GROSS_OVERRUN_FACTOR: u64 = 3;
pub const GROSS_OVERRUN_WINDOW: Duration = Duration::from_millis(500);
pub const GROSS_OVERRUN_SUSTAINED: Duration = Duration::from_millis(2_000);
pub const CAMERA_INGRESS_BYTES_PER_SECOND_HARD_MAX: u64 = 2_500_000;
pub const CAMERA_DERIVED_PACKET_BYTES: u64 = 500;
pub const AUDIO_PRIMARY_HEADROOM_PERCENT: u64 = 150;
pub const AUDIO_PRIMARY_DEPTH_MILLIS: u64 = 2_000;
pub const ASSIGNED_BUCKET_DEPTH_MILLIS: u64 = 2_000;
pub const ASSIGNED_PACKET_PAYLOAD_FLOOR_BYTES: u64 = 200;
pub const ASSIGNED_BYTES_CAPACITY_FLOOR_BYTES: u64 = MEDIA_DATAGRAM_LEN_MAX as u64;

const NANOS_PER_SEC: u128 = 1_000_000_000;
const MILLIS_PER_SEC: u64 = 1_000;
const BITS_PER_BYTE: u64 = 8;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IngressDecision {
    Allow,
    Drop,
    Shed,
    Police,
}

impl IngressDecision {
    pub fn admitted(self) -> bool {
        self == Self::Allow
    }
}

#[derive(Debug, Clone, Copy)]
pub struct IngressCaps {
    pub audio_bytes_per_sec: u64,
    pub audio_packets_per_sec: u64,
    pub camera_bytes_per_sec: u64,
    pub camera_packets_per_sec: u64,
    pub screen_video_bytes_per_sec: u64,
    pub screen_video_packets_per_sec: u64,
    pub total_bytes_per_sec: u64,
    pub total_packets_per_sec: u64,
    pub camera_bytes_per_sec_max: u64,
}

impl Default for IngressCaps {
    fn default() -> Self {
        Self {
            audio_bytes_per_sec: AUDIO_BYTES_PER_SEC,
            audio_packets_per_sec: AUDIO_PACKETS_PER_SEC,
            camera_bytes_per_sec: CAMERA_BYTES_PER_SEC,
            camera_packets_per_sec: CAMERA_PACKETS_PER_SEC,
            screen_video_bytes_per_sec: SCREEN_VIDEO_BYTES_PER_SEC,
            screen_video_packets_per_sec: SCREEN_VIDEO_PACKETS_PER_SEC,
            total_bytes_per_sec: TOTAL_BYTES_PER_SEC,
            camera_bytes_per_sec_max: CAMERA_INGRESS_BYTES_PER_SECOND_HARD_MAX,
            total_packets_per_sec: TOTAL_PACKETS_PER_SEC,
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct TokenBucket {
    tokens_scaled: u64,
    capacity_scaled: u64,
    refill_per_sec: u64,
    last_refill: Instant,
}

impl TokenBucket {
    fn new(rate_per_sec: u64, depth_millis: u64, now: Instant) -> Self {
        Self::with_capacity_floor(rate_per_sec, depth_millis, 1, now)
    }

    fn with_capacity_floor(
        rate_per_sec: u64,
        depth_millis: u64,
        capacity_floor: u64,
        now: Instant,
    ) -> Self {
        assert!(rate_per_sec > 0);
        assert!(depth_millis > 0);
        assert!(capacity_floor > 0);
        let capacity = (rate_per_sec
            .checked_mul(depth_millis)
            .expect("token bucket capacity overflow")
            / MILLIS_PER_SEC)
            .max(capacity_floor);
        assert!(capacity > 0);
        let capacity_scaled_wide = u128::from(capacity) * NANOS_PER_SEC;
        assert!(capacity_scaled_wide <= u128::from(u64::MAX));
        let capacity_scaled = capacity_scaled_wide as u64;
        Self {
            tokens_scaled: capacity_scaled,
            capacity_scaled,
            refill_per_sec: rate_per_sec,
            last_refill: now,
        }
    }

    fn refill(&mut self, now: Instant) {
        assert!(self.tokens_scaled <= self.capacity_scaled);
        assert!(self.refill_per_sec > 0);
        let elapsed_nanos = now
            .checked_duration_since(self.last_refill)
            .expect("token bucket refill time moved backwards")
            .as_nanos();
        if elapsed_nanos == 0 {
            return;
        }
        let added = u128::from(self.refill_per_sec)
            .checked_mul(elapsed_nanos)
            .expect("token bucket refill overflow");
        let refilled = u128::from(self.tokens_scaled)
            .checked_add(added)
            .expect("token bucket token total overflow");
        self.tokens_scaled = refilled.min(u128::from(self.capacity_scaled)) as u64;
        self.last_refill = now;
        assert!(self.tokens_scaled <= self.capacity_scaled);
    }

    fn admits(&self, units: u64) -> bool {
        assert!(self.capacity_scaled > 0);
        assert!(self.tokens_scaled <= self.capacity_scaled);
        let cost = u128::from(units) * NANOS_PER_SEC;
        u128::from(self.tokens_scaled) >= cost
    }

    fn deduct(&mut self, units: u64) {
        assert!(self.tokens_scaled <= self.capacity_scaled);
        assert!(self.capacity_scaled > 0);
        let cost = u128::from(units) * NANOS_PER_SEC;
        let remaining = u128::from(self.tokens_scaled)
            .checked_sub(cost)
            .expect("token bucket deduction requires prior admission");
        self.tokens_scaled = remaining as u64;
        assert!(self.tokens_scaled <= self.capacity_scaled);
    }
}

fn bucket_rate_floor_per_sec(depth_millis: u64) -> u64 {
    assert!(depth_millis > 0);
    let floor = MILLIS_PER_SEC.div_ceil(depth_millis);
    assert!(floor > 0);
    floor
}

#[derive(Debug, Clone, Copy)]
struct SourceBuckets {
    bytes: TokenBucket,
    packets: TokenBucket,
}

impl SourceBuckets {
    fn new(bytes_per_sec: u64, packets_per_sec: u64, now: Instant) -> Self {
        assert!(bytes_per_sec > 0);
        assert!(packets_per_sec > 0);
        Self {
            bytes: TokenBucket::new(bytes_per_sec, BYTES_BUCKET_DEPTH_MILLIS, now),
            packets: TokenBucket::new(packets_per_sec, PACKETS_BUCKET_DEPTH_MILLIS, now),
        }
    }

    fn refill(&mut self, now: Instant) {
        assert!(self.bytes.capacity_scaled > 0);
        assert!(self.packets.capacity_scaled > 0);
        self.bytes.refill(now);
        self.packets.refill(now);
    }

    fn admits(&self, bytes: u64) -> bool {
        assert!(self.bytes.capacity_scaled > 0);
        assert!(self.packets.capacity_scaled > 0);
        if !self.bytes.admits(bytes) {
            return false;
        }
        self.packets.admits(1)
    }

    fn deduct(&mut self, bytes: u64) {
        assert!(self.bytes.capacity_scaled > 0);
        assert!(self.packets.capacity_scaled > 0);
        self.bytes.deduct(bytes);
        self.packets.deduct(1);
    }
}

#[derive(Debug, Clone)]
pub struct IngressLimiter {
    mic: SourceBuckets,
    camera: SourceBuckets,
    screen_video: SourceBuckets,
    screen_audio: SourceBuckets,
    rtx: SourceBuckets,
    padding: SourceBuckets,
    unknown: SourceBuckets,
    total: SourceBuckets,
    feedback: SourceBuckets,
    nack_rtx: SourceBuckets,
    camera_floor: (u64, u64),
    camera_bytes_per_sec_max: u64,
    dropped_bytes: u64,
    dropped_packets: u64,
    listen_only: bool,
    listen_only_dropped_packets: u64,
}

impl IngressLimiter {
    pub fn new(now: Instant) -> Self {
        Self::with_caps(IngressCaps::default(), now)
    }

    pub fn with_caps(caps: IngressCaps, now: Instant) -> Self {
        let rtx_bytes_per_sec = caps.screen_video_bytes_per_sec / RTX_SHARE_DIVISOR;
        let rtx_packets_per_sec = caps.screen_video_packets_per_sec / RTX_SHARE_DIVISOR;
        let limiter = Self {
            mic: SourceBuckets::new(caps.audio_bytes_per_sec, caps.audio_packets_per_sec, now),
            camera: SourceBuckets::new(caps.camera_bytes_per_sec, caps.camera_packets_per_sec, now),
            screen_video: SourceBuckets::new(
                caps.screen_video_bytes_per_sec,
                caps.screen_video_packets_per_sec,
                now,
            ),
            screen_audio: SourceBuckets::new(
                caps.audio_bytes_per_sec,
                caps.audio_packets_per_sec,
                now,
            ),
            rtx: SourceBuckets::new(rtx_bytes_per_sec, rtx_packets_per_sec, now),
            padding: SourceBuckets::new(
                caps.screen_video_bytes_per_sec
                    .min(caps.total_bytes_per_sec),
                caps.screen_video_packets_per_sec
                    .min(caps.total_packets_per_sec),
                now,
            ),
            unknown: SourceBuckets::new(UNKNOWN_BYTES_PER_SEC, UNKNOWN_PACKETS_PER_SEC, now),
            total: SourceBuckets::new(caps.total_bytes_per_sec, caps.total_packets_per_sec, now),
            feedback: SourceBuckets::new(FEEDBACK_BYTES_PER_SEC, FEEDBACK_PACKETS_PER_SEC, now),
            nack_rtx: SourceBuckets::new(rtx_bytes_per_sec, rtx_packets_per_sec, now),
            camera_floor: (caps.camera_bytes_per_sec, caps.camera_packets_per_sec),
            camera_bytes_per_sec_max: caps.camera_bytes_per_sec_max,
            dropped_bytes: 0,
            dropped_packets: 0,
            listen_only: false,
            listen_only_dropped_packets: 0,
        };
        assert_eq!(limiter.dropped_packets, 0);
        assert!(!limiter.listen_only);
        assert!(limiter.total.bytes.capacity_scaled > 0);
        limiter
    }

    pub fn charge(&mut self, source: TrackSource, bytes: u64, now: Instant) -> IngressDecision {
        assert!(self.total.bytes.capacity_scaled > 0);
        assert!(self.total.packets.capacity_scaled > 0);
        self.source_mut(source).refill(now);
        self.total.refill(now);
        let source_admitted = {
            let source_buckets = self.source_ref(source);
            source_buckets.admits(bytes)
        };
        if !source_admitted {
            return self.record_drop(bytes);
        }
        if !self.total.admits(bytes) {
            return self.record_drop(bytes);
        }
        self.source_mut(source).deduct(bytes);
        self.total.deduct(bytes);
        IngressDecision::Allow
    }

    pub fn charge_padding(&mut self, bytes: u64, now: Instant) -> IngressDecision {
        assert!(self.padding.bytes.capacity_scaled > 0);
        assert!(self.padding.packets.capacity_scaled > 0);
        self.padding.refill(now);
        self.total.refill(now);
        if !self.padding.admits(bytes) {
            return self.record_drop(bytes);
        }
        if !self.total.admits(bytes) {
            return self.record_drop(bytes);
        }
        self.padding.deduct(bytes);
        self.total.deduct(bytes);
        IngressDecision::Allow
    }

    pub fn charge_shed(&mut self, bytes: u64, now: Instant) -> IngressDecision {
        self.total.refill(now);
        if !self.total.admits(bytes) {
            return self.record_drop(bytes);
        }
        self.total.deduct(bytes);
        IngressDecision::Shed
    }

    pub fn charge_feedback(&mut self, bytes: u64, now: Instant) -> IngressDecision {
        self.feedback.refill(now);
        if self.feedback.admits(bytes) {
            self.feedback.deduct(bytes);
            IngressDecision::Allow
        } else {
            IngressDecision::Drop
        }
    }

    pub fn charge_nack_rtx(&mut self, bytes: u64, now: Instant) -> IngressDecision {
        self.nack_rtx.refill(now);
        if self.nack_rtx.admits(bytes) {
            self.nack_rtx.deduct(bytes);
            IngressDecision::Allow
        } else {
            IngressDecision::Drop
        }
    }

    pub fn charge_unknown(&mut self, bytes: u64, now: Instant) -> IngressDecision {
        assert!(self.unknown.bytes.capacity_scaled > 0);
        assert!(self.unknown.packets.capacity_scaled > 0);
        self.unknown.refill(now);
        self.total.refill(now);
        if !self.unknown.admits(bytes) {
            return self.record_drop(bytes);
        }
        if !self.total.admits(bytes) {
            return self.record_drop(bytes);
        }
        self.unknown.deduct(bytes);
        self.total.deduct(bytes);
        IngressDecision::Allow
    }

    pub fn derive_camera_bucket(&mut self, granted_layer_sum_bps: u64, now: Instant) -> u64 {
        let bytes_per_sec = camera_ingress_bytes_per_second(
            granted_layer_sum_bps,
            self.camera_floor.0,
            self.camera_bytes_per_sec_max,
        );
        let packets_per_sec =
            (bytes_per_sec / CAMERA_DERIVED_PACKET_BYTES).max(self.camera_floor.1);
        self.camera.retune(bytes_per_sec, packets_per_sec, now);
        bytes_per_sec
    }

    pub fn set_listen_only(&mut self, listen_only: bool) {
        self.listen_only = listen_only;
        assert_eq!(self.listen_only, listen_only);
    }

    pub fn listen_only(&self) -> bool {
        self.listen_only
    }

    pub fn charge_listen_only(&mut self, bytes: u64) -> IngressDecision {
        assert!(self.listen_only);
        self.listen_only_dropped_packets = self
            .listen_only_dropped_packets
            .checked_add(1)
            .expect("listen-only dropped-packet count overflow");
        let decision = self.record_drop(bytes);
        assert_eq!(decision, IngressDecision::Drop);
        decision
    }

    pub fn listen_only_dropped_packets(&self) -> u64 {
        assert!(self.listen_only_dropped_packets <= self.dropped_packets);
        self.listen_only_dropped_packets
    }

    fn record_drop(&mut self, bytes: u64) -> IngressDecision {
        self.dropped_bytes = self
            .dropped_bytes
            .checked_add(bytes)
            .expect("ingress dropped-byte count overflow");
        self.dropped_packets = self
            .dropped_packets
            .checked_add(1)
            .expect("ingress dropped-packet count overflow");
        IngressDecision::Drop
    }

    pub fn dropped_bytes(&self) -> u64 {
        assert!(self.total.bytes.capacity_scaled > 0);
        assert!(self.mic.bytes.capacity_scaled > 0);
        self.dropped_bytes
    }

    pub fn dropped_packets(&self) -> u64 {
        assert!(self.total.packets.capacity_scaled > 0);
        assert!(self.mic.packets.capacity_scaled > 0);
        self.dropped_packets
    }

    fn source_mut(&mut self, source: TrackSource) -> &mut SourceBuckets {
        let buckets = match source {
            TrackSource::Mic => &mut self.mic,
            TrackSource::Camera => &mut self.camera,
            TrackSource::ScreenVideo => &mut self.screen_video,
            TrackSource::ScreenAudio => &mut self.screen_audio,
            TrackSource::Rtx => &mut self.rtx,
        };
        assert!(buckets.bytes.capacity_scaled > 0);
        assert!(buckets.packets.capacity_scaled > 0);
        buckets
    }

    fn source_ref(&self, source: TrackSource) -> &SourceBuckets {
        let buckets = match source {
            TrackSource::Mic => &self.mic,
            TrackSource::Camera => &self.camera,
            TrackSource::ScreenVideo => &self.screen_video,
            TrackSource::ScreenAudio => &self.screen_audio,
            TrackSource::Rtx => &self.rtx,
        };
        assert!(buckets.bytes.capacity_scaled > 0);
        assert!(buckets.packets.capacity_scaled > 0);
        buckets
    }
}

pub fn camera_ingress_bytes_per_second(layer_sum_bps: u64, floor: u64, hard_max: u64) -> u64 {
    let bytes = layer_sum_bps / BITS_PER_BYTE;
    let derived = with_headroom(bytes, ASSIGNED_RATE_HEADROOM_PERCENT)
        .saturating_add(bytes / RTX_SHARE_DIVISOR);
    derived.max(floor).min(hard_max.max(floor))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AssignedStreamCeiling {
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
}

impl AssignedStreamCeiling {
    fn covers(self, other: Self) -> bool {
        self.max_bitrate_bps >= other.max_bitrate_bps && self.max_framerate >= other.max_framerate
    }

    fn widest(self, other: Self) -> Self {
        Self {
            max_bitrate_bps: self.max_bitrate_bps.max(other.max_bitrate_bps),
            max_framerate: self.max_framerate.max(other.max_framerate),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct AssignedStreamPacket {
    pub bytes: u64,
    pub timestamp: u32,
    pub frame_start: bool,
    pub keyframe_start: bool,
    pub breach_exempt: bool,
    pub now: Instant,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum FrameCharge {
    Own,
    Lent,
    Refused,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AssignedStreamVerdict {
    pub decision: IngressDecision,
    pub gross_overrun: bool,
}

#[derive(Debug, Clone, Copy)]
struct FrameCreditBucket {
    balance_scaled: i128,
    capacity_scaled: i128,
    refill_per_sec: u64,
    last_refill: Instant,
}

impl FrameCreditBucket {
    fn new(rate_per_sec: u64, capacity_floor: u64, now: Instant) -> Self {
        let capacity_scaled = Self::capacity_scaled(rate_per_sec, capacity_floor);
        Self {
            balance_scaled: capacity_scaled,
            capacity_scaled,
            refill_per_sec: rate_per_sec,
            last_refill: now,
        }
    }

    fn capacity_scaled(rate_per_sec: u64, capacity_floor: u64) -> i128 {
        assert!(rate_per_sec > 0);
        assert!(capacity_floor > 0);
        let capacity = (rate_per_sec
            .checked_mul(ASSIGNED_BUCKET_DEPTH_MILLIS)
            .expect("frame credit capacity overflow")
            / MILLIS_PER_SEC)
            .max(capacity_floor);
        let capacity_scaled = i128::from(capacity) * NANOS_PER_SEC as i128;
        assert!(capacity_scaled > 0);
        capacity_scaled
    }

    fn retune(&mut self, rate_per_sec: u64, capacity_floor: u64, now: Instant) {
        self.refill(now);
        self.capacity_scaled = Self::capacity_scaled(rate_per_sec, capacity_floor);
        self.refill_per_sec = rate_per_sec;
        self.balance_scaled = self
            .balance_scaled
            .clamp(-self.capacity_scaled, self.capacity_scaled);
    }

    fn refill(&mut self, now: Instant) {
        assert!(self.balance_scaled <= self.capacity_scaled);
        assert!(self.balance_scaled >= -self.capacity_scaled);
        let elapsed_nanos = now
            .checked_duration_since(self.last_refill)
            .expect("frame credit refill time moved backwards")
            .as_nanos();
        if elapsed_nanos == 0 {
            return;
        }
        let added =
            i128::try_from(u128::from(self.refill_per_sec) * elapsed_nanos).unwrap_or(i128::MAX);
        self.balance_scaled = self
            .balance_scaled
            .saturating_add(added)
            .min(self.capacity_scaled);
        self.last_refill = now;
    }

    fn cost(units: u64) -> i128 {
        i128::from(units) * NANOS_PER_SEC as i128
    }

    fn covers(&self, units: u64) -> bool {
        self.balance_scaled >= Self::cost(units)
    }

    fn debt_covers(&self, units: u64) -> bool {
        self.balance_scaled - Self::cost(units) >= -self.capacity_scaled
    }

    fn deduct(&mut self, units: u64) {
        assert!(self.debt_covers(units));
        self.balance_scaled -= Self::cost(units);
        assert!(self.balance_scaled >= -self.capacity_scaled);
    }

    fn deduct_saturating(&mut self, units: u64) {
        self.balance_scaled = self
            .balance_scaled
            .saturating_sub(Self::cost(units))
            .max(-self.capacity_scaled);
    }
}

impl TokenBucket {
    fn retune(&mut self, rate_per_sec: u64, depth_millis: u64, now: Instant) {
        self.refill(now);
        let fresh = Self::new(rate_per_sec, depth_millis, now);
        self.capacity_scaled = fresh.capacity_scaled;
        self.refill_per_sec = rate_per_sec;
        self.tokens_scaled = self.tokens_scaled.min(self.capacity_scaled);
    }
}

impl SourceBuckets {
    fn retune(&mut self, bytes_per_sec: u64, packets_per_sec: u64, now: Instant) {
        assert!(bytes_per_sec > 0);
        assert!(packets_per_sec > 0);
        self.bytes
            .retune(bytes_per_sec, BYTES_BUCKET_DEPTH_MILLIS, now);
        self.packets
            .retune(packets_per_sec, PACKETS_BUCKET_DEPTH_MILLIS, now);
    }
}

#[derive(Debug, Clone, Copy)]
struct FrameHistory {
    entries: [(u32, bool); ASSIGNED_FRAME_HISTORY],
    len: usize,
    next: usize,
}

impl FrameHistory {
    const fn new() -> Self {
        Self {
            entries: [(0, false); ASSIGNED_FRAME_HISTORY],
            len: 0,
            next: 0,
        }
    }

    fn position(&self, timestamp: u32) -> Option<usize> {
        assert!(self.len <= ASSIGNED_FRAME_HISTORY);
        self.entries[..self.len]
            .iter()
            .position(|(entry, _)| *entry == timestamp)
    }

    fn admitted(&self, timestamp: u32) -> Option<bool> {
        self.position(timestamp).map(|index| self.entries[index].1)
    }

    fn record(&mut self, timestamp: u32, admitted: bool) {
        if let Some(index) = self.position(timestamp) {
            self.entries[index].1 = admitted;
            return;
        }
        self.entries[self.next] = (timestamp, admitted);
        self.next = (self.next + 1) % ASSIGNED_FRAME_HISTORY;
        self.len = (self.len + 1).min(ASSIGNED_FRAME_HISTORY);
    }
}

#[derive(Debug, Clone, Copy)]
struct GrossOverrun {
    window_start: Instant,
    window_bytes: u64,
    over_since: Option<Instant>,
}

impl GrossOverrun {
    const fn new(now: Instant) -> Self {
        Self {
            window_start: now,
            window_bytes: 0,
            over_since: None,
        }
    }

    fn observe(&mut self, bytes: u64, grant_bytes_per_sec: u64, now: Instant) -> bool {
        let elapsed = now
            .checked_duration_since(self.window_start)
            .expect("gross overrun time moved backwards");
        if elapsed >= GROSS_OVERRUN_WINDOW {
            let elapsed_millis = u64::try_from(elapsed.as_millis()).unwrap_or(u64::MAX);
            let allowance = u128::from(grant_bytes_per_sec)
                * u128::from(GROSS_OVERRUN_FACTOR)
                * u128::from(elapsed_millis)
                / u128::from(MILLIS_PER_SEC);
            if u128::from(self.window_bytes) > allowance {
                self.over_since.get_or_insert(self.window_start);
            } else {
                self.over_since = None;
            }
            self.window_start = now;
            self.window_bytes = 0;
        }
        self.window_bytes = self.window_bytes.saturating_add(bytes);
        let sustained = self
            .over_since
            .is_some_and(|since| now.duration_since(since) >= GROSS_OVERRUN_SUSTAINED);
        if sustained {
            self.over_since = None;
        }
        sustained
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LendingRates {
    pub bytes_per_sec: u64,
    pub packets_per_sec: u64,
}

impl LendingRates {
    pub const NONE: Self = Self {
        bytes_per_sec: 0,
        packets_per_sec: 0,
    };

    pub fn plus(self, other: Self) -> Self {
        Self {
            bytes_per_sec: self.bytes_per_sec.saturating_add(other.bytes_per_sec),
            packets_per_sec: self.packets_per_sec.saturating_add(other.packets_per_sec),
        }
    }
}

#[derive(Debug, Clone, Copy, Default)]
pub struct SourceCreditPool {
    credit: Option<(FrameCreditBucket, FrameCreditBucket)>,
}

impl SourceCreditPool {
    pub fn lend(&mut self, rates: LendingRates, now: Instant) {
        if rates.bytes_per_sec == 0 || rates.packets_per_sec == 0 {
            self.credit = None;
            return;
        }
        match self.credit.as_mut() {
            Some((bytes, packets)) => {
                bytes.retune(
                    rates.bytes_per_sec,
                    ASSIGNED_BYTES_CAPACITY_FLOOR_BYTES,
                    now,
                );
                packets.retune(rates.packets_per_sec, 1, now);
            }
            None => {
                self.credit = Some((
                    FrameCreditBucket::new(
                        rates.bytes_per_sec,
                        ASSIGNED_BYTES_CAPACITY_FLOOR_BYTES,
                        now,
                    ),
                    FrameCreditBucket::new(rates.packets_per_sec, 1, now),
                ));
            }
        }
    }

    fn lends(&self, bytes: u64, into_debt: bool) -> bool {
        self.credit.is_some_and(|(credit, packets)| {
            if into_debt {
                credit.debt_covers(bytes) && packets.debt_covers(1)
            } else {
                credit.covers(bytes) && packets.covers(1)
            }
        })
    }

    fn spend(&mut self, bytes: u64) {
        if let Some((credit, packets)) = self.credit.as_mut() {
            credit.deduct_saturating(bytes);
            packets.deduct_saturating(1);
        }
    }

    pub fn charge_penalty(&mut self, bytes: u64) {
        if let Some((credit, _)) = self.credit.as_mut() {
            credit.deduct_saturating(bytes);
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct AssignedStreamLimit {
    ceiling: AssignedStreamCeiling,
    pending: Option<(AssignedStreamCeiling, Instant)>,
    headroom_percent: u64,
    bytes: FrameCreditBucket,
    packets: FrameCreditBucket,
    frames: TokenBucket,
    history: FrameHistory,
    overrun: GrossOverrun,
}

#[derive(Debug, Clone, Copy)]
struct AssignedRates {
    bytes_per_sec: u64,
    packets_per_sec: u64,
    frames_per_sec: u64,
}

fn with_headroom(rate: u64, headroom_percent: u64) -> u64 {
    rate.checked_mul(headroom_percent)
        .expect("assigned stream rate overflow")
        / 100
}

fn assigned_rates(ceiling: AssignedStreamCeiling, headroom_percent: u64) -> AssignedRates {
    assert!(ceiling.max_bitrate_bps > 0);
    assert!(ceiling.max_framerate > 0);
    assert!(headroom_percent >= 100);
    let bytes_per_sec = with_headroom(
        u64::from(ceiling.max_bitrate_bps) / BITS_PER_BYTE,
        headroom_percent,
    )
    .max(bucket_rate_floor_per_sec(ASSIGNED_BUCKET_DEPTH_MILLIS));
    let packets_per_sec = (bytes_per_sec / ASSIGNED_PACKET_PAYLOAD_FLOOR_BYTES)
        .max(bucket_rate_floor_per_sec(ASSIGNED_BUCKET_DEPTH_MILLIS));
    let frames_per_sec = with_headroom(u64::from(ceiling.max_framerate), headroom_percent)
        .max(bucket_rate_floor_per_sec(FRAMES_BUCKET_DEPTH_MILLIS));
    AssignedRates {
        bytes_per_sec,
        packets_per_sec,
        frames_per_sec,
    }
}

impl AssignedStreamLimit {
    pub fn new(ceiling: AssignedStreamCeiling, now: Instant) -> Self {
        let rates = assigned_rates(ceiling, ASSIGNED_RATE_HEADROOM_PERCENT);
        Self {
            ceiling,
            pending: None,
            headroom_percent: ASSIGNED_RATE_HEADROOM_PERCENT,
            bytes: FrameCreditBucket::new(
                rates.bytes_per_sec,
                ASSIGNED_BYTES_CAPACITY_FLOOR_BYTES,
                now,
            ),
            packets: FrameCreditBucket::new(rates.packets_per_sec, 1, now),
            frames: TokenBucket::new(rates.frames_per_sec, FRAMES_BUCKET_DEPTH_MILLIS, now),
            history: FrameHistory::new(),
            overrun: GrossOverrun::new(now),
        }
    }

    pub fn ceiling(&self) -> AssignedStreamCeiling {
        self.ceiling
    }

    pub fn granted(&self) -> AssignedStreamCeiling {
        self.pending.map_or(self.ceiling, |(ceiling, _)| ceiling)
    }

    pub fn policed_at(&self, now: Instant) -> AssignedStreamCeiling {
        match self.pending {
            Some((ceiling, until)) if now >= until => ceiling,
            _ => self.ceiling,
        }
    }

    pub fn grace_until(&self, now: Instant) -> Option<Instant> {
        self.pending
            .map(|(_, until)| until)
            .filter(|until| *until > now)
    }

    pub fn headroom_percent(&self) -> u64 {
        self.headroom_percent
    }

    pub fn regrant(
        &mut self,
        ceiling: AssignedStreamCeiling,
        grace_until: Option<Instant>,
        now: Instant,
    ) {
        assert!(ceiling.max_bitrate_bps > 0);
        assert!(ceiling.max_framerate > 0);
        let decrease = !ceiling.covers(self.ceiling);
        match grace_until {
            Some(until) if decrease && until > now => {
                let until = match self.pending {
                    Some((pending, pending_until)) if pending == ceiling => {
                        pending_until.min(until)
                    }
                    _ => until,
                };
                self.pending = Some((ceiling, until));
                self.retune(self.ceiling.widest(ceiling), now);
            }
            _ => {
                self.pending = None;
                self.retune(ceiling, now);
            }
        }
    }

    pub fn set_headroom_percent(&mut self, headroom_percent: u64, now: Instant) {
        assert!((100..=ASSIGNED_RATE_HEADROOM_PERCENT).contains(&headroom_percent));
        if headroom_percent == self.headroom_percent {
            return;
        }
        self.headroom_percent = headroom_percent;
        self.retune(self.ceiling, now);
    }

    fn retune(&mut self, ceiling: AssignedStreamCeiling, now: Instant) {
        let rates = assigned_rates(ceiling, self.headroom_percent);
        self.ceiling = ceiling;
        self.bytes.retune(
            rates.bytes_per_sec,
            ASSIGNED_BYTES_CAPACITY_FLOOR_BYTES,
            now,
        );
        self.packets.retune(rates.packets_per_sec, 1, now);
        self.frames
            .retune(rates.frames_per_sec, FRAMES_BUCKET_DEPTH_MILLIS, now);
    }

    fn settle(&mut self, now: Instant) {
        let Some((ceiling, until)) = self.pending else {
            return;
        };
        if now < until {
            return;
        }
        self.pending = None;
        self.retune(ceiling, now);
        self.overrun = GrossOverrun::new(now);
    }

    fn refill(&mut self, now: Instant) {
        self.settle(now);
        self.bytes.refill(now);
        self.packets.refill(now);
        self.frames.refill(now);
    }

    pub fn lending_rates(&self) -> LendingRates {
        LendingRates {
            bytes_per_sec: self.bytes.refill_per_sec,
            packets_per_sec: self.packets.refill_per_sec,
        }
    }

    pub fn charge(
        &mut self,
        packet: AssignedStreamPacket,
        pool: &mut SourceCreditPool,
    ) -> AssignedStreamVerdict {
        let AssignedStreamPacket {
            bytes,
            timestamp,
            frame_start,
            keyframe_start,
            breach_exempt,
            now,
        } = packet;
        assert!(frame_start || !keyframe_start);
        self.refill(now);
        let charged = if frame_start {
            self.charge_frame_start(bytes, keyframe_start, timestamp, pool)
        } else {
            self.charge_continuation(bytes, timestamp, pool)
        };
        let gross_overrun =
            self.observe_overrun(bytes, breach_exempt || charged == FrameCharge::Lent, now);
        AssignedStreamVerdict {
            decision: if charged == FrameCharge::Refused {
                IngressDecision::Police
            } else {
                IngressDecision::Allow
            },
            gross_overrun,
        }
    }

    pub fn observe_overrun(&mut self, bytes: u64, breach_exempt: bool, now: Instant) -> bool {
        self.refill(now);
        let ceiling_bytes_per_sec = u64::from(self.ceiling.max_bitrate_bps) / BITS_PER_BYTE;
        let breach_bytes = if breach_exempt { 0 } else { bytes };
        self.overrun
            .observe(breach_bytes, ceiling_bytes_per_sec, now)
    }

    fn charge_credit(&mut self, bytes: u64, own: bool, pool: &mut SourceCreditPool) -> FrameCharge {
        pool.spend(bytes);
        if own {
            self.bytes.deduct(bytes);
            self.packets.deduct(1);
            return FrameCharge::Own;
        }
        self.bytes.deduct_saturating(bytes);
        self.packets.deduct_saturating(1);
        FrameCharge::Lent
    }

    fn charge_continuation(
        &mut self,
        bytes: u64,
        timestamp: u32,
        pool: &mut SourceCreditPool,
    ) -> FrameCharge {
        if self.history.admitted(timestamp) != Some(true) {
            return FrameCharge::Refused;
        }
        let own = self.bytes.debt_covers(bytes) && self.packets.debt_covers(1);
        if !own && !pool.lends(bytes, true) {
            self.history.record(timestamp, false);
            return FrameCharge::Refused;
        }
        self.charge_credit(bytes, own, pool)
    }

    fn charge_frame_start(
        &mut self,
        bytes: u64,
        keyframe: bool,
        timestamp: u32,
        pool: &mut SourceCreditPool,
    ) -> FrameCharge {
        let own = if keyframe {
            self.bytes.debt_covers(bytes) && self.packets.debt_covers(1)
        } else {
            self.bytes.covers(bytes) && self.packets.covers(1)
        };
        let admitted = self.frames.admits(1) && (own || pool.lends(bytes, keyframe));
        self.history.record(timestamp, admitted);
        if !admitted {
            return FrameCharge::Refused;
        }
        self.frames.deduct(1);
        self.charge_credit(bytes, own, pool)
    }

    pub fn charge_hidden_frame(&mut self, timestamp: u32, now: Instant) -> IngressDecision {
        self.refill(now);
        if !self.frames.admits(1) {
            self.history.record(timestamp, false);
            return IngressDecision::Police;
        }
        self.frames.deduct(1);
        IngressDecision::Allow
    }

    pub fn refuse_frame(&mut self, timestamp: u32) {
        self.history.record(timestamp, false);
    }

    pub fn charge_penalty(&mut self, bytes: u64, now: Instant) {
        self.refill(now);
        self.bytes.deduct_saturating(bytes);
    }
}

#[derive(Debug, Clone, Copy)]
pub struct AudioPrimaryLimit {
    cap_bps: u32,
    bytes: TokenBucket,
}

fn audio_primary_bytes_per_sec(cap_bps: u32) -> u64 {
    with_headroom(
        u64::from(cap_bps) / BITS_PER_BYTE,
        AUDIO_PRIMARY_HEADROOM_PERCENT,
    )
    .max(bucket_rate_floor_per_sec(AUDIO_PRIMARY_DEPTH_MILLIS))
}

impl AudioPrimaryLimit {
    pub fn new(cap_bps: u32, now: Instant) -> Self {
        assert!(cap_bps > 0);
        Self {
            cap_bps,
            bytes: TokenBucket::new(
                audio_primary_bytes_per_sec(cap_bps),
                AUDIO_PRIMARY_DEPTH_MILLIS,
                now,
            ),
        }
    }

    pub fn cap_bps(&self) -> u32 {
        self.cap_bps
    }

    pub fn retune(&mut self, cap_bps: u32, now: Instant) {
        assert!(cap_bps > 0);
        if cap_bps == self.cap_bps {
            return;
        }
        self.cap_bps = cap_bps;
        self.bytes.retune(
            audio_primary_bytes_per_sec(cap_bps),
            AUDIO_PRIMARY_DEPTH_MILLIS,
            now,
        );
    }

    pub fn charge(&mut self, codec_bytes: u64, now: Instant) -> IngressDecision {
        self.bytes.refill(now);
        if !self.bytes.admits(codec_bytes) {
            return IngressDecision::Police;
        }
        self.bytes.deduct(codec_bytes);
        IngressDecision::Allow
    }
}

pub const ABUSE_WINDOW: Duration = Duration::from_millis(1_000);

pub const ABUSE_SUSTAINED_OVER_CAP: Duration = Duration::from_millis(3_000);

pub const ABUSE_COOLDOWN: Duration = Duration::from_millis(10_000);

pub const ABUSE_MIN_WINDOW_SAMPLES: u32 = 50;

pub const ABUSE_BREACHED_WINDOWS: u32 = 3;

#[derive(Debug, Clone)]
pub struct AbuseTracker {
    window_start: Instant,
    allowed_in_window: u32,
    dropped_in_window: u32,
    breached_windows: u32,
    over_cap_since: Option<Instant>,
    cooldown_until: Option<Instant>,
}

impl AbuseTracker {
    pub fn new(now: Instant) -> Self {
        let tracker = Self {
            window_start: now,
            allowed_in_window: 0,
            dropped_in_window: 0,
            breached_windows: 0,
            over_cap_since: None,
            cooldown_until: None,
        };
        assert_eq!(tracker.dropped_in_window, 0);
        assert!(tracker.over_cap_since.is_none());
        tracker
    }

    pub fn observe(&mut self, decision: IngressDecision, now: Instant) -> bool {
        match decision {
            IngressDecision::Allow => {
                self.allowed_in_window = self
                    .allowed_in_window
                    .checked_add(1)
                    .expect("ingress allowed-window count overflow");
                self.over_cap_since = None;
            }
            IngressDecision::Drop => {
                self.dropped_in_window = self
                    .dropped_in_window
                    .checked_add(1)
                    .expect("ingress dropped-window count overflow");
                if self.over_cap_since.is_none() {
                    self.over_cap_since = Some(now);
                }
            }
            IngressDecision::Shed | IngressDecision::Police => return false,
        }
        self.close_elapsed_window(now);
        if self.cooling(now) {
            return false;
        }
        if self.breached_windows >= ABUSE_BREACHED_WINDOWS || self.sustained_over_cap(now) {
            self.trip(now);
            return true;
        }
        false
    }

    pub fn observe_gross_overrun(&mut self, now: Instant) -> bool {
        if self.cooling(now) {
            return false;
        }
        self.trip(now);
        true
    }

    fn cooling(&self, now: Instant) -> bool {
        matches!(self.cooldown_until, Some(until) if now < until)
    }

    fn close_elapsed_window(&mut self, now: Instant) {
        let elapsed = now
            .checked_duration_since(self.window_start)
            .expect("ingress observation time moved backwards");
        if elapsed < ABUSE_WINDOW {
            return;
        }
        let total = self
            .allowed_in_window
            .checked_add(self.dropped_in_window)
            .expect("ingress observation-window count overflow");
        assert!(total >= self.dropped_in_window);
        assert!(total >= self.allowed_in_window);
        let breached =
            total >= ABUSE_MIN_WINDOW_SAMPLES && self.dropped_in_window > self.allowed_in_window;
        let follows_breached_window = elapsed < ABUSE_WINDOW * 2;
        self.breached_windows = match (breached, follows_breached_window) {
            (false, _) => 0,
            (true, false) => 1,
            (true, true) => self
                .breached_windows
                .checked_add(1)
                .expect("ingress breached-window count overflow"),
        };
        self.window_start = now;
        self.allowed_in_window = 0;
        self.dropped_in_window = 0;
        assert!(self.window_start <= now);
    }

    fn sustained_over_cap(&self, now: Instant) -> bool {
        match self.over_cap_since {
            Some(since) => {
                assert!(since <= now);
                now.duration_since(since) >= ABUSE_SUSTAINED_OVER_CAP
            }
            None => false,
        }
    }

    fn trip(&mut self, now: Instant) {
        self.cooldown_until = Some(now + ABUSE_COOLDOWN);
        self.over_cap_since = None;
        self.window_start = now;
        self.allowed_in_window = 0;
        self.dropped_in_window = 0;
        self.breached_windows = 0;
        assert!(self.cooldown_until.is_some());
        assert!(self.over_cap_since.is_none());
    }
}
