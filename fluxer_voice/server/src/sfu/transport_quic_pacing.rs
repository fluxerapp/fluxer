// SPDX-License-Identifier: AGPL-3.0-or-later

use super::transport_quic_egress::EgressLane;
use super::transport_quic_pacing_budget::{
    KEYFRAME_QUEUE_BYTES_MAX, SHARED_KEYFRAME_TARGET_NANOS, charged_ahead_nanos, drain_bps,
    keyframe_drain_bps, keyframe_due_nanos, keyframe_queue_wire_bytes, merged_queue_age_nanos,
    paced_wire_bytes, pacing_interval_nanos, shared_media_pacing_bps,
};
use super::{Duration, Instant, MEDIA_DATAGRAM_KIND_LEN, MEDIA_DATAGRAM_LEN_MAX};
use crate::sfu::forward::DOWNLINK_DATAGRAM_OVERHEAD_BYTES;

const QUIC_DATAGRAM_FRAME_HEADER_LEN: usize = 1 + 2;
const QUIC_STREAM_FRAME_HEADER_LEN_MAX: usize = 1 + 8 + 8 + 8;
const DOWNLINK_STREAM_PACKET_OVERHEAD_BYTES: usize =
    DOWNLINK_DATAGRAM_OVERHEAD_BYTES - MEDIA_DATAGRAM_KIND_LEN - QUIC_DATAGRAM_FRAME_HEADER_LEN
        + QUIC_STREAM_FRAME_HEADER_LEN_MAX;
const _: () =
    assert!(DOWNLINK_DATAGRAM_OVERHEAD_BYTES == 28 + 11 + 3 + 16 + MEDIA_DATAGRAM_KIND_LEN);
const _: () = assert!(DOWNLINK_STREAM_PACKET_OVERHEAD_BYTES == 28 + 11 + 25 + 16);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum PacedFraming {
    Datagram,
    Stream,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct PacingRates {
    pub(super) pacing_bps: u32,
    pub(super) keyframe_bps: u32,
}

impl PacingRates {
    fn assert_valid(self) {
        assert!(self.keyframe_bps > 0);
        assert!(self.keyframe_bps <= self.pacing_bps);
    }
}

const KEYFRAME_TARGET: Duration = Duration::from_nanos(SHARED_KEYFRAME_TARGET_NANOS);

struct KeyframeBurst {
    baseline_rtt: Option<Duration>,
    catch_up: Option<Instant>,
    start: Instant,
    protected_since: Instant,
    drain_bps: u32,
    video_at: Option<Instant>,
    draining: bool,
    video_released: bool,
    backlog_until: Option<Instant>,
}

impl KeyframeBurst {
    fn active(&self, now: Instant) -> bool {
        self.draining
            && now.saturating_duration_since(self.start)
                <= KEYFRAME_TARGET + super::QUIC_EGRESS_MEDIA_MAX_AGE
    }

    fn catches_up(&self, now: Instant) -> bool {
        now.saturating_duration_since(self.start) <= KEYFRAME_TARGET * 3
            || self.backlog_until.is_some_and(|until| now < until)
    }
}

const CAMERA_START_DRAIN_BPS: u32 = 600_000;
const CAMERA_START_FRAME_MAX: u64 = 4_096;
const CAMERA_START_BYTES_MAX: u64 = 3 * CAMERA_START_FRAME_MAX;
const CAMERA_START_WINDOW: Duration = Duration::from_millis(500);

const CAMERA_REFRESH_BYTES_MAX: u64 = 32 * 1_024;
const AUDIO_FLOWING: Duration = Duration::from_millis(100);
const CAMERA_CLEAR_RTT: Duration = Duration::from_millis(50);

struct CameraPath {
    rtt: Duration,
    at: Instant,
    sent: u64,
    lost: u64,
    congestion: u64,
}

#[derive(Default)]
struct CameraFrameBudget {
    first: Option<Instant>,
    bytes: u64,
}

#[derive(Default)]
pub(super) struct EgressPacer {
    camera_start: CameraFrameBudget,
    camera_path: Option<CameraPath>,
    camera_refresh: CameraFrameBudget,
    first_video_at: Option<Instant>,
    recent_keyframe_rate: Option<(Instant, u32)>,
    burst: Option<KeyframeBurst>,
    next_send_at: Option<Instant>,
    keyframe_next_send_at: Option<Instant>,
    keyframe_drain_next_send_at: Option<Instant>,
    last_chunk: Option<(Instant, usize)>,
    keyframe_queued_bytes: u64,
    low_keyframe_rate: Option<(Instant, u32)>,
    keyframe_enqueued_at: Option<Instant>,
    audio_at: Option<Instant>,
}

impl EgressPacer {
    pub(super) fn due_at(&self, now: Instant) -> Instant {
        let Some(next_send_at) = self.next_send_at else {
            return now;
        };
        next_send_at.max(now)
    }

    fn keyframe_due_at(&self, now: Instant) -> Instant {
        let Some(next_send_at) = self.keyframe_next_send_at else {
            return now;
        };
        next_send_at.max(now)
    }

    fn keyframe_burst_nanos(&self, keyframe_bps: u32, now: Instant) -> u64 {
        let burst = super::transport_quic_pacing_budget::KEYFRAME_BURST_NANOS;
        let audio_flowing = self
            .audio_at
            .is_some_and(|at| now.saturating_duration_since(at) < AUDIO_FLOWING);
        let queued_bits = u128::from(self.queued_wire_bytes()) * 8 * 1_000_000_000;
        let draining = queued_bits > u128::from(burst) * u128::from(keyframe_bps);
        if audio_flowing && draining { 0 } else { burst }
    }

    fn keyframe_drain_due_at(&self, now: Instant) -> Instant {
        let Some(next_send_at) = self.keyframe_drain_next_send_at else {
            return now;
        };
        next_send_at.max(now)
    }

    pub(super) fn enqueue_keyframe(&mut self, bytes: u64, rates: PacingRates, now: Instant) {
        rates.assert_valid();
        assert!(bytes > 0);
        assert!(bytes <= KEYFRAME_QUEUE_BYTES_MAX - self.keyframe_queued_bytes);
        assert_eq!(
            self.keyframe_queued_bytes == 0,
            self.keyframe_enqueued_at.is_none()
        );
        let age = self.keyframe_queued_for_nanos(now);
        let merged_age = merged_queue_age_nanos(age, self.keyframe_queued_bytes, bytes);
        assert!(merged_age <= age);
        self.keyframe_enqueued_at = Some(
            now.checked_sub(Duration::from_nanos(merged_age))
                .expect("merged keyframe queue age stays within the older enqueue instant"),
        );
        let overlaps = self.keyframe_queued_bytes > 0;
        if !overlaps && self.keyframe_due_at(now) == now
            || self.low_keyframe_rate.is_none_or(|(at, bps)| {
                rates.keyframe_bps <= bps || now.saturating_duration_since(at) > KEYFRAME_TARGET
            })
        {
            self.low_keyframe_rate = Some((now, rates.keyframe_bps));
        }
        self.observe_keyframe_rate(rates, now);
        self.keyframe_queued_bytes += bytes;
        if overlaps
            && self.first_video_at.is_some_and(|first| {
                now.saturating_duration_since(first) >= super::QUIC_EGRESS_MEDIA_MAX_AGE
            })
            && !self
                .burst
                .as_ref()
                .is_some_and(|burst| burst.draining && burst.catches_up(now))
            && merged_age < SHARED_KEYFRAME_TARGET_NANOS / 2
        {
            let required = drain_bps(
                self.queued_wire_bytes(),
                merged_age,
                u32::MAX,
                SHARED_KEYFRAME_TARGET_NANOS,
            );
            if required >= rates.keyframe_bps.div_ceil(2)
                && required <= rates.keyframe_bps.saturating_mul(2)
                && required <= shared_media_pacing_bps(rates.pacing_bps, rates.keyframe_bps)
            {
                let oldest = now
                    .checked_sub(super::QUIC_EGRESS_MEDIA_MAX_AGE)
                    .unwrap_or(now);
                let protected_since = self
                    .burst
                    .as_ref()
                    .filter(|burst| burst.catches_up(now))
                    .map_or(oldest, |burst| burst.protected_since.min(oldest));
                self.burst = Some(KeyframeBurst {
                    baseline_rtt: self
                        .camera_path
                        .as_ref()
                        .filter(|p| {
                            !p.rtt.is_zero()
                                && now.saturating_duration_since(p.at) < CAMERA_START_WINDOW
                        })
                        .map(|p| p.rtt),
                    catch_up: None,
                    start: now,
                    protected_since,
                    drain_bps: required,
                    video_at: None,
                    draining: true,
                    video_released: false,
                    backlog_until: None,
                });
            }
        }
    }

    pub(super) fn dequeue_keyframe(&mut self, bytes: u64) {
        assert!(bytes > 0);
        assert!(bytes <= self.keyframe_queued_bytes);
        assert!(self.keyframe_enqueued_at.is_some());
        self.keyframe_queued_bytes -= bytes;
        if self.keyframe_queued_bytes == 0 {
            self.keyframe_enqueued_at = None;
            self.recent_keyframe_rate = None;
            self.last_chunk = None;
            if let Some(burst) = self.burst.as_mut() {
                burst.draining = false;
                burst.video_at = None;
            }
        }
    }

    fn keyframe_queued_for_nanos(&self, now: Instant) -> u64 {
        self.keyframe_enqueued_at.map_or(0, |enqueued_at| {
            ahead_nanos(now.max(enqueued_at), enqueued_at)
        })
    }

    fn queued_wire_bytes(&self) -> u64 {
        keyframe_queue_wire_bytes(
            self.keyframe_queued_bytes,
            u64::try_from(MEDIA_DATAGRAM_LEN_MAX).expect("datagram length fits u64"),
            u64::try_from(DOWNLINK_STREAM_PACKET_OVERHEAD_BYTES)
                .expect("stream packet overhead fits u64"),
        )
    }

    pub(super) fn probe_retry(&self, now: Instant) -> Option<Instant> {
        self.burst
            .as_ref()
            .filter(|burst| burst.catches_up(now))
            .map(|_| now + Duration::from_millis(50))
    }

    pub(super) fn prioritizing_keyframes(&self, now: Instant) -> bool {
        self.keyframe_queued_bytes > 0 && self.burst.as_ref().is_some_and(|burst| burst.active(now))
    }

    pub(super) fn camera_backlog_until(&self) -> Option<Instant> {
        self.burst.as_ref()?.backlog_until
    }

    pub(super) fn video_age_limit(&self, queued_at: Instant) -> Duration {
        if self
            .burst
            .as_ref()
            .is_some_and(|burst| queued_at >= burst.protected_since && burst.catches_up(queued_at))
        {
            KEYFRAME_TARGET + super::QUIC_EGRESS_MEDIA_MAX_AGE
        } else {
            super::QUIC_EGRESS_MEDIA_MAX_AGE
        }
    }

    pub(super) fn video_not_before(
        &mut self,
        queued_at: Instant,
        now: Instant,
        depth: usize,
    ) -> Option<Instant> {
        let age_limit = self.video_age_limit(queued_at);
        let burst = self.burst.as_mut()?;
        if !burst.catches_up(now)
            || (!burst.draining
                && now.saturating_duration_since(queued_at) <= Duration::from_millis(20))
        {
            self.burst = None;
            return None;
        }
        if now.saturating_duration_since(queued_at) > super::QUIC_EGRESS_MEDIA_MAX_AGE {
            burst.backlog_until = Some((now + age_limit).min(burst.start + KEYFRAME_TARGET * 4));
        }
        burst.video_released |= depth >= super::QUIC_EGRESS_MEDIA_DEPTH_MAX / 2;
        if burst.video_released {
            return None;
        }
        if burst.active(now) && self.last_chunk.is_some() {
            let tail = burst.start + KEYFRAME_TARGET
                - Duration::from_nanos(super::transport_quic_pacing_budget::KEYFRAME_BURST_NANOS);
            let expires = queued_at + age_limit;
            if now < tail && now < expires {
                return Some(tail.min(now + Duration::from_millis(15)).min(expires));
            }
        }
        let at = burst.video_at.filter(|at| *at > now)?;
        if burst.draining {
            let expires = queued_at + age_limit;
            if now < expires {
                return Some(at.min(expires));
            }
        }
        Some(at)
    }

    pub(super) fn pace_camera_backlog(
        &mut self,
        now: Instant,
        due: Instant,
        bytes: usize,
        rtt: Duration,
    ) {
        let Some(burst) = self.burst.as_mut() else {
            return;
        };
        if burst.draining
            || burst.backlog_until.is_none()
            || !burst.catches_up(now)
            || rtt.is_zero()
        {
            return;
        }
        let Some(floor) = burst.baseline_rtt.as_mut() else {
            return;
        };
        *floor = rtt.min(*floor);
        let rise = rtt.saturating_sub(*floor);
        burst.catch_up =
            (rise < Duration::from_millis(5) && rtt <= CAMERA_CLEAR_RTT).then_some(now);
        let percent = if rise >= Duration::from_millis(20) {
            40
        } else if rise >= Duration::from_millis(7) {
            65
        } else {
            return;
        };
        let limit = (burst.drain_bps / 100 * percent).max(1);
        let delay = paced_interval_nanos(bytes, PacedFraming::Datagram, limit);
        let earliest = due + Duration::from_nanos(delay).min(super::QUIC_EGRESS_MEDIA_MAX_AGE);
        burst.video_at = burst.video_at.map(|at| at.max(earliest));
    }

    fn scheduled_rates(&self, rates: PacingRates, now: Instant) -> PacingRates {
        let Some(burst) = self.burst.as_ref() else {
            return rates;
        };
        if self.prioritizing_keyframes(now)
            || !burst.draining && burst.backlog_until.is_some() && burst.catches_up(now)
        {
            let falling_behind = rates.pacing_bps == rates.keyframe_bps
                && burst.active(now)
                && burst.drain_bps <= rates.pacing_bps
                && self.keyframe_queue_drain_bps(rates.pacing_bps, self.due_at(now))
                    > burst.drain_bps.saturating_add(burst.drain_bps / 50);
            let pacing_bps = if falling_behind {
                rates.pacing_bps.saturating_add(rates.pacing_bps / 4)
            } else {
                shared_media_pacing_bps(rates.pacing_bps, rates.keyframe_bps)
            };
            let catch_up = burst
                .catch_up
                .is_some_and(|at| now.saturating_duration_since(at) <= CAMERA_CLEAR_RTT);
            let catch_up = catch_up
                || (burst.active(now)
                    && rates.pacing_bps >= burst.drain_bps
                    && burst
                        .baseline_rtt
                        .is_some_and(|rtt| rtt <= Duration::from_millis(40))
                    && self.keyframe_queue_drain_bps(pacing_bps, self.due_at(now))
                        >= burst.drain_bps);
            let pacing_bps = if catch_up {
                let limit = burst.drain_bps.min(rates.pacing_bps);
                pacing_bps.max(limit.saturating_add(limit / 2))
            } else {
                pacing_bps
            };
            return PacingRates {
                pacing_bps,
                ..rates
            };
        }
        rates
    }

    fn keyframe_queue_drain_bps(&self, pacing_bps: u32, now: Instant) -> u32 {
        let wire = self.queued_wire_bytes();
        let age = self.keyframe_queued_for_nanos(now);
        if self.prioritizing_keyframes(now) {
            drain_bps(wire, age, pacing_bps, SHARED_KEYFRAME_TARGET_NANOS)
        } else {
            keyframe_drain_bps(wire, age, pacing_bps)
        }
    }

    fn charge_keyframe_lane(
        &mut self,
        bytes: usize,
        framing: PacedFraming,
        keyframe_bps: u32,
        now: Instant,
    ) {
        let ahead = ahead_nanos(self.keyframe_due_at(now), now);
        let interval = paced_interval_nanos(bytes, framing, keyframe_bps);
        let charged = charged_ahead_nanos(ahead, interval);
        assert!(charged >= ahead);
        self.keyframe_next_send_at = Some(
            now.checked_add(Duration::from_nanos(charged))
                .expect("bounded keyframe pacing debt fits Instant"),
        );
    }

    fn share_keyframe_lane(&mut self, packet_bytes: usize, rates: PacingRates, now: Instant) {
        rates.assert_valid();
        if self.keyframe_queued_bytes == 0 {
            return;
        }
        self.observe_keyframe_rate(rates, now);
        self.charge_keyframe_lane(
            packet_bytes,
            PacedFraming::Datagram,
            rates.keyframe_bps,
            now,
        );
    }

    fn observe_keyframe_rate(&mut self, rates: PacingRates, now: Instant) {
        self.recent_keyframe_rate =
            (rates.keyframe_bps < rates.pacing_bps).then_some((now, rates.keyframe_bps));
    }

    fn recent_drain_bps(&self, rates: PacingRates, now: Instant) -> u32 {
        let (Some((at, proven)), Some((low_at, low_bps))) =
            (self.recent_keyframe_rate, self.low_keyframe_rate)
        else {
            return 0;
        };
        if now.saturating_duration_since(at) > super::QUIC_EGRESS_MEDIA_MAX_AGE
            || now.saturating_duration_since(low_at) > KEYFRAME_TARGET
        {
            return 0;
        }
        proven
            .saturating_sub(low_bps)
            .min(proven / 2)
            .min(rates.pacing_bps)
    }

    fn drain_with_updated_rate(&self, now: Instant, fresh_bps: u32) -> Instant {
        let due = self.keyframe_drain_due_at(now);
        let Some((at, bytes)) = self.last_chunk.filter(|_| fresh_bps > 0) else {
            return due;
        };
        let interval = paced_interval_nanos(bytes, PacedFraming::Stream, fresh_bps);
        due.min(at + Duration::from_nanos(interval)).max(now)
    }

    pub(super) fn camera_path_clear(&mut self, path: quinn::PathStats, now: Instant) -> bool {
        if path.rtt > CAMERA_CLEAR_RTT {
            self.camera_path = None;
            return false;
        }
        let previous = self.camera_path.replace(CameraPath {
            rtt: path.rtt,
            at: now,
            sent: path.sent_packets,
            lost: path.lost_packets,
            congestion: path.congestion_events,
        });
        (path.lost_packets == 0 && path.congestion_events == 0)
            || previous.is_some_and(|prev| {
                let elapsed = now.saturating_duration_since(prev.at);
                path.sent_packets > prev.sent
                    && elapsed >= path.rtt
                    && path.lost_packets == prev.lost
                    && path.congestion_events == prev.congestion
                    && elapsed <= KEYFRAME_TARGET * 2
                    && self
                        .first_video_at
                        .is_some_and(|at| now.saturating_duration_since(at) > CAMERA_START_WINDOW)
            })
    }

    pub(super) fn camera_drain_bps(
        &mut self,
        bytes: u64,
        rates: PacingRates,
        now: Instant,
        clear: bool,
    ) -> u32 {
        let start = *self.camera_start.first.get_or_insert(now);
        self.camera_start.bytes = self.camera_start.bytes.saturating_add(bytes);
        if clear
            && bytes > CAMERA_START_FRAME_MAX
            && bytes <= CAMERA_REFRESH_BYTES_MAX
            && self
                .first_video_at
                .is_some_and(|at| now.saturating_duration_since(at) > CAMERA_START_WINDOW)
            && self.keyframe_queued_bytes == 0
            && self.burst.as_ref().is_none_or(|b| !b.catches_up(now))
        {
            let recent = &mut self.camera_refresh;
            let at = recent.first.get_or_insert(now);
            if now.saturating_duration_since(*at) >= KEYFRAME_TARGET {
                *at = now;
                recent.bytes = 0;
            }
            if bytes <= CAMERA_REFRESH_BYTES_MAX - recent.bytes {
                recent.bytes += bytes;
                return rates.keyframe_bps / 2;
            }
        }
        if !clear
            || bytes > CAMERA_START_FRAME_MAX
            || self.camera_start.bytes > CAMERA_START_BYTES_MAX
            || now.saturating_duration_since(
                self.first_video_at.map_or(start, |video| start.min(video)),
            ) > CAMERA_START_WINDOW
            || rates.pacing_bps < CAMERA_START_DRAIN_BPS * 4
            || rates.keyframe_bps >= CAMERA_START_DRAIN_BPS * 2
        {
            return 0;
        }
        CAMERA_START_DRAIN_BPS
    }

    pub(super) fn reserve_keyframe_before(
        &mut self,
        chunk_bytes: usize,
        rates: PacingRates,
        now: Instant,
        expires: Instant,
        drain_floor_bps: u32,
    ) -> Option<Instant> {
        assert!(chunk_bytes > 0);
        rates.assert_valid();
        let rates = self.scheduled_rates(rates, now);
        let chunk_queued = u64::try_from(chunk_bytes).expect("keyframe chunk length fits u64");
        assert!(chunk_queued <= self.keyframe_queued_bytes);
        let fresh = self
            .recent_drain_bps(rates, now)
            .max(drain_floor_bps.min(rates.pacing_bps));
        let drain_due = self.drain_with_updated_rate(now, fresh);
        let due = now
            .checked_add(Duration::from_nanos(keyframe_due_nanos(
                ahead_nanos(self.due_at(now), now),
                ahead_nanos(self.keyframe_due_at(now), now),
                ahead_nanos(drain_due, now),
                self.keyframe_burst_nanos(rates.keyframe_bps, now),
            )))
            .expect("bounded keyframe pacing due fits Instant");
        let due = match self.burst.as_ref().filter(|burst| burst.active(now)) {
            Some(burst) => due.max(self.drain_with_updated_rate(now, burst.drain_bps)),
            None => due,
        };
        if due > expires {
            return None;
        }
        let drain_bps = self
            .keyframe_queue_drain_bps(rates.pacing_bps, due)
            .max(fresh);
        assert!(drain_bps <= rates.pacing_bps);
        let media_interval =
            paced_interval_nanos(chunk_bytes, PacedFraming::Stream, rates.pacing_bps);
        let drain_interval = paced_interval_nanos(chunk_bytes, PacedFraming::Stream, drain_bps);
        self.next_send_at = Some(
            self.due_at(now)
                .checked_add(Duration::from_nanos(media_interval))
                .expect("bounded egress pacing interval fits Instant"),
        );
        self.charge_keyframe_lane(chunk_bytes, PacedFraming::Stream, rates.keyframe_bps, now);
        self.last_chunk = Some((due, chunk_bytes));
        self.keyframe_drain_next_send_at = Some(
            due.checked_add(Duration::from_nanos(drain_interval))
                .expect("bounded keyframe drain interval fits Instant"),
        );
        self.dequeue_keyframe(chunk_queued);
        Some(due)
    }

    pub(super) fn reserve_before(
        &mut self,
        lane: EgressLane,
        packet_bytes: usize,
        rates: PacingRates,
        now: Instant,
        expires: Instant,
    ) -> Option<Instant> {
        assert!(packet_bytes > 0);
        rates.assert_valid();
        let rates = self.scheduled_rates(rates, now);
        let due = self.due_at(now);
        if due > expires {
            return None;
        }
        let interval = paced_interval_nanos(packet_bytes, PacedFraming::Datagram, rates.pacing_bps);
        self.next_send_at = Some(
            due.checked_add(Duration::from_nanos(interval))
                .expect("bounded egress pacing interval fits Instant"),
        );
        if lane == EgressLane::Media {
            self.first_video_at.get_or_insert(now);
            let rush = self.prioritizing_keyframes(now);
            if let Some(burst) = self
                .burst
                .as_mut()
                .filter(|burst| !burst.video_released && burst.catches_up(now))
            {
                let video_bps = if rush {
                    burst.drain_bps / 30
                } else if now.saturating_duration_since(burst.start) >= KEYFRAME_TARGET {
                    burst.drain_bps.saturating_add(burst.drain_bps / 20)
                } else {
                    burst.drain_bps
                };
                let wait =
                    paced_interval_nanos(packet_bytes, PacedFraming::Datagram, video_bps.max(1));
                burst.video_at =
                    Some(due + Duration::from_nanos(wait).min(super::QUIC_EGRESS_MEDIA_MAX_AGE));
            }
        }
        self.share_keyframe_lane(packet_bytes, rates, now);
        Some(due)
    }

    pub(super) fn charge(&mut self, packet_bytes: usize, rates: PacingRates, now: Instant) {
        assert!(packet_bytes > 0);
        rates.assert_valid();
        let rates = self.scheduled_rates(rates, now);
        let ahead = ahead_nanos(self.due_at(now), now);
        let interval = paced_interval_nanos(packet_bytes, PacedFraming::Datagram, rates.pacing_bps);
        let charged = charged_ahead_nanos(ahead, interval);
        assert!(charged >= ahead);
        self.next_send_at = Some(
            now.checked_add(Duration::from_nanos(charged))
                .expect("bounded egress pacing debt fits Instant"),
        );
        self.audio_at = Some(now);
        self.share_keyframe_lane(packet_bytes, rates, now);
    }
}

fn ahead_nanos(at: Instant, now: Instant) -> u64 {
    u64::try_from(at.duration_since(now).as_nanos())
        .expect("bounded egress pacing lead fits u64 nanoseconds")
}

fn paced_interval_nanos(packet_bytes: usize, framing: PacedFraming, pacing_bps: u32) -> u64 {
    let packet_overhead = match framing {
        PacedFraming::Datagram => DOWNLINK_DATAGRAM_OVERHEAD_BYTES - MEDIA_DATAGRAM_KIND_LEN,
        PacedFraming::Stream => DOWNLINK_STREAM_PACKET_OVERHEAD_BYTES,
    };
    let wire_bytes = paced_wire_bytes(
        u64::try_from(packet_bytes).expect("packet byte count fits u64"),
        u64::try_from(MEDIA_DATAGRAM_LEN_MAX).expect("datagram length fits u64"),
        u64::try_from(packet_overhead).expect("packet overhead fits u64"),
    );
    pacing_interval_nanos(wire_bytes, pacing_bps)
}

pub(super) async fn wait_for_media_due(due: Option<Instant>) {
    let due = due.expect("media due branch is enabled only with a deadline");
    tokio::time::sleep_until(due.into()).await;
}
