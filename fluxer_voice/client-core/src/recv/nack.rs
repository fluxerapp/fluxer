// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::time::Duration;

use fluxer_voice_protocol::media_contract::RTCP_NACK_SEQUENCES_MAX;
use fluxer_voice_protocol::rtp::retransmit_history;

use crate::clock::{Micros, deadline_after};

pub const NACK_TRACKERS_MAX: usize = 4_096;

pub const NACK_PENDING_MAX: usize = 8_192;

pub const NACK_GAP_MAX: u16 = 32;

pub const NACK_DEFERRED_GAP_MAX: u16 = 1_000;

pub const NACK_GAP_SPAN: Duration = Duration::from_millis(100);

pub const NACK_ROUND_TRIP_TIME: Duration = Duration::from_millis(100);

pub const NACK_RESEND_DELAY_MIN: Duration = Duration::from_millis(5);

pub const NACK_REORDER_SAMPLES: usize = 128;

pub const NACK_REORDER_PERCENTILE: f64 = 0.95;

const REORDER_BUCKETS: usize = 256;
const REORDER_BUCKET_US: u64 = 1_000;
const RATE_WINDOW_US: u64 = 500_000;
const RATE_FIRST_WINDOW_US: u64 = 100_000;
const SEQUENCE_HALF_RANGE: u16 = 0x8000;
const NACK_OLDEST_SPAN: u16 = SEQUENCE_HALF_RANGE / 2;
const TIMESTAMP_HALF_RANGE: u32 = 0x8000_0000;

fn timestamp_after(value: u32, reference: u32) -> bool {
    let forward = value.wrapping_sub(reference);
    forward != 0 && forward < TIMESTAMP_HALF_RANGE
}

pub const NACK_RETRIES_MAX: u8 = 10;

pub const NACK_REPAIR_WINDOW_MIN: Duration = Duration::from_millis(200);

#[must_use]
pub fn repair_window(rtt: Option<Duration>) -> Duration {
    let rtt = rtt.unwrap_or(NACK_ROUND_TRIP_TIME);
    let retries = (rtt / 2).saturating_add(
        rtt.max(NACK_RESEND_DELAY_MIN)
            .saturating_mul(u32::from(NACK_RETRIES_MAX)),
    );
    retries
        .max(NACK_REPAIR_WINDOW_MIN)
        .min(retransmit_history(Some(rtt)))
}

fn furthest_through(through: u16, sequence: u16) -> u16 {
    if ahead_or_at(sequence, through) {
        sequence
    } else {
        through
    }
}

fn give_up(given_up: &mut BTreeMap<u32, u16>, media_ssrc: u32, sequence: u16) {
    let through = given_up.entry(media_ssrc).or_insert(sequence);
    *through = furthest_through(*through, sequence);
}

#[derive(Clone)]
struct ReorderHistogram {
    samples: [u8; NACK_REORDER_SAMPLES],
    buckets: [u16; REORDER_BUCKETS],
    next: usize,
    len: usize,
}

impl Default for ReorderHistogram {
    fn default() -> Self {
        Self {
            samples: [0; NACK_REORDER_SAMPLES],
            buckets: [0; REORDER_BUCKETS],
            next: 0,
            len: 0,
        }
    }
}

impl ReorderHistogram {
    fn add(&mut self, lateness: Duration) {
        let bucket = usize::try_from(lateness.as_micros() as u64 / REORDER_BUCKET_US)
            .unwrap_or(REORDER_BUCKETS - 1)
            .min(REORDER_BUCKETS - 1);
        if self.len == NACK_REORDER_SAMPLES {
            let evicted = usize::from(self.samples[self.next]);
            self.buckets[evicted] -= 1;
        } else {
            self.len += 1;
        }
        self.samples[self.next] = bucket as u8;
        self.buckets[bucket] += 1;
        self.next = (self.next + 1) % NACK_REORDER_SAMPLES;
    }

    fn wait(&self) -> Duration {
        if self.len == 0 {
            return Duration::ZERO;
        }
        let wanted = ((self.len as f64) * NACK_REORDER_PERCENTILE).ceil() as usize;
        let mut seen = 0usize;
        for (bucket, count) in self.buckets.iter().enumerate() {
            seen += usize::from(*count);
            if seen >= wanted {
                return Duration::from_micros((bucket as u64 + 1) * REORDER_BUCKET_US);
            }
        }
        unreachable!("the buckets cover every sample")
    }
}

#[derive(Clone, Default)]
struct PacketRate {
    window_start: Option<Micros>,
    count: u32,
    per_second: u32,
}

impl PacketRate {
    fn observe(&mut self, now: Micros) {
        let Some(start) = self.window_start else {
            self.window_start = Some(now);
            self.count = 1;
            return;
        };
        self.count += 1;
        let elapsed = now.0.saturating_sub(start.0);
        let window = if self.per_second == 0 {
            RATE_FIRST_WINDOW_US
        } else {
            RATE_WINDOW_US
        };
        if elapsed < window {
            return;
        }
        let measured =
            u32::try_from(u64::from(self.count) * 1_000_000 / elapsed).unwrap_or(u32::MAX);
        self.per_second = if self.per_second == 0 {
            measured
        } else {
            (self.per_second / 2).saturating_add(measured / 2)
        };
        self.window_start = Some(now);
        self.count = 0;
    }

    fn gap_limit(&self, reorder_wait: Duration) -> u16 {
        let span_us = NACK_GAP_SPAN.saturating_add(reorder_wait).as_micros() as u64;
        let span = u64::from(self.per_second) * span_us / 1_000_000;
        u16::try_from(span)
            .unwrap_or(SEQUENCE_HALF_RANGE)
            .clamp(NACK_GAP_MAX, SEQUENCE_HALF_RANGE / 2)
    }
}

#[derive(Clone, Default)]
struct Tracker {
    newest: Option<u16>,
    newest_timestamp: u32,
    oldest: Option<u16>,
    reorder: ReorderHistogram,
    rate: PacketRate,
    unrepaired: Option<(u16, u16)>,
}

struct Pending {
    detected: Micros,
    gap_start_timestamp: u32,
    first_send_at: Micros,
    sent_at: Option<Micros>,
    sends: u8,
    held: bool,
    deferred: bool,
    deadline: Micros,
}

pub(crate) struct NackBatch {
    pub(crate) media_ssrc: u32,
    pub(crate) sequences: Vec<u16>,
}

#[derive(Default)]
pub(crate) struct NackScheduler {
    trackers: BTreeMap<u32, Tracker>,
    pending: BTreeMap<(u32, u16), Pending>,
    keyframe_needed: BTreeSet<u32>,
    held: BTreeMap<u32, u32>,
    abandoned: BTreeMap<u32, (Micros, u16)>,
    given_up: BTreeMap<u32, u16>,
    rtt: Option<Duration>,
    expired: u64,
}

fn ahead_or_at(sequence: u16, other: u16) -> bool {
    sequence.wrapping_sub(other) < SEQUENCE_HALF_RANGE
}

impl NackScheduler {
    pub(crate) fn set_round_trip_time(&mut self, rtt: Option<Duration>) {
        self.rtt = rtt;
    }

    fn round_trip_time(&self) -> Duration {
        self.rtt.unwrap_or(NACK_ROUND_TRIP_TIME)
    }

    fn resend_delay(&self) -> Duration {
        self.round_trip_time().max(NACK_RESEND_DELAY_MIN)
    }

    pub(crate) fn register(&mut self, media_ssrc: u32) {
        assert!(media_ssrc != 0);
        if self.trackers.len() >= NACK_TRACKERS_MAX {
            return;
        }
        self.trackers.entry(media_ssrc).or_default();
    }

    pub(crate) fn hold(&mut self, media_ssrc: u32, keyframe_timestamp: Option<u32>) {
        if let Some(timestamp) = keyframe_timestamp
            && self.trackers.contains_key(&media_ssrc)
        {
            if self.held.insert(media_ssrc, timestamp) != Some(timestamp) {
                for (_, entry) in self
                    .pending
                    .range_mut((media_ssrc, 0)..=(media_ssrc, u16::MAX))
                {
                    if entry.deferred && !timestamp_after(entry.gap_start_timestamp, timestamp) {
                        entry.held = true;
                    }
                }
            }
        } else {
            self.held.remove(&media_ssrc);
        }
    }

    pub(crate) fn forget(&mut self, media_ssrc: u32) {
        self.held.remove(&media_ssrc);
        self.abandoned.remove(&media_ssrc);
        self.given_up.remove(&media_ssrc);
        self.trackers.remove(&media_ssrc);
        self.keyframe_needed.remove(&media_ssrc);
        self.pending.retain(|(ssrc, _), _| *ssrc != media_ssrc);
    }

    pub(crate) fn clear(&mut self) {
        self.trackers.clear();
        self.held.clear();
        self.abandoned.clear();
        self.given_up.clear();
        self.pending.clear();
        self.keyframe_needed.clear();
    }

    pub(crate) fn observe(
        &mut self,
        media_ssrc: u32,
        sequence: u16,
        timestamp: u32,
        retransmitted: bool,
        now: Micros,
    ) {
        let rtt = self.rtt;
        let reorder_wait_max = self.round_trip_time() / 2;
        let Some(tracker) = self.trackers.get_mut(&media_ssrc) else {
            return;
        };
        let pending = self.pending.remove(&(media_ssrc, sequence));
        if !retransmitted {
            tracker.rate.observe(now);
        }
        let Some(newest) = tracker.newest else {
            tracker.newest = Some(sequence);
            tracker.newest_timestamp = timestamp;
            tracker.oldest = Some(sequence);
            return;
        };
        let wait = tracker.reorder.wait().min(reorder_wait_max);
        let forward = sequence.wrapping_sub(newest);
        let mut deferred = false;
        let mut gap_start_timestamp = timestamp;
        let (first, missing, held) = if forward == 0 || forward >= SEQUENCE_HALF_RANGE {
            if !retransmitted && let Some(entry) = pending {
                let lateness = now.0.saturating_sub(entry.detected.0);
                tracker.reorder.add(Duration::from_micros(lateness));
            }
            let Some(oldest) = tracker.oldest else {
                return;
            };
            let behind = oldest.wrapping_sub(sequence);
            if behind == 0 || behind >= SEQUENCE_HALF_RANGE {
                return;
            }
            tracker.oldest = Some(sequence);
            let held = self
                .held
                .get(&media_ssrc)
                .is_some_and(|&keyframe| !timestamp_after(timestamp, keyframe));
            if behind == 1 || behind - 1 > tracker.rate.gap_limit(wait) {
                return;
            }
            (sequence.wrapping_add(1), behind - 1, held)
        } else {
            let before = tracker.newest_timestamp;
            gap_start_timestamp = before;
            tracker.newest = Some(sequence);
            tracker.newest_timestamp = timestamp;
            if tracker
                .oldest
                .is_some_and(|oldest| sequence.wrapping_sub(oldest) >= NACK_OLDEST_SPAN)
            {
                tracker.oldest = None;
            }
            if forward == 1 {
                return;
            }
            let missing = forward - 1;
            let held = self
                .held
                .get(&media_ssrc)
                .is_some_and(|&keyframe| !timestamp_after(before, keyframe));
            if missing > tracker.rate.gap_limit(wait) && !held {
                tracker.unrepaired = Some((newest.wrapping_add(1), sequence.wrapping_sub(1)));
                if missing > NACK_DEFERRED_GAP_MAX {
                    self.abandoned.insert(
                        media_ssrc,
                        (
                            deadline_after(now, repair_window(rtt)),
                            sequence.wrapping_sub(1),
                        ),
                    );
                    return;
                }
                deferred = true;
            }
            (newest.wrapping_add(1), missing, held)
        };
        let first_send_at = if deferred {
            deadline_after(
                now,
                wait.saturating_add(rtt.unwrap_or(NACK_ROUND_TRIP_TIME)),
            )
        } else {
            deadline_after(now, wait)
        };
        let deadline = deadline_after(now, repair_window(rtt));
        let mut lost = first;
        for _ in 0..missing {
            if self.pending.len() >= NACK_PENDING_MAX {
                self.pending.retain(|(ssrc, _), _| *ssrc != media_ssrc);
                self.request_keyframe(media_ssrc);
                return;
            }
            self.pending.entry((media_ssrc, lost)).or_insert(Pending {
                detected: now,
                gap_start_timestamp,
                first_send_at,
                sent_at: None,
                sends: 0,
                held,
                deferred,
                deadline,
            });
            lost = lost.wrapping_add(1);
        }
        assert!(self.pending.len() <= NACK_PENDING_MAX);
    }

    pub(crate) fn released_through(&mut self, media_ssrc: u32, last_sequence: u16) {
        self.pending.retain(|&(ssrc, sequence), _| {
            ssrc != media_ssrc || !ahead_or_at(last_sequence, sequence)
        });
    }

    pub(crate) fn keyframe_landed(&mut self, media_ssrc: u32, last_sequence: u16) {
        self.keyframe_needed.remove(&media_ssrc);
        self.released_through(media_ssrc, last_sequence);
    }

    fn due_at(&self, ssrc: u32, entry: &Pending) -> Micros {
        if (entry.held && self.held.contains_key(&ssrc)) || entry.sends >= NACK_RETRIES_MAX {
            return entry.deadline;
        }
        let due = match entry.sent_at {
            Some(sent_at) => deadline_after(sent_at, self.resend_delay()),
            None => entry.first_send_at,
        };
        if entry.sent_at.is_some() && due >= entry.deadline {
            return entry.deadline;
        }
        due
    }

    fn sendable(&self, ssrc: u32, entry: &Pending, now: Micros) -> bool {
        let due = self.due_at(ssrc, entry);
        due < entry.deadline && due <= now
    }

    pub(crate) fn take_due(&mut self, now: Micros) -> Option<NackBatch> {
        self.expire(now);
        let mut batch: Option<NackBatch> = None;
        let mut chosen = Vec::new();
        for (&(ssrc, sequence), entry) in &self.pending {
            if !self.sendable(ssrc, entry, now) {
                continue;
            }
            if batch.as_ref().is_some_and(|batch| batch.media_ssrc != ssrc) {
                continue;
            }
            let batch = batch.get_or_insert_with(|| NackBatch {
                media_ssrc: ssrc,
                sequences: Vec::with_capacity(RTCP_NACK_SEQUENCES_MAX),
            });
            batch.sequences.push(sequence);
            chosen.push((ssrc, sequence));
            if batch.sequences.len() >= RTCP_NACK_SEQUENCES_MAX {
                break;
            }
        }
        for key in chosen {
            let entry = self
                .pending
                .get_mut(&key)
                .expect("a chosen NACK is pending");
            entry.sent_at = Some(now);
            entry.sends += 1;
        }
        batch
    }

    fn expire(&mut self, now: Micros) {
        let before = self.pending.len();
        let given_up = &mut self.given_up;
        self.pending.retain(|&(ssrc, sequence), entry| {
            if now < entry.deadline {
                return true;
            }
            give_up(given_up, ssrc, sequence);
            false
        });
        self.expired += (before - self.pending.len()) as u64;
        self.abandoned.retain(|&ssrc, &mut (deadline, through)| {
            if now < deadline {
                return true;
            }
            give_up(given_up, ssrc, through);
            false
        });
    }

    pub(crate) fn take_given_up(&mut self) -> Option<(u32, u16)> {
        self.given_up.pop_first()
    }

    pub(crate) fn unrepaired(&self, media_ssrc: u32) -> Option<(u16, u16)> {
        self.trackers.get(&media_ssrc)?.unrepaired
    }

    pub(crate) fn next_due(&self) -> Option<Micros> {
        let pending = self
            .pending
            .iter()
            .map(|(&(ssrc, _), entry)| self.due_at(ssrc, entry).min(entry.deadline));
        let abandoned = self.abandoned.values().map(|&(deadline, _)| deadline);
        pending.chain(abandoned).min()
    }

    pub(crate) fn take_keyframe_request(&mut self) -> Option<u32> {
        self.keyframe_needed.pop_first()
    }

    pub(crate) fn has_keyframe_requests(&self) -> bool {
        !self.keyframe_needed.is_empty()
    }

    fn request_keyframe(&mut self, media_ssrc: u32) {
        if !self.trackers.contains_key(&media_ssrc) {
            return;
        }
        if self.keyframe_needed.len() >= NACK_TRACKERS_MAX {
            return;
        }
        self.keyframe_needed.insert(media_ssrc);
    }
}
