// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};

use serde::Serialize;

pub const ATTESTERS_MAX: usize = 3;
pub const ATTESTATION_STREAMS_MAX: usize = 64;
pub const ATTEST_ROUND_MS: u64 = 5_000;
pub const AGREEING_ROUNDS: u32 = 3;
pub const DISTINCT_USERS_MIN: usize = 2;
pub const OVER_PERMILLE: u64 = 1_050;
pub const CONTRADICTIONS_FOR_STRIKE: u32 = 2;
pub const AGE_BANDS: u8 = 5;
pub const FLUXER_EPOCH_MS: u64 = 1_420_070_400_000;
pub const SNOWFLAKE_TIMESTAMP_SHIFT: u32 = 22;
pub const AGE_BAND_FLOORS_MS: [u64; 4] = [
    86_400_000,
    30 * 86_400_000,
    90 * 86_400_000,
    365 * 86_400_000,
];

pub fn account_age_band(user_id: u64, now_ms: u64) -> u8 {
    let created_ms = (user_id >> SNOWFLAKE_TIMESTAMP_SHIFT).saturating_add(FLUXER_EPOCH_MS);
    let age_ms = now_ms.saturating_sub(created_ms);
    let band = AGE_BAND_FLOORS_MS
        .iter()
        .take_while(|floor| age_ms >= **floor)
        .count();
    u8::try_from(band).unwrap_or(AGE_BANDS - 1)
}
pub const BITS_PER_PIXEL_FRAME_MIN_MILLI: u64 = 2;
pub const BITS_PER_PIXEL_FRAME_MAX_MILLI: u64 = 2_000;

pub trait Draw {
    fn below(&mut self, bound: u64) -> u64;
}

#[derive(Debug, Default)]
pub struct OsDraw;

impl Draw for OsDraw {
    fn below(&mut self, bound: u64) -> u64 {
        if bound <= 1 {
            return 0;
        }
        let mut bytes = [0u8; 8];
        if crate::entropy::fill(&mut bytes).is_err() {
            return 0;
        }
        u64::from_le_bytes(bytes) % bound
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Viewer {
    pub user_id: u64,
    pub connection_id: String,
    pub age_band: u8,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct Report {
    pub decoded_width: u32,
    pub decoded_height: u32,
    pub decoded_fps: u32,
    pub frames_dropped: u32,
}

impl Report {
    pub fn pixels(self) -> u64 {
        u64::from(self.decoded_width) * u64::from(self.decoded_height)
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct Certain {
    pub bitrate_bps: u64,
    pub framerate: u32,
}

impl Certain {
    pub fn plausible(self, report: Report) -> bool {
        let fps = u64::from(report.decoded_fps.max(1).min(self.framerate.max(1)));
        let pixel_frames = report.pixels().saturating_mul(fps);
        if pixel_frames == 0 {
            return false;
        }
        let milli_bits = self.bitrate_bps.saturating_mul(1_000);
        milli_bits >= pixel_frames.saturating_mul(BITS_PER_PIXEL_FRAME_MIN_MILLI)
            && milli_bits <= pixel_frames.saturating_mul(BITS_PER_PIXEL_FRAME_MAX_MILLI)
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RoundOutcome {
    pub attested_over: bool,
    pub contradicting: Vec<u64>,
    pub reports: usize,
}

#[derive(Debug)]
pub struct StreamAttestation {
    publisher_user: u64,
    cap_pixels: u64,
    sampled: Vec<Viewer>,
    reports: BTreeMap<u64, Report>,
    agreeing_rounds: u32,
    agreeing_users: BTreeSet<u64>,
    disagreements: BTreeMap<u64, u32>,
    attested_over: bool,
    _slot: AttestationSlot,
}

impl StreamAttestation {
    pub fn new(publisher_user: u64, cap_pixels: u64, slot: AttestationSlot) -> Self {
        Self {
            publisher_user,
            cap_pixels,
            sampled: Vec::new(),
            reports: BTreeMap::new(),
            agreeing_rounds: 0,
            agreeing_users: BTreeSet::new(),
            disagreements: BTreeMap::new(),
            attested_over: false,
            _slot: slot,
        }
    }

    pub fn attested_over(&self) -> bool {
        self.attested_over
    }

    pub fn sampled(&self) -> &[Viewer] {
        &self.sampled
    }

    pub fn set_cap(&mut self, cap_pixels: u64) {
        if cap_pixels != self.cap_pixels {
            self.cap_pixels = cap_pixels;
            self.agreeing_rounds = 0;
            self.agreeing_users.clear();
            self.attested_over = false;
        }
    }

    pub fn draw(&mut self, viewers: &[Viewer], draw: &mut dyn Draw) -> &[Viewer] {
        let mut by_user: BTreeMap<u64, &Viewer> = BTreeMap::new();
        for viewer in viewers {
            if viewer.user_id != self.publisher_user {
                by_user.entry(viewer.user_id).or_insert(viewer);
            }
        }
        let mut pool: Vec<&Viewer> = by_user.into_values().collect();
        self.sampled.clear();
        self.reports.clear();
        while self.sampled.len() < ATTESTERS_MAX && !pool.is_empty() {
            let weights: Vec<u64> = pool
                .iter()
                .map(|viewer| u64::from(viewer.age_band.min(AGE_BANDS - 1)) + 1)
                .collect();
            let total: u64 = weights.iter().sum();
            let mut pick = draw.below(total);
            let mut index = 0;
            for (position, weight) in weights.iter().enumerate() {
                if pick < *weight {
                    index = position;
                    break;
                }
                pick -= weight;
            }
            self.sampled.push(pool.swap_remove(index).clone());
        }
        &self.sampled
    }

    pub fn report(&mut self, user_id: u64, connection_id: &str, report: Report) -> bool {
        let sampled = self
            .sampled
            .iter()
            .any(|viewer| viewer.user_id == user_id && viewer.connection_id == connection_id);
        if sampled {
            self.reports.insert(user_id, report);
        }
        sampled
    }

    fn over(&self, report: Report, certain: Certain) -> bool {
        report.pixels() * 1_000 > self.cap_pixels.saturating_mul(OVER_PERMILLE)
            && certain.plausible(report)
    }

    pub fn close_round(&mut self, certain: Certain) -> RoundOutcome {
        let verdicts: Vec<(u64, bool)> = self
            .reports
            .iter()
            .map(|(user, report)| (*user, self.over(*report, certain)))
            .collect();
        let complete = !self.sampled.is_empty() && verdicts.len() == self.sampled.len();
        let all_over = complete && verdicts.iter().all(|(_, over)| *over);
        if all_over {
            self.agreeing_rounds += 1;
            self.agreeing_users
                .extend(verdicts.iter().map(|(user, _)| *user));
        } else {
            self.agreeing_rounds = 0;
            self.agreeing_users.clear();
        }
        self.attested_over = self.agreeing_rounds >= AGREEING_ROUNDS
            && self.agreeing_users.len() >= DISTINCT_USERS_MIN;
        let over = verdicts.iter().filter(|(_, over)| *over).count();
        let under = verdicts.len() - over;
        let majority = (over != under).then_some(over > under);
        let mut contradicting = Vec::new();
        for (user, verdict) in &verdicts {
            let disagrees = *verdict && majority == Some(false);
            let count = self.disagreements.entry(*user).or_default();
            *count = if disagrees { *count + 1 } else { 0 };
            if *count >= CONTRADICTIONS_FOR_STRIKE {
                *count = 0;
                contradicting.push(*user);
            }
        }
        self.disagreements
            .retain(|user, _| verdicts.iter().any(|(reporter, _)| reporter == user));
        self.reports.clear();
        RoundOutcome {
            attested_over: self.attested_over,
            contradicting,
            reports: verdicts.len(),
        }
    }
}

#[derive(Debug)]
pub struct AttestationSlots {
    used: AtomicUsize,
    max: AtomicUsize,
}

impl Default for AttestationSlots {
    fn default() -> Self {
        Self::new(ATTESTATION_STREAMS_MAX)
    }
}

impl AttestationSlots {
    pub fn new(max: usize) -> Self {
        Self {
            used: AtomicUsize::new(0),
            max: AtomicUsize::new(max),
        }
    }

    pub fn set_max(&self, max: usize) {
        self.max.store(max, Ordering::Relaxed);
    }

    pub fn max(&self) -> usize {
        self.max.load(Ordering::Relaxed)
    }

    pub fn used(&self) -> usize {
        self.used.load(Ordering::Relaxed)
    }

    pub fn acquire(self: &Arc<Self>) -> Option<AttestationSlot> {
        let max = self.max();
        self.used
            .try_update(Ordering::AcqRel, Ordering::Acquire, |used| {
                (used < max).then_some(used + 1)
            })
            .ok()
            .map(|_| AttestationSlot {
                slots: Arc::clone(self),
            })
    }
}

#[derive(Debug)]
pub struct AttestationSlot {
    slots: Arc<AttestationSlots>,
}

impl Drop for AttestationSlot {
    fn drop(&mut self) {
        self.slots.used.fetch_sub(1, Ordering::AcqRel);
    }
}
