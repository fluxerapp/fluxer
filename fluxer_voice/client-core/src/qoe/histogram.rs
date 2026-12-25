// SPDX-License-Identifier: AGPL-3.0-or-later

const LOG_BUCKETS: usize = 192;
const LOG_BASE_MICROS: f64 = 10.0;
const LOG_STEPS_PER_OCTAVE: f64 = 8.0;

const SIGNED_STEP_MS: i32 = 5;
const SIGNED_RANGE_MS: i32 = 500;
const SIGNED_BUCKETS: usize = (2 * SIGNED_RANGE_MS / SIGNED_STEP_MS + 1) as usize;

#[derive(Debug, Clone)]
pub struct LogHistogram {
    counts: [u64; LOG_BUCKETS],
    sums: [u64; LOG_BUCKETS],
    total: u64,
}

impl Default for LogHistogram {
    fn default() -> Self {
        Self::new()
    }
}

impl LogHistogram {
    #[must_use]
    pub fn new() -> Self {
        Self {
            counts: [0; LOG_BUCKETS],
            sums: [0; LOG_BUCKETS],
            total: 0,
        }
    }

    #[must_use]
    pub fn count(&self) -> u64 {
        self.total
    }

    pub fn record(&mut self, micros: u64) {
        let bucket = Self::bucket(micros);
        self.counts[bucket] += 1;
        self.sums[bucket] = self.sums[bucket].saturating_add(micros);
        self.total += 1;
    }

    #[must_use]
    pub fn quantile(&self, q: f64) -> Option<u64> {
        if self.total == 0 {
            return None;
        }
        let rank = ((q.clamp(0.0, 1.0) * self.total as f64).ceil() as u64).max(1);
        let mut seen = 0;
        for (bucket, &count) in self.counts.iter().enumerate() {
            seen += count;
            if seen >= rank {
                return Some(self.sums[bucket].saturating_add(count / 2) / count);
            }
        }
        unreachable!("the buckets cover every recorded sample")
    }

    fn bucket(micros: u64) -> usize {
        if (micros as f64) <= LOG_BASE_MICROS {
            return 0;
        }
        let steps = ((micros as f64 / LOG_BASE_MICROS).log2() * LOG_STEPS_PER_OCTAVE).ceil();
        (steps as usize).min(LOG_BUCKETS - 1)
    }
}

#[derive(Debug, Clone)]
pub struct SignedHistogram {
    counts: [u64; SIGNED_BUCKETS],
    total: u64,
}

impl Default for SignedHistogram {
    fn default() -> Self {
        Self::new()
    }
}

impl SignedHistogram {
    #[must_use]
    pub fn new() -> Self {
        Self {
            counts: [0; SIGNED_BUCKETS],
            total: 0,
        }
    }

    #[must_use]
    pub fn count(&self) -> u64 {
        self.total
    }

    pub fn record(&mut self, ms: i32) {
        let clamped = ms.clamp(-SIGNED_RANGE_MS, SIGNED_RANGE_MS);
        let index = (clamped + SIGNED_RANGE_MS + SIGNED_STEP_MS / 2) / SIGNED_STEP_MS;
        self.counts[usize::try_from(index).expect("a clamped offset has a bucket")] += 1;
        self.total += 1;
    }

    #[must_use]
    pub fn quantile(&self, q: f64) -> Option<i32> {
        if self.total == 0 {
            return None;
        }
        let rank = ((q.clamp(0.0, 1.0) * self.total as f64).ceil() as u64).max(1);
        let mut seen = 0;
        for (bucket, count) in self.counts.iter().enumerate() {
            seen += count;
            if seen >= rank {
                return Some(Self::centre(bucket));
            }
        }
        Some(SIGNED_RANGE_MS)
    }

    fn centre(bucket: usize) -> i32 {
        i32::try_from(bucket).expect("a bucket index fits i32") * SIGNED_STEP_MS - SIGNED_RANGE_MS
    }
}
