// SPDX-License-Identifier: AGPL-3.0-or-later

pub(crate) const MERGE_CONTINUATION_SAMPLES: usize = 1_200;
pub(crate) const MERGE_LAG_MAX: usize = 720;
pub(crate) const MERGE_OVERLAP_MAX: usize = 360;
pub(crate) const MERGE_CORRELATION_SAMPLES: usize = 480;
pub(crate) const MERGE_HISTORY_SAMPLES: usize = 12_000;
pub(crate) const MERGE_PERIOD_MIN: usize = 120;

const _: () = assert!(MERGE_LAG_MAX + MERGE_CORRELATION_SAMPLES <= MERGE_CONTINUATION_SAMPLES);
const _: () = assert!(MERGE_CONTINUATION_SAMPLES.is_multiple_of(120));

pub(crate) struct MergeHistory {
    samples: Vec<f32>,
    head: usize,
    len: usize,
}

impl MergeHistory {
    pub(crate) fn new() -> Self {
        Self {
            samples: vec![0.0; MERGE_HISTORY_SAMPLES * 2],
            head: 0,
            len: 0,
        }
    }

    pub(crate) fn extend(&mut self, from: &[f32]) {
        let kept = &from[from.len().saturating_sub(MERGE_HISTORY_SAMPLES)..];
        for sample in kept {
            self.samples[self.head] = *sample;
            self.samples[self.head + MERGE_HISTORY_SAMPLES] = *sample;
            self.head += 1;
            if self.head == MERGE_HISTORY_SAMPLES {
                self.head = 0;
            }
        }
        self.len = (self.len + kept.len()).min(MERGE_HISTORY_SAMPLES);
    }

    pub(crate) fn samples(&self) -> &[f32] {
        let end = self.head + MERGE_HISTORY_SAMPLES;
        &self.samples[end - self.len..end]
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct MergePlan {
    pub(crate) lag: usize,
    pub(crate) overlap: usize,
    pub(crate) len: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum MergeSource {
    Continuation(usize),
    Blend { continuation: usize, decoded: usize },
    Decoded(usize),
}

pub(crate) fn merge_plan(lag: usize, continuation: usize, decoded: usize) -> MergePlan {
    let lag = lag.min(MERGE_LAG_MAX).min(continuation);
    let overlap = MERGE_OVERLAP_MAX.min(continuation - lag).min(decoded);
    MergePlan {
        lag,
        overlap,
        len: lag + decoded,
    }
}

pub(crate) fn merge_source(plan: MergePlan, index: usize) -> MergeSource {
    if index < plan.lag {
        return MergeSource::Continuation(index);
    }
    let decoded = index - plan.lag;
    if decoded < plan.overlap {
        MergeSource::Blend {
            continuation: index,
            decoded,
        }
    } else {
        MergeSource::Decoded(decoded)
    }
}
