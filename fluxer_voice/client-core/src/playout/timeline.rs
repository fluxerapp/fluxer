// SPDX-License-Identifier: AGPL-3.0-or-later

pub(crate) const RESTART_HORIZON_TICKS: u32 = 240_000;

pub(crate) const RESTART_HORIZON_US: u64 = 5_000_000;

const TICKS_PER_MS: u64 = 48;

const ELAPSED_TICKS_MAX: u64 = 1 << 30;

const _: () = assert!(ELAPSED_TICKS_MAX < 1 << 31);

#[derive(Clone, Copy)]
struct Segment {
    newest: u32,
    samples: u32,
    offset: u32,
    arrival_us: u64,
}

#[derive(Clone, Copy)]
struct Candidate {
    timestamp: u32,
    arrival_us: u64,
}

#[derive(Clone, Copy)]
struct Retired {
    newest: u32,
    offset: u32,
    until_us: u64,
}

pub(crate) struct Timeline {
    current: Option<Segment>,
    candidate: Option<Candidate>,
    retired: Option<Retired>,
}

fn distance(timestamp: u32, reference: u32) -> i64 {
    i64::from(timestamp.wrapping_sub(reference).cast_signed())
}

fn near(timestamp: u32, reference: u32) -> bool {
    distance(timestamp, reference).unsigned_abs() <= u64::from(RESTART_HORIZON_TICKS)
}

fn elapsed_ticks(from_us: u64, to_us: u64) -> u32 {
    let ticks = (to_us.saturating_sub(from_us) / 1_000 * TICKS_PER_MS).min(ELAPSED_TICKS_MAX);
    u32::try_from(ticks).expect("elapsed ticks are capped below u32")
}

fn confirms(candidate: Candidate, timestamp: u32, arrival_us: u64) -> bool {
    let step = distance(timestamp, candidate.timestamp);
    arrival_us <= candidate.arrival_us.saturating_add(RESTART_HORIZON_US)
        && step > 0
        && step <= i64::from(RESTART_HORIZON_TICKS)
}

fn restarted_offset(old: Segment, candidate: Candidate) -> u32 {
    let step = elapsed_ticks(old.arrival_us, candidate.arrival_us).max(old.samples);
    old.newest
        .wrapping_add(old.offset)
        .wrapping_add(step)
        .wrapping_sub(candidate.timestamp)
}

impl Timeline {
    pub(crate) const fn new() -> Self {
        Self {
            current: None,
            candidate: None,
            retired: None,
        }
    }

    pub(crate) fn map(&mut self, timestamp: u32, samples: u32, arrival_us: u64) -> Option<u32> {
        assert!(samples > 0);
        let Some(current) = self.current else {
            self.current = Some(Segment {
                newest: timestamp,
                samples,
                offset: 0,
                arrival_us,
            });
            return Some(timestamp);
        };
        if near(timestamp, current.newest) {
            return Some(self.on_current(current, timestamp, samples, arrival_us));
        }
        if let Some(retired) = self.retired {
            if arrival_us > retired.until_us {
                self.retired = None;
            } else if near(timestamp, retired.newest) {
                return Some(timestamp.wrapping_add(retired.offset));
            }
        }
        if distance(timestamp, current.newest) > 0 {
            return Some(self.on_current(current, timestamp, samples, arrival_us));
        }
        match self.candidate {
            Some(candidate) if confirms(candidate, timestamp, arrival_us) => {
                let offset = restarted_offset(current, candidate);
                self.current = Some(Segment {
                    newest: timestamp,
                    samples,
                    offset,
                    arrival_us,
                });
                self.candidate = None;
                self.retired = Some(Retired {
                    newest: current.newest,
                    offset: current.offset,
                    until_us: arrival_us.saturating_add(RESTART_HORIZON_US),
                });
                Some(timestamp.wrapping_add(offset))
            }
            _ => {
                self.candidate = Some(Candidate {
                    timestamp,
                    arrival_us,
                });
                None
            }
        }
    }

    fn on_current(
        &mut self,
        current: Segment,
        timestamp: u32,
        samples: u32,
        arrival_us: u64,
    ) -> u32 {
        if distance(timestamp, current.newest) > 0 {
            self.current = Some(Segment {
                newest: timestamp,
                samples,
                offset: current.offset,
                arrival_us,
            });
        }
        timestamp.wrapping_add(current.offset)
    }
}
