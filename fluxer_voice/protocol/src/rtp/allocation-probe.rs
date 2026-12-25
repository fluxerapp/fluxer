// SPDX-License-Identifier: AGPL-3.0-or-later

pub const ALLOCATION_PROBE_ESTIMATE_SCALE: u32 = 2;
pub const ALLOCATION_PROBE_FURTHER_PERMILLE: u64 = 700;
pub const ALLOCATION_PROBE_SPACING_US: u64 = 1_000_000;
pub const ALLOCATION_PROBE_INTERVAL_US: u64 = 5_000_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProbeOutcome {
    Further,
    Succeeded,
    Failed,
}

pub fn allocation_probe_rate_bps(
    demand_bps: u32,
    upper_bps: u32,
    estimate_bps: u32,
    limited: bool,
) -> u32 {
    let rate_bps = if demand_bps < upper_bps {
        demand_bps
    } else {
        upper_bps
    };
    if !limited {
        return rate_bps;
    }
    let limit_bps = if estimate_bps > u32::MAX / ALLOCATION_PROBE_ESTIMATE_SCALE {
        u32::MAX
    } else {
        estimate_bps * ALLOCATION_PROBE_ESTIMATE_SCALE
    };
    if rate_bps < limit_bps {
        rate_bps
    } else {
        limit_bps
    }
}

pub fn allocation_probe_outcome(
    congested: bool,
    measured: bool,
    probe_bps: u32,
    target_bps: u32,
) -> ProbeOutcome {
    if congested || !measured {
        return ProbeOutcome::Failed;
    }
    if (target_bps as u64) * 1_000 >= (probe_bps as u64) * ALLOCATION_PROBE_FURTHER_PERMILLE {
        return ProbeOutcome::Further;
    }
    ProbeOutcome::Succeeded
}

pub fn next_allocation_probe_at_us(
    started_us: u64,
    finished_us: u64,
    outcome: ProbeOutcome,
) -> u64 {
    assert!(finished_us >= started_us);
    match outcome {
        ProbeOutcome::Further => finished_us,
        ProbeOutcome::Succeeded => finished_us + ALLOCATION_PROBE_SPACING_US,
        ProbeOutcome::Failed => {
            let periodic_us = started_us + ALLOCATION_PROBE_INTERVAL_US;
            let spaced_us = finished_us + ALLOCATION_PROBE_SPACING_US;
            if periodic_us < spaced_us {
                spaced_us
            } else {
                periodic_us
            }
        }
    }
}
