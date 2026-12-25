// SPDX-License-Identifier: AGPL-3.0-or-later

pub const JOIN_QUIET_MS: u64 = 250;
pub const JOIN_GATHER_MAX_MS: u64 = 2_000;
pub const JOIN_BATCH_MAX: usize = 64;

pub fn wave_settles(since_first_ms: u64, since_last_ms: u64, keyed: bool, pending: usize) -> bool {
    pending >= JOIN_BATCH_MAX
        || since_first_ms >= JOIN_GATHER_MAX_MS
        || (since_last_ms >= JOIN_QUIET_MS && keyed)
}

pub fn wave_quiet_first(since_first_ms: u64, since_last_ms: u64) -> bool {
    since_last_ms < JOIN_QUIET_MS
        && JOIN_QUIET_MS - since_last_ms < JOIN_GATHER_MAX_MS.saturating_sub(since_first_ms)
}
