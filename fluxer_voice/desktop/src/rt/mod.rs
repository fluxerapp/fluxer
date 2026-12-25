// SPDX-License-Identifier: AGPL-3.0-or-later

#![deny(clippy::too_many_lines)]

#[cfg(target_os = "linux")]
mod broker;
#[cfg(target_os = "windows")]
mod power_throttling;
pub mod priority;
pub mod tick;
pub mod worker_quarantine;

#[cfg(target_os = "windows")]
pub use power_throttling::PowerThrottlingGuard;
pub use priority::{
    AudioCallbackPriorityRequest, AudioCallbackPriorityStream, LazyRealtimePriorityGuard,
    PriorityAcquireOutcome, PriorityOutcomeProbe, PriorityPath, PriorityProfile,
    RealtimePriorityGuard, RtError, prepare_realtime_scheduling,
};
pub use tick::{MonotonicClock, mul_div_u64};
pub use worker_quarantine::QuarantinedWorkers;

pub const NS_PER_MS: u64 = 1_000_000;
pub const NS_PER_SEC: u64 = 1_000_000_000;
