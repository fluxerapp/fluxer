// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Duration;

pub const EXPIRY_READINESS_MARGIN: Duration = Duration::from_secs(24 * 60 * 60);
pub const SELF_SIGNED_EXPIRY_READINESS_MARGIN: Duration = Duration::from_secs(23 * 60 * 60);

#[derive(Clone, Debug)]
pub struct TlsReadiness {
    self_signed: bool,
    not_after: Arc<AtomicU64>,
    rotation_failures: Arc<AtomicU64>,
}

impl TlsReadiness {
    pub(crate) fn new(
        self_signed: bool,
        not_after: Arc<AtomicU64>,
        rotation_failures: Arc<AtomicU64>,
    ) -> Self {
        Self {
            self_signed,
            not_after,
            rotation_failures,
        }
    }

    pub fn rotation_failures(&self) -> u64 {
        self.rotation_failures.load(Ordering::Relaxed)
    }

    pub fn not_after_unix_seconds(&self) -> u64 {
        self.not_after.load(Ordering::Acquire)
    }

    pub fn expiry_seconds(&self, now_unix_seconds: u64) -> u64 {
        self.not_after_unix_seconds()
            .saturating_sub(now_unix_seconds)
    }

    pub fn margin(&self) -> Duration {
        if self.self_signed {
            SELF_SIGNED_EXPIRY_READINESS_MARGIN
        } else {
            EXPIRY_READINESS_MARGIN
        }
    }

    pub fn ready(&self, now_unix_seconds: u64) -> bool {
        self.expiry_seconds(now_unix_seconds) > self.margin().as_secs()
    }
}
