// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{Counter, duration_millis};
use fluxer_common::metrics::Histogram;
use std::time::Instant;

pub struct RelayMetrics {
    pub relay_upstream_success: Counter,
    pub relay_upstream_retries: Counter,
    pub relay_upstream_failures_retryable: Counter,
    pub relay_upstream_failures_hard: Counter,
    pub(super) relay_body_receive: Histogram,
    pub(super) relay_upstream_put_ok: Histogram,
    pub(super) relay_upstream_put_error: Histogram,
}

impl Default for RelayMetrics {
    fn default() -> Self {
        Self {
            relay_upstream_success: Counter::default(),
            relay_upstream_retries: Counter::default(),
            relay_upstream_failures_retryable: Counter::default(),
            relay_upstream_failures_hard: Counter::default(),
            relay_body_receive: Histogram::new(),
            relay_upstream_put_ok: Histogram::new(),
            relay_upstream_put_error: Histogram::new(),
        }
    }
}

impl RelayMetrics {
    pub fn observe_body_received(&self, started_at: Instant) {
        self.relay_body_receive
            .observe(duration_millis(started_at.elapsed()));
    }

    pub fn observe_upstream_put(&self, started_at: Instant, ok: bool) {
        let histogram = if ok {
            &self.relay_upstream_put_ok
        } else {
            &self.relay_upstream_put_error
        };
        histogram.observe(duration_millis(started_at.elapsed()));
    }
}
