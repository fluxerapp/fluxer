// SPDX-License-Identifier: AGPL-3.0-or-later

#[derive(Debug, Default)]
pub struct ExternalMetrics {
    pub fetch_failures: Counter,
    pub negative_cache_hits: Counter,
    pub blocked_url_attempts: Counter,
    pub rejected_url_attempts: Counter,
    pub external_buffer_rejected: Counter,
    pub external_stream_overruns: Counter,
    pub external_fetches: OutboundResults,
}

impl ExternalMetrics {}

use super::Counter;
use fluxer_common::metrics::OutboundResults;
