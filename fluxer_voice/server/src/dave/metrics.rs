// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Duration;

use fluxer_voice_dave::server::{EarlyOutcomes, PeerKey, RoundOutcomes};
use tokio::time::Instant;

use crate::metrics::{Exposition, Histogram, slot};

pub const TRANSITIONS_TOTAL: &str = "fluxer_voice_dave_transitions_total";
pub const COMMIT_TIMEOUTS_TOTAL: &str = "fluxer_voice_dave_commit_timeouts_total";
pub const ROUND_MEMBERS: &str = "fluxer_voice_dave_round_members";
pub const JOIN_WAIT_SECONDS: &str = "fluxer_voice_dave_join_wait_seconds";
pub const EARLY_KEY_PACKAGES_TOTAL: &str = "fluxer_voice_dave_early_key_packages_total";

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Summary {
    pub count: u64,
    pub sum: f64,
}

impl Summary {
    fn of(histogram: &Histogram) -> Self {
        Self {
            count: histogram.count(),
            sum: histogram.sum(),
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RoundOutcome {
    Accepted,
    Timeout,
    Invalid,
    Reset,
}

impl RoundOutcome {
    pub const ALL: [Self; 4] = [Self::Accepted, Self::Timeout, Self::Invalid, Self::Reset];

    pub const fn label(self) -> &'static str {
        match self {
            Self::Accepted => "accepted",
            Self::Timeout => "timeout",
            Self::Invalid => "invalid",
            Self::Reset => "reset",
        }
    }

    fn count(self, outcomes: RoundOutcomes) -> u64 {
        match self {
            Self::Accepted => outcomes.accepted,
            Self::Timeout => outcomes.timeouts,
            Self::Invalid => outcomes.invalid,
            Self::Reset => outcomes.resets,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum EarlyOutcome {
    Held,
    Used,
    Expired,
    Refused,
    Mismatched,
}

impl EarlyOutcome {
    pub const ALL: [Self; 5] = [
        Self::Held,
        Self::Used,
        Self::Expired,
        Self::Refused,
        Self::Mismatched,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::Held => "held",
            Self::Used => "used",
            Self::Expired => "expired",
            Self::Refused => "refused",
            Self::Mismatched => "mismatched",
        }
    }

    fn count(self, outcomes: EarlyOutcomes) -> u64 {
        match self {
            Self::Held => outcomes.held,
            Self::Used => outcomes.used,
            Self::Expired => outcomes.expired,
            Self::Refused => outcomes.refused,
            Self::Mismatched => outcomes.mismatched,
        }
    }
}

#[derive(Debug)]
pub struct DaveTotals {
    outcomes: [AtomicU64; RoundOutcome::ALL.len()],
    early: [AtomicU64; EarlyOutcome::ALL.len()],
    round_members: Histogram,
    join_wait_seconds: Histogram,
}

impl Default for DaveTotals {
    fn default() -> Self {
        Self {
            outcomes: Default::default(),
            early: Default::default(),
            round_members: Histogram::counts(),
            join_wait_seconds: Histogram::seconds(),
        }
    }
}

impl DaveTotals {
    pub fn outcomes(&self, outcome: RoundOutcome) -> u64 {
        self.outcomes[slot(&RoundOutcome::ALL, outcome)].load(Ordering::Relaxed)
    }

    pub fn record_outcomes(&self, before: RoundOutcomes, after: RoundOutcomes) {
        for (outcome, total) in RoundOutcome::ALL.iter().zip(&self.outcomes) {
            let delta = outcome.count(after).saturating_sub(outcome.count(before));
            if delta > 0 {
                total.fetch_add(delta, Ordering::Relaxed);
            }
        }
    }

    pub fn early(&self, outcome: EarlyOutcome) -> u64 {
        self.early[slot(&EarlyOutcome::ALL, outcome)].load(Ordering::Relaxed)
    }

    pub fn record_early(&self, before: EarlyOutcomes, after: EarlyOutcomes) {
        for (outcome, total) in EarlyOutcome::ALL.iter().zip(&self.early) {
            let delta = outcome.count(after).saturating_sub(outcome.count(before));
            if delta > 0 {
                total.fetch_add(delta, Ordering::Relaxed);
            }
        }
    }

    pub fn render(&self, out: &mut Exposition) {
        out.labelled(
            TRANSITIONS_TOTAL,
            "counter",
            RoundOutcome::ALL
                .iter()
                .map(|outcome| (vec![("outcome", outcome.label())], self.outcomes(*outcome))),
        );
        out.counter(COMMIT_TIMEOUTS_TOTAL, self.outcomes(RoundOutcome::Timeout));
        out.labelled(
            EARLY_KEY_PACKAGES_TOTAL,
            "counter",
            EarlyOutcome::ALL
                .iter()
                .map(|outcome| (vec![("outcome", outcome.label())], self.early(*outcome))),
        );
        out.histogram(ROUND_MEMBERS, &self.round_members);
        out.histogram(JOIN_WAIT_SECONDS, &self.join_wait_seconds);
    }
}

#[derive(Debug, Default)]
pub struct DaveMetrics {
    totals: Arc<DaveTotals>,
    waiting_since: BTreeMap<PeerKey, Instant>,
}

impl DaveMetrics {
    pub fn new(totals: Arc<DaveTotals>) -> Self {
        Self {
            totals,
            waiting_since: BTreeMap::new(),
        }
    }

    pub fn totals(&self) -> &Arc<DaveTotals> {
        &self.totals
    }

    pub fn round_members(&self) -> Summary {
        Summary::of(&self.totals.round_members)
    }

    pub fn join_wait_seconds(&self) -> Summary {
        Summary::of(&self.totals.join_wait_seconds)
    }

    pub fn round_started(&mut self, proposals: usize) {
        self.totals.round_members.observe(proposals as f64);
    }

    pub fn key_package(&mut self, peer: &str, at: Instant) {
        if !self.waiting_since.contains_key(peer) {
            self.waiting_since.insert(peer.to_owned(), at);
        }
    }

    pub fn keyed(&mut self, peer: &str, at: Instant) {
        if let Some(since) = self.waiting_since.remove(peer) {
            let waited: Duration = at.saturating_duration_since(since);
            self.totals.join_wait_seconds.observe(waited.as_secs_f64());
        }
    }

    pub fn left(&mut self, peer: &str) {
        self.waiting_since.remove(peer);
    }
}
