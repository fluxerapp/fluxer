// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::time::Micros;

pub const FEEDBACK_TIMEOUT: Duration = Duration::from_millis(500);
pub const CIRCUIT_BREAKER_SILENCE: Duration = Duration::from_secs(5);
pub const CIRCUIT_BREAKER_LOSS_SPAN: Duration = Duration::from_secs(10);
pub const CIRCUIT_BREAKER_LOSS_PERMILLE: u64 = 500;
pub const CIRCUIT_BREAKER_LOSS_INTERVAL: Duration = Duration::from_secs(1);
pub const CIRCUIT_BREAKER_LOSS_PACKETS_MIN: u64 = 10;

const _: () = assert!(FEEDBACK_TIMEOUT.as_micros() < CIRCUIT_BREAKER_SILENCE.as_micros());
const _: () =
    assert!(CIRCUIT_BREAKER_LOSS_INTERVAL.as_micros() < CIRCUIT_BREAKER_LOSS_SPAN.as_micros());

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CircuitBreak {
    NoFeedback,
    PersistentLoss,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FeedbackVerdict {
    Steady,
    Halve,
    Break(CircuitBreak),
}

#[derive(Debug, Clone, Default)]
pub struct FeedbackGuard {
    armed: bool,
    awaiting_since: Option<Micros>,
    next_halving: Option<Micros>,
    loss_interval_start: Option<Micros>,
    loss_interval_received: u64,
    loss_interval_lost: u64,
    high_loss_since: Option<Micros>,
    broken: Option<CircuitBreak>,
}

impl FeedbackGuard {
    #[must_use]
    pub const fn new() -> Self {
        Self {
            armed: false,
            awaiting_since: None,
            next_halving: None,
            loss_interval_start: None,
            loss_interval_received: 0,
            loss_interval_lost: 0,
            high_loss_since: None,
            broken: None,
        }
    }

    pub fn on_sent(&mut self, now: Micros) {
        if self.armed && self.awaiting_since.is_none() {
            self.awaiting_since = Some(now);
            self.next_halving = now.checked_add(FEEDBACK_TIMEOUT);
        }
    }

    pub fn on_feedback(&mut self, now: Micros, received: u32, lost: u32) {
        self.armed = true;
        self.awaiting_since = None;
        self.next_halving = None;
        let start = *self.loss_interval_start.get_or_insert(now);
        self.loss_interval_received += u64::from(received);
        self.loss_interval_lost += u64::from(lost);
        let elapsed = now.checked_duration_since(start).unwrap_or(Duration::ZERO);
        if elapsed < CIRCUIT_BREAKER_LOSS_INTERVAL {
            return;
        }
        let total = self.loss_interval_received + self.loss_interval_lost;
        if total >= CIRCUIT_BREAKER_LOSS_PACKETS_MIN {
            if self.loss_interval_lost * 1_000 > total * CIRCUIT_BREAKER_LOSS_PERMILLE {
                self.high_loss_since.get_or_insert(start);
            } else {
                self.high_loss_since = None;
            }
        }
        self.loss_interval_start = Some(now);
        self.loss_interval_received = 0;
        self.loss_interval_lost = 0;
    }

    pub fn poll(&mut self, now: Micros) -> FeedbackVerdict {
        self.poll_with_min_rtt(now, Duration::ZERO)
    }

    pub fn poll_with_min_rtt(&mut self, now: Micros, min_rtt: Duration) -> FeedbackVerdict {
        if let Some(broken) = self.broken {
            return FeedbackVerdict::Break(broken);
        }
        if self.high_loss_since.is_some_and(|since| {
            now.checked_duration_since(since)
                .is_some_and(|span| span >= CIRCUIT_BREAKER_LOSS_SPAN)
        }) {
            return self.trip(CircuitBreak::PersistentLoss);
        }
        let Some(since) = self.awaiting_since else {
            return FeedbackVerdict::Steady;
        };
        let limit = if min_rtt >= CIRCUIT_BREAKER_SILENCE {
            CIRCUIT_BREAKER_SILENCE / 2
        } else {
            CIRCUIT_BREAKER_SILENCE
        };
        if now
            .checked_duration_since(since)
            .is_some_and(|silence| silence >= limit)
        {
            return self.trip(CircuitBreak::NoFeedback);
        }
        match self.next_halving {
            Some(due) if now >= due => {
                self.next_halving = due.checked_add(FEEDBACK_TIMEOUT);
                FeedbackVerdict::Halve
            }
            _ => FeedbackVerdict::Steady,
        }
    }

    #[must_use]
    pub fn next_deadline(&self) -> Option<Micros> {
        if self.broken.is_some() {
            return None;
        }
        let silence = self
            .awaiting_since
            .and_then(|since| since.checked_add(CIRCUIT_BREAKER_SILENCE));
        let loss = self
            .high_loss_since
            .and_then(|since| since.checked_add(CIRCUIT_BREAKER_LOSS_SPAN));
        [self.next_halving, silence, loss]
            .into_iter()
            .flatten()
            .min()
    }

    #[must_use]
    pub const fn broken(&self) -> Option<CircuitBreak> {
        self.broken
    }

    fn trip(&mut self, reason: CircuitBreak) -> FeedbackVerdict {
        self.broken = Some(reason);
        self.awaiting_since = None;
        self.next_halving = None;
        FeedbackVerdict::Break(reason)
    }
}
