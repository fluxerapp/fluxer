// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::clock::{Micros, deadline_after};

pub(crate) const RED_HOLD_MIN: Duration = Duration::from_secs(2);

pub(crate) const RED_HOLD_MAX: Duration = Duration::from_secs(32);

const WRITE_BACKLOG_BLOCKED_MIN: Duration = Duration::from_millis(130);

const WRITE_BACKLOG_ACK_SLACK: Duration = Duration::from_millis(40);

const AUDIO_FRAMES_PER_SECOND: u64 = 50;

const RED_LOSS_WINDOW_PACKETS: u32 = 500;

const PLAIN_TRIAL_PACKETS: u32 = 100;

pub(crate) fn write_backlog_blocks(oldest: Duration, rtt: Option<Duration>) -> bool {
    let ack_clocked = rtt
        .unwrap_or(Duration::ZERO)
        .saturating_add(WRITE_BACKLOG_ACK_SLACK);
    oldest >= ack_clocked.max(WRITE_BACKLOG_BLOCKED_MIN)
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct FeedbackLoss {
    pub(crate) received: u32,
    pub(crate) lost: u32,
    pub(crate) last_sent: Option<Micros>,
}

impl FeedbackLoss {
    pub(crate) fn merge(&mut self, other: Self) {
        self.received = self.received.saturating_add(other.received);
        self.lost = self.lost.saturating_add(other.lost);
        self.last_sent = self.last_sent.max(other.last_sent);
    }
}

#[derive(Debug, Clone, Copy, Default)]
struct LossCount {
    received: u32,
    lost: u32,
}

impl LossCount {
    fn add(&mut self, feedback: FeedbackLoss) {
        self.received = self.received.saturating_add(feedback.received);
        self.lost = self.lost.saturating_add(feedback.lost);
    }

    fn total(self) -> u32 {
        self.received.saturating_add(self.lost)
    }

    fn permille(self) -> u64 {
        (u64::from(self.lost) * 1_000)
            .checked_div(u64::from(self.total()))
            .unwrap_or(0)
    }

    fn permille_over_at_least(self, packets: u32) -> u64 {
        assert!(packets > 0);
        u64::from(self.lost) * 1_000 / u64::from(self.total().max(packets))
    }
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct RedHold {
    off_since: Micros,
    off_until: Option<Micros>,
    hold: Duration,
    red_bps: u32,
    red_loss: LossCount,
    plain_trial: Option<LossCount>,
    futile_until: Option<Micros>,
}

impl RedHold {
    pub(crate) const fn new() -> Self {
        Self {
            off_since: Micros(0),
            off_until: None,
            hold: RED_HOLD_MIN,
            red_bps: 0,
            red_loss: LossCount {
                received: 0,
                lost: 0,
            },
            plain_trial: None,
            futile_until: None,
        }
    }

    pub(crate) fn on_red_sent(&mut self, datagram_len: usize) {
        let bps = u64::try_from(datagram_len).unwrap_or(u64::MAX) * 8 * AUDIO_FRAMES_PER_SECOND;
        self.red_bps = u32::try_from(bps).unwrap_or(u32::MAX);
    }

    pub(crate) fn on_feedback(&mut self, feedback: FeedbackLoss, estimate_bps: u32, now: Micros) {
        if feedback.last_sent.is_some_and(|sent| self.sent_plain(sent)) {
            if let Some(plain) = self.plain_trial.as_mut() {
                plain.add(feedback);
            }
        } else {
            self.red_loss.add(feedback);
            if self.red_loss.total() > RED_LOSS_WINDOW_PACKETS {
                self.red_loss.received /= 2;
                self.red_loss.lost /= 2;
            }
        }
        if let Some(plain) = self.plain_trial
            && plain.total() >= PLAIN_TRIAL_PACKETS
        {
            let plain_doubled = plain.permille() * 2;
            if plain_doubled < self.red_loss.permille_over_at_least(PLAIN_TRIAL_PACKETS) {
                self.plain_trial = None;
            } else if self.red_loss.total() < PLAIN_TRIAL_PACKETS {
                self.end_hold(now);
                return;
            } else {
                self.plain_trial = None;
                self.end_hold(now);
                self.futile_until = Some(deadline_after(now, RED_HOLD_MAX));
                return;
            }
        }
        let futile = self.futile_until.is_some_and(|until| now < until);
        if feedback.lost == 0 || estimate_bps >= self.red_bps || futile {
            return;
        }
        let with_red = self.has_red(now);
        self.on_blocked(now);
        if with_red {
            self.plain_trial = Some(LossCount::default());
        }
    }

    pub(crate) fn has_red(&self, now: Micros) -> bool {
        self.off_until.is_none_or(|until| now >= until)
    }

    pub(crate) fn on_blocked(&mut self, now: Micros) {
        if self.has_red(now) {
            self.off_since = now;
            self.plain_trial = None;
        }
        if let Some(until) = self.off_until
            && now >= until
        {
            let clean = now.checked_duration_since(until).unwrap_or(Duration::ZERO);
            self.hold = if clean >= RED_HOLD_MAX {
                RED_HOLD_MIN
            } else if clean < self.hold {
                (self.hold * 2).min(RED_HOLD_MAX)
            } else {
                self.hold
            };
        }
        self.off_until = Some(deadline_after(now, self.hold));
        assert!(self.hold >= RED_HOLD_MIN && self.hold <= RED_HOLD_MAX);
    }

    fn sent_plain(&self, sent: Micros) -> bool {
        sent >= self.off_since && self.off_until.is_some_and(|until| sent < until)
    }

    fn end_hold(&mut self, now: Micros) {
        if !self.has_red(now) {
            self.off_until = Some(now);
        }
    }
}
