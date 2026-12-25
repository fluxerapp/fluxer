// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::migrate::control::MIG_HANDOFF_HOLD_MS;
use fluxer_voice_protocol::migrate::steps::MIG_HAND_HOME_ATTEMPTS_MAX;

pub const HANDOFF_HOLD: Duration = Duration::from_millis(MIG_HANDOFF_HOLD_MS as u64);
pub const LONG_HOLD: Duration = Duration::from_secs(10);
pub const QUIET_FOR: Duration = Duration::from_secs(2);
pub const HAND_HOME_BACKOFF: Duration = Duration::from_secs(1);

#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum HandHomeRefusal {
    #[error("the room is already handing home to another node")]
    Busy,
    #[error("the home epoch is not the room's")]
    StaleEpoch,
    #[error("the room is not handing home")]
    NotHandingOff,
    #[error("the node already gave the room up")]
    Demoted,
}

#[derive(Debug)]
enum State<D> {
    Sequencing,
    HandingOff {
        move_id: Arc<str>,
        to: Arc<str>,
        handoff_seq: u64,
        at: Instant,
        asked: bool,
        long: bool,
        queued: VecDeque<D>,
    },
    Demoted,
}

#[derive(Debug, Eq, PartialEq)]
pub enum HoldAction {
    AskStatus { move_id: Arc<str>, to: Arc<str> },
}

#[derive(Debug, Eq, PartialEq)]
pub enum StatusVerdict<D> {
    Resume(Vec<D>),
    Wait,
}

#[derive(Debug)]
pub struct HandHome<D> {
    home_epoch: u64,
    state: State<D>,
}

impl<D> HandHome<D> {
    pub const fn new(home_epoch: u64) -> Self {
        Self {
            home_epoch,
            state: State::Sequencing,
        }
    }

    pub const fn home_epoch(&self) -> u64 {
        self.home_epoch
    }

    pub const fn demoted(&self) -> bool {
        matches!(self.state, State::Demoted)
    }

    pub fn handoff(
        &mut self,
        move_id: Arc<str>,
        to: Arc<str>,
        home_epoch: u64,
        handoff_seq: u64,
        now: Instant,
    ) -> Result<u64, HandHomeRefusal> {
        if home_epoch != self.home_epoch {
            return Err(HandHomeRefusal::StaleEpoch);
        }
        match &self.state {
            State::Demoted => Err(HandHomeRefusal::Demoted),
            State::HandingOff {
                move_id: current,
                to: target,
                handoff_seq,
                ..
            } => {
                if *current == move_id && *target == to {
                    Ok(*handoff_seq)
                } else {
                    Err(HandHomeRefusal::Busy)
                }
            }
            State::Sequencing => {
                self.state = State::HandingOff {
                    move_id,
                    to,
                    handoff_seq,
                    at: now,
                    asked: false,
                    long: false,
                    queued: VecDeque::new(),
                };
                Ok(handoff_seq)
            }
        }
    }

    pub fn admit(&mut self, item: D) -> Option<D> {
        match &mut self.state {
            State::Sequencing => Some(item),
            State::HandingOff { queued, .. } => {
                queued.push_back(item);
                None
            }
            State::Demoted => Some(item),
        }
    }

    pub fn demote(&mut self, home_epoch: u64) -> Result<Vec<D>, HandHomeRefusal> {
        if home_epoch <= self.home_epoch {
            return match self.state {
                State::Demoted if home_epoch == self.home_epoch => Ok(Vec::new()),
                _ => Err(HandHomeRefusal::StaleEpoch),
            };
        }
        let queued = match std::mem::replace(&mut self.state, State::Demoted) {
            State::HandingOff { queued, .. } => queued.into_iter().collect(),
            State::Sequencing | State::Demoted => Vec::new(),
        };
        self.home_epoch = home_epoch;
        Ok(queued)
    }

    pub fn promote(&mut self, home_epoch: u64) -> Result<(), HandHomeRefusal> {
        if home_epoch < self.home_epoch {
            return Err(HandHomeRefusal::StaleEpoch);
        }
        self.home_epoch = home_epoch;
        self.state = State::Sequencing;
        Ok(())
    }

    pub fn abort(&mut self) -> Result<Vec<D>, HandHomeRefusal> {
        match std::mem::replace(&mut self.state, State::Sequencing) {
            State::HandingOff { queued, .. } => Ok(queued.into_iter().collect()),
            State::Demoted => {
                self.state = State::Demoted;
                Err(HandHomeRefusal::Demoted)
            }
            State::Sequencing => Err(HandHomeRefusal::NotHandingOff),
        }
    }

    pub fn next_deadline(&self) -> Option<Instant> {
        match &self.state {
            State::HandingOff {
                at, asked: false, ..
            } => Some(*at + HANDOFF_HOLD),
            _ => None,
        }
    }

    pub fn poll(&mut self, now: Instant) -> Option<HoldAction> {
        let State::HandingOff {
            move_id,
            to,
            at,
            asked,
            ..
        } = &mut self.state
        else {
            return None;
        };
        if *asked || now < *at + HANDOFF_HOLD {
            return None;
        }
        *asked = true;
        Some(HoldAction::AskStatus {
            move_id: move_id.clone(),
            to: to.clone(),
        })
    }

    pub fn long_hold(&mut self, now: Instant) -> bool {
        let State::HandingOff { at, long, .. } = &mut self.state else {
            return false;
        };
        if *long || now < *at + LONG_HOLD {
            return false;
        }
        *long = true;
        true
    }

    pub const fn holding(&self) -> bool {
        matches!(self.state, State::HandingOff { asked: true, .. })
    }

    pub fn target(&self) -> Option<&Arc<str>> {
        match &self.state {
            State::HandingOff { to, .. } => Some(to),
            State::Sequencing | State::Demoted => None,
        }
    }

    fn handing_to(&self, node: &str) -> bool {
        matches!(&self.state, State::HandingOff { to, .. } if **to == *node)
    }

    pub fn status(&mut self, home: &str, home_epoch: u64) -> StatusVerdict<D> {
        if !matches!(self.state, State::HandingOff { .. })
            || home_epoch > self.home_epoch
            || home_epoch == self.home_epoch && self.handing_to(home)
        {
            return StatusVerdict::Wait;
        }
        match std::mem::replace(&mut self.state, State::Sequencing) {
            State::HandingOff { queued, .. } => StatusVerdict::Resume(queued.into_iter().collect()),
            other => {
                self.state = other;
                StatusVerdict::Wait
            }
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum FreshGroupCause {
    HandHomeFailed,
    NoMirror,
}

impl FreshGroupCause {
    pub const ALL: [Self; 2] = [Self::HandHomeFailed, Self::NoMirror];

    pub const fn label(self) -> &'static str {
        match self {
            Self::HandHomeFailed => "hand_home_failed",
            Self::NoMirror => "no_mirror",
        }
    }
}

#[derive(Debug)]
pub struct HandHomeAttempts {
    failures: u8,
    retry_at: Option<Instant>,
}

#[derive(Debug, Eq, PartialEq)]
pub enum AttemptVerdict {
    RetryAt(Instant),
    FreshGroup,
}

impl Default for HandHomeAttempts {
    fn default() -> Self {
        Self::new()
    }
}

impl HandHomeAttempts {
    pub const fn new() -> Self {
        Self {
            failures: 0,
            retry_at: None,
        }
    }

    pub const fn failures(&self) -> u8 {
        self.failures
    }

    pub fn failed(&mut self, now: Instant) -> AttemptVerdict {
        self.failures = self.failures.saturating_add(1);
        if self.failures >= MIG_HAND_HOME_ATTEMPTS_MAX {
            self.retry_at = None;
            return AttemptVerdict::FreshGroup;
        }
        let at = now + HAND_HOME_BACKOFF * (1 << (self.failures - 1));
        self.retry_at = Some(at);
        AttemptVerdict::RetryAt(at)
    }

    pub fn succeeded(&mut self) {
        *self = Self::new();
    }
}

#[derive(Debug)]
pub struct QuietMoment {
    deadline: Instant,
    last_speech: Option<Instant>,
}

impl QuietMoment {
    pub const fn new(deadline: Instant) -> Self {
        Self {
            deadline,
            last_speech: None,
        }
    }

    pub fn speech(&mut self, at: Instant) {
        self.last_speech = Some(self.last_speech.map_or(at, |last| last.max(at)));
    }

    pub fn ready(&self, since: Instant, now: Instant) -> bool {
        let quiet_from = self.last_speech.map_or(since, |last| last.max(since));
        now >= self.deadline || now.saturating_duration_since(quiet_from) >= QUIET_FOR
    }
}
