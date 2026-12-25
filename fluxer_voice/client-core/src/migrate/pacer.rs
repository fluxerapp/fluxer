// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::time::Duration;

use fluxer_voice_protocol::migrate::wire::VOICE_MOVE_STATUS_PER_SECOND_MAX;

use super::{MoveStatus, MoveStatusState};
use crate::clock::{Micros, deadline_after};

const STATUS_WINDOW: Duration = Duration::from_secs(1);
const STATUSES_PER_WINDOW: usize = VOICE_MOVE_STATUS_PER_SECOND_MAX as usize;
const STATUSES_PENDING_MAX: usize = 16;

const fn replaceable(state: MoveStatusState) -> bool {
    matches!(state, MoveStatusState::Connecting | MoveStatusState::Bound)
}

const fn terminal(state: MoveStatusState) -> bool {
    matches!(state, MoveStatusState::Cut | MoveStatusState::Failed)
}

const fn step(state: MoveStatusState) -> bool {
    !replaceable(state)
}

pub(crate) struct StatusPacer {
    sent: VecDeque<Micros>,
    pending: VecDeque<MoveStatus>,
}

impl StatusPacer {
    pub(crate) fn new() -> Self {
        Self {
            sent: VecDeque::with_capacity(STATUSES_PER_WINDOW + STATUSES_PENDING_MAX),
            pending: VecDeque::with_capacity(STATUSES_PENDING_MAX),
        }
    }

    pub(crate) fn push(&mut self, status: MoveStatus) {
        self.pending.retain(|queued| !replaceable(queued.state));
        if self.pending.len() == STATUSES_PENDING_MAX {
            let oldest = self
                .pending
                .iter()
                .position(|queued| !terminal(queued.state))
                .unwrap_or(0);
            self.pending.remove(oldest);
        }
        self.pending.push_back(status);
    }

    fn forget_sent(&mut self, now: Micros) {
        while self
            .sent
            .front()
            .is_some_and(|&at| deadline_after(at, STATUS_WINDOW) <= now)
        {
            self.sent.pop_front();
        }
    }

    pub(crate) fn release(&mut self, now: Micros, emit: &mut impl FnMut(MoveStatus)) {
        self.forget_sent(now);
        while let Some(state) = self.pending.front().map(|status| status.state) {
            if self.sent.len() >= STATUSES_PER_WINDOW && !step(state) {
                return;
            }
            let status = self
                .pending
                .pop_front()
                .expect("the front status was read a moment ago");
            if self.sent.len() == self.sent.capacity() {
                self.sent.pop_front();
            }
            self.sent.push_back(now);
            emit(status);
        }
    }

    pub(crate) fn next_release(&self) -> Option<Micros> {
        let front = self.pending.front()?;
        if step(front.state) {
            return Some(Micros::ZERO);
        }
        let Some(oldest) = self.sent.len().checked_sub(STATUSES_PER_WINDOW) else {
            return Some(Micros::ZERO);
        };
        Some(deadline_after(self.sent[oldest], STATUS_WINDOW))
    }

    pub(crate) fn clear(&mut self) {
        self.sent.clear();
        self.pending.clear();
    }
}
