// SPDX-License-Identifier: AGPL-3.0-or-later

#![cfg_attr(not(target_os = "windows"), allow(dead_code))]

use crate::session_mixer::{SESSION_INACTIVE_GRACE_US, SessionCandidate};

pub const SESSION_START_RETRY_US: i64 = 3_000_000;

#[derive(Debug, Default)]
pub struct SessionActivity {
    last_active_us: Vec<(u32, i64)>,
    failed_at_us: Vec<(u32, i64)>,
}

impl SessionActivity {
    pub fn clear(&mut self) {
        self.last_active_us.clear();
        self.failed_at_us.clear();
    }

    pub fn select(&mut self, candidates: &[SessionCandidate], now_us: i64) -> Vec<u32> {
        for candidate in candidates
            .iter()
            .filter(|candidate| candidate.active && candidate.root_pid != 0)
        {
            match self
                .last_active_us
                .iter_mut()
                .find(|(pid, _)| *pid == candidate.root_pid)
            {
                Some(entry) => entry.1 = now_us,
                None => self.last_active_us.push((candidate.root_pid, now_us)),
            }
        }
        self.last_active_us
            .retain(|(_, at_us)| now_us.saturating_sub(*at_us) < SESSION_INACTIVE_GRACE_US);
        self.failed_at_us
            .retain(|(_, at_us)| now_us.saturating_sub(*at_us) < SESSION_START_RETRY_US);
        let mut selected: Vec<u32> = self
            .last_active_us
            .iter()
            .map(|(pid, _)| *pid)
            .filter(|pid| !self.failed_at_us.iter().any(|(failed, _)| failed == pid))
            .collect();
        selected.sort_unstable();
        selected.dedup();
        selected
    }

    pub fn start_failed(&mut self, pid: u32, now_us: i64) {
        if pid == 0 {
            return;
        }
        match self
            .failed_at_us
            .iter_mut()
            .find(|(failed, _)| *failed == pid)
        {
            Some(entry) => entry.1 = now_us,
            None => self.failed_at_us.push((pid, now_us)),
        }
    }

    pub fn next_deadline_us(&self) -> Option<i64> {
        let grace = self
            .last_active_us
            .iter()
            .map(|(_, at_us)| at_us.saturating_add(SESSION_INACTIVE_GRACE_US));
        let retry = self
            .failed_at_us
            .iter()
            .map(|(_, at_us)| at_us.saturating_add(SESSION_START_RETRY_US));
        grace.chain(retry).min()
    }
}
