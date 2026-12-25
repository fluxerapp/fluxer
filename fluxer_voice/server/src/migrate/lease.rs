// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::{LINK_LEASE_MS, LINK_VOUCH_MS_MAX};
use fluxer_voice_protocol::migrate::control::MIG_LEASE_MS;

pub const API_LEASE: Duration = Duration::from_millis(MIG_LEASE_MS as u64);
pub const VOUCH_MAX: Duration = Duration::from_millis(LINK_VOUCH_MS_MAX as u64);
pub const LINK_LEASE: Duration = Duration::from_millis(LINK_LEASE_MS as u64);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Authority {
    Acting,
    Held,
    Demoted,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum LeaseRefusal {
    StaleEpoch,
    Demoted,
}

#[derive(Debug)]
pub struct HomeLease {
    home_epoch: u64,
    api_until: Option<Instant>,
    vouches: BTreeMap<Arc<str>, Instant>,
    demoted: bool,
}

impl HomeLease {
    pub fn new(home_epoch: u64) -> Self {
        assert!(home_epoch >= 1);
        Self {
            home_epoch,
            api_until: None,
            vouches: BTreeMap::new(),
            demoted: false,
        }
    }

    pub const fn home_epoch(&self) -> u64 {
        self.home_epoch
    }

    pub fn grant(&mut self, home_epoch: u64, received_at: Instant) -> Result<(), LeaseRefusal> {
        self.observe_epoch(home_epoch)?;
        if home_epoch < self.home_epoch {
            return Err(LeaseRefusal::StaleEpoch);
        }
        let until = received_at + API_LEASE;
        self.api_until = Some(self.api_until.map_or(until, |current| current.max(until)));
        Ok(())
    }

    pub fn observe_epoch(&mut self, home_epoch: u64) -> Result<(), LeaseRefusal> {
        if self.demoted {
            return Err(LeaseRefusal::Demoted);
        }
        if home_epoch > self.home_epoch {
            self.demoted = true;
            self.api_until = None;
            self.vouches.clear();
            return Err(LeaseRefusal::Demoted);
        }
        Ok(())
    }

    pub fn vouch(&mut self, satellite: &Arc<str>, vouch_ms: u32, received_at: Instant) -> bool {
        if self.demoted || vouch_ms == 0 {
            return false;
        }
        let vouch = Duration::from_millis(u64::from(vouch_ms)).min(VOUCH_MAX);
        let until = received_at + vouch;
        let entry = self.vouches.entry(Arc::clone(satellite)).or_insert(until);
        *entry = (*entry).max(until);
        true
    }

    pub fn forget_satellite(&mut self, satellite: &str) {
        self.vouches.remove(satellite);
    }

    pub fn authority(&self, now: Instant) -> Authority {
        if self.demoted {
            return Authority::Demoted;
        }
        if self.api_until.is_some_and(|until| now < until) {
            return Authority::Acting;
        }
        if self.vouches.values().any(|until| now < *until) {
            return Authority::Acting;
        }
        Authority::Held
    }

    pub fn api_lease_remaining(&self, now: Instant) -> Duration {
        self.api_until
            .map_or(Duration::ZERO, |until| until.saturating_duration_since(now))
    }

    pub fn next_change(&self, now: Instant) -> Option<Instant> {
        self.api_until
            .into_iter()
            .chain(self.vouches.values().copied())
            .filter(|until| *until > now)
            .max()
    }

    pub const fn is_demoted(&self) -> bool {
        self.demoted
    }

    pub fn demote(&mut self) {
        self.demoted = true;
        self.api_until = None;
        self.vouches.clear();
    }
}

#[derive(Debug)]
pub struct SatelliteLease {
    api_until: Option<Instant>,
    pending: BTreeMap<u64, (Instant, Duration)>,
    vouched_until: Option<Instant>,
    vouched_ms: Duration,
    link_heard: Option<Instant>,
}

impl Default for SatelliteLease {
    fn default() -> Self {
        Self::new()
    }
}

const PENDING_VOUCHES_MAX: usize = 16;

impl SatelliteLease {
    pub fn new() -> Self {
        Self {
            api_until: None,
            pending: BTreeMap::new(),
            vouched_until: None,
            vouched_ms: Duration::ZERO,
            link_heard: None,
        }
    }

    pub fn grant(&mut self, received_at: Instant) {
        let until = received_at + API_LEASE;
        self.api_until = Some(self.api_until.map_or(until, |current| current.max(until)));
    }

    pub fn vouch_for_heartbeat(&mut self, seq: u64, sent_at: Instant) -> Option<u32> {
        let remaining = self
            .api_until
            .map_or(Duration::ZERO, |until| {
                until.saturating_duration_since(sent_at)
            })
            .min(VOUCH_MAX);
        if remaining.is_zero() {
            return None;
        }
        if self.pending.len() >= PENDING_VOUCHES_MAX {
            self.pending.pop_first();
        }
        self.pending.insert(seq, (sent_at, remaining));
        Some(u32::try_from(remaining.as_millis()).expect("a vouch fits three seconds"))
    }

    pub fn acknowledged(&mut self, seq: u64, vouch_acknowledged: bool, received_at: Instant) {
        self.link_heard = Some(received_at);
        let Some((_, vouch)) = self.pending.remove(&seq) else {
            return;
        };
        self.pending.retain(|pending, _| *pending > seq);
        if !vouch_acknowledged {
            return;
        }
        let until = received_at + vouch;
        if self.vouched_until.is_none_or(|current| until >= current) {
            self.vouched_until = Some(until);
            self.vouched_ms = vouch;
        }
    }

    pub fn heard(&mut self, received_at: Instant) {
        self.link_heard = Some(
            self.link_heard
                .map_or(received_at, |at| at.max(received_at)),
        );
    }

    pub fn api_lease_valid(&self, now: Instant) -> bool {
        self.api_until.is_some_and(|until| now < until)
    }
}
