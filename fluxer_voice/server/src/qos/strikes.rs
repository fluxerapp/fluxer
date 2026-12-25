// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::ops::RangeInclusive;

use serde::Serialize;

pub const STRIKE_TTL_MS: u64 = 600_000;
pub const STRIKE_ENTRIES_MAX: usize = 65_536;
pub const REVOKES_BEFORE_BLOCK: u32 = 3;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum StrikeSource {
    Screen,
    Camera,
    Mic,
    ScreenAudio,
    Report,
}

impl StrikeSource {
    const FIRST: Self = Self::Screen;
    const LAST: Self = Self::Report;

    pub fn label(self) -> &'static str {
        match self {
            Self::Screen => "screen",
            Self::Camera => "camera",
            Self::Mic => "mic",
            Self::ScreenAudio => "screen_audio",
            Self::Report => "report",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum StrikeKind {
    Pause,
    Revoke,
    ContradictingReport,
}

impl StrikeKind {
    pub const ALL: [Self; 3] = [Self::Pause, Self::Revoke, Self::ContradictingReport];

    pub fn level(self) -> Option<crate::qos::mode::Level> {
        match self {
            Self::Pause => Some(crate::qos::mode::Level::Pause),
            Self::Revoke => Some(crate::qos::mode::Level::Revoke),
            Self::ContradictingReport => None,
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            Self::Pause => "l5_pause",
            Self::Revoke => "l6_revoke",
            Self::ContradictingReport => "contradicting_report",
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct StrikeKey {
    pub user_id: u64,
    pub room: String,
    pub source: StrikeSource,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct Strikes {
    pub pauses: u32,
    pub revokes: u32,
    pub reports: u32,
    pub expires_ms: u64,
    pub blocked_until_ms: Option<u64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RevokeOutcome {
    Cooldown(u64),
    Blocked(u64),
}

#[derive(Debug, Default)]
pub struct StrikeBook {
    entries: BTreeMap<StrikeKey, Strikes>,
    expiry: BTreeSet<(u64, StrikeKey)>,
}

fn user_range(user_id: u64, room: &str) -> RangeInclusive<StrikeKey> {
    let bound = |source| StrikeKey {
        user_id,
        room: room.to_owned(),
        source,
    };
    bound(StrikeSource::FIRST)..=bound(StrikeSource::LAST)
}

impl StrikeBook {
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn get(&self, key: &StrikeKey, now_ms: u64) -> Strikes {
        self.entries
            .get(key)
            .filter(|strikes| strikes.expires_ms > now_ms)
            .copied()
            .unwrap_or_default()
    }

    pub fn blocked_until(&self, key: &StrikeKey, now_ms: u64) -> Option<u64> {
        self.get(key, now_ms)
            .blocked_until_ms
            .filter(|until| *until > now_ms)
    }

    pub fn record(
        &mut self,
        key: StrikeKey,
        kind: StrikeKind,
        now_ms: u64,
        cooldown_ms: u64,
        cooldown_max_ms: u64,
    ) -> RevokeOutcome {
        self.expire(now_ms);
        let mut strikes = match self.entries.remove(&key) {
            Some(strikes) => {
                self.expiry.remove(&(strikes.expires_ms, key.clone()));
                strikes
            }
            None => {
                if self.entries.len() >= STRIKE_ENTRIES_MAX {
                    self.evict_one();
                }
                Strikes::default()
            }
        };
        strikes.expires_ms = now_ms + STRIKE_TTL_MS;
        match kind {
            StrikeKind::Pause => strikes.pauses += 1,
            StrikeKind::ContradictingReport => strikes.reports += 1,
            StrikeKind::Revoke => strikes.revokes += 1,
        }
        let outcome = if kind != StrikeKind::Revoke {
            RevokeOutcome::Cooldown(0)
        } else if strikes.revokes >= REVOKES_BEFORE_BLOCK {
            strikes.blocked_until_ms = Some(now_ms + STRIKE_TTL_MS);
            RevokeOutcome::Blocked(STRIKE_TTL_MS)
        } else {
            let doublings = strikes.revokes.saturating_sub(1).min(16);
            let cooldown = cooldown_ms
                .saturating_mul(1 << doublings)
                .min(cooldown_max_ms);
            let until = now_ms + cooldown;
            strikes.blocked_until_ms =
                Some(strikes.blocked_until_ms.map_or(until, |at| at.max(until)));
            strikes.expires_ms = strikes.expires_ms.max(until);
            RevokeOutcome::Cooldown(cooldown)
        };
        self.expiry.insert((strikes.expires_ms, key.clone()));
        self.entries.insert(key, strikes);
        outcome
    }

    pub fn merge(&mut self, key: StrikeKey, kept: Strikes, now_ms: u64) {
        if kept.expires_ms <= now_ms {
            return;
        }
        self.expire(now_ms);
        let mut strikes = match self.entries.remove(&key) {
            Some(strikes) => {
                self.expiry.remove(&(strikes.expires_ms, key.clone()));
                strikes
            }
            None => {
                if self.entries.len() >= STRIKE_ENTRIES_MAX {
                    self.evict_one();
                }
                Strikes::default()
            }
        };
        strikes.pauses = strikes.pauses.max(kept.pauses);
        strikes.revokes = strikes.revokes.max(kept.revokes);
        strikes.reports = strikes.reports.max(kept.reports);
        strikes.expires_ms = strikes.expires_ms.max(kept.expires_ms);
        strikes.blocked_until_ms = match (strikes.blocked_until_ms, kept.blocked_until_ms) {
            (Some(held), Some(kept)) => Some(held.max(kept)),
            (held, kept) => held.or(kept),
        };
        self.expiry.insert((strikes.expires_ms, key.clone()));
        self.entries.insert(key, strikes);
    }

    pub fn lift(&mut self, user_id: u64, room: &str) -> usize {
        let mut lifted = 0;
        for strikes in self
            .entries
            .range_mut(user_range(user_id, room))
            .map(|(_, strikes)| strikes)
        {
            if strikes.blocked_until_ms.take().is_some() {
                lifted += 1;
            }
        }
        lifted
    }

    pub fn reset(&mut self, user_id: u64, room: &str) -> usize {
        let keys: Vec<(StrikeKey, u64)> = self
            .entries
            .range(user_range(user_id, room))
            .map(|(key, strikes)| (key.clone(), strikes.expires_ms))
            .collect();
        for (key, expires_ms) in &keys {
            self.entries.remove(key);
            self.expiry.remove(&(*expires_ms, key.clone()));
        }
        keys.len()
    }

    fn expire(&mut self, now_ms: u64) {
        while let Some((expires_ms, _)) = self.expiry.first() {
            if *expires_ms > now_ms {
                break;
            }
            self.evict_one();
        }
    }

    fn evict_one(&mut self) {
        if let Some((_, key)) = self.expiry.pop_first() {
            self.entries.remove(&key);
        }
    }
}
