// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::{Mutex, MutexGuard};
use std::time::Instant;

use crate::auth::CLOCK_TOLERANCE_SECS;
use crate::channel::api::{RoomId, RosterKey};
use crate::channel::permissions::GrantUpdate;
use crate::control::revocation::{Revocation, denial_refuses, denial_until};
use crate::migrate::legacy::{PendingRestores, Restore};

pub use crate::auth::CONNECT_TOKEN_TTL_SECS;
pub const PENDING_OVERRIDE_TTL_SECS: u64 = CONNECT_TOKEN_TTL_SECS + 2 * CLOCK_TOLERANCE_SECS;
pub const PENDING_OVERRIDES_MAX: usize = 65_536;
pub const DENIALS_MAX: usize = 65_536;
pub const REVOCATIONS_MAX: usize = 65_536;

#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
#[error("control table is full")]
pub struct TableFull;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Recorded {
    Stored,
    Older,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ControlVersions {
    pub version: Option<u64>,
    pub subscribe_version: Option<u64>,
}

impl ControlVersions {
    pub fn admit(&mut self, update: GrantUpdate, incoming: Self) -> Option<GrantUpdate> {
        let main = !version_is_older(incoming.version, self.version);
        let subscribe = match incoming.subscribe_version {
            Some(_) => !version_is_older(incoming.subscribe_version, self.subscribe_version),
            None => main,
        };
        let main_part = if main {
            update.without_subscribe()
        } else {
            GrantUpdate::default()
        };
        let subscribe_part = if subscribe {
            update.subscribe_only()
        } else {
            GrantUpdate::default()
        };
        let admitted = main_part.overlay(subscribe_part);
        let advanced = (main && incoming.version.is_some())
            || (subscribe && incoming.subscribe_version.is_some());
        if admitted == GrantUpdate::default() && !advanced {
            return None;
        }
        if main {
            self.version = incoming.version.or(self.version);
        }
        if subscribe {
            self.subscribe_version = incoming.subscribe_version.or(self.subscribe_version);
        }
        Some(admitted)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Override {
    pub update: GrantUpdate,
    pub versions: ControlVersions,
}

#[derive(Clone, Debug)]
struct Stored {
    connection_id: Option<String>,
    update: GrantUpdate,
    versions: ControlVersions,
    recorded_at: u64,
    expires_at: u64,
}

#[derive(Debug, Default)]
struct Overrides {
    by_user: HashMap<(RoomId, u64), Vec<Stored>>,
    len: usize,
}

impl Overrides {
    fn prune(&mut self, now: u64) {
        let mut len = 0;
        self.by_user.retain(|_, stored| {
            stored.retain(|entry| entry.expires_at >= now);
            len += stored.len();
            !stored.is_empty()
        });
        self.len = len;
    }
}

#[derive(Debug, Default)]
pub struct ControlTables {
    overrides: Mutex<Overrides>,
    denials: Mutex<HashMap<(String, String), u64>>,
    revocations: Mutex<HashMap<(RoomId, String), Revocation>>,
    restores: Mutex<HashMap<RoomId, PendingRestores>>,
}

impl ControlTables {
    pub fn record_override(
        &self,
        room: &RoomId,
        user_id: u64,
        connection_id: Option<&str>,
        change: Override,
        now: u64,
    ) -> Result<Recorded, TableFull> {
        let mut overrides = lock(&self.overrides);
        if overrides.len >= PENDING_OVERRIDES_MAX {
            overrides.prune(now);
        }
        let full = overrides.len >= PENDING_OVERRIDES_MAX;
        let expires_at = now + PENDING_OVERRIDE_TTL_SECS;
        let slot = (room.clone(), user_id);
        let stored = overrides.by_user.entry(slot.clone()).or_default();
        if let Some(existing) = stored
            .iter_mut()
            .find(|entry| entry.connection_id.as_deref() == connection_id)
        {
            if existing.expires_at < now {
                *existing = Stored {
                    connection_id: existing.connection_id.take(),
                    update: change.update,
                    versions: change.versions,
                    recorded_at: now,
                    expires_at,
                };
                return Ok(Recorded::Stored);
            }
            let Some(admitted) = existing.versions.admit(change.update, change.versions) else {
                return Ok(Recorded::Older);
            };
            existing.update = existing.update.overlay(admitted);
            existing.recorded_at = now;
            existing.expires_at = expires_at;
            return Ok(Recorded::Stored);
        }
        if full {
            if stored.is_empty() {
                overrides.by_user.remove(&slot);
            }
            return Err(TableFull);
        }
        stored.push(Stored {
            connection_id: connection_id.map(str::to_owned),
            update: change.update,
            versions: change.versions,
            recorded_at: now,
            expires_at,
        });
        overrides.len += 1;
        Ok(Recorded::Stored)
    }

    pub fn override_for(
        &self,
        room: &RoomId,
        key: &RosterKey,
        minted_at: u64,
        now: u64,
    ) -> Option<Override> {
        let mut overrides = lock(&self.overrides);
        let slot = (room.clone(), key.user_id);
        let stored = overrides.by_user.get_mut(&slot)?;
        let before = stored.len();
        stored.retain(|entry| entry.expires_at >= now);
        let mut applying: Vec<Stored> = stored
            .iter()
            .filter(|entry| {
                entry
                    .connection_id
                    .as_deref()
                    .is_none_or(|connection| connection == key.connection_id)
                    && entry.recorded_at.saturating_add(CLOCK_TOLERANCE_SECS) >= minted_at
            })
            .cloned()
            .collect();
        let expired = before - stored.len();
        if stored.is_empty() {
            overrides.by_user.remove(&slot);
        }
        overrides.len -= expired;
        applying.sort_by_key(|entry| (entry.versions.version, entry.connection_id.is_some()));
        applying
            .into_iter()
            .fold(None, |merged: Option<Override>, entry| {
                let mut merged = merged.unwrap_or(Override {
                    update: GrantUpdate::default(),
                    versions: ControlVersions::default(),
                });
                if let Some(admitted) = merged.versions.admit(entry.update, entry.versions) {
                    merged.update = merged.update.overlay(admitted);
                }
                Some(merged)
            })
    }

    pub fn hold_restore(&self, room: &RoomId, restore: Restore, now: Instant) -> bool {
        let mut restores = lock(&self.restores);
        restores.retain(|_, pending| {
            pending.expire(now);
            !pending.is_empty()
        });
        restores.entry(room.clone()).or_default().hold(restore, now)
    }

    pub fn restore_for(&self, room: &RoomId, key: &RosterKey, now: Instant) -> Option<Restore> {
        lock(&self.restores)
            .get_mut(room)?
            .peek(&key.user_id.to_string(), &key.connection_id, now)
            .cloned()
    }

    pub fn settle_restore(&self, room: &RoomId, key: &RosterKey, now: Instant) -> Option<Restore> {
        let mut restores = lock(&self.restores);
        let pending = restores.get_mut(room)?;
        let restore = pending.take(&key.user_id.to_string(), &key.connection_id, now);
        if pending.is_empty() {
            restores.remove(room);
        }
        restore
    }

    pub fn deny(&self, sub: &str, jti: &str, exp: u64, now: u64) -> Result<(), TableFull> {
        let mut denials = lock(&self.denials);
        if denials.len() >= DENIALS_MAX {
            denials.retain(|_, until| denial_refuses(*until, now));
        }
        let key = (sub.to_owned(), jti.to_owned());
        let stored = denials.get(&key).copied();
        if stored.is_none() && denials.len() >= DENIALS_MAX {
            return Err(TableFull);
        }
        denials.insert(key, denial_until(stored, exp, CLOCK_TOLERANCE_SECS));
        Ok(())
    }

    pub fn denied(&self, sub: &str, jti: &str, now: u64) -> bool {
        lock(&self.denials)
            .get(&(sub.to_owned(), jti.to_owned()))
            .is_some_and(|until| denial_refuses(*until, now))
    }

    pub fn revoke(
        &self,
        room: &RoomId,
        sub: &str,
        cut_us: u64,
        now: u64,
    ) -> Result<Revocation, TableFull> {
        let mut revocations = lock(&self.revocations);
        if revocations.len() >= REVOCATIONS_MAX {
            revocations.retain(|_, revocation| revocation.live(now));
        }
        let key = (room.clone(), sub.to_owned());
        if let Some(stored) = revocations.get_mut(&key) {
            *stored = Revocation::record(Some(*stored), cut_us, now, PENDING_OVERRIDE_TTL_SECS);
            return Ok(*stored);
        }
        if revocations.len() >= REVOCATIONS_MAX {
            return Err(TableFull);
        }
        let revocation = Revocation::record(None, cut_us, now, PENDING_OVERRIDE_TTL_SECS);
        revocations.insert(key, revocation);
        Ok(revocation)
    }

    pub fn refuses(&self, room: &str, sub: &str, jti: &str, authorized_us: u64, now: u64) -> bool {
        self.denied(sub, jti, now)
            || lock(&self.revocations)
                .get(&(RoomId(room.to_owned()), sub.to_owned()))
                .is_some_and(|revocation| revocation.refuses(authorized_us, now))
    }
}

pub fn version_is_older(incoming: Option<u64>, current: Option<u64>) -> bool {
    matches!((incoming, current), (Some(incoming), Some(current)) if incoming < current)
}

fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(|poison| poison.into_inner())
}
