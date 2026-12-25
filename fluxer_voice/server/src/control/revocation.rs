// SPDX-License-Identifier: AGPL-3.0-or-later

pub const MICROS_PER_SEC: u64 = 1_000_000;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Revocation {
    cut_us: u64,
    until: u64,
}

impl Revocation {
    pub fn new(cut_us: u64, now: u64, ttl: u64) -> Self {
        Self {
            cut_us,
            until: now.max(cut_us / MICROS_PER_SEC).saturating_add(ttl),
        }
    }

    pub fn merge(self, other: Self) -> Self {
        Self {
            cut_us: self.cut_us.max(other.cut_us),
            until: self.until.max(other.until),
        }
    }

    pub fn record(stored: Option<Self>, cut_us: u64, now: u64, ttl: u64) -> Self {
        let revocation = Self::new(cut_us, now, ttl);
        match stored {
            Some(stored) if stored.live(now) => stored.merge(revocation),
            _ => revocation,
        }
    }

    pub fn cut_us(self) -> u64 {
        self.cut_us
    }

    pub fn live(self, now: u64) -> bool {
        now <= self.until
    }

    pub fn refuses(self, authorized_us: u64, now: u64) -> bool {
        self.live(now) && authorized_through(authorized_us, self.cut_us)
    }
}

pub fn authorized_through(authorized_us: u64, cut_us: u64) -> bool {
    authorized_us <= cut_us
}

pub fn denial_until(stored: Option<u64>, exp: u64, tolerance: u64) -> u64 {
    let until = exp.saturating_add(tolerance);
    match stored {
        Some(stored) => stored.max(until),
        None => until,
    }
}

pub fn denial_refuses(until: u64, now: u64) -> bool {
    now <= until
}

pub fn token_authorized_us(authorized_us: Option<u64>, iat: u64) -> u64 {
    match authorized_us {
        Some(authorized) => authorized,
        None => micros(iat),
    }
}

pub fn removal_cut_us(decided_us: Option<u64>, now: u64, tolerance: u64) -> u64 {
    match decided_us {
        Some(decided) => decided.min(second_end_us(now.saturating_add(tolerance))),
        None => second_end_us(now),
    }
}

fn second_end_us(second: u64) -> u64 {
    micros(second).saturating_add(MICROS_PER_SEC - 1)
}

fn micros(second: u64) -> u64 {
    if second > u64::MAX / MICROS_PER_SEC {
        u64::MAX
    } else {
        second * MICROS_PER_SEC
    }
}
