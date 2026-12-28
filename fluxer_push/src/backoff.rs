// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::Mutex;
use std::time::{Duration, Instant};

const BASE_WINDOW: Duration = Duration::from_secs(60);
const MAX_WINDOW: Duration = Duration::from_secs(3_600);
const MAX_DOUBLINGS: u32 = 6;
const MAX_KEYS: usize = 10_000;

pub struct Backoff {
    threshold: u32,
    keys: Mutex<HashMap<String, Entry>>,
}

#[derive(Default)]
struct Entry {
    failures: u32,
    trips: u32,
    open_until: Option<Instant>,
    probing: bool,
}

impl Backoff {
    pub fn new(threshold: u32) -> Self {
        Self {
            threshold,
            keys: Mutex::new(HashMap::new()),
        }
    }

    pub fn admits(&self, key: &str, now: Instant) -> bool {
        let mut keys = self.keys.lock().expect("the backoff map is never poisoned");
        let Some(entry) = keys.get_mut(key) else {
            return true;
        };
        match entry.open_until {
            Some(until) if now < until => false,
            Some(_) => {
                entry.open_until = Some(now + window(entry.trips));
                entry.probing = true;
                true
            }
            None => true,
        }
    }

    pub fn failed(
        &self,
        key: &str,
        now: Instant,
        retry_after: Option<Duration>,
    ) -> Option<Duration> {
        let mut keys = self.keys.lock().expect("the backoff map is never poisoned");
        if keys.len() >= MAX_KEYS && !keys.contains_key(key) {
            keys.retain(|_, entry| entry.open_until.is_some_and(|until| until > now));
        }
        let entry = keys.entry(key.to_owned()).or_default();
        let open = entry.open_until.is_some_and(|until| now < until);
        if open && !entry.probing {
            return None;
        }
        entry.failures += 1;
        if entry.trips == 0 && entry.failures < self.threshold && retry_after.is_none() {
            return None;
        }
        let window = retry_after.map_or_else(|| window(entry.trips), |wait| wait.min(MAX_WINDOW));
        entry.trips += 1;
        entry.failures = 0;
        entry.open_until = Some(now + window);
        entry.probing = false;
        Some(window)
    }

    pub fn succeeded(&self, key: &str) -> bool {
        let mut keys = self.keys.lock().expect("the backoff map is never poisoned");
        keys.remove(key).is_some_and(|entry| entry.trips > 0)
    }
}

fn window(trips: u32) -> Duration {
    BASE_WINDOW
        .saturating_mul(1 << trips.min(MAX_DOUBLINGS))
        .min(MAX_WINDOW)
}
