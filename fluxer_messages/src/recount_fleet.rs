// SPDX-License-Identifier: AGPL-3.0-or-later

use redis::aio::{ConnectionManager, ConnectionManagerConfig};
use redis::{RedisResult, Script};
use std::collections::hash_map::RandomState;
use std::hash::{BuildHasher, Hasher};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Mutex, OnceLock};
use std::time::Duration;
use tokio::time::Instant;

const LOCK_TTL: Duration = Duration::from_secs(15);
const LOCK_RENEW_EVERY: Duration = Duration::from_secs(5);
const VALKEY_TIMEOUT: Duration = Duration::from_millis(500);
const VALKEY_RETRY_AFTER: Duration = Duration::from_secs(5);
const BUDGET_KEY: &str = "reaction-recount:budget";

const RESERVE_ROWS: &str = r"
local now = redis.call('TIME')
local now_us = tonumber(now[1]) * 1000000 + tonumber(now[2])
local next_us = tonumber(redis.call('GET', KEYS[1]) or '0')
if next_us < now_us then next_us = now_us end
local after_us = next_us + tonumber(ARGV[1])
redis.call('SET', KEYS[1], string.format('%.0f', after_us), 'PX', math.floor((after_us - now_us) / 1000) + 1000)
return next_us - now_us
";

const RENEW_LOCK: &str = r"
if redis.call('GET', KEYS[1]) == ARGV[1] then
  return redis.call('PEXPIRE', KEYS[1], ARGV[2])
end
return 0
";

const RELEASE_LOCK: &str = r"
if redis.call('GET', KEYS[1]) == ARGV[1] then
  return redis.call('DEL', KEYS[1])
end
return 0
";

pub enum RecountLock {
    Acquired(String),
    HeldElsewhere,
    Unavailable,
}

pub struct RecountFleet {
    client: Option<redis::Client>,
    connection: OnceLock<Option<ConnectionManager>>,
    fleet_rows_per_second: u32,
    local_rows_per_second: u32,
    down_until: Mutex<Option<Instant>>,
    local_pacing: tokio::sync::Mutex<Instant>,
    token_seed: u64,
    tokens: AtomicU64,
    reserve_rows: Script,
    renew_lock: Script,
    release_lock: Script,
}

impl RecountFleet {
    pub fn new(kv_url: Option<&str>, fleet_rows_per_second: u32, fleet_pods: u32) -> Self {
        let client = kv_url.and_then(|url| match redis::Client::open(url) {
            Ok(client) => Some(client),
            Err(error) => {
                tracing::warn!(%error, "reaction recounts cannot use FLUXER_KV_URL, pacing per pod");
                None
            }
        });
        let mut seed = RandomState::new().build_hasher();
        seed.write_u128(
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap_or_default()
                .as_nanos(),
        );
        Self {
            client,
            connection: OnceLock::new(),
            fleet_rows_per_second: fleet_rows_per_second.max(1),
            local_rows_per_second: (fleet_rows_per_second / fleet_pods.max(1)).max(1),
            down_until: Mutex::new(None),
            local_pacing: tokio::sync::Mutex::new(Instant::now()),
            token_seed: seed.finish(),
            tokens: AtomicU64::new(0),
            reserve_rows: Script::new(RESERVE_ROWS),
            renew_lock: Script::new(RENEW_LOCK),
            release_lock: Script::new(RELEASE_LOCK),
        }
    }

    fn valkey(&self) -> Option<ConnectionManager> {
        let client = self.client.as_ref()?;
        if self
            .down_until
            .lock()
            .expect("recount fleet state poisoned")
            .is_some_and(|until| Instant::now() < until)
        {
            return None;
        }
        self.connection
            .get_or_init(|| {
                let config = ConnectionManagerConfig::new()
                    .set_connection_timeout(Some(VALKEY_TIMEOUT))
                    .set_response_timeout(Some(VALKEY_TIMEOUT))
                    .set_number_of_retries(1);
                ConnectionManager::new_lazy_with_config(client.clone(), config)
                    .inspect_err(|error| {
                        tracing::warn!(%error, "reaction recounts cannot use Valkey, pacing per pod");
                    })
                    .ok()
            })
            .clone()
    }

    fn settle<T>(&self, result: RedisResult<T>) -> Option<T> {
        let mut down_until = self
            .down_until
            .lock()
            .expect("recount fleet state poisoned");
        match result {
            Ok(value) => {
                if down_until.take().is_some() {
                    tracing::info!("reaction recounts use the fleet budget again");
                }
                Some(value)
            }
            Err(error) => {
                if down_until.is_none() {
                    tracing::warn!(
                        %error,
                        rows_per_second = self.local_rows_per_second,
                        "reaction recounts lost Valkey, pacing per pod"
                    );
                }
                *down_until = Some(Instant::now() + VALKEY_RETRY_AFTER);
                None
            }
        }
    }

    pub async fn pace(&self, rows: usize) {
        if let Some(mut valkey) = self.valkey() {
            let cost_us = (rows as u64)
                .saturating_mul(1_000_000)
                .div_ceil(u64::from(self.fleet_rows_per_second));
            let reserved = self
                .reserve_rows
                .key(BUDGET_KEY)
                .arg(cost_us)
                .invoke_async::<i64>(&mut valkey)
                .await;
            if let Some(wait_us) = self.settle(reserved) {
                tokio::time::sleep(Duration::from_micros(wait_us.max(0).unsigned_abs())).await;
                return;
            }
        }
        let cost = Duration::from_secs_f64(rows as f64 / f64::from(self.local_rows_per_second));
        let slot = {
            let mut next = self.local_pacing.lock().await;
            let slot = (*next).max(Instant::now());
            *next = slot + cost;
            slot
        };
        tokio::time::sleep_until(slot).await;
    }

    pub async fn lock(&self, key: &str) -> RecountLock {
        let Some(mut valkey) = self.valkey() else {
            return RecountLock::Unavailable;
        };
        let token = format!(
            "{:016x}{:016x}",
            self.token_seed,
            self.tokens.fetch_add(1, Ordering::Relaxed)
        );
        let set = redis::cmd("SET")
            .arg(key)
            .arg(&token)
            .arg("NX")
            .arg("PX")
            .arg(LOCK_TTL.as_millis() as u64)
            .query_async::<Option<String>>(&mut valkey)
            .await;
        match self.settle(set) {
            Some(Some(_)) => RecountLock::Acquired(token),
            Some(None) => RecountLock::HeldElsewhere,
            None => RecountLock::Unavailable,
        }
    }

    pub async fn hold(&self, key: &str, token: &str) {
        loop {
            tokio::time::sleep(LOCK_RENEW_EVERY).await;
            let Some(mut valkey) = self.valkey() else {
                continue;
            };
            let renewed = self
                .renew_lock
                .key(key)
                .arg(token)
                .arg(LOCK_TTL.as_millis() as u64)
                .invoke_async::<i64>(&mut valkey)
                .await;
            if self.settle(renewed) == Some(0) {
                return;
            }
        }
    }

    pub async fn release(&self, key: &str, token: &str) {
        let Some(mut valkey) = self.valkey() else {
            return;
        };
        let released = self
            .release_lock
            .key(key)
            .arg(token)
            .invoke_async::<i64>(&mut valkey)
            .await;
        self.settle(released);
    }
}
