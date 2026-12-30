// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    byte_budget::BudgetedBytes,
    byte_cache::{ByteCache, ByteCacheSettings, ByteCacheValue},
    metrics::cache::SourceCacheMetrics,
    storage::StorageError,
};
use parking_lot::Mutex;
use std::{collections::HashMap, future::Future, sync::Arc};
use tokio::sync::OnceCell;

#[derive(Clone, Debug)]
pub struct CachedSource {
    pub data: BudgetedBytes,
    pub content_type: String,
    pub content_digest: [u8; 32],
}

impl ByteCacheValue for CachedSource {
    fn bytes(&self) -> &BudgetedBytes {
        &self.data
    }
}

type Flight = Arc<OnceCell<CachedSource>>;

#[derive(Debug)]
pub struct SourceCache {
    cached: ByteCache<CachedSource>,
    in_flight: Mutex<HashMap<String, Flight>>,
    metrics: Arc<SourceCacheMetrics>,
}

struct Landing<'a> {
    in_flight: &'a Mutex<HashMap<String, Flight>>,
    key: &'a str,
    flight: &'a Flight,
}

impl Drop for Landing<'_> {
    fn drop(&mut self) {
        let mut in_flight = self.in_flight.lock();
        if in_flight
            .get(self.key)
            .is_some_and(|current| Arc::ptr_eq(current, self.flight))
        {
            in_flight.remove(self.key);
        }
    }
}

impl SourceCache {
    pub fn new(settings: ByteCacheSettings, metrics: Arc<SourceCacheMetrics>) -> Self {
        let eviction_metrics = Arc::clone(&metrics);
        Self {
            cached: ByteCache::new(settings, move || {
                eviction_metrics.source_cache_evictions.inc();
            }),
            in_flight: Mutex::default(),
            metrics,
        }
    }

    pub async fn get_or_read<F, Fut>(
        &self,
        key: String,
        read: F,
    ) -> Result<CachedSource, StorageError>
    where
        F: FnOnce() -> Fut,
        Fut: Future<Output = Result<CachedSource, StorageError>>,
    {
        if let Some(hit) = self.cached.get(&key) {
            self.metrics.source_cache_hits.inc();
            return Ok(hit);
        }
        let flight = Arc::clone(self.in_flight.lock().entry(key.clone()).or_default());
        let _landing = Landing {
            in_flight: &self.in_flight,
            key: &key,
            flight: &flight,
        };
        let mut led = false;
        let source = flight
            .get_or_try_init(|| {
                led = true;
                self.metrics.source_cache_misses.inc();
                async {
                    let source = read().await?;
                    if !self.cached.put(key.clone(), source.clone()) {
                        self.metrics.source_cache_insert_rejected.inc();
                    }
                    Ok::<_, StorageError>(source)
                }
            })
            .await?
            .clone();
        if !led {
            self.metrics.source_cache_coalesced.inc();
        }
        Ok(source)
    }
}
