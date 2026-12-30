// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod attachment_signature;
pub mod cache;
pub mod external;
pub mod http_client;
pub mod nsfw;
pub mod relay;
mod rendering;
pub mod request;
pub mod storage;
pub mod transform;

use self::{
    attachment_signature::AttachmentSignatureMetrics,
    cache::{CoalescerMetrics, SourceCacheMetrics, TransformCacheMetrics},
    external::ExternalMetrics,
    http_client::HTTPClientMetrics,
    nsfw::NSFWMetrics,
    relay::RelayMetrics,
    rendering::render_metrics,
    request::RequestMetrics,
    storage::StorageMetrics,
    transform::{NativeTransformMetrics, TransformMetrics},
};
use std::sync::Arc;
use std::time::Duration;

pub fn duration_millis(duration: Duration) -> u64 {
    u64::try_from(duration.as_millis()).unwrap_or(u64::MAX)
}

pub struct Metrics {
    request: Arc<RequestMetrics>,
    transform: Arc<TransformMetrics>,
    native_transform: Arc<NativeTransformMetrics>,
    coalescer: Arc<CoalescerMetrics>,
    transform_cache: Arc<TransformCacheMetrics>,
    source_cache: Arc<SourceCacheMetrics>,
    storage: Arc<StorageMetrics>,
    nsfw: Arc<NSFWMetrics>,
    external: Arc<ExternalMetrics>,
    relay: Arc<RelayMetrics>,
    http_client: Arc<HTTPClientMetrics>,
    attachment_signature: Arc<AttachmentSignatureMetrics>,
    start_ms: i64,
}

impl Metrics {
    pub fn new() -> Self {
        Self {
            request: Arc::new(RequestMetrics::new()),
            transform: Arc::new(TransformMetrics::default()),
            native_transform: Arc::new(NativeTransformMetrics::new()),
            coalescer: Arc::new(CoalescerMetrics::default()),
            transform_cache: Arc::new(TransformCacheMetrics::default()),
            source_cache: Arc::new(SourceCacheMetrics::default()),
            storage: Arc::new(StorageMetrics::default()),
            nsfw: Arc::new(NSFWMetrics::default()),
            external: Arc::new(ExternalMetrics::default()),
            relay: Arc::new(RelayMetrics::default()),
            http_client: Arc::new(HTTPClientMetrics::default()),
            attachment_signature: Arc::new(AttachmentSignatureMetrics::new()),
            start_ms: now_ms(),
        }
    }

    pub fn request(&self) -> Arc<RequestMetrics> {
        Arc::clone(&self.request)
    }

    pub fn transform(&self) -> Arc<TransformMetrics> {
        Arc::clone(&self.transform)
    }

    pub fn native_transform(&self) -> Arc<NativeTransformMetrics> {
        Arc::clone(&self.native_transform)
    }

    pub fn coalescer(&self) -> Arc<CoalescerMetrics> {
        Arc::clone(&self.coalescer)
    }

    pub fn transform_cache(&self) -> Arc<TransformCacheMetrics> {
        Arc::clone(&self.transform_cache)
    }

    pub fn source_cache(&self) -> Arc<SourceCacheMetrics> {
        Arc::clone(&self.source_cache)
    }

    pub fn storage(&self) -> Arc<StorageMetrics> {
        Arc::clone(&self.storage)
    }

    pub fn nsfw(&self) -> Arc<NSFWMetrics> {
        Arc::clone(&self.nsfw)
    }

    pub fn external(&self) -> Arc<ExternalMetrics> {
        Arc::clone(&self.external)
    }

    pub fn relay(&self) -> Arc<RelayMetrics> {
        Arc::clone(&self.relay)
    }

    pub fn http_client(&self) -> Arc<HTTPClientMetrics> {
        Arc::clone(&self.http_client)
    }

    pub fn attachment_signature(&self) -> Arc<AttachmentSignatureMetrics> {
        Arc::clone(&self.attachment_signature)
    }

    pub fn render(&self) -> String {
        let mut out = String::new();
        render_metrics(&mut out, self)
            .expect("writing media proxy metrics to a String cannot fail");
        out
    }
}

impl Default for Metrics {
    fn default() -> Self {
        Self::new()
    }
}

pub use fluxer_common::metrics::now_ms;

#[derive(Debug, Default)]
pub struct Counter(std::sync::atomic::AtomicU64);
impl Counter {
    pub fn inc(&self) {
        self.0.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    }
    pub fn get(&self) -> u64 {
        self.0.load(std::sync::atomic::Ordering::Relaxed)
    }
}
