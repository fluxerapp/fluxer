// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{
    ExternalFetchError,
    byte_range::{ExternalPartial, ExternalRangeSelection, validate_external_partial},
    fetch::{
        ExternalBufferRequest, ExternalUpstream, bounded_single_visible_header,
        buffer_external_response, send_external_request, validated_content_length,
    },
    fetch_external,
};
use crate::{
    byte_budget::BudgetedBytes,
    constants, metrics, mime,
    public_net_policy::external_url_for_log,
    request_log::{self, Stage},
    server::state::AppState,
};
use axum::http::{Method, StatusCode, header};
use bytes::Bytes;
use memmap2::MmapOptions;
use sha2::{Digest, Sha256};
use tracing::warn;

const PROBE_HEAD_BYTES: usize = 16 * 1024 * 1024;
const PROBE_TAIL_BYTES: usize = 8 * 1024 * 1024;

pub(in crate::server) struct ProbedExternal {
    pub(in crate::server) url: String,
    pub(in crate::server) data: Bytes,
    pub(in crate::server) content_hash: Option<String>,
}

enum RangeFetch {
    Partial {
        url: String,
        data: BudgetedBytes,
        total: Option<usize>,
    },
    Complete {
        url: String,
        response: reqwest::Response,
        declared_length: Option<u64>,
    },
}

pub(in crate::server) async fn fetch_external_probe(
    app: &AppState,
    url: &str,
) -> Result<ProbedExternal, ExternalFetchError> {
    let start_ms = metrics::now_ms();
    let result = probe_external(app, url).await;
    request_log::record_stage(Stage::Fetch, (metrics::now_ms() - start_ms).max(0) as u64);
    result
}

async fn probe_external(app: &AppState, url: &str) -> Result<ProbedExternal, ExternalFetchError> {
    let head_range = ExternalRangeSelection::Bounded {
        start: 0,
        end: PROBE_HEAD_BYTES - 1,
    };
    let (head_url, head, total) = match fetch_range(app, url, head_range, PROBE_HEAD_BYTES).await? {
        RangeFetch::Partial { url, data, total } => (url, data, total),
        RangeFetch::Complete {
            url,
            response,
            declared_length,
        } => {
            let data = buffer(
                app,
                &url,
                response,
                declared_length,
                constants::MAX_MEDIA_PROXY_BYTES,
            )
            .await?;
            return Ok(ProbedExternal {
                url,
                data: Bytes::from_owner(data),
                content_hash: None,
            });
        }
    };
    let Some(total) = total.filter(|total| *total > head.len()) else {
        return Ok(ProbedExternal {
            url: head_url,
            data: Bytes::from_owner(head),
            content_hash: None,
        });
    };
    let sniffed = mime::sniff(head.as_bytes()).mime;
    if !matches!(
        mime::category(sniffed),
        Some(mime::Category::Video | mime::Category::Audio)
    ) {
        drop(head);
        let (url, data) = fetch_external(app, &head_url).await?;
        return Ok(ProbedExternal {
            url,
            data: Bytes::from_owner(data),
            content_hash: None,
        });
    }
    if total > constants::MAX_EXTERNAL_STREAM_BYTES {
        warn!(url = %external_url_for_log(&head_url), total, "external media too large to probe");
        return Err(ExternalFetchError::PayloadTooLarge);
    }
    let tail_start = total.saturating_sub(PROBE_TAIL_BYTES).max(head.len());
    let tail_range = ExternalRangeSelection::Bounded {
        start: tail_start,
        end: total - 1,
    };
    let tail = match fetch_range(app, &head_url, tail_range, PROBE_TAIL_BYTES).await {
        Ok(RangeFetch::Partial { data, .. }) if tail_start + data.len() == total => Some(data),
        _ => None,
    };
    let content_hash = probe_content_hash(head.as_bytes(), tail.as_ref(), total);
    let data = tokio::task::spawn_blocking(move || {
        sparse_media(
            total,
            head.as_bytes(),
            tail.as_ref().map(|tail| (tail_start, &tail.as_bytes()[..])),
        )
    })
    .await
    .map_err(|_| ExternalFetchError::BufferAllocationFailed)??;
    Ok(ProbedExternal {
        url: head_url,
        data,
        content_hash: Some(content_hash),
    })
}

async fn fetch_range(
    app: &AppState,
    url: &str,
    range: ExternalRangeSelection<'_>,
    limit: usize,
) -> Result<RangeFetch, ExternalFetchError> {
    let ExternalUpstream { url, response } =
        send_external_request(app, url, Method::GET, Some(range)).await?;
    let declared_length = validated_content_length(response.headers());
    if response.status() != StatusCode::PARTIAL_CONTENT {
        return Ok(RangeFetch::Complete {
            url,
            response,
            declared_length,
        });
    }
    let content_range = bounded_single_visible_header(response.headers(), &header::CONTENT_RANGE);
    let Some(ExternalPartial::Validated {
        content_range,
        content_length,
    }) = validate_external_partial(Some(range), content_range, declared_length, limit)
    else {
        warn!(url = %external_url_for_log(&url), "invalid upstream partial response");
        app.metrics.external().fetch_failures.inc();
        return Err(ExternalFetchError::FetchFailed);
    };
    let data = buffer(app, &url, response, Some(content_length), limit).await?;
    Ok(RangeFetch::Partial {
        url,
        data,
        total: content_range.size,
    })
}

async fn buffer(
    app: &AppState,
    url: &str,
    response: reqwest::Response,
    content_length: Option<u64>,
    limit: usize,
) -> Result<BudgetedBytes, ExternalFetchError> {
    let external_metrics = app.metrics.external();
    buffer_external_response(ExternalBufferRequest {
        response,
        prefix: Bytes::new(),
        url,
        budget: app.media.external_buffer_bytes(),
        metrics: &external_metrics,
        content_length,
        limit,
    })
    .await
}

fn probe_content_hash(head: &[u8], tail: Option<&BudgetedBytes>, total: usize) -> String {
    let mut hasher = Sha256::new();
    hasher.update(head);
    if let Some(tail) = tail {
        hasher.update(tail.as_bytes());
    }
    hasher.update((total as u64).to_le_bytes());
    hex::encode(hasher.finalize())
}

fn sparse_media(
    total: usize,
    head: &[u8],
    tail: Option<(usize, &[u8])>,
) -> Result<Bytes, ExternalFetchError> {
    let mut map = MmapOptions::new()
        .len(total)
        .no_reserve_swap()
        .map_anon()
        .map_err(|_| ExternalFetchError::BufferAllocationFailed)?;
    map[..head.len()].copy_from_slice(head);
    if let Some((start, tail)) = tail {
        map[start..start + tail.len()].copy_from_slice(tail);
    }
    let map = map
        .make_read_only()
        .map_err(|_| ExternalFetchError::BufferAllocationFailed)?;
    Ok(Bytes::from_owner(map))
}
