// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::allowed_hosts::{ANY_HOST, AllowedHosts};
use crate::network_policy;
use anyhow::Context;
use fluxer_common::metrics::OutboundResults;
use reqwest::header::{HeaderMap, LOCATION};
use std::time::Duration;
use tokio::time::timeout;
use url::Url;

pub const DEFAULT_MAX_BYTES: usize = 8 * 1024 * 1024;

pub const DEFAULT_HTML_MAX_BYTES: usize = DEFAULT_MAX_BYTES;

pub const DEFAULT_TIMEOUT: Duration = Duration::from_secs(10);
pub const DEFAULT_MAX_REDIRECTS: usize = 5;

pub static EXTERNAL_FETCHES: OutboundResults = OutboundResults::new();

const API_ATTEMPTS: u32 = 2;
const API_RETRY_DELAY: Duration = Duration::from_millis(400);

pub struct FetchResult {
    pub bytes: Vec<u8>,
    pub headers: HeaderMap,
    pub status: u16,
}

pub struct FetchHead {
    pub content_type: Option<String>,
    pub final_url: String,
    pub status: u16,
}

pub struct FetchMaybeBodyResult {
    pub bytes: Option<Vec<u8>>,
    pub content_type: Option<String>,
    pub headers: HeaderMap,
    pub final_url: String,
    pub status: u16,
}

pub async fn fetch_url(
    client: &reqwest::Client,
    url: &str,
    allowed_hosts: &AllowedHosts,
    max_bytes: usize,
    request_timeout: Duration,
) -> anyhow::Result<FetchResult> {
    fetch_url_with_headers(
        client,
        url,
        allowed_hosts,
        |_| Ok(HeaderMap::new()),
        max_bytes,
        request_timeout,
    )
    .await
}

pub async fn fetch_api_body(
    client: &reqwest::Client,
    url: &str,
    max_bytes: usize,
    request_timeout: Duration,
) -> anyhow::Result<Option<Vec<u8>>> {
    let mut attempts = 0;
    loop {
        attempts += 1;
        let outcome = fetch_url(client, url, &ANY_HOST, max_bytes, request_timeout).await;
        let retryable = match &outcome {
            Ok(result) => is_transient_status(result.status),
            Err(_) => true,
        };
        if retryable && attempts < API_ATTEMPTS {
            tokio::time::sleep(API_RETRY_DELAY).await;
            continue;
        }
        let result =
            outcome.with_context(|| format!("API request failed after {attempts} attempts"))?;
        if result.status == 200 {
            return Ok(Some(result.bytes));
        }
        if retryable {
            anyhow::bail!(
                "API returned status {} after {attempts} attempts",
                result.status
            );
        }
        tracing::warn!(
            url,
            status = result.status,
            attempts,
            "API returned a non-success status"
        );
        return Ok(None);
    }
}

pub fn is_transient_status(status: u16) -> bool {
    status == 429 || (500..600).contains(&status)
}

pub async fn fetch_url_with_headers<H>(
    client: &reqwest::Client,
    url: &str,
    allowed_hosts: &AllowedHosts,
    request_headers: H,
    max_bytes: usize,
    request_timeout: Duration,
) -> anyhow::Result<FetchResult>
where
    H: Fn(&Url) -> anyhow::Result<HeaderMap>,
{
    let result = fetch_url_with_headers_maybe_body(
        client,
        url,
        allowed_hosts,
        request_headers,
        max_bytes,
        request_timeout,
        |_| true,
    )
    .await?;

    Ok(FetchResult {
        bytes: result.bytes.unwrap_or_default(),
        headers: result.headers,
        status: result.status,
    })
}

pub async fn fetch_url_maybe_body<F>(
    client: &reqwest::Client,
    url: &str,
    allowed_hosts: &AllowedHosts,
    max_bytes: usize,
    request_timeout: Duration,
    should_read_body: F,
) -> anyhow::Result<FetchMaybeBodyResult>
where
    F: Fn(&FetchHead) -> bool,
{
    fetch_url_with_headers_maybe_body(
        client,
        url,
        allowed_hosts,
        |_| Ok(HeaderMap::new()),
        max_bytes,
        request_timeout,
        should_read_body,
    )
    .await
}

pub async fn fetch_url_with_headers_maybe_body<H, F>(
    client: &reqwest::Client,
    url: &str,
    allowed_hosts: &AllowedHosts,
    request_headers: H,
    max_bytes: usize,
    request_timeout: Duration,
    should_read_body: F,
) -> anyhow::Result<FetchMaybeBodyResult>
where
    H: Fn(&Url) -> anyhow::Result<HeaderMap>,
    F: Fn(&FetchHead) -> bool,
{
    let mut current_url = network_policy::parse_url(url)?;
    let mut visited: Vec<String> = Vec::new();
    for redirects in 0..=DEFAULT_MAX_REDIRECTS {
        let current_str = current_url.as_str().to_owned();
        if visited.contains(&current_str) {
            return Err(anyhow::anyhow!("redirect loop detected"));
        }
        visited.push(current_str);
        if !allowed_hosts.allows(&current_url) {
            return Err(anyhow::anyhow!("not an allowed link preview host"));
        }
        network_policy::validate_url(&current_url).await?;
        let hop_headers = request_headers(&current_url)?;
        let resp = timeout(
            request_timeout,
            client.get(current_url.clone()).headers(hop_headers).send(),
        )
        .await
        .map_err(|_| anyhow::anyhow!("request timed out"))
        .and_then(|sent| sent.map_err(|err| anyhow::Error::from(err.without_url())))
        .inspect_err(|_| EXTERNAL_FETCHES.record_error())?;
        EXTERNAL_FETCHES.record_status(resp.status().as_u16());

        let status = resp.status();
        let headers = resp.headers().clone();
        if status.is_redirection() {
            if redirects == DEFAULT_MAX_REDIRECTS {
                return Err(anyhow::anyhow!("too many redirects"));
            }
            let location = headers
                .get(LOCATION)
                .ok_or_else(|| anyhow::anyhow!("redirect missing Location header"))?
                .to_str()
                .map_err(|_| anyhow::anyhow!("redirect Location header is not valid ASCII"))?;
            current_url = network_policy::resolve_redirect(&current_url, location)?;
            continue;
        }

        let final_url = resp.url().to_string();
        let content_type = headers
            .get(reqwest::header::CONTENT_TYPE)
            .and_then(|v| v.to_str().ok())
            .map(|ct| ct.split(';').next().unwrap_or(ct).trim().to_owned());

        let head = FetchHead {
            content_type: content_type.clone(),
            final_url: final_url.clone(),
            status: status.as_u16(),
        };
        if !should_read_body(&head) {
            return Ok(FetchMaybeBodyResult {
                bytes: None,
                content_type,
                headers,
                final_url,
                status: status.as_u16(),
            });
        }

        if let Some(len) = resp.content_length()
            && len > max_bytes as u64
        {
            return Err(anyhow::anyhow!(
                "response body too large: {len} > {max_bytes}"
            ));
        }

        let bytes_result = timeout(request_timeout, read_body(resp, max_bytes))
            .await
            .map_err(|_| anyhow::anyhow!("body read timed out"))??;

        return Ok(FetchMaybeBodyResult {
            bytes: Some(bytes_result),
            content_type,
            headers,
            final_url,
            status: status.as_u16(),
        });
    }
    Err(anyhow::anyhow!("too many redirects"))
}

pub async fn read_body(resp: reqwest::Response, max_bytes: usize) -> anyhow::Result<Vec<u8>> {
    let mut buf = Vec::with_capacity(max_bytes.min(64 * 1024));
    let mut stream = resp;

    while let Some(chunk) = stream.chunk().await.map_err(reqwest::Error::without_url)? {
        let next_len = buf
            .len()
            .checked_add(chunk.len())
            .ok_or_else(|| anyhow::anyhow!("response body exceeds size limit"))?;
        if next_len > max_bytes {
            return Err(anyhow::anyhow!(
                "response body exceeds size limit of {max_bytes} bytes"
            ));
        }
        buf.extend_from_slice(&chunk);
    }

    Ok(buf)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::allowed_hosts::ANY_HOST;

    #[tokio::test]
    async fn rejects_blocked_ip_literal_before_fetch() {
        let client = reqwest::Client::builder()
            .redirect(reqwest::redirect::Policy::none())
            .build()
            .unwrap();
        let result = fetch_url(
            &client,
            "http://127.0.0.1/",
            &ANY_HOST,
            DEFAULT_MAX_BYTES,
            Duration::from_secs(1),
        )
        .await;
        assert!(result.is_err());
    }

    #[tokio::test]
    async fn rejects_private_ip_ranges() {
        let client = reqwest::Client::builder()
            .redirect(reqwest::redirect::Policy::none())
            .build()
            .unwrap();
        for url in [
            "http://10.0.0.1/",
            "http://192.168.1.1/",
            "http://172.16.0.1/",
            "http://[::1]/",
        ] {
            assert!(
                fetch_url(
                    &client,
                    url,
                    &ANY_HOST,
                    DEFAULT_MAX_BYTES,
                    Duration::from_secs(1)
                )
                .await
                .is_err(),
                "should reject {url}"
            );
        }
    }
}
