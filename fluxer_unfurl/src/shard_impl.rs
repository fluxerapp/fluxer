// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::activity_pub::signature::{self, HostKey, RequestSigner};
use crate::allowed_hosts::AllowedHosts;
use crate::cache_policy::{
    UnfurlEntryExpiry, default_empty_entry_lifetime, provider_capability, unfurl_cache_key,
};
use crate::embed_normalizer::normalize_embeds;
use crate::host_rewrites::{self, HostRewrites};
use crate::http_fetch;
use crate::media_proxy::MediaProxyClient;
use crate::resolvers::{self, ResolveContext, ResolverResult};
use crate::types::{NsfwMode, UnfurlRequest, UnfurlResponse, UnfurlResult};
use anyhow::{Context, anyhow};
use fluxer_common::config::EnvMap;
use fluxer_common::media_keys::KeyRing;
use fluxer_svc::shard::ShardService;
use moka::future::Cache;
use ring::signature::RsaKeyPair;
use std::sync::Arc;
use std::time::Duration;
use url::Url;

const L2_MAX_ENTRIES: u64 = 50_000;

pub struct UnfurlShard {
    cache: Cache<String, Arc<UnfurlResult>>,
    lifetime: Duration,
    http_client: reqwest::Client,
    resolvers: Vec<Box<dyn crate::resolvers::Resolver>>,
    media_proxy: MediaProxyClient,
    self_hosted: bool,
    hosted_media_base: Option<String>,
    youtube_api_key: Option<String>,
    klipy_api_key: Option<String>,
    activity_pub_key: Option<Arc<RsaKeyPair>>,
    activity_pub_host_key: Option<HostKey>,
    host_rewrites: HostRewrites,
    allowed_hosts: AllowedHosts,
}

pub struct ShardConfig {
    media_proxy_endpoint: String,
    media_proxy_internal_key: String,
    media_proxy_url_signing_key: String,
    media_proxy_public_endpoint: Option<String>,
    self_hosted: bool,
    hosted_media_base: Option<String>,
    youtube_api_key: Option<String>,
    klipy_api_key: Option<String>,
    activity_pub_key: Option<Arc<RsaKeyPair>>,
    activity_pub_host_key: Option<HostKey>,
    allowed_hosts: AllowedHosts,
}

impl ShardConfig {
    pub fn from_env(env: &EnvMap) -> anyhow::Result<Self> {
        let Some(media_proxy_endpoint) = env.value("FLUXER_MEDIA_PROXY_ENDPOINT") else {
            anyhow::bail!("unfurl shard requires FLUXER_MEDIA_PROXY_ENDPOINT");
        };
        let media_proxy_internal_key = KeyRing::internal(env)?.signing_secret().to_owned();
        let media_proxy_url_signing_key = KeyRing::url_signing(env)?.signing_secret().to_owned();
        let media_proxy_public_endpoint = env
            .get("FLUXER_MEDIA_PROXY_PUBLIC_ENDPOINT")
            .map(|endpoint| env.normalize_public_endpoint(endpoint))
            .transpose()?;
        let activity_pub_key = env
            .get("FLUXER_ACTIVITYPUB_SIGNING_KEY_BASE64")
            .map(|encoded| {
                signature::parse_signing_key(encoded)
                    .map(Arc::new)
                    .map_err(|err| anyhow!("invalid FLUXER_ACTIVITYPUB_SIGNING_KEY_BASE64: {err}"))
            })
            .transpose()?;
        let activity_pub_host_key = match (
            env.value("FLUXER_ACTIVITYPUB_HOST_KEY_ID"),
            env.get("FLUXER_ACTIVITYPUB_HOST_SIGNING_KEY_BASE64"),
        ) {
            (Some(key_id), Some(encoded)) => Some(
                signature::parse_signing_key(encoded)
                    .and_then(|key| HostKey::new(key, key_id))
                    .map_err(|err| anyhow!("invalid ActivityPub host key: {err}"))?,
            ),
            (None, None) => None,
            _ => anyhow::bail!(
                "FLUXER_ACTIVITYPUB_HOST_KEY_ID and FLUXER_ACTIVITYPUB_HOST_SIGNING_KEY_BASE64 must be set together"
            ),
        };
        Ok(Self {
            media_proxy_endpoint,
            media_proxy_internal_key,
            media_proxy_url_signing_key,
            media_proxy_public_endpoint,
            self_hosted: env.read_bool("FLUXER_SELF_HOSTED", false),
            hosted_media_base: env
                .value("FLUXER_HOSTED_MEDIA_BASE_URL")
                .map(|base| base.trim_end_matches('/').to_owned())
                .filter(|base| !base.is_empty()),
            youtube_api_key: env
                .value("FLUXER_YOUTUBE_API_KEY")
                .or_else(|| env.value("YOUTUBE_API_KEY")),
            klipy_api_key: env
                .value("FLUXER_KLIPY_API_KEY")
                .or_else(|| env.value("KLIPY_API_KEY")),
            activity_pub_key,
            activity_pub_host_key,
            allowed_hosts: AllowedHosts::from_env(env)?,
        })
    }
}

impl UnfurlShard {
    pub fn new(
        lifetime: Duration,
        config: ShardConfig,
        host_rewrites: HostRewrites,
    ) -> anyhow::Result<Self> {
        let http_client =
            fluxer_common::public_dns::restrict_to_public(base_http_client_builder(), &[])
                .build()
                .context("failed to build external HTTP client")?;
        let media_proxy_http_client = base_http_client_builder()
            .build()
            .context("failed to build internal HTTP client")?;

        let resolvers = resolvers::build_resolver_chain();

        tracing::info!(
            endpoint = %config.media_proxy_endpoint,
            public_endpoint = ?config.media_proxy_public_endpoint,
            "media proxy client enabled"
        );
        let media_proxy = MediaProxyClient::new_with_public_endpoint(
            &config.media_proxy_endpoint,
            &config.media_proxy_internal_key,
            &config.media_proxy_url_signing_key,
            config.media_proxy_public_endpoint.as_deref(),
            media_proxy_http_client,
        );
        if config.activity_pub_key.is_some() {
            tracing::info!("ActivityPub request signing enabled");
        }
        if config.activity_pub_host_key.is_some() {
            tracing::info!("ActivityPub host key enabled");
        }

        Ok(Self {
            cache: build_l2_cache(lifetime, default_empty_entry_lifetime()),
            lifetime,
            http_client,
            resolvers,
            media_proxy,
            self_hosted: config.self_hosted,
            hosted_media_base: config.hosted_media_base,
            youtube_api_key: config.youtube_api_key,
            klipy_api_key: config.klipy_api_key,
            activity_pub_key: config.activity_pub_key,
            activity_pub_host_key: config.activity_pub_host_key,
            host_rewrites,
            allowed_hosts: config.allowed_hosts,
        })
    }

    async fn resolve_url(
        &self,
        url_str: &str,
        nsfw_mode: NsfwMode,
        youtube_api_key: Option<&str>,
        klipy_api_key: Option<&str>,
        activity_pub_key_id: Option<&str>,
    ) -> anyhow::Result<UnfurlResult> {
        let posted = Url::parse(url_str)?;

        if self.media_proxy.is_own_url(posted.as_str()) {
            return Ok(self.resolve_own_media(&posted, nsfw_mode).await);
        }

        if !self.allowed_hosts.allows(&posted) {
            return Ok(UnfurlResult {
                embeds: Vec::new(),
                cache_ttl_seconds: None,
            });
        }

        let rewritten = self.host_rewrites.rewrite(&posted);
        let parsed = rewritten.clone().unwrap_or_else(|| posted.clone());
        let (fetch_url, matched_resolver_idx) = self.find_transform(&parsed);

        let allowed_hosts = self.allowed_hosts.with_start(&fetch_url);
        let ctx = ResolveContext {
            url: fetch_url.clone(),
            original_url: parsed.clone(),
            http_client: self.http_client.clone(),
            nsfw_mode,
            media_proxy: &self.media_proxy,
            allowed_hosts: &allowed_hosts,
            self_hosted: self.self_hosted,
            hosted_media_base: self.hosted_media_base.clone(),
            youtube_api_key: youtube_api_key
                .map(str::to_owned)
                .or_else(|| self.youtube_api_key.clone()),
            klipy_api_key: klipy_api_key
                .map(str::to_owned)
                .or_else(|| self.klipy_api_key.clone()),
            activity_pub_signer: self.activity_pub_key.clone().zip(activity_pub_key_id).map(
                |(key, key_id)| {
                    RequestSigner::new(key, key_id.to_owned(), self.activity_pub_host_key.clone())
                },
            ),
        };

        let mut lifetime = self.lifetime;
        if let Some(idx) = matched_resolver_idx {
            match self.resolvers[idx].resolve(&ctx).await {
                Ok(result) if !result.embeds.is_empty() => {
                    return Ok(self.finalize_posted(result, rewritten.as_ref(), &posted, lifetime));
                }
                Ok(_) => {}
                Err(err) => {
                    lifetime = default_empty_entry_lifetime();
                    tracing::warn!(
                        error = format!("{err:#}"),
                        url = %ctx.url,
                        "transformed unfurl resolver failed"
                    );
                }
            }
        }

        for (i, resolver) in self.resolvers.iter().enumerate() {
            if Some(i) == matched_resolver_idx {
                continue;
            }
            if resolver.matches(&fetch_url) {
                match resolver.resolve(&ctx).await {
                    Ok(result) if !result.embeds.is_empty() => {
                        return Ok(self.finalize_posted(
                            result,
                            rewritten.as_ref(),
                            &posted,
                            lifetime,
                        ));
                    }
                    Ok(_) => {}
                    Err(err) => {
                        lifetime = default_empty_entry_lifetime();
                        tracing::warn!(
                            error = format!("{err:#}"),
                            url = %ctx.url,
                            "unfurl resolver failed"
                        );
                    }
                }
            }
        }

        Ok(UnfurlResult {
            embeds: Vec::new(),
            cache_ttl_seconds: None,
        })
    }

    async fn resolve_own_media(&self, url: &Url, nsfw_mode: NsfwMode) -> UnfurlResult {
        match resolvers::media::build_own_media_embed(&self.media_proxy, url, nsfw_mode).await {
            Ok(Some(embed)) => self.finalize_result(
                ResolverResult {
                    embeds: vec![embed],
                },
                self.lifetime,
            ),
            Ok(None) => UnfurlResult {
                embeds: Vec::new(),
                cache_ttl_seconds: None,
            },
            Err(err) => {
                tracing::warn!(error = %err, url = %url, "own media unfurl failed");
                UnfurlResult {
                    embeds: Vec::new(),
                    cache_ttl_seconds: None,
                }
            }
        }
    }

    fn find_transform(&self, url: &Url) -> (Url, Option<usize>) {
        for (i, resolver) in self.resolvers.iter().enumerate() {
            if let Some(transformed) = resolver.transform_url(url) {
                return (transformed, Some(i));
            }
        }
        (url.clone(), None)
    }

    fn finalize_posted(
        &self,
        mut result: ResolverResult,
        rewritten: Option<&Url>,
        posted: &Url,
        lifetime: Duration,
    ) -> UnfurlResult {
        if let Some(rewritten) = rewritten {
            host_rewrites::restore_posted_links(&mut result.embeds, rewritten, posted);
        }
        self.finalize_result(result, lifetime)
    }

    fn finalize_result(&self, result: ResolverResult, lifetime: Duration) -> UnfurlResult {
        UnfurlResult {
            embeds: normalize_embeds(result.embeds, &self.media_proxy),
            cache_ttl_seconds: Some(lifetime.as_secs()),
        }
    }
}

fn build_l2_cache(
    lifetime: Duration,
    empty_entry_lifetime: Duration,
) -> Cache<String, Arc<UnfurlResult>> {
    Cache::builder()
        .max_capacity(L2_MAX_ENTRIES)
        .time_to_live(lifetime)
        .expire_after(UnfurlEntryExpiry::new(empty_entry_lifetime))
        .build()
}

fn base_http_client_builder() -> reqwest::ClientBuilder {
    reqwest::Client::builder()
        .user_agent(fluxer_common::bot_user_agent::bot_user_agent())
        .timeout(Duration::from_secs(10))
        .redirect(reqwest::redirect::Policy::none())
        .no_gzip()
        .no_brotli()
        .no_deflate()
        .no_zstd()
        .http1_only()
}

impl ShardService for UnfurlShard {
    type Request = UnfurlRequest;
    type Response = UnfurlResponse;

    fn service_name(&self) -> &str {
        "unfurl"
    }

    fn render_prometheus_metrics(&self, output: &mut String) {
        let _ = http_fetch::EXTERNAL_FETCHES.render(output, "fluxer_unfurl_external_fetches_total");
    }

    async fn handle(&self, request: UnfurlRequest) -> anyhow::Result<UnfurlResponse> {
        match request {
            UnfurlRequest::Unfurl {
                ref url,
                nsfw_mode,
                bypass_cache,
                cache_only,
                ref youtube_api_key,
                ref klipy_api_key,
                ref activity_pub_key_id,
            } => {
                let nsfw = nsfw_mode.unwrap_or_default();
                let cache_key = unfurl_cache_key(
                    &self.host_rewrites.cache_url(url),
                    nsfw,
                    provider_capability(youtube_api_key.is_some(), klipy_api_key.is_some()),
                );

                if !bypass_cache && let Some(cached) = self.cache.get(&cache_key).await {
                    return Ok(UnfurlResponse::Resolved(cached));
                }
                if cache_only {
                    return Ok(UnfurlResponse::Resolved(Arc::new(UnfurlResult {
                        embeds: Vec::new(),
                        cache_ttl_seconds: None,
                    })));
                }

                let result = match self
                    .resolve_url(
                        url,
                        nsfw,
                        youtube_api_key.as_deref(),
                        klipy_api_key.as_deref(),
                        activity_pub_key_id.as_deref(),
                    )
                    .await
                {
                    Ok(r) => Arc::new(r),
                    Err(err) => {
                        tracing::warn!(error = %err, url = %url, "failed to resolve URL");
                        return Ok(UnfurlResponse::Failed {
                            message: err.to_string(),
                        });
                    }
                };

                self.cache.insert(cache_key, result.clone()).await;
                Ok(UnfurlResponse::Resolved(result))
            }
            UnfurlRequest::VerifyDomain { domain, token } => {
                match crate::domain_verification::verify_domain(&self.http_client, &domain, &token)
                    .await
                {
                    Ok(verified) => Ok(UnfurlResponse::Verified(verified)),
                    Err(err) => Ok(UnfurlResponse::Failed {
                        message: err.to_string(),
                    }),
                }
            }
            UnfurlRequest::Fetch {
                method,
                url,
                headers,
                body,
            } => {
                match crate::external_fetch::fetch(&self.http_client, &method, &url, &headers, body)
                    .await
                {
                    Ok(response) => Ok(UnfurlResponse::Fetched(response)),
                    Err(err) => Ok(UnfurlResponse::Failed {
                        message: err.to_string(),
                    }),
                }
            }
            UnfurlRequest::ResolveTxt { name } => {
                if let Err(err) = crate::dns_txt::validate_record_name(&name) {
                    return Ok(UnfurlResponse::Failed {
                        message: err.to_string(),
                    });
                }
                let records = crate::dns_txt::first_answer(&name, |records| !records.is_empty())
                    .await
                    .unwrap_or_default();
                Ok(UnfurlResponse::Txt(records))
            }
            UnfurlRequest::ActivityPubKey => Ok(UnfurlResponse::ActivityPubKey(
                self.activity_pub_key
                    .as_deref()
                    .map(signature::public_key_base64),
            )),
        }
    }
}
