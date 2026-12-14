// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod bluesky;
pub(crate) mod default_helpers;
pub mod default_resolver;
pub mod fxtwitter;
pub mod hacker_news;
pub mod klipy;
pub mod media;
pub mod tenor;
pub mod wikipedia;
pub mod xkcd;
pub mod youtube;

use crate::activity_pub::fetcher::ActivityPubClient;
use crate::activity_pub::signature::RequestSigner;
use crate::allowed_hosts::AllowedHosts;
use crate::media_proxy::MediaProxyClient;
use crate::types::{MessageEmbed, NsfwMode};
use std::future::Future;
use std::pin::Pin;
use url::Url;

pub struct ResolveContext<'mp> {
    pub url: Url,
    pub original_url: Url,
    pub http_client: reqwest::Client,
    pub nsfw_mode: NsfwMode,
    pub media_proxy: &'mp MediaProxyClient,
    pub allowed_hosts: &'mp AllowedHosts,
    pub self_hosted: bool,
    pub hosted_media_base: Option<String>,
    pub youtube_api_key: Option<String>,
    pub klipy_api_key: Option<String>,
    pub activity_pub_signer: Option<RequestSigner>,
}

impl ResolveContext<'_> {
    pub fn activity_pub_client(&self) -> ActivityPubClient<'_> {
        ActivityPubClient {
            http: &self.http_client,
            signer: self.activity_pub_signer.as_ref(),
            allowed_hosts: self.allowed_hosts,
        }
    }
}

pub struct ResolverResult {
    pub embeds: Vec<MessageEmbed>,
}

pub trait Resolver: Send + Sync {
    fn matches(&self, url: &Url) -> bool;

    fn transform_url(&self, _url: &Url) -> Option<Url> {
        None
    }

    fn resolve<'a>(
        &'a self,
        ctx: &'a ResolveContext<'_>,
    ) -> Pin<Box<dyn Future<Output = anyhow::Result<ResolverResult>> + Send + 'a>>;
}

pub fn build_resolver_chain() -> Vec<Box<dyn Resolver>> {
    vec![
        Box::new(hacker_news::HackerNewsResolver),
        Box::new(klipy::KlipyResolver),
        Box::new(tenor::TenorResolver),
        Box::new(xkcd::XkcdResolver),
        Box::new(youtube::YouTubeResolver),
        Box::new(wikipedia::WikipediaResolver),
        Box::new(bluesky::BlueskyResolver),
        Box::new(fxtwitter::FxTwitterResolver),
        Box::new(default_resolver::DefaultResolver),
    ]
}
