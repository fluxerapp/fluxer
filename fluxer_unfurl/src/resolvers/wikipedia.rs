// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{ResolveContext, Resolver, ResolverResult};
use crate::http_fetch;
use crate::media_proxy::MediaProxyClient;
use crate::text_limits;
use crate::types::{EmbedMedia, MessageEmbed};
use serde::Deserialize;
use std::future::Future;
use std::pin::Pin;
use std::time::Duration;
use url::Url;

const SUPPORTED_LANGS: &[&str] = &["en", "de", "fr", "es", "it", "ja", "ru", "zh"];

pub struct WikipediaResolver;

#[derive(Debug, Deserialize)]
struct WikiSummary {
    title: Option<String>,
    extract: Option<String>,
    thumbnail: Option<WikiImage>,
    originalimage: Option<WikiImage>,
}

#[derive(Debug, Deserialize)]
struct WikiImage {
    source: String,
    width: Option<u32>,
    height: Option<u32>,
}

impl Resolver for WikipediaResolver {
    fn matches(&self, url: &Url) -> bool {
        let host = match url.host_str() {
            Some(h) => h.to_ascii_lowercase(),
            None => return false,
        };

        url.path().starts_with("/wiki/") && is_wikipedia_host(&host)
    }

    fn resolve<'a>(
        &'a self,
        ctx: &'a ResolveContext<'_>,
    ) -> Pin<Box<dyn Future<Output = anyhow::Result<ResolverResult>> + Send + 'a>> {
        Box::pin(async move {
            let host = ctx
                .url
                .host_str()
                .ok_or_else(|| anyhow::anyhow!("no host"))?
                .to_ascii_lowercase();

            let lang = extract_language(&host);
            let raw_title = ctx.url.path().strip_prefix("/wiki/").unwrap_or_default();

            if raw_title.is_empty() {
                return Ok(ResolverResult { embeds: vec![] });
            }
            let title = urlencoding::decode(raw_title)
                .map(|title| title.into_owned())
                .unwrap_or_else(|_| raw_title.to_owned());
            let encoded_title = urlencoding::encode(&title);

            let api_url = format!(
                "https://{lang}.wikipedia.org/api/rest_v1/page/summary/{}",
                encoded_title
            );

            let Some(body) = http_fetch::fetch_api_body(
                &ctx.http_client,
                &api_url,
                256 * 1024,
                Duration::from_secs(5),
            )
            .await?
            else {
                return Ok(ResolverResult { embeds: vec![] });
            };

            let summary: WikiSummary = serde_json::from_slice(&body)?;
            let nsfw_str = MediaProxyClient::nsfw_mode_str(ctx.nsfw_mode);
            let Ok(image) = article_image(ctx, &summary, nsfw_str).await else {
                return Ok(ResolverResult { embeds: vec![] });
            };

            let mut embed = MessageEmbed::new("article");
            embed.url = Some(ctx.url.to_string());

            if let Some(ref t) = summary.title {
                embed.title = Some(parse_text(t, text_limits::TITLE_MAX));
            }
            if let Some(ref e) = summary.extract {
                embed.description = Some(parse_text(e, 350));
            }

            embed.thumbnail = image;

            Ok(ResolverResult {
                embeds: vec![embed],
            })
        })
    }
}

async fn article_image(
    ctx: &ResolveContext<'_>,
    summary: &WikiSummary,
    nsfw_mode: &str,
) -> anyhow::Result<Option<EmbedMedia>> {
    let mut last_error = None;
    for image in [summary.originalimage.as_ref(), summary.thumbnail.as_ref()]
        .into_iter()
        .flatten()
    {
        match ctx.media_proxy.get_metadata(&image.source, nsfw_mode).await {
            Ok(meta) => {
                return Ok(Some(meta.to_embed_media_sized(
                    &image.source,
                    image.width,
                    image.height,
                )));
            }
            Err(err) => {
                tracing::warn!(error = %err, url = %image.source, "failed to enrich Wikipedia image metadata");
                last_error = Some(err);
            }
        }
    }
    last_error.map_or(Ok(None), Err)
}

fn is_wikipedia_host(host: &str) -> bool {
    host == "wikipedia.org"
        || host == "www.wikipedia.org"
        || SUPPORTED_LANGS
            .iter()
            .any(|lang| host == format!("{lang}.wikipedia.org"))
}

fn extract_language(host: &str) -> &str {
    let subdomain = host.split('.').next().unwrap_or("en");
    if SUPPORTED_LANGS.contains(&subdomain) {
        subdomain
    } else {
        "en"
    }
}

use super::default_helpers::parse_text;
