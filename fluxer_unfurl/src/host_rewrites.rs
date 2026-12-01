// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::types::MessageEmbed;
use anyhow::{bail, ensure};
use fluxer_common::config::EnvMap;
use std::borrow::Cow;
use url::Url;

pub const HOST_REWRITES_ENV: &str = "FLUXER_UNFURL_HOST_REWRITES";

#[derive(Debug, Clone, Default)]
pub struct HostRewrites {
    rules: Vec<(String, String)>,
}

impl HostRewrites {
    pub fn from_env(env: &EnvMap) -> anyhow::Result<Self> {
        let rewrites = match env.get(HOST_REWRITES_ENV) {
            Some(value) => Self::parse(value)
                .map_err(|err| anyhow::anyhow!("invalid {HOST_REWRITES_ENV}: {err}"))?,
            None => Self::default(),
        };
        if !rewrites.rules.is_empty() {
            tracing::info!(rules = ?rewrites.rules, "link preview host rewrites enabled");
        }
        Ok(rewrites)
    }

    fn parse(value: &str) -> anyhow::Result<Self> {
        let mut rules: Vec<(String, String)> = Vec::new();
        for entry in value.split(',').map(str::trim).filter(|e| !e.is_empty()) {
            let Some((from, to)) = entry.split_once('=') else {
                bail!("`{entry}` is not in the form host=host");
            };
            let from = normalize_host(from)?;
            let to = normalize_host(to)?;
            ensure!(from != to, "`{entry}` rewrites a host to itself");
            ensure!(
                rules.iter().all(|(existing, _)| *existing != from),
                "`{from}` is listed more than once"
            );
            rules.push((from, to));
        }
        Ok(Self { rules })
    }

    pub fn rewrite(&self, url: &Url) -> Option<Url> {
        if self.rules.is_empty() || !matches!(url.scheme(), "http" | "https") {
            return None;
        }
        let host = url.host_str()?.trim_end_matches('.').to_ascii_lowercase();
        let bare = host.strip_prefix("www.");
        let (_, to) = self
            .rules
            .iter()
            .find(|(from, _)| *from == host)
            .or_else(|| {
                self.rules
                    .iter()
                    .find(|(from, _)| Some(from.as_str()) == bare)
            })?;
        let mut rewritten = url.clone();
        rewritten.set_host(Some(to)).ok()?;
        rewritten.set_port(None).ok()?;
        Some(rewritten)
    }

    pub fn cache_url<'a>(&self, url: &'a str) -> Cow<'a, str> {
        if self.rules.is_empty() {
            return Cow::Borrowed(url);
        }
        match Url::parse(url)
            .ok()
            .and_then(|parsed| self.rewrite(&parsed))
        {
            Some(rewritten) => Cow::Owned(format!("{url} {rewritten}")),
            None => Cow::Borrowed(url),
        }
    }
}

pub fn restore_posted_links(embeds: &mut [MessageEmbed], rewritten: &Url, posted: &Url) {
    let Some(target) = rewritten.host_str() else {
        return;
    };
    for embed in embeds {
        if link_on_host(embed.url.as_deref(), target).is_some() {
            embed.url = Some(posted.to_string());
        }
        if let Some(author) = embed.author.as_mut()
            && let Some(mut link) = link_on_host(author.url.as_deref(), target)
            && link.set_host(posted.host_str()).is_ok()
            && link.set_port(posted.port()).is_ok()
        {
            author.url = Some(link.to_string());
        }
    }
}

fn link_on_host(link: Option<&str>, host: &str) -> Option<Url> {
    Url::parse(link?)
        .ok()
        .filter(|url| url.host_str().is_some_and(|h| h.eq_ignore_ascii_case(host)))
}

fn normalize_host(raw: &str) -> anyhow::Result<String> {
    let host = raw.trim().trim_end_matches('.').to_ascii_lowercase();
    ensure!(!host.is_empty(), "a host is empty");
    let parsed = Url::parse(&format!("https://{host}/"))
        .map_err(|_| anyhow::anyhow!("`{host}` is not a hostname"))?;
    ensure!(
        parsed.host_str() == Some(host.as_str()) && parsed.port().is_none(),
        "`{host}` is not a hostname"
    );
    Ok(host)
}
