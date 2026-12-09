// SPDX-License-Identifier: AGPL-3.0-or-later

use anyhow::ensure;
use fluxer_common::config::EnvMap;
use url::Url;

pub const ALLOWED_HOSTS_ENV: &str = "FLUXER_UNFURL_ALLOWED_HOSTS";

pub static ANY_HOST: AllowedHosts = AllowedHosts { hosts: Vec::new() };

#[derive(Debug, Clone, Default)]
pub struct AllowedHosts {
    hosts: Vec<String>,
}

impl AllowedHosts {
    pub fn from_env(env: &EnvMap) -> anyhow::Result<Self> {
        let allowed = match env.get(ALLOWED_HOSTS_ENV) {
            Some(value) => Self::parse(value)
                .map_err(|err| anyhow::anyhow!("invalid {ALLOWED_HOSTS_ENV}: {err}"))?,
            None => Self::default(),
        };
        if !allowed.hosts.is_empty() {
            tracing::info!(hosts = ?allowed.hosts, "link previews limited to allowed hosts");
        }
        Ok(allowed)
    }

    fn parse(value: &str) -> anyhow::Result<Self> {
        let mut hosts: Vec<String> = Vec::new();
        for entry in value.split(',').map(str::trim).filter(|e| !e.is_empty()) {
            let host = normalize_host(entry)?;
            if !hosts.contains(&host) {
                hosts.push(host);
            }
        }
        Ok(Self { hosts })
    }

    pub fn allows(&self, url: &Url) -> bool {
        self.hosts.is_empty()
            || host_of(url)
                .is_some_and(|host| self.hosts.iter().any(|allowed| within(&host, allowed)))
    }

    pub fn with_start(&self, start: &Url) -> Self {
        let mut hosts = self.hosts.clone();
        if !self.allows(start)
            && let Some(host) = host_of(start)
        {
            hosts.push(host);
        }
        Self { hosts }
    }
}

fn host_of(url: &Url) -> Option<String> {
    url.host_str()
        .map(|host| host.trim_end_matches('.').to_ascii_lowercase())
}

fn within(host: &str, allowed: &str) -> bool {
    host == allowed
        || host
            .strip_suffix(allowed)
            .is_some_and(|rest| rest.ends_with('.'))
}

fn normalize_host(raw: &str) -> anyhow::Result<String> {
    let host = raw.trim().trim_end_matches('.').to_lowercase();
    ensure!(
        !host.contains('*'),
        "`{host}` has a wildcard. List the host alone, and its subdomains are allowed too"
    );
    let parsed = Url::parse(&format!("https://{host}/"))
        .map_err(|_| anyhow::anyhow!("`{host}` is not a hostname"))?;
    let ascii = parsed
        .host_str()
        .filter(|_| {
            parsed.port().is_none()
                && parsed.username().is_empty()
                && parsed.path() == "/"
                && parsed.query().is_none()
                && parsed.fragment().is_none()
        })
        .ok_or_else(|| anyhow::anyhow!("`{host}` is not a hostname"))?;
    Ok(ascii.to_owned())
}
