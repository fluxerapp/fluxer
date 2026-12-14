// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::config::EnvMap;
use crate::secret::SecretString;
use std::fmt::{self, Write};
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

pub const LEGACY_KEY_VAR: &str = "FLUXER_MEDIA_PROXY_SECRET_KEY";
pub const INTERNAL_KEYS_VAR: &str = "FLUXER_MEDIA_PROXY_INTERNAL_KEYS";
pub const URL_SIGNING_KEYS_VAR: &str = "FLUXER_MEDIA_PROXY_URL_SIGNING_KEYS";
pub const LEGACY_KEY_ID: &str = "legacy";

const MAX_KEY_ID_LEN: usize = 32;
const MIN_KEY_LEN: usize = 32;

struct Entry {
    id: String,
    secret: SecretString,
    matches: AtomicU64,
}

#[derive(Clone)]
pub struct KeyRing {
    entries: Arc<[Entry]>,
}

impl fmt::Debug for KeyRing {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_list()
            .entries(self.entries.iter().map(|entry| entry.id.as_str()))
            .finish()
    }
}

fn valid_key_id(id: &str) -> bool {
    (1..=MAX_KEY_ID_LEN).contains(&id.len())
        && id
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.'))
}

impl KeyRing {
    fn from_entries(entries: Vec<(String, String)>) -> Self {
        Self {
            entries: entries
                .into_iter()
                .map(|(id, secret)| Entry {
                    id,
                    secret: SecretString::new(secret),
                    matches: AtomicU64::new(0),
                })
                .collect(),
        }
    }

    pub fn single(id: &str, secret: &str) -> Self {
        Self::from_entries(vec![(id.to_owned(), secret.to_owned())])
    }

    pub fn parse(var_name: &str, raw: &str) -> anyhow::Result<Self> {
        let mut entries: Vec<(String, String)> = Vec::new();
        for entry in raw
            .split(',')
            .map(str::trim)
            .filter(|entry| !entry.is_empty())
        {
            let Some((id, secret)) = entry.split_once(':') else {
                anyhow::bail!("{var_name} entries must look like id:secret");
            };
            let (id, secret) = (id.trim(), secret.trim());
            anyhow::ensure!(
                valid_key_id(id),
                "{var_name} key ids must be 1 to {MAX_KEY_ID_LEN} letters, digits, dots, dashes or underscores"
            );
            anyhow::ensure!(
                secret.len() >= MIN_KEY_LEN || (id == LEGACY_KEY_ID && !secret.is_empty()),
                "{var_name} key {id} must be at least {MIN_KEY_LEN} characters"
            );
            anyhow::ensure!(
                entries.iter().all(|(known, _)| known != id),
                "{var_name} has key {id} twice"
            );
            entries.push((id.to_owned(), secret.to_owned()));
        }
        anyhow::ensure!(!entries.is_empty(), "{var_name} has no keys");
        Ok(Self::from_entries(entries))
    }

    pub fn from_env(env: &EnvMap, var_name: &str) -> anyhow::Result<Option<Self>> {
        if let Some(raw) = env.get(var_name) {
            return Self::parse(var_name, raw).map(Some);
        }
        Ok(env
            .get(LEGACY_KEY_VAR)
            .map(|legacy| Self::single(LEGACY_KEY_ID, legacy.trim())))
    }

    pub fn require(env: &EnvMap, var_name: &str) -> anyhow::Result<Self> {
        Self::from_env(env, var_name)?
            .ok_or_else(|| anyhow::anyhow!("{var_name} or {LEGACY_KEY_VAR} is required"))
    }

    pub fn internal(env: &EnvMap) -> anyhow::Result<Self> {
        Self::require(env, INTERNAL_KEYS_VAR)
    }

    pub fn url_signing(env: &EnvMap) -> anyhow::Result<Self> {
        Self::require(env, URL_SIGNING_KEYS_VAR)
    }

    fn primary(&self) -> &Entry {
        &self.entries[0]
    }

    pub fn signing_id(&self) -> &str {
        &self.primary().id
    }

    pub fn signing_secret(&self) -> &str {
        self.primary().secret.expose()
    }

    pub fn signing_key(&self) -> &[u8] {
        self.primary().secret.as_bytes()
    }

    pub fn ids(&self) -> impl Iterator<Item = &str> {
        self.entries.iter().map(|entry| entry.id.as_str())
    }

    pub fn find_map<T>(&self, mut check: impl FnMut(&[u8]) -> Option<T>) -> Option<T> {
        self.entries.iter().find_map(|entry| {
            let found = check(entry.secret.as_bytes())?;
            entry.matches.fetch_add(1, Ordering::Relaxed);
            Some(found)
        })
    }

    pub fn accepts_bearer(&self, authorization: &str) -> bool {
        let Some(token) = authorization.strip_prefix("Bearer ") else {
            return false;
        };
        self.find_map(|secret| constant_time_eq(token.as_bytes(), secret).then_some(()))
            .is_some()
    }

    pub fn render_matches(&self, out: &mut String, metric: &str, usage: &str) -> fmt::Result {
        for entry in self.entries.iter() {
            writeln!(
                out,
                "{metric}{{use=\"{usage}\",key=\"{}\"}} {}",
                entry.id,
                entry.matches.load(Ordering::Relaxed)
            )?;
        }
        Ok(())
    }
}

pub fn constant_time_eq(left: &[u8], right: &[u8]) -> bool {
    if left.len() != right.len() {
        return false;
    }
    left.iter()
        .zip(right)
        .fold(0u8, |diff, (a, b)| diff | (a ^ b))
        == 0
}
