// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_common::config::{EnvMap, normalize_base_path, trim_trailing_slash};

const DEFAULT_ADMIN_OAUTH_CLIENT_ID: &str = "1234567890123456789";
const STORAGE_BACKEND_ENV: &str = "FLUXER_STORAGE_BACKEND";
const STORAGE_BACKEND_S3: &str = "s3";
const STORAGE_BACKEND_FILESYSTEM: &str = "filesystem";
const SESSION_TTL_HOURS_ENV: &str = "FLUXER_ADMIN_SESSION_TTL_HOURS";
const MAX_SESSION_TTL_HOURS: u64 = 168;
const SSO_MAX_AUTH_AGE_ENV: &str = "FLUXER_ADMIN_SSO_MAX_AUTH_AGE_SECONDS";
const MAX_SSO_AUTH_AGE_SECONDS: u64 = 3600;

#[derive(Clone, Debug)]
pub struct AdminConfig {
    pub host: String,
    pub port: u16,
    pub secret_key_base: String,
    pub session_ttl_seconds: u64,
    pub base_path: String,
    pub api_endpoint: String,
    pub api_public_endpoint: String,
    pub media_endpoint: String,
    pub static_cdn_endpoint: String,
    pub reports_bucket_origins: Vec<String>,
    pub admin_endpoint: String,
    pub web_app_endpoint: String,
    pub oauth_client_id: String,
    pub oauth_client_secret: String,
    pub oauth_redirect_uri: String,
    pub build_version: String,
    pub self_hosted: bool,
    pub update_state_path: Option<String>,
    pub proxy: ProxyConfig,
    pub sso: Option<SsoConfig>,
}

#[derive(Clone, Debug)]
pub struct SsoConfig {
    pub issuer: String,
    pub client_id: String,
    pub client_secret: String,
    pub redirect_uri: String,
    pub display_name: Option<String>,
    pub only: bool,
    pub max_auth_age_seconds: u64,
}

#[derive(Clone, Debug)]
pub struct ProxyConfig {
    pub trust_client_ip_header: bool,
    pub client_ip_header_name: String,
}

fn instance_origin(env: &EnvMap) -> Option<String> {
    let non_empty = |key: &str| {
        env.value(key)
            .map(|value| value.trim().to_owned())
            .filter(|value| !value.is_empty())
    };
    if let Some(origin) = non_empty("FLUXER_PUBLIC_ORIGIN") {
        return Some(trim_trailing_slash(&origin));
    }
    let domain = non_empty("FLUXER_DOMAIN").or_else(|| non_empty("FLUXER_BASE_DOMAIN"))?;
    let scheme = non_empty("FLUXER_PUBLIC_SCHEME").unwrap_or_else(|| "https".to_owned());
    Some(format!("{scheme}://{domain}"))
}

fn endpoint_or_derived(env: &EnvMap, key: &str, path: &str) -> anyhow::Result<String> {
    if let Some(value) = env.value(key).filter(|value| !value.trim().is_empty()) {
        return Ok(trim_trailing_slash(value.trim()));
    }
    let origin = instance_origin(env).ok_or_else(|| {
        anyhow::anyhow!(
            "{key} is required when FLUXER_DOMAIN and FLUXER_PUBLIC_ORIGIN are both empty"
        )
    })?;
    Ok(format!("{origin}{path}"))
}

impl AdminConfig {
    pub fn from_env(env: &EnvMap) -> anyhow::Result<Self> {
        let base_path = normalize_base_path(&env.read("FLUXER_ADMIN_BASE_PATH", ""));
        let admin_path = if base_path.is_empty() {
            "/admin"
        } else {
            base_path.as_str()
        };
        let admin_endpoint = env.normalize_public_endpoint(&endpoint_or_derived(
            env,
            "FLUXER_ADMIN_ENDPOINT",
            admin_path,
        )?)?;
        let oauth_redirect_uri = env.normalize_public_endpoint(&env.read(
            "FLUXER_ADMIN_OAUTH_REDIRECT_URI",
            &format!("{admin_endpoint}/oauth2_callback"),
        ))?;
        let sso = sso_config_from_env(env, &admin_endpoint)?;
        let secret_key_base = env.read("FLUXER_ADMIN_SECRET_KEY_BASE", "");
        anyhow::ensure!(
            !secret_key_base.trim().is_empty(),
            "FLUXER_ADMIN_SECRET_KEY_BASE is required"
        );

        Ok(Self {
            host: env.read("FLUXER_ADMIN_HOST", "0.0.0.0"),
            port: env
                .read("FLUXER_ADMIN_PORT", "3020")
                .parse()
                .unwrap_or(3020),
            secret_key_base,
            session_ttl_seconds: session_ttl_seconds_from_env(env)?,
            base_path,
            api_endpoint: endpoint_or_derived(env, "FLUXER_API_ENDPOINT", "/api")?,
            api_public_endpoint: env.normalize_public_endpoint(&trim_trailing_slash(
                &env.read("FLUXER_API_PUBLIC_ENDPOINT", ""),
            ))?,
            media_endpoint: env.normalize_public_endpoint(&endpoint_or_derived(
                env,
                "FLUXER_MEDIA_ENDPOINT",
                "/media",
            )?)?,
            static_cdn_endpoint: env.normalize_public_endpoint(&trim_trailing_slash(
                &env.read("FLUXER_STATIC_CDN_ENDPOINT", ""),
            ))?,
            reports_bucket_origins: reports_bucket_origins_from_env(env)?,

            admin_endpoint,
            web_app_endpoint: env.normalize_public_endpoint(&endpoint_or_derived(
                env,
                "FLUXER_APP_ENDPOINT",
                "",
            )?)?,
            oauth_client_id: env.read(
                "FLUXER_ADMIN_OAUTH_CLIENT_ID",
                DEFAULT_ADMIN_OAUTH_CLIENT_ID,
            ),
            oauth_client_secret: env.read("FLUXER_ADMIN_OAUTH_CLIENT_SECRET", ""),
            oauth_redirect_uri,
            build_version: env.read_first(
                &["BUILD_VERSION", "FLUXER_BUILD_VERSION"],
                env!("CARGO_PKG_VERSION"),
            ),
            self_hosted: env.read_bool("FLUXER_SELF_HOSTED", false),
            update_state_path: Some(env.read("FLUXER_UPDATE_STATE_PATH", ""))
                .filter(|path| !path.trim().is_empty()),
            proxy: ProxyConfig {
                trust_client_ip_header: env.read_bool("FLUXER_TRUST_CLIENT_IP_HEADER", false),
                client_ip_header_name: env
                    .read("FLUXER_CLIENT_IP_HEADER_NAME", "x-forwarded-for")
                    .trim()
                    .to_ascii_lowercase(),
            },
            sso,
        })
    }

    pub fn secure_cookies(&self) -> bool {
        self.admin_endpoint.starts_with("https://")
    }

    pub fn admin_origin(&self) -> Option<String> {
        endpoint_origin(&self.admin_endpoint)
    }

    pub fn image_origins(&self) -> Vec<String> {
        let api = if self.api_public_endpoint.is_empty() {
            &self.api_endpoint
        } else {
            &self.api_public_endpoint
        };
        let mut origins = Vec::new();
        for origin in [
            &self.static_cdn_endpoint,
            &self.media_endpoint,
            &self.web_app_endpoint,
            api,
        ]
        .into_iter()
        .chain(&self.reports_bucket_origins)
        .filter_map(|endpoint| endpoint_origin(endpoint))
        {
            if !origins.contains(&origin) {
                origins.push(origin);
            }
        }
        origins
    }

    pub fn shows_image(&self, image_url: &str) -> bool {
        let Ok(url) = url::Url::parse(image_url) else {
            return image_url.starts_with('/') && !image_url.starts_with("//");
        };
        if matches!(url.scheme(), "data" | "blob") {
            return true;
        }
        let origin = url.origin();
        if !origin.is_tuple() {
            return false;
        }
        let origin = origin.ascii_serialization();
        self.admin_origin().as_ref() == Some(&origin) || self.image_origins().contains(&origin)
    }
}

fn session_ttl_seconds_from_env(env: &EnvMap) -> anyhow::Result<u64> {
    let raw = env.read(SESSION_TTL_HOURS_ENV, &MAX_SESSION_TTL_HOURS.to_string());
    let hours = raw
        .trim()
        .parse::<u64>()
        .ok()
        .filter(|hours| (1..=MAX_SESSION_TTL_HOURS).contains(hours))
        .ok_or_else(|| {
            anyhow::anyhow!(
                "{SESSION_TTL_HOURS_ENV} must be a whole number of hours from 1 to {MAX_SESSION_TTL_HOURS}"
            )
        })?;
    Ok(hours * 3600)
}

fn sso_config_from_env(env: &EnvMap, admin_endpoint: &str) -> anyhow::Result<Option<SsoConfig>> {
    let issuer = env
        .value("FLUXER_ADMIN_SSO_ISSUER")
        .map(|value| trim_trailing_slash(value.trim()));
    let client_id = env.value("FLUXER_ADMIN_SSO_CLIENT_ID");
    let client_secret = env.value("FLUXER_ADMIN_SSO_CLIENT_SECRET");
    let only = env.read_bool("FLUXER_ADMIN_SSO_ONLY", false);
    let (issuer, client_id, client_secret) = match (issuer, client_id, client_secret) {
        (Some(issuer), Some(client_id), Some(client_secret)) => (issuer, client_id, client_secret),
        (None, None, None) if only => anyhow::bail!(
            "FLUXER_ADMIN_SSO_ONLY needs FLUXER_ADMIN_SSO_ISSUER, FLUXER_ADMIN_SSO_CLIENT_ID and FLUXER_ADMIN_SSO_CLIENT_SECRET"
        ),
        (None, None, None) => return Ok(None),
        _ => anyhow::bail!(
            "set FLUXER_ADMIN_SSO_ISSUER, FLUXER_ADMIN_SSO_CLIENT_ID and FLUXER_ADMIN_SSO_CLIENT_SECRET together, or none of them"
        ),
    };
    crate::sso::validate_issuer_url(&issuer)?;
    let redirect_uri = env.normalize_public_endpoint(&env.read(
        "FLUXER_ADMIN_SSO_REDIRECT_URI",
        &format!("{admin_endpoint}/sso/callback"),
    ))?;
    Ok(Some(SsoConfig {
        issuer,
        client_id: client_id.trim().to_owned(),
        client_secret,
        redirect_uri,
        display_name: env
            .value("FLUXER_ADMIN_SSO_DISPLAY_NAME")
            .map(|value| value.trim().to_owned()),
        only,
        max_auth_age_seconds: sso_max_auth_age_from_env(env)?,
    }))
}

fn sso_max_auth_age_from_env(env: &EnvMap) -> anyhow::Result<u64> {
    env.read(SSO_MAX_AUTH_AGE_ENV, "0")
        .trim()
        .parse::<u64>()
        .ok()
        .filter(|seconds| *seconds <= MAX_SSO_AUTH_AGE_SECONDS)
        .ok_or_else(|| {
            anyhow::anyhow!(
                "{SSO_MAX_AUTH_AGE_ENV} must be a whole number of seconds from 0 to {MAX_SSO_AUTH_AGE_SECONDS}"
            )
        })
}

fn endpoint_origin(endpoint: &str) -> Option<String> {
    let origin = url::Url::parse(endpoint).ok()?.origin();
    origin.is_tuple().then(|| origin.ascii_serialization())
}

fn reports_bucket_origins_from_env(env: &EnvMap) -> anyhow::Result<Vec<String>> {
    match env.read(STORAGE_BACKEND_ENV, STORAGE_BACKEND_S3).trim() {
        STORAGE_BACKEND_S3 => {}
        STORAGE_BACKEND_FILESYSTEM => return Ok(Vec::new()),
        other => anyhow::bail!(
            "{STORAGE_BACKEND_ENV} is {other:?}, use {STORAGE_BACKEND_S3} or {STORAGE_BACKEND_FILESYSTEM}"
        ),
    }
    let primary = store_reports_origin(
        env,
        "FLUXER_S3",
        env.read("FLUXER_S3_BUCKET_UPLOADS", "fluxer-uploads"),
        env.read("FLUXER_S3_BUCKET_REPORTS", "fluxer-reports"),
    )?;
    let fallback_map = env.read("FLUXER_S3_FALLBACK_BUCKET_MAP", "");
    let fallback = match (
        bucket_map_entry(&fallback_map, "uploads"),
        bucket_map_entry(&fallback_map, "reports"),
    ) {
        (Some(uploads), Some(reports)) => {
            store_reports_origin(env, "FLUXER_S3_FALLBACK", uploads, reports)?
        }
        _ => None,
    };
    let mut origins: Vec<String> = primary.into_iter().collect();
    origins.extend(fallback.filter(|origin| !origins.contains(origin)));
    Ok(origins)
}

fn store_reports_origin(
    env: &EnvMap,
    prefix: &str,
    uploads_bucket: String,
    reports_bucket: String,
) -> anyhow::Result<Option<String>> {
    let public_endpoint = env
        .value(&format!("{prefix}_PUBLIC_ENDPOINT"))
        .map(|value| env.normalize_public_endpoint(value.trim()))
        .transpose()?;
    let endpoint = env.value(&format!("{prefix}_ENDPOINT"));
    Ok(presign_endpoint(
        public_endpoint.as_deref(),
        endpoint.as_deref(),
        &uploads_bucket,
    )
    .and_then(|endpoint| {
        bucket_origin(
            &endpoint,
            env.read_bool(&format!("{prefix}_FORCE_PATH_STYLE"), false),
            &reports_bucket,
        )
    }))
}

fn bucket_map_entry(map: &str, kind: &str) -> Option<String> {
    map.split(',').find_map(|entry| {
        let (key, bucket) = entry.split_once('=')?;
        let bucket = bucket.trim();
        (key.trim() == kind && !bucket.is_empty()).then(|| bucket.to_owned())
    })
}

fn presign_endpoint(
    public_endpoint: Option<&str>,
    endpoint: Option<&str>,
    uploads_bucket: &str,
) -> Option<url::Url> {
    let Some(public_endpoint) = public_endpoint else {
        return url::Url::parse(endpoint?.trim()).ok();
    };
    let mut parsed = url::Url::parse(public_endpoint).ok()?;
    let host = parsed.host_str()?.to_owned();
    if let Some(shared_host) = host.strip_prefix(&format!("{uploads_bucket}.")) {
        parsed.set_host(Some(shared_host)).ok()?;
    }
    Some(parsed)
}

fn bucket_origin(endpoint: &url::Url, force_path_style: bool, bucket: &str) -> Option<String> {
    if !matches!(endpoint.scheme(), "http" | "https") {
        return None;
    }
    let path_style = force_path_style
        || !matches!(endpoint.host(), Some(url::Host::Domain(_)))
        || !is_virtual_hostable_bucket(bucket, endpoint.scheme() == "http");
    if path_style {
        return Some(endpoint.origin().ascii_serialization());
    }
    let mut virtual_host = endpoint.clone();
    virtual_host
        .set_host(Some(&format!("{bucket}.{}", endpoint.host_str()?)))
        .ok()?;
    Some(virtual_host.origin().ascii_serialization())
}

fn is_virtual_hostable_bucket(bucket: &str, allow_dots: bool) -> bool {
    if allow_dots && bucket.contains('.') {
        return bucket
            .split('.')
            .all(|label| is_virtual_hostable_bucket(label, false));
    }
    (3..=63).contains(&bucket.len())
        && bucket
            .bytes()
            .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit() || byte == b'-')
        && !bucket.starts_with('-')
        && !bucket.ends_with('-')
}

#[cfg(test)]
mod tests {
    use super::*;

    fn config(storage_backend: &str) -> anyhow::Result<AdminConfig> {
        config_with(&[("FLUXER_STORAGE_BACKEND", storage_backend)])
    }

    fn config_with(pairs: &[(&str, &str)]) -> anyhow::Result<AdminConfig> {
        AdminConfig::from_env(&EnvMap::from_pairs(
            [
                ("FLUXER_ADMIN_SECRET_KEY_BASE", "secret"),
                ("FLUXER_DOMAIN", "chat.example.test"),
            ]
            .into_iter()
            .chain(pairs.iter().copied()),
        ))
    }

    #[test]
    fn filesystem_storage_leaves_the_reports_bucket_out_of_the_image_sources() {
        let s3 = config("").unwrap();
        assert!(s3.reports_bucket_origins.is_empty());
        let filesystem = config_with(&[
            ("FLUXER_STORAGE_BACKEND", "filesystem"),
            ("FLUXER_S3_ENDPOINT", "https://objects.example.test"),
        ])
        .unwrap();
        assert!(filesystem.reports_bucket_origins.is_empty());
        assert!(
            !filesystem
                .image_origins()
                .iter()
                .any(|origin| origin.contains("objects.example.test"))
        );
        assert!(config("seaweed").is_err());
    }

    #[test]
    fn both_stores_reports_buckets_are_image_sources() {
        let config = config_with(&[
            ("FLUXER_S3_ENDPOINT", "https://objects-a.example.test"),
            ("FLUXER_S3_BUCKET_REPORTS", "reports-a"),
            (
                "FLUXER_S3_FALLBACK_ENDPOINT",
                "https://objects-b.example.test",
            ),
            ("FLUXER_S3_FALLBACK_FORCE_PATH_STYLE", "true"),
            (
                "FLUXER_S3_FALLBACK_BUCKET_MAP",
                "cdn=media-b,uploads=uploads-b,reports=reports-b",
            ),
        ])
        .unwrap();
        assert_eq!(
            config.reports_bucket_origins,
            [
                "https://reports-a.objects-a.example.test",
                "https://objects-b.example.test",
            ]
        );
        let origins = config.image_origins();
        for origin in &config.reports_bucket_origins {
            assert!(origins.contains(origin));
        }
    }
}
