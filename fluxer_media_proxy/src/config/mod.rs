// SPDX-License-Identifier: AGPL-3.0-or-later

mod parse;
#[cfg(test)]
mod tests;

use crate::constants;
use fluxer_common::media_keys::KeyRing;
use fluxer_common::secret::SecretBytes;
use http::HeaderValue;
use parse::{
    EnvMap, decode_upload_relay_secret, default_native_transform_concurrency,
    parse_allowed_origins, parse_attachment_url_secrets, parse_bool, parse_bucket_style, parse_f32,
    parse_mode_env, parse_policy_mode, parse_storage_backend, parse_u16, parse_u64, parse_usize,
    validate_read_endpoint,
};
use std::{num::NonZeroU64, path::PathBuf};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum StorageBackend {
    Local,
    S3,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum BucketStyle {
    Path,
    VirtualHosted,
    Rooted,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DeploymentMode {
    Mp,
    Static,
    Upload,
    Relay,
}

impl DeploymentMode {
    pub fn serves_upload_relay(self) -> bool {
        matches!(self, Self::Upload | Self::Relay)
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PolicyMode {
    Off,
    Report,
    Enforce,
}

impl PolicyMode {
    pub fn label(self) -> &'static str {
        match self {
            Self::Off => "off",
            Self::Report => "report",
            Self::Enforce => "enforce",
        }
    }
}

#[derive(Clone, Debug)]
pub struct CorsConfig {
    pub mode: PolicyMode,
    pub allowed_origins: Vec<HeaderValue>,
}

#[derive(Clone, Debug)]
pub struct AttachmentSignatureConfig {
    pub mode: PolicyMode,
    pub(crate) secrets: Vec<SecretBytes>,
}

impl AttachmentSignatureConfig {
    pub(crate) fn secret_count(&self) -> usize {
        self.secrets.len()
    }

    pub(crate) fn secrets(&self) -> Vec<&[u8]> {
        self.secrets.iter().map(SecretBytes::expose).collect()
    }
}

#[derive(Clone, Debug)]
pub struct StorageConfig {
    pub backend: StorageBackend,
    pub root: String,
    pub s3_endpoint: String,
    pub s3_region: String,
    pub s3_access_key_id: String,
    pub s3_secret_access_key: String,
    pub s3_session_token: String,
    pub s3_force_path_style: bool,
    pub s3_read_endpoint: Option<String>,
    pub s3_read_bucket: String,
    pub s3_read_bucket_style: BucketStyle,
    pub s3_read_signed: bool,
    pub bucket_cdn: String,
    pub bucket_uploads: String,
    pub bucket_static: String,
    pub store_id: String,
    pub dual_store: Option<DualStoreConfig>,
}

#[derive(Clone, Debug)]
pub struct DualStoreConfig {
    pub store_id: String,
    pub endpoint: String,
    pub region: String,
    pub access_key_id: String,
    pub secret_access_key: String,
    pub force_path_style: bool,
    pub reads_enabled: bool,
    pub bucket_cdn: String,
    pub bucket_uploads: String,
    pub bucket_static: String,
}

#[derive(Clone, Debug)]
pub struct MediaServingConfig {
    pub max_native_transforms: usize,
    pub worker_queue_capacity: usize,
    pub nsfw_service_endpoint: String,
    pub nsfw_threshold: f32,
    pub transform_cache_capacity_bytes: usize,
    pub transform_cache_max_entry_bytes: usize,
    pub transform_cache_ttl_ms: u64,
    pub transform_timeout_ms: u64,
    pub max_encode_frames: u32,
    pub max_encode_duration_ms: u32,
}

#[derive(Clone, Debug)]
pub struct UploadRelayConfig {
    pub(crate) secret: SecretBytes,
    pub max_body_bytes: u64,
    pub s3_timeout_ms: u64,
    pub buffered_retry_max_bytes: u64,
    pub buffered_retry_total_bytes: u64,
    pub spool_dir: PathBuf,
    pub spool_chunk_bytes: usize,
    pub spool_max_total_bytes: u64,
}

#[derive(Clone, Debug)]
pub struct Config {
    pub bind_host: String,
    pub port: u16,
    pub metrics_port: Option<u16>,
    pub(crate) internal_keys: KeyRing,
    pub(crate) url_signing_keys: KeyRing,
    pub public_endpoint: Option<String>,
    pub mode: DeploymentMode,
    pub read_only: bool,
    pub shutdown_grace_ms: u64,
    pub socket_io_timeout_ms: NonZeroU64,
    pub storage: StorageConfig,
    pub media: MediaServingConfig,
    pub upload_relay: UploadRelayConfig,
    pub cors: CorsConfig,
    pub attachment_signature: AttachmentSignatureConfig,
}

impl Config {
    pub fn load_from_iter<I, K, V>(vars: I) -> anyhow::Result<Self>
    where
        I: IntoIterator<Item = (K, V)>,
        K: Into<String>,
        V: Into<String>,
    {
        let env = EnvMap::from_pairs(vars);

        let mode =
            parse_mode_env(env.get("FLUXER_MEDIA_PROXY_MODE"))?.unwrap_or(DeploymentMode::Mp);
        let internal_keys = KeyRing::internal(&env)?;
        let url_signing_keys = KeyRing::url_signing(&env)?;
        let (public_base_domain, public_port) =
            fluxer_common::config::resolve_public_domain_and_port(|name| {
                env.get(name).map(ToOwned::to_owned)
            })?;
        let port = parse_u16(
            "FLUXER_MEDIA_PROXY_PORT",
            env.get("FLUXER_MEDIA_PROXY_PORT"),
            8080,
        )?;
        let metrics_port = env
            .get("FLUXER_MEDIA_PROXY_METRICS_PORT")
            .map(|raw| parse_u16("FLUXER_MEDIA_PROXY_METRICS_PORT", Some(raw), 0))
            .transpose()?;
        anyhow::ensure!(
            metrics_port.is_none_or(|metrics_port| metrics_port != 0 && metrics_port != port),
            "FLUXER_MEDIA_PROXY_METRICS_PORT must be a nonzero port that differs from FLUXER_MEDIA_PROXY_PORT"
        );

        Ok(Self {
            bind_host: env
                .get("FLUXER_MEDIA_PROXY_HOST")
                .unwrap_or("0.0.0.0")
                .to_owned(),
            port,
            metrics_port,
            internal_keys,
            url_signing_keys,
            public_endpoint: env
                .get("FLUXER_MEDIA_PROXY_PUBLIC_ENDPOINT")
                .map(str::trim)
                .map(|endpoint| {
                    fluxer_common::config::normalize_public_endpoint(
                        endpoint.trim_end_matches('/'),
                        &public_base_domain,
                        public_port,
                    )
                }),
            mode,
            read_only: parse_bool(
                "FLUXER_MEDIA_PROXY_READ_ONLY",
                env.get("FLUXER_MEDIA_PROXY_READ_ONLY"),
            )?
            .unwrap_or(false),
            shutdown_grace_ms: parse_u64(
                "FLUXER_MEDIA_PROXY_SHUTDOWN_GRACE_MS",
                env.get("FLUXER_MEDIA_PROXY_SHUTDOWN_GRACE_MS"),
                30_000,
                0,
                5 * 60 * 1000,
            )?,
            socket_io_timeout_ms: NonZeroU64::try_from(parse_u64(
                "FLUXER_MEDIA_PROXY_SOCKET_IO_TIMEOUT_MS",
                env.get("FLUXER_MEDIA_PROXY_SOCKET_IO_TIMEOUT_MS"),
                30_000,
                1,
                5 * 60 * 1000,
            )?)?,
            storage: StorageConfig::load(&env)?,
            media: MediaServingConfig::load(&env)?,
            upload_relay: UploadRelayConfig::load(&env, mode)?,
            cors: CorsConfig::load(&env, mode)?,
            attachment_signature: AttachmentSignatureConfig::load(&env, mode)?,
        })
    }
}

impl StorageConfig {
    fn load(env: &EnvMap) -> anyhow::Result<Self> {
        let s3_force_path_style = parse_bool(
            "FLUXER_S3_FORCE_PATH_STYLE",
            env.get("FLUXER_S3_FORCE_PATH_STYLE"),
        )?
        .unwrap_or(true);
        let bucket_cdn = env
            .get("FLUXER_S3_BUCKET_CDN")
            .map(ToOwned::to_owned)
            .unwrap_or_else(|| "cdn".to_owned());
        let s3_read_endpoint = env
            .get("FLUXER_S3_READ_ENDPOINT")
            .map(|v| v.trim().to_owned());
        if let Some(endpoint) = s3_read_endpoint.as_deref() {
            validate_read_endpoint(endpoint)?;
        }
        let s3_read_bucket = env
            .get("FLUXER_S3_READ_BUCKET")
            .map(|v| v.trim().to_owned())
            .unwrap_or_else(|| bucket_cdn.clone());
        let s3_read_bucket_style = parse_bucket_style(env.get("FLUXER_S3_READ_BUCKET_STYLE"))?
            .unwrap_or(if s3_force_path_style {
                BucketStyle::Path
            } else {
                BucketStyle::VirtualHosted
            });
        let s3_read_signed = parse_bool(
            "FLUXER_S3_READ_SIGNED",
            env.get("FLUXER_S3_READ_SIGNED").map(str::trim),
        )?
        .unwrap_or(false);
        let bucket_uploads = env
            .get("FLUXER_S3_BUCKET_UPLOADS")
            .map(ToOwned::to_owned)
            .unwrap_or_else(|| "uploads".to_owned());
        let bucket_static = env
            .get("FLUXER_S3_BUCKET_STATIC")
            .map(ToOwned::to_owned)
            .unwrap_or_else(|| "static".to_owned());
        let store_id = env
            .get("FLUXER_S3_STORE_ID")
            .map(|v| v.trim().to_owned())
            .filter(|v| !v.is_empty())
            .unwrap_or_else(|| "primary".to_owned());
        let dual_store = DualStoreConfig::load(
            env,
            &store_id,
            [&bucket_cdn, &bucket_uploads, &bucket_static],
        )?;
        Ok(Self {
            backend: parse_storage_backend(env.get("FLUXER_MEDIA_PROXY_STORAGE_BACKEND"))?
                .unwrap_or(StorageBackend::Local),
            root: env
                .get("FLUXER_MEDIA_PROXY_STORAGE_ROOT")
                .unwrap_or("./media_proxy_storage")
                .to_owned(),
            s3_endpoint: env
                .get("FLUXER_S3_ENDPOINT")
                .map(ToOwned::to_owned)
                .unwrap_or_default(),
            s3_region: env
                .get("FLUXER_S3_REGION")
                .map(ToOwned::to_owned)
                .unwrap_or_else(|| "us-east-1".to_owned()),
            s3_access_key_id: env
                .get("FLUXER_S3_ACCESS_KEY_ID")
                .map(ToOwned::to_owned)
                .unwrap_or_default(),
            s3_secret_access_key: env
                .get("FLUXER_S3_SECRET_ACCESS_KEY")
                .map(ToOwned::to_owned)
                .unwrap_or_default(),
            s3_session_token: env.get("FLUXER_S3_SESSION_TOKEN").unwrap_or("").to_owned(),
            s3_force_path_style,
            s3_read_endpoint,
            s3_read_bucket,
            s3_read_bucket_style,
            s3_read_signed,
            bucket_cdn,
            bucket_uploads,
            bucket_static,
            store_id,
            dual_store,
        })
    }

    pub fn store_for(&self, store_id: &str) -> Option<StoreSide> {
        if store_id == self.store_id {
            return Some(StoreSide::Primary);
        }
        match &self.dual_store {
            Some(dual) if dual.store_id == store_id => Some(StoreSide::Fallback),
            _ => None,
        }
    }

    pub fn relay_side(
        &self,
        token_store_id: Option<&str>,
        token_bucket: &str,
    ) -> Option<StoreSide> {
        let Some(dual) = self.dual_store.as_ref() else {
            return Some(StoreSide::Primary);
        };
        match token_store_id {
            Some(store_id) => self.store_for(store_id),
            None if token_bucket == self.bucket_uploads => Some(StoreSide::Primary),
            None if token_bucket == dual.bucket_uploads => Some(StoreSide::Fallback),
            None => None,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum StoreSide {
    Primary,
    Fallback,
}

impl DualStoreConfig {
    fn load(
        env: &EnvMap,
        primary_store_id: &str,
        [cdn, uploads, static_bucket]: [&String; 3],
    ) -> anyhow::Result<Option<Self>> {
        let enabled = parse_bool(
            "FLUXER_S3_DUAL_STORE_ENABLED",
            env.get("FLUXER_S3_DUAL_STORE_ENABLED").map(str::trim),
        )?
        .unwrap_or(false);
        if !enabled {
            return Ok(None);
        }
        let required = |name: &str| -> anyhow::Result<String> {
            env.get(name)
                .map(|v| v.trim().to_owned())
                .filter(|v| !v.is_empty())
                .ok_or_else(|| {
                    anyhow::anyhow!("{name} is required when FLUXER_S3_DUAL_STORE_ENABLED is true")
                })
        };
        let store_id = required("FLUXER_S3_FALLBACK_STORE_ID")?;
        if store_id == primary_store_id {
            anyhow::bail!("FLUXER_S3_FALLBACK_STORE_ID must differ from FLUXER_S3_STORE_ID");
        }
        let map = parse_bucket_map(&required("FLUXER_S3_FALLBACK_BUCKET_MAP")?)?;
        let mapped = |logical: &str, primary: &String| {
            map.iter()
                .find(|(name, _)| name == logical)
                .map(|(_, physical)| physical.clone())
                .unwrap_or_else(|| primary.clone())
        };
        Ok(Some(Self {
            store_id,
            endpoint: required("FLUXER_S3_FALLBACK_ENDPOINT")?,
            region: required("FLUXER_S3_FALLBACK_REGION")?,
            access_key_id: required("FLUXER_S3_FALLBACK_ACCESS_KEY_ID")?,
            secret_access_key: required("FLUXER_S3_FALLBACK_SECRET_ACCESS_KEY")?,
            force_path_style: parse_bool(
                "FLUXER_S3_FALLBACK_FORCE_PATH_STYLE",
                env.get("FLUXER_S3_FALLBACK_FORCE_PATH_STYLE"),
            )?
            .unwrap_or(true),
            reads_enabled: parse_bool(
                "FLUXER_S3_FALLBACK_READS_ENABLED",
                env.get("FLUXER_S3_FALLBACK_READS_ENABLED").map(str::trim),
            )?
            .unwrap_or(false),
            bucket_cdn: mapped("cdn", cdn),
            bucket_uploads: mapped("uploads", uploads),
            bucket_static: mapped("static", static_bucket),
        }))
    }
}

pub(crate) fn parse_bucket_map(value: &str) -> anyhow::Result<Vec<(String, String)>> {
    let mut entries: Vec<(String, String)> = Vec::new();
    for entry in value.split(',').map(str::trim).filter(|e| !e.is_empty()) {
        let Some((logical, physical)) = entry.split_once('=') else {
            anyhow::bail!("invalid bucket map entry {entry:?}, expected logical=physical");
        };
        let (logical, physical) = (logical.trim(), physical.trim());
        if logical.is_empty() || physical.is_empty() {
            anyhow::bail!("invalid bucket map entry {entry:?}, expected logical=physical");
        }
        if entries.iter().any(|(name, _)| name == logical) {
            anyhow::bail!("bucket map lists logical bucket {logical:?} twice");
        }
        entries.push((logical.to_owned(), physical.to_owned()));
    }
    Ok(entries)
}

impl MediaServingConfig {
    pub fn resident_cache_bytes(&self) -> usize {
        self.transform_cache_capacity_bytes.saturating_mul(2)
    }

    fn load(env: &EnvMap) -> anyhow::Result<Self> {
        let max_native_transforms = parse_usize(
            "FLUXER_MEDIA_PROXY_MAX_NATIVE_TRANSFORMS",
            env.get("FLUXER_MEDIA_PROXY_MAX_NATIVE_TRANSFORMS"),
            default_native_transform_concurrency(),
            1,
            128,
        )?;
        let transform_cache_capacity_bytes = parse_usize(
            "FLUXER_MEDIA_PROXY_TRANSFORM_CACHE_BYTES",
            env.get("FLUXER_MEDIA_PROXY_TRANSFORM_CACHE_BYTES"),
            256 * 1024 * 1024,
            0,
            4 * 1024 * 1024 * 1024,
        )?;
        let transform_cache_max_entry_bytes = parse_usize(
            "FLUXER_MEDIA_PROXY_TRANSFORM_CACHE_MAX_ENTRY_BYTES",
            env.get("FLUXER_MEDIA_PROXY_TRANSFORM_CACHE_MAX_ENTRY_BYTES"),
            64 * 1024 * 1024,
            0,
            512 * 1024 * 1024,
        )?;
        Ok(Self {
            max_native_transforms,
            worker_queue_capacity: parse_usize(
                "FLUXER_MEDIA_PROXY_WORKER_QUEUE_CAPACITY",
                env.get("FLUXER_MEDIA_PROXY_WORKER_QUEUE_CAPACITY"),
                max_native_transforms * 8,
                1,
                8192,
            )?,
            nsfw_service_endpoint: env
                .get("FLUXER_NSFW_SERVICE_ENDPOINT")
                .unwrap_or("")
                .to_owned(),
            nsfw_threshold: parse_f32(
                "FLUXER_MEDIA_PROXY_NSFW_THRESHOLD",
                env.get("FLUXER_MEDIA_PROXY_NSFW_THRESHOLD"),
                0.85,
                0.0,
                1.0,
            )?,
            transform_cache_capacity_bytes,
            transform_cache_max_entry_bytes,
            transform_cache_ttl_ms: parse_u64(
                "FLUXER_MEDIA_PROXY_TRANSFORM_CACHE_TTL_MS",
                env.get("FLUXER_MEDIA_PROXY_TRANSFORM_CACHE_TTL_MS"),
                120_000,
                0,
                60 * 60 * 1000,
            )?,
            transform_timeout_ms: parse_u64(
                "FLUXER_MEDIA_PROXY_TRANSFORM_TIMEOUT_MS",
                env.get("FLUXER_MEDIA_PROXY_TRANSFORM_TIMEOUT_MS"),
                15_000,
                1_000,
                120_000,
            )?,
            max_encode_frames: parse_usize(
                "FLUXER_MEDIA_PROXY_MAX_ENCODE_FRAMES",
                env.get("FLUXER_MEDIA_PROXY_MAX_ENCODE_FRAMES"),
                constants::MAX_ANIMATED_FRAMES_DEFAULT as usize,
                1,
                100_000,
            )? as u32,
            max_encode_duration_ms: parse_usize(
                "FLUXER_MEDIA_PROXY_MAX_ENCODE_DURATION_MS",
                env.get("FLUXER_MEDIA_PROXY_MAX_ENCODE_DURATION_MS"),
                30_000,
                100,
                10 * 60 * 1000,
            )? as u32,
        })
    }
}

impl UploadRelayConfig {
    fn load(env: &EnvMap, mode: DeploymentMode) -> anyhow::Result<Self> {
        let max_body_bytes = parse_u64(
            "FLUXER_MEDIA_PROXY_UPLOAD_RELAY_MAX_BODY_BYTES",
            env.get("FLUXER_MEDIA_PROXY_UPLOAD_RELAY_MAX_BODY_BYTES"),
            500 * 1024 * 1024,
            1,
            5 * 1024 * 1024 * 1024,
        )?;
        let spool_max_total_bytes = parse_u64(
            "FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SPOOL_MAX_TOTAL_BYTES",
            env.get("FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SPOOL_MAX_TOTAL_BYTES"),
            8 * 1024 * 1024 * 1024,
            0,
            256 * 1024 * 1024 * 1024,
        )?;
        anyhow::ensure!(
            max_body_bytes <= spool_max_total_bytes,
            "FLUXER_MEDIA_PROXY_UPLOAD_RELAY_MAX_BODY_BYTES must not exceed FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SPOOL_MAX_TOTAL_BYTES"
        );
        Ok(Self {
            secret: decode_upload_relay_secret(
                env.get("FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SECRET_BASE64"),
                mode,
            )?,
            max_body_bytes,
            s3_timeout_ms: parse_u64(
                "FLUXER_MEDIA_PROXY_UPLOAD_RELAY_S3_TIMEOUT_MS",
                env.get("FLUXER_MEDIA_PROXY_UPLOAD_RELAY_S3_TIMEOUT_MS"),
                900_000,
                1_000,
                60 * 60 * 1000,
            )?,
            buffered_retry_max_bytes: parse_u64(
                "FLUXER_MEDIA_PROXY_UPLOAD_RELAY_BUFFERED_RETRY_BYTES",
                env.get("FLUXER_MEDIA_PROXY_UPLOAD_RELAY_BUFFERED_RETRY_BYTES"),
                32 * 1024 * 1024,
                0,
                256 * 1024 * 1024,
            )?,
            buffered_retry_total_bytes: parse_u64(
                "FLUXER_MEDIA_PROXY_UPLOAD_RELAY_BUFFERED_RETRY_TOTAL_BYTES",
                env.get("FLUXER_MEDIA_PROXY_UPLOAD_RELAY_BUFFERED_RETRY_TOTAL_BYTES"),
                512 * 1024 * 1024,
                0,
                8 * 1024 * 1024 * 1024,
            )?,
            spool_dir: env
                .get("FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SPOOL_DIR")
                .map(PathBuf::from)
                .unwrap_or_else(std::env::temp_dir),
            spool_chunk_bytes: parse_usize(
                "FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SPOOL_CHUNK_BYTES",
                env.get("FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SPOOL_CHUNK_BYTES"),
                1024 * 1024,
                64 * 1024,
                64 * 1024 * 1024,
            )?,
            spool_max_total_bytes,
        })
    }
}

impl CorsConfig {
    fn load(env: &EnvMap, mode: DeploymentMode) -> anyhow::Result<Self> {
        if matches!(mode, DeploymentMode::Static | DeploymentMode::Relay) {
            return Ok(Self {
                mode: PolicyMode::Off,
                allowed_origins: Vec::new(),
            });
        }
        let cors_mode = parse_policy_mode(
            "FLUXER_MEDIA_PROXY_CORS_MODE",
            env.get("FLUXER_MEDIA_PROXY_CORS_MODE"),
        )?;
        let allowed_origins = parse_allowed_origins(
            "FLUXER_MEDIA_PROXY_CORS_ALLOWED_ORIGINS",
            env.get("FLUXER_MEDIA_PROXY_CORS_ALLOWED_ORIGINS"),
        )?;
        anyhow::ensure!(
            cors_mode == PolicyMode::Off || !allowed_origins.is_empty(),
            "FLUXER_MEDIA_PROXY_CORS_ALLOWED_ORIGINS is required when FLUXER_MEDIA_PROXY_CORS_MODE is report or enforce"
        );
        Ok(Self {
            mode: cors_mode,
            allowed_origins,
        })
    }
}

impl AttachmentSignatureConfig {
    fn load(env: &EnvMap, mode: DeploymentMode) -> anyhow::Result<Self> {
        if matches!(mode, DeploymentMode::Static | DeploymentMode::Relay) {
            return Ok(Self {
                mode: PolicyMode::Off,
                secrets: Vec::new(),
            });
        }
        let signature_mode = parse_policy_mode(
            "FLUXER_MEDIA_PROXY_ATTACHMENT_SIGNATURE_MODE",
            env.get("FLUXER_MEDIA_PROXY_ATTACHMENT_SIGNATURE_MODE"),
        )?;
        let secrets = parse_attachment_url_secrets(
            "FLUXER_MEDIA_PROXY_ATTACHMENT_URL_SECRETS_BASE64",
            env.get("FLUXER_MEDIA_PROXY_ATTACHMENT_URL_SECRETS_BASE64"),
        )?;
        anyhow::ensure!(
            signature_mode == PolicyMode::Off || !secrets.is_empty(),
            "FLUXER_MEDIA_PROXY_ATTACHMENT_URL_SECRETS_BASE64 is required when FLUXER_MEDIA_PROXY_ATTACHMENT_SIGNATURE_MODE is report or enforce"
        );
        Ok(Self {
            mode: signature_mode,
            secrets,
        })
    }
}
