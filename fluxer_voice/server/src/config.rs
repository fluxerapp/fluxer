// SPDX-License-Identifier: AGPL-3.0-or-later

use std::fmt;
use std::net::SocketAddr;
use std::path::PathBuf;
use std::str::FromStr;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Duration;

use fluxer_common::config::{EnvMap, parse_bool, parse_number, resolve_env_files};
use fluxer_common::secret::SecretString;
use fluxer_voice_protocol::direct::{
    DirectIceUrlKind, VOICE_DIRECT_ATTEMPTS_MAX_CEILING, VOICE_DIRECT_ATTEMPTS_MAX_DEFAULT,
    VOICE_DIRECT_ATTEMPTS_MAX_MIN, VOICE_DIRECT_ICE_SERVERS_MAX, VOICE_DIRECT_ICE_TTL_S_DEFAULT,
    VOICE_DIRECT_ICE_TTL_S_MAX, VOICE_DIRECT_ICE_TTL_S_MIN, VOICE_DIRECT_ICE_URLS_MAX,
    VOICE_DIRECT_PROBE_MS_DEFAULT, VOICE_DIRECT_PROBE_MS_MAX, VOICE_DIRECT_PROBE_MS_MIN,
    VOICE_DIRECT_STANDBY_MS_MAX, voice_direct_ice_url_parse,
};
use fluxer_voice_protocol::media_contract::KEYFRAME_STREAM_LEN_MAX;
use fluxer_voice_protocol::migrate::control::MigrateMode;
use ipnet::IpNet;
use url::Url;

use crate::budget::{BudgetOverrides, HostFacts, NodeBudget, SESSIONS_FLOOR};
use crate::channel::caps::{
    CAMERA_INGRESS_BYTES_PER_SECOND_HARD_MAX, camera_ingress_bytes_per_second,
};
use crate::limits::{
    CAMERA_BITRATE_BPS_DEFAULT, CAMERA_FRAMERATE_MAX, CHANNEL_BITRATE_CEILING_BPS_DEFAULT,
    CHANNEL_BITRATE_CEILING_BPS_MAX, CHANNEL_BITRATE_CEILING_BPS_MIN, INGRESS_BPS_MAX_DEFAULT,
    SCREEN_BITRATE_BPS_DEFAULT, SCREEN_FRAMERATE_MAX, SCREEN_INGRESS_BYTES_PER_SECOND_MIN,
    SCREEN_INGRESS_PACKETS_PER_SECOND_DEFAULT, TOTAL_INGRESS_PACKETS_PER_SECOND_DEFAULT,
};
use crate::qos::ladder::LadderTimings;
use crate::qos::mode::QosMode;
use crate::sfu::egress_budget::EGRESS_BPS_MAX_DEFAULT;
use crate::sfu::ingress_limit::{
    AUDIO_BYTES_PER_SEC, SCREEN_VIDEO_BYTES_PER_SEC, SCREEN_VIDEO_PACKETS_PER_SEC,
    TOTAL_BYTES_PER_SEC, TOTAL_PACKETS_PER_SEC,
};

pub const ENV_PREFIX: &str = "FLUXER_VOICE_SERVER_";

pub const API_SECRET_BYTES_MIN: usize = 32;
pub const ROOM_CAP_MIN: u32 = 2;

const DEFAULT_HTTP_BIND: &str = "127.0.0.1:7890";
const DEFAULT_ADMIN_BIND: &str = "127.0.0.1:7891";
const DEFAULT_QUIC_BIND: &str = "[::]:7900";
const DEFAULT_TRUSTED_PROXIES: &str = "127.0.0.1/32,::1/128";
const DEFAULT_KEYFRAME_BUFFER_BYTES: u64 = 128 * 1024 * 1024;
const DEFAULT_DRAIN_TIMEOUT: Duration = Duration::from_secs(15 * 60);
const DEFAULT_ROOM_AUDIO_FORWARD_MAX: u32 = 32;
pub const DEFAULT_PRE_IDENTIFY_TIMEOUT: Duration = Duration::from_secs(2);
const PRE_IDENTIFY_TIMEOUT_MAX: Duration = Duration::from_secs(29);

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ConfigError {
    pub key: String,
    pub message: String,
}

impl fmt::Display for ConfigError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&self.message)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ConfigErrors(pub Vec<ConfigError>);

impl ConfigErrors {
    pub fn has_key(&self, key: &str) -> bool {
        let name = env_name(key);
        self.0.iter().any(|error| error.key == name)
    }
}

impl fmt::Display for ConfigErrors {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        for (index, error) in self.0.iter().enumerate() {
            if index > 0 {
                formatter.write_str("\n")?;
            }
            fmt::Display::fmt(error, formatter)?;
        }
        Ok(())
    }
}

impl std::error::Error for ConfigErrors {}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ClientIpSource {
    Peer,
    Xff,
    ProxyProtocol,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TlsMode {
    CertificateHash,
    WebPki {
        cert_file: PathBuf,
        key_file: PathBuf,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct IngressLimits {
    pub audio_bytes_per_second: u64,
    pub audio_packets_per_second: u64,
    pub camera_bytes_per_second: u64,
    pub camera_packets_per_second: u64,
    pub screen_video_bytes_per_second: u64,
    pub screen_video_packets_per_second: u64,
    pub total_bytes_per_second: u64,
    pub total_packets_per_second: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SourceCeiling {
    pub bitrate_bps: u32,
    pub framerate: u32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct VideoCeilings {
    pub channel_bitrate_bps: u32,
    pub camera: SourceCeiling,
    pub screen: SourceCeiling,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct StandardScreen {
    pub bitrate_bps: u32,
    pub framerate: u32,
    pub height: u32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct QosConfig {
    pub mode: QosMode,
    pub protected_share_max_percent: u8,
    pub ingress_reserve_percent: u8,
    pub session_reserve_percent: u8,
    pub attestation_streams_max: u32,
    pub standard_screen: StandardScreen,
    pub camera_legacy_bitrate_bps: u32,
    pub camera_ingress_bytes_per_second_max: u64,
    pub ladder: LadderTimings,
}

pub const CAMERA_BITRATE_BPS_LEGACY: u32 = CAMERA_BITRATE_BPS_DEFAULT;
pub const VIDEO_CEILING_CAMERA_BITRATE_BPS_DEFAULT: u32 = 8_000_000;
pub const QOS_PROTECTED_SHARE_MAX_PERCENT_DEFAULT: u8 = 40;
pub const QOS_INGRESS_RESERVE_PERCENT_DEFAULT: u8 = 10;
pub const QOS_SESSION_RESERVE_PERCENT_DEFAULT: u8 = 2;
pub const QOS_ATTESTATION_STREAMS_MAX_DEFAULT: u32 = 64;
pub const QOS_ATTESTATION_STREAMS_MAX_CEILING: u32 = 1_024;
pub const QOS_STANDARD_SCREEN_BITRATE_BPS_DEFAULT: u32 = 9_000_000;
pub const QOS_STANDARD_SCREEN_FRAMERATE_DEFAULT: u32 = 30;
pub const QOS_STANDARD_SCREEN_HEIGHT_DEFAULT: u32 = 720;

impl Default for QosConfig {
    fn default() -> Self {
        Self {
            mode: QosMode::Observe,
            protected_share_max_percent: QOS_PROTECTED_SHARE_MAX_PERCENT_DEFAULT,
            ingress_reserve_percent: QOS_INGRESS_RESERVE_PERCENT_DEFAULT,
            session_reserve_percent: QOS_SESSION_RESERVE_PERCENT_DEFAULT,
            attestation_streams_max: QOS_ATTESTATION_STREAMS_MAX_DEFAULT,
            standard_screen: StandardScreen {
                bitrate_bps: QOS_STANDARD_SCREEN_BITRATE_BPS_DEFAULT,
                framerate: QOS_STANDARD_SCREEN_FRAMERATE_DEFAULT,
                height: QOS_STANDARD_SCREEN_HEIGHT_DEFAULT,
            },
            camera_legacy_bitrate_bps: CAMERA_BITRATE_BPS_LEGACY,
            camera_ingress_bytes_per_second_max: CAMERA_INGRESS_BYTES_PER_SECOND_HARD_MAX,
            ladder: LadderTimings::default(),
        }
    }
}

#[derive(Clone, Debug)]
pub struct DirectConfig {
    pub enabled: bool,
    pub turn_urls: Vec<String>,
    pub turn_secret: Option<SecretString>,
    pub stun_urls: Vec<String>,
    pub ice_ttl_s: u32,
    pub probe_ms: u32,
    pub attempts_max: u32,
    pub standby_ms: u32,
    live: Arc<AtomicBool>,
}

impl Default for DirectConfig {
    fn default() -> Self {
        Self {
            enabled: false,
            turn_urls: Vec::new(),
            turn_secret: None,
            stun_urls: Vec::new(),
            ice_ttl_s: VOICE_DIRECT_ICE_TTL_S_DEFAULT,
            probe_ms: VOICE_DIRECT_PROBE_MS_DEFAULT,
            attempts_max: VOICE_DIRECT_ATTEMPTS_MAX_DEFAULT,
            standby_ms: VOICE_DIRECT_STANDBY_MS_MAX,
            live: Arc::new(AtomicBool::new(true)),
        }
    }
}

impl DirectConfig {
    pub fn relays(&self) -> bool {
        !self.turn_urls.is_empty() && self.turn_secret.is_some()
    }

    pub fn live(&self) -> bool {
        self.live.load(Ordering::Acquire)
    }

    pub fn set_live(&self, enabled: bool) -> bool {
        self.live.swap(enabled, Ordering::AcqRel) != enabled
    }

    pub fn usable(&self) -> bool {
        self.enabled && self.live() && (self.relays() || !self.stun_urls.is_empty())
    }
}

#[derive(Clone, Debug)]
pub struct Config {
    pub region_id: String,
    pub server_id: String,
    pub api_key: String,
    pub api_secret: SecretString,
    pub api_secret_previous: Option<SecretString>,
    pub events_url: Option<Url>,
    pub node_url: Option<Url>,
    pub production: bool,
    pub http_bind: SocketAddr,
    pub http_allow_public: bool,
    pub admin_bind: SocketAddr,
    pub client_ip_source: ClientIpSource,
    pub trusted_proxies: Vec<IpNet>,
    pub quic_bind: SocketAddr,
    pub quic_public_host: String,
    pub quic_public_port: u16,
    pub tls: TlsMode,
    pub metrics_token: SecretString,
    pub budget: NodeBudget,
    pub pre_identify_timeout: Duration,
    pub keyframe_buffer_bytes: u64,
    pub ingress: IngressLimits,
    pub video_ceilings: VideoCeilings,
    pub egress_bps_max: Option<u64>,
    pub ingress_bps_max: u64,
    pub drain_timeout: Duration,
    pub qlog_dir: Option<PathBuf>,
    pub room_users_max: Option<u32>,
    pub room_connections_max: Option<u32>,
    pub room_audio_forward_max: u32,
    pub camera_publishers_max: Option<u32>,
    pub qos: QosConfig,
    pub migrate_mode: MigrateMode,
    pub direct: DirectConfig,
}

pub fn env_name(key: &str) -> String {
    format!("{ENV_PREFIX}{key}")
}

const PATH_KEYS: [&str; 2] = ["TLS_CERT_FILE", "TLS_KEY_FILE"];

pub fn resolve_env(vars: Vec<(String, String)>) -> anyhow::Result<EnvMap> {
    let is_path = |key: &str| PATH_KEYS.iter().any(|path| env_name(path) == key);
    let (paths, rest): (Vec<_>, Vec<_>) = vars.into_iter().partition(|(key, _)| is_path(key));
    let mut resolved = resolve_env_files(rest).map_err(anyhow::Error::msg)?;
    resolved.extend(paths);
    Ok(EnvMap::from_pairs(resolved))
}

fn validate_unbracketed_host(value: &str) -> Result<(), &'static str> {
    if value.starts_with('[') || value.ends_with(']') {
        return Err("must not use IPv6 brackets");
    }
    if let Ok(address) = value.parse::<std::net::IpAddr>() {
        return if address.to_string() == value {
            Ok(())
        } else {
            Err("must use canonical IP address form")
        };
    }
    match url::Host::parse(value) {
        Ok(host @ url::Host::Domain(_)) if host.to_string() == value => Ok(()),
        _ => Err("must be a canonical DNS name or IP address"),
    }
}

struct Reader<'a> {
    env: &'a EnvMap,
    errors: Vec<ConfigError>,
}

impl<'a> Reader<'a> {
    fn raw(&self, key: &str) -> Option<&'a str> {
        self.env.get(&env_name(key)).map(str::trim)
    }

    fn fail(&mut self, key: &str, message: impl fmt::Display) {
        let name = env_name(key);
        self.errors.push(ConfigError {
            message: format!("{name} {message}"),
            key: name,
        });
    }

    fn fail_message(&mut self, key: &str, error: anyhow::Error) {
        self.errors.push(ConfigError {
            key: env_name(key),
            message: error.to_string(),
        });
    }

    fn required(&mut self, key: &str) -> String {
        match self.raw(key) {
            Some(value) => value.to_owned(),
            None => {
                self.fail(key, "is required");
                String::new()
            }
        }
    }

    fn optional(&self, key: &str) -> Option<String> {
        self.raw(key).map(str::to_owned)
    }

    fn number<T>(&mut self, key: &str, default: T, min: T, max: T) -> T
    where
        T: FromStr + PartialOrd + fmt::Display + Copy,
    {
        match parse_number(&env_name(key), self.raw(key), default, min, max) {
            Ok(value) => value,
            Err(error) => {
                self.fail_message(key, error);
                default
            }
        }
    }

    fn optional_number<T>(&mut self, key: &str, min: T, max: T) -> Option<T>
    where
        T: FromStr + PartialOrd + fmt::Display + Copy,
    {
        let raw = self.raw(key)?;
        match parse_number(&env_name(key), Some(raw), min, min, max) {
            Ok(value) => Some(value),
            Err(error) => {
                self.fail_message(key, error);
                None
            }
        }
    }

    fn bool(&mut self, key: &str, default: bool) -> bool {
        match parse_bool(&env_name(key), self.raw(key)) {
            Ok(value) => value.unwrap_or(default),
            Err(error) => {
                self.fail_message(key, error);
                default
            }
        }
    }

    fn socket_addr(&mut self, key: &str, default: &str) -> Option<SocketAddr> {
        let raw = self.raw(key).unwrap_or(default);
        match raw.parse::<SocketAddr>() {
            Ok(addr) => Some(addr),
            Err(_) => {
                self.fail(
                    key,
                    format_args!("must be an IP address and port, got {raw}"),
                );
                None
            }
        }
    }

    fn url(&mut self, key: &str) -> Option<Url> {
        let raw = self.raw(key)?;
        match Url::parse(raw) {
            Ok(url) if matches!(url.scheme(), "http" | "https") && url.has_host() => Some(url),
            _ => {
                self.fail(key, "must be an http or https URL");
                None
            }
        }
    }

    fn secret(&mut self, key: &str, required: bool) -> Option<SecretString> {
        let Some(raw) = self.raw(key) else {
            if required {
                self.fail(key, "is required");
            }
            return None;
        };
        if raw.len() < API_SECRET_BYTES_MIN {
            self.fail(
                key,
                format_args!("must be at least {API_SECRET_BYTES_MIN} bytes"),
            );
        }
        Some(SecretString::new(raw.to_owned()))
    }
}

impl Config {
    pub fn from_env(env: &EnvMap) -> Result<Self, ConfigErrors> {
        Self::from_env_on(env, HostFacts::probe())
    }

    pub fn production_node_problems(&self) -> Vec<String> {
        let mut problems = Vec::new();
        if !self.production {
            problems.push(format!(
                "{} must be true on a production node",
                env_name("PRODUCTION")
            ));
        }
        if self.qlog_dir.is_some() {
            problems.push(format!(
                "{} must be unset on a production node, qlog writes a trace of every connection with its client address",
                env_name("QLOG_DIR")
            ));
        }
        problems
    }

    pub fn from_env_on(env: &EnvMap, host: HostFacts) -> Result<Self, ConfigErrors> {
        let mut reader = Reader {
            env,
            errors: Vec::new(),
        };
        let config = read(&mut reader, host);
        if reader.errors.is_empty() {
            Ok(config)
        } else {
            Err(ConfigErrors(reader.errors))
        }
    }

    pub fn egress_budget_bps(&self) -> u64 {
        self.egress_bps_max.unwrap_or(EGRESS_BPS_MAX_DEFAULT)
    }
}

pub fn admin_bind_from_env(env: &EnvMap) -> Result<SocketAddr, ConfigErrors> {
    let mut reader = Reader {
        env,
        errors: Vec::new(),
    };
    match read_admin_bind(&mut reader) {
        Some(bind) if reader.errors.is_empty() => Ok(bind),
        _ => Err(ConfigErrors(reader.errors)),
    }
}

fn read_admin_bind(reader: &mut Reader<'_>) -> Option<SocketAddr> {
    let admin_bind = reader.socket_addr("ADMIN_BIND", DEFAULT_ADMIN_BIND);
    if let Some(bind) = admin_bind
        && !bind.ip().is_loopback()
    {
        reader.fail("ADMIN_BIND", "must be a loopback address");
    }
    admin_bind
}

fn read(reader: &mut Reader<'_>, host: HostFacts) -> Config {
    let region_id = reader.required("REGION_ID");
    let server_id = reader.required("SERVER_ID");
    let api_key = reader.required("API_KEY");
    let api_secret = reader
        .secret("API_SECRET", true)
        .unwrap_or_else(|| SecretString::new(String::new()));
    let api_secret_previous = reader.secret("API_SECRET_PREVIOUS", false);
    let events_url = reader.url("EVENTS_URL");
    let node_url = reader.url("NODE_URL");

    let production = reader.bool("PRODUCTION", false);
    let (http_bind, http_allow_public, admin_bind) = read_binds(reader);
    let client_ip_source = read_client_ip_source(reader);
    if production && client_ip_source == ClientIpSource::Peer && !http_allow_public {
        reader.fail(
            "CLIENT_IP_SOURCE",
            format_args!(
                "must be xff or proxy_protocol when {} is true, behind a local proxy every client shares one admission bucket",
                env_name("PRODUCTION")
            ),
        );
    }
    if production {
        for (key, url) in [("EVENTS_URL", &events_url), ("NODE_URL", &node_url)] {
            if url.is_none() && reader.raw(key).is_none() {
                reader.fail(
                    key,
                    format_args!("is required when {} is true", env_name("PRODUCTION")),
                );
            }
        }
    }
    let trusted_proxies = read_trusted_proxies(reader);

    let quic_bind = reader.socket_addr("QUIC_BIND", DEFAULT_QUIC_BIND);
    if quic_bind.is_some_and(|bind| bind.port() == 0) {
        reader.fail("QUIC_BIND", "must have a port above 0");
    }
    let quic_bind = quic_bind.unwrap_or_else(|| SocketAddr::from(([0u16; 8], 7900)));
    let quic_public_host = reader.required("QUIC_PUBLIC_HOST");
    if !quic_public_host.is_empty()
        && let Err(message) = validate_unbracketed_host(&quic_public_host)
    {
        reader.fail("QUIC_PUBLIC_HOST", message);
    }
    let quic_public_port = reader.number("QUIC_PUBLIC_PORT", quic_bind.port(), 1, u16::MAX);
    let tls = read_tls(reader);
    let metrics_token = reader
        .secret("METRICS_TOKEN", true)
        .unwrap_or_else(|| SecretString::new(String::new()));

    let keyframe_buffer_bytes = reader.number(
        "KEYFRAME_BUFFER_BYTES",
        DEFAULT_KEYFRAME_BUFFER_BYTES,
        KEYFRAME_STREAM_LEN_MAX as u64,
        1024 * 1024 * 1024,
    );
    let budget = read_budget(reader, host, keyframe_buffer_bytes);
    let pre_identify_timeout = read_pre_identify_timeout(reader);
    let ingress = read_ingress(reader);
    let video_ceilings = read_video_ceilings(reader);
    let qos = read_qos(reader, &video_ceilings);
    check_ceilings_fit_ingress(reader, &ingress, &video_ceilings, &qos);
    let egress_bps_max = reader.optional_number("EGRESS_BPS_MAX", 1_000_000u64, 400_000_000_000);
    let ingress_bps_max = reader.number(
        "INGRESS_BPS_MAX",
        egress_bps_max.map_or(INGRESS_BPS_MAX_DEFAULT, |egress| {
            egress.min(INGRESS_BPS_MAX_DEFAULT)
        }),
        1_000_000,
        400_000_000_000,
    );
    check_ingress_budget(reader, &video_ceilings, ingress_bps_max, egress_bps_max);
    let drain_timeout = read_drain_timeout(reader);
    let migrate_mode = read_migrate_mode(reader);
    let qlog_dir = reader.optional("QLOG_DIR").map(PathBuf::from);
    let room_connections_hard_max = budget.room_connections_hard_max;
    let room_users_max =
        reader.optional_number("ROOM_USERS_MAX", ROOM_CAP_MIN, room_connections_hard_max);
    let room_connections_max = reader.optional_number(
        "ROOM_CONNECTIONS_MAX",
        ROOM_CAP_MIN,
        room_connections_hard_max,
    );
    let room_audio_forward_max = reader.number(
        "ROOM_AUDIO_FORWARD_MAX",
        DEFAULT_ROOM_AUDIO_FORWARD_MAX,
        1,
        room_connections_hard_max,
    );
    let camera_publishers_max =
        reader.optional_number("CAMERA_PUBLISHERS_MAX", 1, room_connections_hard_max);
    let direct = read_direct(reader);

    Config {
        region_id,
        server_id,
        api_key,
        api_secret,
        api_secret_previous,
        events_url,
        node_url,
        production,
        http_bind,
        http_allow_public,
        admin_bind,
        client_ip_source,
        trusted_proxies,
        quic_bind,
        quic_public_host,
        quic_public_port,
        tls,
        metrics_token,
        budget,
        pre_identify_timeout,
        keyframe_buffer_bytes,
        ingress,
        video_ceilings,
        egress_bps_max,
        ingress_bps_max,
        drain_timeout,
        qlog_dir,
        room_users_max,
        room_connections_max,
        room_audio_forward_max,
        camera_publishers_max,
        qos,
        migrate_mode,
        direct,
    }
}

fn clamped(reader: &mut Reader<'_>, key: &str, default: u32, min: u32, max: u32) -> u32 {
    reader.number(key, default, 0, u32::MAX).clamp(min, max)
}

fn read_ice_urls(reader: &mut Reader<'_>, key: &str, kind: DirectIceUrlKind) -> Vec<String> {
    let Some(raw) = reader.raw(key) else {
        return Vec::new();
    };
    let urls: Vec<String> = raw
        .split(',')
        .map(str::trim)
        .filter(|url| !url.is_empty())
        .map(str::to_owned)
        .collect();
    let parsed: Vec<_> = urls
        .iter()
        .filter_map(|url| voice_direct_ice_url_parse(url))
        .filter(|(parsed, _)| *parsed == kind)
        .map(|(_, address)| address)
        .collect();
    let valid = urls.len() <= VOICE_DIRECT_ICE_URLS_MAX && parsed.len() == urls.len();
    if !valid {
        let name = match kind {
            DirectIceUrlKind::Stun => "stun:",
            DirectIceUrlKind::Turn => "turn:",
        };
        reader.fail(
            key,
            format_args!(
                "must be a comma separated list of at most {VOICE_DIRECT_ICE_URLS_MAX} {name} URLs with an IP literal and a port, over UDP"
            ),
        );
        return Vec::new();
    }
    urls
}

fn read_direct(reader: &mut Reader<'_>) -> DirectConfig {
    let enabled = reader.bool("DIRECT_ENABLED", false);
    let turn_urls = read_ice_urls(reader, "DIRECT_TURN_URLS", DirectIceUrlKind::Turn);
    let stun_urls = read_ice_urls(reader, "DIRECT_STUN_URLS", DirectIceUrlKind::Stun);
    let turn_secret = reader.secret("DIRECT_TURN_SECRET", false);
    if !turn_urls.is_empty() && turn_secret.is_none() {
        reader.fail(
            "DIRECT_TURN_SECRET",
            format_args!("is required when {} is set", env_name("DIRECT_TURN_URLS")),
        );
    }
    if enabled && turn_urls.is_empty() && stun_urls.is_empty() {
        reader.fail(
            "DIRECT_ENABLED",
            format_args!(
                "needs {} or {}",
                env_name("DIRECT_TURN_URLS"),
                env_name("DIRECT_STUN_URLS")
            ),
        );
    }
    const _: () = assert!(VOICE_DIRECT_ICE_SERVERS_MAX >= 2);
    DirectConfig {
        live: Arc::new(AtomicBool::new(false)),
        enabled,
        turn_urls,
        turn_secret,
        stun_urls,
        ice_ttl_s: clamped(
            reader,
            "DIRECT_ICE_TTL_S",
            VOICE_DIRECT_ICE_TTL_S_DEFAULT,
            VOICE_DIRECT_ICE_TTL_S_MIN,
            VOICE_DIRECT_ICE_TTL_S_MAX,
        ),
        probe_ms: clamped(
            reader,
            "DIRECT_PROBE_MS",
            VOICE_DIRECT_PROBE_MS_DEFAULT,
            VOICE_DIRECT_PROBE_MS_MIN,
            VOICE_DIRECT_PROBE_MS_MAX,
        ),
        attempts_max: clamped(
            reader,
            "DIRECT_ATTEMPTS_MAX",
            VOICE_DIRECT_ATTEMPTS_MAX_DEFAULT,
            VOICE_DIRECT_ATTEMPTS_MAX_MIN,
            VOICE_DIRECT_ATTEMPTS_MAX_CEILING,
        ),
        standby_ms: clamped(
            reader,
            "DIRECT_STANDBY_MS",
            VOICE_DIRECT_STANDBY_MS_MAX,
            0,
            VOICE_DIRECT_STANDBY_MS_MAX,
        ),
    }
}

fn read_migrate_mode(reader: &mut Reader<'_>) -> MigrateMode {
    match reader.raw("MIGRATE_MODE") {
        None => MigrateMode::Manual,
        Some(raw) => MigrateMode::from_wire_value(raw).unwrap_or_else(|| {
            reader.fail("MIGRATE_MODE", "must be off, manual or auto");
            MigrateMode::Manual
        }),
    }
}

fn read_qos(reader: &mut Reader<'_>, ceilings: &VideoCeilings) -> QosConfig {
    let mode = match reader.raw("QOS_MODE") {
        None => QosMode::Observe,
        Some(raw) => QosMode::parse(raw).unwrap_or_else(|| {
            reader.fail("QOS_MODE", "must be off, observe, hint or enforce");
            QosMode::Observe
        }),
    };
    let defaults = LadderTimings::default();
    let pace_permille = reader.number(
        "QOS_PACE_RATIO_PERMILLE",
        defaults.pace_permille,
        1_050,
        3_000,
    );
    let police_permille = reader.number(
        "QOS_POLICE_RATIO_PERMILLE",
        defaults.police_permille,
        1_100,
        5_000,
    );
    let gross_permille = reader.number(
        "QOS_GROSS_RATIO_PERMILLE",
        defaults.gross_permille,
        1_500,
        10_000,
    );
    if police_permille < pace_permille {
        reader.fail(
            "QOS_POLICE_RATIO_PERMILLE",
            format_args!("must be at least {}", env_name("QOS_PACE_RATIO_PERMILLE")),
        );
    }
    if gross_permille < police_permille {
        reader.fail(
            "QOS_GROSS_RATIO_PERMILLE",
            format_args!("must be at least {}", env_name("QOS_POLICE_RATIO_PERMILLE")),
        );
    }
    let revoke_cooldown_ms = reader.number(
        "QOS_REVOKE_COOLDOWN_MS",
        defaults.revoke_cooldown_ms,
        1_000,
        600_000,
    );
    let revoke_cooldown_max_ms = reader.number(
        "QOS_REVOKE_COOLDOWN_MAX_MS",
        defaults.revoke_cooldown_max_ms,
        1_000,
        3_600_000,
    );
    if revoke_cooldown_max_ms < revoke_cooldown_ms {
        reader.fail(
            "QOS_REVOKE_COOLDOWN_MAX_MS",
            format_args!("must be at least {}", env_name("QOS_REVOKE_COOLDOWN_MS")),
        );
    }
    let ladder = LadderTimings {
        grace_camera_ms: reader.number(
            "QOS_GRACE_CAMERA_MS",
            defaults.grace_camera_ms,
            500,
            30_000,
        ),
        grace_screen_ms: reader.number(
            "QOS_GRACE_SCREEN_MS",
            defaults.grace_screen_ms,
            500,
            30_000,
        ),
        grace_native_screen_ms: reader.number(
            "QOS_GRACE_NATIVE_SCREEN_MS",
            defaults.grace_native_screen_ms,
            500,
            60_000,
        ),
        pace_permille,
        police_permille,
        gross_permille,
        revoke_cooldown_ms,
        revoke_cooldown_max_ms,
        limits_dwell_ms: reader.number(
            "QOS_LIMITS_DWELL_MS",
            defaults.limits_dwell_ms,
            1_000,
            120_000,
        ),
        ..defaults
    };
    let camera_legacy_bitrate_bps = if reader.raw("VIDEO_CEILING_CAMERA_BITRATE_BPS").is_some() {
        ceilings.camera.bitrate_bps
    } else {
        ceilings.camera.bitrate_bps.min(CAMERA_BITRATE_BPS_LEGACY)
    };
    QosConfig {
        mode,
        protected_share_max_percent: reader.number(
            "QOS_PROTECTED_SHARE_MAX_PERCENT",
            QOS_PROTECTED_SHARE_MAX_PERCENT_DEFAULT,
            0,
            100,
        ),
        ingress_reserve_percent: reader.number(
            "QOS_INGRESS_RESERVE_PERCENT",
            QOS_INGRESS_RESERVE_PERCENT_DEFAULT,
            0,
            50,
        ),
        session_reserve_percent: reader.number(
            "QOS_SESSION_RESERVE_PERCENT",
            QOS_SESSION_RESERVE_PERCENT_DEFAULT,
            0,
            50,
        ),
        attestation_streams_max: reader.number(
            "QOS_ATTESTATION_STREAMS_MAX",
            QOS_ATTESTATION_STREAMS_MAX_DEFAULT,
            0,
            QOS_ATTESTATION_STREAMS_MAX_CEILING,
        ),
        standard_screen: StandardScreen {
            bitrate_bps: reader.number(
                "QOS_STANDARD_SCREEN_BITRATE_BPS",
                QOS_STANDARD_SCREEN_BITRATE_BPS_DEFAULT.min(ceilings.screen.bitrate_bps),
                150_000,
                ceilings.screen.bitrate_bps.max(150_000),
            ),
            framerate: reader.number(
                "QOS_STANDARD_SCREEN_FRAMERATE",
                QOS_STANDARD_SCREEN_FRAMERATE_DEFAULT.min(ceilings.screen.framerate),
                5,
                ceilings.screen.framerate.max(5),
            ),
            height: reader.number(
                "QOS_STANDARD_SCREEN_HEIGHT",
                QOS_STANDARD_SCREEN_HEIGHT_DEFAULT,
                180,
                4_320,
            ),
        },
        camera_legacy_bitrate_bps,
        camera_ingress_bytes_per_second_max: CAMERA_INGRESS_BYTES_PER_SECOND_HARD_MAX,
        ladder,
    }
}

fn read_budget(reader: &mut Reader<'_>, host: HostFacts, keyframe_buffer_bytes: u64) -> NodeBudget {
    let envelope = host.sessions_envelope(keyframe_buffer_bytes);
    let sessions = reader.optional_number("MAX_SESSIONS", SESSIONS_FLOOR, envelope);
    let sessions_max = sessions.unwrap_or(envelope);
    let shards = reader.optional_number("SHARDS", 1, host.shards_max(sessions_max));
    let pending_sockets = reader.optional_number(
        "PENDING_SOCKETS_MAX",
        1,
        host.pending_sockets_max(keyframe_buffer_bytes),
    );
    let room_connections_hard_max = read_room_connections_hard_max(reader, sessions_max);
    NodeBudget::plan(
        host,
        keyframe_buffer_bytes,
        BudgetOverrides {
            sessions,
            shards,
            pending_sockets,
            room_connections_hard_max,
        },
    )
}

fn read_room_connections_hard_max(reader: &mut Reader<'_>, sessions_max: usize) -> Option<u32> {
    let sessions_max = u32::try_from(sessions_max).unwrap_or(u32::MAX);
    let hard_max = reader.optional_number("ROOM_CONNECTIONS_HARD_MAX", ROOM_CAP_MIN, u32::MAX)?;
    if hard_max > sessions_max {
        reader.fail(
            "ROOM_CONNECTIONS_HARD_MAX",
            format_args!(
                "must be at most the node's session envelope {} ({sessions_max}), got {hard_max}",
                env_name("MAX_SESSIONS")
            ),
        );
        return None;
    }
    Some(hard_max)
}

fn read_binds(reader: &mut Reader<'_>) -> (SocketAddr, bool, SocketAddr) {
    let fallback_http = SocketAddr::from(([127, 0, 0, 1], 7890));
    let fallback_admin = SocketAddr::from(([127, 0, 0, 1], 7891));
    let http_allow_public = reader.bool("HTTP_ALLOW_PUBLIC", false);
    let http_bind = reader.socket_addr("HTTP_BIND", DEFAULT_HTTP_BIND);
    if let Some(bind) = http_bind
        && !bind.ip().is_loopback()
        && !http_allow_public
    {
        reader.fail(
            "HTTP_BIND",
            format_args!(
                "must be a loopback address unless {} is true",
                env_name("HTTP_ALLOW_PUBLIC")
            ),
        );
    }
    let admin_bind = read_admin_bind(reader);
    if let (Some(http), Some(admin)) = (http_bind, admin_bind)
        && http.port() == admin.port()
        && (http.ip() == admin.ip() || http.ip().is_unspecified())
    {
        reader.fail(
            "ADMIN_BIND",
            format_args!("must differ from {}", env_name("HTTP_BIND")),
        );
    }
    (
        http_bind.unwrap_or(fallback_http),
        http_allow_public,
        admin_bind.unwrap_or(fallback_admin),
    )
}

fn read_client_ip_source(reader: &mut Reader<'_>) -> ClientIpSource {
    match reader.raw("CLIENT_IP_SOURCE").unwrap_or("peer") {
        "peer" => ClientIpSource::Peer,
        "xff" => ClientIpSource::Xff,
        "proxy_protocol" => ClientIpSource::ProxyProtocol,
        _ => {
            reader.fail("CLIENT_IP_SOURCE", "must be peer, xff or proxy_protocol");
            ClientIpSource::Peer
        }
    }
}

fn read_trusted_proxies(reader: &mut Reader<'_>) -> Vec<IpNet> {
    let raw = reader
        .raw("TRUSTED_PROXIES")
        .unwrap_or(DEFAULT_TRUSTED_PROXIES);
    let mut networks = Vec::new();
    for entry in raw
        .split(',')
        .map(str::trim)
        .filter(|entry| !entry.is_empty())
    {
        let parsed = entry
            .parse::<IpNet>()
            .or_else(|_| entry.parse::<std::net::IpAddr>().map(IpNet::from));
        match parsed {
            Ok(network) => networks.push(network),
            Err(_) => {
                reader.fail(
                    "TRUSTED_PROXIES",
                    format_args!("has an entry that is not an IP network: {entry}"),
                );
            }
        }
    }
    networks
}

fn read_tls(reader: &mut Reader<'_>) -> TlsMode {
    let cert_file = reader.optional("TLS_CERT_FILE").map(PathBuf::from);
    let key_file = reader.optional("TLS_KEY_FILE").map(PathBuf::from);
    match reader.raw("TLS_MODE").unwrap_or("certificate_hash") {
        "certificate_hash" => {
            for (key, value) in [("TLS_CERT_FILE", &cert_file), ("TLS_KEY_FILE", &key_file)] {
                if value.is_some() {
                    reader.fail(
                        key,
                        format_args!("is used only when {} is web_pki", env_name("TLS_MODE")),
                    );
                }
            }
            TlsMode::CertificateHash
        }
        "web_pki" => {
            if cert_file.is_none() {
                reader.fail(
                    "TLS_CERT_FILE",
                    format_args!("is required when {} is web_pki", env_name("TLS_MODE")),
                );
            }
            if key_file.is_none() {
                reader.fail(
                    "TLS_KEY_FILE",
                    format_args!("is required when {} is web_pki", env_name("TLS_MODE")),
                );
            }
            TlsMode::WebPki {
                cert_file: cert_file.unwrap_or_default(),
                key_file: key_file.unwrap_or_default(),
            }
        }
        _ => {
            reader.fail("TLS_MODE", "must be certificate_hash or web_pki");
            TlsMode::CertificateHash
        }
    }
}

fn read_ingress(reader: &mut Reader<'_>) -> IngressLimits {
    let ingress = IngressLimits {
        audio_bytes_per_second: reader.number(
            "INGRESS_AUDIO_BYTES_PER_SECOND",
            AUDIO_BYTES_PER_SEC,
            AUDIO_BYTES_PER_SEC,
            AUDIO_BYTES_PER_SEC,
        ),
        audio_packets_per_second: reader.number("INGRESS_AUDIO_PACKETS_PER_SECOND", 100, 50, 100),
        camera_bytes_per_second: reader.number(
            "INGRESS_CAMERA_BYTES_PER_SECOND",
            1_000_000,
            125_000,
            1_000_000,
        ),
        camera_packets_per_second: reader.number(
            "INGRESS_CAMERA_PACKETS_PER_SECOND",
            1_500,
            300,
            1_500,
        ),
        screen_video_bytes_per_second: reader.number(
            "INGRESS_SCREEN_VIDEO_BYTES_PER_SECOND",
            SCREEN_INGRESS_BYTES_PER_SECOND_MIN,
            SCREEN_INGRESS_BYTES_PER_SECOND_MIN,
            SCREEN_VIDEO_BYTES_PER_SEC,
        ),
        screen_video_packets_per_second: reader.number(
            "INGRESS_SCREEN_VIDEO_PACKETS_PER_SECOND",
            SCREEN_INGRESS_PACKETS_PER_SECOND_DEFAULT,
            3_000,
            SCREEN_VIDEO_PACKETS_PER_SEC,
        ),
        total_bytes_per_second: reader.number(
            "INGRESS_TOTAL_BYTES_PER_SECOND",
            TOTAL_BYTES_PER_SEC,
            SCREEN_INGRESS_BYTES_PER_SECOND_MIN,
            TOTAL_BYTES_PER_SEC,
        ),
        total_packets_per_second: reader.number(
            "INGRESS_TOTAL_PACKETS_PER_SECOND",
            TOTAL_INGRESS_PACKETS_PER_SECOND_DEFAULT,
            3_000,
            TOTAL_PACKETS_PER_SEC,
        ),
    };
    if ingress.total_bytes_per_second < ingress.screen_video_bytes_per_second {
        reader.fail(
            "INGRESS_TOTAL_BYTES_PER_SECOND",
            format_args!(
                "must be at least {}",
                env_name("INGRESS_SCREEN_VIDEO_BYTES_PER_SECOND")
            ),
        );
    }
    if ingress.total_packets_per_second < ingress.screen_video_packets_per_second {
        reader.fail(
            "INGRESS_TOTAL_PACKETS_PER_SECOND",
            format_args!(
                "must be at least {}",
                env_name("INGRESS_SCREEN_VIDEO_PACKETS_PER_SECOND")
            ),
        );
    }
    ingress
}

fn read_video_ceilings(reader: &mut Reader<'_>) -> VideoCeilings {
    let ceilings = VideoCeilings {
        channel_bitrate_bps: reader.number(
            "CHANNEL_BITRATE_CEILING_BPS",
            CHANNEL_BITRATE_CEILING_BPS_DEFAULT,
            CHANNEL_BITRATE_CEILING_BPS_MIN,
            CHANNEL_BITRATE_CEILING_BPS_MAX,
        ),
        camera: SourceCeiling {
            bitrate_bps: reader.number(
                "VIDEO_CEILING_CAMERA_BITRATE_BPS",
                VIDEO_CEILING_CAMERA_BITRATE_BPS_DEFAULT,
                8_000,
                100_000_000,
            ),
            framerate: reader.number(
                "VIDEO_CEILING_CAMERA_FRAMERATE",
                CAMERA_FRAMERATE_MAX,
                1,
                CAMERA_FRAMERATE_MAX,
            ),
        },
        screen: SourceCeiling {
            bitrate_bps: reader.number(
                "VIDEO_CEILING_SCREEN_BITRATE_BPS",
                SCREEN_BITRATE_BPS_DEFAULT,
                8_000,
                100_000_000,
            ),
            framerate: reader.number(
                "VIDEO_CEILING_SCREEN_FRAMERATE",
                SCREEN_FRAMERATE_MAX,
                1,
                SCREEN_FRAMERATE_MAX,
            ),
        },
    };
    if ceilings.screen.bitrate_bps > ceilings.channel_bitrate_bps {
        reader.fail(
            "VIDEO_CEILING_SCREEN_BITRATE_BPS",
            format_args!(
                "exceeds {} (one screen share must fit the channel ceiling)",
                env_name("CHANNEL_BITRATE_CEILING_BPS")
            ),
        );
    }
    ceilings
}

fn check_ingress_budget(
    reader: &mut Reader<'_>,
    ceilings: &VideoCeilings,
    ingress_bps_max: u64,
    egress_bps_max: Option<u64>,
) {
    if ingress_bps_max < u64::from(ceilings.screen.bitrate_bps) {
        reader.fail(
            "INGRESS_BPS_MAX",
            format_args!(
                "is below {} (one screen share must fit the node ingress budget)",
                env_name("VIDEO_CEILING_SCREEN_BITRATE_BPS")
            ),
        );
    }
    if egress_bps_max.is_some_and(|egress| ingress_bps_max > egress) {
        reader.fail(
            "INGRESS_BPS_MAX",
            format_args!(
                "exceeds {} (one viewer per stream must fit the node egress budget)",
                env_name("EGRESS_BPS_MAX")
            ),
        );
    }
}

fn check_ceilings_fit_ingress(
    reader: &mut Reader<'_>,
    ingress: &IngressLimits,
    ceilings: &VideoCeilings,
    qos: &QosConfig,
) {
    let camera_bucket = camera_ingress_bytes_per_second(
        u64::from(ceilings.camera.bitrate_bps),
        ingress.camera_bytes_per_second,
        qos.camera_ingress_bytes_per_second_max,
    );
    if u64::from(ceilings.camera.bitrate_bps) / 8 > camera_bucket {
        reader.fail(
            "VIDEO_CEILING_CAMERA_BITRATE_BPS",
            format_args!(
                "exceeds the derived camera ingress bucket of {camera_bucket} bytes per second (bitrate / 8 must not be above it)"
            ),
        );
    }
    if u64::from(ceilings.screen.bitrate_bps) / 8 > ingress.screen_video_bytes_per_second {
        reader.fail(
            "VIDEO_CEILING_SCREEN_BITRATE_BPS",
            format_args!(
                "exceeds {} (bitrate / 8 must not be above the ingress cap)",
                env_name("INGRESS_SCREEN_VIDEO_BYTES_PER_SECOND")
            ),
        );
    }
}

fn read_drain_timeout(reader: &mut Reader<'_>) -> Duration {
    let Some(raw) = reader.raw("DRAIN_TIMEOUT") else {
        return DEFAULT_DRAIN_TIMEOUT;
    };
    match parse_duration(raw) {
        Some(timeout)
            if timeout >= Duration::from_secs(1) && timeout <= Duration::from_secs(86_400) =>
        {
            timeout
        }
        _ => {
            reader.fail(
                "DRAIN_TIMEOUT",
                "must be a duration such as 90s, 15m or 1h, between 1s and 24h",
            );
            DEFAULT_DRAIN_TIMEOUT
        }
    }
}

fn read_pre_identify_timeout(reader: &mut Reader<'_>) -> Duration {
    let Some(raw) = reader.raw("PRE_IDENTIFY_TIMEOUT") else {
        return DEFAULT_PRE_IDENTIFY_TIMEOUT;
    };
    match parse_duration(raw) {
        Some(timeout)
            if timeout >= Duration::from_secs(1) && timeout <= PRE_IDENTIFY_TIMEOUT_MAX =>
        {
            timeout
        }
        _ => {
            reader.fail(
                "PRE_IDENTIFY_TIMEOUT",
                "must be a duration such as 10s, between 1s and 29s",
            );
            DEFAULT_PRE_IDENTIFY_TIMEOUT
        }
    }
}

pub fn parse_duration(raw: &str) -> Option<Duration> {
    let split = raw.find(|c: char| !c.is_ascii_digit())?;
    let (digits, unit) = raw.split_at(split);
    let value: u64 = digits.parse().ok()?;
    match unit {
        "ms" => Some(Duration::from_millis(value)),
        "s" => Some(Duration::from_secs(value)),
        "m" => value.checked_mul(60).map(Duration::from_secs),
        "h" => value.checked_mul(3_600).map(Duration::from_secs),
        _ => None,
    }
}

pub fn parse_env_file(contents: &str) -> Result<Vec<(String, String)>, String> {
    let mut pairs = Vec::new();
    for (index, line) in contents.lines().enumerate() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let line = line.strip_prefix("export ").unwrap_or(line).trim_start();
        let Some((key, value)) = line.split_once('=') else {
            return Err(format!("line {} is not KEY=VALUE", index + 1));
        };
        let key = key.trim();
        let valid_key = key
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
            && key.chars().all(|c| c.is_ascii_alphanumeric() || c == '_');
        if !valid_key {
            return Err(format!("line {} has an invalid key", index + 1));
        }
        pairs.push((key.to_owned(), unquote(value.trim()).to_owned()));
    }
    Ok(pairs)
}

fn unquote(value: &str) -> &str {
    for quote in ['"', '\''] {
        if value.len() >= 2 && value.starts_with(quote) && value.ends_with(quote) {
            return &value[1..value.len() - 1];
        }
    }
    value
}

pub fn merge_env_file(
    mut process: Vec<(String, String)>,
    file: Vec<(String, String)>,
) -> Vec<(String, String)> {
    for (key, value) in file {
        let already_set = process
            .iter()
            .any(|(name, current)| *name == key && !current.trim().is_empty());
        if !already_set {
            process.retain(|(name, _)| *name != key);
            process.push((key, value));
        }
    }
    process
}
