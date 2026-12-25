// SPDX-License-Identifier: AGPL-3.0-or-later

use std::path::PathBuf;
use std::process::ExitCode;
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use base64::Engine as _;
use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use fluxer_voice_protocol::quic::endpoint::QuicTlsAuthentication;
use serde::{Deserialize, Serialize};
use url::Url;

use super::reach::{ReachTarget, reach};
use super::signalling::{CloseClass, Identify, ProbeClose, ReadyMedia};
use super::{CONNECT_TIMEOUT, ProbeClient, ProbeEvent};
use crate::config::parse_duration;
use crate::signalling::media_admission::MEDIA_CONNECT_TIMEOUT;

const REACH_PORT: u16 = 443;
const REACH_TIMEOUT: Duration = Duration::from_secs(10);
const HOLD_MARGIN: Duration = Duration::from_secs(5);
pub const HOLD_MAX: Duration = MEDIA_CONNECT_TIMEOUT.saturating_sub(HOLD_MARGIN);

#[derive(Debug, clap::Args)]
pub struct ProbeArgs {
    #[arg(
        long,
        value_name = "HOST",
        conflicts_with_all = ["endpoint", "token_file", "connection_id", "duration"],
        help = "Check that a node is reachable from here: signalling over TCP, then a QUIC handshake"
    )]
    pub reach: Option<String>,
    #[arg(
        long,
        value_name = "PORT",
        help = "TCP port of the signalling WebSocket [default: 443]"
    )]
    pub port: Option<u16>,
    #[arg(
        long,
        value_name = "PATH",
        help = "Path of the node on the signalling host, for example /voice/fra-1"
    )]
    pub path: Option<String>,
    #[arg(
        long,
        value_name = "HOST",
        help = "QUIC_PUBLIC_HOST of the node when it differs from HOST"
    )]
    pub quic_host: Option<String>,
    #[arg(
        long,
        value_name = "PORT",
        help = "UDP port of the QUIC handshake [default: --port]"
    )]
    pub quic_port: Option<u16>,
    #[arg(
        long = "node-address",
        value_name = "IP",
        help = "A public address of the node. The QUIC host must resolve only to these in each family given"
    )]
    pub node_addresses: Vec<std::net::IpAddr>,
    #[arg(long, value_name = "NAME", help = "TLS server name [default: HOST]")]
    pub sni: Option<String>,
    #[arg(
        long,
        help = "Use ws:// for a node's HTTP_BIND that has no TLS in front"
    )]
    pub plain: bool,
    #[arg(
        long,
        value_name = "URL",
        required_unless_present = "reach",
        conflicts_with_all = ["port", "path", "quic_host", "quic_port", "node_addresses", "sni", "plain"],
        help = "Signalling endpoint, for example wss://voice.example.com"
    )]
    pub endpoint: Option<Url>,
    #[arg(
        long,
        value_name = "PATH",
        required_unless_present = "reach",
        help = "File containing a connect token minted by the API"
    )]
    pub token_file: Option<PathBuf>,
    #[arg(
        long,
        value_name = "ID",
        required_unless_present = "reach",
        help = "Connection id sent as the Identify session_id"
    )]
    pub connection_id: Option<String>,
    #[arg(
        long,
        value_name = "DURATION",
        default_value = "10s",
        value_parser = parse_hold,
        help = "How long to keep the session open after Ready, at most 15s so it ends well before the node's 20 s media deadline, for example 15s or 500ms"
    )]
    pub duration: Duration,
}

#[derive(Debug, PartialEq, Eq)]
pub enum ProbeMode {
    Session {
        endpoint: Url,
        token_file: PathBuf,
        connection_id: String,
        duration: Duration,
    },
    Reach(ReachTarget),
}

impl ProbeArgs {
    pub fn mode(self) -> ProbeMode {
        match (
            self.reach,
            self.endpoint,
            self.token_file,
            self.connection_id,
        ) {
            (Some(host), None, None, None) => {
                let port = self.port.unwrap_or(REACH_PORT);
                ProbeMode::Reach(ReachTarget {
                    server_name: self.sni.unwrap_or_else(|| host.clone()),
                    host,
                    port,
                    path: self.path.unwrap_or_default(),
                    quic_host: self.quic_host,
                    quic_port: self.quic_port.unwrap_or(port),
                    node_addresses: self.node_addresses,
                    tls: !self.plain,
                    timeout: REACH_TIMEOUT,
                })
            }
            (None, Some(endpoint), Some(token_file), Some(connection_id)) => ProbeMode::Session {
                endpoint,
                token_file,
                connection_id,
                duration: self.duration,
            },
            _ => unreachable!(
                "clap requires --reach or all of --endpoint, --token-file and --connection-id"
            ),
        }
    }
}

pub fn parse_hold(value: &str) -> Result<Duration, String> {
    let hold = parse_duration(value)
        .ok_or_else(|| format!("{value:?} must be a whole number with a unit: ms, s, m or h"))?;
    if hold > HOLD_MAX {
        return Err(format!(
            "{value:?} must be at most {}s: the probe sends no media, and the node closes such a session with 4014 media_unreachable {} s after Ready",
            HOLD_MAX.as_secs(),
            MEDIA_CONNECT_TIMEOUT.as_secs()
        ));
    }
    Ok(hold)
}

#[derive(Debug, PartialEq, Eq, thiserror::Error)]
#[error("the token is not a connect token")]
pub struct TokenFormatError;

#[derive(Deserialize)]
struct TokenRoute {
    entity_key: String,
    cid: String,
    uid: String,
}

pub fn identify_from_token(token: &str, connection_id: &str) -> Result<Identify, TokenFormatError> {
    let payload = token.split('.').nth(1).ok_or(TokenFormatError)?;
    let payload = URL_SAFE_NO_PAD
        .decode(payload)
        .map_err(|_| TokenFormatError)?;
    let route: TokenRoute = serde_json::from_slice(&payload).map_err(|_| TokenFormatError)?;
    Ok(Identify {
        server_id: route.entity_key,
        channel_id: route.cid,
        user_id: route.uid,
        connection_id: connection_id.to_owned(),
        token: token.to_owned(),
        engine: None,
    })
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct ReadySummary {
    pub hostname: String,
    pub quic_port: u16,
    pub tls: &'static str,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct CloseSummary {
    pub code: Option<u16>,
    pub name: Option<&'static str>,
    pub reason: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct SessionSummary {
    pub ok: bool,
    pub failure: Option<String>,
    pub heartbeat_interval_ms: Option<u64>,
    pub ready: Option<ReadySummary>,
    pub close: Option<CloseSummary>,
}

impl SessionSummary {
    fn failed(failure: impl ToString) -> Self {
        Self {
            ok: false,
            failure: Some(failure.to_string()),
            heartbeat_interval_ms: None,
            ready: None,
            close: None,
        }
    }
}

fn ready_summary(media: ReadyMedia) -> ReadySummary {
    ReadySummary {
        hostname: media.hostname,
        quic_port: media.quic_port,
        tls: match media.tls {
            QuicTlsAuthentication::CertificateHash { .. } => "certificate_hash",
            QuicTlsAuthentication::WebPki => "web_pki",
        },
    }
}

fn close_summary(close: ProbeClose) -> CloseSummary {
    CloseSummary {
        code: close.code,
        name: match close.class() {
            CloseClass::Normal => Some("NORMAL_CLOSURE"),
            CloseClass::Voice(code) => Some(code.name()),
            CloseClass::Unknown(_) | CloseClass::NoCloseFrame => None,
        },
        reason: close.reason,
    }
}

pub async fn session(endpoint: &Url, identify: &Identify, duration: Duration) -> SessionSummary {
    let mut client = match ProbeClient::connect(endpoint, identify).await {
        Ok(client) => client,
        Err(error) => return SessionSummary::failed(error),
    };
    let mut summary = SessionSummary {
        ok: false,
        failure: None,
        heartbeat_interval_ms: u64::try_from(client.heartbeat_interval().as_millis()).ok(),
        ready: None,
        close: None,
    };
    let first = tokio::time::timeout(CONNECT_TIMEOUT, client.next_event()).await;
    let failure = match first {
        Ok(Some(ProbeEvent::Ready(Some(media)))) => {
            summary.ready = Some(ready_summary(media));
            match tokio::time::timeout(duration, client.next_event()).await {
                Err(_) => None,
                Ok(Some(ProbeEvent::Closed(close))) => {
                    summary.close = Some(close_summary(close));
                    Some("the node closed the session before the duration ended")
                }
                Ok(_) => Some("the socket task ended before the duration"),
            }
        }
        Ok(Some(ProbeEvent::Ready(None))) => Some("Ready sent no hosted media transport"),
        Ok(Some(ProbeEvent::Closed(close))) => {
            summary.close = Some(close_summary(close));
            Some("the node closed the session before Ready")
        }
        Ok(None) => Some("the socket task ended before Ready"),
        Err(_) => Some("no Ready within the connect timeout"),
    };
    let close = client.close().await;
    let failure = failure.or_else(|| {
        let normal = close.class() == CloseClass::Normal;
        summary.close = Some(close_summary(close));
        (!normal).then_some("the node did not echo a normal close")
    });
    summary.ok = failure.is_none();
    summary.failure = failure.map(str::to_owned);
    summary
}

fn unix_now() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |elapsed| elapsed.as_secs())
}

pub fn run(args: ProbeArgs) -> ExitCode {
    let runtime = match tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
    {
        Ok(runtime) => runtime,
        Err(error) => {
            eprintln!("probe runtime: {error}");
            return ExitCode::FAILURE;
        }
    };
    match args.mode() {
        ProbeMode::Reach(target) => match runtime.block_on(reach(&target, unix_now())) {
            Ok(reached) => {
                for warning in reached.warnings {
                    eprintln!("warning: {warning}");
                }
                println!("reach ok");
                ExitCode::SUCCESS
            }
            Err(failure) => {
                println!("{failure}");
                ExitCode::FAILURE
            }
        },
        ProbeMode::Session {
            endpoint,
            token_file,
            connection_id,
            duration,
        } => {
            let summary = match std::fs::read_to_string(&token_file) {
                Ok(token) => match identify_from_token(token.trim(), &connection_id) {
                    Ok(identify) => runtime.block_on(session(&endpoint, &identify, duration)),
                    Err(error) => SessionSummary::failed(error),
                },
                Err(error) => SessionSummary::failed(format!(
                    "--token-file {}: {error}",
                    token_file.display()
                )),
            };
            println!(
                "{}",
                serde_json::to_string_pretty(&summary).expect("summary serialises")
            );
            if summary.ok {
                ExitCode::SUCCESS
            } else {
                ExitCode::FAILURE
            }
        }
    }
}
