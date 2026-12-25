// SPDX-License-Identifier: AGPL-3.0-or-later

use std::fmt;
use std::net::{IpAddr, SocketAddr};
use std::time::Duration;

use base64::Engine as _;
use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use fluxer_voice_protocol::signalling::VoiceCloseCode;
use serde_json::json;
use tokio::net::TcpStream;
use url::Url;

use super::media_host;
use super::quic::{self, QuicTarget, QuicTrust};
use super::signalling::{CloseClass, Identify};
use super::{ProbeClient, ProbeError, ProbeEvent};
use crate::auth::{CONNECT_AUDIENCE, Header};

pub const REACH_ISSUER: &str = "fluxer-voice-probe";
pub const REACH_CONNECTION_ID: &str = "probe-reach";
const REACH_SNOWFLAKE: &str = "1000000000000000000";
const REACH_TOKEN_LIFETIME_SECS: u64 = 60;
const UNSIGNED_SIGNATURE: [u8; 32] = [0; 32];

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ReachTarget {
    pub host: String,
    pub port: u16,
    pub path: String,
    pub quic_host: Option<String>,
    pub quic_port: u16,
    pub server_name: String,
    pub node_addresses: Vec<IpAddr>,
    pub tls: bool,
    pub timeout: Duration,
}

impl ReachTarget {
    fn media_name(&self) -> &str {
        self.quic_host.as_deref().unwrap_or(&self.host)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReachStep {
    Dns,
    MediaDns,
    MediaHost,
    TcpOrTls,
    WebSocket,
    Quic,
}

impl fmt::Display for ReachStep {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::Dns => "DNS",
            Self::MediaDns => "media DNS",
            Self::MediaHost => "media host",
            Self::TcpOrTls => "TCP or TLS",
            Self::WebSocket => "WS",
            Self::Quic => "QUIC",
        })
    }
}

#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
#[error("reach failed at {step}: {detail}")]
pub struct ReachFailure {
    pub step: ReachStep,
    pub detail: String,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Reached {
    pub warnings: Vec<String>,
}

pub fn unsigned_token(now: u64) -> String {
    let header = serde_json::to_vec(&Header::hs256(REACH_ISSUER)).expect("header serialises");
    let claims = json!({
        "aud": CONNECT_AUDIENCE,
        "iss": REACH_ISSUER,
        "iat": now,
        "nbf": now,
        "exp": now + REACH_TOKEN_LIFETIME_SECS,
    });
    format!(
        "{}.{}.{}",
        URL_SAFE_NO_PAD.encode(header),
        URL_SAFE_NO_PAD.encode(claims.to_string()),
        URL_SAFE_NO_PAD.encode(UNSIGNED_SIGNATURE)
    )
}

pub fn reach_identify(now: u64) -> Identify {
    Identify {
        server_id: REACH_SNOWFLAKE.to_owned(),
        channel_id: REACH_SNOWFLAKE.to_owned(),
        user_id: REACH_SNOWFLAKE.to_owned(),
        connection_id: REACH_CONNECTION_ID.to_owned(),
        token: unsigned_token(now),
        engine: None,
    }
}

fn failure(step: ReachStep, detail: impl fmt::Display) -> ReachFailure {
    ReachFailure {
        step,
        detail: detail.to_string(),
    }
}

pub async fn reach(target: &ReachTarget, now: u64) -> Result<Reached, ReachFailure> {
    let addresses = resolve(&target.host, target.port, target.timeout, ReachStep::Dns).await?;
    let media = match &target.quic_host {
        Some(host) => resolve(host, target.quic_port, target.timeout, ReachStep::MediaDns).await?,
        None => addresses
            .iter()
            .map(|address| SocketAddr::new(address.ip(), target.quic_port))
            .collect(),
    };
    let media_ips: Vec<IpAddr> = media.iter().map(SocketAddr::ip).collect();
    media_host::check(target.media_name(), &media_ips, &target.node_addresses)
        .map_err(|problem| failure(ReachStep::MediaHost, problem))?;
    reach_addresses(target, &one_per_family(addresses), &media, now).await
}

fn family(address: SocketAddr) -> &'static str {
    match address {
        SocketAddr::V4(_) => "IPv4",
        SocketAddr::V6(_) => "IPv6",
    }
}

fn one_per_family(addresses: impl IntoIterator<Item = SocketAddr>) -> Vec<SocketAddr> {
    let mut picked: Vec<SocketAddr> = Vec::with_capacity(2);
    for address in addresses {
        if picked
            .iter()
            .all(|seen| seen.is_ipv4() != address.is_ipv4())
        {
            picked.push(address);
        }
    }
    picked
}

fn path_failure(step: ReachStep) -> bool {
    matches!(step, ReachStep::TcpOrTls | ReachStep::Quic)
}

fn quic_address(target: &ReachTarget, signalling: SocketAddr, media: &[SocketAddr]) -> SocketAddr {
    media
        .iter()
        .copied()
        .find(|address| address.is_ipv4() == signalling.is_ipv4())
        .or_else(|| media.first().copied())
        .unwrap_or_else(|| SocketAddr::new(signalling.ip(), target.quic_port))
}

async fn reach_addresses(
    target: &ReachTarget,
    addresses: &[SocketAddr],
    media: &[SocketAddr],
    now: u64,
) -> Result<Reached, ReachFailure> {
    let mut failed: Vec<String> = Vec::new();
    let mut last = failure(ReachStep::Dns, "no address");
    for &address in addresses {
        match reach_address(target, address, quic_address(target, address, media), now).await {
            Ok(mut reached) => {
                reached.warnings.splice(
                    0..0,
                    failed
                        .drain(..)
                        .map(|earlier| format!("{earlier}, reached over {}", family(address))),
                );
                return Ok(reached);
            }
            Err(error) => {
                let attempt = ReachFailure {
                    step: error.step,
                    detail: format!("{} {address}: {}", family(address), error.detail),
                };
                if !path_failure(error.step) {
                    return Err(attempt);
                }
                failed.push(format!(
                    "{} {address} failed at {}: {}",
                    family(address),
                    error.step,
                    error.detail
                ));
                last = attempt;
            }
        }
    }
    if failed.len() > 1 {
        last.detail = failed.join(", then ");
    }
    Err(last)
}

async fn reach_address(
    target: &ReachTarget,
    address: SocketAddr,
    media: SocketAddr,
    now: u64,
) -> Result<Reached, ReachFailure> {
    let stream = tokio::time::timeout(target.timeout, TcpStream::connect(address))
        .await
        .map_err(|_| failure(ReachStep::TcpOrTls, "tcp connect timed out"))?
        .map_err(|error| failure(ReachStep::TcpOrTls, error))?;
    let warnings = signalling(stream, target, now).await?;
    let quic_target = QuicTarget {
        hostname: media.ip().to_string(),
        server_name: target
            .quic_host
            .clone()
            .unwrap_or_else(|| target.server_name.clone()),
        port: media.port(),
        trust: QuicTrust::Unverified,
    };
    quic::handshake(&quic_target, target.timeout)
        .await
        .map_err(|error| failure(ReachStep::Quic, format_args!("{media}: {error}")))?;
    Ok(Reached { warnings })
}

async fn resolve(
    host: &str,
    port: u16,
    timeout: Duration,
    step: ReachStep,
) -> Result<Vec<SocketAddr>, ReachFailure> {
    let addresses: Vec<SocketAddr> =
        tokio::time::timeout(timeout, tokio::net::lookup_host((host, port)))
            .await
            .map_err(|_| failure(step, "lookup timed out"))?
            .map_err(|error| failure(step, error))?
            .collect();
    if addresses.is_empty() {
        return Err(failure(step, "no address"));
    }
    Ok(addresses)
}

fn endpoint(target: &ReachTarget) -> Result<Url, ReachFailure> {
    let scheme = if target.tls { "wss" } else { "ws" };
    let mut url = Url::parse(&format!("{scheme}://reach.invalid"))
        .map_err(|error| failure(ReachStep::WebSocket, error))?;
    match target.server_name.parse::<IpAddr>() {
        Ok(ip) => url
            .set_ip_host(ip)
            .map_err(|()| failure(ReachStep::WebSocket, "invalid server name"))?,
        Err(_) => url
            .set_host(Some(&target.server_name))
            .map_err(|error| failure(ReachStep::WebSocket, error))?,
    }
    url.set_port(Some(target.port))
        .map_err(|()| failure(ReachStep::WebSocket, "invalid port"))?;
    url.set_path(&target.path);
    Ok(url)
}

async fn signalling(
    stream: TcpStream,
    target: &ReachTarget,
    now: u64,
) -> Result<Vec<String>, ReachFailure> {
    let endpoint = endpoint(target)?;
    let mut client = ProbeClient::connect_over(stream, &endpoint, &reach_identify(now))
        .await
        .map_err(|error| match error {
            ProbeError::Transport(_) | ProbeError::Tls(_) => failure(ReachStep::TcpOrTls, error),
            error => failure(ReachStep::WebSocket, error),
        })?;
    let event = tokio::time::timeout(target.timeout, client.next_event()).await;
    let outcome = match event {
        Err(_) => Err(failure(ReachStep::WebSocket, "no close after identify")),
        Ok(Some(ProbeEvent::Closed(close))) => match close.class() {
            CloseClass::Voice(VoiceCloseCode::AuthenticationFailed) => Ok(Vec::new()),
            CloseClass::Voice(VoiceCloseCode::DecodeError) => Ok(vec![format!(
                "close 4002 instead of 4004, the probe and the node disagree on the identify format ({})",
                close.reason
            )]),
            _ => Err(failure(
                ReachStep::WebSocket,
                format_args!(
                    "expected close 4004, got {}",
                    close
                        .code
                        .map_or_else(|| "no close frame".to_owned(), |code| code.to_string())
                ),
            )),
        },
        Ok(Some(ProbeEvent::Ready(_))) => Err(failure(
            ReachStep::WebSocket,
            "the node accepted an unsigned token",
        )),
        Ok(None) => Err(failure(ReachStep::WebSocket, "socket task ended")),
    };
    client.close().await;
    outcome
}
