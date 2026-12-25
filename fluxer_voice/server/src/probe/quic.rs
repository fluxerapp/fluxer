// SPDX-License-Identifier: AGPL-3.0-or-later

use std::net::{IpAddr, Ipv4Addr, Ipv6Addr, SocketAddr};
use std::sync::Arc;
use std::time::Duration;

use fluxer_voice_protocol::quic::endpoint::{
    ALPN_NATIVE, EndpointError, QuicTlsAuthentication, client_config_pinned, client_config_web_pki,
    crypto_provider,
};
use quinn::crypto::rustls::{HandshakeData, QuicClientConfig};
use quinn::rustls;
use quinn::rustls::client::danger::{
    HandshakeSignatureValid, ServerCertVerified, ServerCertVerifier,
};
use quinn::rustls::crypto::CryptoProvider;
use quinn::rustls::pki_types::{CertificateDer, ServerName, UnixTime};
use quinn::rustls::{DigitallySignedStruct, SignatureScheme};

const PROBE_CLOSE_CODE: u32 = 0;
const PROBE_CLOSE_REASON: &[u8] = b"probe";
const IDLE_WAIT_MAX: Duration = Duration::from_secs(2);

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum QuicTrust {
    Authenticated(QuicTlsAuthentication),
    Unverified,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct QuicTarget {
    pub hostname: String,
    pub server_name: String,
    pub port: u16,
    pub trust: QuicTrust,
}

#[derive(Debug, thiserror::Error)]
pub enum QuicProbeError {
    #[error("dns lookup failed: {0}")]
    Dns(std::io::Error),
    #[error("dns lookup returned no address")]
    NoAddress,
    #[error("quic client config: {0}")]
    Config(#[from] EndpointError),
    #[error("quic endpoint: {0}")]
    Endpoint(std::io::Error),
    #[error("quic connect: {0}")]
    Connect(#[from] quinn::ConnectError),
    #[error("quic handshake: {0}")]
    Handshake(#[from] quinn::ConnectionError),
    #[error("quic handshake timed out")]
    Timeout,
    #[error("server did not negotiate the flx-voice-1 alpn")]
    Alpn,
}

pub async fn handshake(target: &QuicTarget, timeout: Duration) -> Result<(), QuicProbeError> {
    let deadline = tokio::time::Instant::now() + timeout;
    let config = client_config(&target.trust)?;
    let remote = tokio::time::timeout_at(
        deadline,
        tokio::net::lookup_host((target.hostname.as_str(), target.port)),
    )
    .await
    .map_err(|_| QuicProbeError::Timeout)?
    .map_err(QuicProbeError::Dns)?
    .next()
    .ok_or(QuicProbeError::NoAddress)?;
    let local = match remote {
        SocketAddr::V4(_) => SocketAddr::new(IpAddr::V4(Ipv4Addr::UNSPECIFIED), 0),
        SocketAddr::V6(_) => SocketAddr::new(IpAddr::V6(Ipv6Addr::UNSPECIFIED), 0),
    };
    let endpoint = quinn::Endpoint::client(local).map_err(QuicProbeError::Endpoint)?;
    let result = tokio::time::timeout_at(
        deadline,
        connect(&endpoint, config, remote, &target.server_name),
    )
    .await
    .unwrap_or(Err(QuicProbeError::Timeout));
    endpoint.close(PROBE_CLOSE_CODE.into(), PROBE_CLOSE_REASON);
    let _ = tokio::time::timeout(IDLE_WAIT_MAX, endpoint.wait_idle()).await;
    result
}

async fn connect(
    endpoint: &quinn::Endpoint,
    config: quinn::ClientConfig,
    remote: SocketAddr,
    server_name: &str,
) -> Result<(), QuicProbeError> {
    let connection = endpoint.connect_with(config, remote, server_name)?.await?;
    let negotiated = connection
        .handshake_data()
        .and_then(|data| data.downcast::<HandshakeData>().ok())
        .and_then(|data| data.protocol);
    connection.close(PROBE_CLOSE_CODE.into(), PROBE_CLOSE_REASON);
    if negotiated.as_deref() == Some(ALPN_NATIVE) {
        Ok(())
    } else {
        Err(QuicProbeError::Alpn)
    }
}

fn client_config(trust: &QuicTrust) -> Result<quinn::ClientConfig, QuicProbeError> {
    let alpn = vec![ALPN_NATIVE.to_vec()];
    match trust {
        QuicTrust::Authenticated(QuicTlsAuthentication::CertificateHash {
            leaf_certificate_sha256s,
        }) => Ok(client_config_pinned(
            leaf_certificate_sha256s.clone(),
            alpn,
        )?),
        QuicTrust::Authenticated(QuicTlsAuthentication::WebPki) => Ok(client_config_web_pki(alpn)?),
        QuicTrust::Unverified => unverified_client_config(alpn),
    }
}

fn unverified_client_config(alpn: Vec<Vec<u8>>) -> Result<quinn::ClientConfig, QuicProbeError> {
    let tls = |error: rustls::Error| QuicProbeError::Config(EndpointError::Tls(error.to_string()));
    let provider = crypto_provider();
    let mut crypto = rustls::ClientConfig::builder_with_provider(provider.clone())
        .with_protocol_versions(&[&rustls::version::TLS13])
        .map_err(tls)?
        .dangerous()
        .with_custom_certificate_verifier(Arc::new(SignatureOnlyVerifier { provider }))
        .with_no_client_auth();
    crypto.alpn_protocols = alpn;
    let crypto = QuicClientConfig::try_from(crypto)
        .map_err(|error| QuicProbeError::Config(EndpointError::Tls(error.to_string())))?;
    Ok(quinn::ClientConfig::new(Arc::new(crypto)))
}

#[derive(Debug)]
struct SignatureOnlyVerifier {
    provider: Arc<CryptoProvider>,
}

impl ServerCertVerifier for SignatureOnlyVerifier {
    fn verify_server_cert(
        &self,
        _end_entity: &CertificateDer<'_>,
        _intermediates: &[CertificateDer<'_>],
        _server_name: &ServerName<'_>,
        _ocsp_response: &[u8],
        _now: UnixTime,
    ) -> Result<ServerCertVerified, rustls::Error> {
        Ok(ServerCertVerified::assertion())
    }

    fn verify_tls12_signature(
        &self,
        message: &[u8],
        cert: &CertificateDer<'_>,
        dss: &DigitallySignedStruct,
    ) -> Result<HandshakeSignatureValid, rustls::Error> {
        rustls::crypto::verify_tls12_signature(
            message,
            cert,
            dss,
            &self.provider.signature_verification_algorithms,
        )
    }

    fn verify_tls13_signature(
        &self,
        message: &[u8],
        cert: &CertificateDer<'_>,
        dss: &DigitallySignedStruct,
    ) -> Result<HandshakeSignatureValid, rustls::Error> {
        rustls::crypto::verify_tls13_signature(
            message,
            cert,
            dss,
            &self.provider.signature_verification_algorithms,
        )
    }

    fn supported_verify_schemes(&self) -> Vec<SignatureScheme> {
        self.provider
            .signature_verification_algorithms
            .supported_schemes()
    }
}
