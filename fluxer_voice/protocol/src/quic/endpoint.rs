// SPDX-License-Identifier: AGPL-3.0-or-later

use std::io::Read;
use std::path::Path;
use std::sync::{Arc, RwLock};
use std::time::{Duration, SystemTime};

use crate::signalling::{VOICE_CERTIFICATE_SHA256_BYTES, VOICE_CERTIFICATE_SHA256S_MAX};
use quinn::crypto::rustls::{QuicClientConfig, QuicServerConfig};
use rustls::DigitallySignedStruct;
use rustls::SignatureScheme;
use rustls::client::danger::{HandshakeSignatureValid, ServerCertVerified, ServerCertVerifier};
use rustls::crypto::CryptoProvider;
use rustls::pki_types::pem::PemObject;
use rustls::pki_types::{CertificateDer, PrivateKeyDer, PrivatePkcs8KeyDer, ServerName, UnixTime};
use rustls::server::danger::{ClientCertVerified, ClientCertVerifier};
use rustls::server::{ClientHello, ResolvesServerCert};
use rustls::sign::{CertifiedKey, SingleCertAndKey};
use rustls_platform_verifier::{BuilderVerifierExt, Verifier};
use sha2::{Digest, Sha256};
use subtle::ConstantTimeEq;
use x509_parser::oid_registry::{OID_EC_P256, OID_KEY_TYPE_EC_PUBLIC_KEY};
use x509_parser::prelude::{ASN1Time, X509Version, parse_x509_certificate};
use zeroize::Zeroizing;

use crate::direct::{
    VOICE_DIRECT_CERT_VALIDITY_S, VOICE_DIRECT_IDLE_MS, VOICE_DIRECT_KEEP_ALIVE_MS,
    VOICE_DIRECT_KEYFRAME_STREAMS_MAX, VOICE_DIRECT_MTU,
};
use crate::quic::media_window::MediaWindowFactory;
pub use crate::quic::protocol::{ALPN_DIRECT, ALPN_NATIVE, ALPN_WEBTRANSPORT};
use crate::quic::protocol::{
    LINK_LOSS_TIME_THRESHOLD, MEDIA_INITIAL_RTT, MEDIA_LOSS_PACKET_THRESHOLD,
    PREAUTH_MAX_CONCURRENT_BIDI_STREAMS, PREAUTH_MAX_CONCURRENT_UNI_STREAMS,
    PREAUTH_RECEIVE_WINDOW_BYTES, SERVER_DATAGRAM_RECEIVE_BUFFER_BYTES,
    SERVER_DATAGRAM_SEND_BUFFER_BYTES, SERVER_IDLE_TIMEOUT, SERVER_KEEP_ALIVE_INTERVAL,
    SERVER_MAX_CONCURRENT_BIDI_STREAMS, SERVER_MAX_CONCURRENT_UNI_STREAMS, SERVER_MIN_MTU,
    SERVER_RECEIVE_WINDOW_BYTES, SERVER_SEND_WINDOW_BYTES, SERVER_STREAM_RECEIVE_WINDOW_BYTES,
};

const SELF_SIGNED_CERT_CLOCK_SKEW: Duration = Duration::from_secs(5 * 60);
const SELF_SIGNED_CERT_VALIDITY: Duration = Duration::from_secs(7 * 24 * 60 * 60);
const CERTIFICATE_HASH_VALIDITY_MAX: Duration = Duration::from_secs(14 * 24 * 60 * 60);
const CERTIFICATE_CHAIN_MAX: usize = 8;
const CERTIFICATE_FILE_BYTES_MAX: usize = 1024 * 1024;
const PRIVATE_KEY_FILE_BYTES_MAX: usize = 64 * 1024;
const DIRECT_CERT_VALIDITY: Duration = Duration::from_secs(VOICE_DIRECT_CERT_VALIDITY_S);
pub const DIRECT_SERVER_NAME: &str = "fluxer-direct";

const _: () = assert!(VOICE_DIRECT_CERT_VALIDITY_S * 2 <= CERTIFICATE_HASH_VALIDITY_MAX.as_secs());

#[derive(Clone)]
pub struct SelfSignedCert {
    pub cert_der: Vec<u8>,
    pub key_der: Zeroizing<Vec<u8>>,
    pub sha256: [u8; VOICE_CERTIFICATE_SHA256_BYTES],
    pub not_after_unix_seconds: u64,
}

impl std::fmt::Debug for SelfSignedCert {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("SelfSignedCert")
            .field("cert_der_len", &self.cert_der.len())
            .field("key_der_len", &self.key_der.len())
            .field("sha256", &self.sha256)
            .field("not_after_unix_seconds", &self.not_after_unix_seconds)
            .finish()
    }
}

pub struct LoadedWebPkiKey {
    pub key: Arc<CertifiedKey>,
    pub chain_der_digest: [u8; 32],
    pub not_after_unix_seconds: u64,
}

pub struct LoadWebPkiKey<'a> {
    pub certificate_file: &'a Path,
    pub private_key_file: &'a Path,
    pub server_name: &'a str,
}

pub struct LinkCertResolver {
    web: RwLock<Arc<CertifiedKey>>,
    link: RwLock<Arc<CertifiedKey>>,
    link_alpns: Vec<Vec<u8>>,
}

impl std::fmt::Debug for LinkCertResolver {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkCertResolver")
            .field("link_alpns", &self.link_alpns)
            .finish_non_exhaustive()
    }
}

impl LinkCertResolver {
    pub fn new(
        web: Arc<CertifiedKey>,
        link: &SelfSignedCert,
        link_alpns: Vec<Vec<u8>>,
    ) -> Result<Self, EndpointError> {
        if link_alpns.is_empty() {
            return Err(EndpointError::Tls(
                "link ALPN list must not be empty".into(),
            ));
        }
        Ok(Self {
            web: RwLock::new(web),
            link: RwLock::new(self_signed_certified_key(link)?),
            link_alpns,
        })
    }

    pub fn replace_web(&self, key: Arc<CertifiedKey>) {
        *self.web.write().expect("web certificate lock poisoned") = key;
    }

    pub fn replace_link(&self, link: &SelfSignedCert) -> Result<(), EndpointError> {
        let key = self_signed_certified_key(link)?;
        *self.link.write().expect("link certificate lock poisoned") = key;
        Ok(())
    }

    pub fn select<'a>(&self, offered: impl IntoIterator<Item = &'a [u8]>) -> Arc<CertifiedKey> {
        let mut offered = offered.into_iter();
        if offered.any(|protocol| {
            self.link_alpns
                .iter()
                .any(|link| link.as_slice() == protocol)
        }) {
            return Arc::clone(&self.link.read().expect("link certificate lock poisoned"));
        }
        Arc::clone(&self.web.read().expect("web certificate lock poisoned"))
    }
}

impl ResolvesServerCert for LinkCertResolver {
    fn resolve(&self, client_hello: ClientHello<'_>) -> Option<Arc<CertifiedKey>> {
        Some(match client_hello.alpn() {
            Some(offered) => self.select(offered),
            None => self.select(std::iter::empty()),
        })
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum QuicTlsAuthentication {
    CertificateHash {
        leaf_certificate_sha256s: Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
    },
    WebPki,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum QuicTlsAuthenticationMode {
    CertificateHash,
    WebPki,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum QuicConnectionEnd {
    Closed,
    TimedOut,
    TransportFailure,
}

pub fn classify_quic_connection_end(error: quinn::ConnectionError) -> QuicConnectionEnd {
    match error {
        quinn::ConnectionError::ApplicationClosed(close) => {
            if close.error_code.into_inner() == 0 {
                QuicConnectionEnd::Closed
            } else {
                QuicConnectionEnd::TransportFailure
            }
        }
        quinn::ConnectionError::LocallyClosed => QuicConnectionEnd::Closed,
        quinn::ConnectionError::TimedOut => QuicConnectionEnd::TimedOut,
        quinn::ConnectionError::VersionMismatch
        | quinn::ConnectionError::TransportError(_)
        | quinn::ConnectionError::ConnectionClosed(_)
        | quinn::ConnectionError::Reset
        | quinn::ConnectionError::CidsExhausted => QuicConnectionEnd::TransportFailure,
    }
}

impl QuicTlsAuthenticationMode {
    pub const ALL: &[Self] = &[Self::CertificateHash, Self::WebPki];

    pub const fn case_name(self) -> &'static str {
        match self {
            Self::CertificateHash => "certificate-hash",
            Self::WebPki => "web-pki",
        }
    }
}

impl QuicTlsAuthentication {
    pub const fn mode(&self) -> QuicTlsAuthenticationMode {
        match self {
            Self::CertificateHash { .. } => QuicTlsAuthenticationMode::CertificateHash,
            Self::WebPki => QuicTlsAuthenticationMode::WebPki,
        }
    }
}

#[derive(Debug, thiserror::Error)]
pub enum EndpointError {
    #[error("certificate generation failed: {0}")]
    Rcgen(String),
    #[error("tls configuration failed: {0}")]
    Tls(String),
    #[error("certificate file failed: {0}")]
    CertificateFile(String),
}

pub fn crypto_provider() -> Arc<CryptoProvider> {
    use rustls::crypto::aws_lc_rs::{default_provider, kx_group};
    Arc::new(CryptoProvider {
        kx_groups: vec![
            kx_group::X25519MLKEM768,
            kx_group::X25519,
            kx_group::SECP256R1,
            kx_group::SECP384R1,
        ],
        ..default_provider()
    })
}

#[derive(Clone, Copy)]
enum TransportAdmission {
    PreAuthenticated,
    Established,
}

fn admission_bidi_streams(admission: TransportAdmission) -> u32 {
    match admission {
        TransportAdmission::PreAuthenticated => PREAUTH_MAX_CONCURRENT_BIDI_STREAMS,
        TransportAdmission::Established => SERVER_MAX_CONCURRENT_BIDI_STREAMS,
    }
}

fn admission_uni_streams(admission: TransportAdmission) -> u32 {
    match admission {
        TransportAdmission::PreAuthenticated => PREAUTH_MAX_CONCURRENT_UNI_STREAMS,
        TransportAdmission::Established => SERVER_MAX_CONCURRENT_UNI_STREAMS,
    }
}

fn admission_receive_window(admission: TransportAdmission) -> u32 {
    match admission {
        TransportAdmission::PreAuthenticated => PREAUTH_RECEIVE_WINDOW_BYTES,
        TransportAdmission::Established => SERVER_RECEIVE_WINDOW_BYTES,
    }
}

fn media_transport_config(
    qlog: Option<quinn::QlogStream>,
    admission: TransportAdmission,
) -> Arc<quinn::TransportConfig> {
    Arc::new(transport_config(qlog, admission))
}

fn link_transport_config(
    qlog: Option<quinn::QlogStream>,
    admission: TransportAdmission,
) -> Arc<quinn::TransportConfig> {
    let mut transport = transport_config(qlog, admission);
    transport
        .time_threshold(LINK_LOSS_TIME_THRESHOLD)
        .congestion_controller_factory(Arc::new(MediaWindowFactory::node_link()));
    Arc::new(transport)
}

fn transport_config(
    qlog: Option<quinn::QlogStream>,
    admission: TransportAdmission,
) -> quinn::TransportConfig {
    let idle_timeout = quinn::IdleTimeout::try_from(SERVER_IDLE_TIMEOUT)
        .expect("server idle timeout fits QUIC varint");
    let mut transport = quinn::TransportConfig::default();
    transport
        .max_concurrent_bidi_streams(quinn::VarInt::from_u32(admission_bidi_streams(admission)))
        .max_concurrent_uni_streams(quinn::VarInt::from_u32(admission_uni_streams(admission)))
        .stream_receive_window(quinn::VarInt::from_u32(SERVER_STREAM_RECEIVE_WINDOW_BYTES))
        .receive_window(quinn::VarInt::from_u32(admission_receive_window(admission)))
        .send_window(SERVER_SEND_WINDOW_BYTES)
        .max_idle_timeout(Some(idle_timeout))
        .keep_alive_interval(Some(SERVER_KEEP_ALIVE_INTERVAL))
        .initial_rtt(MEDIA_INITIAL_RTT)
        .packet_threshold(MEDIA_LOSS_PACKET_THRESHOLD)
        .datagram_receive_buffer_size(Some(SERVER_DATAGRAM_RECEIVE_BUFFER_BYTES))
        .datagram_send_buffer_size(SERVER_DATAGRAM_SEND_BUFFER_BYTES)
        .initial_mtu(SERVER_MIN_MTU)
        .min_mtu(SERVER_MIN_MTU)
        .mtu_discovery_config(Some(quinn::MtuDiscoveryConfig::default()))
        .congestion_controller_factory(Arc::new(MediaWindowFactory::default()));
    transport.qlog_stream(qlog);
    transport
}

fn client_config_with_transport(qcc: QuicClientConfig) -> quinn::ClientConfig {
    let mut client = quinn::ClientConfig::new(Arc::new(qcc));
    client.transport_config(media_transport_config(
        None,
        TransportAdmission::Established,
    ));
    client
}

pub fn generate_self_signed(
    subject_alt_names: Vec<String>,
) -> Result<SelfSignedCert, EndpointError> {
    let now = SystemTime::now();
    let not_before = now
        .checked_sub(SELF_SIGNED_CERT_CLOCK_SKEW)
        .ok_or_else(|| EndpointError::Rcgen("certificate start time underflow".into()))?;
    let not_after = now
        .checked_add(SELF_SIGNED_CERT_VALIDITY)
        .ok_or_else(|| EndpointError::Rcgen("certificate expiry overflow".into()))?;
    let not_after_unix_seconds = not_after
        .duration_since(SystemTime::UNIX_EPOCH)
        .map_err(|_| EndpointError::Rcgen("certificate expiry precedes the Unix epoch".into()))?
        .as_secs();
    let mut params = rcgen::CertificateParams::new(subject_alt_names)
        .map_err(|e| EndpointError::Rcgen(e.to_string()))?;
    params.not_before = not_before.into();
    params.not_after = not_after.into();
    let key_pair = rcgen::KeyPair::generate_for(&rcgen::PKCS_ECDSA_P256_SHA256)
        .map_err(|e| EndpointError::Rcgen(e.to_string()))?;
    let cert_der = signed_certificate_der(&params, &key_pair)?;
    let key_der = Zeroizing::new(key_pair.serialize_der());
    let sha256: [u8; VOICE_CERTIFICATE_SHA256_BYTES] = Sha256::digest(&cert_der).into();
    Ok(SelfSignedCert {
        cert_der,
        key_der,
        sha256,
        not_after_unix_seconds,
    })
}

fn signed_certificate_der(
    params: &rcgen::CertificateParams,
    key_pair: &rcgen::KeyPair,
) -> Result<Vec<u8>, EndpointError> {
    let cert = params
        .self_signed(key_pair)
        .map_err(|e| EndpointError::Rcgen(e.to_string()))?;
    Ok(cert.der().as_ref().to_vec())
}

fn certified_key_from_chain(
    chain: Vec<CertificateDer<'static>>,
    key: &PrivateKeyDer<'_>,
) -> Result<Arc<CertifiedKey>, EndpointError> {
    let signing_key = rustls::crypto::aws_lc_rs::sign::any_supported_type(key)
        .map_err(|error| EndpointError::Tls(error.to_string()))?;
    let certified_key = CertifiedKey::new(chain, signing_key);
    match certified_key.keys_match() {
        Ok(()) | Err(rustls::Error::InconsistentKeys(rustls::InconsistentKeys::Unknown)) => {}
        Err(error) => return Err(EndpointError::Tls(error.to_string())),
    }
    Ok(Arc::new(certified_key))
}

pub fn self_signed_certified_key(
    cert: &SelfSignedCert,
) -> Result<Arc<CertifiedKey>, EndpointError> {
    let chain = vec![CertificateDer::from(cert.cert_der.clone())];
    let key = PrivateKeyDer::Pkcs8(PrivatePkcs8KeyDer::from(cert.key_der.as_slice()));
    certified_key_from_chain(chain, &key)
}

fn server_config_from_resolver(
    resolver: Arc<dyn ResolvesServerCert>,
    alpn: Vec<Vec<u8>>,
    qlog: Option<quinn::QlogStream>,
) -> Result<quinn::ServerConfig, EndpointError> {
    let mut crypto = rustls::ServerConfig::builder_with_provider(crypto_provider())
        .with_protocol_versions(&[&rustls::version::TLS13])
        .map_err(|e| EndpointError::Tls(e.to_string()))?
        .with_no_client_auth()
        .with_cert_resolver(resolver);
    crypto.alpn_protocols = alpn;
    crypto.max_early_data_size = 0;
    let qsc = QuicServerConfig::try_from(crypto).map_err(|e| EndpointError::Tls(e.to_string()))?;
    let mut server = quinn::ServerConfig::with_crypto(Arc::new(qsc));
    server.transport_config(media_transport_config(
        qlog,
        TransportAdmission::PreAuthenticated,
    ));
    Ok(server)
}

pub fn server_config_with_qlog(
    cert: &SelfSignedCert,
    alpn: Vec<Vec<u8>>,
    qlog: Option<quinn::QlogStream>,
) -> Result<quinn::ServerConfig, EndpointError> {
    let key = self_signed_certified_key(cert)?;
    server_config_from_resolver(Arc::new(SingleCertAndKey::from(key)), alpn, qlog)
}

pub fn link_server_config_with_qlog(
    resolver: Arc<LinkCertResolver>,
    alpn: Vec<Vec<u8>>,
    qlog: Option<quinn::QlogStream>,
) -> Result<quinn::ServerConfig, EndpointError> {
    server_config_from_resolver(resolver, alpn, qlog)
}

pub fn load_web_pki_certified_key(
    request: LoadWebPkiKey<'_>,
) -> Result<LoadedWebPkiKey, EndpointError> {
    let LoadWebPkiKey {
        certificate_file,
        private_key_file,
        server_name,
    } = request;
    let certificate_pem = read_bounded_file(certificate_file, CERTIFICATE_FILE_BYTES_MAX)?;
    let private_key_pem = read_bounded_file(private_key_file, PRIVATE_KEY_FILE_BYTES_MAX)?;
    let chain = parse_certificate_chain(&certificate_pem)?;
    let now = UnixTime::now();
    let parsed_server_name = ServerName::try_from(server_name.to_owned())
        .map_err(|error| EndpointError::CertificateFile(error.to_string()))?;
    Verifier::new(crypto_provider())
        .and_then(|verifier| {
            verifier.verify_server_cert(&chain[0], &chain[1..], &parsed_server_name, &[], now)
        })
        .map_err(|error| {
            EndpointError::CertificateFile(format!(
                "certificate chain is not valid for {server_name}: {error}"
            ))
        })?;
    let not_after_unix_seconds = web_pki_leaf_not_after_unix_seconds(&chain[0], now)?;
    let chain_der_digest = certificate_chain_der_digest(&chain);
    let private_key = Zeroizing::new(
        PrivateKeyDer::from_pem_slice(private_key_pem.as_slice())
            .map_err(|error| EndpointError::CertificateFile(error.to_string()))?,
    );
    let key = certified_key_from_chain(chain, &private_key)?;
    Ok(LoadedWebPkiKey {
        key,
        chain_der_digest,
        not_after_unix_seconds,
    })
}

fn read_bounded_file(path: &Path, bytes_max: usize) -> Result<Zeroizing<Vec<u8>>, EndpointError> {
    let file = std::fs::File::open(path)
        .map_err(|error| EndpointError::CertificateFile(format!("{}: {error}", path.display())))?;
    let mut bytes = Zeroizing::new(Vec::with_capacity(bytes_max.min(16 * 1024)));
    file.take(u64::try_from(bytes_max).expect("certificate file bound fits u64") + 1)
        .read_to_end(&mut bytes)
        .map_err(|error| EndpointError::CertificateFile(format!("{}: {error}", path.display())))?;
    if bytes.is_empty() {
        return Err(EndpointError::CertificateFile(format!(
            "{} must contain 1..={bytes_max} bytes",
            path.display()
        )));
    }
    if bytes.len() > bytes_max {
        return Err(EndpointError::CertificateFile(format!(
            "{} must contain 1..={bytes_max} bytes",
            path.display()
        )));
    }
    Ok(bytes)
}

fn parse_certificate_chain(
    certificate_pem: &[u8],
) -> Result<Vec<CertificateDer<'static>>, EndpointError> {
    let mut chain = Vec::with_capacity(CERTIFICATE_CHAIN_MAX);
    for certificate in CertificateDer::pem_slice_iter(certificate_pem) {
        if chain.len() == CERTIFICATE_CHAIN_MAX {
            return Err(EndpointError::CertificateFile(format!(
                "certificate chain exceeds {CERTIFICATE_CHAIN_MAX} entries"
            )));
        }
        chain.push(certificate.map_err(|error| EndpointError::CertificateFile(error.to_string()))?);
    }
    if chain.is_empty() {
        return Err(EndpointError::CertificateFile(
            "certificate chain is empty".to_string(),
        ));
    }
    Ok(chain)
}

fn web_pki_leaf_not_after_unix_seconds(
    leaf: &CertificateDer<'_>,
    now: UnixTime,
) -> Result<u64, EndpointError> {
    let (remaining, certificate) = parse_x509_certificate(leaf.as_ref()).map_err(|error| {
        EndpointError::CertificateFile(format!("invalid X.509 leaf certificate: {error}"))
    })?;
    if !remaining.is_empty() {
        return Err(EndpointError::CertificateFile(
            "X.509 leaf certificate contains trailing bytes".to_string(),
        ));
    }
    validate_certificate_valid_at(&certificate, now)
        .map_err(|error| EndpointError::CertificateFile(error.to_string()))?;
    u64::try_from(certificate.validity().not_after.timestamp()).map_err(|_| {
        EndpointError::CertificateFile(
            "X.509 leaf certificate expiry precedes the Unix epoch".to_string(),
        )
    })
}

fn certificate_chain_der_digest(chain: &[CertificateDer<'_>]) -> [u8; 32] {
    let mut digest = Sha256::new();
    for certificate in chain {
        let length =
            u64::try_from(certificate.as_ref().len()).expect("bounded certificate length fits u64");
        digest.update(length.to_be_bytes());
        digest.update(certificate.as_ref());
    }
    digest.finalize().into()
}

pub fn client_config_pinned(
    leaf_certificate_sha256s: Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
    alpn: Vec<Vec<u8>>,
) -> Result<quinn::ClientConfig, EndpointError> {
    pinned_crypto(leaf_certificate_sha256s, alpn).map(client_config_with_transport)
}

pub fn link_client_config_pinned(
    leaf_certificate_sha256s: Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
    alpn: Vec<Vec<u8>>,
) -> Result<quinn::ClientConfig, EndpointError> {
    let mut client =
        quinn::ClientConfig::new(Arc::new(pinned_crypto(leaf_certificate_sha256s, alpn)?));
    client.transport_config(link_transport_config(None, TransportAdmission::Established));
    Ok(client)
}

pub fn link_server_config(
    server: &quinn::ServerConfig,
    qlog: Option<quinn::QlogStream>,
) -> quinn::ServerConfig {
    let mut link = server.clone();
    link.transport_config(link_transport_config(
        qlog,
        TransportAdmission::PreAuthenticated,
    ));
    link
}

fn pinned_crypto(
    leaf_certificate_sha256s: Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
    alpn: Vec<Vec<u8>>,
) -> Result<QuicClientConfig, EndpointError> {
    if leaf_certificate_sha256s.is_empty() {
        return Err(EndpointError::Tls(format!(
            "certificate hash count must be 1..={VOICE_CERTIFICATE_SHA256S_MAX}"
        )));
    }
    if leaf_certificate_sha256s.len() > VOICE_CERTIFICATE_SHA256S_MAX {
        return Err(EndpointError::Tls(format!(
            "certificate hash count must be 1..={VOICE_CERTIFICATE_SHA256S_MAX}"
        )));
    }
    if leaf_certificate_sha256s.len() == 2
        && leaf_certificate_sha256s[0] == leaf_certificate_sha256s[1]
    {
        return Err(EndpointError::Tls(
            "certificate hashes must be distinct".into(),
        ));
    }
    let provider = crypto_provider();
    let mut crypto = rustls::ClientConfig::builder_with_provider(provider.clone())
        .with_protocol_versions(&[&rustls::version::TLS13])
        .map_err(|e| EndpointError::Tls(e.to_string()))?
        .dangerous()
        .with_custom_certificate_verifier(Arc::new(CertHashVerifier {
            provider,
            allowed: leaf_certificate_sha256s,
        }))
        .with_no_client_auth();
    crypto.alpn_protocols = alpn;
    QuicClientConfig::try_from(crypto).map_err(|e| EndpointError::Tls(e.to_string()))
}

pub fn client_config_web_pki(alpn: Vec<Vec<u8>>) -> Result<quinn::ClientConfig, EndpointError> {
    let provider = crypto_provider();
    let mut crypto = rustls::ClientConfig::builder_with_provider(provider)
        .with_protocol_versions(&[&rustls::version::TLS13])
        .map_err(|error| EndpointError::Tls(error.to_string()))?
        .with_platform_verifier()
        .map_err(|error| EndpointError::Tls(error.to_string()))?
        .with_no_client_auth();
    crypto.alpn_protocols = alpn;
    let qcc = QuicClientConfig::try_from(crypto)
        .map_err(|error| EndpointError::Tls(error.to_string()))?;
    Ok(client_config_with_transport(qcc))
}

#[derive(Debug)]
struct CertHashVerifier {
    provider: Arc<CryptoProvider>,
    allowed: Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
}

struct VerifyServerCertRequest<'a> {
    end_entity: &'a CertificateDer<'a>,
    intermediates: &'a [CertificateDer<'a>],
    server_name: &'a ServerName<'a>,
    ocsp_response: &'a [u8],
    now: UnixTime,
}

impl CertHashVerifier {
    fn verify_certificate_hash(
        &self,
        request: VerifyServerCertRequest<'_>,
    ) -> Result<ServerCertVerified, rustls::Error> {
        let VerifyServerCertRequest {
            end_entity,
            intermediates: _intermediates,
            server_name: _server_name,
            ocsp_response: _ocsp_response,
            now,
        } = request;
        validate_certificate_hash_leaf(end_entity, now)?;
        let digest: [u8; VOICE_CERTIFICATE_SHA256_BYTES] =
            Sha256::digest(end_entity.as_ref()).into();
        if self.allowed.contains(&digest) {
            Ok(ServerCertVerified::assertion())
        } else {
            Err(rustls::Error::General(
                "server certificate hash not pinned".into(),
            ))
        }
    }
}

impl ServerCertVerifier for CertHashVerifier {
    fn verify_server_cert(
        &self,
        end_entity: &CertificateDer<'_>,
        intermediates: &[CertificateDer<'_>],
        server_name: &ServerName<'_>,
        ocsp_response: &[u8],
        now: UnixTime,
    ) -> Result<ServerCertVerified, rustls::Error> {
        self.verify_certificate_hash(VerifyServerCertRequest {
            end_entity,
            intermediates,
            server_name,
            ocsp_response,
            now,
        })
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

fn validate_certificate_hash_leaf(
    end_entity: &CertificateDer<'_>,
    now: UnixTime,
) -> Result<(), rustls::Error> {
    let (remaining, certificate) = parse_x509_certificate(end_entity.as_ref())
        .map_err(|error| rustls::Error::General(format!("invalid X.509 certificate: {error}")))?;
    if !remaining.is_empty() {
        return Err(rustls::Error::General(
            "X.509 certificate contains trailing bytes".into(),
        ));
    }
    require_x509_v3(&certificate)?;
    validate_certificate_hash_validity(&certificate, now)?;
    require_p256_key(&certificate)
}

fn require_x509_v3(
    certificate: &x509_parser::certificate::X509Certificate<'_>,
) -> Result<(), rustls::Error> {
    if certificate.version() != X509Version::V3 {
        return Err(rustls::Error::General(
            "certificate hash authentication requires X.509v3".into(),
        ));
    }
    Ok(())
}

fn require_p256_key(
    certificate: &x509_parser::certificate::X509Certificate<'_>,
) -> Result<(), rustls::Error> {
    let public_key = certificate.public_key();
    if public_key.algorithm.algorithm != OID_KEY_TYPE_EC_PUBLIC_KEY {
        return Err(rustls::Error::General(
            "certificate hash authentication requires an EC public key".into(),
        ));
    }
    let curve = public_key
        .algorithm
        .parameters
        .as_ref()
        .and_then(|parameters| parameters.as_oid().ok());
    if curve != Some(OID_EC_P256) {
        return Err(rustls::Error::General(
            "certificate hash authentication requires P-256".into(),
        ));
    }
    Ok(())
}

fn validate_certificate_hash_validity(
    certificate: &x509_parser::certificate::X509Certificate<'_>,
    now: UnixTime,
) -> Result<(), rustls::Error> {
    validate_certificate_valid_at(certificate, now)?;
    let validity = certificate.validity();
    let validity_seconds = validity
        .not_after
        .timestamp()
        .checked_sub(validity.not_before.timestamp())
        .ok_or_else(|| rustls::Error::General("certificate validity is inverted".into()))?;
    let validity_max_seconds = i64::try_from(CERTIFICATE_HASH_VALIDITY_MAX.as_secs())
        .expect("certificate validity bound fits i64");
    if validity_seconds > validity_max_seconds {
        return Err(rustls::Error::General(format!(
            "certificate validity exceeds {} seconds",
            CERTIFICATE_HASH_VALIDITY_MAX.as_secs()
        )));
    }
    Ok(())
}

fn validate_certificate_valid_at(
    certificate: &x509_parser::certificate::X509Certificate<'_>,
    now: UnixTime,
) -> Result<(), rustls::Error> {
    let now_seconds = i64::try_from(now.as_secs())
        .map_err(|_| rustls::Error::General("TLS time exceeds X.509 range".into()))?;
    let now = ASN1Time::from_timestamp(now_seconds)
        .map_err(|error| rustls::Error::General(format!("invalid TLS time: {error}")))?;
    let validity = certificate.validity();
    if !validity.is_valid_at(now) {
        return Err(rustls::Error::General(
            "certificate is outside its validity period".into(),
        ));
    }
    Ok(())
}

pub fn generate_direct_cert() -> Result<SelfSignedCert, EndpointError> {
    let now = SystemTime::now();
    let not_before = now
        .checked_sub(DIRECT_CERT_VALIDITY)
        .ok_or_else(|| EndpointError::Rcgen("certificate start time underflow".into()))?;
    let not_after = now
        .checked_add(DIRECT_CERT_VALIDITY)
        .ok_or_else(|| EndpointError::Rcgen("certificate expiry overflow".into()))?;
    let not_after_unix_seconds = not_after
        .duration_since(SystemTime::UNIX_EPOCH)
        .map_err(|_| EndpointError::Rcgen("certificate expiry precedes the Unix epoch".into()))?
        .as_secs();
    let mut params = rcgen::CertificateParams::new(vec![DIRECT_SERVER_NAME.to_owned()])
        .map_err(|e| EndpointError::Rcgen(e.to_string()))?;
    params.not_before = not_before.into();
    params.not_after = not_after.into();
    let key_pair = rcgen::KeyPair::generate_for(&rcgen::PKCS_ECDSA_P256_SHA256)
        .map_err(|e| EndpointError::Rcgen(e.to_string()))?;
    let cert_der = signed_certificate_der(&params, &key_pair)?;
    let key_der = Zeroizing::new(key_pair.serialize_der());
    let sha256: [u8; VOICE_CERTIFICATE_SHA256_BYTES] = Sha256::digest(&cert_der).into();
    Ok(SelfSignedCert {
        cert_der,
        key_der,
        sha256,
        not_after_unix_seconds,
    })
}

pub fn direct_transport_config() -> Arc<quinn::TransportConfig> {
    let idle_timeout =
        quinn::IdleTimeout::try_from(Duration::from_millis(u64::from(VOICE_DIRECT_IDLE_MS)))
            .expect("direct idle timeout fits QUIC varint");
    let mut transport = transport_config(None, TransportAdmission::Established);
    transport
        .max_concurrent_bidi_streams(quinn::VarInt::from_u32(1))
        .max_concurrent_uni_streams(quinn::VarInt::from_u32(VOICE_DIRECT_KEYFRAME_STREAMS_MAX))
        .max_idle_timeout(Some(idle_timeout))
        .keep_alive_interval(Some(Duration::from_millis(u64::from(
            VOICE_DIRECT_KEEP_ALIVE_MS,
        ))))
        .initial_mtu(VOICE_DIRECT_MTU)
        .min_mtu(VOICE_DIRECT_MTU)
        .mtu_discovery_config(None);
    Arc::new(transport)
}

pub fn direct_endpoint_config() -> quinn::EndpointConfig {
    let mut config = quinn::EndpointConfig::default();
    config.grease_quic_bit(false);
    config
}

fn direct_identity(own: &SelfSignedCert) -> (Vec<CertificateDer<'static>>, PrivateKeyDer<'static>) {
    let chain = vec![CertificateDer::from(own.cert_der.clone())];
    let key = PrivateKeyDer::Pkcs8(PrivatePkcs8KeyDer::from(own.key_der.to_vec()));
    (chain, key)
}

pub fn direct_client_config(
    peer_sha256: [u8; VOICE_CERTIFICATE_SHA256_BYTES],
    own: &SelfSignedCert,
) -> Result<quinn::ClientConfig, EndpointError> {
    let provider = crypto_provider();
    let (chain, key) = direct_identity(own);
    let mut crypto = rustls::ClientConfig::builder_with_provider(provider.clone())
        .with_protocol_versions(&[&rustls::version::TLS13])
        .map_err(|e| EndpointError::Tls(e.to_string()))?
        .dangerous()
        .with_custom_certificate_verifier(Arc::new(DirectPeerVerifier {
            provider,
            pinned: peer_sha256,
        }))
        .with_client_auth_cert(chain, key)
        .map_err(|e| EndpointError::Tls(e.to_string()))?;
    crypto.alpn_protocols = vec![ALPN_DIRECT.to_vec()];
    crypto.resumption = rustls::client::Resumption::disabled();
    crypto.enable_early_data = false;
    let qcc = QuicClientConfig::try_from(crypto).map_err(|e| EndpointError::Tls(e.to_string()))?;
    let mut client = quinn::ClientConfig::new(Arc::new(qcc));
    client.transport_config(direct_transport_config());
    Ok(client)
}

pub fn direct_server_config(
    peer_sha256: [u8; VOICE_CERTIFICATE_SHA256_BYTES],
    own: &SelfSignedCert,
) -> Result<quinn::ServerConfig, EndpointError> {
    let provider = crypto_provider();
    let (chain, key) = direct_identity(own);
    let mut crypto = rustls::ServerConfig::builder_with_provider(provider.clone())
        .with_protocol_versions(&[&rustls::version::TLS13])
        .map_err(|e| EndpointError::Tls(e.to_string()))?
        .with_client_cert_verifier(Arc::new(PinnedClientCertVerifier(DirectPeerVerifier {
            provider,
            pinned: peer_sha256,
        })))
        .with_single_cert(chain, key)
        .map_err(|e| EndpointError::Tls(e.to_string()))?;
    crypto.alpn_protocols = vec![ALPN_DIRECT.to_vec()];
    crypto.max_early_data_size = 0;
    crypto.send_tls13_tickets = 0;
    crypto.session_storage = Arc::new(rustls::server::NoServerSessionStorage {});
    let qsc = QuicServerConfig::try_from(crypto).map_err(|e| EndpointError::Tls(e.to_string()))?;
    let mut server = quinn::ServerConfig::with_crypto(Arc::new(qsc));
    server.transport_config(direct_transport_config());
    server.migration(true);
    Ok(server)
}

#[derive(Debug)]
struct DirectPeerVerifier {
    provider: Arc<CryptoProvider>,
    pinned: [u8; VOICE_CERTIFICATE_SHA256_BYTES],
}

impl DirectPeerVerifier {
    fn verify_leaf(
        &self,
        end_entity: &CertificateDer<'_>,
        intermediates: &[CertificateDer<'_>],
    ) -> Result<(), rustls::Error> {
        if !intermediates.is_empty() {
            return Err(rustls::Error::General(
                "direct peer certificate must stand alone".into(),
            ));
        }
        let (remaining, certificate) =
            parse_x509_certificate(end_entity.as_ref()).map_err(|error| {
                rustls::Error::General(format!("invalid X.509 certificate: {error}"))
            })?;
        if !remaining.is_empty() {
            return Err(rustls::Error::General(
                "X.509 certificate contains trailing bytes".into(),
            ));
        }
        require_x509_v3(&certificate)?;
        require_p256_key(&certificate)?;
        let digest: [u8; VOICE_CERTIFICATE_SHA256_BYTES] =
            Sha256::digest(end_entity.as_ref()).into();
        if bool::from(digest.ct_eq(&self.pinned)) {
            Ok(())
        } else {
            Err(rustls::Error::General(
                "direct peer certificate hash not pinned".into(),
            ))
        }
    }

    fn verify_tls13(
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

    fn schemes(&self) -> Vec<SignatureScheme> {
        self.provider
            .signature_verification_algorithms
            .supported_schemes()
    }
}

fn direct_refuses_tls12() -> rustls::Error {
    rustls::Error::General("direct links require TLS 1.3".into())
}

impl ServerCertVerifier for DirectPeerVerifier {
    fn verify_server_cert(
        &self,
        end_entity: &CertificateDer<'_>,
        intermediates: &[CertificateDer<'_>],
        _server_name: &ServerName<'_>,
        _ocsp_response: &[u8],
        _now: UnixTime,
    ) -> Result<ServerCertVerified, rustls::Error> {
        self.verify_leaf(end_entity, intermediates)
            .map(|()| ServerCertVerified::assertion())
    }

    fn verify_tls12_signature(
        &self,
        _message: &[u8],
        _cert: &CertificateDer<'_>,
        _dss: &DigitallySignedStruct,
    ) -> Result<HandshakeSignatureValid, rustls::Error> {
        Err(direct_refuses_tls12())
    }

    fn verify_tls13_signature(
        &self,
        message: &[u8],
        cert: &CertificateDer<'_>,
        dss: &DigitallySignedStruct,
    ) -> Result<HandshakeSignatureValid, rustls::Error> {
        self.verify_tls13(message, cert, dss)
    }

    fn supported_verify_schemes(&self) -> Vec<SignatureScheme> {
        self.schemes()
    }
}

#[derive(Debug)]
struct PinnedClientCertVerifier(DirectPeerVerifier);

impl ClientCertVerifier for PinnedClientCertVerifier {
    fn offer_client_auth(&self) -> bool {
        true
    }

    fn client_auth_mandatory(&self) -> bool {
        true
    }

    fn root_hint_subjects(&self) -> &[rustls::DistinguishedName] {
        &[]
    }

    fn verify_client_cert(
        &self,
        end_entity: &CertificateDer<'_>,
        intermediates: &[CertificateDer<'_>],
        _now: UnixTime,
    ) -> Result<ClientCertVerified, rustls::Error> {
        self.0
            .verify_leaf(end_entity, intermediates)
            .map(|()| ClientCertVerified::assertion())
    }

    fn verify_tls12_signature(
        &self,
        _message: &[u8],
        _cert: &CertificateDer<'_>,
        _dss: &DigitallySignedStruct,
    ) -> Result<HandshakeSignatureValid, rustls::Error> {
        Err(direct_refuses_tls12())
    }

    fn verify_tls13_signature(
        &self,
        message: &[u8],
        cert: &CertificateDer<'_>,
        dss: &DigitallySignedStruct,
    ) -> Result<HandshakeSignatureValid, rustls::Error> {
        self.0.verify_tls13(message, cert, dss)
    }

    fn supported_verify_schemes(&self) -> Vec<SignatureScheme> {
        self.0.schemes()
    }
}
