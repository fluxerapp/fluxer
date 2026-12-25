// SPDX-License-Identifier: AGPL-3.0-or-later

use std::fs::OpenOptions;
use std::io::{self, ErrorKind, Write};
#[cfg(unix)]
use std::os::unix::fs::{OpenOptionsExt, PermissionsExt};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Condvar, Mutex, TryLockError};
use std::thread::JoinHandle;
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use quinn::Endpoint;
use tokio::sync::watch;

use crate::sfu::forward::QUIC_CONNECT_TOKEN_TTL;
use fluxer_voice_protocol::link::ALPN_LINK;
use fluxer_voice_protocol::link::stage::ALPN_STAGE_LINK;
use fluxer_voice_protocol::quic::endpoint::{
    LinkCertResolver, LoadWebPkiKey, LoadedWebPkiKey, SelfSignedCert, generate_self_signed,
    link_server_config, link_server_config_with_qlog, load_web_pki_certified_key,
    server_config_with_qlog,
};

use super::media_connection::media_alpn;
use super::plane::{QuicTlsAuthenticationState, QuicTlsServerAuthentication, WorkerQlogConfig};
use crate::sfu::api::wait_for_service_interval;

pub(crate) const SELF_SIGNED_CERT_ROTATION_INTERVAL: Duration =
    Duration::from_secs(6 * 24 * 60 * 60);
pub(crate) const CERTIFICATE_PIN_OVERLAP: Duration = QUIC_CONNECT_TOKEN_TTL;

fn self_signed_rotation_interval() -> Duration {
    SELF_SIGNED_CERT_ROTATION_INTERVAL
}
const WEB_PKI_CERTIFICATE_RELOAD_INTERVAL: Duration = Duration::from_secs(30);
pub(crate) const QUIC_QLOG_BYTES_HARD_MAX: usize = 64 * 1024 * 1024;
const QUIC_QLOG_HANDOFF_BYTES_MAX: usize = 256 * 1024;
const QUIC_QLOG_SHUTDOWN_TIMEOUT: Duration = Duration::from_secs(1);
const QUIC_QLOG_WRITER_THREADS_PROCESS_MAX: usize = 1;

const _: () = assert!(QUIC_QLOG_WRITER_THREADS_PROCESS_MAX > 0);

static QLOG_WRITER_REGISTRY: Mutex<QlogWriterRegistry> = Mutex::new(QlogWriterRegistry {
    active: 0,
    quarantined: None,
    panicked: false,
});

pub(crate) struct LinkServerConfig {
    current: std::sync::RwLock<Arc<quinn::ServerConfig>>,
    qlog: Option<quinn::QlogStream>,
}

impl LinkServerConfig {
    fn new(server: &quinn::ServerConfig, qlog: Option<quinn::QlogStream>) -> Arc<Self> {
        Arc::new(Self {
            current: std::sync::RwLock::new(Arc::new(link_server_config(server, qlog.clone()))),
            qlog,
        })
    }

    fn replace(&self, server: &quinn::ServerConfig) {
        let next = Arc::new(link_server_config(server, self.qlog.clone()));
        *self
            .current
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = next;
    }

    pub(crate) fn current(&self) -> Arc<quinn::ServerConfig> {
        Arc::clone(
            &self
                .current
                .read()
                .unwrap_or_else(std::sync::PoisonError::into_inner),
        )
    }
}

pub(crate) struct ResolvedQuicTls {
    pub(crate) server_config: quinn::ServerConfig,
    pub(crate) link_server_config: Arc<LinkServerConfig>,
    pub(crate) authentication: QuicTlsAuthenticationState,
    pub(crate) served_not_after: Arc<AtomicU64>,
    pub(crate) rotation_failures: Arc<AtomicU64>,
    pub(crate) lifecycle: QuicTlsLifecycle,
}

pub(crate) struct SelfSignedCertLifecycle {
    pub(super) current: SelfSignedCert,
    pub(super) link_server_config: Arc<LinkServerConfig>,
    pub(super) subject_alt_names: Vec<String>,
    pub(super) qlog: Option<quinn::QlogStream>,
    pub(super) served_not_after: Arc<AtomicU64>,
}

pub(crate) struct WebPkiCertLifecycle {
    pub(super) certificate_file: PathBuf,
    pub(super) private_key_file: PathBuf,
    pub(super) server_name: String,
    pub(super) current_chain_der_digest: [u8; 32],
    pub(super) current_not_after_unix_seconds: u64,
    pub(crate) resolver: Arc<LinkCertResolver>,
    pub(super) served_not_after: Arc<AtomicU64>,
    pub(super) rotation_failures: Arc<AtomicU64>,
}

pub(crate) struct LinkCertLifecycle {
    pub(super) current: SelfSignedCert,
    pub(super) subject_alt_names: Vec<String>,
    pub(super) hashes: Arc<std::sync::RwLock<Vec<[u8; 32]>>>,
}

pub(crate) enum QuicTlsLifecycle {
    SelfSigned(SelfSignedCertLifecycle),
    WebPki {
        web: WebPkiCertLifecycle,
        link: LinkCertLifecycle,
    },
}

struct BoundedQlogWriter {
    handoff: Arc<QlogHandoff>,
    writer_thread: Option<JoinHandle<()>>,
}

struct QlogWriterRegistry {
    active: usize,
    quarantined: Option<JoinHandle<()>>,
    panicked: bool,
}

struct QlogWriterClaim;

struct QlogHandoff {
    state: Mutex<QlogHandoffState>,
    ready: Condvar,
    completed: Condvar,
    overload_dropped_bytes: AtomicU64,
    truncation_dropped_bytes: AtomicU64,
    overload_reported: AtomicBool,
    truncation_reported: AtomicBool,
    capture_stopped: AtomicBool,
}

struct QlogHandoffState {
    fill: Vec<u8>,
    remaining: usize,
    shutdown: bool,
    writer_completed: bool,
    failure: Option<QlogWriteFailure>,
}

#[derive(Clone)]
struct QlogWriteFailure {
    kind: ErrorKind,
    message: Arc<str>,
}

impl Write for BoundedQlogWriter {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        if buf.is_empty() {
            return Ok(0);
        }
        if self.handoff.capture_stopped.load(Ordering::Relaxed) {
            return Ok(buf.len());
        }
        let mut state = match self.handoff.state.try_lock() {
            Ok(state) => state,
            Err(TryLockError::WouldBlock) => {
                record_qlog_drop(&self.handoff.overload_dropped_bytes, buf.len());
                self.handoff.capture_stopped.store(true, Ordering::Relaxed);
                self.handoff.ready.notify_one();
                return Ok(buf.len());
            }
            Err(TryLockError::Poisoned(_)) => {
                return Err(io::Error::other("QUIC qlog handoff lock poisoned"));
            }
        };
        if let Some(failure) = &state.failure {
            return Err(qlog_failure_error(failure));
        }
        let within_file_limit = buf.len().min(state.remaining);
        let available = state.fill.capacity() - state.fill.len();
        let admitted = within_file_limit.min(available);
        if admitted > 0 {
            state.fill.extend_from_slice(&buf[..admitted]);
            state.remaining -= admitted;
            self.handoff.ready.notify_one();
        }
        let overload_dropped = within_file_limit - admitted;
        let truncation_dropped = buf.len() - within_file_limit;
        if overload_dropped > 0 {
            record_qlog_drop(&self.handoff.overload_dropped_bytes, overload_dropped);
            self.handoff.capture_stopped.store(true, Ordering::Relaxed);
        }
        if truncation_dropped > 0 {
            record_qlog_drop(&self.handoff.truncation_dropped_bytes, truncation_dropped);
            self.handoff.capture_stopped.store(true, Ordering::Relaxed);
        }
        Ok(buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        self.handoff.ready.notify_one();
        let state = match self.handoff.state.try_lock() {
            Ok(state) => state,
            Err(TryLockError::WouldBlock) => return Ok(()),
            Err(TryLockError::Poisoned(_)) => {
                return Err(io::Error::other("QUIC qlog handoff lock poisoned"));
            }
        };
        match &state.failure {
            Some(failure) => Err(qlog_failure_error(failure)),
            None => Ok(()),
        }
    }
}

impl BoundedQlogWriter {
    fn new(file: std::fs::File, bytes_max: usize) -> io::Result<Self> {
        assert!(bytes_max > 0);
        assert!(bytes_max <= QUIC_QLOG_BYTES_HARD_MAX);
        let claim = claim_qlog_writer()?;
        let buffer_bytes = bytes_max.min(QUIC_QLOG_HANDOFF_BYTES_MAX);
        let handoff = Arc::new(QlogHandoff {
            state: Mutex::new(QlogHandoffState {
                fill: Vec::with_capacity(buffer_bytes),
                remaining: bytes_max,
                shutdown: false,
                writer_completed: false,
                failure: None,
            }),
            ready: Condvar::new(),
            completed: Condvar::new(),
            overload_dropped_bytes: AtomicU64::new(0),
            truncation_dropped_bytes: AtomicU64::new(0),
            overload_reported: AtomicBool::new(false),
            truncation_reported: AtomicBool::new(false),
            capture_stopped: AtomicBool::new(false),
        });
        let writer_handoff = Arc::clone(&handoff);
        let writer_thread = std::thread::Builder::new()
            .name("fluxer-quic-qlog".to_owned())
            .spawn(move || {
                run_qlog_writer(file, writer_handoff, buffer_bytes);
                drop(claim);
            })?;
        Ok(Self {
            handoff,
            writer_thread: Some(writer_thread),
        })
    }
}

impl Drop for BoundedQlogWriter {
    fn drop(&mut self) {
        let Some(writer_thread) = self.writer_thread.take() else {
            return;
        };
        if !request_qlog_writer_shutdown(&self.handoff) {
            tracing::error!("QUIC qlog writer exceeded its shutdown deadline");
            quarantine_qlog_writer(writer_thread);
            return;
        }
        if writer_thread.join().is_err() {
            tracing::error!("QUIC qlog writer thread panicked");
            record_qlog_writer_panic();
        }
    }
}

impl Drop for QlogWriterClaim {
    fn drop(&mut self) {
        let mut registry = QLOG_WRITER_REGISTRY
            .lock()
            .expect("QUIC qlog writer registry lock poisoned");
        assert!(registry.active > 0);
        registry.active -= 1;
    }
}

fn claim_qlog_writer() -> io::Result<QlogWriterClaim> {
    let mut registry = QLOG_WRITER_REGISTRY
        .lock()
        .expect("QUIC qlog writer registry lock poisoned");
    reap_quarantined_qlog_writer(&mut registry);
    if registry.panicked {
        return Err(io::Error::other("previous QUIC qlog writer panicked"));
    }
    if registry.quarantined.is_some() || registry.active >= QUIC_QLOG_WRITER_THREADS_PROCESS_MAX {
        return Err(io::Error::new(
            ErrorKind::WouldBlock,
            "QUIC qlog writer process capacity is exhausted",
        ));
    }
    registry.active += 1;
    assert!(registry.active <= QUIC_QLOG_WRITER_THREADS_PROCESS_MAX);
    Ok(QlogWriterClaim)
}

fn quarantine_qlog_writer(writer: JoinHandle<()>) {
    let mut registry = QLOG_WRITER_REGISTRY
        .lock()
        .expect("QUIC qlog writer registry lock poisoned");
    reap_quarantined_qlog_writer(&mut registry);
    if writer.is_finished() {
        if writer.join().is_err() {
            registry.panicked = true;
        }
        return;
    }
    assert!(registry.quarantined.is_none());
    registry.quarantined = Some(writer);
}

fn reap_quarantined_qlog_writer(registry: &mut QlogWriterRegistry) {
    let Some(writer) = registry.quarantined.as_ref() else {
        return;
    };
    if !writer.is_finished() {
        return;
    }
    let writer = registry
        .quarantined
        .take()
        .expect("finished QUIC qlog quarantine remains owned");
    if writer.join().is_err() {
        registry.panicked = true;
    }
}

fn record_qlog_writer_panic() {
    QLOG_WRITER_REGISTRY
        .lock()
        .expect("QUIC qlog writer registry lock poisoned")
        .panicked = true;
}

fn run_qlog_writer(mut file: std::fs::File, handoff: Arc<QlogHandoff>, buffer_bytes: usize) {
    let mut write_buffer = Vec::with_capacity(buffer_bytes);
    loop {
        let mut state = handoff
            .state
            .lock()
            .expect("QUIC qlog handoff lock poisoned");
        loop {
            let buffer_empty = state.fill.is_empty();
            let writer_active = !state.shutdown;
            if !buffer_empty {
                break;
            }
            if !writer_active {
                break;
            }
            if qlog_drop_report_pending(&handoff) {
                break;
            }
            state = handoff
                .ready
                .wait(state)
                .expect("QUIC qlog handoff lock poisoned while waiting");
        }
        let buffer_empty = state.fill.is_empty();
        let shutting_down = state.shutdown;
        if buffer_empty {
            if shutting_down {
                break;
            }
            drop(state);
            report_qlog_drops(&handoff);
            continue;
        }
        std::mem::swap(&mut state.fill, &mut write_buffer);
        drop(state);
        if let Err(error) = file.write_all(&write_buffer) {
            finish_qlog_writer(&handoff, Some(error));
            return;
        }
        write_buffer.clear();
        report_qlog_drops(&handoff);
    }
    let failure = file.flush().err();
    finish_qlog_writer(&handoff, failure);
}

fn finish_qlog_writer(handoff: &QlogHandoff, failure: Option<io::Error>) {
    let mut state = handoff
        .state
        .lock()
        .expect("QUIC qlog handoff lock poisoned at completion");
    if let Some(error) = failure {
        tracing::error!(error = %error, "QUIC qlog writer failed");
        state.failure = Some(QlogWriteFailure {
            kind: error.kind(),
            message: Arc::from(error.to_string()),
        });
    }
    state.writer_completed = true;
    drop(state);
    report_qlog_drops(handoff);
    handoff.completed.notify_all();
}

fn request_qlog_writer_shutdown(handoff: &QlogHandoff) -> bool {
    let mut state = match handoff.state.lock() {
        Ok(state) => state,
        Err(_) => return false,
    };
    state.shutdown = true;
    handoff.ready.notify_one();
    let waited = handoff
        .completed
        .wait_timeout_while(state, QUIC_QLOG_SHUTDOWN_TIMEOUT, |state| {
            !state.writer_completed
        });
    match waited {
        Ok((state, timeout)) => {
            if timeout.timed_out() {
                return false;
            }
            state.writer_completed
        }
        Err(_) => false,
    }
}

fn record_qlog_drop(counter: &AtomicU64, dropped_bytes: usize) {
    let dropped_bytes = u64::try_from(dropped_bytes).expect("qlog write length fits u64");
    counter
        .try_update(Ordering::Relaxed, Ordering::Relaxed, |current| {
            Some(current.saturating_add(dropped_bytes))
        })
        .expect("qlog drop counter update always produces a value");
}

fn report_qlog_drops(handoff: &QlogHandoff) {
    report_qlog_drop_once(
        &handoff.overload_dropped_bytes,
        &handoff.overload_reported,
        "bounded QUIC qlog handoff overloaded",
    );
    report_qlog_drop_once(
        &handoff.truncation_dropped_bytes,
        &handoff.truncation_reported,
        "bounded QUIC qlog capture reached its byte limit",
    );
}

fn qlog_drop_report_pending(handoff: &QlogHandoff) -> bool {
    let overload_pending = handoff.overload_dropped_bytes.load(Ordering::Relaxed) > 0;
    if overload_pending && !handoff.overload_reported.load(Ordering::Relaxed) {
        return true;
    }
    let truncation_pending = handoff.truncation_dropped_bytes.load(Ordering::Relaxed) > 0;
    if !truncation_pending {
        return false;
    }
    !handoff.truncation_reported.load(Ordering::Relaxed)
}

fn report_qlog_drop_once(counter: &AtomicU64, reported: &AtomicBool, message: &'static str) {
    let dropped_bytes = counter.load(Ordering::Relaxed);
    if dropped_bytes == 0 {
        return;
    }
    if reported.swap(true, Ordering::Relaxed) {
        return;
    }
    tracing::warn!(dropped_bytes, message);
}

fn qlog_failure_error(failure: &QlogWriteFailure) -> io::Error {
    io::Error::new(failure.kind, failure.message.to_string())
}

pub(crate) fn resolve_quic_tls(
    authentication: &QuicTlsServerAuthentication,
    qlog: &WorkerQlogConfig,
) -> io::Result<ResolvedQuicTls> {
    match authentication {
        QuicTlsServerAuthentication::CertificateHash { host } => {
            resolve_certificate_hash_quic_tls(host, qlog)
        }
        QuicTlsServerAuthentication::WebPki {
            server_name,
            certificate_file,
            private_key_file,
        } => resolve_web_pki_quic_tls(certificate_file, private_key_file, server_name, qlog),
    }
}

fn resolve_certificate_hash_quic_tls(
    host: &str,
    qlog: &WorkerQlogConfig,
) -> io::Result<ResolvedQuicTls> {
    if host.is_empty() {
        return Err(io::Error::new(
            ErrorKind::InvalidInput,
            "certificate hash QUIC host must not be empty",
        ));
    }
    let subject_alt_names = vec![host.to_string()];
    let cert = generate_self_signed(subject_alt_names.clone())
        .map_err(|error| io::Error::other(format!("self-signed cert: {error}")))?;
    let qlog = optional_qlog_stream(qlog)?;
    let server_config = server_config_with_qlog(&cert, media_alpn(), qlog.clone())
        .map_err(|error| io::Error::other(format!("quic server config: {error}")))?;
    let link_server_config = LinkServerConfig::new(&server_config, qlog.clone());
    let hashes = Arc::new(std::sync::RwLock::new(vec![cert.sha256]));
    let served_not_after = Arc::new(AtomicU64::new(cert.not_after_unix_seconds));
    Ok(ResolvedQuicTls {
        server_config,
        link_server_config: Arc::clone(&link_server_config),
        authentication: QuicTlsAuthenticationState::CertificateHash(hashes),
        served_not_after: Arc::clone(&served_not_after),
        rotation_failures: Arc::default(),
        lifecycle: QuicTlsLifecycle::SelfSigned(SelfSignedCertLifecycle {
            current: cert,
            link_server_config,
            subject_alt_names,
            qlog,
            served_not_after,
        }),
    })
}

fn resolve_web_pki_quic_tls(
    certificate_file: &Path,
    private_key_file: &Path,
    server_name: &str,
    qlog: &WorkerQlogConfig,
) -> io::Result<ResolvedQuicTls> {
    let qlog = optional_qlog_stream(qlog)?;
    let loaded = load_web_pki_certified_key(LoadWebPkiKey {
        certificate_file,
        private_key_file,
        server_name,
    })
    .map_err(|error| io::Error::other(format!("quic server config: {error}")))?;
    let subject_alt_names = vec![server_name.to_owned()];
    let link = generate_self_signed(subject_alt_names.clone())
        .map_err(|error| io::Error::other(format!("link certificate: {error}")))?;
    let resolver = Arc::new(
        LinkCertResolver::new(Arc::clone(&loaded.key), &link, link_alpn())
            .map_err(|error| io::Error::other(format!("link certificate: {error}")))?,
    );
    let server_config =
        link_server_config_with_qlog(Arc::clone(&resolver), media_alpn(), qlog.clone())
            .map_err(|error| io::Error::other(format!("quic server config: {error}")))?;
    let link_server_config = LinkServerConfig::new(&server_config, qlog);
    let link_hashes = Arc::new(std::sync::RwLock::new(vec![link.sha256]));
    let served_not_after = Arc::new(AtomicU64::new(loaded.not_after_unix_seconds));
    let rotation_failures = Arc::new(AtomicU64::new(0));
    Ok(ResolvedQuicTls {
        server_config,
        link_server_config,
        authentication: QuicTlsAuthenticationState::WebPki(Arc::clone(&link_hashes)),
        served_not_after: Arc::clone(&served_not_after),
        rotation_failures: Arc::clone(&rotation_failures),
        lifecycle: QuicTlsLifecycle::WebPki {
            web: WebPkiCertLifecycle {
                certificate_file: certificate_file.to_path_buf(),
                private_key_file: private_key_file.to_path_buf(),
                server_name: server_name.to_owned(),
                current_chain_der_digest: loaded.chain_der_digest,
                current_not_after_unix_seconds: loaded.not_after_unix_seconds,
                resolver,
                served_not_after,
                rotation_failures,
            },
            link: LinkCertLifecycle {
                current: link,
                subject_alt_names,
                hashes: link_hashes,
            },
        },
    })
}

pub(super) fn link_alpn() -> Vec<Vec<u8>> {
    vec![ALPN_LINK.to_vec(), ALPN_STAGE_LINK.to_vec()]
}

fn optional_qlog_stream(config: &WorkerQlogConfig) -> io::Result<Option<quinn::QlogStream>> {
    let Some(path) = &config.path else {
        return Ok(None);
    };
    if path.as_os_str().is_empty() {
        return Err(io::Error::new(
            ErrorKind::InvalidInput,
            "voice worker qlog path must not be empty",
        ));
    }
    if config.max_bytes == 0 {
        return Err(io::Error::new(
            ErrorKind::InvalidInput,
            format!("voice worker qlog size must be in 1..={QUIC_QLOG_BYTES_HARD_MAX}"),
        ));
    }
    if config.max_bytes > QUIC_QLOG_BYTES_HARD_MAX {
        return Err(io::Error::new(
            ErrorKind::InvalidInput,
            format!("voice worker qlog size must be in 1..={QUIC_QLOG_BYTES_HARD_MAX}"),
        ));
    }
    let file = open_qlog_file(path)?;
    let writer = BoundedQlogWriter::new(file, config.max_bytes)?;
    let mut qlog_config = quinn::QlogConfig::default();
    qlog_config
        .writer(Box::new(writer))
        .title(Some("Fluxer voice SFU QUIC".into()))
        .description(Some(format!("bounded capture: {} bytes", config.max_bytes)));
    let stream = qlog_config
        .into_stream()
        .ok_or_else(|| io::Error::other("failed to initialize bounded QUIC qlog"))?;
    tracing::info!(
        bytes_max = config.max_bytes,
        "enabled bounded QUIC qlog capture"
    );
    Ok(Some(stream))
}

fn open_qlog_file(path: &Path) -> io::Result<std::fs::File> {
    let mut options = OpenOptions::new();
    options.create(true).truncate(true).write(true);
    #[cfg(unix)]
    options.mode(0o600);
    let file = options.open(path)?;
    #[cfg(unix)]
    file.set_permissions(std::fs::Permissions::from_mode(0o600))?;
    Ok(file)
}

pub(crate) async fn run_self_signed_rotation(
    endpoint: Endpoint,
    leaf_certificate_sha256s: Arc<std::sync::RwLock<Vec<[u8; 32]>>>,
    lifecycle: SelfSignedCertLifecycle,
    mut shutdown: watch::Receiver<bool>,
) -> io::Result<()> {
    let SelfSignedCertLifecycle {
        mut current,
        link_server_config,
        subject_alt_names,
        qlog,
        served_not_after,
    } = lifecycle;
    loop {
        if !wait_for_service_interval(&mut shutdown, self_signed_rotation_interval()).await {
            return Ok(());
        }
        let (next, next_config) =
            generate_self_signed_replacement(&subject_alt_names, qlog.clone()).await?;
        replace_advertised_leaf_certificate_hashes(
            &leaf_certificate_sha256s,
            vec![current.sha256, next.sha256],
        );
        if !wait_for_service_interval(&mut shutdown, QUIC_CONNECT_TOKEN_TTL).await {
            return Ok(());
        }
        link_server_config.replace(&next_config);
        endpoint.set_server_config(Some(next_config));
        served_not_after.store(next.not_after_unix_seconds, Ordering::Release);
        replace_advertised_leaf_certificate_hashes(
            &leaf_certificate_sha256s,
            vec![next.sha256, current.sha256],
        );
        if !wait_for_service_interval(&mut shutdown, CERTIFICATE_PIN_OVERLAP).await {
            return Ok(());
        }
        replace_advertised_leaf_certificate_hashes(&leaf_certificate_sha256s, vec![next.sha256]);
        tracing::info!("rotated self-signed QUIC certificate with bounded pin overlap");
        current = next;
    }
}

pub(crate) async fn run_web_pki_certificate_reload(
    lifecycle: WebPkiCertLifecycle,
    mut shutdown: watch::Receiver<bool>,
) -> io::Result<()> {
    let WebPkiCertLifecycle {
        certificate_file,
        private_key_file,
        server_name,
        mut current_chain_der_digest,
        mut current_not_after_unix_seconds,
        resolver,
        served_not_after,
        rotation_failures,
    } = lifecycle;
    loop {
        let now_unix_seconds = current_unix_seconds()?;
        let time_until_expiry =
            certificate_time_until_expiry(current_not_after_unix_seconds, now_unix_seconds);
        let wait = WEB_PKI_CERTIFICATE_RELOAD_INTERVAL.min(time_until_expiry);
        if !wait_for_service_interval(&mut shutdown, wait).await {
            return Ok(());
        }
        let loaded = load_web_pki_replacement(
            certificate_file.clone(),
            private_key_file.clone(),
            server_name.clone(),
        )
        .await;
        match loaded {
            Ok(next) => {
                let loaded_at_unix_seconds = current_unix_seconds()?;
                if next.not_after_unix_seconds <= loaded_at_unix_seconds {
                    return Err(io::Error::other(format!(
                        "loaded Web PKI QUIC certificate expired at {}",
                        next.not_after_unix_seconds
                    )));
                }
                if next.chain_der_digest != current_chain_der_digest {
                    resolver.replace_web(Arc::clone(&next.key));
                    tracing::info!(
                        certificate_file = %certificate_file.display(),
                        not_after_unix_seconds = next.not_after_unix_seconds,
                        "reloaded validated Web PKI QUIC certificate chain"
                    );
                }
                current_chain_der_digest = next.chain_der_digest;
                current_not_after_unix_seconds = next.not_after_unix_seconds;
                served_not_after.store(current_not_after_unix_seconds, Ordering::Release);
            }
            Err(error) => {
                let now_unix_seconds = current_unix_seconds()?;
                if now_unix_seconds >= current_not_after_unix_seconds {
                    return Err(io::Error::other(format!(
                        "served Web PKI QUIC certificate expired at {current_not_after_unix_seconds} and replacement material is invalid: {error}"
                    )));
                }
                rotation_failures.fetch_add(1, Ordering::Relaxed);
                tracing::error!(
                    certificate_file = %certificate_file.display(),
                    current_not_after_unix_seconds,
                    error = %error,
                    "Web PKI QUIC certificate reload failed; retaining current valid configuration"
                );
            }
        }
    }
}

async fn generate_self_signed_replacement(
    subject_alt_names: &[String],
    qlog: Option<quinn::QlogStream>,
) -> io::Result<(SelfSignedCert, quinn::ServerConfig)> {
    let subject_alt_names = subject_alt_names.to_vec();
    off_runtime(move || {
        let certificate = generate_self_signed(subject_alt_names).map_err(io::Error::other)?;
        let server_config =
            server_config_with_qlog(&certificate, media_alpn(), qlog).map_err(io::Error::other)?;
        Ok((certificate, server_config))
    })
    .await
    .map_err(blocking_tls_task_error)?
}

async fn load_web_pki_replacement(
    certificate_file: PathBuf,
    private_key_file: PathBuf,
    server_name: String,
) -> io::Result<LoadedWebPkiKey> {
    off_runtime(move || {
        load_web_pki_certified_key(LoadWebPkiKey {
            certificate_file: &certificate_file,
            private_key_file: &private_key_file,
            server_name: &server_name,
        })
        .map_err(io::Error::other)
    })
    .await
    .map_err(blocking_tls_task_error)?
}

pub(crate) async fn run_link_certificate_rotation(
    resolver: Arc<LinkCertResolver>,
    link: LinkCertLifecycle,
    mut shutdown: watch::Receiver<bool>,
) -> io::Result<()> {
    let LinkCertLifecycle {
        mut current,
        subject_alt_names,
        hashes,
    } = link;
    loop {
        if !wait_for_service_interval(&mut shutdown, SELF_SIGNED_CERT_ROTATION_INTERVAL).await {
            return Ok(());
        }
        let names = subject_alt_names.clone();
        let next = off_runtime(move || generate_self_signed(names))
            .await
            .map_err(blocking_tls_task_error)?
            .map_err(io::Error::other)?;
        replace_advertised_leaf_certificate_hashes(&hashes, vec![current.sha256, next.sha256]);
        if !wait_for_service_interval(&mut shutdown, QUIC_CONNECT_TOKEN_TTL).await {
            return Ok(());
        }
        resolver.replace_link(&next).map_err(io::Error::other)?;
        replace_advertised_leaf_certificate_hashes(&hashes, vec![next.sha256, current.sha256]);
        if !wait_for_service_interval(&mut shutdown, CERTIFICATE_PIN_OVERLAP).await {
            return Ok(());
        }
        replace_advertised_leaf_certificate_hashes(&hashes, vec![next.sha256]);
        tracing::info!("rotated the node link certificate with bounded pin overlap");
        current = next;
    }
}

async fn off_runtime<T, F>(work: F) -> Result<T, tokio::task::JoinError>
where
    T: Send + 'static,
    F: FnOnce() -> T + Send + 'static,
{
    tokio::task::spawn_blocking(work).await
}

fn blocking_tls_task_error(error: tokio::task::JoinError) -> io::Error {
    io::Error::other(format!("blocking QUIC TLS task failed: {error}"))
}

fn certificate_time_until_expiry(not_after_unix_seconds: u64, now_unix_seconds: u64) -> Duration {
    if now_unix_seconds >= not_after_unix_seconds {
        return Duration::ZERO;
    }
    let remaining = not_after_unix_seconds
        .checked_sub(now_unix_seconds)
        .expect("unexpired certificate timestamp remains after the current time");
    Duration::from_secs(remaining)
}

fn current_unix_seconds() -> io::Result<u64> {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|duration| duration.as_secs())
        .map_err(|error| io::Error::other(format!("system clock precedes Unix epoch: {error}")))
}

pub(super) fn read_leaf_certificate_hashes(
    leaf_certificate_sha256s: &std::sync::RwLock<Vec<[u8; 32]>>,
) -> Vec<[u8; 32]> {
    leaf_certificate_sha256s
        .read()
        .expect("leaf certificate hash state lock poisoned")
        .clone()
}

fn replace_advertised_leaf_certificate_hashes(
    leaf_certificate_sha256s: &std::sync::RwLock<Vec<[u8; 32]>>,
    next: Vec<[u8; 32]>,
) {
    assert!(!next.is_empty());
    assert!(next.len() <= 2);
    if next.len() == 2 {
        assert_ne!(next[0], next[1]);
    }
    *leaf_certificate_sha256s
        .write()
        .expect("leaf certificate hash state lock poisoned") = next;
}
