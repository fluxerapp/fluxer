// SPDX-License-Identifier: AGPL-3.0-or-later

use std::io;
use std::net::SocketAddr;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use tokio::sync::mpsc::error::TrySendError;
use tokio::sync::mpsc::{Receiver, Sender, UnboundedReceiver};
use tokio::sync::{OwnedSemaphorePermit, Semaphore, TryAcquireError, oneshot, watch};
use tokio::time::Instant;
use tokio_util::sync::CancellationToken;

use super::control::admission::run_accept_loop;
use super::control::plane::{BuiltControlPlane, ControlPlane, build_control_plane};
use super::control::proto::QuicTlsAuthentication;
use super::control::tls::{
    QuicTlsLifecycle, run_link_certificate_rotation, run_self_signed_rotation,
    run_web_pki_certificate_reload,
};
use super::metrics::QuicMetrics;
use super::task_ownership::TaskOwner;
use crate::tls_readiness::TlsReadiness;
use fluxer_voice_protocol::quic::protocol::MEDIA_SHUTDOWN_CLOSE_CODE;

pub use super::control::plane::{QuicTlsServerAuthentication, SfuConfig, WorkerQlogConfig};
pub use super::control::proto::{ControlDecodeError, Outbound, Request};

pub const STALE_SESSION_CODE: &str = "stale_session";
const CONTROL_INFLIGHT_MAX: usize = 1024;
const CONTROL_REQUEST_DURATION_MAX: Duration = Duration::from_millis(5_000);
pub(crate) const CERTIFICATE_LIFECYCLE_TASKS_MAX: usize = 2;
pub(crate) const SFU_FIXED_SERVICE_TASKS: usize = 2;
pub(crate) const SFU_SERVICE_TASKS_MAX: usize =
    CERTIFICATE_LIFECYCLE_TASKS_MAX + SFU_FIXED_SERVICE_TASKS;

#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum SfuCallError {
    #[error("sfu request is invalid: {0:?}")]
    Invalid(ControlDecodeError),
    #[error("sfu call deadline is outside its bound")]
    DeadlineOutOfBounds,
    #[error("sfu call admission is exhausted")]
    Exhausted,
    #[error("sfu is shutting down")]
    ShuttingDown,
    #[error("sfu call deadline elapsed")]
    DeadlineExceeded,
    #[error("sfu call stopped before it completed")]
    Stopped,
}

pub struct SfuStarted {
    pub sfu: Sfu,
    pub advisory_events: Receiver<Outbound>,
    pub lifecycle_events: UnboundedReceiver<Outbound>,
}

pub struct Sfu {
    plane: Arc<ControlPlane>,
    operation_tx: Sender<ControlWork>,
    operation_admission: Arc<Semaphore>,
    stopped: watch::Receiver<bool>,
    failure: Arc<Mutex<Option<io::Error>>>,
}

struct ControlWork {
    request: Request,
    started: Instant,
    _permit: OwnedSemaphorePermit,
    reply: oneshot::Sender<Outbound>,
}

impl Sfu {
    pub async fn start(config: SfuConfig, shutdown: CancellationToken) -> io::Result<SfuStarted> {
        let built = tokio::task::spawn_blocking(move || build_control_plane(&config))
            .await
            .map_err(|error| io::Error::other(format!("voice sfu build failed: {error}")))??;
        Ok(Self::run(built, shutdown))
    }

    fn run(built: BuiltControlPlane, shutdown: CancellationToken) -> SfuStarted {
        let BuiltControlPlane {
            plane,
            advisory_events,
            lifecycle_events,
        } = built;
        let (shutdown_tx, shutdown_rx) = watch::channel(false);
        let (operation_tx, operation_rx) = tokio::sync::mpsc::channel(CONTROL_INFLIGHT_MAX);
        let failure = Arc::new(Mutex::new(None));
        let mut tasks = TaskOwner::bounded(SFU_SERVICE_TASKS_MAX);
        spawn_certificate_lifecycle(
            &mut tasks,
            &plane,
            shutdown_rx.clone(),
            CertificateFailure {
                shutdown: shutdown.clone(),
                failure: Arc::clone(&failure),
            },
        );
        tasks.spawn(run_accept_loop(
            plane.endpoint().clone(),
            Arc::clone(&plane),
            shutdown_rx.clone(),
        ));
        tasks.spawn(run_control_operations(
            Arc::clone(&plane),
            operation_rx,
            shutdown_rx,
        ));
        let (stopped_tx, stopped) = watch::channel(false);
        let endpoint = plane.endpoint().clone();
        tokio::spawn(async move {
            shutdown.cancelled().await;
            shutdown_tx.send_replace(true);
            endpoint.close(MEDIA_SHUTDOWN_CLOSE_CODE.into(), b"voice sfu shutdown");
            tasks.shutdown().await;
            stopped_tx.send_replace(true);
        });
        SfuStarted {
            sfu: Self {
                plane,
                operation_tx,
                operation_admission: Arc::new(Semaphore::new(CONTROL_INFLIGHT_MAX)),
                stopped,
                failure,
            },
            advisory_events,
            lifecycle_events,
        }
    }

    pub fn local_addr(&self) -> io::Result<SocketAddr> {
        self.plane.endpoint().local_addr()
    }

    pub fn tls_readiness(&self) -> TlsReadiness {
        self.plane.tls_readiness()
    }

    pub fn attach_early_media(&self, desk: Arc<crate::early_media::EarlyMediaDesk>) {
        self.plane.attach_early_media(desk);
    }

    pub fn attach_link_desk(&self, desk: Arc<crate::migrate::link::LinkDesk>) {
        let plane: std::sync::Weak<dyn crate::migrate::link_media::ChannelGraphs> =
            Arc::downgrade(&self.plane) as _;
        desk.media().attach_graphs(plane);
        let pins: std::sync::Weak<dyn crate::migrate::link::LocalPins> =
            Arc::downgrade(&self.plane) as _;
        desk.attach_local_pins(pins);
        self.plane.attach_link_desk(desk);
    }

    pub fn attach_stage_link_desk(&self, desk: Arc<crate::migrate::link::LinkDesk>) {
        self.plane.attach_stage_link_desk(desk);
    }

    pub fn channel_graphs(&self) -> std::sync::Weak<dyn crate::migrate::link_media::ChannelGraphs> {
        Arc::downgrade(&self.plane) as _
    }

    pub fn endpoint(&self) -> quinn::Endpoint {
        self.plane.endpoint().clone()
    }

    pub fn quic_tls_authentication(&self) -> QuicTlsAuthentication {
        self.plane.advertised_quic_tls_authentication()
    }

    pub fn link_certificate_hashes(&self) -> Vec<[u8; 32]> {
        self.plane.link_certificate_hashes()
    }

    pub fn quic_metrics(&self) -> Vec<Arc<QuicMetrics>> {
        self.plane.quic_metrics()
    }

    pub async fn call(
        &self,
        request: Request,
        deadline: Instant,
    ) -> Result<Outbound, SfuCallError> {
        request.validate().map_err(SfuCallError::Invalid)?;
        let now = Instant::now();
        if deadline <= now || deadline > now + CONTROL_REQUEST_DURATION_MAX {
            return Err(SfuCallError::DeadlineOutOfBounds);
        }
        let permit = match Arc::clone(&self.operation_admission).try_acquire_owned() {
            Ok(permit) => permit,
            Err(TryAcquireError::NoPermits) => return Err(SfuCallError::Exhausted),
            Err(TryAcquireError::Closed) => {
                unreachable!("voice sfu control admission is never closed")
            }
        };
        let (reply, reply_rx) = oneshot::channel();
        let work = ControlWork {
            request,
            started: now,
            _permit: permit,
            reply,
        };
        match self.operation_tx.try_send(work) {
            Ok(()) => {}
            Err(TrySendError::Full(_)) => {
                unreachable!("operation admission prevents control queue exhaustion")
            }
            Err(TrySendError::Closed(_)) => return Err(SfuCallError::ShuttingDown),
        }
        tokio::time::timeout_at(deadline, reply_rx)
            .await
            .map_err(|_| SfuCallError::DeadlineExceeded)?
            .map_err(|_| SfuCallError::Stopped)
    }

    pub async fn stopped(&self) -> io::Result<()> {
        let mut stopped = self.stopped.clone();
        if stopped.wait_for(|stopped| *stopped).await.is_err() {
            return Err(io::Error::other("voice sfu supervisor stopped"));
        }
        match self
            .failure
            .lock()
            .expect("voice sfu failure lock poisoned")
            .as_ref()
        {
            Some(error) => Err(io::Error::new(error.kind(), error.to_string())),
            None => Ok(()),
        }
    }
}

#[derive(Clone)]
pub(crate) struct CertificateFailure {
    pub(crate) shutdown: CancellationToken,
    pub(crate) failure: Arc<Mutex<Option<io::Error>>>,
}

impl CertificateFailure {
    fn record(&self, error: io::Error) {
        tracing::error!(%error, "voice sfu certificate lifecycle failed");
        self.failure
            .lock()
            .expect("voice sfu failure lock poisoned")
            .get_or_insert(error);
        self.shutdown.cancel();
    }
}

fn spawn_certificate_lifecycle(
    tasks: &mut TaskOwner,
    plane: &ControlPlane,
    shutdown: watch::Receiver<bool>,
    failure: CertificateFailure,
) {
    let lifecycle = plane
        .take_certificate_lifecycle()
        .expect("QUIC certificate lifecycle is initialized");
    spawn_lifecycle_tasks(
        tasks,
        lifecycle,
        plane.endpoint().clone(),
        plane.self_signed_certificate_hashes(),
        shutdown,
        failure,
    );
}

pub(crate) fn spawn_lifecycle_tasks(
    tasks: &mut TaskOwner,
    lifecycle: QuicTlsLifecycle,
    endpoint: quinn::Endpoint,
    self_signed_hashes: Option<Arc<std::sync::RwLock<Vec<[u8; 32]>>>>,
    shutdown: watch::Receiver<bool>,
    failure: CertificateFailure,
) {
    match lifecycle {
        QuicTlsLifecycle::SelfSigned(lifecycle) => {
            let hashes = self_signed_hashes
                .expect("self-signed lifecycle requires certificate hash authentication");
            tasks.spawn(async move {
                if let Err(error) =
                    run_self_signed_rotation(endpoint, hashes, lifecycle, shutdown).await
                {
                    failure.record(error);
                }
            });
        }
        QuicTlsLifecycle::WebPki {
            web: lifecycle,
            link,
        } => {
            drop(endpoint);
            let resolver = Arc::clone(&lifecycle.resolver);
            let link_shutdown = shutdown.clone();
            let link_failure = failure.clone();
            tasks.spawn(async move {
                if let Err(error) =
                    run_link_certificate_rotation(resolver, link, link_shutdown).await
                {
                    link_failure.record(error);
                }
            });
            tasks.spawn(async move {
                if let Err(error) = run_web_pki_certificate_reload(lifecycle, shutdown).await {
                    failure.record(error);
                }
            });
        }
    }
}

pub(crate) async fn wait_for_service_interval(
    shutdown: &mut watch::Receiver<bool>,
    duration: Duration,
) -> bool {
    if *shutdown.borrow() {
        return false;
    }
    tokio::select! {
        _ = tokio::time::sleep(duration) => true,
        changed = shutdown.changed() => {
            if changed.is_err() {
                assert!(*shutdown.borrow());
            }
            false
        }
    }
}

async fn run_control_operations(
    plane: Arc<ControlPlane>,
    mut operations: Receiver<ControlWork>,
    mut shutdown: watch::Receiver<bool>,
) {
    let mut tasks = TaskOwner::bounded(CONTROL_INFLIGHT_MAX);
    loop {
        let work = tokio::select! {
            work = operations.recv() => work,
            changed = shutdown.changed() => {
                if changed.is_err() {
                    assert!(*shutdown.borrow());
                }
                operations.close();
                None
            }
        };
        let Some(work) = work else {
            break;
        };
        spawn_control_work(&mut tasks, Arc::clone(&plane), work);
    }
    while let Some(work) = operations.recv().await {
        spawn_control_work(&mut tasks, Arc::clone(&plane), work);
    }
    tasks.shutdown().await;
}

fn spawn_control_work(tasks: &mut TaskOwner, plane: Arc<ControlPlane>, work: ControlWork) {
    let task = async move {
        let ControlWork {
            request,
            started,
            _permit,
            reply,
        } = work;
        let request_kind = super::control::request_kind(&request);
        let outbound = plane.handle_request(request).await;
        tracing::debug!(
            request_kind,
            response_kind = super::control::outbound_kind(&outbound),
            latency_micros = duration_micros(started.elapsed()),
            "typed control request handled"
        );
        let _ = reply.send(outbound);
    };
    if tasks.try_spawn(task).is_err() {
        unreachable!("operation admission prevents task owner exhaustion")
    }
}

fn duration_micros(duration: Duration) -> u64 {
    u64::try_from(duration.as_micros())
        .expect("control request latency is representable as microseconds")
}
