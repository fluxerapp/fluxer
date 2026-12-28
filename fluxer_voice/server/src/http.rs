// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, OnceLock, Weak};
use std::time::Duration;

use anyhow::Context as _;
use axum::Json;
use axum::Router;
use axum::extract::State;
use axum::http::StatusCode;
use axum::http::Uri;
use axum::response::IntoResponse;
use axum::routing::{get, post};
use serde::Serialize;
use tokio::net::TcpListener;
use tokio::sync::Notify;
use tokio_util::sync::CancellationToken;

use crate::auth::{NodeCredentials, unix_now};
use crate::budget::{LoadSource, NodeCapacity, run_node_budget};
use crate::channel::registry::Registry;
use crate::channel::room::RoomDeps;
use crate::channel::roster::RoomLimits;
use crate::config::{Config, TlsMode};
use crate::control::http::{ControlApi, router as control_router};
use crate::control::migrate::MigDesk;
use crate::control::outbox::{FLUSH_TIMEOUT, Outbox};
use crate::control::pending::ControlTables;
use crate::control::qos::{QosDesk, QosFailure, SessionsBody};
use crate::control::stage::SpanYields;
use crate::dave::metrics::DaveTotals;
use crate::drain::{Drain, DrainTrigger, EVACUATION_TIMEOUT, HttpNodeApi};
use crate::early_media::{EarlyMediaDesk, EarlyMediaLimits, EarlyMediaTransport};
use crate::limits::{IngressBudget, run_budget_meter};
use crate::metrics::{MetricsEndpoint, MetricsSources, router as metrics_router};
use crate::migrate::link::{LinkConnection, LinkDesk, LinkIdentity};
use crate::migrate::plane::LinkPlane;
use crate::qos::NodeQos;
use crate::sfu::api::{QuicTlsServerAuthentication, Sfu, SfuConfig, WorkerQlogConfig};
use crate::sfu::caps::{SfuResourcePolicy, VideoEncodeCeiling, VideoSourceCeiling, VoiceCaps};
use crate::sfu::control::tls::QUIC_QLOG_BYTES_HARD_MAX;
use crate::sfu::egress_budget::EgressBudget;
use crate::sfu::ingress_limit::IngressCaps;
use crate::sfu::qos_bridge::{SfuQos, SfuQosActuator};
use crate::sfu::router::{RouterMetrics, SfuRouter};
use crate::signalling::admission::{
    Admission, ClientIpResolver, PeerAddr, UPGRADE_BURST, UPGRADE_RATE_PER_SECOND, UpgradeBuckets,
    VoiceListener,
};
use crate::signalling::metrics::SignallingMetrics;
use crate::signalling::ready::NodeMedia;
use crate::signalling::session::{RoomDirectory, VoiceContext};
use crate::signalling::ws::router as voice_router;
use crate::tls_readiness::TlsReadiness;
use fluxer_voice_protocol::signalling::VOICE_DAVE_PROTOCOL_VERSION;

const QLOG_FILE_NAME: &str = "quic.qlog";
const ROOMS_RETIRED_POLL: Duration = Duration::from_millis(20);

#[derive(Debug)]
pub struct NodeState {
    boot_id: String,
    ready: AtomicBool,
    draining: AtomicBool,
    sessions: AtomicUsize,
    sessions_changed: Notify,
    pending_sockets: AtomicUsize,
    pending_sockets_max: AtomicUsize,
    certificate: OnceLock<TlsReadiness>,
    drain_started_ms: AtomicU64,
    drain_deadline_ms: AtomicU64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct DrainWindow {
    pub started_ms: u64,
    pub deadline_ms: u64,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct Health {
    pub ready: bool,
    pub draining: bool,
    pub sessions: usize,
    pub boot_id: String,
}

impl NodeState {
    pub fn new(boot_id: String) -> Self {
        Self {
            boot_id,
            ready: AtomicBool::new(false),
            draining: AtomicBool::new(false),
            sessions: AtomicUsize::new(0),
            sessions_changed: Notify::new(),
            pending_sockets: AtomicUsize::new(0),
            pending_sockets_max: AtomicUsize::new(0),
            certificate: OnceLock::new(),
            drain_started_ms: AtomicU64::new(0),
            drain_deadline_ms: AtomicU64::new(0),
        }
    }

    pub fn begin_drain(&self, now_ms: u64, timeout: Duration) {
        let timeout_ms = u64::try_from(timeout.as_millis()).unwrap_or(u64::MAX);
        self.drain_started_ms.store(now_ms, Ordering::Release);
        self.drain_deadline_ms
            .store(now_ms.saturating_add(timeout_ms), Ordering::Release);
        self.set_draining(true);
    }

    pub fn drain_window(&self) -> Option<DrainWindow> {
        let started_ms = self.drain_started_ms.load(Ordering::Acquire);
        (self.is_draining() && started_ms > 0).then(|| DrainWindow {
            started_ms,
            deadline_ms: self.drain_deadline_ms.load(Ordering::Acquire),
        })
    }

    pub fn boot_id(&self) -> &str {
        &self.boot_id
    }

    pub fn set_ready(&self, ready: bool) {
        self.ready.store(ready, Ordering::Release);
    }

    pub fn set_draining(&self, draining: bool) {
        self.draining.store(draining, Ordering::Release);
    }

    pub fn try_add_session(&self, limit: usize) -> Result<usize, usize> {
        let added = self
            .sessions
            .try_update(Ordering::AcqRel, Ordering::Acquire, |current| {
                (current < limit).then_some(current + 1)
            });
        if added.is_ok() {
            self.sessions_changed.notify_waiters();
        }
        added
    }

    pub fn remove_session(&self) {
        self.sessions.fetch_sub(1, Ordering::AcqRel);
        self.sessions_changed.notify_waiters();
    }

    pub fn sessions(&self) -> usize {
        self.sessions.load(Ordering::Acquire)
    }

    pub fn set_pending_sockets(&self, pending: usize, pending_max: usize) {
        self.pending_sockets_max
            .store(pending_max, Ordering::Release);
        self.pending_sockets.store(pending, Ordering::Release);
    }

    pub fn pending_sockets_headroom(&self) -> Option<usize> {
        let pending_max = self.pending_sockets_max.load(Ordering::Acquire);
        (pending_max > 0)
            .then(|| pending_max.saturating_sub(self.pending_sockets.load(Ordering::Acquire)))
    }

    pub async fn wait_empty(&self) {
        loop {
            let changed = self.sessions_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if self.sessions() == 0 {
                return;
            }
            changed.await;
        }
    }

    pub fn watch_certificate(&self, certificate: TlsReadiness) {
        if self.certificate.set(certificate).is_err() {
            tracing::warn!(
                event = "voice_certificate_already_watched",
                "voice node readiness already watches a certificate"
            );
        }
    }

    pub fn health(&self) -> Health {
        Health {
            ready: self.is_ready(),
            draining: self.is_draining(),
            sessions: self.sessions(),
            boot_id: self.boot_id.clone(),
        }
    }

    pub fn is_draining(&self) -> bool {
        self.draining.load(Ordering::Acquire)
    }

    pub fn is_ready(&self) -> bool {
        self.ready.load(Ordering::Acquire)
            && self
                .certificate
                .get()
                .is_none_or(|certificate| certificate.ready(unix_now()))
    }
}

pub fn new_boot_id() -> anyhow::Result<String> {
    let mut bytes = [0u8; 16];
    crate::entropy::fill(&mut bytes).map_err(|error| anyhow::anyhow!("boot id: {error}"))?;
    Ok(hex::encode(bytes))
}

pub fn public_router(
    state: Arc<NodeState>,
    control: Arc<ControlApi>,
    voice: Arc<VoiceContext>,
    metrics: Arc<MetricsEndpoint>,
) -> Router {
    Router::new()
        .route("/", get(root))
        .route(LIVENESS_PATH, get(live))
        .with_state(state)
        .merge(control_router(control))
        .merge(voice_router(voice))
        .merge(metrics_router(metrics))
}

pub fn admin_router(state: Arc<NodeState>, drain: DrainTrigger) -> Router {
    Router::new()
        .route("/_health", get(health))
        .with_state(state)
        .route("/_drain_now", post(drain_now).with_state(drain))
}

pub fn admin_routes(state: Arc<NodeState>, drain: DrainTrigger, qos: Arc<QosDesk>) -> Router {
    admin_router(state, drain).merge(qos_admin_router(qos))
}

pub fn ops_router(desk: Arc<MigDesk>) -> Router {
    Router::new().route("/_ops", get(ops)).with_state(desk)
}

async fn ops(State(desk): State<Arc<MigDesk>>) -> impl IntoResponse {
    Json(desk.ops())
}

pub const MIGRATE_TICK: Duration = Duration::from_millis(100);

async fn run_migrate_ticker(desk: Arc<MigDesk>, stopping: CancellationToken) {
    let mut interval = tokio::time::interval(MIGRATE_TICK);
    interval.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
    loop {
        tokio::select! {
            () = stopping.cancelled() => return,
            _ = interval.tick() => {}
        }
        for action in desk.tick() {
            let crate::migrate::handhome::HoldAction::AskStatus { move_id, to } = action;
            tracing::warn!(
                event = "voice_mig_handoff_held",
                move_id = &*move_id,
                to = &*to,
                "a hand home heard no demote within 2 seconds and keeps its queue"
            );
        }
        desk.resync_lagging();
        desk.close_due().await;
    }
}

pub fn qos_admin_router(desk: Arc<QosDesk>) -> Router {
    Router::new()
        .route("/_qos", get(qos_summary))
        .route("/_qos/sessions", get(qos_sessions))
        .route("/_qos/freeze", post(qos_freeze))
        .route("/_qos/unfreeze", post(qos_unfreeze))
        .with_state(desk)
}

async fn qos_summary(State(desk): State<Arc<QosDesk>>) -> impl IntoResponse {
    Json(desk.summary())
}

async fn qos_sessions(State(desk): State<Arc<QosDesk>>, uri: Uri) -> axum::response::Response {
    let mut body = SessionsBody::default();
    for (key, value) in url::form_urlencoded::parse(uri.query().unwrap_or_default().as_bytes()) {
        match key.as_ref() {
            "room" => body.room = Some(value.into_owned()),
            "user_id" => body.user_id = Some(value.into_owned()),
            "include_dm" => body.include_dm = value == "true",
            "cursor" => body.cursor = Some(value.into_owned()),
            "limit" => match value.parse() {
                Ok(limit) => body.limit = Some(limit),
                Err(_) => return StatusCode::BAD_REQUEST.into_response(),
            },
            _ => return StatusCode::BAD_REQUEST.into_response(),
        }
    }
    match desk.sessions(body).await {
        Ok(page) => Json(page).into_response(),
        Err(QosFailure::BadRequest) => StatusCode::BAD_REQUEST.into_response(),
        Err(QosFailure::Unavailable) => StatusCode::SERVICE_UNAVAILABLE.into_response(),
    }
}

async fn qos_freeze(State(desk): State<Arc<QosDesk>>) -> impl IntoResponse {
    let changed = desk.freeze();
    Json(serde_json::json!({"frozen_by": "local", "changed": changed}))
}

async fn qos_unfreeze(State(desk): State<Arc<QosDesk>>) -> impl IntoResponse {
    let changed = desk.unfreeze();
    Json(serde_json::json!({
        "frozen_by": desk.qos().frozen_by().map(|frozen| frozen.label()),
        "changed": changed,
    }))
}

const LIVENESS_PATH: &str = "/_live";

async fn live() -> impl IntoResponse {
    (StatusCode::OK, "OK")
}

async fn root(State(state): State<Arc<NodeState>>) -> impl IntoResponse {
    if state.is_ready() {
        (StatusCode::OK, "OK")
    } else {
        (StatusCode::SERVICE_UNAVAILABLE, "UNAVAILABLE")
    }
}

async fn health(State(state): State<Arc<NodeState>>) -> impl IntoResponse {
    let health = state.health();
    let status = if health.ready && !health.draining {
        StatusCode::OK
    } else {
        StatusCode::SERVICE_UNAVAILABLE
    };
    (status, Json(health))
}

async fn drain_now(State(drain): State<DrainTrigger>) -> StatusCode {
    tracing::info!(event = "voice_drain_now", "immediate drain requested");
    drain.evacuate();
    StatusCode::ACCEPTED
}

fn sfu_config(config: &Config, egress: Arc<EgressBudget>, qos: Arc<SfuQos>) -> SfuConfig {
    let quic_tls_authentication = match &config.tls {
        TlsMode::CertificateHash => QuicTlsServerAuthentication::CertificateHash {
            host: config.quic_public_host.clone(),
        },
        TlsMode::WebPki {
            cert_file,
            key_file,
        } => QuicTlsServerAuthentication::WebPki {
            server_name: config.quic_public_host.clone(),
            certificate_file: cert_file.clone(),
            private_key_file: key_file.clone(),
        },
    };
    SfuConfig {
        quic_bind_ip: config.quic_bind.ip(),
        quic_bind_port: config.quic_bind.port(),
        quic_public_port: config.quic_public_port,
        quic_tls_authentication,
        voice_caps: voice_caps(config),
        egress,
        qos,
        qlog: WorkerQlogConfig {
            path: config.qlog_dir.as_ref().map(|dir| dir.join(QLOG_FILE_NAME)),
            max_bytes: QUIC_QLOG_BYTES_HARD_MAX,
        },
        shards: u16::try_from(config.budget.shards).expect("the node budget keeps shards in u16"),
        keyframe_buffer_bytes: usize::try_from(config.keyframe_buffer_bytes)
            .expect("KEYFRAME_BUFFER_BYTES fits in usize"),
        resources: SfuResourcePolicy::from_budget(&config.budget),
    }
}

fn voice_caps(config: &Config) -> VoiceCaps {
    let ingress = &config.ingress;
    let ceilings = &config.video_ceilings;
    VoiceCaps {
        ingress: IngressCaps {
            audio_bytes_per_sec: ingress.audio_bytes_per_second,
            audio_packets_per_sec: ingress.audio_packets_per_second,
            camera_bytes_per_sec: ingress.camera_bytes_per_second,
            camera_packets_per_sec: ingress.camera_packets_per_second,
            screen_video_bytes_per_sec: ingress.screen_video_bytes_per_second,
            screen_video_packets_per_sec: ingress.screen_video_packets_per_second,
            total_bytes_per_sec: ingress.total_bytes_per_second,
            total_packets_per_sec: ingress.total_packets_per_second,
            camera_bytes_per_sec_max: config.qos.camera_ingress_bytes_per_second_max,
        },
        video_bitrate_ceiling_bps: ceilings.channel_bitrate_bps,
        video_encode_ceiling: VideoEncodeCeiling {
            camera: VideoSourceCeiling {
                bitrate_bps: ceilings.camera.bitrate_bps,
                framerate: ceilings.camera.framerate,
            },
            screen: VideoSourceCeiling {
                bitrate_bps: ceilings.screen.bitrate_bps,
                framerate: ceilings.screen.framerate,
            },
        },
        audio_forward_max: Some(config.room_audio_forward_max),
    }
}

pub fn voice_context(
    config: &Config,
    node: Arc<NodeState>,
    rooms: Arc<dyn RoomDirectory>,
    control: Arc<ControlTables>,
    metrics: Arc<SignallingMetrics>,
    early_media: Arc<EarlyMediaDesk>,
) -> VoiceContext {
    VoiceContext {
        credentials: NodeCredentials::from_config(config),
        admission: Admission::new(
            UpgradeBuckets::new(
                UPGRADE_RATE_PER_SECOND,
                UPGRADE_BURST,
                config.budget.upgrade_buckets,
            ),
            config.budget.pending_sockets,
            config.budget.sessions,
            node.clone(),
        ),
        resolver: ClientIpResolver::new(config.client_ip_source, &config.trusted_proxies),
        node,
        rooms,
        identities: Arc::default(),
        control,
        owners: Default::default(),
        media: NodeMedia {
            hostname: config.quic_public_host.clone(),
            quic_port: config.quic_public_port,
            ceilings: config.video_ceilings,
        },
        pre_identify_timeout: config.pre_identify_timeout,
        clock: unix_now,
        metrics,
        early_media: Some(early_media),
        qos: Arc::new(NodeQos::from_config(config)),
        direct: Arc::new(config.direct.clone()),
    }
}

fn early_media_advert(config: &Config, sfu: Arc<Sfu>) -> crate::control::http::EarlyMediaAdvert {
    let transport = EarlyMediaTransport {
        hostname: config.quic_public_host.clone(),
        quic_port: config.quic_public_port,
    };
    Arc::new(move || {
        crate::channel::attach::ready_tls(sfu.quic_tls_authentication())
            .map(|tls| transport.descriptor(crate::signalling::ready::tls_authentication(&tls)))
    })
}

fn link_pins_advert(sfu: Arc<Sfu>) -> crate::control::http::LinkPinsAdvert {
    Arc::new(move || sfu.link_certificate_hashes())
}

pub(crate) struct MigrateServing {
    pub link_supervisor: tokio::task::JoinHandle<()>,
    pub ticker: tokio::task::JoinHandle<()>,
}

pub(crate) fn serve_migrate(
    desk: &Arc<MigDesk>,
    plane: Arc<LinkPlane>,
    established: tokio::sync::mpsc::Receiver<LinkConnection>,
    stopping: &CancellationToken,
) -> MigrateServing {
    let link_supervisor = tokio::spawn(plane.clone().run(established, stopping.clone()));
    desk.attach_plane(plane);
    let ticker = tokio::spawn(run_migrate_ticker(desk.clone(), stopping.clone()));
    desk.serve_moves();
    MigrateServing {
        link_supervisor,
        ticker,
    }
}

pub async fn serve(
    config: &Config,
    state: Arc<NodeState>,
    trigger: DrainTrigger,
) -> anyhow::Result<()> {
    let public = TcpListener::bind(config.http_bind)
        .await
        .with_context(|| format!("bind HTTP_BIND {}", config.http_bind))?;
    let admin = TcpListener::bind(config.admin_bind)
        .await
        .with_context(|| format!("bind ADMIN_BIND {}", config.admin_bind))?;
    tokio::spawn(crate::probe::media_host::warn_if_proxied(
        config.quic_public_host.clone(),
        config.quic_public_port,
        crate::probe::media_host::public_bind(config.quic_bind.ip())
            .into_iter()
            .collect(),
    ));
    serve_on(config, state, trigger, public, admin).await
}

pub async fn serve_on(
    config: &Config,
    state: Arc<NodeState>,
    trigger: DrainTrigger,
    public: TcpListener,
    admin: TcpListener,
) -> anyhow::Result<()> {
    let resolver = ClientIpResolver::new(config.client_ip_source, &config.trusted_proxies);
    let public = VoiceListener::new(public, resolver, config.budget.proxy_handshakes)
        .with_context(|| format!("listen on HTTP_BIND {}", config.http_bind))?;
    let node_api = HttpNodeApi::from_config(config)?;
    let outbox = Outbox::from_config(config, state.boot_id())?;
    let stopping = CancellationToken::new();
    let node_qos = NodeQos::from_config(config);
    let egress = Arc::new(EgressBudget::with_qos(
        config.egress_budget_bps(),
        Arc::clone(node_qos.contention()),
    ));
    let sfu_qos = Arc::new(SfuQos::new(node_qos.metrics().sfu.clone()));
    let started = match Sfu::start(
        sfu_config(config, egress.clone(), sfu_qos.clone()),
        stopping.clone(),
    )
    .await
    {
        Ok(started) => started,
        Err(error) => {
            outbox.close(FLUSH_TIMEOUT).await;
            return Err(error)
                .with_context(|| format!("start the voice sfu on QUIC_BIND {}", config.quic_bind));
        }
    };
    tracing::info!(
        http_bind = %config.http_bind,
        admin_bind = %config.admin_bind,
        quic_bind = %config.quic_bind,
        boot_id = state.boot_id(),
        "fluxer-voice listening"
    );
    let sfu = Arc::new(started.sfu);
    state.watch_certificate(sfu.tls_readiness());
    let tables = Arc::<ControlTables>::default();
    let early_media = Arc::new(EarlyMediaDesk::new(
        NodeCredentials::from_config(config),
        tables.clone(),
        unix_now,
        Arc::default(),
        EarlyMediaLimits::from_budget(&config.budget),
    ));
    sfu.attach_early_media(early_media.clone());
    let signalling_metrics = Arc::new(SignallingMetrics::default());
    let dave_metrics = Arc::new(DaveTotals::default());
    let router_metrics = Arc::new(RouterMetrics::default());
    let ingress = Arc::new(IngressBudget::with_qos(
        config.ingress_bps_max,
        Arc::clone(node_qos.contention()),
    ));
    let qos = Arc::new(node_qos.with_actuator(Arc::new(SfuQosActuator::spawn(
        sfu_qos,
        sfu.clone(),
        stopping.clone(),
    ))));
    let direct = Arc::new(config.direct.clone());
    let registry = Registry::new(
        state.clone(),
        RoomDeps {
            media: sfu.clone(),
            limits: RoomLimits::from_config(config),
            events: outbox.sender(),
            generations: Arc::default(),
            control: tables.clone(),
            metrics: signalling_metrics.clone(),
            dave_metrics: dave_metrics.clone(),
            ingress: ingress.clone(),
            qos: qos.clone(),
            direct: direct.clone(),
        },
        config.budget.rooms,
    );
    let capacity = Arc::new(NodeCapacity::new(config.budget, config.egress_budget_bps()));
    tracing::info!(
        event = "voice_node_budget",
        memory_bytes = config.budget.host.memory_bytes,
        cores = config.budget.host.cores,
        sessions_envelope = config.budget.sessions,
        rooms_envelope = config.budget.rooms,
        shards = config.budget.shards,
        sessions_budget = capacity.sessions_budget(),
        "fluxer-voice node budget"
    );
    let node_budget = tokio::spawn(run_node_budget(
        capacity.clone(),
        Arc::new(HostedLoad {
            node: state.clone(),
            registry: registry.clone(),
        }),
        egress.clone(),
        stopping.clone(),
    ));
    let budget_meter = tokio::spawn(run_budget_meter(
        sfu.clone(),
        ingress.clone(),
        egress.clone(),
        stopping.clone(),
    ));
    let router = tokio::spawn(
        SfuRouter::new(registry.clone(), router_metrics.clone()).run(
            started.lifecycle_events,
            started.advisory_events,
            stopping.clone(),
        ),
    );
    let control = Arc::new(
        ControlApi::from_config(
            config,
            registry.clone(),
            tables.clone(),
            state.clone(),
            egress.clone(),
            capacity.clone(),
        )
        .with_early_media(early_media_advert(config, sfu.clone()))
        .with_link_pins(link_pins_advert(sfu.clone()))
        .with_qos(qos.clone())
        .with_direct(direct.clone())
        .with_evacuate(trigger.clone()),
    );
    let migrate = control.migrate_desk();
    outbox.attach_gate(migrate.clone());
    let spans: Weak<dyn SpanYields> = Arc::downgrade(&migrate) as _;
    control.stage().bind_spans(spans);
    let link_identity = LinkIdentity {
        node: Arc::from(config.server_id.as_str()),
        boot_id: state.boot_id().to_owned(),
        dave_versions: vec![VOICE_DAVE_PROTOCOL_VERSION],
        proto: fluxer_voice_protocol::link::LinkProto::CURRENT,
    };
    let (stage_links, stage_established) = LinkDesk::new(link_identity.clone());
    sfu.attach_stage_link_desk(stage_links.clone());
    control.stage().serve(
        sfu.endpoint(),
        stage_links,
        stage_established,
        sfu.channel_graphs(),
    );
    let stage_control = control.clone();
    let (link_desk, established) = LinkDesk::new(link_identity);
    sfu.attach_link_desk(link_desk.clone());
    let link_plane = LinkPlane::new(link_desk, sfu.endpoint(), stopping.clone());
    let migrate_serving = serve_migrate(&migrate, link_plane, established, &stopping);
    let drain = Drain::new(
        state.clone(),
        registry.clone(),
        node_api,
        config.drain_timeout,
        trigger.clone(),
    )
    .with_migrate(migrate.clone());
    let mut voice = voice_context(
        config,
        state.clone(),
        registry.clone(),
        tables,
        signalling_metrics.clone(),
        early_media.clone(),
    );
    voice.qos = qos.clone();
    voice.direct = direct.clone();
    let voice = Arc::new(voice);
    let metrics = Arc::new(MetricsEndpoint::new(
        config.metrics_token.as_bytes(),
        MetricsSources {
            signalling: signalling_metrics,
            dave: dave_metrics,
            router: router_metrics,
            control: control.metrics(),
            events: outbox.metrics(),
            admission: voice.admission.clone(),
            rooms: registry.clone(),
            media: Some(sfu.clone() as Arc<dyn crate::channel::room::MediaPlane>),
            tls: Some(sfu.tls_readiness()),
            ingress,
            egress,
            early_media: early_media.metrics(),
            qos: qos.metrics(),
            migrate: Some(migrate.clone()),
            capacity,
            node: state.clone(),
        },
    ));
    state.set_ready(true);
    let qos_desk = control.qos_desk();
    let public_shutdown = stopping.clone();
    let public = axum::serve(
        public,
        public_router(state.clone(), control, voice, metrics)
            .into_make_service_with_connect_info::<PeerAddr>(),
    )
    .with_graceful_shutdown(async move { public_shutdown.cancelled().await });
    let admin_shutdown = stopping.clone();
    let admin = axum::serve(
        admin,
        admin_routes(state.clone(), trigger, qos_desk).merge(ops_router(migrate.clone())),
    )
    .with_graceful_shutdown(async move { admin_shutdown.cancelled().await });
    let listening = async { tokio::try_join!(public, admin).map(|_| ()) };
    tokio::pin!(listening);
    let result = tokio::select! {
        result = &mut listening => result,
        end = drain.run() => {
            tracing::info!(event = "voice_drain_finished", end = ?end, "fluxer-voice drained");
            stopping.cancel();
            listening.await
        }
    };
    state.set_ready(false);
    stopping.cancel();
    stage_control.stage().stop();
    let _ = migrate_serving.ticker.await;
    let _ = migrate_serving.link_supervisor.await;
    let routed = router.await;
    let metered = budget_meter.await;
    let budgeted = node_budget.await;
    let stopped = sfu.stopped().await;
    if !rooms_retired(&registry, EVACUATION_TIMEOUT).await {
        tracing::warn!(
            event = "voice_rooms_left_at_shutdown",
            rooms = registry.len(),
            "rooms still running when the event outbox closed"
        );
    }
    outbox.close(FLUSH_TIMEOUT).await;
    result.context("HTTP listener failed")?;
    routed.context("voice sfu event router failed")?;
    metered.context("voice budget meter failed")?;
    budgeted.context("voice node budget failed")?;
    stopped.context("voice sfu failed")?;
    Ok(())
}

struct HostedLoad {
    node: Arc<NodeState>,
    registry: Arc<Registry>,
}

impl LoadSource for HostedLoad {
    fn sessions(&self) -> usize {
        self.node.sessions()
    }

    fn rooms(&self) -> usize {
        self.registry.len()
    }
}

pub async fn rooms_retired(registry: &Registry, within: Duration) -> bool {
    let retired = async {
        while !registry.is_empty() {
            tokio::time::sleep(ROOMS_RETIRED_POLL).await;
        }
    };
    tokio::time::timeout(within, retired).await.is_ok()
}
