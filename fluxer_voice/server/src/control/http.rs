// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use axum::Json;
use axum::Router;
use axum::body::Bytes;
use axum::extract::{Path, State};
use axum::http::{HeaderMap, StatusCode, Uri, header};
use axum::response::{IntoResponse, Response};
use axum::routing::post;
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::json;
use tokio::time::Instant;

use crate::auth::{AuthError, ControlRequest, NodeCredentials, ReplayCache, unix_now, unix_now_ms};
use crate::budget::NodeCapacity;
use crate::channel::api::{REMOVE_MOVED_CAPABILITY, RemovalCause, RoomId};
use crate::channel::permissions::GrantUpdate;
use crate::config::Config;
use crate::control::events::Participant;
use crate::control::migrate::MigDesk;
use crate::control::pending::{ControlTables, ControlVersions, Override};
use crate::control::qos::{ApplyBody, QosDesk, QosFailure, QosPing};
use crate::control::stage::StageControl;
use crate::control::view::{
    ControlRooms, ControlView, RoomListing, Updated, parse_identity, valid_room,
};
use crate::drain::DrainTrigger;
use crate::http::NodeState;
use crate::metrics::{Exposition, Histogram, add, slot};
use crate::qos::{NodeQos, QOS_CAPABILITY};
use crate::sfu::egress_budget::EgressBudget;
use crate::signalling::session::canonical_snowflake;
use fluxer_voice_protocol::direct::{VOICE_DIRECT_CONSENT_SEQ_MAX, VOICE_DIRECT_RING_HOLD_MS_MAX};
use fluxer_voice_protocol::link::stage::AudienceCount;
use fluxer_voice_protocol::migrate::control::{
    MigAbort, MigBody, MigDemote, MigEvents, MigHandoff, MigInventory, MigLease, MigLink,
    MigParticipants, MigPing, MigPrepare, MigPromote, MigRefusal, MigStandby, MigStatus, MigUnlink,
    MigrateMode, mig_decode, mig_encode,
};
use fluxer_voice_protocol::stage::{StageAttach, StageDetach, StageRole, StageStatusQuery};

pub const CONTROL_PATH: &str = "/_fluxer/v1/{method}";
pub const REFUSAL_LOG_INTERVAL_SECS: u64 = 60;
pub const ROOMS_UNLISTED_HEADER: &str = "fluxer-voice-rooms-unlisted";
pub const CONTROL_REQUESTS_TOTAL: &str = "fluxer_voice_control_requests_total";
pub const CONTROL_LATENCY_SECONDS: &str = "fluxer_voice_control_latency_seconds";

const METHODS: [&str; 35] = [
    "update_participant",
    "remove_participant",
    "get_participant",
    "list_participants",
    "list_rooms",
    "ping",
    "qos_apply",
    "qos_set_room",
    "qos_set_node",
    "qos_sessions",
    "qos_digests",
    "qos_summary",
    "qos_events",
    "qos_action",
    "mig_node_state",
    "mig_inventory",
    "mig_prepare",
    "mig_link",
    "mig_handoff",
    "mig_demote",
    "mig_promote",
    "mig_participants",
    "mig_abort",
    "mig_unlink",
    "mig_lease",
    "mig_status",
    "mig_events",
    "mig_evacuate",
    "stage_attach",
    "stage_detach",
    "stage_status",
    "direct_set_node",
    "direct_consent_set",
    "direct_ring_set",
    "unknown",
];
const OUTCOMES: [&str; 6] = [
    "ok",
    "unauthorized",
    "bad_request",
    "not_found",
    "conflict",
    "unavailable",
];

#[derive(Debug)]
pub struct ControlMetrics {
    requests: [[AtomicU64; OUTCOMES.len()]; METHODS.len()],
    latency: Histogram,
}

impl Default for ControlMetrics {
    fn default() -> Self {
        Self {
            requests: std::array::from_fn(|_| Default::default()),
            latency: Histogram::seconds(),
        }
    }
}

impl ControlMetrics {
    fn record(&self, method: &str, status: StatusCode, elapsed: Duration) {
        let method = METHODS
            .iter()
            .position(|known| *known == method)
            .unwrap_or(METHODS.len() - 1);
        let outcome = match status {
            StatusCode::UNAUTHORIZED => "unauthorized",
            StatusCode::BAD_REQUEST => "bad_request",
            StatusCode::NOT_FOUND => "not_found",
            StatusCode::CONFLICT => "conflict",
            StatusCode::SERVICE_UNAVAILABLE => "unavailable",
            _ => "ok",
        };
        add(&self.requests[method][slot(&OUTCOMES, outcome)]);
        self.latency.observe(elapsed.as_secs_f64());
    }

    pub fn requests(&self, method: &'static str, outcome: &'static str) -> u64 {
        self.requests[slot(&METHODS, method)][slot(&OUTCOMES, outcome)].load(Ordering::Relaxed)
    }

    pub fn render(&self, out: &mut Exposition) {
        out.labelled(
            CONTROL_REQUESTS_TOTAL,
            "counter",
            METHODS.iter().flat_map(|method| {
                OUTCOMES.iter().map(move |outcome| {
                    (
                        vec![("method", *method), ("outcome", *outcome)],
                        self.requests(method, outcome),
                    )
                })
            }),
        );
        out.histogram(CONTROL_LATENCY_SECONDS, &self.latency);
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct Ping {
    pub server_id: String,
    pub media_origin: String,
    pub version: String,
    pub room_connections_hard_max: u32,
}

#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct PingReply {
    #[serde(flatten)]
    pub identity: Ping,
    pub egress_bps: u64,
    pub egress_budget_bps: u64,
    pub sessions: u64,
    pub sessions_max: u64,
    pub sessions_budget: u64,
    pub sessions_headroom: u64,
    pub rooms_budget: u64,
    pub rooms_headroom: u64,
    pub egress_headroom_bps: u64,
    pub dave_members_ceiling: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub pending_sockets_headroom: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub media_transport: Option<serde_json::Value>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub link_certificate_sha256s: Vec<String>,
    pub capabilities: Vec<String>,
    pub qos: QosPing,
    #[serde(flatten)]
    pub migrate: MigPing,
}

pub type EarlyMediaAdvert = Arc<dyn Fn() -> Option<serde_json::Value> + Send + Sync>;

pub type LinkPinsAdvert = Arc<dyn Fn() -> Vec<[u8; 32]> + Send + Sync>;

#[derive(Clone, Debug)]
pub struct NodeLoad {
    pub node: Arc<NodeState>,
    pub egress: Arc<EgressBudget>,
    pub capacity: Arc<NodeCapacity>,
}

impl NodeLoad {
    pub fn sessions_max(&self) -> usize {
        self.capacity.envelope().sessions
    }

    fn ping(&self, identity: &Ping, qos: QosPing, migrate: &MigDesk, rooms: usize) -> PingReply {
        let mut capabilities = vec![
            QOS_CAPABILITY.to_owned(),
            REMOVE_MOVED_CAPABILITY.to_owned(),
        ];
        capabilities.extend(migrate.capabilities());
        let sessions = self.node.sessions();
        let sessions_budget = self.capacity.sessions_budget();
        let rooms_budget = self.capacity.rooms_budget();
        let egress_bps = self.egress.estimate_bps();
        let egress_budget_bps = self.egress.budget_bps();
        PingReply {
            identity: identity.clone(),
            egress_bps,
            egress_budget_bps,
            sessions: sessions as u64,
            sessions_max: self.sessions_max() as u64,
            sessions_budget: sessions_budget as u64,
            sessions_headroom: sessions_budget.saturating_sub(sessions) as u64,
            rooms_budget: rooms_budget as u64,
            rooms_headroom: rooms_budget.saturating_sub(rooms) as u64,
            egress_headroom_bps: egress_budget_bps.saturating_sub(egress_bps),
            dave_members_ceiling: self.capacity.dave_members_ceiling() as u64,
            pending_sockets_headroom: self
                .node
                .pending_sockets_headroom()
                .map(|headroom| headroom as u64),
            media_transport: None,
            link_certificate_sha256s: Vec::new(),
            capabilities,
            qos,
            migrate: migrate.ping(u32::try_from(rooms).unwrap_or(u32::MAX)),
        }
    }
}

#[derive(Debug, Default)]
struct Refusals {
    since_log: u64,
    logged_at: Option<u64>,
}

impl Refusals {
    fn note(&mut self, now: u64) -> Option<u64> {
        self.since_log += 1;
        if self
            .logged_at
            .is_some_and(|at| now < at.saturating_add(REFUSAL_LOG_INTERVAL_SECS))
        {
            return None;
        }
        self.logged_at = Some(now);
        Some(std::mem::take(&mut self.since_log))
    }
}

pub struct ControlApi {
    credentials: NodeCredentials,
    replay: Mutex<ReplayCache>,
    refusals: Mutex<Refusals>,
    view: ControlView,
    ping: Ping,
    load: NodeLoad,
    clock: fn() -> u64,
    metrics: Arc<ControlMetrics>,
    early_media: Option<EarlyMediaAdvert>,
    link_pins: Option<LinkPinsAdvert>,
    qos: Arc<QosDesk>,
    migrate: Arc<MigDesk>,
    stage: StageControl,
    evacuate: Option<DrainTrigger>,
    direct: Arc<crate::config::DirectConfig>,
}

impl ControlApi {
    pub fn new(
        credentials: NodeCredentials,
        view: ControlView,
        ping: Ping,
        load: NodeLoad,
        clock: fn() -> u64,
    ) -> Self {
        let qos = Arc::new(QosDesk::new(Arc::default(), view.directory(), clock));
        let migrate = Arc::new(MigDesk::new(
            &ping.server_id,
            load.node.boot_id(),
            view.directory(),
            MigrateMode::Manual,
            unix_now_ms,
        ));
        let stage = StageControl::new(&ping.server_id, view.directory());
        Self {
            credentials,
            replay: Mutex::default(),
            refusals: Mutex::default(),
            view,
            ping,
            load,
            clock,
            metrics: Arc::default(),
            early_media: None,
            link_pins: None,
            qos,
            migrate,
            stage,
            evacuate: None,
            direct: Arc::default(),
        }
    }

    #[must_use]
    pub fn with_direct(mut self, direct: Arc<crate::config::DirectConfig>) -> Self {
        self.direct = direct;
        self
    }

    #[must_use]
    pub fn with_evacuate(mut self, trigger: DrainTrigger) -> Self {
        self.evacuate = Some(trigger);
        self
    }

    #[must_use]
    pub fn with_migrate_mode(mut self, mode: MigrateMode) -> Self {
        self.migrate = Arc::new(MigDesk::new(
            &self.ping.server_id,
            self.load.node.boot_id(),
            self.view.directory(),
            mode,
            unix_now_ms,
        ));
        self
    }

    pub fn migrate_desk(&self) -> Arc<MigDesk> {
        self.migrate.clone()
    }

    pub fn stage(&self) -> &StageControl {
        &self.stage
    }

    #[must_use]
    pub fn with_qos(mut self, qos: Arc<NodeQos>) -> Self {
        self.qos = Arc::new(QosDesk::new(qos, self.view.directory(), self.clock));
        self
    }

    pub fn qos_desk(&self) -> Arc<QosDesk> {
        self.qos.clone()
    }

    #[must_use]
    pub fn with_early_media(mut self, advert: EarlyMediaAdvert) -> Self {
        self.early_media = Some(advert);
        self
    }

    #[must_use]
    pub fn with_link_pins(mut self, advert: LinkPinsAdvert) -> Self {
        self.link_pins = Some(advert);
        self
    }

    fn ping_reply(&self) -> PingReply {
        let rooms = self.view.directory().hosted().len();
        let mut reply = self
            .load
            .ping(&self.ping, self.qos.ping(), &self.migrate, rooms);
        reply.media_transport = self.early_media.as_ref().and_then(|advert| advert());
        reply.link_certificate_sha256s = self
            .link_pins
            .as_ref()
            .map(|advert| advert().iter().map(hex::encode).collect())
            .unwrap_or_default();
        reply.capabilities.extend(self.stage.capabilities());
        reply
    }

    pub fn metrics(&self) -> Arc<ControlMetrics> {
        self.metrics.clone()
    }

    pub fn from_config(
        config: &Config,
        rooms: Arc<dyn ControlRooms>,
        tables: Arc<ControlTables>,
        node: Arc<NodeState>,
        egress: Arc<EgressBudget>,
        capacity: Arc<NodeCapacity>,
    ) -> Self {
        let credentials = NodeCredentials::from_config(config);
        let ping = Ping {
            server_id: config.server_id.clone(),
            media_origin: media_origin(&config.quic_public_host, config.quic_public_port),
            version: crate::VERSION.to_owned(),
            room_connections_hard_max: config.budget.room_connections_hard_max,
        };
        let load = NodeLoad {
            node,
            egress,
            capacity,
        };
        Self::new(
            credentials,
            ControlView::new(rooms, tables, unix_now),
            ping,
            load,
            unix_now,
        )
        .with_migrate_mode(config.migrate_mode)
    }
}

pub fn media_origin(host: &str, port: u16) -> String {
    let host = if host.contains(':') {
        format!("[{host}]")
    } else {
        host.to_owned()
    };
    if port == 443 {
        format!("https://{host}")
    } else {
        format!("https://{host}:{port}")
    }
}

pub fn router(api: Arc<ControlApi>) -> Router {
    Router::new()
        .route(CONTROL_PATH, post(control))
        .with_state(api)
}

#[derive(Deserialize)]
struct UpdateBody {
    room: String,
    user_id: String,
    identity: Option<String>,
    mute: Option<bool>,
    deaf: Option<bool>,
    can_speak: Option<bool>,
    can_stream: Option<bool>,
    can_video: Option<bool>,
    subscribe: Option<bool>,
    priority_speaker: Option<bool>,
    stage_role: Option<StageRole>,
    version: Option<u64>,
    subscribe_version: Option<u64>,
}

#[derive(Deserialize)]
struct RemoveBody {
    room: String,
    identity: String,
    reason: String,
    jti: Option<String>,
    decided_us: Option<u64>,
}

#[derive(Deserialize)]
struct ParticipantBody {
    room: String,
    identity: String,
}

#[derive(Deserialize)]
struct RoomBody {
    room: String,
}

enum Failure {
    BadRequest,
    NotFound,
    Unavailable,
}

impl IntoResponse for Failure {
    fn into_response(self) -> Response {
        let (status, error) = match self {
            Self::BadRequest => (StatusCode::BAD_REQUEST, "bad_request"),
            Self::NotFound => (StatusCode::NOT_FOUND, "not_found"),
            Self::Unavailable => (StatusCode::SERVICE_UNAVAILABLE, "unavailable"),
        };
        (status, Json(json!({"error": error}))).into_response()
    }
}

async fn control(
    State(api): State<Arc<ControlApi>>,
    Path(method): Path<String>,
    uri: Uri,
    headers: HeaderMap,
    body: Bytes,
) -> Response {
    let started = Instant::now();
    let response = verified_control(&api, &method, uri, headers, body).await;
    api.metrics
        .record(&method, response.status(), started.elapsed());
    response
}

async fn verified_control(
    api: &ControlApi,
    method: &str,
    uri: Uri,
    headers: HeaderMap,
    body: Bytes,
) -> Response {
    let token = headers
        .get(header::AUTHORIZATION)
        .and_then(|value| value.to_str().ok())
        .and_then(|value| value.strip_prefix("Bearer "))
        .unwrap_or_default();
    let request = ControlRequest {
        method: "POST",
        path: uri.path(),
        body: &body,
    };
    let verified = {
        let mut replay = api
            .replay
            .lock()
            .unwrap_or_else(|poison| poison.into_inner());
        api.credentials
            .verify_control(token, &request, (api.clock)(), &mut replay)
    };
    if let Err(error) = verified {
        let logged = api
            .refusals
            .lock()
            .unwrap_or_else(|poison| poison.into_inner())
            .note((api.clock)());
        if let Some(refused) = logged {
            tracing::info!(
                event = "voice_control_refused",
                reason = error.code(),
                refused,
                "voice control calls refused"
            );
        }
        if error == AuthError::ReplayCacheFull {
            return (
                StatusCode::SERVICE_UNAVAILABLE,
                [(header::RETRY_AFTER, "1")],
                Json(json!({"error": error.code()})),
            )
                .into_response();
        }
        return (
            StatusCode::UNAUTHORIZED,
            Json(json!({"error": error.code()})),
        )
            .into_response();
    }
    dispatch(api, method, &body)
        .await
        .unwrap_or_else(IntoResponse::into_response)
}

async fn dispatch(api: &ControlApi, method: &str, body: &[u8]) -> Result<Response, Failure> {
    match method {
        "update_participant" => update_participant(api, parse(body)?).await,
        "remove_participant" => remove_participant(api, parse(body)?).await,
        "get_participant" => get_participant(api, parse(body)?).await,
        "list_participants" => list_participants(api, parse(body)?).await,
        "list_rooms" => list_rooms(api).await,
        "ping" => Ok(Json(api.ping_reply()).into_response()),
        "qos_apply" => {
            let body: ApplyBody = parse(body)?;
            if let Some(refusal) = body
                .items
                .iter()
                .find_map(|item| api.migrate.not_home(&item.room))
            {
                return Ok(refused(&refusal));
            }
            let results = api.qos.apply(body).await.map_err(qos_failure)?;
            Ok(Json(json!({"results": results})).into_response())
        }
        "qos_set_room" => {
            Ok(Json(api.qos.set_room(parse(body)?).await.map_err(qos_failure)?).into_response())
        }
        "qos_set_node" => {
            Ok(Json(api.qos.set_node(parse(body)?).await.map_err(qos_failure)?).into_response())
        }
        "qos_sessions" => {
            Ok(Json(api.qos.sessions(parse(body)?).await.map_err(qos_failure)?).into_response())
        }
        "qos_digests" => {
            Ok(Json(api.qos.digests(parse(body)?).await.map_err(qos_failure)?).into_response())
        }
        "qos_summary" => {
            parse::<EmptyBody>(body)?;
            let mut summary = api.qos.summary();
            summary["reservations"] = reservations_json(&api.migrate);
            Ok(Json(summary).into_response())
        }
        "qos_events" => Ok(Json(api.qos.events(parse(body)?)).into_response()),
        "qos_action" => {
            Ok(Json(api.qos.action(parse(body)?).await.map_err(qos_failure)?).into_response())
        }
        "direct_set_node" => {
            let body: DirectSetNodeBody = parse(body)?;
            let changed = api.direct.set_live(body.enabled);
            tracing::info!(
                event = "voice_direct_set_node",
                enabled = body.enabled,
                changed,
                "voice control set direct calls on this node"
            );
            let rooms = broadcast_direct(api, &crate::channel::direct::DirectControl::Enabled);
            Ok(Json(json!({"enabled": api.direct.live(), "rooms": rooms})).into_response())
        }
        "direct_consent_set" => {
            let body: DirectConsentBody = parse(body)?;
            if !valid_connection_id(&body.connection_id) {
                return Err(Failure::BadRequest);
            }
            if body
                .seq
                .is_some_and(|seq| !(1..=VOICE_DIRECT_CONSENT_SEQ_MAX).contains(&seq))
            {
                return Err(Failure::BadRequest);
            }
            let control = crate::channel::direct::DirectControl::Consent {
                connection_id: body.connection_id,
                consent: body.consent,
                seq: body.seq,
            };
            let rooms = broadcast_direct(api, &control);
            Ok(Json(json!({"rooms": rooms})).into_response())
        }
        "direct_ring_set" => {
            let body: DirectRingBody = parse(body)?;
            if !(1..=VOICE_DIRECT_RING_HOLD_MS_MAX).contains(&body.hold_ms) {
                return Err(Failure::BadRequest);
            }
            let room = room(body.room)?;
            let handle = api.view.directory().find(&room).ok_or(Failure::NotFound)?;
            let control = crate::channel::direct::DirectControl::Ring {
                hold_ms: body.hold_ms,
            };
            let reached = handle
                .try_send(crate::channel::api::ChannelCommand::DirectControl(control))
                .is_ok();
            Ok(Json(json!({"reached": reached})).into_response())
        }
        "mig_evacuate" => {
            parse::<EmptyBody>(body)?;
            let trigger = api.evacuate.as_ref().ok_or(Failure::NotFound)?;
            tracing::warn!(
                event = "voice_drain_evacuate_requested",
                sessions = api.load.node.sessions(),
                "the API asked this node to close every call and stop"
            );
            trigger.evacuate();
            Ok((StatusCode::ACCEPTED, Json(json!({"evacuating": true}))).into_response())
        }
        method if method.starts_with("mig_") => Ok(migrate_dispatch(api, method, body).await),
        method if method.starts_with("stage_") => Ok(stage_dispatch(api, method, body).await),
        _ => Err(Failure::NotFound),
    }
}

fn reservations_json(desk: &MigDesk) -> serde_json::Value {
    let held = desk.reservations();
    let sessions: u64 = held.iter().map(|(_, held)| u64::from(held.sessions)).sum();
    let ingress_bps: u64 = held.iter().map(|(_, held)| held.ingress_bps).sum();
    let egress_bps: u64 = held.iter().map(|(_, held)| held.egress_bps).sum();
    json!({
        "count": held.len(),
        "sessions": sessions,
        "ingress_bps": ingress_bps,
        "egress_bps": egress_bps,
    })
}

fn refused(refusal: &MigRefusal) -> Response {
    let status = StatusCode::from_u16(refusal.http_status()).unwrap_or(StatusCode::CONFLICT);
    (status, Json(mig_encode(refusal))).into_response()
}

fn answered<T: Serialize>(result: Result<T, MigRefusal>) -> Response {
    match result {
        Ok(value) => Json(mig_encode(&value)).into_response(),
        Err(refusal) => refused(&refusal),
    }
}

fn decoded<T: DeserializeOwned + MigBody>(body: &[u8]) -> Result<T, MigRefusal> {
    let value: serde_json::Value =
        serde_json::from_slice(body).map_err(|_| MigRefusal::BadRequest)?;
    mig_decode(&value).map_err(|_| MigRefusal::BadRequest)
}

async fn migrate_dispatch(api: &ControlApi, method: &str, body: &[u8]) -> Response {
    let desk = &api.migrate;
    match method {
        "mig_node_state" => answered(decoded(body).map(|body| desk.node_state(body))),
        "mig_inventory" => match decoded::<MigInventory>(body) {
            Ok(body) => answered(Ok(desk.inventory(&body).await)),
            Err(refusal) => refused(&refusal),
        },
        "mig_prepare" => match decoded::<MigPrepare>(body) {
            Ok(body) => answered(
                desk.prepare_linked(
                    body,
                    api.load.node.sessions() as u64,
                    api.load.sessions_max() as u64,
                )
                .await,
            ),
            Err(refusal) => refused(&refusal),
        },
        "mig_link" => match decoded::<MigLink>(body) {
            Ok(body) => answered(desk.link(&body).await),
            Err(refusal) => refused(&refusal),
        },
        "mig_handoff" => answered(decoded::<MigHandoff>(body).and_then(|body| desk.handoff(&body))),
        "mig_demote" => answered(decoded::<MigDemote>(body).and_then(|body| desk.demote(&body))),
        "mig_promote" => answered(decoded::<MigPromote>(body).and_then(|body| desk.promote(&body))),
        "mig_participants" => match decoded::<MigParticipants>(body) {
            Ok(body) => answered(desk.participants(&body).await),
            Err(refusal) => refused(&refusal),
        },
        "mig_standby" if desk.holds_standbys() => match decoded::<MigStandby>(body) {
            Ok(body) => answered(desk.standby(&body).await),
            Err(refusal) => refused(&refusal),
        },
        "mig_abort" => answered(decoded::<MigAbort>(body).and_then(|body| desk.abort(&body))),
        "mig_unlink" => answered(decoded::<MigUnlink>(body).and_then(|body| desk.unlink(&body))),
        "mig_lease" => answered(decoded::<MigLease>(body).and_then(|body| desk.lease(&body))),
        "mig_status" => answered(decoded::<MigStatus>(body).map(|body| desk.status(&body))),
        "mig_events" => answered(decoded::<MigEvents>(body).map(|body| desk.events(body))),
        _ => Failure::NotFound.into_response(),
    }
}

async fn stage_dispatch(api: &ControlApi, method: &str, body: &[u8]) -> Response {
    let stage = &api.stage;
    match method {
        "stage_attach" => match decoded::<StageAttach>(body) {
            Ok(body) => answered(stage.attach(body).await),
            Err(refusal) => refused(&refusal),
        },
        "stage_detach" => {
            answered(decoded::<StageDetach>(body).and_then(|body| stage.detach(&body)))
        }
        "stage_status" => {
            answered(decoded::<StageStatusQuery>(body).and_then(|body| stage.status(&body)))
        }
        _ => Failure::NotFound.into_response(),
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct EmptyBody {}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct DirectSetNodeBody {
    enabled: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct DirectConsentBody {
    connection_id: String,
    consent: bool,
    #[serde(default)]
    seq: Option<u64>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct DirectRingBody {
    room: String,
    hold_ms: u32,
}

fn valid_connection_id(connection_id: &str) -> bool {
    (1..=crate::signalling::session::SESSION_ID_BYTES_MAX).contains(&connection_id.len())
        && connection_id
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-' || byte == b'_')
}

fn broadcast_direct(api: &ControlApi, control: &crate::channel::direct::DirectControl) -> usize {
    let mut reached = 0;
    for handle in api.view.directory().hosted() {
        let command = crate::channel::api::ChannelCommand::DirectControl(control.clone());
        if handle.try_send(command).is_ok() {
            reached += 1;
        } else {
            tracing::warn!(
                event = "voice_direct_control_unreached",
                room = handle.room().0.as_str(),
                "a room did not take a direct control change"
            );
        }
    }
    reached
}

fn qos_failure(failure: QosFailure) -> Failure {
    match failure {
        QosFailure::BadRequest => Failure::BadRequest,
        QosFailure::Unavailable => Failure::Unavailable,
    }
}

fn parse<T: DeserializeOwned>(body: &[u8]) -> Result<T, Failure> {
    serde_json::from_slice(body).map_err(|_| Failure::BadRequest)
}

fn room(name: String) -> Result<RoomId, Failure> {
    if !valid_room(&name) {
        return Err(Failure::BadRequest);
    }
    Ok(RoomId(name))
}

async fn update_participant(api: &ControlApi, body: UpdateBody) -> Result<Response, Failure> {
    let room = room(body.room)?;
    if let Some(refusal) = api.migrate.not_home(&room.0) {
        return Ok(refused(&refusal));
    }
    if !canonical_snowflake(&body.user_id) {
        return Err(Failure::BadRequest);
    }
    let user_id: u64 = body.user_id.parse().map_err(|_| Failure::BadRequest)?;
    let connection_id = match body.identity.as_deref() {
        None => None,
        Some(identity) => {
            let key = parse_identity(identity).ok_or(Failure::BadRequest)?;
            if key.user_id != user_id {
                return Err(Failure::BadRequest);
            }
            Some(key.connection_id)
        }
    };
    let change = Override {
        update: GrantUpdate {
            speak: body.can_speak,
            video: body.can_video,
            stream: body.can_stream,
            subscribe: body.subscribe,
            mute: body.mute,
            deaf: body.deaf,
            priority_speaker: body.priority_speaker,
            stage_role: body.stage_role,
        },
        versions: ControlVersions {
            version: body.version,
            subscribe_version: body.subscribe_version,
        },
    };
    let updated = api
        .view
        .update(&room, user_id, connection_id.as_deref(), change)
        .await
        .map_err(|_| Failure::Unavailable)?;
    Ok(match updated {
        Updated::Applied => (StatusCode::OK, Json(json!({"pending": false}))).into_response(),
        Updated::Pending => (StatusCode::ACCEPTED, Json(json!({"pending": true}))).into_response(),
    })
}

async fn remove_participant(api: &ControlApi, body: RemoveBody) -> Result<Response, Failure> {
    let room = room(body.room)?;
    if let Some(refusal) = api.migrate.not_home(&room.0) {
        return Ok(refused(&refusal));
    }
    let key = parse_identity(&body.identity).ok_or(Failure::BadRequest)?;
    tracing::info!(
        event = "voice_control_remove_participant",
        room = room.0.as_str(),
        reason = body.reason.as_str(),
        "voice control removes a participant"
    );
    api.view
        .remove(
            &room,
            &key,
            body.jti.as_deref(),
            body.decided_us,
            RemovalCause::from_reason(&body.reason),
        )
        .await
        .map_err(|_| Failure::Unavailable)?;
    Ok(Json(json!({})).into_response())
}

async fn get_participant(api: &ControlApi, body: ParticipantBody) -> Result<Response, Failure> {
    let room = room(body.room)?;
    let key = parse_identity(&body.identity).ok_or(Failure::BadRequest)?;
    let participant = api
        .view
        .participant(&room, &key)
        .await
        .map_err(|_| Failure::Unavailable)?
        .ok_or(Failure::NotFound)?;
    Ok(Json(participant_json(&participant)).into_response())
}

async fn list_participants(api: &ControlApi, body: RoomBody) -> Result<Response, Failure> {
    let room = room(body.room)?;
    let participants = api
        .view
        .participants(&room)
        .await
        .map_err(|_| Failure::Unavailable)?;
    let listed: Vec<_> = participants.iter().map(participant_json).collect();
    Ok(Json(listed).into_response())
}

async fn list_rooms(api: &ControlApi) -> Result<Response, Failure> {
    let listings = api.view.rooms().await;
    let listed: Vec<_> = listings
        .rooms
        .iter()
        .map(|room| room_json(room, api.stage.total(&room.name)))
        .collect();
    Ok((
        [(ROOMS_UNLISTED_HEADER, listings.unlisted.to_string())],
        Json(listed),
    )
        .into_response())
}

fn room_json(room: &RoomListing, tree: Option<AudienceCount>) -> serde_json::Value {
    let mut listed = json!({"name": room.name, "num_participants": room.num_participants});
    if let Some(counts) = room.stage {
        let audience = tree.map_or(counts.audience as u64, |tree| tree.listeners);
        listed["stage"] = json!({"speakers": counts.speakers, "audience": audience});
    }
    listed
}

fn participant_json(participant: &Participant) -> serde_json::Value {
    json!({
        "identity": participant.identity,
        "joined_at_ms": participant.joined_at_ms,
        "metadata": participant.metadata,
    })
}
