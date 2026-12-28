// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap, VecDeque};
use std::net::IpAddr;
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use axum::extract::ws::Utf8Bytes;
use base64::Engine as _;
use base64::engine::general_purpose::STANDARD;
use bytes::Bytes;
use fluxer_voice_protocol::commit_welcome::{
    CommitWelcomeAssembly, CommitWelcomeChunk, CommitWelcomeChunkError,
};
use fluxer_voice_protocol::direct::{
    DirectCandidate, DirectConsent, DirectOffer, DirectStatus, VOICE_DIRECT_MESH_MEMBERS_MAX,
};
use fluxer_voice_protocol::link::room::ForwardedFrame;
use fluxer_voice_protocol::migrate::claim::{MigrateClaim, MoveProofSeed};
use fluxer_voice_protocol::migrate::wire::{
    IdentifyMove, IdentifyMoveKind, MoveStatus, MoveStatusState, MoveTracks,
    VOICE_MOVE_STATUS_PER_SECOND_MAX,
};
use fluxer_voice_protocol::qos::{MediaLimitsAck, MediaReceiveReport};
use fluxer_voice_protocol::quic::framing::EarlyMediaBinding;
pub use fluxer_voice_protocol::signalling::VOICE_GATEWAY_VERSION;
use fluxer_voice_protocol::signalling::{
    VOICE_DAVE_PROTOCOL_VERSION, VOICE_EARLY_MEDIA_VERSION, VOICE_IDENTIFY_EARLY_MEDIA_FIELD,
    VOICE_IDENTIFY_ENGINE_FIELD, VOICE_IDENTIFY_FEATURES_FIELD, VOICE_IDENTIFY_FEATURES_MAX,
    VOICE_IDENTIFY_MIGRATE_FIELD, VOICE_IDENTIFY_MOVE_FIELD, VOICE_IDENTIFY_QOS_LIMITS_FIELD,
    VOICE_MIGRATE_VERSION, VOICE_RESUME_SEQ_ACK_FIELD, VOICE_RTP_RID_BYTES_MAX, VoiceCloseCode,
    VoiceMediaSource, VoiceMigrateNegotiation, VoiceOpcode, VoiceOpcodeFrame, VoiceQosNegotiation,
    VoiceSessionFeatures, VoiceSessionState, VoiceTransitionDisposition,
    voice_identify_fields_valid, voice_identify_migrate_fields_valid, voice_resume_fields_valid,
    voice_select_protocol_fields_valid, voice_stream_key_channel,
};
use fluxer_voice_protocol::stage::{MediaProtection, StageFacts, StageFactsError};
use serde_json::{Map, Value, json};
use tokio::sync::{mpsc, oneshot, watch};
use tokio::time::{Instant, sleep_until};
use tokio_util::sync::CancellationToken;
use zeroize::Zeroizing;

use crate::auth::{ConnectClaims, NodeCredentials, SessionKind};
use crate::channel::api::{
    AttachArrival, AttachMedia, AttachRequest, ChannelCommand, ChannelError, ChannelEvent,
    ChannelHandle, MediaReservation, OwnerToken, RoomId, RosterKey, TokenRef,
};
use crate::channel::caps::{self, SourceCeilings};
use crate::channel::direct::DirectInbound;
use crate::channel::media::{self, MediaAssignment, MediaRefusal};
use crate::channel::permissions::{GrantUpdate, MediaGrant};
use crate::channel::qos::{AttachQos, QosCommand};
use crate::channel::room::MEDIA_MUTATION_DEADLINE;
use crate::channel::sink_wants;
use crate::control::events::LeaveReason;
use crate::control::pending::ControlTables;
use crate::dave::session::{self as dave, DaveControl};
use crate::early_media::EarlyMediaDesk;
use crate::http::NodeState;
use crate::migrate::arrival::{Arrival, ArrivalDesk, ClientRoute, pinned_ssrcs};
use crate::migrate::tombstone::LateResume;
use crate::qos::NodeQos;
use crate::sfu::qos::QosClass;
use crate::signalling::admission::{
    Admission, ClientIpResolver, PendingPermit, SessionPermit, ip_family,
};
use crate::signalling::api::{
    DELIVERY_BYTES_MAX, DELIVERY_FRAMES_MAX, SessionInbox, SessionMessage, session_mailbox,
};
use crate::signalling::client_class::ClientClass;
use crate::signalling::media_admission::{self, MediaGate};
use crate::signalling::metrics::{JoinOutcome, SignallingMetrics};
use crate::signalling::payload;
use crate::signalling::qos::{self as session_qos, SessionQos};
use crate::signalling::rate::{self, SessionRate};
use crate::signalling::ready::{
    self, NodeMedia, OFFER_BITRATE_MAX, Ready, STREAM_OFFERS_MAX, StreamOffer,
};
use crate::signalling::resume::RESUME_BUFFER_FRAMES_MAX;

pub const CLOSE_NORMAL: u16 = 1000;
pub const CLOSE_GOING_AWAY: u16 = 1001;
pub const HEARTBEAT_INTERVAL: Duration = Duration::from_millis(13_750);
pub const HEARTBEAT_SLACK: Duration = Duration::from_secs(5);
pub const IDENTIFY_TIMEOUT: Duration = Duration::from_secs(30);
pub const SELECT_PROTOCOL_TIMEOUT: Duration = Duration::from_secs(30);
pub const ATTACH_ADMISSION_TIMEOUT: Duration = Duration::from_millis(8_000);
pub const ATTACH_SETTLEMENT_TIMEOUT: Duration = Duration::from_millis(10_000);
pub const TOKEN_BYTES_MAX: usize = 4_096;
pub const SESSION_ID_BYTES_MAX: usize = 32;
const DIRECT_STATUSES_REMEMBERED: usize = fluxer_voice_protocol::direct::VOICE_DIRECT_LINKS_MAX + 1;
pub const INBOUND_FRAMES_MAX: usize = 256;
pub const INBOUND_BYTES_MAX: usize = 2 * payload::MLS_FRAME_BYTES_MAX;
pub const PRE_SESSION_INBOUND_BYTES_MAX: usize = payload::FRAME_BYTES_MAX;
pub const COMMIT_WELCOME_CHUNKS_TIMEOUT: Duration = Duration::from_secs(30);
pub const OUTBOUND_FRAMES_MAX: usize = RESUME_BUFFER_FRAMES_MAX + 4;
const SELECT_ADDRESS_BYTES_MAX: usize = 253;
const SELECT_MODE_BYTES_MAX: usize = 64;
const JS_SAFE_INTEGER_MAX: u64 = (1 << 53) - 1;

pub mod reason {
    pub const NONE: &str = "";
    pub const BAD_REQUEST: &str = "bad_request";
    pub const DECODE_ERROR: &str = "decode_error";
    pub const MALFORMED_FRAME: &str = "malformed_frame";
    pub const MALFORMED_BINARY_FRAME: &str = "malformed_binary_frame";
    pub const FRAME_TOO_LARGE: &str = "frame_too_large";
    pub const UNKNOWN_OPCODE: &str = "unknown_opcode";
    pub const IDENTIFY_TIMEOUT: &str = "identify_timeout";
    pub const FIRST_FRAME_TIMEOUT: &str = "first_frame_timeout";
    pub const COMMIT_WELCOME_TIMEOUT: &str = "dave_commit_welcome_timeout";
    pub const SELECT_PROTOCOL_TIMEOUT: &str = "select_protocol_timeout";
    pub const ATTACH_SETTLEMENT_TIMEOUT: &str = "attach_settlement_timeout";
    pub const MEDIA_ADMISSION_FAILED: &str = "media_admission_failed";
    pub const SESSION_TIMEOUT: &str = "session_timeout";
    pub const RATE_LIMITED: &str = "rate_limited";
    pub const ROOM_FULL: &str = "room_full";
    pub const DIRECT_UNAVAILABLE: &str = "direct_unavailable";
    pub const DIRECT_REQUIRED: &str = "direct_required";
    pub const NODE_FULL: &str = "node_full";
    pub const OVER_LIMIT: &str = "over_limit";
    pub const INGRESS_FULL: &str = "ingress_full";
    pub const QOS_LIMIT: &str = "qos_limit";
    pub const SESSION_EXPIRED: &str = "session_expired";
    pub const SERVER_DRAINING: &str = "voice_server_draining";
    pub const SSRC_CLASH: &str = "voice_ssrc_clash";
    pub const SERVER_UNAVAILABLE: &str = "voice_server_unavailable";
    pub const OUTPUT_OVERLOADED: &str = "output_backpressure_exhausted";
    pub const DELIVERY_OVERLOADED: &str = "delivery_backpressure_exhausted";
    pub const OUTBOUND_ENCODING_FAILED: &str = "outbound_encoding_failed";
    pub const MISSING_TOKEN: &str = "missing_token";
    pub const MISSING_SERVER_ID: &str = "missing_server_id";
    pub const INVALID_SERVER_ID: &str = "invalid_server_id";
    pub const MISSING_USER_ID: &str = "missing_user_id";
    pub const INVALID_USER_ID: &str = "invalid_user_id";
    pub const MISSING_SESSION_ID: &str = "missing_session_id";
    pub const INVALID_SESSION_ID: &str = "invalid_session_id";
    pub const INVALID_CHANNEL_ID: &str = "invalid_channel_id";
    pub const INVALID_IDENTIFY_PAYLOAD: &str = "invalid_identify_payload";
    pub const INVALID_RESUME_PAYLOAD: &str = "invalid_resume_payload";
    pub const INVALID_DAVE_VERSION: &str = "invalid_dave_version";
    pub const INVALID_SELECT_PROTOCOL_PAYLOAD: &str = "invalid_select_protocol_payload";
}

pub const SERVER_CRASHED: u16 = VoiceCloseCode::VoiceServerCrashed.value();
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Phase {
    Awaiting(VoiceSessionState),
    AwaitingMediaAdmission,
    AwaitingResume,
    AwaitingAttachAdmission,
    AwaitingAttachSettlement,
}

impl Phase {
    const ESTABLISHED: Self = Self::Awaiting(VoiceSessionState::Established);

    fn label(self) -> &'static str {
        match self {
            Self::Awaiting(state) => state.erlang_atom(),
            Self::AwaitingMediaAdmission => "awaiting_media_admission",
            Self::AwaitingResume => "awaiting_resume",
            Self::AwaitingAttachAdmission => "awaiting_attach_admission",
            Self::AwaitingAttachSettlement => "awaiting_attach_settlement",
        }
    }

    fn owns_peer(self) -> bool {
        matches!(self, Self::ESTABLISHED | Self::AwaitingResume)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Close {
    pub code: u16,
    pub reason: String,
}

impl Close {
    pub fn new(code: u16, reason: &str) -> Self {
        Self {
            code,
            reason: reason.to_owned(),
        }
    }

    fn voice(code: VoiceCloseCode, reason: &str) -> Self {
        Self::new(code.value(), reason)
    }
}

pub trait RoomDirectory: Send + Sync {
    fn hosts(&self, room: &RoomId) -> bool;
    fn find_or_start(&self, room: &RoomId) -> Result<ChannelHandle, ChannelError>;
    fn find_or_start_for(
        &self,
        room: &RoomId,
        metadata: &str,
    ) -> Result<ChannelHandle, ChannelError> {
        crate::channel::stage::find_or_start_for(self, room, metadata)
    }
    fn arrivals(&self) -> Option<Arc<dyn ArrivalDesk>> {
        None
    }
    fn retiring(&self, _room: &RoomId) -> Option<watch::Receiver<()>> {
        None
    }
}

const ROOM_RETIRE_WAIT: Duration = MEDIA_MUTATION_DEADLINE.saturating_mul(2);

async fn find_or_start_after_retire(
    rooms: &dyn RoomDirectory,
    room: &RoomId,
    metadata: &str,
) -> Result<ChannelHandle, ChannelError> {
    let found = rooms.find_or_start_for(room, metadata);
    if !matches!(found, Err(ChannelError::Closed)) {
        return found;
    }
    let Some(mut retiring) = rooms.retiring(room) else {
        return rooms.find_or_start_for(room, metadata);
    };
    if tokio::time::timeout(ROOM_RETIRE_WAIT, retiring.changed())
        .await
        .is_err()
    {
        return found;
    }
    rooms.find_or_start_for(room, metadata)
}

#[derive(Debug, Default)]
pub struct LiveIdentities {
    live: Mutex<HashMap<(String, String), Holder>>,
    holders: AtomicU64,
}

#[derive(Debug)]
struct Holder {
    id: u64,
    replaced: CancellationToken,
}

#[derive(Debug)]
pub struct IdentityGuard {
    identities: Arc<LiveIdentities>,
    key: (String, String),
    holder: u64,
}

impl LiveIdentities {
    pub fn take_over(
        self: &Arc<Self>,
        sub: &str,
        jti: &str,
        replaced: CancellationToken,
    ) -> (IdentityGuard, bool) {
        let key = (sub.to_owned(), jti.to_owned());
        let id = self.holders.fetch_add(1, Ordering::Relaxed);
        let previous = self.lock().insert(key.clone(), Holder { id, replaced });
        let displaced = previous.is_some_and(|previous| {
            previous.replaced.cancel();
            true
        });
        let guard = IdentityGuard {
            identities: self.clone(),
            key,
            holder: id,
        };
        (guard, displaced)
    }

    pub fn len(&self) -> usize {
        self.lock().len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, HashMap<(String, String), Holder>> {
        self.live
            .lock()
            .unwrap_or_else(|poison| poison.into_inner())
    }
}

impl Drop for IdentityGuard {
    fn drop(&mut self) {
        let mut live = self.identities.lock();
        if live
            .get(&self.key)
            .is_some_and(|holder| holder.id == self.holder)
        {
            live.remove(&self.key);
        }
    }
}

#[derive(Debug, Default)]
pub struct OwnerTokens(AtomicU64);

impl OwnerTokens {
    pub fn next(&self) -> OwnerToken {
        OwnerToken(self.0.fetch_add(1, Ordering::Relaxed) + 1)
    }
}

pub struct VoiceContext {
    pub credentials: NodeCredentials,
    pub admission: Arc<Admission>,
    pub resolver: ClientIpResolver,
    pub node: Arc<NodeState>,
    pub rooms: Arc<dyn RoomDirectory>,
    pub identities: Arc<LiveIdentities>,
    pub control: Arc<ControlTables>,
    pub owners: OwnerTokens,
    pub media: NodeMedia,
    pub pre_identify_timeout: Duration,
    pub clock: fn() -> u64,
    pub metrics: Arc<SignallingMetrics>,
    pub early_media: Option<Arc<EarlyMediaDesk>>,
    pub qos: Arc<NodeQos>,
    pub direct: Arc<crate::config::DirectConfig>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Outbound {
    Text(Utf8Bytes),
    Binary(Vec<u8>),
    SharedBinary {
        header: SharedHeader,
        payload: Arc<[u8]>,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SharedHeader {
    Call([u8; payload::SERVER_BINARY_HEADER_BYTES]),
}

impl SharedHeader {
    pub fn as_bytes(&self) -> &[u8] {
        match self {
            Self::Call(bytes) => bytes,
        }
    }
}

impl Outbound {
    pub fn len(&self) -> usize {
        match self {
            Self::Text(text) => text.len(),
            Self::Binary(bytes) => bytes.len(),
            Self::SharedBinary { header, payload } => header.as_bytes().len() + payload.len(),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

#[derive(Debug)]
pub enum Inbound {
    Text(String),
    Binary(Bytes),
    Oversized,
    Closed(Option<u16>),
}

impl Inbound {
    pub fn len(&self) -> usize {
        match self {
            Self::Text(text) => text.len(),
            Self::Binary(bytes) => bytes.len(),
            Self::Oversized | Self::Closed(_) => 0,
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

#[derive(Debug)]
pub struct InboundBudget {
    used: AtomicUsize,
    max: usize,
    limit: AtomicUsize,
}

impl InboundBudget {
    pub fn new(max: usize) -> Arc<Self> {
        Arc::new(Self {
            used: AtomicUsize::new(0),
            max,
            limit: AtomicUsize::new(max),
        })
    }

    pub fn pre_session(max: usize) -> Arc<Self> {
        Arc::new(Self {
            used: AtomicUsize::new(0),
            max,
            limit: AtomicUsize::new(max.min(PRE_SESSION_INBOUND_BYTES_MAX)),
        })
    }

    pub fn limit(&self) -> usize {
        self.limit.load(Ordering::Acquire)
    }

    pub fn admit_session(&self) {
        self.limit.store(self.max, Ordering::Release);
    }

    pub fn reserve(&self, bytes: usize) -> bool {
        let limit = self.limit();
        self.used
            .try_update(Ordering::AcqRel, Ordering::Acquire, |used| {
                used.checked_add(bytes).filter(|total| *total <= limit)
            })
            .is_ok()
    }

    pub fn release(&self, bytes: usize) {
        self.used.fetch_sub(bytes, Ordering::AcqRel);
    }

    pub fn used(&self) -> usize {
        self.used.load(Ordering::Acquire)
    }
}

pub struct Transport {
    pub inbound: mpsc::Receiver<Inbound>,
    pub budget: Arc<InboundBudget>,
    pub overflow: CancellationToken,
    pub frames: mpsc::Sender<Outbound>,
    pub close: oneshot::Sender<Close>,
}

pub struct Connection {
    pub source_ip: IpAddr,
    pub client_class: ClientClass,
    pub platform: u64,
    pub pending: PendingPermit,
}

enum End {
    Closed(Close),
    TransportEnded,
    Replaced,
}

impl From<Close> for End {
    fn from(close: Close) -> Self {
        Self::Closed(close)
    }
}

impl End {
    fn client_closed(code: Option<u16>) -> Self {
        match code {
            Some(code) if client_left(code) => Self::Closed(Close::new(code, reason::NONE)),
            _ => Self::TransportEnded,
        }
    }
}

pub const fn client_left(code: u16) -> bool {
    matches!(code, CLOSE_NORMAL | CLOSE_GOING_AWAY)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Timer {
    Heartbeat,
    PreIdentify,
    Identify,
    SelectProtocol,
    Media,
    CommitWelcome,
}

enum Opened {
    Identified,
    Resumed,
}

enum Body {
    Text(Value),
    Binary(Bytes),
}

impl Body {
    fn text(self) -> Value {
        match self {
            Self::Text(d) => d,
            Self::Binary(_) => Value::Null,
        }
    }
}

enum Event {
    Frame(Inbound),
    Timeout(Timer),
    Message(SessionMessage),
    MailboxGone,
}

#[derive(Debug, PartialEq, Eq)]
struct ResumeRequest {
    server_id: String,
    channel_id: String,
    session_id: String,
    token: String,
    seq_ack: i32,
}

#[derive(Debug, PartialEq, Eq)]
struct IdentifyRequest {
    server_id: String,
    channel_id: String,
    user_id: String,
    session_id: String,
    token: String,
    video: bool,
    streams: Vec<StreamOffer>,
    max_dave_protocol_version: u64,
    engine: Option<Value>,
    early_media: Option<Zeroizing<EarlyMediaBinding>>,
    qos_limits: Option<u64>,
    features: VoiceSessionFeatures,
    migrate: Option<u64>,
    moving: Option<IdentifyMove>,
}

struct ArrivalHold {
    desk: Arc<dyn ArrivalDesk>,
    room: String,
    conn: String,
    attachment: u64,
}

impl Drop for ArrivalHold {
    fn drop(&mut self) {
        self.desk
            .release_arrival(&self.room, &self.conn, self.attachment);
    }
}

struct Bound {
    arrival: Box<Arrival>,
    _hold: ArrivalHold,
}

struct MovePort {
    desk: Arc<dyn ArrivalDesk>,
    room: String,
    conn: String,
}

impl MovePort {
    fn of(
        desk: Option<Arc<dyn ArrivalDesk>>,
        migrate: VoiceMigrateNegotiation,
        claims: &ConnectClaims,
    ) -> Option<Self> {
        migrate.version()?;
        Some(Self {
            desk: desk?,
            room: claims.room.clone(),
            conn: claims.conn.clone(),
        })
    }
}

struct Identified {
    claims: ConnectClaims,
    reservation: Option<Reservation>,
    ready: Option<Ready>,
    qos: Option<SessionQos>,
    offers: Vec<StreamOffer>,
    video: bool,
    features: VoiceSessionFeatures,
    move_seed: MoveProofSeed,
    bound: Option<Bound>,
    _permit: SessionPermit,
    _identity: Option<IdentityGuard>,
}

struct Reservation {
    handle: ChannelHandle,
    key: RosterKey,
    owner: OwnerToken,
    generation: u64,
}

struct Attachment {
    handle: ChannelHandle,
    key: RosterKey,
    owner: OwnerToken,
    generation: Option<u64>,
}

struct Session {
    ctx: Arc<VoiceContext>,
    inbound: mpsc::Receiver<Inbound>,
    budget: Arc<InboundBudget>,
    overflow: CancellationToken,
    frames: mpsc::Sender<Outbound>,
    family: &'static str,
    client_class: ClientClass,
    platform: u64,
    phase: Phase,
    pre_identify_deadline: Instant,
    commit_welcome: CommitWelcomeAssembly,
    commit_welcome_held: usize,
    commit_welcome_deadline: Option<Instant>,
    heartbeat_deadline: Instant,
    replaced: CancellationToken,
    pending: Option<PendingPermit>,
    identified: Option<Identified>,
    attachment: Option<Attachment>,
    messages: Option<SessionInbox>,
    rate: SessionRate,
    media: Option<MediaGate>,
    identify_started: Option<Instant>,
    codecs: Vec<payload::Codec>,
    qos_negotiation: VoiceQosNegotiation,
    migrate: VoiceMigrateNegotiation,
    move_statuses: (Instant, u32),
    move_port: Option<MovePort>,
    held_telemetry: [Option<ClientTelemetry>; rate::TelemetryKind::ALL.len()],
    no_route: bool,
    direct: bool,
    screen_main: bool,
    direct_statuses: VecDeque<DirectStatus>,
    direct_status_rate: rate::DirectStatusRate,
}

#[derive(Debug)]
enum ClientTelemetry {
    Ack(MediaLimitsAck),
    Report(MediaReceiveReport),
}

impl ClientTelemetry {
    const fn kind(&self) -> rate::TelemetryKind {
        match self {
            Self::Ack(_) => rate::TelemetryKind::MediaLimitsAck,
            Self::Report(_) => rate::TelemetryKind::MediaReceiveReport,
        }
    }

    fn command(self, key: RosterKey, owner: OwnerToken) -> QosCommand {
        match self {
            Self::Ack(ack) => QosCommand::Ack { key, owner, ack },
            Self::Report(report) => QosCommand::Report { key, owner, report },
        }
    }
}

pub async fn run(ctx: Arc<VoiceContext>, connection: Connection, transport: Transport) {
    let Transport {
        inbound,
        budget,
        overflow,
        frames,
        close,
    } = transport;
    let now = Instant::now();
    let mut session = Session {
        pre_identify_deadline: now + ctx.pre_identify_timeout,
        heartbeat_deadline: heartbeat_deadline(now),
        replaced: CancellationToken::new(),
        ctx,
        inbound,
        budget,
        overflow,
        frames,
        family: ip_family(connection.source_ip),
        client_class: connection.client_class,
        platform: connection.platform,
        phase: Phase::Awaiting(VoiceSessionState::AwaitingIdentify),
        commit_welcome: CommitWelcomeAssembly::default(),
        commit_welcome_held: 0,
        commit_welcome_deadline: None,
        pending: Some(connection.pending),
        identified: None,
        attachment: None,
        messages: None,
        rate: SessionRate::default(),
        media: None,
        identify_started: None,
        codecs: Vec::new(),
        qos_negotiation: VoiceQosNegotiation::Legacy,
        migrate: VoiceMigrateNegotiation::Legacy,
        move_statuses: (now, 0),
        move_port: None,
        held_telemetry: Default::default(),
        no_route: false,
        direct: false,
        screen_main: false,
        direct_statuses: VecDeque::new(),
        direct_status_rate: rate::DirectStatusRate::default(),
    };
    let end = session.drive().await;
    session.finish(end, close);
}

impl Session {
    async fn drive(&mut self) -> End {
        let result = async {
            self.send(
                VoiceOpcode::Hello,
                ready::hello(
                    u64::try_from(HEARTBEAT_INTERVAL.as_millis()).unwrap_or(u64::MAX),
                    VOICE_GATEWAY_VERSION,
                ),
            )?;
            if let Opened::Identified = self.awaiting_identify().await? {
                self.awaiting_select_protocol().await?;
                self.attach().await?;
            }
            self.established().await
        }
        .await;
        match result {
            Ok(()) => End::TransportEnded,
            Err(end) => end,
        }
    }

    fn finish(mut self, end: End, close: oneshot::Sender<Close>) {
        let unreachable = media_admission::unreachable_close();
        let leave = match &end {
            _ if self.no_route => LeaveReason::MediaUnreachable,
            End::Closed(close)
                if close.code == VoiceCloseCode::SessionTimeout.value()
                    && close.reason == reason::SESSION_TIMEOUT =>
            {
                LeaveReason::Timeout
            }
            End::Closed(close) if *close == unreachable => {
                self.ctx.metrics.media_unreachable(self.client_class);
                tracing::info!(
                    event = "voice_media_unreachable",
                    client_class = self.client_class.label(),
                    "voice media never connected"
                );
                LeaveReason::MediaUnreachable
            }
            _ => LeaveReason::ClientLeft,
        };
        let resumable = match &end {
            _ if self.no_route => false,
            End::TransportEnded | End::Replaced => true,
            End::Closed(close) => resumable_after(close),
        };
        let heard_at = self
            .messages
            .as_ref()
            .map_or_else(Instant::now, SessionInbox::heard_at);
        let owns_peer = self.phase.owns_peer();
        let reservation = self
            .identified
            .as_mut()
            .and_then(|identified| identified.reservation.take());
        if let Some(port) = self.move_port.take() {
            port.desk
                .session_ended(&port.room, &port.conn, owns_peer && resumable);
        }
        if let Some(attachment) = self.attachment.take() {
            if owns_peer && resumable {
                attachment
                    .handle
                    .suspend(attachment.key, attachment.owner, heard_at);
            } else {
                attachment
                    .handle
                    .detach(attachment.key, attachment.owner, leave);
            }
        } else if let Some(reservation) = reservation {
            reservation
                .handle
                .detach(reservation.key, reservation.owner, leave);
        }
        match end {
            End::Closed(frame) if client_left(frame.code) => {
                tracing::info!(
                    event = "voice_session_client_closed",
                    code = frame.code,
                    state = self.phase.label(),
                    client_class = self.client_class.label(),
                    source_ip_family = self.family,
                    "voice client closed the session"
                );
            }
            End::Closed(frame) => {
                let frame = self.gated_close(frame);
                self.ctx.metrics.close(&frame);
                tracing::info!(
                    event = "voice_session_closed",
                    code = frame.code,
                    reason = frame.reason.as_str(),
                    state = self.phase.label(),
                    client_class = self.client_class.label(),
                    source_ip_family = self.family,
                    "voice session closed"
                );
                let _ = close.send(frame);
            }
            End::Replaced => {
                let frame = Close::voice(VoiceCloseCode::Disconnected, reason::NONE);
                self.ctx.metrics.close(&frame);
                tracing::info!(
                    event = "voice_session_replaced",
                    state = self.phase.label(),
                    client_class = self.client_class.label(),
                    "voice session replaced by a newer connection"
                );
                let _ = close.send(frame);
            }
            End::TransportEnded => {
                tracing::info!(
                    event = "voice_session_disconnected",
                    state = self.phase.label(),
                    client_class = self.client_class.label(),
                    "voice websocket ended"
                );
            }
        }
    }

    fn gated_close(&self, frame: Close) -> Close {
        match VoiceCloseCode::from_value(frame.code) {
            Some(code) if code.for_migrate(self.migrate) != code => {
                Close::voice(code.for_migrate(self.migrate), reason::NONE)
            }
            _ => frame,
        }
    }

    fn move_status(&mut self, d: &Value) -> Result<(), Close> {
        let status = MoveStatus::from_value(d)
            .map_err(|_| Close::voice(VoiceCloseCode::DecodeError, reason::DECODE_ERROR))?
            .clamped();
        if !admit_move_status(&mut self.move_statuses, status.state, Instant::now()) {
            return Ok(());
        }
        tracing::debug!(
            event = "voice_move_status",
            bound = self.bound_move() == Some(status.move_id.as_str()),
            state = status.state.wire_value(),
            "voice move status received"
        );
        if let Some(port) = &self.move_port {
            port.desk.move_status(&port.room, &port.conn, &status);
        }
        Ok(())
    }

    fn move_tracks(&self, d: &Value) -> Result<(), Close> {
        let tracks = MoveTracks::from_value(d)
            .map_err(|_| Close::voice(VoiceCloseCode::DecodeError, reason::DECODE_ERROR))?;
        tracing::debug!(
            event = "voice_move_tracks",
            bound = self.bound_move() == Some(tracks.move_id.as_str()),
            tracks = tracks.ssrcs.len(),
            "voice move tracks received"
        );
        if let Some(port) = &self.move_port {
            port.desk.move_tracks(&port.room, &port.conn, &tracks);
        }
        Ok(())
    }

    fn direct_frame(&mut self, op: VoiceOpcode, d: &Value) {
        let metrics = &self.ctx.metrics.direct;
        let message = match op {
            VoiceOpcode::DirectOffer => DirectOffer::from_value(d).map(DirectInbound::Offer),
            VoiceOpcode::DirectCandidate => {
                DirectCandidate::from_value(d).map(DirectInbound::Candidate)
            }
            VoiceOpcode::DirectStatus => DirectStatus::from_value(d).map(DirectInbound::Status),
            _ => DirectConsent::from_value(d).map(DirectInbound::Consent),
        };
        let Ok(message) = message else {
            metrics.dropped("invalid");
            return;
        };
        let kind = match &message {
            DirectInbound::Status(status) => {
                if self.direct_statuses.iter().any(|known| known == status) {
                    return;
                }
                (status.budgeted()).then_some(rate::DirectKind::Status)
            }
            DirectInbound::Consent(_) => Some(rate::DirectKind::Consent),
            DirectInbound::Offer(_) | DirectInbound::Candidate(_) => Some(rate::DirectKind::Relay),
        };
        let now = Instant::now();
        if let Some(kind) = kind
            && self.rate.admit_direct(kind, now) == rate::Admission::Limited
        {
            metrics.dropped("rate");
            return;
        }
        if let (Some(rate::DirectKind::Status), DirectInbound::Status(status)) = (kind, &message)
            && self.direct_status_rate.admit(&status.direct_id, now) == rate::Admission::Limited
        {
            metrics.dropped("rate");
            return;
        }
        if let DirectInbound::Status(status) = &message {
            self.direct_statuses
                .retain(|known| known.direct_id != status.direct_id);
            if self.direct_statuses.len() == DIRECT_STATUSES_REMEMBERED {
                self.direct_statuses.pop_front();
            }
            self.direct_statuses.push_back(status.clone());
        }
        let Some(attachment) = self.attached() else {
            return;
        };
        if attachment
            .handle
            .direct(attachment.key.clone(), attachment.owner, message)
            .is_err()
        {
            self.ctx.metrics.direct.dropped("busy");
        }
    }

    fn bound_move(&self) -> Option<&str> {
        self.identified
            .as_ref()
            .and_then(|identified| identified.bound.as_ref())
            .map(|bound| bound.arrival.plan.move_id.as_ref())
    }

    fn send(&self, op: VoiceOpcode, d: Value) -> Result<(), Close> {
        self.write(Outbound::Text(
            json!({"op": op.value(), "d": d}).to_string().into(),
        ))
    }

    fn write(&self, frame: Outbound) -> Result<(), Close> {
        self.frames.try_send(frame).map_err(|_| {
            Close::voice(
                VoiceCloseCode::VoiceServerCrashed,
                reason::OUTPUT_OVERLOADED,
            )
        })
    }

    fn release(&self, reservation: &Reservation, end: End) -> End {
        reservation.handle.detach(
            reservation.key.clone(),
            reservation.owner,
            LeaveReason::ClientLeft,
        );
        end
    }

    fn media_deadline(&self) -> Option<Instant> {
        self.attachment
            .as_ref()
            .and(self.media)
            .and_then(MediaGate::deadline)
    }

    async fn next_event(
        &mut self,
        state_deadline: Option<(Instant, Timer)>,
        read_frames: bool,
    ) -> Result<Event, End> {
        let event = loop {
            let pre_identify = (self.identified.is_none()
                && self
                    .pending
                    .as_ref()
                    .is_some_and(|pending| !pending.identifying_started()))
            .then_some(self.pre_identify_deadline);
            let heartbeat = self.heartbeat_deadline;
            let media = self.media_deadline();
            let held = self.held_telemetry_due();
            let commit_welcome = self.commit_welcome_deadline;
            let Self {
                inbound,
                budget,
                overflow,
                replaced,
                messages,
                pending,
                ..
            } = self;
            let event = tokio::select! {
                biased;
                () = overflow.cancelled() => {
                    return Err(
                        Close::voice(VoiceCloseCode::RateLimited, reason::RATE_LIMITED).into(),
                    );
                }
                () = replaced.cancelled() => return Err(End::Replaced),
                () = evicted(pending.as_ref()) => {
                    return Err(Close::new(SERVER_CRASHED, reason::SERVER_UNAVAILABLE).into());
                }
                () = sleep_until(heartbeat) => Some(Event::Timeout(Timer::Heartbeat)),
                () = sleep_until_some(pre_identify) => Some(Event::Timeout(Timer::PreIdentify)),
                () = sleep_until_some(commit_welcome) => {
                    Some(Event::Timeout(Timer::CommitWelcome))
                }
                () = sleep_until_some(media) => Some(Event::Timeout(Timer::Media)),
                timer = sleep_until_timer(state_deadline) => Some(Event::Timeout(timer)),
                () = sleep_until_some(held) => None,
                message = recv_some(messages) => Some(match message {
                    Some(message) => Event::Message(message),
                    None => Event::MailboxGone,
                }),
                frame = inbound.recv(), if read_frames => match frame {
                    Some(Inbound::Closed(code)) => return Err(End::client_closed(code)),
                    Some(frame) => {
                        if commit_welcome_chunk(&frame).is_none() {
                            budget.release(frame.len());
                        }
                        Some(Event::Frame(frame))
                    }
                    None => return Err(End::TransportEnded),
                },
            };
            match event {
                Some(event) => break event,
                None => self.release_held_telemetry(),
            }
        };
        if matches!(event, Event::Frame(_))
            && self.rate.admit_incoming(Instant::now()) == rate::Admission::Limited
        {
            return Err(Close::voice(VoiceCloseCode::RateLimited, reason::RATE_LIMITED).into());
        }
        Ok(event)
    }

    fn timeout(&self, timer: Timer) -> Close {
        match timer {
            Timer::Heartbeat => {
                Close::voice(VoiceCloseCode::SessionTimeout, reason::SESSION_TIMEOUT)
            }
            Timer::PreIdentify => {
                Close::voice(VoiceCloseCode::SessionTimeout, reason::FIRST_FRAME_TIMEOUT)
            }
            Timer::Identify => {
                Close::voice(VoiceCloseCode::NotAuthenticated, reason::IDENTIFY_TIMEOUT)
            }
            Timer::SelectProtocol => Close::voice(
                VoiceCloseCode::SessionTimeout,
                reason::SELECT_PROTOCOL_TIMEOUT,
            ),
            Timer::Media => self
                .media
                .map_or_else(media_admission::unreachable_close, MediaGate::expired),
            Timer::CommitWelcome => Close::voice(
                VoiceCloseCode::SessionTimeout,
                reason::COMMIT_WELCOME_TIMEOUT,
            ),
        }
    }

    fn message(&mut self, message: SessionMessage) -> Result<(), Close> {
        match message {
            SessionMessage::Close { code, reason } => Err(Close { code, reason }),
            SessionMessage::Channel(ChannelEvent::Closed) => Err(Close::voice(
                VoiceCloseCode::SessionNoLongerValid,
                reason::NONE,
            )),
            SessionMessage::Channel(_) | SessionMessage::ClientOps(_) => Ok(()),
            SessionMessage::Deliver { encoded, .. } => self.write(encoded),
            SessionMessage::DeliveryOverloaded => Err(Close::voice(
                VoiceCloseCode::VoiceServerCrashed,
                reason::DELIVERY_OVERLOADED,
            )),
            SessionMessage::OutboundEncodingFailed => {
                tracing::error!(
                    event = "voice_session_outbound_encoding_failed",
                    state = self.phase.label(),
                    client_class = self.client_class.label(),
                    "voice session outbound payload encoding failed"
                );
                Err(Close::voice(
                    VoiceCloseCode::VoiceServerCrashed,
                    reason::OUTBOUND_ENCODING_FAILED,
                ))
            }
            SessionMessage::MediaConnected { generation } => {
                let current = self
                    .attachment
                    .as_ref()
                    .and_then(|attachment| attachment.generation);
                if current == Some(generation)
                    && let Some(media) = self.media.as_mut()
                {
                    media.connected();
                    if let Some(started) = self.identify_started.take() {
                        self.ctx
                            .metrics
                            .first_media(self.client_class, started.elapsed());
                    }
                }
                Ok(())
            }
            SessionMessage::MediaLost { generation } => {
                let current = self
                    .attachment
                    .as_ref()
                    .and_then(|attachment| attachment.generation);
                if current == Some(generation)
                    && let Some(media) = self.media.as_mut()
                {
                    media.lost(Instant::now());
                }
                Ok(())
            }
        }
    }

    async fn session_update(&mut self, d: &Value) -> Result<(), Close> {
        if self.rate.admit_session_update(Instant::now()) == rate::Admission::Limited {
            return Err(Close::voice(
                VoiceCloseCode::RateLimited,
                reason::RATE_LIMITED,
            ));
        }
        self.codecs = payload::parse_session_update(d).ok_or_else(bad_request)?;
        let Some(attachment) = self.attached() else {
            return Ok(());
        };
        attachment
            .handle
            .codecs(
                attachment.key.clone(),
                attachment.owner,
                self.codecs.clone(),
            )
            .await
            .map_err(media_close)
    }

    fn attached(&self) -> Option<&Attachment> {
        self.attachment
            .as_ref()
            .filter(|attachment| attachment.generation.is_some())
    }

    async fn speaking(&self, d: &Value) -> Result<(), Close> {
        let report = media::parse_speaking(d).map_err(media_close)?;
        let attachment = self.attached().expect("an established session is attached");
        attachment
            .handle
            .speaking(attachment.key.clone(), attachment.owner, report)
            .await
            .map_err(media_close)
    }

    async fn video(&self, d: &Value) -> Result<(), Close> {
        let declaration = media::parse_video(d, self.screen_main).map_err(media_close)?;
        let attachment = self.attached().expect("an established session is attached");
        attachment
            .handle
            .video(attachment.key.clone(), attachment.owner, declaration)
            .await
            .map_err(media_close)
    }

    async fn media_sink_wants(&self, d: &Value) -> Result<(), Close> {
        let update = sink_wants::parse(d).map_err(media_close)?;
        let attachment = self.attached().expect("an established session is attached");
        attachment
            .handle
            .sink_wants(attachment.key.clone(), attachment.owner, update)
            .await
            .map_err(media_close)
    }

    fn no_route(&mut self, d: &Value) -> Result<(), Close> {
        if !d.is_object() {
            return Err(bad_request());
        }
        if self.no_route {
            return Ok(());
        }
        self.no_route = true;
        let connected = self.media == Some(MediaGate::Connected);
        self.ctx.metrics.no_route(self.client_class);
        if !connected {
            self.ctx.metrics.media_unreachable(self.client_class);
        }
        tracing::info!(
            event = "voice_no_route",
            client_class = self.client_class.label(),
            media_connected = connected,
            "voice client reported no route"
        );
        Ok(())
    }

    fn media_limits_ack(&mut self, d: &Value) -> Result<(), Close> {
        let ack = session_qos::parse_ack(d).ok_or_else(bad_request)?;
        self.client_telemetry(ClientTelemetry::Ack(ack))
    }

    fn media_receive_report(&mut self, d: &Value) -> Result<(), Close> {
        let report = session_qos::parse_report(d, self.qos_negotiation).ok_or_else(bad_request)?;
        self.client_telemetry(ClientTelemetry::Report(report))
    }

    fn client_telemetry(&mut self, telemetry: ClientTelemetry) -> Result<(), Close> {
        let kind = telemetry.kind();
        let metrics = self.ctx.qos.metrics();
        let held = &mut self.held_telemetry[kind.index()];
        match self.rate.admit_telemetry(kind, Instant::now()) {
            rate::Telemetry::Abusive => {
                metrics.telemetry_drop(kind.label(), "session_rate");
                Err(Close::voice(
                    VoiceCloseCode::RateLimited,
                    reason::RATE_LIMITED,
                ))
            }
            rate::Telemetry::Hold => {
                if held.replace(telemetry).is_some() {
                    metrics.telemetry_drop(kind.label(), "session_rate");
                }
                Ok(())
            }
            rate::Telemetry::Forward => {
                if held.take().is_some() {
                    metrics.telemetry_drop(kind.label(), "session_rate");
                }
                self.forward_telemetry(telemetry);
                Ok(())
            }
        }
    }

    fn held_telemetry_due(&self) -> Option<Instant> {
        rate::TelemetryKind::ALL
            .into_iter()
            .filter(|kind| self.held_telemetry[kind.index()].is_some())
            .filter_map(|kind| self.rate.telemetry_due(kind))
            .min()
    }

    fn release_held_telemetry(&mut self) {
        let now = Instant::now();
        for kind in rate::TelemetryKind::ALL {
            if self.held_telemetry[kind.index()].is_some()
                && self.rate.release_telemetry(kind, now)
                && let Some(telemetry) = self.held_telemetry[kind.index()].take()
            {
                self.forward_telemetry(telemetry);
            }
        }
    }

    fn forward_telemetry(&self, telemetry: ClientTelemetry) {
        if let Some(attachment) = self.attached() {
            let kind = telemetry.kind();
            attachment.handle.try_post(
                ChannelCommand::Qos(telemetry.command(attachment.key.clone(), attachment.owner)),
                kind.label(),
                &self.ctx.qos.metrics(),
            );
        }
    }

    async fn qos_resumed(
        &self,
        handle: &ChannelHandle,
        key: &RosterKey,
        claims: &ConnectClaims,
    ) -> Result<VoiceQosNegotiation, End> {
        let key = key.clone();
        let asked = handle.call(
            |reply| ChannelCommand::Qos(resume_qos_command(key, claims, reply)),
            ATTACH_ADMISSION_TIMEOUT,
        );
        match self.await_attach(asked, ATTACH_ADMISSION_TIMEOUT).await? {
            Some(Ok(negotiation)) => Ok(negotiation),
            Some(Err(_)) | None => {
                Err(Close::new(SERVER_CRASHED, reason::SERVER_UNAVAILABLE).into())
            }
        }
    }

    fn dave(&self, control: DaveControl, wire_bytes: usize) -> Result<(), Close> {
        let attachment = self
            .attachment
            .as_ref()
            .expect("an established session is attached");
        attachment
            .handle
            .dave(
                attachment.key.clone(),
                attachment.owner,
                control,
                wire_bytes,
            )
            .map_err(|error| match error {
                ChannelError::Closed => Close::new(SERVER_CRASHED, reason::SERVER_UNAVAILABLE),
                _ => Close::voice(
                    VoiceCloseCode::VoiceServerCrashed,
                    dave::reason::DAVE_CONTROL_OVERLOADED,
                ),
            })
    }

    fn heartbeat(&mut self, d: &Value) -> Result<(), Close> {
        let (t, seq_ack) = heartbeat_nonce(d).ok_or_else(bad_request)?;
        if let Some(attachment) = self
            .attachment
            .as_ref()
            .filter(|attachment| attachment.generation.is_some())
        {
            attachment
                .handle
                .ack(attachment.key.clone(), attachment.owner, seq_ack)
                .map_err(|_| Close::new(SERVER_CRASHED, reason::SERVER_UNAVAILABLE))?;
        }
        let now = Instant::now();
        self.heartbeat_deadline = heartbeat_deadline(now);
        if let Some(messages) = &self.messages {
            messages.heard(now);
        }
        self.send(VoiceOpcode::HeartbeatAck, json!({"t": t}))
    }

    fn voice_backend_version(&self, d: &Value) -> Result<(), Close> {
        if !d.as_object().is_some_and(Map::is_empty) {
            return Err(bad_request());
        }
        self.send(
            VoiceOpcode::VoiceBackendVersion,
            json!({"voice": crate::VERSION, "rtc_worker": crate::VERSION}),
        )
    }

    async fn awaiting_identify(&mut self) -> Result<Opened, End> {
        let deadline = Instant::now() + IDENTIFY_TIMEOUT;
        loop {
            match self
                .next_event(Some((deadline, Timer::Identify)), true)
                .await?
            {
                Event::Timeout(timer) => return Err(self.timeout(timer).into()),
                Event::Message(_) | Event::MailboxGone => {}
                Event::Frame(frame) => {
                    let (op, body) = decode(VoiceSessionState::AwaitingIdentify, frame)?;
                    let d = body.text();
                    if matches!(op, VoiceOpcode::Identify | VoiceOpcode::Resume)
                        && !self
                            .pending
                            .as_ref()
                            .is_some_and(PendingPermit::identifying)
                    {
                        return Err(Close::new(SERVER_CRASHED, reason::SERVER_UNAVAILABLE).into());
                    }
                    match op {
                        VoiceOpcode::Heartbeat => self.heartbeat(&d)?,
                        VoiceOpcode::Identify => return self.identify_opened(&d).await,
                        VoiceOpcode::Resume => {
                            let resumed = self.resume(&d).await;
                            self.ctx.metrics.resume(join_outcome(&resumed));
                            resumed?;
                            return Ok(Opened::Resumed);
                        }
                        _ => unreachable!("the transition table admits only these ops"),
                    }
                }
            }
        }
    }

    async fn identify_opened(&mut self, d: &Value) -> Result<Opened, End> {
        self.identify_started = Some(Instant::now());
        let identified = self.identify(d).await;
        self.ctx
            .metrics
            .identify(join_outcome(&identified), self.client_class);
        identified?;
        Ok(Opened::Identified)
    }

    async fn identify(&mut self, d: &Value) -> Result<(), End> {
        let desk = self.ctx.rooms.arrivals().filter(|desk| desk.serves_moves());
        let request = parse_identify(d, desk.is_some())?;
        self.client_class = self.client_class.identified(request.engine.as_ref());
        let claims = self
            .ctx
            .credentials
            .verify_connect(&request.token, (self.ctx.clock)())
            .map_err(|error| {
                tracing::info!(
                    event = "voice_identify_refused",
                    reason = error.code(),
                    client_class = self.client_class.label(),
                    "voice identify token refused"
                );
                Close::voice(VoiceCloseCode::AuthenticationFailed, reason::NONE)
            })?;
        if !claims_match(&claims, &request) {
            tracing::info!(
                event = "voice_identify_refused",
                reason = "claim_mismatch",
                client_class = self.client_class.label(),
                "voice identify fields do not match the token"
            );
            return Err(Close::voice(VoiceCloseCode::AuthenticationFailed, reason::NONE).into());
        }
        if self.ctx.control.refuses(
            &claims.room,
            &claims.sub,
            &claims.jti,
            claims.authorized_us(),
            (self.ctx.clock)(),
        ) {
            tracing::info!(
                event = "voice_identify_refused",
                reason = "removed",
                client_class = self.client_class.label(),
                "voice identify token was removed"
            );
            return Err(Close::voice(VoiceCloseCode::AuthenticationFailed, reason::NONE).into());
        }
        if request.max_dave_protocol_version < u64::from(VOICE_DAVE_PROTOCOL_VERSION)
            && claimed_protection(&claims) == Some(MediaProtection::Dave)
        {
            tracing::info!(
                event = "voice_identify_refused",
                reason = "dave_required",
                client_class = self.client_class.label(),
                "voice identify offered no supported DAVE version for an end to end encrypted room"
            );
            return Err(
                Close::voice(VoiceCloseCode::DaveRequired, reason::INVALID_DAVE_VERSION).into(),
            );
        }
        let migrate_claim = desk.as_ref().and_then(|_| claims.migrate_claim());
        let migrate =
            VoiceMigrateNegotiation::from_identify(request.migrate, migrate_claim.is_some())
                .ok_or_else(|| {
                    tracing::info!(
                        event = "voice_identify_refused",
                        reason = "migrate_without_claim",
                        client_class = self.client_class.label(),
                        "voice identify offered migrate without a migrate claim"
                    );
                    invalid_identify_payload()
                })?;
        let bound = match (&desk, &migrate_claim) {
            (Some(desk), Some(claim)) if claim.is_move() || request.moving.is_some() => desk
                .admit_arrival(
                    &claims.room,
                    claim,
                    request.moving.as_ref(),
                    &claims.early_media_key(),
                    &claims.metadata,
                    crate::clock::now(),
                )
                .map_err(|refusal| {
                    tracing::info!(
                        event = "voice_identify_refused",
                        reason = refusal.code(),
                        client_class = self.client_class.label(),
                        "voice identify move refused"
                    );
                    Close::voice(VoiceCloseCode::AuthenticationFailed, reason::NONE)
                })?
                .map(|arrival| Bound {
                    _hold: ArrivalHold {
                        desk: Arc::clone(desk),
                        room: claims.room.clone(),
                        conn: claims.conn.clone(),
                        attachment: arrival.plan.attachment,
                    },
                    arrival: Box::new(arrival),
                }),
            _ => None,
        };
        let room = RoomId(claims.room.clone());
        let hosted = self.ctx.rooms.hosts(&room);
        if bound.is_none() && migrate_claim.as_ref().is_some_and(MigrateClaim::is_move) && !hosted {
            tracing::info!(
                event = "voice_identify_refused",
                reason = "landed_move_unhosted",
                client_class = self.client_class.label(),
                "voice identify referred to a completed move for a room this node does not host"
            );
            return Err(Close::voice(VoiceCloseCode::AuthenticationFailed, reason::NONE).into());
        }
        if self.ctx.node.is_draining() && !hosted {
            return Err(Close::new(SERVER_CRASHED, reason::SERVER_DRAINING).into());
        }
        let (identity, displaced) =
            self.ctx
                .identities
                .take_over(&claims.sub, &claims.jti, self.replaced.clone());
        if displaced && let Some(desk) = &self.ctx.early_media {
            desk.forget(&claims.early_media_key());
        }
        let pending = self.pending.take().expect("identify runs once per session");
        let class = session_class(&claims);
        let permit = pending
            .into_session(class, self.ctx.qos.contention())
            .map_err(|pending| {
                self.pending = Some(pending);
                if hosted {
                    Close::voice(VoiceCloseCode::VoiceServerCrashed, reason::NODE_FULL)
                } else {
                    Close::new(SERVER_CRASHED, reason::SERVER_UNAVAILABLE)
                }
            })?;
        let user_id = claims
            .uid
            .parse::<u64>()
            .expect("identify checked the user id");
        let key = RosterKey {
            user_id,
            connection_id: claims.conn.clone(),
        };
        let mesh_claim = claims.direct.filter(|claim| claim.mesh);
        if mesh_claim.is_some() && !request.features.direct {
            return Err(Close::voice(VoiceCloseCode::Disconnected, reason::DIRECT_REQUIRED).into());
        }
        let handle = find_or_start_after_retire(self.ctx.rooms.as_ref(), &room, &claims.metadata)
            .await
            .map_err(attach_error)?;
        let owner = self.ctx.owners.next();
        let mut reservation = Reservation {
            handle: handle.clone(),
            key: key.clone(),
            owner,
            generation: 0,
        };
        let kept_claim = bound
            .as_ref()
            .and_then(|bound| session_qos::kept_claims(&claims, bound.arrival.peer.qos.as_ref()));
        let mut session_qos = session_qos::resolve(
            &self.ctx.qos,
            kept_claim.as_ref().unwrap_or(&claims),
            user_id,
            request.qos_limits,
            (self.ctx.clock)(),
        );
        if let Some(bound) = &bound {
            session_qos.continue_after(bound.arrival.plan.limits_revision);
        }
        let published = if claims.kind == SessionKind::Stream {
            VoiceMediaSource::Screen
        } else {
            VoiceMediaSource::Camera
        };
        let screen_main =
            self.ctx.direct.usable() && screen_on_main(&claims, request.features.direct);
        let offers: Vec<_> = request
            .streams
            .iter()
            .filter(|offer| {
                offer.source == published
                    || (screen_main && offer.source == VoiceMediaSource::Screen)
            })
            .cloned()
            .collect();
        let granted = session_qos::granted(
            &self.ctx.qos,
            &session_qos,
            &offers,
            &session_qos::offer_grants(&claims),
            &claims.media_caps,
            &SourceCeilings::from(&self.ctx.media.ceilings),
        );
        self.phase = Phase::AwaitingMediaAdmission;
        let reserving = handle.reserve(MediaReservation {
            key,
            owner,
            jti: claims.jti.clone(),
            authorized_us: claims.authorized_us(),
            streams: caps::offered_streams(&granted),
            pinned: bound
                .as_ref()
                .map(|bound| Box::new(pinned_ssrcs(&bound.arrival.plan))),
            direct_mesh: mesh_claim.map(|claim| {
                claim
                    .mesh_max
                    .unwrap_or(VOICE_DIRECT_MESH_MEMBERS_MAX as u32)
            }),
            direct_relay_only: mesh_claim.is_some_and(|claim| claim.relay_only),
        });
        let reply = self
            .await_attach(reserving, ATTACH_ADMISSION_TIMEOUT)
            .await
            .map_err(|end| self.release(&reservation, end))?;
        let reserved = match reply {
            Some(Ok(reserved)) => reserved,
            Some(Err(error)) => return Err(self.release(&reservation, attach_error(error).into())),
            None => {
                let end = Close::new(SERVER_CRASHED, reason::SERVER_UNAVAILABLE).into();
                return Err(self.release(&reservation, end));
            }
        };
        reservation.generation = reserved.generation;
        if claims.kind != SessionKind::Stream
            && let (Some(desk), Some(binding)) = (&self.ctx.early_media, &request.early_media)
        {
            desk.bind(
                &claims.sub,
                &claims.early_media_key(),
                binding,
                &reserved.connect_token,
                Instant::now(),
            );
        }
        let Some(streams) = caps::assignments(&granted, &reserved.streams) else {
            let end = Close::voice(
                VoiceCloseCode::VoiceServerCrashed,
                reason::MEDIA_ADMISSION_FAILED,
            )
            .into();
            return Err(self.release(&reservation, end));
        };
        let ready = Ready {
            ssrc: reserved.ssrc,
            screen_audio_ssrc: if claims.grants.stream {
                crate::sfu::session::screen_audio_ssrc(reserved.ssrc)
            } else {
                0
            },
            streams,
            hostname: self.ctx.media.hostname.clone(),
            quic_port: self.ctx.media.quic_port,
            connect_token: reserved.connect_token,
            tls: reserved.tls,
        };
        assert!(media_admission::ready_valid(&ready));
        let moved = match &bound {
            Some(bound) => {
                let Some(moved) = reserved.moved.or(bound.arrival.dave) else {
                    tracing::info!(
                        event = "voice_identify_refused",
                        reason = "not_in_group",
                        client_class = self.client_class.label(),
                        "voice identify move found no leaf for the mover"
                    );
                    let end =
                        Close::voice(VoiceCloseCode::AuthenticationFailed, reason::NONE).into();
                    return Err(self.release(&reservation, end));
                };
                if !same_assignment(&ready, &bound.arrival.plan.assignment) {
                    tracing::warn!(
                        event = "voice_identify_refused",
                        reason = "assignment_mismatch",
                        client_class = self.client_class.label(),
                        "voice identify move could not keep the imported assignment"
                    );
                    let end = Close::voice(
                        VoiceCloseCode::VoiceServerCrashed,
                        reason::MEDIA_ADMISSION_FAILED,
                    )
                    .into();
                    return Err(self.release(&reservation, end));
                }
                Some(moved)
            }
            None => None,
        };
        let mut ready_payload = match claims.kind {
            SessionKind::Stream => ready::stream_ready(&ready),
            SessionKind::Guild | SessionKind::Call => ready::ready(&ready),
        };
        if let Some(version) = session_qos.negotiation.version() {
            ready::negotiate_qos_limits(&mut ready_payload, version, &ready.streams);
        }
        if let Some(version) = migrate.version() {
            ready::negotiate_migrate(&mut ready_payload, version);
        }
        if let Some(moved) = &moved {
            ready::bind_move(&mut ready_payload, moved);
        }
        if let Err(close) = self.send(VoiceOpcode::Ready, ready_payload) {
            return Err(self.release(&reservation, close.into()));
        }
        self.qos_negotiation = session_qos.negotiation;
        self.migrate = migrate;
        self.move_port = MovePort::of(desk.clone(), migrate, &claims);
        let limits_at_bind = bound
            .as_ref()
            .is_none_or(|bound| bound.arrival.plan.kind == IdentifyMoveKind::Rescue);
        if session_qos.negotiation.is_negotiated()
            && limits_at_bind
            && let Some(limits) = session_qos::join_limits(&session_qos, &ready.streams)
            && let Err(close) = self.send(VoiceOpcode::MediaLimits, limits.to_value())
        {
            return Err(self.release(&reservation, close.into()));
        }
        self.media = Some(MediaGate::after_ready(Instant::now()));
        tracing::info!(
            event = "voice_identify_accepted",
            client_class = self.client_class.label(),
            session_kind = claims.kind.wire_value(),
            streams = ready.streams.len(),
            "voice session identified"
        );
        tracing::debug!(
            event = "voice_identify_accepted_user",
            user_id = claims.uid.as_str(),
            "voice session identified for user"
        );
        self.direct = request.features.direct;
        self.screen_main = screen_main;
        self.identified = Some(Identified {
            claims,
            reservation: Some(reservation),
            ready: Some(ready),
            qos: Some(session_qos),
            offers: request.streams.clone(),
            video: request.video,
            features: request.features,
            move_seed: MoveProofSeed::derive(request.token.as_bytes()),
            bound,
            _permit: permit,
            _identity: Some(identity),
        });
        self.phase = Phase::Awaiting(VoiceSessionState::AwaitingSelectProtocol);
        Ok(())
    }

    async fn resume(&mut self, d: &Value) -> Result<(), End> {
        let request = parse_resume(d)?;
        let claims = self
            .ctx
            .credentials
            .verify_resume(&request.token, (self.ctx.clock)())
            .map_err(|error| {
                tracing::info!(
                    event = "voice_resume_refused",
                    reason = error.code(),
                    client_class = self.client_class.label(),
                    "voice resume token refused"
                );
                Close::voice(VoiceCloseCode::SessionNoLongerValid, reason::NONE)
            })?;
        if !claims_route(
            &claims,
            &request.server_id,
            &request.channel_id,
            &claims.uid,
            &request.session_id,
        ) {
            tracing::info!(
                event = "voice_resume_refused",
                reason = "claim_mismatch",
                client_class = self.client_class.label(),
                "voice resume fields do not match the token"
            );
            return Err(Close::voice(VoiceCloseCode::ServerNotFound, reason::NONE).into());
        }
        if self.ctx.control.refuses(
            &claims.room,
            &claims.sub,
            &claims.jti,
            claims.authorized_us(),
            (self.ctx.clock)(),
        ) {
            tracing::info!(
                event = "voice_resume_refused",
                reason = "removed",
                client_class = self.client_class.label(),
                "voice resume token was removed"
            );
            return Err(Close::voice(VoiceCloseCode::SessionNoLongerValid, reason::NONE).into());
        }
        self.late_resume(&claims)?;
        let room = RoomId(claims.room.clone());
        if !self.ctx.rooms.hosts(&room) {
            return Err(Close::voice(VoiceCloseCode::SessionNoLongerValid, reason::NONE).into());
        }
        let pending = self.pending.take().expect("resume runs once per session");
        let class = session_class(&claims);
        let permit = pending
            .into_session(class, self.ctx.qos.contention())
            .map_err(|pending| {
                self.pending = Some(pending);
                Close::voice(VoiceCloseCode::VoiceServerCrashed, reason::NODE_FULL)
            })?;
        let handle = self
            .ctx
            .rooms
            .find_or_start_for(&room, &claims.metadata)
            .map_err(attach_error)?;
        let key = RosterKey {
            user_id: claims
                .uid
                .parse::<u64>()
                .expect("the resume fields matched a canonical user id"),
            connection_id: claims.conn.clone(),
        };
        let owner = self.ctx.owners.next();
        let (deliveries, messages) =
            session_mailbox(owner, DELIVERY_FRAMES_MAX, DELIVERY_BYTES_MAX);
        self.attachment = Some(Attachment {
            handle: handle.clone(),
            key: key.clone(),
            owner,
            generation: None,
        });
        self.phase = Phase::AwaitingResume;
        let reply = handle.resume(key, claims.jti.clone(), deliveries, request.seq_ack);
        let resumed = match self.await_attach(reply, ATTACH_ADMISSION_TIMEOUT).await? {
            Some(result) => result.map_err(attach_error)?,
            None => return Err(attach_error(ChannelError::Busy).into()),
        };
        if let Some(attachment) = self.attachment.as_mut() {
            attachment.generation = Some(resumed.entry.generation);
        }
        self.migrate = resumed
            .migrate
            .map_or(VoiceMigrateNegotiation::Legacy, |version| {
                VoiceMigrateNegotiation::Negotiated { version }
            });
        self.direct = resumed.direct;
        self.screen_main = resumed.screen_main;
        self.move_port = MovePort::of(
            self.ctx.rooms.arrivals().filter(|desk| desk.serves_moves()),
            self.migrate,
            &claims,
        );
        let (identity, _) =
            self.ctx
                .identities
                .take_over(&claims.sub, &claims.jti, self.replaced.clone());
        self.messages = Some(messages);
        self.media = Some(if resumed.media_connected {
            MediaGate::Connected
        } else {
            MediaGate::after_ready(Instant::now())
        });
        if let Some((handle, key)) = self
            .attachment
            .as_ref()
            .map(|attachment| (attachment.handle.clone(), attachment.key.clone()))
        {
            self.qos_negotiation = self.qos_resumed(&handle, &key, &claims).await?;
        }
        self.identified = Some(Identified {
            claims,
            reservation: None,
            ready: None,
            qos: None,
            offers: Vec::new(),
            video: false,
            features: VoiceSessionFeatures::default(),
            move_seed: MoveProofSeed::derive(request.token.as_bytes()),
            bound: None,
            _permit: permit,
            _identity: Some(identity),
        });
        self.budget.admit_session();
        self.send(VoiceOpcode::Resumed, Value::Null)?;
        let replayed = resumed.frames.len();
        for frame in resumed.frames {
            self.write(frame.encoded)?;
        }
        tracing::info!(
            event = "voice_resume_accepted",
            seq_ack = request.seq_ack,
            replayed,
            client_class = self.client_class.label(),
            "voice session resumed"
        );
        self.phase = Phase::ESTABLISHED;
        Ok(())
    }

    fn late_resume(&mut self, claims: &ConnectClaims) -> Result<(), End> {
        let Some(desk) = self.ctx.rooms.arrivals().filter(|desk| desk.serves_moves()) else {
            return Ok(());
        };
        let negotiated = claims.migrate_claim().is_some();
        match desk.late_resume(&claims.conn, negotiated, Instant::now().into_std()) {
            None => Ok(()),
            Some(LateResume::Rejoin { close }) => {
                tracing::info!(
                    event = "voice_resume_refused",
                    reason = "moved",
                    client_class = self.client_class.label(),
                    "voice resume arrived at a node the session moved away from"
                );
                Err(Close::voice(close, reason::NONE).into())
            }
            Some(LateResume::Redirect { redirect, close }) => {
                self.migrate = VoiceMigrateNegotiation::Negotiated {
                    version: VOICE_MIGRATE_VERSION,
                };
                tracing::info!(
                    event = "voice_resume_redirected",
                    client_class = self.client_class.label(),
                    "voice resume arrived at a node the session moved away from and was redirected"
                );
                self.send(VoiceOpcode::Move, redirect.to_value())?;
                Err(Close::voice(close, reason::NONE).into())
            }
        }
    }

    async fn awaiting_select_protocol(&mut self) -> Result<(), End> {
        let deadline = Instant::now() + SELECT_PROTOCOL_TIMEOUT;
        loop {
            match self
                .next_event(Some((deadline, Timer::SelectProtocol)), true)
                .await?
            {
                Event::Timeout(timer) => return Err(self.timeout(timer).into()),
                Event::Message(_) | Event::MailboxGone => {}
                Event::Frame(frame) => {
                    let (op, body) = decode_negotiated(
                        VoiceSessionState::AwaitingSelectProtocol,
                        frame,
                        VoiceQosNegotiation::Legacy,
                        self.migrate,
                        self.direct,
                    )?;
                    let d = body.text();
                    match op {
                        VoiceOpcode::Heartbeat => self.heartbeat(&d)?,
                        VoiceOpcode::SelectProtocol => {
                            return self.select_protocol(&d).map_err(End::from);
                        }
                        VoiceOpcode::MoveStatus => self.move_status(&d)?,
                        VoiceOpcode::SessionUpdate => self.session_update(&d).await?,
                        VoiceOpcode::VoiceBackendVersion => self.voice_backend_version(&d)?,
                        _ => unreachable!("the transition table admits only these ops"),
                    }
                }
            }
        }
    }

    fn select_protocol(&mut self, d: &Value) -> Result<(), Close> {
        let endpoint = parse_select(d)?;
        if endpoint.mode != ready::MEDIA_MODE {
            return Err(Close::voice(
                VoiceCloseCode::UnknownEncryptionMode,
                reason::NONE,
            ));
        }
        self.codecs = endpoint.codecs;
        Ok(())
    }

    async fn attach(&mut self) -> Result<(), End> {
        let Reservation {
            handle,
            key,
            owner,
            generation,
        } = self
            .identified
            .as_mut()
            .and_then(|identified| identified.reservation.take())
            .expect("identify reserved media");
        self.attachment = Some(Attachment {
            handle: handle.clone(),
            key: key.clone(),
            owner,
            generation: None,
        });
        let identified = self.identified.as_ref().expect("attach follows identify");
        let bound = identified.bound.as_ref().map(|bound| &bound.arrival);
        let mut grant = MediaGrant::from_claims(&identified.claims);
        if let Some(arrival) = bound {
            let grants = arrival.peer.grants;
            grant = grant.apply(GrantUpdate {
                speak: Some(grants.speak),
                video: Some(grants.video),
                stream: Some(grants.stream),
                subscribe: Some(grants.subscribe),
                mute: Some(grants.server_mute),
                deaf: Some(grants.server_deaf),
                priority_speaker: Some(grants.priority_speaker),
                stage_role: None,
            });
        }
        let ready_streams = identified
            .ready
            .as_ref()
            .expect("attach follows ready")
            .streams
            .clone();
        let qos = identified.qos.as_ref().map(|session| {
            if session.mode.applies_grants() {
                grant.deny = session.policy.fields.deny;
            }
            Box::new(AttachQos {
                base: session.base.clone(),
                policy: session.policy.clone(),
                claim: session.applied.clone(),
                negotiated: session.negotiation.version(),
                offers: identified.offers.clone(),
                ready: ready_streams,
                revision: session.revision,
                client_class: self.client_class.label(),
                native: self.client_class == ClientClass::DesktopNative,
                enforcing: session.enforcing(),
                room_seed: session
                    .claim
                    .as_ref()
                    .and_then(|claim| claim.rm.as_ref())
                    .map(crate::qos::policy::RoomPolicy::from_seed),
                holds: bound.map_or_else(BTreeMap::new, |arrival| arrival.plan.qos_holds.clone()),
            })
        });
        let media = AttachMedia {
            assignment: MediaAssignment::from_ready(
                identified.ready.as_ref().expect("attach follows ready"),
            ),
            video: identified.video,
            codecs: self.codecs.clone(),
            qos,
            audio_dtx: identified.features.audio_dtx,
            platform: self.platform,
            direct: identified.claims.direct,
            direct_negotiated: identified.features.direct,
            screen_main: self.screen_main,
            video_source: identified.features.video_source,
        };
        let (deliveries, messages) =
            session_mailbox(owner, DELIVERY_FRAMES_MAX, DELIVERY_BYTES_MAX);
        let request = AttachRequest {
            key: key.clone(),
            generation,
            session: deliveries,
            grant,
            media,
            token: TokenRef {
                rejoin_size: if bound.is_none() && identified.claims.kind == SessionKind::Guild {
                    identified.claims.rejoin_size
                } else {
                    None
                },
                jti: identified.claims.jti.clone(),
                iat: identified.claims.iat,
                authorized_us: identified.claims.authorized_us(),
                exp: identified.claims.exp,
                move_seed: Some(identified.move_seed.clone()),
                migrate: self.migrate.version(),
            },
            metadata: bound.map_or_else(
                || identified.claims.metadata.clone(),
                |arrival| arrival.metadata.clone(),
            ),
            arrival: bound.map(|arrival| {
                Box::new(AttachArrival {
                    move_id: Arc::clone(&arrival.plan.move_id),
                    attachment: arrival.plan.attachment,
                    provisional: arrival.plan.kind == IdentifyMoveKind::Rescue,
                    video_codec: arrival.peer.codecs.video.clone(),
                    screen_video_codec: arrival.peer.codecs.screen_video.clone(),
                    strikes: arrival.peer.strikes.clone(),
                })
            }),
        };
        self.phase = Phase::AwaitingAttachAdmission;
        let admission = handle.attach(request);
        let admitted = self
            .await_attach(admission, ATTACH_ADMISSION_TIMEOUT)
            .await?;
        let entry = match admitted {
            Some(result) => result.map_err(attach_error)?,
            None => return Err(Close::new(SERVER_CRASHED, reason::SERVER_UNAVAILABLE).into()),
        };
        if let Some(attachment) = self.attachment.as_mut() {
            attachment.generation = Some(entry.generation);
        }
        self.messages = Some(messages);
        self.phase = Phase::AwaitingAttachSettlement;
        let settlement = handle.settle_attach(key, owner);
        let settled = self
            .await_attach(settlement, ATTACH_SETTLEMENT_TIMEOUT)
            .await?;
        let settlement = match settled {
            Some(result) => result.map_err(attach_error)?,
            None => {
                return Err(Close::voice(
                    VoiceCloseCode::SessionTimeout,
                    reason::ATTACH_SETTLEMENT_TIMEOUT,
                )
                .into());
            }
        };
        let stream = handle.room().is_stream();
        let media_session_id = if stream {
            handle
                .room()
                .channel_id()
                .expect("a hosted stream room has its media session")
                .to_string()
        } else {
            self.identified
                .as_ref()
                .map(|identified| identified.claims.cid.clone())
                .expect("attach follows identify")
        };
        if let (Some(port), Some(move_id)) = (
            &self.move_port,
            self.identified
                .as_ref()
                .and_then(|identified| identified.bound.as_ref())
                .map(|bound| Arc::clone(&bound.arrival.plan.move_id)),
        ) {
            port.desk.arrival_bound(&port.room, &port.conn, &move_id);
        }
        self.budget.admit_session();
        self.send(
            VoiceOpcode::SessionDescription,
            ready::session_description(
                if stream {
                    settlement
                        .screen_video_codec
                        .as_deref()
                        .unwrap_or(&settlement.video_codec)
                } else {
                    &settlement.video_codec
                },
                &media_session_id,
                handle.protection(),
            ),
        )?;
        self.phase = Phase::ESTABLISHED;
        Ok(())
    }

    async fn await_attach<T>(
        &self,
        reply: impl Future<Output = T>,
        timeout: Duration,
    ) -> Result<Option<T>, End> {
        let deadline = Instant::now() + timeout;
        let media = self.media_deadline();
        tokio::select! {
            biased;
            () = self.overflow.cancelled() => {
                Err(Close::voice(VoiceCloseCode::RateLimited, reason::RATE_LIMITED).into())
            }
            () = self.replaced.cancelled() => Err(End::Replaced),
            () = sleep_until(self.heartbeat_deadline) => Err(self.timeout(Timer::Heartbeat).into()),
            () = sleep_until_some(media) => Err(self.timeout(Timer::Media).into()),
            value = reply => Ok(Some(value)),
            () = sleep_until(deadline) => Ok(None),
        }
    }

    async fn established(&mut self) -> Result<(), End> {
        loop {
            match self.next_event(None, true).await? {
                Event::Timeout(timer) => {
                    self.drop_commit_welcome();
                    return Err(self.timeout(timer).into());
                }
                Event::MailboxGone => {
                    return Err(
                        Close::voice(VoiceCloseCode::SessionNoLongerValid, reason::NONE).into(),
                    );
                }
                Event::Message(SessionMessage::ClientOps(frames)) => {
                    for (_, frame) in frames {
                        self.client_frame(inbound_of(frame), false).await?;
                    }
                }
                Event::Message(message) => self.message(message)?,
                Event::Frame(frame) => self.client_frame(frame, true).await?,
            }
        }
    }

    fn routed(&self, frame: &Inbound) -> Option<ForwardedFrame> {
        let port = self.move_port.as_ref()?;
        if !port.desk.routes_client_ops(&port.room, &port.conn) {
            return None;
        }
        match frame {
            Inbound::Text(text) => Some(ForwardedFrame::Text(text.clone())),
            Inbound::Binary(bytes) => Some(ForwardedFrame::Binary(bytes.to_vec())),
            Inbound::Oversized | Inbound::Closed(_) => None,
        }
    }

    fn wire_frame(&mut self, frame: Inbound) -> Result<Option<Inbound>, Close> {
        let Some(bytes) = commit_welcome_chunk(&frame) else {
            if frame.len() > payload::FRAME_BYTES_MAX {
                return Err(frame_too_large());
            }
            return Ok(Some(frame));
        };
        self.commit_welcome_held += bytes.len();
        let joined = self.join_commit_welcome(bytes);
        if joined.is_err() {
            self.drop_commit_welcome();
        }
        joined
    }

    fn join_commit_welcome(&mut self, bytes: &Bytes) -> Result<Option<Inbound>, Close> {
        if bytes.len() > payload::FRAME_BYTES_MAX {
            return Err(frame_too_large());
        }
        let chunk = CommitWelcomeChunk::parse(&bytes[1..]).map_err(chunk_close)?;
        if chunk.index == 0 && self.commit_welcome.total() == 0 {
            if chunk.total > self.budget.limit().saturating_sub(payload::FRAME_BYTES_MAX) {
                return Err(Close::voice(
                    VoiceCloseCode::RateLimited,
                    reason::RATE_LIMITED,
                ));
            }
            self.commit_welcome_deadline = Some(Instant::now() + COMMIT_WELCOME_CHUNKS_TIMEOUT);
        }
        let header = bytes.len() - chunk.part.len();
        let Some(joined) = self.commit_welcome.push(chunk).map_err(chunk_close)? else {
            self.budget.release(header);
            self.commit_welcome_held -= header;
            return Ok(None);
        };
        self.drop_commit_welcome();
        self.commit_welcome_deadline = None;
        Ok(Some(Inbound::Binary(Bytes::from(joined))))
    }

    fn drop_commit_welcome(&mut self) {
        self.budget
            .release(std::mem::take(&mut self.commit_welcome_held));
    }

    async fn client_frame(&mut self, frame: Inbound, route: bool) -> Result<(), End> {
        let frame = if route {
            match self.wire_frame(frame)? {
                Some(frame) => frame,
                None => return Ok(()),
            }
        } else {
            frame
        };
        let wire_bytes = frame.len();
        let raw = if route { self.routed(&frame) } else { None };
        let (op, body) = decode_negotiated(
            VoiceSessionState::Established,
            frame,
            self.qos_negotiation,
            self.migrate,
            self.direct,
        )?;
        if let (Some(raw), Some(port)) = (raw, self.move_port.as_ref())
            && !matches!(
                op,
                VoiceOpcode::Heartbeat | VoiceOpcode::MoveStatus | VoiceOpcode::MoveTracks
            )
            && !op.requires_direct_negotiation()
            && port
                .desk
                .route_client_op(&port.room, &port.conn, op.value(), raw)
                == ClientRoute::Taken
        {
            return Ok(());
        }
        let d = match body {
            Body::Binary(payload) => {
                self.dave(dave::binary(op, Vec::from(payload))?, wire_bytes)?;
                return Ok(());
            }
            Body::Text(d) => d,
        };
        match op {
            VoiceOpcode::Heartbeat => self.heartbeat(&d)?,
            VoiceOpcode::VoiceBackendVersion => self.voice_backend_version(&d)?,
            VoiceOpcode::SessionUpdate => self.session_update(&d).await?,
            VoiceOpcode::Speaking => self.speaking(&d).await?,
            VoiceOpcode::Video => self.video(&d).await?,
            VoiceOpcode::NoRoute => self.no_route(&d)?,
            VoiceOpcode::DaveTransitionReady => {
                self.dave(dave::transition_ready(&d)?, wire_bytes)?;
            }
            VoiceOpcode::MlsInvalidCommitWelcome => {
                self.dave(dave::invalid_commit_welcome(&d)?, wire_bytes)?;
            }
            VoiceOpcode::MediaSinkWants => self.media_sink_wants(&d).await?,
            VoiceOpcode::MediaLimitsAck => self.media_limits_ack(&d)?,
            VoiceOpcode::MediaReceiveReport => self.media_receive_report(&d)?,
            VoiceOpcode::MoveStatus => self.move_status(&d)?,
            VoiceOpcode::MoveTracks => self.move_tracks(&d)?,
            VoiceOpcode::DirectOffer
            | VoiceOpcode::DirectCandidate
            | VoiceOpcode::DirectStatus
            | VoiceOpcode::DirectConsent => self.direct_frame(op, &d),
            _ => unreachable!("the transition table admits only these ops"),
        }
        Ok(())
    }
}

fn inbound_of(frame: ForwardedFrame) -> Inbound {
    match frame {
        ForwardedFrame::Text(text) => Inbound::Text(text),
        ForwardedFrame::Binary(bytes) => Inbound::Binary(Bytes::from(bytes)),
    }
}

async fn evicted(pending: Option<&PendingPermit>) {
    match pending {
        Some(pending) => pending.evicted().cancelled().await,
        None => std::future::pending().await,
    }
}

fn commit_welcome_chunk(frame: &Inbound) -> Option<&Bytes> {
    match frame {
        Inbound::Binary(bytes)
            if bytes.first() == Some(&VoiceOpcode::MlsCommitWelcomeChunk.value()) =>
        {
            Some(bytes)
        }
        _ => None,
    }
}

fn chunk_close(error: CommitWelcomeChunkError) -> Close {
    match error {
        CommitWelcomeChunkError::Malformed => Close::voice(
            VoiceCloseCode::DecodeError,
            dave::reason::INVALID_DAVE_COMMIT_WELCOME,
        ),
        CommitWelcomeChunkError::TooLarge => frame_too_large(),
    }
}

async fn sleep_until_some(deadline: Option<Instant>) {
    match deadline {
        Some(deadline) => sleep_until(deadline).await,
        None => std::future::pending().await,
    }
}

async fn sleep_until_timer(deadline: Option<(Instant, Timer)>) -> Timer {
    match deadline {
        Some((deadline, timer)) => {
            sleep_until(deadline).await;
            timer
        }
        None => std::future::pending().await,
    }
}

async fn recv_some(messages: &mut Option<SessionInbox>) -> Option<SessionMessage> {
    match messages {
        Some(messages) => messages.recv().await,
        None => std::future::pending().await,
    }
}

fn heartbeat_deadline(now: Instant) -> Instant {
    now + 2 * HEARTBEAT_INTERVAL + HEARTBEAT_SLACK
}

pub fn resumable_after(close: &Close) -> bool {
    let server_gone = [
        reason::NODE_FULL,
        reason::OUTBOUND_ENCODING_FAILED,
        reason::SERVER_DRAINING,
        reason::SERVER_UNAVAILABLE,
        reason::SSRC_CLASH,
    ];
    let resumes = VoiceCloseCode::from_value(close.code).is_some_and(VoiceCloseCode::resumes);
    (resumes && !server_gone.contains(&close.reason.as_str()))
        || close.code == VoiceCloseCode::SessionTimeout.value()
}

fn bad_request() -> Close {
    Close::voice(VoiceCloseCode::BadRequest, reason::BAD_REQUEST)
}

fn frame_too_large() -> Close {
    Close::voice(VoiceCloseCode::BadRequest, reason::FRAME_TOO_LARGE)
}

fn decode(state: VoiceSessionState, frame: Inbound) -> Result<(VoiceOpcode, Body), Close> {
    decode_negotiated(
        state,
        frame,
        VoiceQosNegotiation::Legacy,
        VoiceMigrateNegotiation::Legacy,
        false,
    )
}

fn screen_on_main(claims: &ConnectClaims, direct: bool) -> bool {
    direct
        && claims.grants.stream
        && claims.direct.is_some_and(|claim| {
            (claims.kind == SessionKind::Call && claim.pair_capable())
                || (claims.kind == SessionKind::Guild && claim.mesh_capable())
        })
}

fn decode_negotiated(
    state: VoiceSessionState,
    frame: Inbound,
    negotiation: VoiceQosNegotiation,
    migrate: VoiceMigrateNegotiation,
    direct: bool,
) -> Result<(VoiceOpcode, Body), Close> {
    if frame.len() > inbound_frame_bytes_max(&frame) {
        return Err(frame_too_large());
    }
    match frame {
        Inbound::Oversized => Err(frame_too_large()),
        Inbound::Closed(_) => unreachable!("a close frame ends the session before it is decoded"),
        Inbound::Text(text) => {
            let (op, d) = decode_text(&text)?;
            if op.requires_direct_negotiation() && !direct {
                return Err(Close::voice(
                    VoiceCloseCode::UnknownOpcode,
                    reason::UNKNOWN_OPCODE,
                ));
            }
            transition(
                op,
                state,
                VoiceOpcodeFrame::JsonText,
                negotiation,
                migrate,
                direct,
            )?;
            Ok((op, Body::Text(d)))
        }
        Inbound::Binary(bytes) => {
            if state != VoiceSessionState::Established {
                transition(
                    VoiceOpcode::NoRoute,
                    state,
                    VoiceOpcodeFrame::Binary,
                    negotiation,
                    migrate,
                    direct,
                )?;
                unreachable!("binary frames are illegal before the session is established");
            }
            let Some(&value) = bytes.first() else {
                return Err(Close::voice(
                    VoiceCloseCode::DecodeError,
                    reason::MALFORMED_BINARY_FRAME,
                ));
            };
            let op = VoiceOpcode::from_value(u32::from(value))
                .filter(|op| direct || !op.requires_direct_negotiation())
                .ok_or_else(|| Close::voice(VoiceCloseCode::UnknownOpcode, reason::NONE))?;
            transition(
                op,
                state,
                VoiceOpcodeFrame::Binary,
                negotiation,
                migrate,
                direct,
            )?;
            Ok((op, Body::Binary(bytes.slice(1..))))
        }
    }
}

fn inbound_frame_bytes_max(frame: &Inbound) -> usize {
    let opcode = |byte: Option<&u8>| byte.and_then(|&op| VoiceOpcode::from_value(u32::from(op)));
    match frame {
        Inbound::Binary(bytes) => {
            opcode(bytes.first()).map_or(payload::FRAME_BYTES_MAX, payload::frame_bytes_max)
        }
        Inbound::Text(_) | Inbound::Oversized | Inbound::Closed(_) => payload::FRAME_BYTES_MAX,
    }
}

fn transition(
    op: VoiceOpcode,
    state: VoiceSessionState,
    frame: VoiceOpcodeFrame,
    negotiation: VoiceQosNegotiation,
    migrate: VoiceMigrateNegotiation,
    direct: bool,
) -> Result<(), Close> {
    match op.inbound_transition_direct(state, frame, negotiation, migrate, direct) {
        VoiceTransitionDisposition::Legal => Ok(()),
        VoiceTransitionDisposition::Illegal { close_code, reason } => {
            Err(Close::voice(close_code, reason.wire_reason()))
        }
    }
}

fn decode_text(text: &str) -> Result<(VoiceOpcode, Value), Close> {
    let frame: Value = serde_json::from_str(text)
        .map_err(|_| Close::voice(VoiceCloseCode::DecodeError, reason::DECODE_ERROR))?;
    let malformed = || Close::voice(VoiceCloseCode::DecodeError, reason::MALFORMED_FRAME);
    let object = frame
        .as_object()
        .filter(|object| object.len() == 2)
        .ok_or_else(malformed)?;
    let (Some(op), Some(d)) = (object.get("op"), object.get("d")) else {
        return Err(malformed());
    };
    let op = op.as_u64().ok_or_else(malformed)?;
    let op = u32::try_from(op)
        .ok()
        .and_then(VoiceOpcode::from_value)
        .ok_or_else(|| Close::voice(VoiceCloseCode::UnknownOpcode, reason::UNKNOWN_OPCODE))?;
    if !payload::json_within_limits(d) {
        return Err(Close::voice(
            VoiceCloseCode::DecodeError,
            reason::DECODE_ERROR,
        ));
    }
    if op != VoiceOpcode::Resume
        && let Some(seq_ack) = d.get("seq_ack")
        && !seq_ack_valid(seq_ack)
    {
        return Err(malformed());
    }
    Ok((op, d.clone()))
}

fn seq_ack_valid(value: &Value) -> bool {
    value
        .as_i64()
        .is_some_and(|seq_ack| (-1..=i64::from(u16::MAX)).contains(&seq_ack))
}

fn heartbeat_nonce(d: &Value) -> Option<(u64, i32)> {
    let object = d.as_object().filter(|object| object.len() == 2)?;
    let t = object
        .get("t")?
        .as_u64()
        .filter(|t| *t <= JS_SAFE_INTEGER_MAX)?;
    let seq_ack = object
        .get("seq_ack")
        .filter(|value| seq_ack_valid(value))?
        .as_i64()
        .and_then(|seq_ack| i32::try_from(seq_ack).ok())?;
    Some((t, seq_ack))
}

enum Field<'a> {
    Missing,
    Invalid,
    Text(&'a str),
}

fn text_field<'a>(object: &'a Map<String, Value>, key: &str) -> Field<'a> {
    match object.get(key) {
        None => Field::Missing,
        Some(Value::String(text)) if text.is_empty() => Field::Missing,
        Some(Value::String(text)) => Field::Text(text),
        Some(_) => Field::Invalid,
    }
}

fn required<'a>(
    object: &'a Map<String, Value>,
    key: &str,
    missing: &str,
    invalid: &str,
) -> Result<&'a str, Close> {
    match text_field(object, key) {
        Field::Text(text) => Ok(text),
        Field::Missing => Err(Close::voice(VoiceCloseCode::DecodeError, missing)),
        Field::Invalid => Err(Close::voice(VoiceCloseCode::DecodeError, invalid)),
    }
}

pub fn canonical_snowflake(value: &str) -> bool {
    !value.is_empty()
        && value.len() <= 20
        && value.bytes().all(|byte| byte.is_ascii_digit())
        && !value.starts_with('0')
        && value.parse::<u64>().is_ok()
}

pub fn valid_connection_id(value: &str) -> bool {
    !value.is_empty()
        && value.len() <= SESSION_ID_BYTES_MAX
        && value
            .bytes()
            .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit() || byte == b'-')
}

pub fn invalid_identify_payload() -> Close {
    Close::voice(
        VoiceCloseCode::DecodeError,
        reason::INVALID_IDENTIFY_PAYLOAD,
    )
}

fn parse_identify(d: &Value, serves_moves: bool) -> Result<IdentifyRequest, Close> {
    let invalid_payload = invalid_identify_payload;
    let object = d
        .as_object()
        .filter(|object| {
            let fields = object.keys().map(String::as_str);
            if serves_moves {
                voice_identify_migrate_fields_valid(fields)
            } else {
                voice_identify_fields_valid(fields)
            }
        })
        .ok_or_else(invalid_payload)?;
    let token = token_field(object)?;
    let server_id = server_id_field(object)?;
    let user_id = required(
        object,
        "user_id",
        reason::MISSING_USER_ID,
        reason::INVALID_USER_ID,
    )?;
    let session_id = session_id_field(object)?;
    if !canonical_snowflake(user_id) {
        return Err(Close::voice(
            VoiceCloseCode::DecodeError,
            reason::INVALID_USER_ID,
        ));
    }
    let channel_id = channel_id_field(object)?;
    let video = match object.get("video") {
        None => false,
        Some(video) => video.as_bool().ok_or_else(invalid_payload)?,
    };
    let streams = match object.get("streams") {
        None => Vec::new(),
        Some(streams) => parse_offers(streams).ok_or_else(invalid_payload)?,
    };
    let max_dave_protocol_version = match object.get("max_dave_protocol_version") {
        None => 0,
        Some(version) => version.as_u64().ok_or_else(invalid_payload)?,
    };
    Ok(IdentifyRequest {
        server_id: server_id.to_owned(),
        channel_id: channel_id.to_owned(),
        user_id: user_id.to_owned(),
        session_id: session_id.to_owned(),
        token,
        video,
        streams,
        max_dave_protocol_version,
        engine: object.get(VOICE_IDENTIFY_ENGINE_FIELD).cloned(),
        early_media: match object.get(VOICE_IDENTIFY_EARLY_MEDIA_FIELD) {
            None => None,
            Some(value) => parse_early_media(value).ok_or_else(invalid_payload)?,
        },
        qos_limits: session_qos::parse_qos_limits(object.get(VOICE_IDENTIFY_QOS_LIMITS_FIELD))
            .ok_or_else(invalid_payload)?,
        features: match object.get(VOICE_IDENTIFY_FEATURES_FIELD) {
            None => VoiceSessionFeatures::default(),
            Some(value) => parse_features(value).ok_or_else(invalid_payload)?,
        },
        migrate: match object.get(VOICE_IDENTIFY_MIGRATE_FIELD) {
            None => None,
            Some(offered) => Some(
                offered
                    .as_u64()
                    .filter(|offered| *offered >= 1)
                    .ok_or_else(invalid_payload)?,
            ),
        },
        moving: match object.get(VOICE_IDENTIFY_MOVE_FIELD) {
            None => None,
            Some(value) => Some(IdentifyMove::from_value(value).map_err(|_| invalid_payload())?),
        },
    })
}

fn token_field(object: &Map<String, Value>) -> Result<String, Close> {
    match object.get("token") {
        Some(Value::String(token)) if !token.is_empty() && token.len() <= TOKEN_BYTES_MAX => {
            Ok(token.clone())
        }
        _ => Err(Close::voice(
            VoiceCloseCode::AuthenticationFailed,
            reason::MISSING_TOKEN,
        )),
    }
}

fn server_id_field(object: &Map<String, Value>) -> Result<&str, Close> {
    let server_id = required(
        object,
        "server_id",
        reason::MISSING_SERVER_ID,
        reason::INVALID_SERVER_ID,
    )?;
    if !canonical_snowflake(server_id) && voice_stream_key_channel(server_id).is_none() {
        return Err(Close::voice(
            VoiceCloseCode::DecodeError,
            reason::INVALID_SERVER_ID,
        ));
    }
    Ok(server_id)
}

fn session_id_field(object: &Map<String, Value>) -> Result<&str, Close> {
    let session_id = required(
        object,
        "session_id",
        reason::MISSING_SESSION_ID,
        reason::INVALID_SESSION_ID,
    )?;
    if !valid_connection_id(session_id) {
        return Err(Close::voice(
            VoiceCloseCode::DecodeError,
            reason::INVALID_SESSION_ID,
        ));
    }
    Ok(session_id)
}

fn channel_id_field(object: &Map<String, Value>) -> Result<&str, Close> {
    match text_field(object, "channel_id") {
        Field::Text(channel_id) if canonical_snowflake(channel_id) => Ok(channel_id),
        _ => Err(Close::voice(
            VoiceCloseCode::DecodeError,
            reason::INVALID_CHANNEL_ID,
        )),
    }
}

fn parse_features(value: &Value) -> Option<VoiceSessionFeatures> {
    let names = value.as_array()?;
    if names.len() > VOICE_IDENTIFY_FEATURES_MAX {
        return None;
    }
    let mut strings = Vec::with_capacity(names.len());
    for name in names {
        strings.push(name.as_str()?);
    }
    VoiceSessionFeatures::from_identify(strings)
}

fn same_assignment(
    ready: &Ready,
    imported: &fluxer_voice_protocol::link::snapshot::MediaAssignment,
) -> bool {
    let mut offered: Vec<(u32, u32)> = ready
        .streams
        .iter()
        .map(|stream| (stream.ssrc, stream.rtx_ssrc))
        .collect();
    let mut kept: Vec<(u32, u32)> = imported
        .video
        .iter()
        .filter(|layer| offered.iter().any(|(ssrc, _)| *ssrc == layer.ssrc))
        .map(|layer| (layer.ssrc, layer.rtx_ssrc))
        .collect();
    offered.sort_unstable();
    kept.sort_unstable();
    ready.ssrc == imported.audio_ssrc && offered == kept
}

fn parse_early_media(value: &Value) -> Option<Option<Zeroizing<EarlyMediaBinding>>> {
    let object = value.as_object()?;
    let version = object.get("v")?.as_u64()?;
    if version != u64::from(VOICE_EARLY_MEDIA_VERSION) {
        return Some(None);
    }
    if object.len() != 2 {
        return None;
    }
    let encoded = object.get("binding")?.as_str()?;
    let decoded = Zeroizing::new(STANDARD.decode(encoded).ok()?);
    let binding: EarlyMediaBinding = decoded.as_slice().try_into().ok()?;
    Some(Some(Zeroizing::new(binding)))
}

fn parse_resume(d: &Value) -> Result<ResumeRequest, Close> {
    let invalid = || Close::voice(VoiceCloseCode::DecodeError, reason::INVALID_RESUME_PAYLOAD);
    let object = d
        .as_object()
        .filter(|object| voice_resume_fields_valid(object.keys().map(String::as_str)))
        .ok_or_else(invalid)?;
    let token = token_field(object)?;
    let server_id = server_id_field(object)?;
    let session_id = session_id_field(object)?;
    let channel_id = channel_id_field(object)?;
    let seq_ack = match object.get(VOICE_RESUME_SEQ_ACK_FIELD) {
        None => -1,
        Some(value) => value
            .as_i64()
            .filter(|_| seq_ack_valid(value))
            .and_then(|seq_ack| i32::try_from(seq_ack).ok())
            .ok_or_else(invalid)?,
    };
    Ok(ResumeRequest {
        server_id: server_id.to_owned(),
        channel_id: channel_id.to_owned(),
        session_id: session_id.to_owned(),
        token,
        seq_ack,
    })
}

fn parse_offers(value: &Value) -> Option<Vec<StreamOffer>> {
    let entries = value
        .as_array()
        .filter(|entries| entries.len() <= STREAM_OFFERS_MAX)?;
    let offers = entries
        .iter()
        .map(parse_offer)
        .collect::<Option<Vec<StreamOffer>>>()?;
    media::offer_layers_valid(&offers).then_some(offers)
}

fn parse_offer(entry: &Value) -> Option<StreamOffer> {
    let object = entry.as_object()?;
    let source = VoiceMediaSource::from_offer_type(object.get("type")?.as_str()?)?;
    let rid = object
        .get("rid")?
        .as_str()
        .filter(|rid| !rid.is_empty() && rid.len() <= VOICE_RTP_RID_BYTES_MAX)?;
    let quality = match object.get("quality") {
        None => 0,
        Some(quality) => quality.as_u64().filter(|quality| *quality <= 100)?,
    };
    let active = match object.get("active") {
        None => false,
        Some(active) => active.as_bool()?,
    };
    let max_bitrate = match object.get("max_bitrate") {
        None => OFFER_BITRATE_MAX,
        Some(bitrate) => bitrate
            .as_u64()
            .filter(|bitrate| (1..=OFFER_BITRATE_MAX).contains(bitrate))?,
    };
    let max_framerate = match object.get("max_framerate") {
        None => crate::limits::framerate_max(source),
        Some(framerate) => {
            u32::try_from(framerate.as_u64().filter(|framerate| *framerate >= 1)?).ok()?
        }
    };
    if let Some(resolution) = object.get("max_resolution") {
        resolution.as_object()?;
    }
    Some(StreamOffer {
        source,
        rid: rid.to_owned(),
        quality: u8::try_from(quality).ok()?,
        active,
        max_bitrate,
        max_framerate,
    })
}

fn claimed_protection(claims: &ConnectClaims) -> Option<MediaProtection> {
    match StageFacts::from_metadata(&claims.metadata, &claims.room) {
        Ok(facts) => Some(facts.media_protection()),
        Err(StageFactsError::Malformed(_)) => Some(MediaProtection::Dave),
        Err(_) => None,
    }
}

fn claims_match(claims: &ConnectClaims, request: &IdentifyRequest) -> bool {
    claims_route(
        claims,
        &request.server_id,
        &request.channel_id,
        &request.user_id,
        &request.session_id,
    )
}

fn claims_route(
    claims: &ConnectClaims,
    server_id: &str,
    channel_id: &str,
    user_id: &str,
    session_id: &str,
) -> bool {
    claims.uid == user_id
        && claims.cid == channel_id
        && claims.entity_key == server_id
        && claims_kind_route(claims, server_id)
        && claims.conn == session_id
        && claims.uid.parse::<u64>().is_ok_and(|user_id| {
            RosterKey {
                user_id,
                connection_id: claims.conn.clone(),
            }
            .identity()
                == claims.sub
        })
}

fn claims_kind_route(claims: &ConnectClaims, server_id: &str) -> bool {
    let room = RoomId(claims.room.clone());
    match claims.kind {
        SessionKind::Stream => {
            room.is_stream()
                && room.channel_id().is_some()
                && voice_stream_key_channel(server_id) == Some(claims.cid.as_str())
        }
        SessionKind::Guild | SessionKind::Call => {
            !room.is_stream() && canonical_snowflake(server_id)
        }
    }
}

fn media_close(refusal: MediaRefusal) -> Close {
    let (code, reason) = refusal.close();
    Close::new(code, reason)
}

struct SelectEndpoint {
    mode: String,
    codecs: Vec<payload::Codec>,
}

fn parse_select(d: &Value) -> Result<SelectEndpoint, Close> {
    let invalid = || {
        Close::voice(
            VoiceCloseCode::DecodeError,
            reason::INVALID_SELECT_PROTOCOL_PAYLOAD,
        )
    };
    let object = d.as_object().ok_or_else(invalid)?;
    let protocol = object
        .get("protocol")
        .and_then(Value::as_str)
        .ok_or_else(invalid)?;
    if protocol != "quic" {
        return Err(Close::voice(VoiceCloseCode::UnknownProtocol, reason::NONE));
    }
    if !voice_select_protocol_fields_valid(object.keys().map(String::as_str)) {
        return Err(invalid());
    }
    let codecs = match object.get("codecs") {
        None => vec![payload::default_opus()],
        Some(_) => payload::parse_codecs(object).ok_or_else(invalid)?,
    };
    let data = object
        .get("data")
        .and_then(Value::as_object)
        .ok_or_else(invalid)?;
    data.get("address")
        .and_then(Value::as_str)
        .filter(|address| !address.is_empty() && address.len() <= SELECT_ADDRESS_BYTES_MAX)
        .ok_or_else(invalid)?;
    data.get("port")
        .and_then(Value::as_u64)
        .and_then(|port| u16::try_from(port).ok())
        .filter(|port| *port >= 1)
        .ok_or_else(invalid)?;
    let mode = data
        .get("mode")
        .and_then(Value::as_str)
        .filter(|mode| !mode.is_empty() && mode.len() <= SELECT_MODE_BYTES_MAX)
        .ok_or_else(invalid)?;
    Ok(SelectEndpoint {
        mode: mode.to_owned(),
        codecs,
    })
}

fn join_outcome(result: &Result<(), End>) -> JoinOutcome {
    match result {
        Ok(()) => JoinOutcome::Ok,
        Err(End::TransportEnded | End::Replaced) => JoinOutcome::Abandoned,
        Err(End::Closed(close)) if client_left(close.code) => JoinOutcome::Abandoned,
        Err(End::Closed(close)) => JoinOutcome::closed(close),
    }
}

pub(crate) fn attach_error(error: ChannelError) -> Close {
    match error {
        ChannelError::RoomFull => {
            Close::voice(VoiceCloseCode::SessionNoLongerValid, reason::ROOM_FULL)
        }
        ChannelError::StaleOwner => {
            Close::voice(VoiceCloseCode::SessionNoLongerValid, reason::NONE)
        }
        ChannelError::Busy => Close::voice(VoiceCloseCode::VoiceServerCrashed, reason::NONE),
        ChannelError::Closed => Close::new(SERVER_CRASHED, reason::SERVER_UNAVAILABLE),
        ChannelError::NotResumable => {
            Close::voice(VoiceCloseCode::SessionNoLongerValid, reason::NONE)
        }
        ChannelError::Removed => Close::voice(VoiceCloseCode::Disconnected, reason::NONE),
        ChannelError::MediaAdmissionFailed => Close::voice(
            VoiceCloseCode::VoiceServerCrashed,
            reason::MEDIA_ADMISSION_FAILED,
        ),
        ChannelError::RoomKindMismatch => {
            Close::voice(VoiceCloseCode::RoomKindMismatch, reason::NONE)
        }
        ChannelError::StageFacts => {
            Close::voice(VoiceCloseCode::AuthenticationFailed, reason::NONE)
        }
        ChannelError::DirectMode => Close::voice(VoiceCloseCode::BadRequest, reason::BAD_REQUEST),
        ChannelError::DirectUnavailable => {
            Close::voice(VoiceCloseCode::Disconnected, reason::DIRECT_UNAVAILABLE)
        }
    }
}

fn resume_qos_command(
    key: RosterKey,
    claims: &ConnectClaims,
    reply: oneshot::Sender<VoiceQosNegotiation>,
) -> QosCommand {
    QosCommand::Resumed {
        key,
        claim: session_qos::claim(claims).map(Box::new),
        reply,
    }
}

fn session_class(claims: &ConnectClaims) -> QosClass {
    QosClass::clamped(
        session_qos::claim(claims).map_or(QosClass::STANDARD.get(), |claim| claim.c.value()),
    )
}

fn admit_move_status(window: &mut (Instant, u32), state: MoveStatusState, now: Instant) -> bool {
    let (since, seen) = window;
    if now.saturating_duration_since(*since) >= Duration::from_secs(1) {
        *since = now;
        *seen = 0;
    }
    *seen = seen.saturating_add(1);
    *seen <= VOICE_MOVE_STATUS_PER_SECOND_MAX
        || matches!(
            state,
            MoveStatusState::Aligned
                | MoveStatusState::Switched
                | MoveStatusState::Cut
                | MoveStatusState::Failed
        )
}
