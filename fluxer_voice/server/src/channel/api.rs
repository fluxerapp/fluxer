// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use std::time::Duration;

use fluxer_voice_protocol::link::room::PeerRemoval;
use fluxer_voice_protocol::signalling::{
    VOICE_CONNECT_TOKEN_BYTES, VOICE_STREAM_ROOM_PREFIX, VoiceCloseCode, VoiceMediaSource,
    voice_stream_media_session_id,
};
use fluxer_voice_protocol::stage::{MediaProtection, RoomKind, StageFacts};
use tokio::sync::{OwnedSemaphorePermit, Semaphore, mpsc, oneshot};
use tokio::time::Instant;

use crate::channel::media::{MediaAssignment, MediaRefusal, SpeakingReport, VideoDeclaration};
use crate::channel::permissions::{GrantUpdate, MediaGrant};
use crate::channel::qos::{AttachQos, QosCommand};
use crate::channel::sink_wants::SinkWantsUpdate;
use crate::channel::stage::{StageCensus, StageCounts};
use crate::control::events::{LeaveReason, Participant};
use crate::control::pending::ControlVersions;
use crate::control::revocation::authorized_through;
use crate::dave::session::{Admission, DaveControl, DaveCredit, DaveReservation};
use crate::metrics::QosMetrics;
use crate::qos::strikes::StrikeSource;
use crate::sfu::control::proto::{AssignedStream, OfferedStream, PinnedSsrcs};
use crate::signalling::api::SessionHandle;
use crate::signalling::payload::Codec;
use crate::signalling::ready::QuicTlsAuthentication;
use crate::signalling::resume::Buffered;

pub const MEDIA_COMMAND_TIMEOUT: Duration = Duration::from_millis(5_000);
pub const LIFECYCLE_SENDERS_MAX: usize = 1;

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct RoomId(pub String);

impl RoomId {
    pub fn is_stream(&self) -> bool {
        self.0.starts_with(VOICE_STREAM_ROOM_PREFIX)
    }

    pub fn channel_id(&self) -> Option<u64> {
        if self.is_stream() {
            return voice_stream_media_session_id(&self.0);
        }
        let (_, channel) = self.0.rsplit_once("channel_")?;
        if channel.is_empty()
            || channel.starts_with('0')
            || !channel.bytes().all(|b| b.is_ascii_digit())
        {
            return None;
        }
        channel.parse().ok()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct RosterKey {
    pub user_id: u64,
    pub connection_id: String,
}

impl RosterKey {
    pub fn identity(&self) -> String {
        format!("user_{}_{}", self.user_id, self.connection_id)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct OwnerToken(pub u64);

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct MediaPermissions {
    pub publish_mic: bool,
    pub publish_camera: bool,
    pub publish_screen: bool,
    pub receive: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RosterEntry {
    pub key: RosterKey,
    pub owner: OwnerToken,
    pub generation: u64,
    pub grant: MediaGrant,
    pub permissions_generation: u64,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct AttachMedia {
    pub assignment: MediaAssignment,
    pub video: bool,
    pub codecs: Vec<Codec>,
    pub qos: Option<Box<AttachQos>>,
    pub audio_dtx: bool,
    pub platform: u64,
    pub direct: Option<crate::auth::DirectClaim>,
    pub direct_negotiated: bool,
    pub screen_main: bool,
    pub video_source: bool,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct TokenRef {
    pub rejoin_size: Option<u16>,
    pub jti: String,
    pub iat: u64,
    pub authorized_us: u64,
    pub exp: u64,
    pub move_seed: Option<fluxer_voice_protocol::migrate::claim::MoveProofSeed>,
    pub migrate: Option<u16>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct MediaReservation {
    pub key: RosterKey,
    pub owner: OwnerToken,
    pub jti: String,
    pub authorized_us: u64,
    pub streams: Vec<OfferedStream>,
    pub pinned: Option<Box<PinnedSsrcs>>,
    pub direct_mesh: Option<u32>,
    pub direct_relay_only: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ReservedMedia {
    pub generation: u64,
    pub ssrc: u32,
    pub connect_token: [u8; VOICE_CONNECT_TOKEN_BYTES],
    pub streams: Vec<AssignedStream>,
    pub tls: QuicTlsAuthentication,
    pub moved: Option<fluxer_voice_protocol::migrate::wire::ReadyMove>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AttachArrival {
    pub move_id: Arc<str>,
    pub attachment: u64,
    pub provisional: bool,
    pub video_codec: Option<String>,
    pub screen_video_codec: Option<String>,
    pub strikes: Vec<fluxer_voice_protocol::link::snapshot::StrikeEntry>,
}

#[derive(Debug)]
pub struct AttachRequest {
    pub key: RosterKey,
    pub generation: u64,
    pub session: SessionHandle,
    pub grant: MediaGrant,
    pub media: AttachMedia,
    pub token: TokenRef,
    pub metadata: String,
    pub arrival: Option<Box<AttachArrival>>,
}

#[derive(Debug)]
pub enum ParticipantsReply {
    Listed(oneshot::Sender<Vec<Participant>>),
    Counted(oneshot::Sender<usize>),
}

pub const REMOVE_MOVED_CAPABILITY: &str = "remove.moved.v1";

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RemovalCause {
    Removed,
    Moved,
    SessionExpired,
}

impl RemovalCause {
    pub fn from_reason(reason: &str) -> Self {
        match reason {
            "moved" => Self::Moved,
            crate::signalling::session::reason::SESSION_EXPIRED => Self::SessionExpired,
            _ => Self::Removed,
        }
    }

    pub fn close_code(self) -> VoiceCloseCode {
        match self {
            Self::Removed | Self::SessionExpired => VoiceCloseCode::Disconnected,
            Self::Moved => VoiceCloseCode::VoiceSessionMoved,
        }
    }

    pub fn close_reason(self) -> &'static str {
        match self {
            Self::Removed | Self::Moved => crate::signalling::session::reason::NONE,
            Self::SessionExpired => crate::signalling::session::reason::SESSION_EXPIRED,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RemovalScope {
    Token(String),
    AuthorizedThrough(u64),
}

impl RemovalScope {
    pub fn every() -> Self {
        Self::AuthorizedThrough(u64::MAX)
    }

    pub fn covers(&self, jti: &str, authorized_us: u64) -> bool {
        match self {
            Self::Token(bound) => bound == jti,
            Self::AuthorizedThrough(cut_us) => authorized_through(authorized_us, *cut_us),
        }
    }

    pub fn covers_any(&self, jtis: &[String], authorized_us: u64) -> bool {
        match self {
            Self::Token(bound) => jtis.iter().any(|held| held == bound),
            Self::AuthorizedThrough(cut_us) => authorized_through(authorized_us, *cut_us),
        }
    }

    pub fn token(&self) -> Option<&str> {
        match self {
            Self::Token(jti) => Some(jti),
            Self::AuthorizedThrough(_) => None,
        }
    }

    pub fn kept(removal: Option<PeerRemoval>) -> Self {
        match removal {
            Some(PeerRemoval::Token(jti)) => Self::Token(jti),
            Some(PeerRemoval::AuthorizedThrough(cut_us)) => Self::AuthorizedThrough(cut_us),
            None => Self::every(),
        }
    }

    pub fn wire(&self) -> PeerRemoval {
        match self {
            Self::Token(jti) => PeerRemoval::Token(jti.clone()),
            Self::AuthorizedThrough(cut_us) => PeerRemoval::AuthorizedThrough(*cut_us),
        }
    }
}

#[derive(Debug)]
pub enum ChannelCommand {
    Reserve {
        request: MediaReservation,
        reply: oneshot::Sender<Result<ReservedMedia, ChannelError>>,
    },
    Attach {
        request: AttachRequest,
        reply: oneshot::Sender<Result<RosterEntry, ChannelError>>,
    },
    Detach {
        key: RosterKey,
        owner: OwnerToken,
        reason: LeaveReason,
    },
    UpdateParticipant {
        user_id: u64,
        connection_id: Option<String>,
        update: GrantUpdate,
        versions: ControlVersions,
        reply: oneshot::Sender<usize>,
    },
    RemoveParticipant {
        key: RosterKey,
        scope: RemovalScope,
        cause: RemovalCause,
        reply: oneshot::Sender<bool>,
    },
    Evict {
        key: RosterKey,
        reply: oneshot::Sender<bool>,
    },
    Participants {
        reply: ParticipantsReply,
    },
    Speaking {
        key: RosterKey,
        owner: OwnerToken,
        report: SpeakingReport,
        reply: oneshot::Sender<Result<(), MediaRefusal>>,
    },
    Video {
        key: RosterKey,
        owner: OwnerToken,
        declaration: VideoDeclaration,
        reply: oneshot::Sender<Result<(), MediaRefusal>>,
    },
    Codecs {
        key: RosterKey,
        owner: OwnerToken,
        codecs: Vec<Codec>,
        reply: oneshot::Sender<Result<(), MediaRefusal>>,
    },
    SinkWants {
        key: RosterKey,
        owner: OwnerToken,
        update: SinkWantsUpdate,
        reply: oneshot::Sender<Result<(), MediaRefusal>>,
    },
    SettleAttach {
        key: RosterKey,
        owner: OwnerToken,
        reply: oneshot::Sender<Result<AttachSettlement, ChannelError>>,
    },
    Suspend {
        key: RosterKey,
        owner: OwnerToken,
        heard_at: Instant,
    },
    Resume {
        key: RosterKey,
        jti: String,
        session: SessionHandle,
        seq_ack: i32,
        reply: oneshot::Sender<Result<Resumed, ChannelError>>,
    },
    Ack {
        key: RosterKey,
        owner: OwnerToken,
        seq_ack: i32,
    },
    MediaConnected {
        key: RosterKey,
        generation: u64,
    },
    Dave {
        key: RosterKey,
        owner: OwnerToken,
        control: DaveControl,
        credit: DaveReservation,
    },
    ForceRemove {
        key: RosterKey,
        generation: u64,
        reply: oneshot::Sender<Result<(), ChannelError>>,
    },
    MediaRemove {
        key: RosterKey,
        generation: u64,
        cause: MediaRemoval,
    },
    PublisherLayerWants {
        key: RosterKey,
        generation: u64,
        source: VoiceMediaSource,
        layers_active: bool,
    },
    MediaSinkState {
        key: RosterKey,
        generation: u64,
        sinks: Vec<crate::sfu::control::proto::SinkStateWire>,
    },
    Qos(QosCommand),
    Direct {
        key: RosterKey,
        owner: OwnerToken,
        message: crate::channel::direct::DirectInbound,
    },
    DirectControl(crate::channel::direct::DirectControl),
    Migrate(crate::channel::migrate::MigRoomCommand),
    Span(crate::channel::span::SpanCommand),
    Move(crate::channel::moving::MoveCommand),
    Stage(crate::channel::stage::StageCommand),
    Terminate {
        reply: oneshot::Sender<()>,
    },
    Shutdown {
        reply: oneshot::Sender<()>,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MediaRemoval {
    IngressAbuse,
    ListenOnlyPublish(StrikeSource),
    MediaDisconnected,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Resumed {
    pub entry: RosterEntry,
    pub frames: Vec<Buffered>,
    pub video_codec: String,
    pub media_connected: bool,
    pub migrate: Option<u16>,
    pub direct: bool,
    pub screen_main: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AttachSettlement {
    pub video_codec: String,
    pub screen_video_codec: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ChannelEvent {
    Attached(RosterEntry),
    Detached {
        key: RosterKey,
        reason: LeaveReason,
    },
    PermissionsChanged {
        key: RosterKey,
        permissions: MediaPermissions,
        permissions_generation: u64,
    },
    Closed,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
pub enum ChannelError {
    #[error("room is full")]
    RoomFull,
    #[error("roster entry is owned by another session")]
    StaleOwner,
    #[error("channel mailbox is full")]
    Busy,
    #[error("channel is closed")]
    Closed,
    #[error("the session cannot be resumed")]
    NotResumable,
    #[error("the token was removed by the control plane")]
    Removed,
    #[error("the media plane refused the session")]
    MediaAdmissionFailed,
    #[error("the claim sets a room kind the room was not pinned to")]
    RoomKindMismatch,
    #[error("the claim contains stage facts that do not fit it")]
    StageFacts,
    #[error("the claim asks for a direct mode the room was not created with")]
    DirectMode,
    #[error("direct calls are turned off for this mesh room")]
    DirectUnavailable,
}

#[derive(Debug)]
struct Lifecycle {
    overflow: Mutex<VecDeque<ChannelCommand>>,
    senders: Arc<Semaphore>,
}

impl Default for Lifecycle {
    fn default() -> Self {
        Self {
            overflow: Mutex::default(),
            senders: Arc::new(Semaphore::new(LIFECYCLE_SENDERS_MAX)),
        }
    }
}

impl Lifecycle {
    fn overflow(&self) -> MutexGuard<'_, VecDeque<ChannelCommand>> {
        self.overflow.lock().unwrap_or_else(PoisonError::into_inner)
    }

    async fn drain(
        self: Arc<Self>,
        commands: mpsc::Sender<ChannelCommand>,
        permit: OwnedSemaphorePermit,
    ) {
        loop {
            {
                let overflow = self.overflow();
                if overflow.is_empty() {
                    drop(permit);
                    return;
                }
            }
            let Ok(slot) = commands.reserve().await else {
                let mut overflow = self.overflow();
                overflow.clear();
                drop(permit);
                return;
            };
            let mut overflow = self.overflow();
            let command = overflow
                .pop_front()
                .expect("only the lifecycle sender takes from the overflow");
            slot.send(command);
        }
    }
}

#[derive(Clone, Debug)]
pub struct ChannelHandle {
    room: RoomId,
    kind: RoomKind,
    census: Arc<StageCensus>,
    commands: mpsc::Sender<ChannelCommand>,
    dave_credit: Arc<DaveCredit>,
    lifecycle: Arc<Lifecycle>,
}

impl ChannelHandle {
    pub fn hosted(
        room: RoomId,
        kind: RoomKind,
        census: Arc<StageCensus>,
        commands: mpsc::Sender<ChannelCommand>,
        dave_credit: Arc<DaveCredit>,
    ) -> Self {
        Self {
            room,
            kind,
            census,
            commands,
            dave_credit,
            lifecycle: Arc::default(),
        }
    }

    pub fn room(&self) -> &RoomId {
        &self.room
    }

    pub fn kind(&self) -> RoomKind {
        self.kind
    }

    pub fn protection(&self) -> MediaProtection {
        self.kind.media_protection()
    }

    pub fn admits(&self, facts: StageFacts) -> Result<(), ChannelError> {
        self.kind.admits(facts).map_err(|mismatch| {
            tracing::info!(
                event = "voice_room_kind_mismatch",
                room = self.room.0.as_str(),
                pinned = mismatch.pinned.wire_value(),
                claim = mismatch.claim.wire_value(),
                "voice claim sets a room kind the room was not pinned to"
            );
            ChannelError::RoomKindMismatch
        })
    }

    pub fn stage_counts(&self) -> Option<StageCounts> {
        (self.kind == RoomKind::Stage).then(|| self.census.counts())
    }

    pub fn is_closed(&self) -> bool {
        self.commands.is_closed()
    }

    pub fn same_room_task(&self, other: &Self) -> bool {
        self.commands.same_channel(&other.commands)
    }

    pub fn try_send(&self, command: ChannelCommand) -> Result<(), ChannelError> {
        self.commands
            .try_send(command)
            .map_err(|error| match error {
                mpsc::error::TrySendError::Full(_) => ChannelError::Busy,
                mpsc::error::TrySendError::Closed(_) => ChannelError::Closed,
            })
    }

    pub fn post(&self, command: ChannelCommand) {
        let mut overflow = self.lifecycle.overflow();
        if overflow.is_empty() {
            match self.commands.try_send(command) {
                Ok(()) | Err(mpsc::error::TrySendError::Closed(_)) => return,
                Err(mpsc::error::TrySendError::Full(command)) => overflow.push_back(command),
            }
        } else {
            overflow.push_back(command);
        }
        let Ok(permit) = self.lifecycle.senders.clone().try_acquire_owned() else {
            return;
        };
        drop(overflow);
        tokio::spawn(self.lifecycle.clone().drain(self.commands.clone(), permit));
    }

    pub fn try_post(&self, command: ChannelCommand, kind: &'static str, metrics: &QosMetrics) {
        if let Err(mpsc::error::TrySendError::Full(_)) = self.commands.try_send(command) {
            metrics.telemetry_drop(kind, "room_busy");
        }
    }

    pub fn detach(&self, key: RosterKey, owner: OwnerToken, reason: LeaveReason) {
        self.post(ChannelCommand::Detach { key, owner, reason });
    }

    pub fn suspend(&self, key: RosterKey, owner: OwnerToken, heard_at: Instant) {
        self.post(ChannelCommand::Suspend {
            key,
            owner,
            heard_at,
        });
    }

    pub fn ack(&self, key: RosterKey, owner: OwnerToken, seq_ack: i32) -> Result<(), ChannelError> {
        match self.try_send(ChannelCommand::Ack {
            key,
            owner,
            seq_ack,
        }) {
            Err(ChannelError::Closed) => Err(ChannelError::Closed),
            _ => Ok(()),
        }
    }

    pub fn dave(
        &self,
        key: RosterKey,
        owner: OwnerToken,
        control: DaveControl,
        wire_bytes: usize,
    ) -> Result<(), ChannelError> {
        let commit = matches!(control, DaveControl::CommitWelcome(_));
        let credit = match self.dave_credit.admit(&key, owner, wire_bytes, commit) {
            Admission::Reserved(credit) => credit,
            Admission::DroppedCommit => return Ok(()),
            Admission::Refused => return Err(ChannelError::Busy),
        };
        self.try_send(ChannelCommand::Dave {
            key,
            owner,
            control,
            credit,
        })
    }

    pub fn direct(
        &self,
        key: RosterKey,
        owner: OwnerToken,
        message: crate::channel::direct::DirectInbound,
    ) -> Result<(), ChannelError> {
        self.try_send(ChannelCommand::Direct {
            key,
            owner,
            message,
        })
    }

    pub async fn resume(
        &self,
        key: RosterKey,
        jti: String,
        session: SessionHandle,
        seq_ack: i32,
    ) -> Result<Resumed, ChannelError> {
        let (reply, response) = oneshot::channel();
        self.try_send(ChannelCommand::Resume {
            key,
            jti,
            session,
            seq_ack,
            reply,
        })?;
        response.await.unwrap_or(Err(ChannelError::Closed))
    }

    pub async fn speaking(
        &self,
        key: RosterKey,
        owner: OwnerToken,
        report: SpeakingReport,
    ) -> Result<(), MediaRefusal> {
        self.media_call(|reply| ChannelCommand::Speaking {
            key,
            owner,
            report,
            reply,
        })
        .await
    }

    pub async fn video(
        &self,
        key: RosterKey,
        owner: OwnerToken,
        declaration: VideoDeclaration,
    ) -> Result<(), MediaRefusal> {
        self.media_call(|reply| ChannelCommand::Video {
            key,
            owner,
            declaration,
            reply,
        })
        .await
    }

    pub async fn codecs(
        &self,
        key: RosterKey,
        owner: OwnerToken,
        codecs: Vec<Codec>,
    ) -> Result<(), MediaRefusal> {
        self.media_call(|reply| ChannelCommand::Codecs {
            key,
            owner,
            codecs,
            reply,
        })
        .await
    }

    pub async fn call<T>(
        &self,
        command: impl FnOnce(oneshot::Sender<T>) -> ChannelCommand,
        timeout: Duration,
    ) -> Result<T, ChannelError> {
        let (reply, response) = oneshot::channel();
        let call = async {
            self.commands
                .send(command(reply))
                .await
                .map_err(|_| ChannelError::Closed)?;
            response.await.map_err(|_| ChannelError::Closed)
        };
        tokio::time::timeout(timeout, call)
            .await
            .unwrap_or(Err(ChannelError::Busy))
    }

    pub async fn sink_wants(
        &self,
        key: RosterKey,
        owner: OwnerToken,
        update: SinkWantsUpdate,
    ) -> Result<(), MediaRefusal> {
        self.media_call(|reply| ChannelCommand::SinkWants {
            key,
            owner,
            update,
            reply,
        })
        .await
    }

    async fn media_call(
        &self,
        command: impl FnOnce(oneshot::Sender<Result<(), MediaRefusal>>) -> ChannelCommand,
    ) -> Result<(), MediaRefusal> {
        let (reply, response) = oneshot::channel();
        let call = async {
            self.commands
                .send(command(reply))
                .await
                .map_err(|_| MediaRefusal::Unavailable)?;
            response.await.unwrap_or(Err(MediaRefusal::Unavailable))
        };
        tokio::time::timeout(MEDIA_COMMAND_TIMEOUT, call)
            .await
            .unwrap_or(Err(MediaRefusal::Busy))
    }

    pub async fn reserve(&self, request: MediaReservation) -> Result<ReservedMedia, ChannelError> {
        let (reply, response) = oneshot::channel();
        self.try_send(ChannelCommand::Reserve { request, reply })?;
        response.await.unwrap_or(Err(ChannelError::Closed))
    }

    pub async fn attach(&self, request: AttachRequest) -> Result<RosterEntry, ChannelError> {
        let (reply, response) = oneshot::channel();
        self.try_send(ChannelCommand::Attach { request, reply })?;
        response.await.unwrap_or(Err(ChannelError::Closed))
    }

    pub async fn settle_attach(
        &self,
        key: RosterKey,
        owner: OwnerToken,
    ) -> Result<AttachSettlement, ChannelError> {
        let (reply, response) = oneshot::channel();
        self.try_send(ChannelCommand::SettleAttach { key, owner, reply })?;
        response.await.unwrap_or(Err(ChannelError::Closed))
    }
}
