// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap, VecDeque};
use std::future::Future;
use std::pin::Pin;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Weak};
use std::time::Duration;

use fluxer_voice_dave::server::peers::dave_peer;
use fluxer_voice_dave::server::{
    DaveFault, DaveFrame, DaveInput, DaveOutput, DaveTimer, INITIAL_TRANSITION_ID, Payload,
    TRANSITION_READY_TIMEOUT,
};
use fluxer_voice_protocol::signalling::{VoiceCloseCode, VoiceOpcode};
use serde_json::Value;
use tokio::sync::{mpsc, watch};
use tokio::time::{Instant, sleep_until};

use crate::channel::api::{ChannelCommand, OwnerToken, ParticipantsReply, RoomId, RosterKey};
use crate::channel::attach::{PendingAttach, Reservation, WaitingAdmission};
use crate::channel::codec::{CodecRecompute, CodecWindow};
use crate::channel::fanout::RoomFanout;
use crate::channel::media::main_screen_frame;
use crate::channel::peer::PendingLoss;
use crate::channel::qos::RoomQos;
use crate::channel::registry::Registry;
use crate::channel::roster::{
    Peer, RoomLimits, Roster, TimerId, client_disconnect, client_flags, client_platform,
    clients_connect,
};
use crate::channel::sink_wants::SinkWants;
use crate::channel::stage::RoomMode;
use crate::control::events::NodeEvent;
use crate::control::pending::ControlTables;
use crate::dave::host::{DaveHost, peer_key, peer_view, roster_key};
use crate::dave::metrics::DaveTotals;
use crate::dave::pacing::{Chunk, CommitPacing, HeldLeave};
use crate::dave::session::{self, DaveControl};
use crate::limits::IngressBudget;
use crate::qos::NodeQos;
use crate::sfu::api::{Outbound, Request, Sfu, SfuCallError};
use crate::signalling::api::{Revocation, SessionMessage};
use crate::signalling::metrics::SignallingMetrics;
use crate::signalling::resume::{Deferral, Delivered, EncodeError, ReplayAccounting, ServerFrame};
use crate::signalling::session::{SERVER_CRASHED, reason};

pub const ROOM_COMMANDS_RESERVE: usize = 1_024;

pub const fn room_commands_max(room_connections: usize) -> usize {
    session::queued_items_max(room_connections).saturating_add(ROOM_COMMANDS_RESERVE)
}
pub const MEDIA_MUTATION_DEADLINE: Duration = Duration::from_millis(500);
pub const ATTACH_MEDIA_DEADLINE: Duration = Duration::from_millis(1_000);
pub const IDLE_START_TIMEOUT: Duration = Duration::from_millis(8_000);

pub type MediaCall<'a> = Pin<Box<dyn Future<Output = Result<Outbound, SfuCallError>> + Send + 'a>>;

pub trait MediaPlane: Send + Sync {
    fn call(&self, request: Request, deadline: Instant) -> MediaCall<'_>;
}

impl MediaPlane for Sfu {
    fn call(&self, request: Request, deadline: Instant) -> MediaCall<'_> {
        Box::pin(Sfu::call(self, request, deadline))
    }
}

#[derive(Clone)]
pub struct RoomDeps {
    pub media: Arc<dyn MediaPlane>,
    pub limits: RoomLimits,
    pub events: mpsc::UnboundedSender<NodeEvent>,
    pub generations: Arc<AtomicU64>,
    pub control: Arc<ControlTables>,
    pub metrics: Arc<SignallingMetrics>,
    pub dave_metrics: Arc<DaveTotals>,
    pub ingress: Arc<IngressBudget>,
    pub qos: Arc<NodeQos>,
    pub direct: Arc<crate::config::DirectConfig>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StopCause {
    Empty,
    Idle,
    Terminated,
    RemovalRetryExhausted,
    DaveFault,
    Retired,
    Drained,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum TimerKind {
    IdleStart,
    AttachConfirmation,
    Grace(RosterKey),
    BootstrapContinue(RosterKey),
    RemovalRetry(RosterKey),
    CodecWindow,
    CodecRecompute,
    BackupStop(RosterKey),
    PrimaryHold(RosterKey),
    BackupCheck(RosterKey),
    Reservation(RosterKey),
    CameraHold(RosterKey),
    SinkRetry,
    QosTick,
    QosStep,
    Dave {
        timer: DaveTimer,
        generation: u64,
    },
    CommitPacing,
    Direct {
        generation: u32,
        kind: super::direct::DirectTimer,
    },
}

#[derive(Debug, Default)]
pub(super) struct Timers {
    next_id: u64,
    pub(super) armed: BTreeMap<(Instant, u64), TimerKind>,
    deadlines: HashMap<u64, Instant>,
}

impl Timers {
    pub(super) fn arm(&mut self, at: Instant, kind: TimerKind) -> TimerId {
        self.next_id += 1;
        let id = self.next_id;
        self.armed.insert((at, id), kind);
        self.deadlines.insert(id, at);
        TimerId(id)
    }

    pub(super) fn cancel(&mut self, timer: Option<TimerId>) {
        if let Some(TimerId(id)) = timer
            && let Some(at) = self.deadlines.remove(&id)
        {
            self.armed.remove(&(at, id));
        }
    }

    pub(super) fn next_deadline(&self) -> Option<Instant> {
        self.armed.keys().next().map(|(at, _)| *at)
    }

    pub(super) fn pop_due(&mut self, now: Instant) -> Option<(TimerId, TimerKind)> {
        let (&(at, id), _) = self.armed.iter().next()?;
        if at > now {
            return None;
        }
        let kind = self
            .armed
            .remove(&(at, id))
            .expect("the first timer exists");
        self.deadlines.remove(&id);
        Some((TimerId(id), kind))
    }

    pub(super) fn clear(&mut self) {
        self.armed.clear();
        self.deadlines.clear();
    }

    pub(super) fn deadline_of(&self, TimerId(id): TimerId) -> Option<Instant> {
        self.deadlines.get(&id).copied()
    }
}

pub struct Room {
    pub(super) id: RoomId,
    pub(super) channel_id: u64,
    pub(super) incarnation: u64,
    pub(super) deps: RoomDeps,
    pub(super) roster: Roster,
    pub(super) pending: Option<PendingAttach>,
    pub(super) admissions: VecDeque<WaitingAdmission>,
    pub(super) reservations: BTreeMap<RosterKey, Reservation>,
    pub(super) fanout: RoomFanout,
    pub(super) fanout_active: Option<u64>,
    pub(super) fanout_backlog: std::collections::VecDeque<super::fanout::Backlogged>,
    pub(super) timers: Timers,
    pub(super) dave: DaveHost,
    pub(super) sink: SinkWants,
    pub(super) codec_window: CodecWindow,
    pub(super) codec_recompute: Option<CodecRecompute>,
    pub(super) media_open: bool,
    pub(super) media_mesh: bool,
    pub(super) media_requested: bool,
    pub(super) admitted_once: bool,
    pub(super) attached_once: bool,
    pub(super) stopping: Option<StopCause>,
    pub(super) replay_bytes: ReplayAccounting,
    pub(super) dave_keyed_unsent: Vec<(RosterKey, Option<std::time::Instant>)>,
    pub(super) dave_execute_began: Option<(u16, std::time::Instant)>,
    pub(super) qos: RoomQos,
    pub(super) receive: super::receive::RoomReceive,
    pub(super) replicating: Option<super::migrate::Replicating>,
    pub(super) gate: super::migrate::DeliveryGate,
    pub(super) span: Option<super::span::SpanRoom>,
    pub(super) arriving: BTreeMap<RosterKey, super::attach::Arriving>,
    pub(super) moves: super::moving::MoveCopies,
    pub(super) pacing: CommitPacing,
    pub(super) mode: RoomMode,
    pub(super) audio_dtx: Option<bool>,
    pub(super) direct: super::direct::DirectPair,
    pacing_timer: Option<TimerId>,
    idle_timer: Option<TimerId>,
}

impl Room {
    pub fn new(
        id: RoomId,
        channel_id: u64,
        incarnation: u64,
        deps: RoomDeps,
        mode: RoomMode,
    ) -> Result<Self, DaveFault> {
        let dave = DaveHost::new(channel_id, mode.protection(), deps.dave_metrics.clone())?;
        let mut timers = Timers::default();
        let idle_timer = timers.arm(Instant::now() + IDLE_START_TIMEOUT, TimerKind::IdleStart);
        let replay_bytes = ReplayAccounting::new(deps.metrics.clone());
        Ok(Self {
            id,
            channel_id,
            incarnation,
            deps,
            roster: Roster::default(),
            pending: None,
            admissions: VecDeque::new(),
            reservations: BTreeMap::new(),
            fanout: RoomFanout::default(),
            fanout_active: None,
            fanout_backlog: std::collections::VecDeque::new(),
            timers,
            dave,
            sink: SinkWants::default(),
            codec_window: CodecWindow::default(),
            codec_recompute: None,
            media_open: false,
            media_mesh: false,
            media_requested: false,
            admitted_once: false,
            attached_once: false,
            stopping: None,
            replay_bytes,
            dave_keyed_unsent: Vec::new(),
            dave_execute_began: None,
            qos: RoomQos::default(),
            receive: super::receive::RoomReceive::default(),
            replicating: None,
            gate: super::migrate::DeliveryGate::default(),
            span: None,
            arriving: BTreeMap::new(),
            moves: super::moving::MoveCopies::default(),
            pacing: CommitPacing::default(),
            mode,
            audio_dtx: None,
            direct: super::direct::DirectPair::default(),
            pacing_timer: None,
            idle_timer: Some(idle_timer),
        })
    }

    pub fn stopping(&self) -> Option<StopCause> {
        self.stopping
    }

    pub fn mode(&self) -> &RoomMode {
        &self.mode
    }

    pub(super) fn next_generation(&self) -> u64 {
        self.deps.generations.fetch_add(1, Ordering::Relaxed) + 1
    }

    pub(super) async fn media(&self, request: Request, deadline: Duration) -> Result<(), String> {
        let outcome = self
            .deps
            .media
            .call(request, Instant::now() + deadline)
            .await;
        match outcome {
            Ok(Outbound::Error { code }) => Err(code),
            Ok(_) => Ok(()),
            Err(error) => Err(error.to_string()),
        }
    }

    pub(super) async fn open_media(&mut self) -> Result<(), String> {
        let channel_id = self.channel_id;
        if !self.media_open {
            self.media_requested = true;
            self.media(Request::CreateChannel { channel_id }, ATTACH_MEDIA_DEADLINE)
                .await?;
            self.media_open = true;
            self.media_mesh = false;
            self.stage_media_opened();
        }
        let mesh = self.direct_mesh_room();
        if self.media_mesh != mesh {
            self.media(
                Request::SetChannelMesh { channel_id, mesh },
                ATTACH_MEDIA_DEADLINE,
            )
            .await?;
            self.media_mesh = mesh;
        }
        Ok(())
    }

    pub(super) fn announce_connect(&mut self, key: &RosterKey) {
        let platform = self.platform_of(key);
        self.broadcast(
            Some(key),
            VoiceOpcode::ClientsConnect,
            clients_connect(std::slice::from_ref(key)),
        );
        if self.id.is_stream() {
            return;
        }
        self.broadcast(Some(key), VoiceOpcode::ClientFlags, client_flags(key));
        self.broadcast(
            Some(key),
            VoiceOpcode::ClientPlatform,
            client_platform(key, platform),
        );
    }

    pub(super) fn announce_disconnect(&mut self, key: &RosterKey) {
        self.broadcast(None, VoiceOpcode::ClientDisconnect, client_disconnect(key));
    }

    pub(super) fn close_session(peer: &mut Peer, code: VoiceCloseCode, reason: &str) {
        Self::close_peer(peer, code.value(), reason);
    }

    pub(super) fn close_peer(peer: &mut Peer, code: u16, reason: &str) {
        if let Some(session) = peer.replay.release_owner() {
            let _ = session.try_deliver(SessionMessage::Close {
                code,
                reason: reason.to_owned(),
            });
        }
    }

    pub(super) fn release_replay(&mut self, peer: &mut Peer) {
        peer.replay.invalidate_history(&mut self.replay_bytes);
    }

    pub(super) fn deliver_to(&mut self, key: &RosterKey, op: VoiceOpcode, d: Value) {
        self.deliver(key, ServerFrame::text(op, d));
    }

    pub(super) fn deliver(&mut self, key: &RosterKey, frame: ServerFrame) {
        if let Some(frame) = self.gate(key, frame) {
            self.deliver_now(key, frame);
        }
    }

    pub(super) fn deliver_now(&mut self, key: &RosterKey, frame: ServerFrame) {
        if let ServerFrame::Text { op, d } = &frame
            && main_screen_frame(*op, d)
            && !self.reads_video_source(key)
        {
            return;
        }
        let frame = self.qos_frame(key, frame);
        self.replay_bytes.sessions = self.roster.len();
        let Some(generation) = self.roster.get(key).map(|peer| peer.entry.generation) else {
            return;
        };
        let frame = match self.moves.intercept(key, generation, frame) {
            super::moving::Intercepted::Pass(frame) => frame,
            super::moving::Intercepted::Held => return,
        };
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        if peer.roster_pending {
            if peer.session().is_some() {
                self.defer(key, frame);
            }
            return;
        }
        match peer.replay.deliver(frame, &mut self.replay_bytes) {
            Ok(Delivered::Sent { .. } | Delivered::Retained { .. }) => {}
            Ok(Delivered::Overloaded { seq, .. }) => {
                tracing::warn!(
                    event = "voice_channel_delivery_overloaded",
                    room = self.id.0.as_str(),
                    seq,
                    "voice channel delivery overloaded the session mailbox"
                );
                self.revoke_owner(key, Revocation::DeliveryOverloaded);
            }
            Err(error) => self.encoding_failure(key, Some(error)),
        }
    }

    fn defer(&mut self, key: &RosterKey, frame: ServerFrame) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let loss = match peer.replay.defer(frame) {
            Ok(Deferral::Deferred) => return,
            Ok(Deferral::Overflow {
                incoming_frame_wire_bytes,
                ..
            }) => PendingLoss::Overflow {
                incoming_frame_wire_bytes,
            },
            Ok(Deferral::Unkeyed) => PendingLoss::EncodingFailed,
            Err(error) => {
                self.encoding_failure(key, Some(error));
                return;
            }
        };
        self.detach_roster_pending(key, loss);
    }

    pub(super) fn encoding_failed(&mut self, key: &RosterKey) {
        self.encoding_failure(key, None);
    }

    pub(super) fn encoding_failure(&mut self, key: &RosterKey, error: Option<EncodeError>) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        if peer.session().is_none() && !peer.replay.buffer().resume_valid() {
            return;
        }
        peer.replay.invalidate_history(&mut self.replay_bytes);
        tracing::error!(
            event = "voice_channel_outbound_encoding_failed",
            room = self.id.0.as_str(),
            user_id = key.user_id,
            error = ?error,
            "voice channel frame could not be encoded for a session"
        );
        self.revoke_owner(key, Revocation::OutboundEncodingFailed);
    }

    pub async fn expire_due(&mut self, now: Instant) {
        while let Some((timer, kind)) = self.timers.pop_due(now) {
            match kind {
                TimerKind::IdleStart => {
                    self.idle_timer = None;
                    if self.roster.is_empty()
                        && self.pending.is_none()
                        && self.reservations.is_empty()
                        && self.arriving.is_empty()
                        && self.moves.is_empty()
                        && !self.holds_remotes()
                    {
                        self.stopping = Some(StopCause::Idle);
                    }
                }
                TimerKind::AttachConfirmation => self.attach_confirmation_expired(timer).await,
                TimerKind::Reservation(key) => self.reservation_expired(&key, timer).await,
                TimerKind::CameraHold(key) => self.camera_hold_expired(&key, timer).await,
                TimerKind::SinkRetry => self.sink_retry_due(timer),
                TimerKind::QosTick => self.qos_tick(timer).await,
                TimerKind::QosStep => self.qos_steps_due(timer).await,
                TimerKind::Grace(key) => self.grace_expired(&key, timer).await,
                TimerKind::BootstrapContinue(key) => self.bootstrap_continue(&key, timer, now),
                TimerKind::RemovalRetry(key) => self.removal_retry_due(&key, timer).await,
                TimerKind::CodecWindow => self.codec_window_due(now),
                TimerKind::CodecRecompute => self.codec_recompute_due(now).await,
                TimerKind::BackupStop(key) => self.backup_stop_due(&key, timer, now),
                TimerKind::PrimaryHold(key) => self.primary_hold_due(&key, timer, now),
                TimerKind::BackupCheck(key) => self.backup_check_due(&key, timer, now),
                TimerKind::CommitPacing => {
                    if self.pacing_timer == Some(timer) {
                        self.pacing_timer = None;
                    }
                }
                TimerKind::Direct { generation, kind } => {
                    self.direct_timer(timer, generation, kind);
                }
                TimerKind::Dave {
                    timer: dave_timer,
                    generation,
                } => {
                    self.dave.fired(dave_timer, timer);
                    self.step_dave(DaveInput::TimerExpired {
                        timer: dave_timer,
                        generation,
                    });
                }
            }
            if self.stopping.is_some() {
                return;
            }
        }
        self.admit_waiting();
        self.flush_move_withdrawals().await;
        self.flush_dave_keyed().await;
        self.flush_sink_wants().await;
        self.qos_settle().await;
        self.settle_audio_dtx();
        self.pace_commits();
        self.settle_direct();
        self.stop_if_empty();
        self.mig_replicate();
        self.span_report();
        self.stage_report();
        self.flush_gate();
    }

    pub async fn command(&mut self, command: ChannelCommand) {
        let membership = !matches!(
            command,
            ChannelCommand::Speaking { .. }
                | ChannelCommand::Ack { .. }
                | ChannelCommand::Direct { .. }
                | ChannelCommand::DirectControl(_)
        );
        self.command_now(command).await;
        self.admit_waiting();
        if membership {
            self.mig_replicate();
            self.span_report();
            self.stage_report();
        } else {
            self.mig_dave_steps();
        }
        self.flush_gate();
    }

    async fn command_now(&mut self, command: ChannelCommand) {
        if self.stopping.is_some() {
            return;
        }
        match command {
            ChannelCommand::Reserve { request, reply } => {
                let _ = reply.send(self.reserve(request).await);
            }
            ChannelCommand::Attach { request, reply } => self.queue_admission(request, reply),
            ChannelCommand::SettleAttach { key, owner, reply } => {
                let settled = self.settle(&key, owner).await;
                let _ = reply.send(settled);
            }
            ChannelCommand::Detach { key, owner, reason } => {
                self.detach(&key, owner, reason).await;
            }
            ChannelCommand::Suspend {
                key,
                owner,
                heard_at,
            } => self.suspend(&key, owner, heard_at).await,
            ChannelCommand::Ack {
                key,
                owner,
                seq_ack,
            } => self.acknowledge(&key, owner, seq_ack),
            ChannelCommand::MediaConnected { key, generation } => {
                self.media_connected(&key, generation);
            }
            ChannelCommand::Dave {
                key,
                owner,
                control,
                credit,
            } => {
                if credit.cancelled() {
                    self.dave_overloaded(&key, owner);
                } else {
                    self.dave_control(&key, owner, &control);
                }
                drop(credit);
            }
            ChannelCommand::UpdateParticipant {
                user_id,
                connection_id,
                update,
                versions,
                reply,
            } => {
                let matched = self
                    .update_participant(user_id, connection_id.as_deref(), update, versions)
                    .await;
                let _ = reply.send(matched);
            }
            ChannelCommand::RemoveParticipant {
                key,
                scope,
                cause,
                reply,
            } => {
                let removed = self.remove_participant(&key, &scope, cause).await;
                let _ = reply.send(removed);
            }
            ChannelCommand::Evict { key, reply } => {
                let evicted = self.evict(&key).await;
                let _ = reply.send(evicted);
            }
            ChannelCommand::Migrate(command) => self.mig_command(command),
            ChannelCommand::Span(command) => self.span_command(command).await,
            ChannelCommand::Move(command) => self.move_command(command).await,
            ChannelCommand::Stage(command) => self.stage_command(command).await,
            ChannelCommand::Participants { reply } => match reply {
                ParticipantsReply::Listed(reply) => {
                    let _ = reply.send(self.participants());
                }
                ParticipantsReply::Counted(reply) => {
                    let _ = reply.send(self.participant_count());
                }
            },
            ChannelCommand::Speaking {
                key,
                owner,
                report,
                reply,
            } => {
                let published = self.speaking(&key, owner, report).await;
                let _ = reply.send(published);
            }
            ChannelCommand::Video {
                key,
                owner,
                declaration,
                reply,
            } => {
                let published = self.video(&key, owner, declaration).await;
                let _ = reply.send(published);
            }
            ChannelCommand::Codecs {
                key,
                owner,
                codecs,
                reply,
            } => {
                let updated = self.update_codecs(&key, owner, codecs).await;
                let _ = reply.send(updated);
            }
            ChannelCommand::SinkWants {
                key,
                owner,
                update,
                reply,
            } => {
                let _ = reply.send(self.update_sink_wants(&key, owner, update));
            }
            ChannelCommand::Resume {
                key,
                jti,
                session,
                seq_ack,
                reply,
            } => {
                let _ = reply.send(self.resume(&key, &jti, session, seq_ack));
            }
            ChannelCommand::ForceRemove {
                key,
                generation,
                reply,
            } => {
                let removed = self.force_remove(&key, generation).await;
                let _ = reply.send(removed);
            }
            ChannelCommand::MediaRemove {
                key,
                generation,
                cause,
            } => self.media_remove(&key, generation, cause).await,
            ChannelCommand::PublisherLayerWants {
                key,
                generation,
                source,
                layers_active,
            } => self.publisher_layer_wants(&key, generation, source, layers_active),
            ChannelCommand::MediaSinkState {
                key,
                generation,
                sinks,
            } => self.media_sink_state(&key, generation, &sinks),
            ChannelCommand::Qos(command) => self.qos_command(command).await,
            ChannelCommand::Direct {
                key,
                owner,
                message,
            } => {
                if self.owns(&key, owner) {
                    self.direct_command(&key, message);
                }
            }
            ChannelCommand::DirectControl(control) => self.direct_control(control),
            ChannelCommand::Terminate { reply } => {
                self.terminate_call();
                let _ = reply.send(());
            }
            ChannelCommand::Shutdown { reply } => {
                self.shut_down();
                let _ = reply.send(());
            }
        }
        self.flush_move_withdrawals().await;
        if self.stopping.is_none() {
            self.flush_dave_keyed().await;
            self.flush_sink_wants().await;
            self.qos_settle().await;
            self.settle_receive().await;
            self.settle_audio_dtx();
            self.pace_commits();
            self.settle_direct();
        }
        self.stop_if_empty();
    }

    pub(super) fn stop_if_empty(&mut self) {
        if self.stopping.is_none()
            && self.admitted_once
            && self.roster.is_empty()
            && self.pending.is_none()
            && self.reservations.is_empty()
            && self.arriving.is_empty()
            && self.moves.is_empty()
            && !self.holds_remotes()
        {
            self.stopping = Some(StopCause::Empty);
        }
    }

    pub(super) fn cancel_idle_timer(&mut self) {
        self.timers.cancel(self.idle_timer.take());
    }

    pub(super) fn dave_joined(&mut self, key: &RosterKey) {
        let peer = peer_key(key);
        if !self.span_satellite()
            && self
                .pacing
                .joined(&peer, key.user_id, &key.connection_id, Instant::now())
        {
            return;
        }
        self.gather_join(&peer);
        self.dave_join_now(key);
    }

    fn gather_join(&mut self, peer: &str) {
        let protocol_version = self.dave.room().protocol_version();
        if !self.pacing_ready() || !dave_peer(peer, self.roster.dave(), protocol_version) {
            return;
        }
        if self.pacing.wave_joined(peer, Instant::now()) {
            self.step_dave(DaveInput::HoldRounds);
        }
    }

    fn dave_join_now(&mut self, key: &RosterKey) {
        let peer = peer_key(key);
        let Some(outputs) = self.run_dave(DaveInput::MemberJoined { key: &peer }) else {
            return;
        };
        let prompted = outputs.iter().any(|output| {
            matches!(
                output,
                DaveOutput::Deliver {
                    to,
                    frame: DaveFrame::PrepareEpoch { .. },
                } if *to == peer
            )
        });
        self.apply_dave(outputs);
        if !prompted {
            self.step_dave(DaveInput::Drive { key: &peer });
        }
    }

    pub(super) fn dave_left(&mut self, key: &RosterKey, leaver: &Peer) {
        let peer = peer_key(key);
        let view = peer_view(key, leaver.roster_pending);
        self.dave.metrics_mut().left(&peer);
        self.dave_depart(key, view);
    }

    pub(super) fn dave_depart(
        &mut self,
        key: &RosterKey,
        view: fluxer_voice_dave::server::PeerView,
    ) {
        let peer = peer_key(key);
        self.pacing.forget_open(&peer);
        self.pacing.forget_wave(&peer);
        if self.pacing.forget_join(&peer) {
            return;
        }
        if !self.span_satellite()
            && self.pacing.take_mark(key.user_id, &key.connection_id)
            && !(self.dave.protection().end_to_end_encrypted()
                && self.dave.room().round_needs(&peer))
        {
            let leave = HeldLeave {
                key: peer,
                user_id: key.user_id,
                conn: key.connection_id.clone(),
                view,
            };
            match self.pacing.left(leave, self.span.is_some(), Instant::now()) {
                Ok(()) => return,
                Err(leave) => {
                    self.step_dave(DaveInput::MemberLeft {
                        key: &leave.key,
                        peer: &leave.view,
                    });
                    return;
                }
            }
        }
        self.step_dave(DaveInput::MemberLeft {
            key: &peer,
            peer: &view,
        });
    }

    pub(super) fn dave_claim(&mut self, key: &RosterKey) {
        if self.span_satellite() {
            return;
        }
        if let Some(leave) = self.pacing.claim(&peer_key(key)) {
            self.step_dave(DaveInput::MemberReplaced {
                key: &leave.key,
                peer: &leave.view,
            });
        }
    }

    fn rejoin_roster_complete(&mut self) -> bool {
        let size = self.roster.len();
        let group = self.dave.room();
        self.span.is_none()
            && (2..fluxer_voice_dave::server::PENDING_KEY_PACKAGE_CAP).contains(&size)
            && self.roster.users() == size
            && group.active_count() == size
            && group.epoch() == 0
            && !group.group_ready()
            && group.member_count() == 0
            && group.round_idle()
            && self.roster.peers().all(|peer| {
                peer.control.token.rejoin_size.map(usize::from) == Some(size)
                    && !peer.roster_pending
                    && peer.leaving.is_none()
                    && peer.bootstrap.is_none()
                    && group.holds_pending_key_package(&peer_key(&peer.entry.key))
            })
    }

    fn pacing_ready(&self) -> bool {
        self.stopping.is_none()
            && self.dave.protection().end_to_end_encrypted()
            && !self.span_satellite()
            && self.span.as_ref().is_none_or(|span| span.held.is_none())
    }

    pub(super) fn pace_commits(&mut self) {
        if !self.pacing_ready() {
            return;
        }
        let now = Instant::now();
        if self.pacing.chunk_open() {
            let group = self.dave.room();
            let settled = self
                .pacing
                .chunk_settled(|key| group.holds_key_package(key), now);
            if settled {
                self.pacing.close_chunk();
                self.release_rounds();
            }
        }
        if self.pacing.wave_open() {
            let group = self.dave.room();
            let settled = self.pacing.wave_settled(
                |key| group.holds_key_package(key),
                |key| group.holds_pending_key_package(key),
                now,
            );
            if settled || self.rejoin_roster_complete() {
                self.pacing.close_wave();
                self.release_rounds();
            }
        }
        if !self.pacing.chunk_open() && !self.pacing.is_idle() && self.dave.room().round_idle() {
            let members = self.dave.room().member_count();
            if let Some(chunk) = self.pacing.next(members, now) {
                self.take_chunk(chunk, now);
            }
        }
        self.arm_pacing();
    }

    pub(super) fn release_rounds(&mut self) {
        if !self.pacing.holding() && !self.direct.holds_rounds() {
            self.step_dave(DaveInput::ReleaseRounds);
        }
    }

    pub(super) fn flush_pacing(&mut self) {
        let wave = self.pacing.close_wave();
        if (self.pacing.close_chunk() || wave) && !self.direct.holds_rounds() {
            self.step_dave(DaveInput::ReleaseRounds);
        }
        let chunk = self.pacing.flush();
        if !chunk.is_empty() {
            self.take_chunk(chunk, Instant::now());
            if self.pacing.close_chunk() && !self.direct.holds_rounds() {
                self.step_dave(DaveInput::ReleaseRounds);
            }
        }
        self.timers.cancel(self.pacing_timer.take());
    }

    fn take_chunk(&mut self, chunk: Chunk, now: Instant) {
        self.step_dave(DaveInput::HoldRounds);
        let mut joined = Vec::with_capacity(chunk.joins.len());
        for peer in chunk.joins {
            let Some(key) = roster_key(&peer) else {
                continue;
            };
            let active = self
                .roster
                .dave()
                .get(&peer)
                .is_some_and(|view| !view.roster_pending);
            if active {
                self.dave_join_now(&key);
                joined.push(peer);
            }
        }
        for leave in &chunk.leaves {
            self.step_dave(DaveInput::MemberLeft {
                key: &leave.key,
                peer: &leave.view,
            });
        }
        let group = self.dave.room();
        if joined.iter().all(|key| group.holds_key_package(key)) {
            self.release_rounds();
        } else {
            self.pacing.open_chunk(joined, now);
        }
    }

    fn arm_pacing(&mut self) {
        let deadline = self.pacing.deadline(Instant::now());
        let armed = self
            .pacing_timer
            .and_then(|timer| self.timers.deadline_of(timer));
        if armed == deadline {
            return;
        }
        self.timers.cancel(self.pacing_timer.take());
        if let Some(at) = deadline {
            self.pacing_timer = Some(self.timers.arm(at, TimerKind::CommitPacing));
        }
    }

    pub(super) fn dave_replaced(&mut self, key: &RosterKey, replaced: &Peer) {
        let peer = peer_key(key);
        let view = peer_view(key, replaced.roster_pending);
        self.dave.metrics_mut().left(&peer);
        self.step_dave(DaveInput::MemberReplaced {
            key: &peer,
            peer: &view,
        });
    }

    fn dave_control(&mut self, key: &RosterKey, owner: OwnerToken, control: &DaveControl) {
        if !self.owns(key, owner) {
            return;
        }
        let peer = peer_key(key);
        if matches!(
            control,
            DaveControl::KeyPackage(_) | DaveControl::EarlyKeyPackage(_)
        ) {
            self.dave.metrics_mut().key_package(&peer, Instant::now());
        }
        self.step_dave(control.input(&peer));
    }

    fn dave_overloaded(&mut self, key: &RosterKey, owner: OwnerToken) {
        if self.owns(key, owner) {
            self.close_into_grace(
                key,
                VoiceCloseCode::VoiceServerCrashed,
                session::reason::DAVE_CONTROL_OVERLOADED,
            );
        }
    }

    pub(super) fn step_dave(&mut self, input: DaveInput<'_>) {
        if let Some(outputs) = self.run_dave(input) {
            self.apply_dave(outputs);
        }
    }

    fn run_dave(&mut self, input: DaveInput<'_>) -> Option<Vec<DaveOutput>> {
        if self.stopping.is_some() || self.span_intercept(&input) {
            return None;
        }
        match self.dave.step(input, self.roster.dave()) {
            Ok(outputs) => {
                self.mig_dave_steps();
                Some(outputs)
            }
            Err(fault) => {
                tracing::error!(
                    event = "voice_channel_dave_fault",
                    room = self.id.0.as_str(),
                    fault = ?fault,
                    "voice channel dave state failed and the room stops"
                );
                self.stop_all(
                    StopCause::DaveFault,
                    SERVER_CRASHED,
                    reason::SERVER_UNAVAILABLE,
                );
                None
            }
        }
    }

    pub(super) fn apply_dave(&mut self, outputs: Vec<DaveOutput>) {
        let mut relayed = RelayBatch::default();
        for output in outputs {
            if let DaveOutput::Deliver { to, frame } = &output
                && let Some(key) = roster_key(to)
                && self.span_remote(&key).is_some()
            {
                if matches!(frame, DaveFrame::AnnounceCommit(_)) {
                    self.pacing.committed(Instant::now());
                }
                relayed.push(key, frame);
                continue;
            }
            if matches!(output, DaveOutput::Close { .. }) {
                self.relay_dave(std::mem::take(&mut relayed));
            }
            match output {
                DaveOutput::Deliver { to, frame } => {
                    if matches!(frame, DaveFrame::AnnounceCommit(_)) {
                        self.pacing.committed(Instant::now());
                    }
                    self.deliver_dave(&to, frame);
                }
                DaveOutput::Close { to, close } => {
                    if let Some(key) = roster_key(&to) {
                        self.close_into_grace(&key, close.code(), close.reason());
                    }
                }
                DaveOutput::ArmTimer {
                    timer,
                    generation,
                    after,
                } => {
                    let id = self.timers.arm(
                        Instant::now() + after,
                        TimerKind::Dave { timer, generation },
                    );
                    let previous = self.dave.armed(timer, id);
                    self.timers.cancel(previous);
                }
                DaveOutput::CancelTimer { timer } => {
                    let armed = self.dave.disarm(timer);
                    self.timers.cancel(armed);
                }
                DaveOutput::RoundStarted { proposals } => {
                    self.dave.metrics_mut().round_started(proposals);
                    let members = self.dave.room().member_count();
                    self.pacing.round_started(members, Instant::now());
                }
                DaveOutput::Keyed { key } => {
                    self.dave.metrics_mut().keyed(&key, Instant::now());
                    if self.dave.room().committed_transition() == Some(INITIAL_TRANSITION_ID)
                        && let Some(key) = roster_key(&key)
                    {
                        self.dave_keyed(&key, None);
                    }
                }
            }
        }
        self.relay_dave(relayed);
    }

    fn relay_dave(&mut self, relayed: RelayBatch) {
        for batched in relayed.frames {
            match batched {
                Relayed::Shared(frame, keys) => self.span_relay_out(&keys, &frame),
                Relayed::Welcomes(welcomes) => self.span_relay_welcomes(&welcomes),
            }
        }
    }

    fn dave_execute_began(
        &mut self,
        transition_id: u16,
        now: std::time::Instant,
    ) -> std::time::Instant {
        match self.dave_execute_began {
            Some((began_id, began))
                if began_id == transition_id
                    && now.saturating_duration_since(began) <= TRANSITION_READY_TIMEOUT =>
            {
                began
            }
            _ => {
                let began = self
                    .dave
                    .adopted_execute(transition_id)
                    .filter(|adopted| {
                        now.saturating_duration_since(*adopted) <= TRANSITION_READY_TIMEOUT
                    })
                    .unwrap_or(now);
                self.dave_execute_began = Some((transition_id, began));
                began
            }
        }
    }

    pub(super) fn deliver_dave(&mut self, to: &str, frame: DaveFrame) {
        let Some(key) = roster_key(to) else {
            return;
        };
        if self.span_remote(&key).is_some() {
            self.span_relay_out(std::slice::from_ref(&key), &frame);
            return;
        }
        if self.roster.get(&key).is_none_or(|peer| peer.roster_pending) {
            return;
        }
        let executes = match &frame {
            DaveFrame::ExecuteTransition { transition_id } => Some(*transition_id),
            _ => None,
        };
        self.deliver(&key, session::server_frame(frame));
        if let Some(transition_id) = executes {
            let began = self.dave_execute_began(transition_id, Instant::now().into_std());
            self.dave_keyed(&key, Some(began));
        }
    }
}

pub(super) async fn run(
    mut room: Room,
    mut commands: mpsc::Receiver<ChannelCommand>,
    registry: Weak<Registry>,
    retired: watch::Sender<()>,
) {
    room.stage_start();
    loop {
        while room.stopping.is_none() {
            let next = room.timers.next_deadline();
            let fanout_ready = !room.fanout_idle();
            tokio::select! {
                command = commands.recv() => match command {
                    Some(command) => room.command(command).await,
                    None => room.stopping = Some(StopCause::Retired),
                },
                () = sleep_until_some(next) => room.expire_due(Instant::now()).await,
                barrier = room.gate.next_release() => room.gate_released(barrier),
                () = std::future::ready(()), if fanout_ready => room.run_fanout(),
            }
        }
        if room.stopping != Some(StopCause::Empty) {
            break;
        }
        let mut revived = None;
        while let Ok(command) = commands.try_recv() {
            if revives(&command, room.span.is_some()) {
                revived = Some(command);
                break;
            }
        }
        let Some(command) = revived else {
            break;
        };
        room.stopping = None;
        room.command(command).await;
    }
    commands.close();
    while let Ok(command) = commands.try_recv() {
        drop(command);
    }
    room.finish().await;
    room.span_report();
    room.stage_report();
    if let Some(registry) = registry.upgrade() {
        registry.retire(&room.id, room.incarnation);
    }
    drop(retired);
}

fn revives(command: &ChannelCommand, spanned: bool) -> bool {
    match command {
        ChannelCommand::Reserve { .. }
        | ChannelCommand::Attach { .. }
        | ChannelCommand::Resume { .. } => !spanned,
        ChannelCommand::Span(crate::channel::span::SpanCommand::Promote(_)) => true,
        _ => false,
    }
}

async fn sleep_until_some(deadline: Option<Instant>) {
    match deadline {
        Some(deadline) => sleep_until(deadline).await,
        None => std::future::pending().await,
    }
}

#[derive(Default)]
struct RelayBatch {
    frames: Vec<Relayed>,
    after: std::collections::HashMap<RosterKey, usize>,
}

enum Relayed {
    Shared(DaveFrame, Vec<RosterKey>),
    Welcomes(Vec<(RosterKey, Payload)>),
}

impl Relayed {
    fn of(frame: &DaveFrame) -> Self {
        match frame {
            DaveFrame::Welcome(_) => Self::Welcomes(Vec::new()),
            frame => Self::Shared(frame.clone(), Vec::new()),
        }
    }

    fn takes(&self, frame: &DaveFrame) -> bool {
        match (self, frame) {
            (Self::Shared(pending, _), frame) => pending == frame,
            (Self::Welcomes(welcomes), DaveFrame::Welcome(payload)) => welcomes
                .first()
                .is_none_or(|(_, first)| first.get(..2) == payload.get(..2)),
            (Self::Welcomes(_), _) => false,
        }
    }
}

impl RelayBatch {
    fn push(&mut self, key: RosterKey, frame: &DaveFrame) {
        let from = self.after.get(&key).map_or(0, |index| index + 1);
        let index = match self.frames[from.min(self.frames.len())..]
            .iter()
            .position(|pending| pending.takes(frame))
        {
            Some(offset) => from + offset,
            None => {
                self.frames.push(Relayed::of(frame));
                self.frames.len() - 1
            }
        };
        match &mut self.frames[index] {
            Relayed::Shared(_, keys) => keys.push(key.clone()),
            Relayed::Welcomes(welcomes) => {
                if let DaveFrame::Welcome(payload) = frame {
                    welcomes.push((key.clone(), Arc::clone(payload)));
                }
            }
        }
        self.after.insert(key, index);
    }
}
