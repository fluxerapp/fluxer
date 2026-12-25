// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::Arc;
use std::sync::atomic::{AtomicU8, Ordering};
use std::time::{Duration, Instant};

use tokio::sync::mpsc::{Permit, Receiver, Sender, channel};
use tokio::sync::{oneshot, watch};
use tokio::time::{MissedTickBehavior, interval, timeout};

use crate::sfu::caps::VoiceCaps;
use crate::sfu::control::plane::WorkerResponse;
use crate::sfu::control::proto::{Outbound, Request};
use crate::sfu::control::worker_requests::dispatch_worker_request;
use crate::sfu::egress_budget::EgressBudget;
use crate::sfu::events::WorkerEvents;
use crate::sfu::forward::channel_owners::{
    ChannelOwners, WorkerPeriodicGraphWork, WorkerTransportFeedbackWork,
};
use crate::sfu::forward::{
    ClaimedConnectToken, ConnectRoutes, ConnectTokenDigest, TRANSPORT_CC_FEEDBACK_INTERVAL,
    TRANSPORT_CC_FEEDBACK_WORK_MAX, ensure_publisher_sink_maintenance_pump,
};
use crate::sfu::metrics::{QuicMetrics, WorkerMetrics};
use crate::sfu::session_table::ProvisionedSessionCapacity;
use crate::sfu::task_ownership::TaskOwner;
use crate::sfu::transport_quic::{IncomingSession, ReliableKeyframeCapacity, spawn_quic_session};
use fluxer_voice_protocol::quic::protocol::MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE;

pub const WORKER_COMMAND_DEPTH_MAX: usize = 1024;

pub const WORKER_COMMAND_SEND_TIMEOUT: Duration = Duration::from_millis(250);

pub const WORKER_COMMAND_REPLY_TIMEOUT: Duration = Duration::from_secs(5);

pub const WORKER_SESSION_DEPTH_MAX: usize = 256;

pub const SENDER_REPORT_TICK: Duration = Duration::from_millis(250);

const WORKER_PERIODIC_CHANNEL_VISIT_MAX: usize = 256;

const WORKER_THREAD_STARTUP_TIMEOUT: Duration = Duration::from_secs(3);

const WORKER_THREAD_SHUTDOWN_TIMEOUT: Duration = Duration::from_secs(3);

const _: () = assert!(WORKER_PERIODIC_CHANNEL_VISIT_MAX > 0);

pub struct WorkerCommand {
    pub sequence: u64,
    pub request: Request,
    pub reply: oneshot::Sender<WorkerResponse>,
    pub deadline: Instant,
    state: Arc<AtomicU8>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
enum WorkerCommandState {
    Queued = 0,
    Executing = 1,
    Cancelled = 2,
    Rejected = 3,
    Completed = 4,
}

impl WorkerCommandState {
    fn load(state: &AtomicU8) -> Self {
        match state.load(Ordering::Acquire) {
            0 => Self::Queued,
            1 => Self::Executing,
            2 => Self::Cancelled,
            3 => Self::Rejected,
            4 => Self::Completed,
            _ => unreachable!("worker command state must be valid"),
        }
    }
}

fn timed_out_worker_command(
    state: &AtomicU8,
    reply: &mut oneshot::Receiver<WorkerResponse>,
) -> WorkerResponse {
    let observed = match state.compare_exchange(
        WorkerCommandState::Queued as u8,
        WorkerCommandState::Cancelled as u8,
        Ordering::AcqRel,
        Ordering::Acquire,
    ) {
        Ok(_) => WorkerCommandState::Cancelled,
        Err(state) => match state {
            1 => WorkerCommandState::Executing,
            2 => WorkerCommandState::Cancelled,
            3 => WorkerCommandState::Rejected,
            4 => WorkerCommandState::Completed,
            _ => unreachable!("timed out worker command must have advanced state"),
        },
    };
    match observed {
        WorkerCommandState::Queued => unreachable!("queued worker command was cancelled"),
        WorkerCommandState::Cancelled => WorkerResponse::CommandRejected(Outbound::Error {
            code: "worker_command_cancelled_before_execution".into(),
        }),
        WorkerCommandState::Executing => match reply.try_recv() {
            Ok(response) => response,
            Err(oneshot::error::TryRecvError::Empty | oneshot::error::TryRecvError::Closed) => {
                WorkerResponse::CommandOutcomeUnknown(Outbound::Error {
                    code: "worker_command_reply_timed_out".into(),
                })
            }
        },
        WorkerCommandState::Rejected | WorkerCommandState::Completed => reply
            .try_recv()
            .expect("settled worker command must publish its response before state"),
    }
}

fn reject_expired_worker_command(command: WorkerCommand) {
    if command
        .state
        .compare_exchange(
            WorkerCommandState::Queued as u8,
            WorkerCommandState::Executing as u8,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_err()
    {
        assert_eq!(
            WorkerCommandState::load(&command.state),
            WorkerCommandState::Cancelled
        );
        return;
    }
    let response = WorkerResponse::CommandRejected(Outbound::Error {
        code: "worker_command_expired_before_execution".into(),
    });
    let _ = command.reply.send(response);
    command
        .state
        .store(WorkerCommandState::Rejected as u8, Ordering::Release);
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum WorkerHandoffReservationError {
    Overloaded,
    Unavailable,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum WorkerHandoffCommitError {
    Unavailable,
}

pub(crate) struct WorkerHandoffReservation<'a> {
    permit: Permit<'a, IncomingSession>,
    sessions: &'a Sender<IncomingSession>,
}

impl WorkerHandoffReservation<'_> {
    pub(crate) fn send(self, incoming: IncomingSession) -> Result<(), WorkerHandoffCommitError> {
        if self.sessions.is_closed() {
            incoming.connection.close(
                MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
                b"voice worker unavailable",
            );
            return Err(WorkerHandoffCommitError::Unavailable);
        }
        self.permit.send(incoming);
        Ok(())
    }
}

#[derive(Clone)]
pub struct WorkerHandle {
    runtime: Arc<WorkerRuntime>,
}

struct WorkerRuntime {
    worker_index: u16,
    quic_port: u16,
    commands: Sender<WorkerCommand>,
    security_commands: Sender<WorkerCommand>,
    sessions: Sender<IncomingSession>,
    owners: Arc<ChannelOwners>,
    shutdown: watch::Sender<bool>,
    thread: std::sync::Mutex<Option<WorkerThread>>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum WorkerPlacement {
    Thread,
}

struct WorkerThread {
    handle: Option<std::thread::JoinHandle<()>>,
    stopped: std::sync::mpsc::Receiver<()>,
}

impl Drop for WorkerRuntime {
    fn drop(&mut self) {
        self.shutdown.send_replace(true);
        let Some(thread) = self
            .thread
            .get_mut()
            .expect("worker thread owner lock is not poisoned")
            .as_mut()
        else {
            return;
        };
        match thread.stopped.recv_timeout(WORKER_THREAD_SHUTDOWN_TIMEOUT) {
            Ok(()) | Err(std::sync::mpsc::RecvTimeoutError::Disconnected) => {}
            Err(std::sync::mpsc::RecvTimeoutError::Timeout) => {
                tracing::error!(
                    worker_index = self.worker_index,
                    "voice worker thread exceeded shutdown deadline"
                );
                std::process::abort();
            }
        }
        let handle = thread
            .handle
            .take()
            .expect("voice worker runtime retains its thread handle until drop");
        if handle.join().is_err() {
            tracing::error!(
                worker_index = self.worker_index,
                "voice worker thread panicked"
            );
            std::process::abort();
        }
    }
}

impl WorkerHandle {
    pub(crate) fn request_shutdown(&self) {
        self.runtime.shutdown.send_replace(true);
    }

    pub fn worker_index(&self) -> u16 {
        self.runtime.worker_index
    }

    pub fn quic_port(&self) -> u16 {
        self.runtime.quic_port
    }

    pub fn provisioned_sessions(&self) -> usize {
        self.runtime.owners.provisioned_sessions()
    }

    pub(crate) fn graph_for_channel(
        &self,
        channel: &str,
    ) -> Option<crate::sfu::forward::SharedChannelGraph> {
        self.runtime.owners.graph_for_channel(channel)
    }

    pub async fn dispatch(&self, sequence: u64, request: Request) -> WorkerResponse {
        assert!(sequence > 0);
        let (reply, rx) = oneshot::channel();
        let state = Arc::new(AtomicU8::new(WorkerCommandState::Queued as u8));
        let command = WorkerCommand {
            sequence,
            request,
            reply,
            deadline: crate::clock::now() + WORKER_COMMAND_REPLY_TIMEOUT,
            state: Arc::clone(&state),
        };
        let commands = if security_request(&command.request) {
            &self.runtime.security_commands
        } else {
            &self.runtime.commands
        };
        match timeout(WORKER_COMMAND_SEND_TIMEOUT, commands.send(command)).await {
            Ok(Ok(())) => {}
            Ok(Err(_)) => {
                return WorkerResponse::CommandRejected(Outbound::Error {
                    code: "worker_unavailable".into(),
                });
            }
            Err(_) => {
                return WorkerResponse::CommandRejected(Outbound::Error {
                    code: "worker_command_queue_overloaded".into(),
                });
            }
        }
        let mut rx = rx;
        match timeout(WORKER_COMMAND_REPLY_TIMEOUT, &mut rx).await {
            Ok(Ok(response)) => response,
            Ok(Err(_)) => WorkerResponse::CommandOutcomeUnknown(Outbound::Error {
                code: "worker_unavailable".into(),
            }),
            Err(_) => timed_out_worker_command(&state, &mut rx),
        }
    }

    pub(crate) fn reserve_hand_off(
        &self,
    ) -> Result<WorkerHandoffReservation<'_>, WorkerHandoffReservationError> {
        let sessions = &self.runtime.sessions;
        assert_eq!(sessions.max_capacity(), WORKER_SESSION_DEPTH_MAX);
        match sessions.try_reserve() {
            Ok(permit) => {
                assert!(sessions.capacity() < WORKER_SESSION_DEPTH_MAX);
                Ok(WorkerHandoffReservation { permit, sessions })
            }
            Err(tokio::sync::mpsc::error::TrySendError::Full(())) => {
                Err(WorkerHandoffReservationError::Overloaded)
            }
            Err(tokio::sync::mpsc::error::TrySendError::Closed(())) => {
                Err(WorkerHandoffReservationError::Unavailable)
            }
        }
    }

    pub(crate) async fn claim_connect_token(
        &self,
        token: ConnectTokenDigest,
    ) -> Option<ClaimedConnectToken> {
        self.runtime.owners.claim_connect_token(token).await
    }

    pub async fn metrics(&self) -> WorkerMetrics {
        self.runtime
            .owners
            .metrics_snapshot(self.runtime.worker_index, self.runtime.quic_port)
            .await
    }

    pub fn quic_metrics(&self) -> Arc<QuicMetrics> {
        self.runtime.owners.quic_metrics()
    }

    pub async fn emit_control_event(&self, event: Outbound) {
        self.runtime.owners.emit_control_event(event);
    }
}

pub struct WorkerSpec {
    pub worker_index: u16,
    pub quic_port: u16,
    pub events: WorkerEvents,
    pub voice_caps: VoiceCaps,
    pub egress: Arc<EgressBudget>,
    pub qos: Arc<crate::sfu::qos_bridge::SfuQos>,
    pub connect_routes: ConnectRoutes,
    pub publisher_sink_maintenance_task_capacity: usize,
    pub established_session_task_capacity: usize,
    pub(crate) provisioned_session_capacity: ProvisionedSessionCapacity,
    pub(crate) reliable_keyframe_capacity: Arc<ReliableKeyframeCapacity>,
    pub resources: crate::sfu::caps::SfuResourcePolicy,
}

pub(crate) fn publisher_sink_maintenance_task_capacity(
    process_max: usize,
    worker_count: u16,
    worker_index: u16,
) -> usize {
    let worker_count = usize::from(worker_count);
    let worker_index = usize::from(worker_index);
    assert!(worker_count > 0);
    assert!(worker_count <= process_max);
    assert!(worker_index < worker_count);
    let base = process_max / worker_count;
    let remainder = process_max % worker_count;
    let capacity = base + usize::from(worker_index < remainder);
    assert!(capacity > 0);
    capacity
}

pub fn spawn_worker(spec: WorkerSpec) -> std::io::Result<WorkerHandle> {
    spawn_worker_placed(spec, WorkerPlacement::Thread)
}

pub(crate) fn spawn_worker_placed(
    spec: WorkerSpec,
    placement: WorkerPlacement,
) -> std::io::Result<WorkerHandle> {
    let worker_index = spec.worker_index;
    let quic_port = spec.quic_port;
    let reliable_keyframe_capacity = Arc::clone(&spec.reliable_keyframe_capacity);
    let established_session_task_capacity = spec.established_session_task_capacity;
    assert!(established_session_task_capacity > 0);
    let owners = Arc::new(ChannelOwners::new(spec));
    let (tx, rx) = channel(WORKER_COMMAND_DEPTH_MAX);
    let (security_tx, security_rx) = channel(WORKER_COMMAND_DEPTH_MAX);
    let (sessions_tx, sessions_rx) = channel(WORKER_SESSION_DEPTH_MAX);
    let (shutdown_tx, shutdown_rx) = watch::channel(false);

    let thread_owners = Arc::clone(&owners);
    let (ready_tx, ready_rx) = std::sync::mpsc::sync_channel(1);
    let (stopped_tx, stopped_rx) = std::sync::mpsc::sync_channel(1);
    let event_loop = WorkerEventLoop {
        owners: thread_owners,
        commands: rx,
        security_commands: security_rx,
        sessions: sessions_rx,
        shutdown: shutdown_rx,
        reliable_keyframe_capacity,
        established_session_task_capacity,
    };
    assert_eq!(placement, WorkerPlacement::Thread);
    let thread = std::thread::Builder::new()
        .name(format!("fluxer-voice-worker-{worker_index}"))
        .spawn(move || {
            run_worker_thread(worker_index, ready_tx, event_loop);
            let _ = stopped_tx.send(());
        })?;

    let handle = WorkerHandle {
        runtime: Arc::new(WorkerRuntime {
            worker_index,
            quic_port,
            commands: tx,
            security_commands: security_tx,
            sessions: sessions_tx,
            owners,
            shutdown: shutdown_tx,
            thread: std::sync::Mutex::new(Some(WorkerThread {
                handle: Some(thread),
                stopped: stopped_rx,
            })),
        }),
    };

    match ready_rx.recv_timeout(WORKER_THREAD_STARTUP_TIMEOUT) {
        Ok(Ok(())) => Ok(handle),
        Ok(Err(err)) => Err(err),
        Err(std::sync::mpsc::RecvTimeoutError::Timeout) => Err(std::io::Error::new(
            std::io::ErrorKind::TimedOut,
            "voice worker thread exceeded startup deadline",
        )),
        Err(std::sync::mpsc::RecvTimeoutError::Disconnected) => Err(std::io::Error::new(
            std::io::ErrorKind::BrokenPipe,
            "voice worker thread exited before ready",
        )),
    }
}

struct WorkerEventLoop {
    owners: Arc<ChannelOwners>,
    commands: Receiver<WorkerCommand>,
    security_commands: Receiver<WorkerCommand>,
    sessions: Receiver<IncomingSession>,
    shutdown: watch::Receiver<bool>,
    reliable_keyframe_capacity: Arc<ReliableKeyframeCapacity>,
    established_session_task_capacity: usize,
}

fn run_worker_thread(
    worker_index: u16,
    ready: std::sync::mpsc::SyncSender<std::io::Result<()>>,
    event_loop: WorkerEventLoop,
) {
    let runtime = match tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
    {
        Ok(runtime) => runtime,
        Err(error) => {
            let _ = ready.send(Err(error));
            return;
        }
    };
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        runtime.block_on(async move {
            ready
                .send(Ok(()))
                .map_err(|_| std::io::Error::other("worker ready channel closed"))?;
            run_event_loop(event_loop).await
        })
    }));
    match result {
        Ok(Ok(())) => {}
        Ok(Err(error)) => {
            tracing::warn!(worker_index, ?error, "voice worker event loop stopped");
        }
        Err(_) => {
            tracing::error!(worker_index, "voice worker shard panicked");
            std::process::abort();
        }
    }
}

async fn run_event_loop(event_loop: WorkerEventLoop) -> std::io::Result<()> {
    let WorkerEventLoop {
        owners,
        mut commands,
        mut security_commands,
        mut sessions,
        mut shutdown,
        reliable_keyframe_capacity,
        established_session_task_capacity,
    } = event_loop;
    let quic_metrics = owners.quic_metrics();
    let mut channel_tasks = TaskOwner::bounded(owners.publisher_sink_maintenance_task_capacity());
    let mut session_tasks = TaskOwner::bounded(established_session_task_capacity);
    let mut sr_timer = interval(SENDER_REPORT_TICK);
    sr_timer.set_missed_tick_behavior(MissedTickBehavior::Delay);
    let mut transport_feedback_timer = interval(TRANSPORT_CC_FEEDBACK_INTERVAL);
    transport_feedback_timer.set_missed_tick_behavior(MissedTickBehavior::Delay);
    let mut periodic_graph_work = Vec::with_capacity(WORKER_PERIODIC_CHANNEL_VISIT_MAX);
    let mut periodic_graph_indices = HashMap::with_capacity(WORKER_PERIODIC_CHANNEL_VISIT_MAX);
    let mut transport_feedback_work = Vec::with_capacity(TRANSPORT_CC_FEEDBACK_WORK_MAX);
    let mut transport_feedback_indices = HashMap::with_capacity(TRANSPORT_CC_FEEDBACK_WORK_MAX);
    let result = loop {
        tokio::select! {
            _ = shutdown.changed() => {
                assert!(*shutdown.borrow());
                break Ok(());
            }
            command = security_commands.recv() => {
                match command {
                    Some(command) => handle_command(&owners, &mut channel_tasks, command).await,
                    None => break Ok(()),
                }
            }
            incoming = sessions.recv() => {
                match incoming {
                    Some(incoming) => {
                        spawn_quic_session(
                            &mut session_tasks,
                            incoming,
                            Arc::clone(&quic_metrics),
                            Arc::clone(&reliable_keyframe_capacity),
                        );
                    }
                    None => break Ok(()),
                }
            }
            command = commands.recv() => {
                match command {
                    Some(command) => handle_command(&owners, &mut channel_tasks, command).await,
                    None => break Ok(()),
                }
            }
            _ = sr_timer.tick() => {
                owners.purge_expired_token_channels(crate::clock::now());
                owners.fill_periodic_channel_batch(
                    WORKER_PERIODIC_CHANNEL_VISIT_MAX,
                    &mut periodic_graph_work,
                    &mut periodic_graph_indices,
                );
                while let Some(work) = periodic_graph_work.pop() {
                    let WorkerPeriodicGraphWork {
                        graph,
                        work_limit,
                    } = work;
                    let (mut guard, now) = graph.lock_now();
                    guard.tick_sender_reports(now, work_limit);
                    drop(guard);
                    ensure_publisher_sink_maintenance_pump(
                        &mut channel_tasks,
                        graph,
                    );
                }
            }
            _ = transport_feedback_timer.tick() => {
                owners.fill_transport_feedback_batch(
                    TRANSPORT_CC_FEEDBACK_WORK_MAX,
                    &mut transport_feedback_work,
                    &mut transport_feedback_indices,
                );
                while let Some(work) = transport_feedback_work.pop() {
                    let WorkerTransportFeedbackWork {
                        channel,
                        graph,
                        work_limit,
                    } = work;
                    let (mut guard, now) = graph.lock_now();
                    guard.tick_transport_cc_feedback(&channel, now, work_limit);
                }
            }
        }
    };
    tokio::join!(channel_tasks.shutdown(), session_tasks.shutdown());
    result
}

fn security_request(request: &Request) -> bool {
    matches!(
        request,
        Request::CreateChannel { .. }
            | Request::AddSession { .. }
            | Request::DestroyChannel { .. }
            | Request::RemoveSession { .. }
            | Request::SetSessionPermissions { .. }
            | Request::SetSessionAudience { .. }
    )
}

async fn handle_command(owners: &ChannelOwners, tasks: &mut TaskOwner, command: WorkerCommand) {
    if crate::clock::now() >= command.deadline {
        reject_expired_worker_command(command);
        return;
    }
    if command
        .state
        .compare_exchange(
            WorkerCommandState::Queued as u8,
            WorkerCommandState::Executing as u8,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_err()
    {
        assert_eq!(
            WorkerCommandState::load(&command.state),
            WorkerCommandState::Cancelled
        );
        return;
    }
    let response = dispatch_worker_request(owners, tasks, command.sequence, command.request).await;
    let _ = command.reply.send(response);
    command
        .state
        .store(WorkerCommandState::Completed as u8, Ordering::Release);
}
