// SPDX-License-Identifier: AGPL-3.0-or-later

use std::future::{Future, pending, poll_fn};
use std::net::SocketAddr;
use std::pin::pin;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::task::{Context, Poll, Waker};
use std::time::Duration;

use crossbeam_queue::ArrayQueue;
use fluxer_voice_protocol::quic::protocol::{
    MEDIA_CLIENT_CONTROL_ENDED_CLOSE_CODE, MEDIA_CLIENT_LEAVE_CLOSE_CODE,
};
use tokio::sync::Notify;
use tokio::task::JoinHandle;
use tokio::time::Instant;

use super::quinn::{ConnectError, QuinnTarget, QuinnTransport, Route, StreamInput, transport_end};
use super::{MediaTransport, SendError, TransportEnd, drive, drive_path};
use crate::clock::Micros;
use crate::dave::{DaveBackendFactory, DaveHostThread, HostPoll};
use crate::migrate::{LINK_SLOTS, MoveEvent, PathSlot};
#[cfg(feature = "direct")]
use crate::session::direct::{DirectController, DirectInput, DirectOutput, LinkTransport};
use crate::session::{
    AudioSource, CLIENT_CLOSE_CODE, ClientSession, MediaSession, SessionEvent, client_close_code,
};
use crate::{ClientConfig, MediaProtection};
use zeroize::Zeroizing;

pub use crate::voice::OPUS_PACKET_BYTES_MAX;

pub const AUDIO_FRAMES_QUEUED_MAX: usize = 16;

pub const COMMANDS_QUEUED_MAX: usize = 256;

pub const CLOSE_DRAIN_TIMEOUT: Duration = Duration::from_secs(1);

pub const AUDIO_POLL_ACTIVE: Duration = Duration::from_millis(2);

pub const AUDIO_POLL_IDLE: Duration = Duration::from_millis(20);

pub const AUDIO_IDLE_AFTER: Duration = Duration::from_millis(200);

const DATAGRAMS_PER_PASS_MAX: usize = 64;
const IDLE_DEADLINE: Duration = Duration::from_secs(3_600);
const CONTROL_ENDED_REASON: &[u8] = b"control stream closed";

type Command = Box<dyn FnOnce(&mut ClientSession, Micros) + Send>;

struct AudioFrame {
    source: AudioSource,
    len: usize,
    bytes: [u8; OPUS_PACKET_BYTES_MAX],
}

struct Shared {
    audio: ArrayQueue<AudioFrame>,
    commands: ArrayQueue<Command>,
    close: AtomicBool,
    wake: Notify,
    audio_frames_dropped: AtomicU64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum InputError {
    #[error("driver input queue full")]
    Full,
    #[error("opus packet length {len} must be 1..=1275")]
    PacketLength { len: usize },
}

#[derive(Debug, thiserror::Error)]
#[non_exhaustive]
pub enum DriverError {
    #[error("driver runtime: {0}")]
    Runtime(std::io::Error),
    #[error(transparent)]
    Connect(#[from] ConnectError),
    #[error("media connection not ready in time")]
    NotReady,
}

#[derive(Clone)]
pub struct DriverHandle {
    shared: Arc<Shared>,
}

pub struct DriverInbox {
    shared: Arc<Shared>,
}

#[must_use]
pub fn driver_channel() -> (DriverHandle, DriverInbox) {
    let shared = Arc::new(Shared {
        audio: ArrayQueue::new(AUDIO_FRAMES_QUEUED_MAX),
        commands: ArrayQueue::new(COMMANDS_QUEUED_MAX),
        close: AtomicBool::new(false),
        wake: Notify::new(),
        audio_frames_dropped: AtomicU64::new(0),
    });
    (
        DriverHandle {
            shared: Arc::clone(&shared),
        },
        DriverInbox { shared },
    )
}

impl DriverHandle {
    pub fn push_audio(&self, source: AudioSource, opus: &[u8]) -> Result<(), InputError> {
        if opus.is_empty() || opus.len() > OPUS_PACKET_BYTES_MAX {
            return Err(InputError::PacketLength { len: opus.len() });
        }
        let mut frame = AudioFrame {
            source,
            len: opus.len(),
            bytes: [0; OPUS_PACKET_BYTES_MAX],
        };
        frame.bytes[..opus.len()].copy_from_slice(opus);
        if self.shared.audio.push(frame).is_err() {
            self.shared
                .audio_frames_dropped
                .fetch_add(1, Ordering::Relaxed);
            return Err(InputError::Full);
        }
        Ok(())
    }

    pub fn submit(
        &self,
        command: impl FnOnce(&mut ClientSession, Micros) + Send + 'static,
    ) -> Result<(), InputError> {
        self.shared
            .commands
            .push(Box::new(command))
            .map_err(|_| InputError::Full)?;
        self.shared.wake.notify_one();
        Ok(())
    }

    pub fn close(&self) {
        self.shared.close.store(true, Ordering::Release);
        self.shared.wake.notify_one();
    }

    pub fn wake(&self) {
        self.shared.wake.notify_one();
    }

    #[must_use]
    pub fn audio_frames_dropped(&self) -> u64 {
        self.shared.audio_frames_dropped.load(Ordering::Relaxed)
    }
}

pub trait DriverHost {
    fn on_inputs(&mut self, session: &mut ClientSession, now: Micros) -> bool;

    fn on_event(&mut self, event: SessionEvent);

    fn on_dialled(&mut self, _remote: SocketAddr) {}

    fn on_early(&mut self, _outcome: EarlyOutcome) {}

    fn route(&mut self, _target: &QuinnTarget) -> Option<Route> {
        None
    }

    fn take_move_dial(&mut self) -> Option<MoveDial> {
        None
    }

    #[cfg(feature = "direct")]
    fn take_direct_inputs(&mut self, _inputs: &mut Vec<DirectInput>) {}

    #[cfg(feature = "direct")]
    fn on_direct_output(&mut self, _output: DirectOutput) {}
}

pub struct MoveDial {
    pub slot: PathSlot,
    pub target: QuinnTarget,
    pub setup: Zeroizing<Vec<u8>>,
}

impl std::fmt::Debug for MoveDial {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("MoveDial")
            .field("slot", &self.slot)
            .field("target", &self.target)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EarlyOutcome {
    Adopted,
    Mismatched,
    DialFailed,
    Refused,
}

pub struct EarlyDial {
    target: QuinnTarget,
    ready: Arc<AtomicBool>,
    task: Option<tokio::task::JoinHandle<Result<QuinnTransport, ConnectError>>>,
}

impl EarlyDial {
    #[must_use]
    pub fn target(&self) -> &QuinnTarget {
        &self.target
    }

    #[must_use]
    pub fn is_ready(&self) -> bool {
        self.ready.load(Ordering::Acquire)
    }

    fn take(&mut self) -> tokio::task::JoinHandle<Result<QuinnTransport, ConnectError>> {
        self.task.take().expect("an early dial is adopted once")
    }
}

impl Drop for EarlyDial {
    fn drop(&mut self) {
        if let Some(task) = self.task.take() {
            task.abort();
        }
    }
}

pub struct HostRuntime {
    runtime: tokio::runtime::Runtime,
    unpark: Arc<Notify>,
}

#[derive(Clone)]
pub struct HostUnpark(Arc<Notify>);

impl HostUnpark {
    pub fn unpark(&self) {
        self.0.notify_one();
    }
}

impl HostRuntime {
    pub fn new() -> Result<Self, DriverError> {
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .map_err(DriverError::Runtime)?;
        Ok(Self {
            runtime,
            unpark: Arc::new(Notify::new()),
        })
    }

    #[must_use]
    pub fn unparker(&self) -> HostUnpark {
        HostUnpark(Arc::clone(&self.unpark))
    }

    pub fn park(&self, timeout: Duration) {
        let unpark = Arc::clone(&self.unpark);
        self.runtime.block_on(async move {
            let _ = tokio::time::timeout(timeout, unpark.notified()).await;
        });
    }

    #[must_use]
    pub fn dial_early(&self, target: QuinnTarget, setup: Zeroizing<Vec<u8>>) -> EarlyDial {
        let ready = Arc::new(AtomicBool::new(false));
        let task_ready = Arc::clone(&ready);
        let task_target = target.clone();
        let task = self.runtime.spawn(async move {
            let transport = QuinnTransport::connect_early(&task_target, &setup).await?;
            task_ready.store(true, Ordering::Release);
            Ok(transport)
        });
        EarlyDial {
            target,
            ready,
            task: Some(task),
        }
    }

    pub fn run_hosted<H>(
        &self,
        target: QuinnTarget,
        config: ClientConfig,
        factory: Box<dyn DaveBackendFactory>,
        inbox: DriverInbox,
        host: &mut H,
        early: Option<EarlyDial>,
    ) -> Result<(), DriverError>
    where
        H: DriverHost + ?Sized,
    {
        self.runtime
            .block_on(run_session(target, config, factory, inbox, host, early))
    }
}

struct EventsOnly<F>(F);

impl<F: FnMut(SessionEvent)> DriverHost for EventsOnly<F> {
    fn on_inputs(&mut self, _session: &mut ClientSession, _now: Micros) -> bool {
        false
    }

    fn on_event(&mut self, event: SessionEvent) {
        (self.0)(event);
    }
}

struct Clock {
    origin: Instant,
}

impl Clock {
    fn now(&self) -> Micros {
        Micros(u64::try_from(self.origin.elapsed().as_micros()).unwrap_or(u64::MAX))
    }

    fn instant(&self, at: Micros) -> Instant {
        self.origin + Duration::from_micros(at.0)
    }
}

pub fn run<F>(
    target: QuinnTarget,
    config: ClientConfig,
    factory: Box<dyn DaveBackendFactory>,
    inbox: DriverInbox,
    on_event: F,
) -> Result<(), DriverError>
where
    F: FnMut(SessionEvent),
{
    run_hosted(target, config, factory, inbox, &mut EventsOnly(on_event))
}

pub fn run_hosted<H>(
    target: QuinnTarget,
    config: ClientConfig,
    factory: Box<dyn DaveBackendFactory>,
    inbox: DriverInbox,
    host: &mut H,
) -> Result<(), DriverError>
where
    H: DriverHost + ?Sized,
{
    HostRuntime::new()?.run_hosted(target, config, factory, inbox, host, None)
}

enum Dial {
    Ready(Box<QuinnTransport>),
    Failed(ConnectError),
    Ended(Result<(), DriverError>),
}

enum Run {
    Ended,
    EarlyLost,
    Detached,
}

struct Moving {
    slot: PathSlot,
    generation: u64,
    transport: Box<QuinnTransport>,
}

#[cfg(not(feature = "direct"))]
enum LinkTransport {}

const LINK_CLOSE_CODE: u32 = 0;

fn retire_link(transport: Box<QuinnTransport>) {
    drop(tokio::spawn(transport.shut_down(
        LINK_CLOSE_CODE,
        b"",
        CLOSE_DRAIN_TIMEOUT,
    )));
}

type Links = [Option<LinkTransport>; LINK_SLOTS];

#[cfg(feature = "direct")]
fn link_connections(links: &Links) -> [Option<::quinn::Connection>; LINK_SLOTS] {
    links.each_ref().map(|link| {
        link.as_ref()
            .map(|link| link.transport.connection().clone())
    })
}

#[cfg(not(feature = "direct"))]
fn link_connections(_links: &Links) -> [Option<::quinn::Connection>; LINK_SLOTS] {
    [const { None }; LINK_SLOTS]
}

#[cfg(feature = "direct")]
fn poll_link_streams(links: &mut Links, cx: &mut Context<'_>) -> Poll<(usize, StreamInput)> {
    for (index, link) in links.iter_mut().enumerate() {
        if let Some(link) = link.as_mut()
            && let Poll::Ready(input) = link.transport.poll_streams(cx)
        {
            return Poll::Ready((index, input));
        }
    }
    Poll::Pending
}

#[cfg(not(feature = "direct"))]
fn poll_link_streams(_links: &mut Links, _cx: &mut Context<'_>) -> Poll<(usize, StreamInput)> {
    Poll::Pending
}

struct Dialing {
    slot: PathSlot,
    generation: u64,
    task: JoinHandle<Result<QuinnTransport, ConnectError>>,
}

impl Drop for Dialing {
    fn drop(&mut self) {
        self.task.abort();
    }
}

fn retire(transport: QuinnTransport) {
    drop(tokio::spawn(transport.shut_down(
        MEDIA_CLIENT_LEAVE_CLOSE_CODE,
        b"",
        CLOSE_DRAIN_TIMEOUT,
    )));
}

struct HeldDial {
    generation: u64,
    dial: MoveDial,
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct Released {
    slot: PathSlot,
    generation: u64,
}

impl Released {
    fn names(self, slot: PathSlot, generation: u64) -> bool {
        self.slot == slot && self.generation == generation
    }
}

struct Driver<'h, H: ?Sized> {
    session: ClientSession,
    clock: Clock,
    shared: Arc<Shared>,
    host: &'h mut H,
    connected: bool,
    ended: Option<TransportEnd>,
    audio_last_taken: Option<Instant>,
    primary: PathSlot,
    move_dial: Option<HeldDial>,
    released: Vec<Released>,
    detached: bool,
    dave_host: Option<DaveHostThread>,
    #[cfg(feature = "direct")]
    direct: DirectController,
    #[cfg(not(feature = "direct"))]
    direct: (),
    #[cfg(feature = "direct")]
    direct_inputs: Vec<DirectInput>,
    #[cfg(feature = "direct")]
    network: HostedNetwork,
    #[cfg(not(feature = "direct"))]
    network: (),
}

#[cfg(feature = "direct")]
#[derive(Debug, Default)]
struct HostedNetwork {
    monitor: Option<crate::direct::netmon::NetworkSubscription>,
    route: Option<(SocketAddr, Option<std::net::IpAddr>)>,
}

impl<H: DriverHost + ?Sized> Driver<'_, H> {
    #[cfg(feature = "direct")]
    fn take_direct(&mut self) {
        self.host.take_direct_inputs(&mut self.direct_inputs);
        let mut inputs = std::mem::take(&mut self.direct_inputs);
        for input in inputs.drain(..) {
            let now = self.clock.now();
            self.direct.apply(input, &mut self.session, now);
        }
        self.direct_inputs = inputs;
        if self.network.monitor.is_none() && self.direct.engaged() {
            let monitor = crate::direct::netmon::NetworkSubscription::subscribe();
            if monitor.active() {
                self.network.monitor = Some(monitor);
            }
        }
        self.emit_direct();
    }

    #[cfg(not(feature = "direct"))]
    fn take_direct(&mut self) {}

    #[cfg(feature = "direct")]
    fn track_hosted_route(&mut self, transport: &QuinnTransport) {
        if self.network.monitor.is_none() {
            return;
        }
        let remote = transport.connection().remote_address();
        if self.network.route.is_none_or(|(known, _)| known != remote) {
            self.network.route = Some((
                remote,
                crate::direct::interfaces::default_route_source(remote),
            ));
        }
        if self.direct.rebind_deadline().is_some() {
            self.direct.check_rebound(transport.datagrams_received());
            self.emit_direct();
        }
    }

    #[cfg(not(feature = "direct"))]
    fn track_hosted_route(&mut self, _transport: &QuinnTransport) {}

    #[cfg(feature = "direct")]
    fn on_network_change(&mut self, changed: bool, transport: &mut QuinnTransport) {
        if !changed {
            self.network.monitor = None;
            return;
        }
        self.direct.on_network_change();
        let remote = transport.connection().remote_address();
        let source = crate::direct::interfaces::default_route_source(remote);
        let known = self
            .network
            .route
            .filter(|(known, _)| *known == remote)
            .and_then(|(_, source)| source);
        if source.is_some() && source != known {
            let received = transport.datagrams_received();
            if transport.rebind_hosted().unwrap_or(false) {
                self.network.route = Some((remote, source));
                self.direct.hosted_rebinding(received);
            }
        }
        self.emit_direct();
    }

    #[cfg(not(feature = "direct"))]
    fn on_network_change(&mut self, _changed: bool, _transport: &mut QuinnTransport) {}

    #[cfg(feature = "direct")]
    fn emit_direct(&mut self) {
        while let Some(output) = self.direct.poll_output() {
            self.host.on_direct_output(output);
        }
    }

    #[cfg(feature = "direct")]
    fn on_direct_event(
        &mut self,
        event: Option<(crate::direct::link::LinkKey, crate::direct::link::LinkEvent)>,
    ) {
        if let Some((key, event)) = event {
            let now = self.clock.now();
            self.direct.on_event(key, event, &mut self.session, now);
        }
        self.emit_direct();
    }

    #[cfg(not(feature = "direct"))]
    fn on_direct_event(&mut self, _event: Option<((), ())>) {}

    #[cfg(feature = "direct")]
    fn settle_links(&mut self, links: &mut Links) {
        while let Some((token, failure)) = self.session.take_link_failure() {
            let now = self.clock.now();
            self.direct
                .on_link_failure(token, failure, &mut self.session, now);
        }
        while let Some(token) = self.direct.take_released() {
            for link in links.iter_mut() {
                if link.as_ref().is_some_and(|held| held.token == token)
                    && let Some(released) = link.take()
                {
                    retire_link(released.transport);
                }
            }
        }
        while let Some(adopted) = self.direct.take_handoff() {
            if !self.session.link_live(adopted.token) {
                retire_link(adopted.transport);
                continue;
            }
            match links.iter_mut().find(|link| link.is_none()) {
                Some(free) => *free = Some(adopted),
                None => retire_link(adopted.transport),
            }
        }
        for link in links.iter_mut() {
            if link
                .as_ref()
                .is_some_and(|held| !self.session.link_live(held.token))
                && let Some(stale) = link.take()
            {
                retire_link(stale.transport);
            }
        }
        self.emit_direct();
    }

    #[cfg(not(feature = "direct"))]
    fn settle_links(&mut self, _links: &mut Links) {}

    #[cfg(feature = "direct")]
    fn link_lost(&mut self, links: &mut Links, index: usize) {
        let Some(lost) = links[index].take() else {
            return;
        };
        let now = self.clock.now();
        self.direct
            .on_link_transport_closed(lost.token, &mut self.session, now);
        retire_link(lost.transport);
        self.settle_links(links);
    }

    #[cfg(feature = "direct")]
    fn drive_links(&mut self, links: &mut Links) {
        for index in 0..LINK_SLOTS {
            let Some(held) = links[index].as_mut() else {
                continue;
            };
            let token = held.token;
            self.session
                .set_link_rtt(token, held.transport.connection().rtt());
            if drive_link(&mut self.session, token, &mut held.transport) == Err(SendError::Closed) {
                self.link_lost(links, index);
            }
        }
    }

    #[cfg(not(feature = "direct"))]
    fn drive_links(&mut self, _links: &mut Links) {}

    #[cfg(feature = "direct")]
    fn on_link_datagram(
        &mut self,
        links: &mut Links,
        index: usize,
        datagram: Result<bytes::Bytes, ::quinn::ConnectionError>,
    ) {
        let Some(token) = links[index].as_ref().map(|held| held.token) else {
            return;
        };
        match datagram {
            Ok(bytes) => {
                let now = self.clock.now();
                self.session.on_link_datagram(token, &bytes, now);
            }
            Err(_) => self.link_lost(links, index),
        }
    }

    #[cfg(not(feature = "direct"))]
    fn on_link_datagram(
        &mut self,
        _links: &mut Links,
        _index: usize,
        _datagram: Result<bytes::Bytes, ::quinn::ConnectionError>,
    ) {
    }

    #[cfg(feature = "direct")]
    fn on_link_uni(
        &mut self,
        links: &mut Links,
        index: usize,
        stream: Result<::quinn::RecvStream, ::quinn::ConnectionError>,
    ) {
        match stream {
            Ok(stream) => {
                if let Some(held) = links[index].as_mut() {
                    held.transport.accept_keyframe_stream(stream);
                }
            }
            Err(_) => self.link_lost(links, index),
        }
    }

    #[cfg(not(feature = "direct"))]
    fn on_link_uni(
        &mut self,
        _links: &mut Links,
        _index: usize,
        _stream: Result<::quinn::RecvStream, ::quinn::ConnectionError>,
    ) {
    }

    #[cfg(feature = "direct")]
    fn on_link_input(&mut self, links: &mut Links, index: usize, input: StreamInput) {
        let Some(held) = links[index].as_mut() else {
            return;
        };
        let token = held.token;
        let now = self.clock.now();
        match input {
            StreamInput::Control(_) => {
                self.session
                    .on_link_control_bytes(token, held.transport.received(), now);
            }
            StreamInput::Keyframe { id, fin, .. } => {
                self.session.on_link_keyframe_stream(
                    token,
                    id,
                    held.transport.received(),
                    fin,
                    now,
                );
            }
            StreamInput::Flushed => {}
            StreamInput::ControlEnded => self.link_lost(links, index),
        }
        self.settle_links(links);
    }

    #[cfg(not(feature = "direct"))]
    fn on_link_input(&mut self, _links: &mut Links, _index: usize, _input: StreamInput) {}

    fn take_inputs(&mut self) {
        if self.shared.close.swap(false, Ordering::AcqRel) {
            self.session.close(self.clock.now());
        }
        let mut taken = 0;
        while taken < AUDIO_FRAMES_QUEUED_MAX {
            let Some(frame) = self.shared.audio.pop() else {
                break;
            };
            let now = self.clock.now();
            let _ = self
                .session
                .push_audio_frame(frame.source, &frame.bytes[..frame.len], now);
            taken += 1;
        }
        while let Some(command) = self.shared.commands.pop() {
            let now = self.clock.now();
            command(&mut self.session, now);
        }
        self.take_dave_effects();
        self.take_direct();
        let now = self.clock.now();
        let host_audio = self.host.on_inputs(&mut self.session, now);
        if taken > 0 || host_audio {
            self.audio_last_taken = Some(Instant::now());
        }
        if let Some(dial) = self.host.take_move_dial() {
            self.move_dial = Some(HeldDial {
                generation: self.session.move_generation(),
                dial,
            });
        }
    }

    fn take_dave_effects(&mut self) {
        while let Some(host) = self.dave_host.as_ref() {
            let lost = match host.poll() {
                HostPoll::Idle => return,
                HostPoll::Effects(effects) => self
                    .session
                    .on_dave_effects(effects, self.clock.now())
                    .is_err(),
                HostPoll::Lost => true,
            };
            if lost {
                self.dave_host = None;
                self.session.on_dave_host_lost(self.clock.now());
            }
        }
    }

    fn emit_events(&mut self) {
        while let Some(event) = self.session.poll_event() {
            if let SessionEvent::DaveJob { job } = event {
                if let Some(host) = &self.dave_host {
                    host.send(job);
                }
                continue;
            }
            match &event {
                SessionEvent::Connected { .. } => self.connected = true,
                SessionEvent::Ended(end) => self.ended = Some(*end),
                SessionEvent::Move(MoveEvent::Aborted {
                    slot, generation, ..
                }) => self.released.push(Released {
                    slot: *slot,
                    generation: *generation,
                }),
                SessionEvent::Move(MoveEvent::Detached { .. }) => self.detached = true,
                _ => {}
            }
            self.host.on_event(event);
        }
    }

    fn start_move_dial(&mut self, dialing: &mut Option<Dialing>, moving: &Option<Moving>) {
        let startable = self
            .move_dial
            .as_ref()
            .is_some_and(|held| held.dial.slot != self.primary);
        if !startable || dialing.is_some() || moving.is_some() {
            return;
        }
        let Some(HeldDial {
            generation,
            dial:
                MoveDial {
                    slot,
                    target,
                    setup,
                },
        }) = self.move_dial.take()
        else {
            return;
        };
        let route = self.host.route(&target);
        let task =
            tokio::spawn(
                async move { QuinnTransport::connect_early_via(&target, route, &setup).await },
            );
        *dialing = Some(Dialing {
            slot,
            generation,
            task,
        });
    }

    fn report_rtts(&mut self, connection: &::quinn::Connection, moving: &Option<Moving>) {
        self.session.set_path_rtt(self.primary, connection.rtt());
        if let Some(moving) = moving {
            self.session
                .set_path_rtt(moving.slot, moving.transport.connection().rtt());
        }
    }

    fn drive_moving(&mut self, moving: &mut Option<Moving>) {
        let Some(Moving {
            slot, transport, ..
        }) = moving.as_mut()
        else {
            return;
        };
        if drive_path(&mut self.session, *slot, &mut **transport) == Err(SendError::Closed) {
            let end = transport.end().unwrap_or(TransportEnd::TransportFailure);
            let now = self.clock.now();
            self.session.on_path_closed(*slot, end, now);
        }
    }

    fn drive_retiring(&mut self, retiring: &mut Option<Moving>) {
        let Some(path) = retiring.as_mut() else {
            return;
        };
        let _ = drive_path(&mut self.session, path.slot, &mut *path.transport);
        let Some(end) = path.transport.end() else {
            return;
        };
        let now = self.clock.now();
        self.session.on_path_closed(path.slot, end, now);
        if let Some(path) = retiring.take() {
            retire(*path.transport);
        }
    }

    fn settle_paths(
        &mut self,
        transport: &mut QuinnTransport,
        moving: &mut Option<Moving>,
        dialing: &mut Option<Dialing>,
        retiring: &mut Option<Moving>,
    ) {
        self.emit_events();
        let primary = self.session.primary_slot();
        if primary != self.primary {
            let old = self.primary;
            self.primary = primary;
            if let Some(Moving {
                slot,
                generation,
                transport: mut promoted,
            }) = moving.take()
            {
                assert_eq!(slot, primary);
                std::mem::swap(transport, &mut *promoted);
                if let Some(previous) = retiring.take() {
                    retire(*previous.transport);
                }
                *retiring = Some(Moving {
                    slot: old,
                    generation,
                    transport: promoted,
                });
                self.drive_retiring(retiring);
            }
        }
        for released in std::mem::take(&mut self.released) {
            if dialing
                .as_ref()
                .is_some_and(|dial| released.names(dial.slot, dial.generation))
            {
                *dialing = None;
            }
            if self
                .move_dial
                .as_ref()
                .is_some_and(|held| released.names(held.dial.slot, held.generation))
            {
                self.move_dial = None;
            }
            if moving
                .as_ref()
                .is_some_and(|path| released.names(path.slot, path.generation))
                && let Some(Moving {
                    slot,
                    transport: mut released,
                    ..
                }) = moving.take()
            {
                let _ = drive_path(&mut self.session, slot, &mut *released);
                retire(*released);
            }
        }
    }

    async fn await_rescue(&mut self) -> Option<MoveDial> {
        loop {
            self.take_inputs();
            self.emit_events();
            if self.ended.is_some() {
                return None;
            }
            if let Some(held) = self.move_dial.take()
                && held.dial.slot == self.primary
            {
                return Some(held.dial);
            }
            let deadline = self.deadline();
            let audio_poll = self.next_audio_poll();
            tokio::select! {
                () = self.shared.wake.notified() => {}
                () = tokio::time::sleep_until(audio_poll) => {}
                () = sleep_until(deadline) => self.on_timeout(),
            }
        }
    }

    fn deadline(&self) -> Option<Instant> {
        self.session.poll_timeout().map(|at| self.clock.instant(at))
    }

    fn next_audio_poll(&self) -> Instant {
        let now = Instant::now();
        let active = self
            .audio_last_taken
            .is_some_and(|last| now.duration_since(last) < AUDIO_IDLE_AFTER);
        now + if active {
            AUDIO_POLL_ACTIVE
        } else {
            AUDIO_POLL_IDLE
        }
    }

    fn on_timeout(&mut self) {
        let now = self.clock.now();
        self.session.on_timeout(now);
    }

    fn take_queued_datagrams(&mut self, connection: &::quinn::Connection) {
        let mut context = Context::from_waker(Waker::noop());
        for _ in 0..DATAGRAMS_PER_PASS_MAX {
            let read = pin!(connection.read_datagram());
            match read.poll(&mut context) {
                Poll::Ready(Ok(bytes)) => {
                    let now = self.clock.now();
                    self.session.on_datagram(&bytes, now);
                }
                Poll::Ready(Err(error)) => {
                    self.transport_closed(transport_end(error));
                    return;
                }
                Poll::Pending => return,
            }
        }
    }

    fn transport_closed(&mut self, end: TransportEnd) {
        let now = self.clock.now();
        self.session.on_transport_closed(end, now);
    }

    fn transport_lost(&mut self, end: TransportEnd, early: bool) -> bool {
        let now = self.clock.now();
        if early && self.session.on_early_transport_lost(now) {
            return true;
        }
        self.session.on_transport_closed(end, now);
        false
    }

    fn outcome(&self) -> Option<Result<(), DriverError>> {
        match self.ended {
            Some(TransportEnd::MediaUnreachable) if !self.connected => {
                Some(Err(DriverError::NotReady))
            }
            Some(_) => Some(Ok(())),
            None => None,
        }
    }

    async fn dial(
        &mut self,
        connecting: impl Future<Output = Result<QuinnTransport, ConnectError>>,
    ) -> Dial {
        let mut connecting = pin!(connecting);
        loop {
            self.take_inputs();
            self.emit_events();
            if let Some(outcome) = self.outcome() {
                return Dial::Ended(outcome);
            }
            let deadline = self.deadline();
            let audio_poll = self.next_audio_poll();
            tokio::select! {
                connected = &mut connecting => {
                    return match connected {
                        Ok(transport) => Dial::Ready(Box::new(transport)),
                        Err(error) => Dial::Failed(error),
                    };
                }
                () = self.shared.wake.notified() => {}
                () = tokio::time::sleep_until(audio_poll) => {}
                () = sleep_until(deadline) => self.on_timeout(),
            }
        }
    }

    async fn run_connected(&mut self, transport: &mut QuinnTransport, early: bool) -> Run {
        let mut retiring: Option<Moving> = None;
        let run = self.run_paths(transport, early, &mut retiring).await;
        if let Some(path) = retiring.take() {
            let now = self.clock.now();
            self.session
                .on_path_closed(path.slot, TransportEnd::Closed, now);
            retire(*path.transport);
        }
        run
    }

    async fn run_paths(
        &mut self,
        transport: &mut QuinnTransport,
        early: bool,
        retiring: &mut Option<Moving>,
    ) -> Run {
        let mut moving: Option<Moving> = None;
        let mut dialing: Option<Dialing> = None;
        let mut links: Links = [const { None }; LINK_SLOTS];
        let run = self
            .run_paths_with(
                transport,
                early,
                retiring,
                &mut moving,
                &mut dialing,
                &mut links,
            )
            .await;
        for released in links.iter_mut().filter_map(Option::take) {
            #[cfg(feature = "direct")]
            {
                let now = self.clock.now();
                if !matches!(run, Run::Ended) {
                    self.direct.on_link_failure(
                        released.token,
                        crate::session::LinkFailure::Transport,
                        &mut self.session,
                        now,
                    );
                    self.emit_direct();
                }
                self.session.close_link(released.token, now);
                retire_link(released.transport);
            }
            #[cfg(not(feature = "direct"))]
            match released {}
        }
        run
    }

    async fn run_paths_with(
        &mut self,
        transport: &mut QuinnTransport,
        early: bool,
        retiring: &mut Option<Moving>,
        moving: &mut Option<Moving>,
        dialing: &mut Option<Dialing>,
        links: &mut Links,
    ) -> Run {
        let mut audio_sleep = pin!(tokio::time::sleep_until(Instant::now()));
        let mut deadline_sleep = pin!(tokio::time::sleep_until(Instant::now()));
        loop {
            self.settle_paths(transport, moving, dialing, retiring);
            if self.ended.is_none() && std::mem::take(&mut self.detached) {
                return Run::Detached;
            }
            self.take_inputs();
            if self.session.primary_slot() != self.primary {
                continue;
            }
            self.start_move_dial(dialing, moving);
            self.track_hosted_route(transport);
            let connection = transport.connection().clone();
            self.report_rtts(&connection, moving);
            match drive(&mut self.session, transport) {
                Ok(()) | Err(SendError::Full) => {}
                Err(SendError::Closed) => {
                    let end = transport.end().unwrap_or(TransportEnd::TransportFailure);
                    if self.transport_lost(end, early) {
                        return Run::EarlyLost;
                    }
                }
            }
            self.drive_moving(moving);
            self.settle_links(links);
            self.drive_links(links);
            self.drive_retiring(retiring);
            self.settle_paths(transport, moving, dialing, retiring);
            if self.ended.is_some() {
                return Run::Ended;
            }
            if std::mem::take(&mut self.detached) {
                return Run::Detached;
            }
            if self.session.primary_slot() != self.primary {
                continue;
            }
            let connection = transport.connection().clone();
            let moving_connection = moving
                .as_ref()
                .map(|path| path.transport.connection().clone());
            let retiring_connection = retiring
                .as_ref()
                .map(|path| path.transport.connection().clone());
            let [link_a, link_b, link_c] = link_connections(links);
            let rebind_at = rebind_deadline(&self.direct);
            audio_sleep.as_mut().reset(self.next_audio_poll());
            deadline_sleep.as_mut().reset(
                self.deadline()
                    .unwrap_or_else(|| Instant::now() + IDLE_DEADLINE),
            );
            let lost = tokio::select! {
                datagram = connection.read_datagram() => match datagram {
                    Ok(bytes) => {
                        let now = self.clock.now();
                        self.session.on_datagram(&bytes, now);
                        self.take_queued_datagrams(&connection);
                        false
                    }
                    Err(error) => self.transport_lost(transport_end(error), early),
                },
                stream = connection.accept_uni() => match stream {
                    Ok(stream) => {
                        transport.accept_keyframe_stream(stream);
                        false
                    }
                    Err(error) => self.transport_lost(transport_end(error), early),
                },
                input = poll_fn(|cx| transport.poll_streams(cx)) => {
                    let now = self.clock.now();
                    match input {
                        StreamInput::Control(_) => {
                            self.session.on_control_bytes(transport.received(), now);
                            false
                        }
                        StreamInput::Keyframe { id, fin, .. } => {
                            self.session.on_keyframe_stream(id, transport.received(), fin, now);
                            false
                        }
                        StreamInput::Flushed => false,
                        StreamInput::ControlEnded => {
                            let end = transport.end().unwrap_or(TransportEnd::TransportFailure);
                            transport.close(MEDIA_CLIENT_CONTROL_ENDED_CLOSE_CODE, CONTROL_ENDED_REASON);
                            self.transport_lost(end, early)
                        }
                    }
                },
                dialled = poll_fn(|cx| poll_dialing(dialing, cx)) => {
                    let Dialing { slot, generation, .. } = dialing.take().expect("a finished dial was running");
                    let now = self.clock.now();
                    match dialled {
                        Ok(dialled) => {
                            self.host.on_dialled(dialled.connection().remote_address());
                            self.session.on_path_connected(slot, dialled.path_info(), now);
                            *moving = Some(Moving { slot, generation, transport: Box::new(dialled) });
                        }
                        Err(_) => self.session.on_path_closed(slot, TransportEnd::MediaUnreachable, now),
                    }
                    false
                },
                datagram = read_moving_datagram(moving_connection.as_ref()) => {
                    let slot = moving.as_ref().expect("a moving connection was read").slot;
                    let now = self.clock.now();
                    match datagram {
                        Ok(bytes) => self.session.on_path_datagram(slot, &bytes, now),
                        Err(error) => self.session.on_path_closed(slot, transport_end(error), now),
                    }
                    false
                },
                datagram = read_moving_datagram(retiring_connection.as_ref()) => {
                    let slot = retiring.as_ref().expect("a retiring connection was read").slot;
                    let now = self.clock.now();
                    match datagram {
                        Ok(bytes) => self.session.on_path_datagram(slot, &bytes, now),
                        Err(error) => {
                            self.session.on_path_closed(slot, transport_end(error), now);
                            if let Some(path) = retiring.take() {
                                retire(*path.transport);
                            }
                        }
                    }
                    false
                },
                stream = accept_moving_uni(moving_connection.as_ref()) => {
                    let path = moving.as_mut().expect("a moving connection was read");
                    match stream {
                        Ok(stream) => path.transport.accept_keyframe_stream(stream),
                        Err(error) => {
                            let now = self.clock.now();
                            self.session.on_path_closed(path.slot, transport_end(error), now);
                        }
                    }
                    false
                },
                input = poll_fn(|cx| poll_moving_streams(moving, cx)) => {
                    let path = moving.as_mut().expect("a moving connection was polled");
                    let now = self.clock.now();
                    match input {
                        StreamInput::Control(_) => {
                            self.session.on_path_control_bytes(path.slot, path.transport.received(), now);
                        }
                        StreamInput::Keyframe { id, fin, .. } => {
                            self.session.on_path_keyframe_stream(path.slot, id, path.transport.received(), fin, now);
                        }
                        StreamInput::Flushed => {}
                        StreamInput::ControlEnded => {
                            let end = path.transport.end().unwrap_or(TransportEnd::TransportFailure);
                            path.transport.close(MEDIA_CLIENT_CONTROL_ENDED_CLOSE_CODE, CONTROL_ENDED_REASON);
                            self.session.on_path_closed(path.slot, end, now);
                        }
                    }
                    false
                },
                datagram = read_moving_datagram(link_a.as_ref()) => {
                    self.on_link_datagram(links, 0, datagram);
                    false
                },
                datagram = read_moving_datagram(link_b.as_ref()) => {
                    self.on_link_datagram(links, 1, datagram);
                    false
                },
                datagram = read_moving_datagram(link_c.as_ref()) => {
                    self.on_link_datagram(links, 2, datagram);
                    false
                },
                stream = accept_moving_uni(link_a.as_ref()) => {
                    self.on_link_uni(links, 0, stream);
                    false
                },
                stream = accept_moving_uni(link_b.as_ref()) => {
                    self.on_link_uni(links, 1, stream);
                    false
                },
                stream = accept_moving_uni(link_c.as_ref()) => {
                    self.on_link_uni(links, 2, stream);
                    false
                },
                (index, input) = poll_fn(|cx| poll_link_streams(links, cx)) => {
                    self.on_link_input(links, index, input);
                    false
                },
                () = self.shared.wake.notified() => false,
                event = direct_event(&mut self.direct) => {
                    self.on_direct_event(event);
                    false
                },
                changed = network_event(&mut self.network) => {
                    self.on_network_change(changed, transport);
                    false
                },
                () = sleep_until(rebind_at) => false,
                () = &mut audio_sleep => false,
                () = &mut deadline_sleep => {
                    self.on_timeout();
                    false
                }
            };
            if lost {
                return Run::EarlyLost;
            }
        }
    }
}

#[cfg(feature = "direct")]
fn drive_link(
    session: &mut ClientSession,
    token: u64,
    transport: &mut QuinnTransport,
) -> Result<(), SendError> {
    if let Some(pacing_bps) = session.link_pacing_bps(token) {
        transport.set_pacing_bps(pacing_bps);
    }
    if let Some(ecn) = transport.take_ecn() {
        session.on_link_ecn(token, ecn);
    }
    session.set_link_datagram_room(token, transport.datagram_room());
    loop {
        let Some(transmit) = session.poll_link_transmit(token) else {
            return Ok(());
        };
        let (result, datagram) = match transmit {
            super::Transmit::Datagram { bytes, .. } => (transport.send_datagram(bytes), true),
            super::Transmit::Control(bytes) => (transport.write_control(bytes), false),
            super::Transmit::OpenKeyframeStream { id, send_order } => {
                (transport.open_keyframe_stream(id, send_order), false)
            }
            super::Transmit::KeyframeChunk { id, bytes, fin } => {
                (transport.write_keyframe(id, bytes, fin), false)
            }
            super::Transmit::StopKeyframeStream { id } => {
                transport.stop_keyframe_stream(id);
                (Ok(()), false)
            }
            super::Transmit::Close { code, reason } => {
                transport.close(code, reason);
                return Ok(());
            }
        };
        let Err(error) = result else {
            continue;
        };
        session.report_link_send_failure(token, error);
        if datagram && error == SendError::Full {
            continue;
        }
        return Err(error);
    }
}

fn poll_dialing(
    dialing: &mut Option<Dialing>,
    cx: &mut Context<'_>,
) -> Poll<Result<QuinnTransport, ConnectError>> {
    let Some(dial) = dialing.as_mut() else {
        return Poll::Pending;
    };
    match std::pin::Pin::new(&mut dial.task).poll(cx) {
        Poll::Ready(joined) => Poll::Ready(joined.unwrap_or(Err(ConnectError::EarlySetup))),
        Poll::Pending => Poll::Pending,
    }
}

fn poll_moving_streams(moving: &mut Option<Moving>, cx: &mut Context<'_>) -> Poll<StreamInput> {
    match moving.as_mut() {
        Some(path) => path.transport.poll_streams(cx),
        None => Poll::Pending,
    }
}

async fn read_moving_datagram(
    connection: Option<&::quinn::Connection>,
) -> Result<bytes::Bytes, ::quinn::ConnectionError> {
    match connection {
        Some(connection) => connection.read_datagram().await,
        None => pending().await,
    }
}

async fn accept_moving_uni(
    connection: Option<&::quinn::Connection>,
) -> Result<::quinn::RecvStream, ::quinn::ConnectionError> {
    match connection {
        Some(connection) => connection.accept_uni().await,
        None => pending().await,
    }
}

#[cfg(feature = "direct")]
async fn direct_event(
    direct: &mut DirectController,
) -> Option<(crate::direct::link::LinkKey, crate::direct::link::LinkEvent)> {
    direct.next_event().await
}

#[cfg(not(feature = "direct"))]
async fn direct_event(_direct: &mut ()) -> Option<((), ())> {
    pending().await
}

#[cfg(feature = "direct")]
async fn network_event(network: &mut HostedNetwork) -> bool {
    match network.monitor.as_mut() {
        Some(monitor) => monitor.changed().await,
        None => pending().await,
    }
}

#[cfg(not(feature = "direct"))]
async fn network_event(_network: &mut ()) -> bool {
    pending().await
}

#[cfg(feature = "direct")]
fn rebind_deadline(direct: &DirectController) -> Option<Instant> {
    direct.rebind_deadline()
}

#[cfg(not(feature = "direct"))]
fn rebind_deadline(_direct: &()) -> Option<Instant> {
    None
}

async fn sleep_until(deadline: Option<Instant>) {
    match deadline {
        Some(deadline) => tokio::time::sleep_until(deadline).await,
        None => pending().await,
    }
}

fn start_session(
    config: ClientConfig,
    mut factory: Box<dyn DaveBackendFactory>,
    wake: DriverHandle,
    now: Micros,
) -> (ClientSession, Option<DaveHostThread>) {
    let self_user_id = config.local.connection().dave_user_id();
    let hosted = match (config.media_protection, self_user_id) {
        (MediaProtection::Dave, Some(self_user_id)) => {
            factory.spawn_host(self_user_id, Box::new(move || wake.wake()))
        }
        _ => None,
    };
    match hosted {
        Some((host, cipher)) => (
            ClientSession::with_remote_group(config, cipher, now),
            Some(host),
        ),
        None => (ClientSession::new(config, factory, now), None),
    }
}

async fn run_session<H>(
    target: QuinnTarget,
    config: ClientConfig,
    factory: Box<dyn DaveBackendFactory>,
    inbox: DriverInbox,
    host: &mut H,
    early: Option<EarlyDial>,
) -> Result<(), DriverError>
where
    H: DriverHost + ?Sized,
{
    let clock = Clock {
        origin: Instant::now(),
    };
    let wake = DriverHandle {
        shared: Arc::clone(&inbox.shared),
    };
    let (session, dave_host) = start_session(config, factory, wake, clock.now());
    let primary = session.primary_slot();
    let mut driver = Driver {
        session,
        clock,
        shared: inbox.shared,
        host,
        connected: false,
        ended: None,
        audio_last_taken: None,
        primary,
        move_dial: None,
        released: Vec::new(),
        detached: false,
        dave_host,
        #[cfg(feature = "direct")]
        direct: DirectController::new(),
        #[cfg(not(feature = "direct"))]
        direct: (),
        #[cfg(feature = "direct")]
        direct_inputs: Vec::new(),
        #[cfg(feature = "direct")]
        network: HostedNetwork::default(),
        #[cfg(not(feature = "direct"))]
        network: (),
    };
    let mut early = match early {
        Some(dial) if dial.target.same_node(&target) => Some(dial),
        Some(_) => {
            driver.host.on_early(EarlyOutcome::Mismatched);
            None
        }
        None => None,
    };
    let mut rescue: Option<MoveDial> = None;
    let transport = loop {
        let adopting = early.as_mut().map(EarlyDial::take);
        early = None;
        let admitted = adopting.is_some();
        let rescuing = rescue.take();
        let rescued = rescuing.is_some();
        let dialled = match (adopting, rescuing) {
            (_, Some(dial)) => {
                let route = driver.host.route(&dial.target);
                driver
                    .dial(async move {
                        QuinnTransport::connect_early_via(&dial.target, route, &dial.setup).await
                    })
                    .await
            }
            (Some(task), None) => {
                driver
                    .dial(async move { task.await.unwrap_or(Err(ConnectError::EarlySetup)) })
                    .await
            }
            (None, None) => match driver.host.route(&target) {
                Some(route) => {
                    driver
                        .dial(QuinnTransport::connect_routed(&target, route))
                        .await
                }
                None => driver.dial(QuinnTransport::connect(&target)).await,
            },
        };
        let mut transport = match dialled {
            Dial::Ready(transport) => *transport,
            Dial::Ended(outcome) => return outcome,
            Dial::Failed(_) if rescued => match driver.await_rescue().await {
                Some(dial) => {
                    rescue = Some(dial);
                    continue;
                }
                None => return driver.outcome().unwrap_or(Ok(())),
            },
            Dial::Failed(_) if admitted => {
                driver.host.on_early(EarlyOutcome::DialFailed);
                continue;
            }
            Dial::Failed(error) => {
                driver.transport_closed(TransportEnd::MediaUnreachable);
                driver.emit_events();
                return Err(DriverError::Connect(error));
            }
        };
        if admitted && !rescued {
            driver.host.on_early(EarlyOutcome::Adopted);
        }
        if rescued {
            driver.move_dial = None;
        }
        driver
            .host
            .on_dialled(transport.connection().remote_address());
        let now = driver.clock.now();
        if admitted || rescued {
            driver
                .session
                .on_early_connected(transport.path_info(), now);
        } else {
            driver.session.on_connected(transport.path_info(), now);
        }
        match driver.run_connected(&mut transport, admitted).await {
            Run::Ended => break transport,
            Run::EarlyLost => {
                driver.host.on_early(EarlyOutcome::Refused);
                transport
                    .shut_down(CLIENT_CLOSE_CODE, b"", Duration::ZERO)
                    .await;
            }
            Run::Detached => {
                retire(transport);
                match driver.await_rescue().await {
                    Some(dial) => rescue = Some(dial),
                    None => return driver.outcome().unwrap_or(Ok(())),
                }
            }
        }
    };
    let code = driver.ended.map_or(CLIENT_CLOSE_CODE, client_close_code);
    transport.shut_down(code, b"", CLOSE_DRAIN_TIMEOUT).await;
    driver.outcome().unwrap_or(Ok(()))
}
