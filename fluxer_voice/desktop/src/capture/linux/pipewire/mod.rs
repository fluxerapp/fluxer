// SPDX-License-Identifier: AGPL-3.0-or-later

mod buffers;
mod convert;
mod nodes;
mod pod;
mod runtime;

use std::os::fd::OwnedFd;
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::mpsc::{RecvTimeoutError, sync_channel};
use std::sync::{Arc, Mutex, MutexGuard};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use pipewire as pw;

use super::dmabuf::DmabufFeedback;
use super::events::EventGate;
use super::formats::{BufferTransport, CaptureFormat, DmabufPolicy, FrameColor};
use super::frame::SinkOutcome;
use super::geometry::{CaptureGeometry, FrameSize};
use super::pool::FramePool;
use super::sink::LinuxFrameSink;
use super::staging::staging_bytes_max;

pub use self::buffers::BufferRelease;
pub use self::nodes::list_video_sources;

const READY_TIMEOUT: Duration = Duration::from_secs(5);
const SHUTDOWN_TIMEOUT: Duration = Duration::from_secs(2);
const JOIN_POLL_INTERVAL: Duration = Duration::from_millis(2);
const CAPTURES_MAX: usize = 3;
const DETACHED_WORKERS_MAX: usize = 3;

static ACTIVE_CAPTURES: AtomicUsize = AtomicUsize::new(0);
static DETACHED_WORKERS: AtomicUsize = AtomicUsize::new(0);

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PipeWireError {
    DaemonUnreachable,
    Busy,
    Spawn(String),
    Negotiate(String),
    ClosedDuringNegotiation,
    ReadyTimeout,
    WorkerExited,
    Shutdown,
}

impl std::fmt::Display for PipeWireError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::DaemonUnreachable => {
                formatter.write_str("the PipeWire remote from the portal is unreachable")
            }
            Self::Busy => {
                formatter.write_str("too many PipeWire screen captures are running or stuck")
            }
            Self::Spawn(reason) => write!(
                formatter,
                "a PipeWire capture thread failed to start: {reason}"
            ),
            Self::Negotiate(reason) => {
                write!(formatter, "PipeWire format negotiation failed: {reason}")
            }
            Self::ClosedDuringNegotiation => formatter.write_str(
                "PipeWire format negotiation failed: the PipeWire node closed during negotiation",
            ),
            Self::ReadyTimeout => {
                formatter.write_str("the PipeWire stream did not start streaming in time")
            }
            Self::WorkerExited => {
                formatter.write_str("the PipeWire capture thread exited before streaming")
            }
            Self::Shutdown => formatter.write_str("a PipeWire capture thread did not stop in time"),
        }
    }
}

impl std::error::Error for PipeWireError {}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NegotiatedFormat {
    pub transport: BufferTransport,
    pub format: CaptureFormat,
    pub size: FrameSize,
    pub delivered: FrameSize,
    pub frame_rate: u32,
    pub modifier: Option<u64>,
    pub color: FrameColor,
    pub tone_map: Option<FrameColor>,
}

#[derive(Default)]
pub(super) struct Counters {
    delivered: AtomicU64,
    coalesced: AtomicU64,
    rejected_by_sink: AtomicU64,
    dropped_stale: AtomicU64,
    dropped_staging_busy: AtomicU64,
    dropped_pool_exhausted: AtomicU64,
    dropped_oversized: AtomicU64,
    rejected_invalid: AtomicU64,
    timestamps_synthesised: AtomicU64,
    renegotiations: AtomicU64,
    crop_resizes: AtomicU64,
}

impl Counters {
    fn bump(counter: &AtomicU64) {
        counter.fetch_add(1, Ordering::Relaxed);
    }

    fn record(&self, outcome: SinkOutcome) {
        match outcome {
            SinkOutcome::Accepted => Self::bump(&self.delivered),
            SinkOutcome::Coalesced => Self::bump(&self.coalesced),
            SinkOutcome::Rejected => Self::bump(&self.rejected_by_sink),
        }
    }

    fn snapshot(&self) -> CaptureCounters {
        let load = |counter: &AtomicU64| counter.load(Ordering::Relaxed);
        CaptureCounters {
            delivered: load(&self.delivered),
            coalesced: load(&self.coalesced),
            rejected_by_sink: load(&self.rejected_by_sink),
            dropped_stale: load(&self.dropped_stale),
            dropped_staging_busy: load(&self.dropped_staging_busy),
            dropped_pool_exhausted: load(&self.dropped_pool_exhausted),
            dropped_oversized: load(&self.dropped_oversized),
            rejected_invalid: load(&self.rejected_invalid),
            timestamps_synthesised: load(&self.timestamps_synthesised),
            renegotiations: load(&self.renegotiations),
            crop_resizes: load(&self.crop_resizes),
        }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct CaptureCounters {
    pub delivered: u64,
    pub coalesced: u64,
    pub rejected_by_sink: u64,
    pub dropped_stale: u64,
    pub dropped_staging_busy: u64,
    pub dropped_pool_exhausted: u64,
    pub dropped_oversized: u64,
    pub rejected_invalid: u64,
    pub timestamps_synthesised: u64,
    pub renegotiations: u64,
    pub crop_resizes: u64,
}

pub(super) struct Shared {
    running: AtomicBool,
    counters: Counters,
    negotiated: Mutex<Option<NegotiatedFormat>>,
}

impl Shared {
    fn negotiated(&self) -> MutexGuard<'_, Option<NegotiatedFormat>> {
        self.negotiated
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }
}

#[derive(Debug)]
pub enum PipeWireRemote {
    Portal(OwnedFd),
    Session,
}

pub struct PipeWireRequest {
    pub remote: PipeWireRemote,
    pub node_id: u32,
    pub frame_rate: u32,
    pub geometry: CaptureGeometry,
    pub dmabuf: DmabufPolicy,
    pub sink: Arc<dyn LinuxFrameSink>,
    pub gate: EventGate,
}

pub(super) enum Command {
    Stop,
    SourceClosed,
    Dmabuf(DmabufFeedback),
}

#[derive(Clone)]
pub struct SourceClosedNotifier {
    commands: pw::channel::Sender<Command>,
}

impl SourceClosedNotifier {
    pub fn notify(&self) {
        let _ = self.commands.send(Command::SourceClosed);
    }
}

struct CaptureSlot;

impl CaptureSlot {
    fn claim() -> Result<Self, PipeWireError> {
        if DETACHED_WORKERS.load(Ordering::Acquire) >= DETACHED_WORKERS_MAX {
            return Err(PipeWireError::Busy);
        }
        ACTIVE_CAPTURES
            .try_update(Ordering::AcqRel, Ordering::Acquire, |active| {
                (active < CAPTURES_MAX).then_some(active + 1)
            })
            .map_err(|_| PipeWireError::Busy)?;
        Ok(Self)
    }
}

impl Drop for CaptureSlot {
    fn drop(&mut self) {
        let previous = ACTIVE_CAPTURES.fetch_sub(1, Ordering::AcqRel);
        assert!(previous > 0, "a capture slot was released twice");
    }
}

pub struct PipeWireCapture {
    commands: pw::channel::Sender<Command>,
    shared: Arc<Shared>,
    capture_thread: Option<JoinHandle<()>>,
    convert_thread: Option<JoinHandle<()>>,
    _slot: CaptureSlot,
}

fn join_until(thread: JoinHandle<()>, deadline: Instant) -> bool {
    while !thread.is_finished() {
        let Some(remaining) = deadline.checked_duration_since(Instant::now()) else {
            DETACHED_WORKERS.fetch_add(1, Ordering::AcqRel);
            thread::spawn(move || {
                let _ = thread.join();
                DETACHED_WORKERS.fetch_sub(1, Ordering::AcqRel);
            });
            return false;
        };
        thread::park_timeout(remaining.min(JOIN_POLL_INTERVAL));
    }
    thread.join().is_ok()
}

impl PipeWireCapture {
    pub fn open(request: PipeWireRequest) -> Result<(Self, NegotiatedFormat), PipeWireError> {
        request
            .dmabuf
            .validate()
            .map_err(|error| PipeWireError::Negotiate(error.to_string()))?;
        let slot = CaptureSlot::claim()?;
        let shared = Arc::new(Shared {
            running: AtomicBool::new(true),
            counters: Counters::default(),
            negotiated: Mutex::new(None),
        });
        let overflow = || PipeWireError::Negotiate("the delivered frame size overflows".to_owned());
        let output_bytes = request
            .geometry
            .delivered_nv12_bytes_max()
            .ok_or_else(overflow)?;
        let staging_bytes = staging_bytes_max(&request.geometry).ok_or_else(overflow)?;
        let pool = FramePool::new(output_bytes, staging_bytes)
            .map_err(|error| PipeWireError::Negotiate(error.to_string()))?;
        let convert = convert::spawn_convert_worker(
            pool,
            staging_bytes,
            Arc::clone(&request.sink),
            Arc::clone(&shared),
        )
        .map_err(|error| PipeWireError::Spawn(error.to_string()))?;
        let (commands, command_rx) = pw::channel::channel::<Command>();
        let (ready_tx, ready_rx) = sync_channel(1);
        let worker = runtime::Worker {
            remote: request.remote,
            node_id: request.node_id,
            frame_rate: request.frame_rate,
            geometry: request.geometry,
            dmabuf: request.dmabuf,
            sink: request.sink,
            gate: request.gate,
            shared: Arc::clone(&shared),
            staging: convert.producer,
            commands: command_rx,
            feedback: commands.clone(),
            ready: ready_tx,
        };
        let capture_thread = match thread::Builder::new()
            .name("fluxer-voice-pw-capture".to_owned())
            .spawn(move || runtime::run(worker))
        {
            Ok(thread) => thread,
            Err(error) => {
                shared.running.store(false, Ordering::Release);
                join_until(convert.thread, Instant::now() + SHUTDOWN_TIMEOUT);
                return Err(PipeWireError::Spawn(error.to_string()));
            }
        };
        let mut capture = Self {
            commands,
            shared,
            capture_thread: Some(capture_thread),
            convert_thread: Some(convert.thread),
            _slot: slot,
        };
        let ready = match ready_rx.recv_timeout(READY_TIMEOUT) {
            Ok(result) => result,
            Err(RecvTimeoutError::Timeout) => Err(PipeWireError::ReadyTimeout),
            Err(RecvTimeoutError::Disconnected) => Err(PipeWireError::WorkerExited),
        };
        match ready {
            Ok(negotiated) => Ok((capture, negotiated)),
            Err(error) => {
                capture.stop()?;
                Err(error)
            }
        }
    }

    pub fn source_closed_notifier(&self) -> SourceClosedNotifier {
        SourceClosedNotifier {
            commands: self.commands.clone(),
        }
    }

    pub fn negotiated(&self) -> Option<NegotiatedFormat> {
        *self.shared.negotiated()
    }

    pub fn dmabuf_feedback(&self, feedback: DmabufFeedback) {
        let _ = self.commands.send(Command::Dmabuf(feedback));
    }

    pub fn counters(&self) -> CaptureCounters {
        self.shared.counters.snapshot()
    }

    pub fn is_running(&self) -> bool {
        self.shared.running.load(Ordering::Acquire)
    }

    pub fn stop(&mut self) -> Result<(), PipeWireError> {
        self.shared.running.store(false, Ordering::Release);
        let _ = self.commands.send(Command::Stop);
        let deadline = Instant::now() + SHUTDOWN_TIMEOUT;
        let mut clean = true;
        if let Some(thread) = self.capture_thread.take() {
            clean &= join_until(thread, deadline);
        }
        if let Some(thread) = self.convert_thread.take() {
            clean &= join_until(thread, deadline);
        }
        if !clean {
            return Err(PipeWireError::Shutdown);
        }
        Ok(())
    }
}

impl Drop for PipeWireCapture {
    fn drop(&mut self) {
        if let Err(error) = self.stop() {
            eprintln!("fluxer-voice: PipeWire capture drop: {error}");
        }
    }
}
