// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Weak};
#[cfg(any(target_os = "windows", target_os = "linux"))]
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

#[cfg(any(target_os = "windows", target_os = "linux"))]
use crate::rt::QuarantinedWorkers;
#[cfg(any(target_os = "windows", target_os = "linux"))]
use parking_lot::Mutex;
use rtrb::{Consumer, Producer, RingBuffer};

use crate::audio::io::convert::FRAME_SAMPLES_10MS;
#[cfg(target_os = "windows")]
use crate::audio::io::convert::f32_to_i16;
use crate::audio::io::echo_reference::{
    EchoReference, OutputLoopbackSnapshot, OutputLoopbackStatus,
};
#[cfg(target_os = "linux")]
use crate::audio::io::enumerate::{DeviceDirection, default_device_id};
use crate::audio::io::ring::RING_CAP_SAMPLES_MAX;
use crate::audio::io::rt_callback::saturating_add_single_writer;

const OUTPUT_LOOPBACK_RING_CAP_SAMPLES: usize = FRAME_SAMPLES_10MS * 16;
const OUTPUT_LOOPBACK_WINDOW_FRAMES: u32 = 25;
const OUTPUT_LOOPBACK_SLACK_TARGET_SAMPLES: usize = 96;
const OUTPUT_LOOPBACK_SLACK_DEADBAND_SAMPLES: usize = 48;
const OUTPUT_LOOPBACK_SLIP_SAMPLES: usize = 12;
const OUTPUT_LOOPBACK_RESYNC_EXCESS_SAMPLES: usize = 960;
const OUTPUT_LOOPBACK_PACKET_SLACK_MAX_SAMPLES: usize = 2_048;
pub(crate) const OUTPUT_LOOPBACK_PACKET_FRAMES_MAX: usize = 4_800;
const OUTPUT_LOOPBACK_SILENT_WHILE_PLAYING_FRAMES: u32 = 200;
const OUTPUT_LOOPBACK_PLAYOUT_ACTIVE_MEAN_ABS: u32 = 104;
const OUTPUT_LOOPBACK_RETRY_ATTEMPTS_MAX: u32 = 3;
const OUTPUT_LOOPBACK_RETRY_BACKOFF: Duration = Duration::from_secs(5);
const OUTPUT_LOOPBACK_OPEN_TIMEOUT: Duration = Duration::from_secs(2);
const OUTPUT_LOOPBACK_ATTEMPTS_RESET_AFTER: Duration = Duration::from_secs(30);
#[cfg(any(target_os = "windows", target_os = "linux"))]
const OUTPUT_LOOPBACK_WORKER_CONCURRENCY_MAX: usize = 2;
#[cfg(any(target_os = "windows", target_os = "linux"))]
const OUTPUT_LOOPBACK_WORKER_SHUTDOWN_TIMEOUT: Duration = Duration::from_millis(500);
#[cfg(any(target_os = "windows", target_os = "linux"))]
const OUTPUT_LOOPBACK_WORKER_JOIN_POLL_INTERVAL: Duration = Duration::from_millis(5);

const _: () =
    assert!(OUTPUT_LOOPBACK_SLACK_DEADBAND_SAMPLES < OUTPUT_LOOPBACK_SLACK_TARGET_SAMPLES);
const _: () = assert!(OUTPUT_LOOPBACK_SLIP_SAMPLES < OUTPUT_LOOPBACK_SLACK_DEADBAND_SAMPLES);
const _: () = assert!(
    OUTPUT_LOOPBACK_RESYNC_EXCESS_SAMPLES
        > OUTPUT_LOOPBACK_SLACK_TARGET_SAMPLES + OUTPUT_LOOPBACK_SLACK_DEADBAND_SAMPLES
);
const _: () = assert!(
    OUTPUT_LOOPBACK_RING_CAP_SAMPLES
        > OUTPUT_LOOPBACK_RESYNC_EXCESS_SAMPLES + 2 * FRAME_SAMPLES_10MS
);
const _: () = assert!(
    OUTPUT_LOOPBACK_RING_CAP_SAMPLES
        > OUTPUT_LOOPBACK_SLACK_TARGET_SAMPLES
            + OUTPUT_LOOPBACK_PACKET_SLACK_MAX_SAMPLES
            + OUTPUT_LOOPBACK_RESYNC_EXCESS_SAMPLES
            + 2 * FRAME_SAMPLES_10MS
);
const _: () = assert!(OUTPUT_LOOPBACK_PACKET_SLACK_MAX_SAMPLES >= FRAME_SAMPLES_10MS);
const _: () = assert!(
    OUTPUT_LOOPBACK_ATTEMPTS_RESET_AFTER.as_millis() > OUTPUT_LOOPBACK_RETRY_BACKOFF.as_millis()
);
const _: () = assert!(OUTPUT_LOOPBACK_RING_CAP_SAMPLES <= RING_CAP_SAMPLES_MAX);
const _: () = assert!(OUTPUT_LOOPBACK_PACKET_FRAMES_MAX < OUTPUT_LOOPBACK_RING_CAP_SAMPLES);
const _: () = assert!(OUTPUT_LOOPBACK_WINDOW_FRAMES > 0);
const _: () = assert!(OUTPUT_LOOPBACK_RETRY_ATTEMPTS_MAX > 0);
#[cfg(any(target_os = "windows", target_os = "linux"))]
const _: () = assert!(OUTPUT_LOOPBACK_WORKER_CONCURRENCY_MAX > 0);
const _: () = assert!(
    FRAME_SAMPLES_10MS + OUTPUT_LOOPBACK_SLACK_TARGET_SAMPLES < OUTPUT_LOOPBACK_RING_CAP_SAMPLES
);

#[cfg(any(target_os = "windows", target_os = "linux"))]
struct OutputLoopbackWorkerRegistry {
    active: usize,
    quarantine: QuarantinedWorkers,
}

#[cfg(any(target_os = "windows", target_os = "linux"))]
static OUTPUT_LOOPBACK_WORKER_REGISTRY: Mutex<OutputLoopbackWorkerRegistry> =
    Mutex::new(OutputLoopbackWorkerRegistry {
        active: 0,
        quarantine: QuarantinedWorkers::new(OUTPUT_LOOPBACK_WORKER_CONCURRENCY_MAX),
    });

#[cfg(any(target_os = "windows", target_os = "linux"))]
pub(crate) struct OutputLoopbackWorkerClaim;

#[cfg(any(target_os = "windows", target_os = "linux"))]
impl Drop for OutputLoopbackWorkerClaim {
    fn drop(&mut self) {
        let mut registry = OUTPUT_LOOPBACK_WORKER_REGISTRY.lock();
        assert!(registry.active > 0);
        registry.active -= 1;
    }
}

#[cfg(any(target_os = "windows", target_os = "linux"))]
pub(crate) fn claim_output_loopback_worker()
-> Result<OutputLoopbackWorkerClaim, OutputLoopbackFailure> {
    let mut registry = OUTPUT_LOOPBACK_WORKER_REGISTRY.lock();
    registry.quarantine.reap();
    if registry.quarantine.panicked() {
        return Err(OutputLoopbackFailure {
            status: OutputLoopbackStatus::OpenFailed,
            code: None,
            retry: OutputLoopbackRetry::Never,
        });
    }
    if !registry.quarantine.is_empty() || registry.active >= OUTPUT_LOOPBACK_WORKER_CONCURRENCY_MAX
    {
        return Err(OutputLoopbackFailure {
            status: OutputLoopbackStatus::OpenFailed,
            code: None,
            retry: OutputLoopbackRetry::Uncounted,
        });
    }
    registry.active += 1;
    assert!(registry.active <= OUTPUT_LOOPBACK_WORKER_CONCURRENCY_MAX);
    Ok(OutputLoopbackWorkerClaim)
}

#[cfg(any(target_os = "windows", target_os = "linux"))]
pub(crate) fn settle_output_loopback_worker(worker: JoinHandle<()>) {
    let deadline = Instant::now() + OUTPUT_LOOPBACK_WORKER_SHUTDOWN_TIMEOUT;
    while !worker.is_finished() {
        let Some(remaining) = deadline.checked_duration_since(Instant::now()) else {
            eprintln!("audio-io: output loopback worker shutdown timed out");
            OUTPUT_LOOPBACK_WORKER_REGISTRY
                .lock()
                .quarantine
                .admit(worker);
            return;
        };
        thread::park_timeout(remaining.min(OUTPUT_LOOPBACK_WORKER_JOIN_POLL_INTERVAL));
    }
    if worker.join().is_err() {
        eprintln!("audio-io: output loopback worker panicked");
        OUTPUT_LOOPBACK_WORKER_REGISTRY
            .lock()
            .quarantine
            .record_panic();
    }
}

const fn status_is_off(status: OutputLoopbackStatus) -> bool {
    match status {
        OutputLoopbackStatus::AecDisabled
        | OutputLoopbackStatus::NoCaptureReference
        | OutputLoopbackStatus::UnsupportedPlatform
        | OutputLoopbackStatus::NoOutputDevice
        | OutputLoopbackStatus::ExplicitOutputDevice => true,
        #[cfg(feature = "virtual-audio")]
        OutputLoopbackStatus::VirtualAudio => true,
        OutputLoopbackStatus::Opening
        | OutputLoopbackStatus::Active
        | OutputLoopbackStatus::PipewireUnavailable
        | OutputLoopbackStatus::OpenFailed
        | OutputLoopbackStatus::SilentWhilePlaying => false,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum OutputLoopbackRetry {
    Never,
    Counted,
    #[cfg(any(target_os = "windows", target_os = "linux"))]
    Uncounted,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct OutputLoopbackFailure {
    pub(crate) status: OutputLoopbackStatus,
    pub(crate) code: Option<i32>,
    pub(crate) retry: OutputLoopbackRetry,
}

pub(crate) const fn open_failed(code: Option<i32>) -> OutputLoopbackFailure {
    OutputLoopbackFailure {
        status: OutputLoopbackStatus::OpenFailed,
        code,
        retry: OutputLoopbackRetry::Counted,
    }
}

#[derive(Debug, Default)]
pub(crate) struct OutputLoopbackStats {
    underrun_samples: AtomicU64,
    discarded_samples: AtomicU64,
    inserted_samples: AtomicU64,
    dropped_samples: AtomicU64,
    slack_samples: AtomicU64,
    packet_frames_max: AtomicU64,
    draining: AtomicBool,
    unhealthy: AtomicBool,
}

pub(crate) struct OutputLoopbackProducer {
    inner: Producer<i16>,
    stats: Arc<OutputLoopbackStats>,
    packet_frames_max: usize,
}

pub(crate) struct OutputLoopbackConsumer {
    inner: Consumer<i16>,
    stats: Arc<OutputLoopbackStats>,
    draining: bool,
    primed: bool,
    unhealthy: bool,
    window_frames: u32,
    window_min_samples: usize,
    window_received: bool,
    window_underrun_samples: u64,
    pending_insert_samples: usize,
    silent_frames: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum OutputLoopbackFill {
    NotReady,
    Use,
    Unhealthy,
}

pub(crate) fn output_loopback_ring() -> (
    OutputLoopbackProducer,
    OutputLoopbackConsumer,
    Arc<OutputLoopbackStats>,
) {
    let (producer, consumer) = RingBuffer::<i16>::new(OUTPUT_LOOPBACK_RING_CAP_SAMPLES);
    let stats = Arc::new(OutputLoopbackStats::default());
    assert_eq!(producer.slots(), OUTPUT_LOOPBACK_RING_CAP_SAMPLES);
    assert_eq!(consumer.slots(), 0);
    (
        OutputLoopbackProducer {
            inner: producer,
            stats: Arc::clone(&stats),
            packet_frames_max: 0,
        },
        OutputLoopbackConsumer {
            inner: consumer,
            stats: Arc::clone(&stats),
            draining: false,
            primed: false,
            unhealthy: false,
            window_frames: 0,
            window_min_samples: OUTPUT_LOOPBACK_RING_CAP_SAMPLES,
            window_received: false,
            window_underrun_samples: 0,
            pending_insert_samples: 0,
            silent_frames: 0,
        },
        stats,
    )
}

impl OutputLoopbackProducer {
    pub(crate) fn push_mono_i16(&mut self, samples: &[i16]) {
        assert!(samples.len() <= OUTPUT_LOOPBACK_PACKET_FRAMES_MAX);
        let (written, remainder) = self.inner.push_partial_slice(samples);
        assert_eq!(written.len() + remainder.len(), samples.len());
        let dropped = remainder.len();
        self.record_packet(samples.len(), dropped);
    }

    #[cfg(target_os = "windows")]
    pub(crate) fn push_stereo_f32(&mut self, interleaved: &[f32]) {
        assert!(interleaved.len().is_multiple_of(2));
        let frames = interleaved.len() / 2;
        assert!(frames <= OUTPUT_LOOPBACK_PACKET_FRAMES_MAX);
        let writable = frames.min(self.inner.slots());
        if writable > 0 {
            let chunk = self
                .inner
                .write_chunk_uninit(writable)
                .expect("output loopback slots guarantee chunk capacity");
            let written = chunk.fill_from_iter(
                interleaved
                    .as_chunks::<2>()
                    .0
                    .iter()
                    .map(|pair| f32_to_i16((pair[0] + pair[1]) * 0.5)),
            );
            assert_eq!(written, writable);
        }
        self.record_packet(frames, frames - writable);
    }

    fn record_packet(&mut self, frames: usize, dropped: usize) {
        assert!(frames <= OUTPUT_LOOPBACK_PACKET_FRAMES_MAX);
        assert!(dropped <= frames);
        if frames > self.packet_frames_max {
            self.packet_frames_max = frames;
            self.stats
                .packet_frames_max
                .store(frames as u64, Ordering::Relaxed);
        }
        if dropped > 0 && self.stats.draining.load(Ordering::Relaxed) {
            saturating_add_single_writer(&self.stats.dropped_samples, dropped as u64);
        }
    }
}

impl OutputLoopbackConsumer {
    pub(crate) fn fill_frame(
        &mut self,
        out: &mut [i16; FRAME_SAMPLES_10MS],
        playout: Option<&[i16; FRAME_SAMPLES_10MS]>,
    ) -> OutputLoopbackFill {
        if !self.draining {
            self.draining = true;
            self.stats.draining.store(true, Ordering::Relaxed);
        }
        self.close_complete_window();
        if !self.primed {
            let primed = self.prime();
            if !primed {
                out.fill(0);
                if self.record_health(out, playout) {
                    return OutputLoopbackFill::Unhealthy;
                }
                return OutputLoopbackFill::NotReady;
            }
        }
        assert!(self.primed);
        let available = self.available();
        self.window_frames += 1;
        assert!(self.window_frames <= OUTPUT_LOOPBACK_WINDOW_FRAMES);
        if available > 0 {
            self.window_received = true;
        }
        let residual = self.pop_frame(out, available);
        self.window_min_samples = self.window_min_samples.min(residual);
        if self.record_health(out, playout) {
            return OutputLoopbackFill::Unhealthy;
        }
        OutputLoopbackFill::Use
    }

    fn available(&self) -> usize {
        let slots = self.inner.slots();
        assert!(slots <= OUTPUT_LOOPBACK_RING_CAP_SAMPLES);
        slots
    }

    fn slack_target(&self) -> usize {
        let packet_frames = self.stats.packet_frames_max.load(Ordering::Relaxed) as usize;
        assert!(packet_frames <= OUTPUT_LOOPBACK_PACKET_FRAMES_MAX);
        if packet_frames < FRAME_SAMPLES_10MS {
            return OUTPUT_LOOPBACK_SLACK_TARGET_SAMPLES;
        }
        OUTPUT_LOOPBACK_SLACK_TARGET_SAMPLES
            + packet_frames.min(OUTPUT_LOOPBACK_PACKET_SLACK_MAX_SAMPLES)
    }

    fn prime(&mut self) -> bool {
        assert!(!self.primed);
        assert_eq!(self.pending_insert_samples, 0);
        let available = self.available();
        if available == 0 {
            return false;
        }
        self.primed = true;
        let retained = FRAME_SAMPLES_10MS + self.slack_target();
        if available > retained + OUTPUT_LOOPBACK_RESYNC_EXCESS_SAMPLES {
            self.discard(available - retained);
        } else if available < retained {
            self.pending_insert_samples = retained - available;
        }
        true
    }

    fn restart(&mut self) {
        saturating_add_single_writer(&self.stats.underrun_samples, self.window_underrun_samples);
        self.primed = false;
        self.window_frames = 0;
        self.window_min_samples = OUTPUT_LOOPBACK_RING_CAP_SAMPLES;
        self.window_received = false;
        self.window_underrun_samples = 0;
        self.pending_insert_samples = 0;
    }

    fn close_complete_window(&mut self) {
        assert!(self.window_frames <= OUTPUT_LOOPBACK_WINDOW_FRAMES);
        if self.window_frames < OUTPUT_LOOPBACK_WINDOW_FRAMES {
            return;
        }
        if self.window_received {
            self.steer_slack(self.window_min_samples);
            saturating_add_single_writer(
                &self.stats.underrun_samples,
                self.window_underrun_samples,
            );
        }
        self.window_frames = 0;
        self.window_min_samples = OUTPUT_LOOPBACK_RING_CAP_SAMPLES;
        self.window_received = false;
        self.window_underrun_samples = 0;
    }

    fn steer_slack(&mut self, window_min_samples: usize) {
        assert!(window_min_samples <= OUTPUT_LOOPBACK_RING_CAP_SAMPLES);
        assert_eq!(self.pending_insert_samples, 0);
        self.stats
            .slack_samples
            .store(window_min_samples as u64, Ordering::Relaxed);
        let target = self.slack_target();
        if window_min_samples >= target + OUTPUT_LOOPBACK_RESYNC_EXCESS_SAMPLES {
            self.discard(window_min_samples - target);
            return;
        }
        if window_min_samples > target + OUTPUT_LOOPBACK_SLACK_DEADBAND_SAMPLES {
            self.discard(OUTPUT_LOOPBACK_SLIP_SAMPLES);
            return;
        }
        if window_min_samples + OUTPUT_LOOPBACK_SLACK_DEADBAND_SAMPLES < target {
            self.pending_insert_samples = OUTPUT_LOOPBACK_SLIP_SAMPLES;
        }
    }

    fn discard(&mut self, requested: usize) {
        assert!(requested > 0);
        let discarded = requested.min(self.available());
        if discarded == 0 {
            return;
        }
        let chunk = self
            .inner
            .read_chunk(discarded)
            .expect("output loopback availability guarantees discard capacity");
        chunk.commit_all();
        saturating_add_single_writer(&self.stats.discarded_samples, discarded as u64);
    }

    fn pop_frame(&mut self, out: &mut [i16; FRAME_SAMPLES_10MS], available: usize) -> usize {
        assert!(
            self.pending_insert_samples
                <= FRAME_SAMPLES_10MS
                    + OUTPUT_LOOPBACK_SLACK_TARGET_SAMPLES
                    + OUTPUT_LOOPBACK_PACKET_SLACK_MAX_SAMPLES
        );
        let inserted = self.pending_insert_samples.min(FRAME_SAMPLES_10MS);
        let take = FRAME_SAMPLES_10MS - inserted;
        let popped_len = take.min(available);
        let (popped, remainder) = self.inner.pop_partial_slice(&mut out[..popped_len]);
        assert_eq!(popped.len(), popped_len);
        assert!(remainder.is_empty());
        out[popped_len..].fill(0);
        saturating_add_single_writer(&self.stats.inserted_samples, inserted as u64);
        self.window_underrun_samples = self
            .window_underrun_samples
            .saturating_add((take - popped_len) as u64);
        self.pending_insert_samples -= inserted;
        available - popped_len
    }

    fn record_health(
        &mut self,
        out: &[i16; FRAME_SAMPLES_10MS],
        playout: Option<&[i16; FRAME_SAMPLES_10MS]>,
    ) -> bool {
        if out.iter().any(|sample| *sample != 0) {
            self.silent_frames = 0;
        } else if playout.is_some_and(playout_active) {
            self.silent_frames = self.silent_frames.saturating_add(1);
        }
        if self.silent_frames >= OUTPUT_LOOPBACK_SILENT_WHILE_PLAYING_FRAMES {
            self.unhealthy = true;
            self.stats.unhealthy.store(true, Ordering::Relaxed);
        }
        self.unhealthy
    }
}

fn playout_active(playout: &[i16; FRAME_SAMPLES_10MS]) -> bool {
    let sum = playout
        .iter()
        .map(|sample| u32::from(sample.unsigned_abs()))
        .sum::<u32>();
    assert!(sum <= FRAME_SAMPLES_10MS as u32 * 32_768);
    sum / FRAME_SAMPLES_10MS as u32 >= OUTPUT_LOOPBACK_PLAYOUT_ACTIVE_MEAN_ABS
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct OutputLoopbackTarget {
    #[cfg(target_os = "windows")]
    endpoint_id: String,
}

impl OutputLoopbackTarget {
    #[cfg(target_os = "windows")]
    pub(crate) fn resolve(
        output_device_id: Option<&str>,
        built_default_output_id: Option<&str>,
    ) -> Result<Self, OutputLoopbackStatus> {
        let Some(endpoint_id) = output_device_id.or(built_default_output_id) else {
            return Err(OutputLoopbackStatus::NoOutputDevice);
        };
        assert!(!endpoint_id.is_empty());
        Ok(Self {
            endpoint_id: endpoint_id.to_string(),
        })
    }

    #[cfg(target_os = "linux")]
    pub(crate) fn resolve(
        output_device_id: Option<&str>,
        built_default_output_id: Option<&str>,
    ) -> Result<Self, OutputLoopbackStatus> {
        let _ = built_default_output_id;
        let Some(output_device_id) = output_device_id else {
            return Ok(Self {});
        };
        if default_device_id(DeviceDirection::Output).as_deref() == Some(output_device_id) {
            return Ok(Self {});
        }
        Err(OutputLoopbackStatus::ExplicitOutputDevice)
    }

    #[cfg(not(any(target_os = "windows", target_os = "linux")))]
    pub(crate) fn resolve(
        output_device_id: Option<&str>,
        built_default_output_id: Option<&str>,
    ) -> Result<Self, OutputLoopbackStatus> {
        let _ = (output_device_id, built_default_output_id);
        Err(OutputLoopbackStatus::UnsupportedPlatform)
    }
}

pub(crate) trait OutputLoopbackStream: Sized {
    fn open(
        target: &OutputLoopbackTarget,
        producer: OutputLoopbackProducer,
    ) -> Result<Self, OutputLoopbackFailure>;

    fn poll_open(&self) -> Option<Result<(), OutputLoopbackFailure>>;

    fn is_lost(&self) -> bool;
}

#[cfg(target_os = "windows")]
pub(crate) type PlatformOutputLoopback =
    crate::audio::io::output_loopback_wasapi::WasapiOutputLoopback;

#[cfg(target_os = "linux")]
pub(crate) type PlatformOutputLoopback =
    crate::audio::io::output_loopback_pipewire::PipewireOutputLoopback;

#[cfg(not(any(target_os = "windows", target_os = "linux")))]
pub(crate) enum PlatformOutputLoopback {}

#[cfg(target_os = "windows")]
impl OutputLoopbackStream for PlatformOutputLoopback {
    fn open(
        target: &OutputLoopbackTarget,
        producer: OutputLoopbackProducer,
    ) -> Result<Self, OutputLoopbackFailure> {
        Self::open(&target.endpoint_id, producer)
    }

    fn poll_open(&self) -> Option<Result<(), OutputLoopbackFailure>> {
        Self::poll_open(self)
    }

    fn is_lost(&self) -> bool {
        Self::is_lost(self)
    }
}

#[cfg(target_os = "linux")]
impl OutputLoopbackStream for PlatformOutputLoopback {
    fn open(
        target: &OutputLoopbackTarget,
        producer: OutputLoopbackProducer,
    ) -> Result<Self, OutputLoopbackFailure> {
        let _ = target;
        Self::open(producer)
    }

    fn poll_open(&self) -> Option<Result<(), OutputLoopbackFailure>> {
        Self::poll_open(self)
    }

    fn is_lost(&self) -> bool {
        Self::is_lost(self)
    }
}

#[cfg(not(any(target_os = "windows", target_os = "linux")))]
impl OutputLoopbackStream for PlatformOutputLoopback {
    fn open(
        target: &OutputLoopbackTarget,
        producer: OutputLoopbackProducer,
    ) -> Result<Self, OutputLoopbackFailure> {
        let _ = target;
        drop(producer);
        Err(OutputLoopbackFailure {
            status: OutputLoopbackStatus::UnsupportedPlatform,
            code: None,
            retry: OutputLoopbackRetry::Never,
        })
    }

    fn poll_open(&self) -> Option<Result<(), OutputLoopbackFailure>> {
        match *self {}
    }

    fn is_lost(&self) -> bool {
        match *self {}
    }
}

pub(crate) struct OutputLoopbackRequest {
    pub(crate) reference: Arc<EchoReference>,
    pub(crate) target: OutputLoopbackTarget,
    pub(crate) output_device_generation: u64,
}

pub(crate) enum OutputLoopbackDesired {
    Off(OutputLoopbackStatus),
    On(OutputLoopbackRequest),
}

struct OutputLoopbackUnavailable {
    failure: OutputLoopbackFailure,
    target: OutputLoopbackTarget,
    reference: Weak<EchoReference>,
    output_device_generation: u64,
    attempts: u32,
    retry_at: Instant,
}

impl OutputLoopbackUnavailable {
    fn matches(&self, request: &OutputLoopbackRequest) -> bool {
        if self.target != request.target {
            return false;
        }
        if !core::ptr::eq(self.reference.as_ptr(), Arc::as_ptr(&request.reference)) {
            return false;
        }
        self.output_device_generation == request.output_device_generation
    }

    fn retry_due(&self, now: Instant) -> bool {
        assert!(self.attempts <= OUTPUT_LOOPBACK_RETRY_ATTEMPTS_MAX);
        if self.failure.retry == OutputLoopbackRetry::Never {
            return false;
        }
        if self.attempts >= OUTPUT_LOOPBACK_RETRY_ATTEMPTS_MAX {
            return false;
        }
        now >= self.retry_at
    }
}

struct OutputLoopbackOpening<S> {
    stream: S,
    consumer: OutputLoopbackConsumer,
    stats: Arc<OutputLoopbackStats>,
    target: OutputLoopbackTarget,
    attempts: u32,
    deadline: Instant,
}

struct OutputLoopbackActive<S> {
    stream: S,
    stats: Arc<OutputLoopbackStats>,
    reference: Arc<EchoReference>,
    target: OutputLoopbackTarget,
    attempts: u32,
    activated_at: Instant,
}

impl<S> OutputLoopbackActive<S> {
    fn tear_down(self) {
        let consumer = self.reference.detach_output_loopback();
        assert!(consumer.is_some());
        drop(consumer);
    }
}

enum OutputLoopbackState<S> {
    Off(OutputLoopbackStatus),
    Unavailable(OutputLoopbackUnavailable),
    Opening(OutputLoopbackOpening<S>),
    Active(OutputLoopbackActive<S>),
}

pub(crate) struct OutputLoopback<S: OutputLoopbackStream = PlatformOutputLoopback> {
    state: OutputLoopbackState<S>,
}

impl<S: OutputLoopbackStream> OutputLoopback<S> {
    pub(crate) fn new() -> Self {
        Self {
            state: OutputLoopbackState::Off(OutputLoopbackStatus::NoCaptureReference),
        }
    }

    pub(crate) fn sync(&mut self, desired: OutputLoopbackDesired, now: Instant) {
        let request = match desired {
            OutputLoopbackDesired::Off(status) => {
                self.turn_off(status);
                return;
            }
            OutputLoopbackDesired::On(request) => request,
        };
        let previous = core::mem::replace(
            &mut self.state,
            OutputLoopbackState::Off(OutputLoopbackStatus::NoCaptureReference),
        );
        self.state = match previous {
            OutputLoopbackState::Off(_) => open(request, 1, now),
            OutputLoopbackState::Unavailable(unavailable) => {
                if !unavailable.matches(&request) {
                    open(request, 1, now)
                } else if unavailable.retry_due(now) {
                    open(request, unavailable.attempts + 1, now)
                } else {
                    OutputLoopbackState::Unavailable(unavailable)
                }
            }
            OutputLoopbackState::Opening(opening) => sync_opening(opening, request, now),
            OutputLoopbackState::Active(active) => sync_active(active, request, now),
        };
    }

    pub(crate) fn poll_due(&self, now: Instant) -> bool {
        match &self.state {
            OutputLoopbackState::Off(status) => {
                assert!(status_is_off(*status));
                false
            }
            OutputLoopbackState::Unavailable(unavailable) => unavailable.retry_due(now),
            OutputLoopbackState::Opening(_) => true,
            OutputLoopbackState::Active(active) => {
                active.stream.is_lost() || active.stats.unhealthy.load(Ordering::Relaxed)
            }
        }
    }

    pub(crate) fn close(&mut self) {
        self.turn_off(OutputLoopbackStatus::NoCaptureReference);
    }

    fn turn_off(&mut self, status: OutputLoopbackStatus) {
        assert!(status_is_off(status));
        let previous = core::mem::replace(&mut self.state, OutputLoopbackState::Off(status));
        if let OutputLoopbackState::Active(active) = previous {
            active.tear_down();
        }
        assert!(matches!(self.state, OutputLoopbackState::Off(_)));
    }

    pub(crate) fn snapshot(&self) -> OutputLoopbackSnapshot {
        match &self.state {
            OutputLoopbackState::Off(status) => {
                assert!(status_is_off(*status));
                OutputLoopbackSnapshot::idle(*status, None)
            }
            OutputLoopbackState::Unavailable(unavailable) => {
                assert!(!status_is_off(unavailable.failure.status));
                OutputLoopbackSnapshot::idle(unavailable.failure.status, unavailable.failure.code)
            }
            OutputLoopbackState::Opening(_) => {
                OutputLoopbackSnapshot::idle(OutputLoopbackStatus::Opening, None)
            }
            OutputLoopbackState::Active(OutputLoopbackActive { stats, .. }) => {
                let stats = stats.as_ref();
                OutputLoopbackSnapshot {
                    status: OutputLoopbackStatus::Active,
                    error_code: None,
                    underrun_samples: stats.underrun_samples.load(Ordering::Relaxed),
                    discarded_samples: stats.discarded_samples.load(Ordering::Relaxed),
                    inserted_samples: stats.inserted_samples.load(Ordering::Relaxed),
                    dropped_samples: stats.dropped_samples.load(Ordering::Relaxed),
                    slack_samples: stats.slack_samples.load(Ordering::Relaxed),
                }
            }
        }
    }
}

impl<S: OutputLoopbackStream> Drop for OutputLoopback<S> {
    fn drop(&mut self) {
        self.close();
    }
}

fn sync_opening<S: OutputLoopbackStream>(
    opening: OutputLoopbackOpening<S>,
    request: OutputLoopbackRequest,
    now: Instant,
) -> OutputLoopbackState<S> {
    if opening.target != request.target {
        drop(opening);
        return open(request, 1, now);
    }
    let failure = match opening.stream.poll_open() {
        Some(Ok(())) => {
            let OutputLoopbackOpening {
                stream,
                consumer,
                stats,
                target,
                attempts,
                ..
            } = opening;
            request.reference.attach_output_loopback(consumer);
            return OutputLoopbackState::Active(OutputLoopbackActive {
                stream,
                stats,
                reference: request.reference,
                target,
                attempts,
                activated_at: now,
            });
        }
        Some(Err(failure)) => failure,
        None if now < opening.deadline => return OutputLoopbackState::Opening(opening),
        None => open_failed(None),
    };
    let attempts = opening.attempts;
    drop(opening);
    unavailable(request, failure, attempts, now)
}

fn sync_active<S: OutputLoopbackStream>(
    mut active: OutputLoopbackActive<S>,
    request: OutputLoopbackRequest,
    now: Instant,
) -> OutputLoopbackState<S> {
    if active.target != request.target {
        active.tear_down();
        return open(request, 1, now);
    }
    let failure = if active.stream.is_lost() {
        Some(open_failed(None))
    } else if active.stats.unhealthy.load(Ordering::Relaxed) {
        Some(OutputLoopbackFailure {
            status: OutputLoopbackStatus::SilentWhilePlaying,
            code: None,
            retry: OutputLoopbackRetry::Counted,
        })
    } else {
        None
    };
    if let Some(failure) = failure {
        let attempts = if now.saturating_duration_since(active.activated_at)
            >= OUTPUT_LOOPBACK_ATTEMPTS_RESET_AFTER
        {
            1
        } else {
            active.attempts
        };
        active.tear_down();
        return unavailable(request, failure, attempts, now);
    }
    if !Arc::ptr_eq(&active.reference, &request.reference) {
        let mut consumer = active
            .reference
            .detach_output_loopback()
            .expect("active output loopback owns an attached consumer");
        consumer.restart();
        request.reference.attach_output_loopback(consumer);
        active.reference = request.reference;
    }
    OutputLoopbackState::Active(active)
}

fn open<S: OutputLoopbackStream>(
    request: OutputLoopbackRequest,
    attempts: u32,
    now: Instant,
) -> OutputLoopbackState<S> {
    assert!(attempts >= 1);
    assert!(attempts <= OUTPUT_LOOPBACK_RETRY_ATTEMPTS_MAX);
    let (producer, consumer, stats) = output_loopback_ring();
    match S::open(&request.target, producer) {
        Ok(stream) => OutputLoopbackState::Opening(OutputLoopbackOpening {
            stream,
            consumer,
            stats,
            target: request.target,
            attempts,
            deadline: now + OUTPUT_LOOPBACK_OPEN_TIMEOUT,
        }),
        Err(failure) => {
            drop(consumer);
            unavailable(request, failure, attempts, now)
        }
    }
}

fn unavailable<S>(
    request: OutputLoopbackRequest,
    failure: OutputLoopbackFailure,
    attempts: u32,
    now: Instant,
) -> OutputLoopbackState<S> {
    assert!(attempts >= 1);
    assert!(!status_is_off(failure.status));
    assert_ne!(failure.status, OutputLoopbackStatus::Active);
    assert_ne!(failure.status, OutputLoopbackStatus::Opening);
    let attempts = match failure.retry {
        #[cfg(any(target_os = "windows", target_os = "linux"))]
        OutputLoopbackRetry::Uncounted => attempts - 1,
        OutputLoopbackRetry::Never | OutputLoopbackRetry::Counted => attempts,
    };
    OutputLoopbackState::Unavailable(OutputLoopbackUnavailable {
        failure,
        target: request.target,
        reference: Arc::downgrade(&request.reference),
        output_device_generation: request.output_device_generation,
        attempts,
        retry_at: now + OUTPUT_LOOPBACK_RETRY_BACKOFF,
    })
}
