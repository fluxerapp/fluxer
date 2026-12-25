// SPDX-License-Identifier: AGPL-3.0-or-later

use std::borrow::Cow;
use std::fmt;
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU64, Ordering};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::sync::{Arc, Condvar, Mutex, Once, OnceLock, PoisonError};
use std::thread::{self, JoinHandle, Thread};
use std::time::{Duration, Instant};

use fluxer_voice_client_core::dsp::{
    CaptureChain, DeepFilterError, DeepFilterLoad, DeepFilterModel, DeepFilterProcessor, DspError,
    FRAME_SAMPLES, LoadChange, NoiseStage, NoiseStageError, NsMode, RnnoiseProcessor,
};
use rtrb::{Consumer, Producer, RingBuffer};

use crate::rt::{PriorityProfile, RealtimePriorityGuard};

pub const ENHANCED_LAG_FRAMES: u64 = 3;
pub const ENHANCED_RING_FRAMES: usize = 8;
const WORKER_OUTPUT_FRAMES: usize = ENHANCED_RING_FRAMES + 1 + ENHANCED_LAG_FRAMES as usize;
const DFN_FFT_SIZE: usize = 960;
const DFN_LOOKAHEAD_HOPS: usize = 0;
const DFN_MODEL_DELAY_SAMPLES: usize =
    DFN_FFT_SIZE - FRAME_SAMPLES + DFN_LOOKAHEAD_HOPS * FRAME_SAMPLES;
pub const DFN_MODEL_DELAY_FRAMES: u64 = (DFN_MODEL_DELAY_SAMPLES / FRAME_SAMPLES) as u64;
const DELAY_SLOTS: usize = (ENHANCED_LAG_FRAMES + DFN_MODEL_DELAY_FRAMES) as usize + 1;
const FRAME_PERIOD: Duration = Duration::from_millis(10);
const WORKER_IDLE_PARK: Duration = Duration::from_millis(100);
const OVERLOAD_MISS_WEIGHT: u32 = 10;
const OVERLOAD_LIMIT: u32 = 100;
const WORKER_SHUTDOWN_TIMEOUT: Duration = Duration::from_secs(1);
const ENHANCED_LOADS_MAX: usize = 2;
pub const DEEP_FILTER_WORKER_BUDGET_US: u64 = 7_000;

static MODEL_LOADS: LoadPool = LoadPool::new();
static MODEL_UNLOADABLE: AtomicBool = AtomicBool::new(false);

const _: () = assert!(ENHANCED_RING_FRAMES > DELAY_SLOTS);
const _: () = assert!(DFN_MODEL_DELAY_SAMPLES.is_multiple_of(FRAME_SAMPLES));

fn bundled_processor() -> Result<DeepFilterProcessor, DeepFilterError> {
    let model = DeepFilterModel::bundled()?;
    if model.lookahead_frames() != DFN_LOOKAHEAD_HOPS {
        return Err(DeepFilterError::ModelInitialization(format!(
            "model lookahead {} does not match {DFN_LOOKAHEAD_HOPS}",
            model.lookahead_frames()
        )));
    }
    Ok(DeepFilterProcessor::new(&model))
}

#[derive(Clone, Copy)]
enum Handoff {
    Skipped,
    Sent(Instant),
    Rejected { worker_behind: bool },
}

#[derive(Clone, Copy)]
struct Block {
    seq: u64,
    reset: bool,
    samples: [f32; FRAME_SAMPLES],
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum EnhancedState {
    Loading = 0,
    Running = 1,
    Failed = 2,
}

impl EnhancedState {
    fn from_u8(value: u8) -> Self {
        match value {
            0 => Self::Loading,
            1 => Self::Running,
            _ => Self::Failed,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EnhancedFailure {
    Load,
    Runtime,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct EnhancedCounters {
    pub worker_frames: u64,
    pub denoised_frames: u64,
    pub dry_frames: u64,
    pub ring_full_frames: u64,
    pub inference_errors: u64,
}

#[derive(Debug)]
pub struct EnhancedStatus {
    state: AtomicU8,
    reason: OnceLock<Cow<'static, str>>,
    ran: AtomicBool,
    worker_alive: AtomicBool,
    worker_frames: AtomicU64,
    denoised_frames: AtomicU64,
    dry_frames: AtomicU64,
    ring_full_frames: AtomicU64,
    inference_errors: AtomicU64,
    cost_us: AtomicU64,
    cost_frames: AtomicU64,
    suspended: AtomicBool,
}

impl EnhancedStatus {
    fn new() -> Self {
        Self {
            state: AtomicU8::new(EnhancedState::Loading as u8),
            reason: OnceLock::new(),
            ran: AtomicBool::new(false),
            worker_alive: AtomicBool::new(false),
            worker_frames: AtomicU64::new(0),
            denoised_frames: AtomicU64::new(0),
            dry_frames: AtomicU64::new(0),
            ring_full_frames: AtomicU64::new(0),
            inference_errors: AtomicU64::new(0),
            cost_us: AtomicU64::new(0),
            cost_frames: AtomicU64::new(0),
            suspended: AtomicBool::new(false),
        }
    }

    fn failed(reason: String) -> Self {
        let status = Self::new();
        status.fail(reason);
        status
    }

    #[must_use]
    pub fn state(&self) -> EnhancedState {
        EnhancedState::from_u8(self.state.load(Ordering::Acquire))
    }

    #[must_use]
    pub fn reason(&self) -> Option<&str> {
        self.reason.get().map(AsRef::as_ref)
    }

    #[must_use]
    pub fn failure(&self) -> Option<EnhancedFailure> {
        if self.state() != EnhancedState::Failed {
            return None;
        }
        Some(if self.ran.load(Ordering::Acquire) {
            EnhancedFailure::Runtime
        } else {
            EnhancedFailure::Load
        })
    }

    #[must_use]
    pub fn suspended(&self) -> bool {
        self.suspended.load(Ordering::Acquire)
    }

    #[must_use]
    pub fn worker_alive(&self) -> bool {
        self.worker_alive.load(Ordering::Acquire)
    }

    #[must_use]
    pub fn counters(&self) -> EnhancedCounters {
        EnhancedCounters {
            worker_frames: self.worker_frames.load(Ordering::Acquire),
            denoised_frames: self.denoised_frames.load(Ordering::Relaxed),
            dry_frames: self.dry_frames.load(Ordering::Relaxed),
            ring_full_frames: self.ring_full_frames.load(Ordering::Relaxed),
            inference_errors: self.inference_errors.load(Ordering::Relaxed),
        }
    }

    fn fail(&self, reason: impl Into<Cow<'static, str>>) {
        let _ = self.reason.set(reason.into());
        self.state
            .store(EnhancedState::Failed as u8, Ordering::Release);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EnhancedAvailability {
    Pending,
    Available,
    Unavailable,
}

const PROBE_PENDING: u8 = 0;
const PROBE_LOADED: u8 = 1;
const PROBE_UNLOADABLE: u8 = 2;

pub struct EnhancedProbe {
    settled: AtomicU8,
}

impl EnhancedProbe {
    #[must_use]
    pub const fn new() -> Self {
        Self {
            settled: AtomicU8::new(PROBE_PENDING),
        }
    }

    pub fn settle(&self, loadable: bool) {
        let settled = if loadable {
            PROBE_LOADED
        } else {
            PROBE_UNLOADABLE
        };
        let _ = self.settled.compare_exchange(
            PROBE_PENDING,
            settled,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
    }

    pub fn settle_with(&self, load: impl FnOnce() -> bool) {
        if self.settled.load(Ordering::Acquire) == PROBE_PENDING {
            self.settle(load());
        }
    }

    #[must_use]
    pub fn availability(&self, unloadable: bool) -> EnhancedAvailability {
        if unloadable {
            return EnhancedAvailability::Unavailable;
        }
        match self.settled.load(Ordering::Acquire) {
            PROBE_PENDING => EnhancedAvailability::Pending,
            PROBE_LOADED => EnhancedAvailability::Available,
            _ => EnhancedAvailability::Unavailable,
        }
    }
}

impl Default for EnhancedProbe {
    fn default() -> Self {
        Self::new()
    }
}

static ENHANCED_PROBE: EnhancedProbe = EnhancedProbe::new();

#[must_use]
pub fn enhanced_noise_availability() -> EnhancedAvailability {
    ENHANCED_PROBE.availability(MODEL_UNLOADABLE.load(Ordering::Acquire))
}

pub fn start_enhanced_noise_probe() {
    static STARTED: Once = Once::new();
    STARTED.call_once(|| {
        let _ = thread::Builder::new()
            .name("fluxer-voice-ns-probe".to_owned())
            .spawn(|| ENHANCED_PROBE.settle_with(probe_model));
    });
}

fn probe_model() -> bool {
    let never = AtomicBool::new(false);
    let _permit = MODEL_LOADS.acquire(&never);
    match ENHANCED_PROBE.availability(false) {
        EnhancedAvailability::Pending => bundled_processor().is_ok(),
        settled => settled == EnhancedAvailability::Available,
    }
}

pub type StageSpawner = fn() -> Result<EnhancedStage, EnhancedSpawnError>;

pub struct NoiseControl {
    enhanced: Option<Arc<EnhancedStatus>>,
    spawn: StageSpawner,
}

impl Default for NoiseControl {
    fn default() -> Self {
        Self::with_spawner(EnhancedStage::spawn)
    }
}

impl NoiseControl {
    #[must_use]
    pub fn with_spawner(spawn: StageSpawner) -> Self {
        Self {
            enhanced: None,
            spawn,
        }
    }

    pub fn apply(&mut self, chain: &mut CaptureChain, mode: NsMode) -> Result<(), DspError> {
        if mode != NsMode::DeepFilter {
            if self.enhanced.take().is_some() {
                drop(chain.take_noise_stage());
            }
            return chain.set_noise_mode(mode);
        }
        if self
            .enhanced
            .as_ref()
            .is_some_and(|status| status.state() == EnhancedState::Failed)
        {
            self.enhanced = None;
            drop(chain.take_noise_stage());
        }
        match chain.set_noise_mode(mode) {
            Err(DspError::DeepFilterStageMissing) => {}
            outcome => return outcome,
        }
        match (self.spawn)() {
            Ok(stage) => {
                self.enhanced = Some(stage.status());
                chain.set_noise_stage(Box::new(stage))
            }
            Err(error) => {
                self.enhanced = Some(Arc::new(EnhancedStatus::failed(error.to_string())));
                chain.set_noise_mode(NsMode::Rnnoise)
            }
        }
    }

    #[must_use]
    pub fn enhanced(&self) -> Option<&Arc<EnhancedStatus>> {
        self.enhanced.as_ref()
    }
}

#[must_use]
pub fn noise_diagnostics(
    requested: NsMode,
    effective: NsMode,
    enhanced: Option<&EnhancedStatus>,
) -> String {
    let state = enhanced.map(EnhancedStatus::state);
    let suspended = enhanced.is_some_and(EnhancedStatus::suspended);
    match (requested, effective, state) {
        (NsMode::DeepFilter, NsMode::DeepFilter, Some(EnhancedState::Running)) if suspended => {
            "ns: rnnoise (deepfilter: cannot keep up)".to_owned()
        }
        (NsMode::DeepFilter, NsMode::DeepFilter, Some(EnhancedState::Running)) => {
            "ns: deepfilter".to_owned()
        }
        (NsMode::DeepFilter, NsMode::DeepFilter, Some(EnhancedState::Loading)) => {
            "ns: rnnoise (deepfilter: model loading)".to_owned()
        }
        (NsMode::DeepFilter, NsMode::DeepFilter | NsMode::Rnnoise, Some(EnhancedState::Failed)) => {
            format!(
                "ns: rnnoise (deepfilter: {})",
                enhanced
                    .and_then(EnhancedStatus::reason)
                    .unwrap_or("worker stopped")
            )
        }
        (requested, effective, _) if requested == effective => {
            format!("ns: {}", mode_name(effective))
        }
        (requested, effective, _) => format!(
            "ns: {} ({}: unavailable)",
            mode_name(effective),
            mode_name(requested)
        ),
    }
}

fn mode_name(mode: NsMode) -> &'static str {
    match mode {
        NsMode::Off => "off",
        NsMode::Rnnoise => "rnnoise",
        NsMode::DeepFilter => "deepfilter",
    }
}

#[derive(Debug)]
pub enum EnhancedSpawnError {
    Fallback(DspError),
    Thread(std::io::Error),
}

impl fmt::Display for EnhancedSpawnError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Fallback(error) => write!(formatter, "rnnoise fallback: {error}"),
            Self::Thread(error) => write!(formatter, "enhanced noise worker spawn: {error}"),
        }
    }
}

impl std::error::Error for EnhancedSpawnError {}

struct Shared {
    stop: AtomicBool,
    status: Arc<EnhancedStatus>,
}

pub struct EnhancedStage {
    to_worker: Producer<Block>,
    from_worker: Consumer<Block>,
    shared: Arc<Shared>,
    loads: &'static LoadPool,
    now: fn() -> Instant,
    worker: Thread,
    join: Option<JoinHandle<()>>,
    done: Receiver<()>,
    fallback: RnnoiseProcessor,
    load: DeepFilterLoad,
    delayed: [[f32; FRAME_SAMPLES]; DELAY_SLOTS],
    handoff: [Handoff; DELAY_SLOTS],
    accepted_at: [Instant; ENHANCED_RING_FRAMES],
    accepted: u64,
    model_delay_frames: u64,
    next_seq: u64,
    floor_seq: u64,
    model_from_seq: Option<u64>,
    pending_reset: bool,
    overload: u32,
    failed_over: bool,
}

#[derive(Clone, Copy)]
struct StageRuntime {
    loads: &'static LoadPool,
    now: fn() -> Instant,
}

impl EnhancedStage {
    pub fn spawn() -> Result<Self, EnhancedSpawnError> {
        let runtime = StageRuntime {
            loads: &MODEL_LOADS,
            now: Instant::now,
        };
        Self::spawn_with(runtime, move || {
            let loaded = bundled_processor().map_err(|error| {
                MODEL_UNLOADABLE.store(true, Ordering::Release);
                error.to_string()
            });
            if loaded.is_ok() {
                ENHANCED_PROBE.settle(true);
            }
            loaded
        })
    }

    fn spawn_with<P: Denoiser + 'static>(
        runtime: StageRuntime,
        load: impl FnOnce() -> Result<P, String> + Send + 'static,
    ) -> Result<Self, EnhancedSpawnError> {
        let fallback = RnnoiseProcessor::new().map_err(EnhancedSpawnError::Fallback)?;
        let (to_worker, worker_input) = RingBuffer::new(ENHANCED_RING_FRAMES);
        let (worker_output, from_worker) = RingBuffer::new(WORKER_OUTPUT_FRAMES);
        let shared = Arc::new(Shared {
            stop: AtomicBool::new(false),
            status: Arc::new(EnhancedStatus::new()),
        });
        shared.status.worker_alive.store(true, Ordering::Release);
        let worker_shared = Arc::clone(&shared);
        let (done_tx, done) = mpsc::channel();
        let join = thread::Builder::new()
            .name("fluxer-voice-denoise".to_owned())
            .spawn(move || {
                let _done = done_tx;
                run_worker(
                    &worker_shared,
                    runtime.loads,
                    load,
                    worker_input,
                    worker_output,
                );
            })
            .map_err(|error| {
                shared.status.worker_alive.store(false, Ordering::Release);
                EnhancedSpawnError::Thread(error)
            })?;
        Ok(Self {
            to_worker,
            from_worker,
            shared,
            loads: runtime.loads,
            now: runtime.now,
            worker: join.thread().clone(),
            join: Some(join),
            done,
            fallback,
            load: DeepFilterLoad::new(DEEP_FILTER_WORKER_BUDGET_US),
            delayed: [[0.0; FRAME_SAMPLES]; DELAY_SLOTS],
            handoff: [Handoff::Skipped; DELAY_SLOTS],
            accepted_at: [(runtime.now)(); ENHANCED_RING_FRAMES],
            accepted: 0,
            model_delay_frames: DFN_MODEL_DELAY_FRAMES,
            next_seq: 0,
            floor_seq: 0,
            model_from_seq: None,
            pending_reset: false,
            overload: 0,
            failed_over: false,
        })
    }

    #[must_use]
    pub fn status(&self) -> Arc<EnhancedStatus> {
        Arc::clone(&self.shared.status)
    }

    fn send(&mut self, seq: u64, frame: &[f32; FRAME_SAMPLES]) {
        let block = Block {
            seq,
            reset: self.pending_reset,
            samples: *frame,
        };
        let now = (self.now)();
        match self.to_worker.push(block) {
            Ok(()) => {
                self.pending_reset = false;
                self.handoff[slot(seq)] = Handoff::Sent(now);
                self.accepted_at[(self.accepted % ENHANCED_RING_FRAMES as u64) as usize] = now;
                self.accepted += 1;
                self.worker.unpark();
            }
            Err(_) => {
                let oldest_queued =
                    self.accepted_at[(self.accepted % ENHANCED_RING_FRAMES as u64) as usize];
                self.handoff[slot(seq)] = Handoff::Rejected {
                    worker_behind: self.accepted >= ENHANCED_RING_FRAMES as u64
                        && now.duration_since(oldest_queued) >= FRAME_PERIOD,
                };
                self.shared
                    .status
                    .ring_full_frames
                    .fetch_add(1, Ordering::Relaxed);
            }
        }
    }

    fn take_result(&mut self, target: u64) -> Option<[f32; FRAME_SAMPLES]> {
        loop {
            let front = self.from_worker.peek().ok()?.seq;
            if front > target {
                return None;
            }
            let block = self.from_worker.pop().ok()?;
            if front == target {
                return Some(block.samples);
            }
        }
    }
}

impl EnhancedStage {
    fn follow_load(&mut self) {
        let status = &self.shared.status;
        let cost_us = status.cost_us.swap(0, Ordering::AcqRel);
        let frames = status.cost_frames.swap(0, Ordering::AcqRel);
        let observed = self
            .load
            .observe(u32::try_from(frames).unwrap_or(u32::MAX), cost_us);
        let ticked = self.load.tick(1);
        match observed.or(ticked) {
            Some(LoadChange::Suspended) => self.suspend(),
            Some(LoadChange::Resumed) => {
                self.shared.status.suspended.store(false, Ordering::Release);
            }
            None => {}
        }
    }

    fn suspend(&mut self) {
        self.overload = 0;
        self.model_from_seq = None;
        self.pending_reset = true;
        self.fallback.reset();
        self.shared.status.suspended.store(true, Ordering::Release);
    }
}

fn slot(seq: u64) -> usize {
    (seq % DELAY_SLOTS as u64) as usize
}

impl EnhancedStage {
    fn aligned_dry(&self, target: u64) -> [f32; FRAME_SAMPLES] {
        target
            .checked_sub(self.model_delay_frames)
            .filter(|source| *source >= self.floor_seq)
            .map_or([0.0; FRAME_SAMPLES], |source| self.delayed[slot(source)])
    }

    fn worker_holds(&self, target: u64) -> bool {
        match self.handoff[slot(target)] {
            Handoff::Sent(at) => (self.now)().saturating_duration_since(at) >= FRAME_PERIOD,
            Handoff::Rejected { worker_behind } => worker_behind,
            Handoff::Skipped => false,
        }
    }
}

impl NoiseStage for EnhancedStage {
    fn process(&mut self, frame: &mut [f32; FRAME_SAMPLES]) -> Result<(), NoiseStageError> {
        let seq = self.next_seq;
        self.next_seq += 1;

        let state = self.shared.status.state();
        if state == EnhancedState::Failed {
            if !self.failed_over {
                self.failed_over = true;
                self.fallback.reset();
            }
            return self.fallback.process(frame);
        }
        self.follow_load();
        let suspended = self.load.suspended();
        self.delayed[slot(seq)] = *frame;
        self.handoff[slot(seq)] = Handoff::Skipped;
        if state == EnhancedState::Running && !suspended {
            let model_from = *self.model_from_seq.get_or_insert(seq);
            assert!(model_from <= seq);
            self.send(seq, frame);
        }

        let Some(target) = seq.checked_sub(ENHANCED_LAG_FRAMES) else {
            frame.fill(0.0);
            return Ok(());
        };
        if target < self.floor_seq {
            frame.fill(0.0);
            return Ok(());
        }
        let model_ready = state == EnhancedState::Running
            && !suspended
            && self
                .model_from_seq
                .is_some_and(|model_from| target >= model_from);
        if !model_ready {
            *frame = self.delayed[slot(target)];
            return self.fallback.process(frame);
        }
        if let Some(denoised) = self.take_result(target) {
            *frame = denoised;
            self.overload = self.overload.saturating_sub(1);
            self.shared
                .status
                .denoised_frames
                .fetch_add(1, Ordering::Relaxed);
            return Ok(());
        }
        *frame = self.aligned_dry(target);
        self.shared
            .status
            .dry_frames
            .fetch_add(1, Ordering::Relaxed);
        if !self.worker_holds(target) {
            return Ok(());
        }
        self.overload += OVERLOAD_MISS_WEIGHT;
        if self.overload >= OVERLOAD_LIMIT && self.load.trip().is_some() {
            self.suspend();
        }
        Ok(())
    }

    fn reset(&mut self) {
        self.floor_seq = self.next_seq;
        self.pending_reset = true;
        self.fallback.reset();
    }
}

impl Drop for EnhancedStage {
    fn drop(&mut self) {
        self.shared.stop.store(true, Ordering::Release);
        self.worker.unpark();
        self.loads.wake();
        let Some(join) = self.join.take() else {
            return;
        };
        if self.shared.status.state() == EnhancedState::Loading {
            drop(join);
            return;
        }
        match self.done.recv_timeout(WORKER_SHUTDOWN_TIMEOUT) {
            Ok(()) => unreachable!("the denoise worker never sends on its exit channel"),
            Err(RecvTimeoutError::Disconnected) => {
                let _ = join.join();
            }
            Err(RecvTimeoutError::Timeout) => {
                self.shared.status.fail("worker shutdown timed out");
                drop(join);
            }
        }
    }
}

struct LoadPool {
    loads: Mutex<usize>,
    freed: Condvar,
}

impl LoadPool {
    const fn new() -> Self {
        Self {
            loads: Mutex::new(0),
            freed: Condvar::new(),
        }
    }

    fn acquire(&'static self, stop: &AtomicBool) -> Option<LoadPermit> {
        let mut loads = self.loads.lock().unwrap_or_else(PoisonError::into_inner);
        loop {
            if stop.load(Ordering::Acquire) {
                return None;
            }
            if *loads < ENHANCED_LOADS_MAX {
                *loads += 1;
                return Some(LoadPermit(self));
            }
            loads = self
                .freed
                .wait_timeout(loads, WORKER_IDLE_PARK)
                .unwrap_or_else(PoisonError::into_inner)
                .0;
        }
    }

    fn wake(&self) {
        self.freed.notify_all();
    }
}

struct LoadPermit(&'static LoadPool);

impl Drop for LoadPermit {
    fn drop(&mut self) {
        let mut loads = self.0.loads.lock().unwrap_or_else(PoisonError::into_inner);
        assert!(*loads > 0);
        *loads -= 1;
        drop(loads);
        self.0.wake();
    }
}

trait Denoiser {
    fn denoise(&mut self, frame: &mut [f32; FRAME_SAMPLES]) -> Result<(), String>;
    fn clear(&mut self) -> Result<(), String>;
}

impl Denoiser for DeepFilterProcessor {
    fn denoise(&mut self, frame: &mut [f32; FRAME_SAMPLES]) -> Result<(), String> {
        DeepFilterProcessor::denoise(self, frame).map_err(|error| error.to_string())
    }

    fn clear(&mut self) -> Result<(), String> {
        DeepFilterProcessor::clear(self);
        Ok(())
    }
}

struct WorkerExit<'a>(&'a EnhancedStatus);

impl Drop for WorkerExit<'_> {
    fn drop(&mut self) {
        if thread::panicking() {
            self.0.fail("worker panicked");
        }
        self.0.worker_alive.store(false, Ordering::Release);
    }
}

fn run_worker<P: Denoiser>(
    shared: &Shared,
    loads: &'static LoadPool,
    load: impl FnOnce() -> Result<P, String>,
    mut input: Consumer<Block>,
    mut output: Producer<Block>,
) {
    let status = &*shared.status;
    let _exit = WorkerExit(status);
    let Some(permit) = loads.acquire(&shared.stop) else {
        return;
    };
    let loaded = load();
    drop(permit);
    let mut denoiser = match loaded {
        Ok(denoiser) => denoiser,
        Err(reason) => {
            status.fail(reason);
            return;
        }
    };
    if shared.stop.load(Ordering::Acquire) {
        return;
    }
    let _priority = RealtimePriorityGuard::acquire(PriorityProfile::Audio);
    status.ran.store(true, Ordering::Release);
    status
        .state
        .store(EnhancedState::Running as u8, Ordering::Release);
    while !shared.stop.load(Ordering::Acquire) {
        let Ok(mut block) = input.pop() else {
            thread::park_timeout(WORKER_IDLE_PARK);
            continue;
        };
        if block.reset
            && let Err(reason) = denoiser.clear()
        {
            status.fail(reason);
            return;
        }
        let started = Instant::now();
        match denoiser.denoise(&mut block.samples) {
            Ok(()) => {
                let cost = u64::try_from(started.elapsed().as_micros()).unwrap_or(u64::MAX);
                status.cost_us.fetch_add(cost, Ordering::AcqRel);
                status.cost_frames.fetch_add(1, Ordering::AcqRel);
                block.reset = false;
                let _ = output.push(block);
                status.worker_frames.fetch_add(1, Ordering::Release);
            }
            Err(_) => {
                status.inference_errors.fetch_add(1, Ordering::Relaxed);
                if let Err(reason) = denoiser.clear() {
                    status.fail(reason);
                    return;
                }
            }
        }
    }
}
