// SPDX-License-Identifier: AGPL-3.0-or-later

use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU64, Ordering};
use std::sync::mpsc::{
    Receiver, RecvTimeoutError, SyncSender, TryRecvError, TrySendError, sync_channel,
};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use crate::audio::mix::{
    AUDIO_OUTPUT_FRAMES, MasterGain, SOURCE_CHANNELS_MONO, SOURCE_CHANNELS_STEREO,
};
use crate::rt::{AudioCallbackPriorityRequest, QuarantinedWorkers, prepare_realtime_scheduling};
#[cfg(target_os = "windows")]
use crate::rt::{PowerThrottlingGuard, RtError};
use arc_swap::{ArcSwap, ArcSwapOption};
use crossbeam_queue::ArrayQueue;
use parking_lot::Mutex;

use crate::audio::io::capture::{CaptureProcessingState, InputChannels, InputGain};
use crate::audio::io::echo_reference::EchoReferenceFrames;
#[cfg(target_os = "linux")]
use crate::audio::io::echo_reference::OutputLoopbackStatus;
use crate::audio::io::engine::{
    AudioIoCounters, AudioIoError, LocalPlayoutFrame, PlayoutDevice, PowerThrottlingOutcome,
    VoiceAudioIo,
};
use crate::audio::io::enumerate::{DeviceDirection, default_device_id, validate_device_id};
use crate::audio::io::playout_pull::RemotePlayout;
use crate::audio::io::streams_output::{StreamsOutput, StreamsOutputChoice, sync_streams_output};

const LIFECYCLE_COMMAND_CAP: usize = 64;
const LOCAL_PLAYOUT_QUEUE_CAP: usize = 4;
const LOCAL_PLAYOUT_SAMPLES_MAX: usize = AUDIO_OUTPUT_FRAMES * SOURCE_CHANNELS_STEREO as usize;
const LIFECYCLE_WAIT: Duration = Duration::from_millis(5);
const LIFECYCLE_IDLE_WAIT: Duration = Duration::from_millis(50);
const LIFECYCLE_COMMAND_TIMEOUT: Duration = Duration::from_secs(10);
const PUMP_HANDOFF_TIMEOUT: Duration = Duration::from_secs(2);
const LIFECYCLE_WORKER_CONCURRENCY_MAX: usize = 4;
const LIFECYCLE_WORKER_SHUTDOWN_TIMEOUT: Duration = Duration::from_secs(5);
const LIFECYCLE_WORKER_JOIN_POLL_INTERVAL: Duration = Duration::from_millis(5);

struct LifecycleWorkerRegistry {
    active: usize,
    quarantine: QuarantinedWorkers,
    ownership_stranded: bool,
}

static LIFECYCLE_WORKER_REGISTRY: Mutex<LifecycleWorkerRegistry> =
    Mutex::new(LifecycleWorkerRegistry {
        active: 0,
        quarantine: QuarantinedWorkers::new(LIFECYCLE_WORKER_CONCURRENCY_MAX),
        ownership_stranded: false,
    });

struct LifecycleWorkerClaim;

impl Drop for LifecycleWorkerClaim {
    fn drop(&mut self) {
        let panicked = thread::panicking();
        let mut registry = LIFECYCLE_WORKER_REGISTRY.lock();
        assert!(registry.active > 0);
        registry.active -= 1;
        if panicked {
            registry.quarantine.record_panic();
        }
    }
}

fn claim_lifecycle_worker() -> Result<LifecycleWorkerClaim, AudioIoError> {
    let mut registry = LIFECYCLE_WORKER_REGISTRY.lock();
    registry.quarantine.reap();
    if registry.ownership_stranded {
        return Err(AudioIoError::LifecycleOwnershipStranded);
    }
    if registry.quarantine.panicked() {
        return Err(AudioIoError::LifecycleWorkerPanicked);
    }
    if !registry.quarantine.is_empty() {
        return Err(AudioIoError::LifecycleWorkerQuarantined);
    }
    if registry.active >= LIFECYCLE_WORKER_CONCURRENCY_MAX {
        return Err(AudioIoError::LifecycleWorkerCapacity);
    }
    registry.active += 1;
    assert!(registry.active <= LIFECYCLE_WORKER_CONCURRENCY_MAX);
    Ok(LifecycleWorkerClaim)
}

fn quarantine_lifecycle_worker(worker: JoinHandle<()>) {
    LIFECYCLE_WORKER_REGISTRY.lock().quarantine.admit(worker);
}

fn record_lifecycle_worker_panic() {
    LIFECYCLE_WORKER_REGISTRY.lock().quarantine.record_panic();
}

fn record_stranded_lifecycle_ownership() {
    LIFECYCLE_WORKER_REGISTRY.lock().ownership_stranded = true;
}

fn finish_lifecycle_worker(worker: JoinHandle<()>) {
    let deadline = Instant::now() + LIFECYCLE_WORKER_SHUTDOWN_TIMEOUT;
    while !worker.is_finished() {
        let Some(remaining) = deadline.checked_duration_since(Instant::now()) else {
            quarantine_lifecycle_worker(worker);
            return;
        };
        std::thread::park_timeout(remaining.min(LIFECYCLE_WORKER_JOIN_POLL_INTERVAL));
    }
    if worker.join().is_err() {
        record_lifecycle_worker_panic();
    }
}

type LifecycleAcknowledgement = SyncSender<Result<(), AudioIoError>>;

struct LifecycleRequest {
    operation: LifecycleOperation,
    acknowledgement: LifecycleAcknowledgement,
}

#[derive(Clone)]
enum LifecycleOperation {
    StartCallAudio,
    StartPlayout,
    SetCaptureEnabled(bool),
    SetCaptureChannels(u8),
    SetCaptureProcessing {
        echo_reference_enabled: bool,
        auto_gain_enabled: bool,
    },
    SetCaptureOsEffects(bool),
    SetInputDevice(Option<String>, InputChannels),
    SetOutputDevice(Option<String>),
    SetStreamsOutput(StreamsOutputChoice),
    StopAll,
    RecoverLostDevices {
        lost: bool,
        loopback_due: bool,
    },
}

enum LifecycleCommand {
    Execute(LifecycleRequest),
    PumpAcquire,
    Shutdown,
}

type LocalPlayoutBuffer = Box<[i16; LOCAL_PLAYOUT_SAMPLES_MAX]>;

struct OwnedLocalPlayoutFrame {
    channels: u8,
    sample_count: usize,
    samples: LocalPlayoutBuffer,
}

fn create_local_playout_buffer_pool() -> ArrayQueue<LocalPlayoutBuffer> {
    let pool = ArrayQueue::new(LOCAL_PLAYOUT_QUEUE_CAP);
    for _ in 0..LOCAL_PLAYOUT_QUEUE_CAP {
        let result = pool.push(Box::new([0; LOCAL_PLAYOUT_SAMPLES_MAX]));
        assert!(result.is_ok());
    }
    assert_eq!(pool.len(), LOCAL_PLAYOUT_QUEUE_CAP);
    pool
}

struct PendingDeviceRecovery {
    result: Receiver<Result<(), AudioIoError>>,
    deadline: Instant,
}

struct PowerThrottlingOutcomeProbe {
    value: AtomicU8,
}

struct AudioIoOwnership {
    token: Mutex<Option<VoiceAudioIo>>,
    relinquish_requested: AtomicBool,
    pump_active: AtomicBool,
}

impl AudioIoOwnership {
    fn new() -> Self {
        Self {
            token: Mutex::new(None),
            relinquish_requested: AtomicBool::new(false),
            pump_active: AtomicBool::new(false),
        }
    }

    fn try_activate_pump(&self) -> bool {
        self.pump_active
            .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
            .is_ok()
    }

    fn pump_is_active(&self) -> bool {
        self.pump_active.load(Ordering::Acquire)
    }

    fn request_relinquish(&self) {
        self.relinquish_requested.store(true, Ordering::Release);
    }

    fn relinquish_is_requested(&self) -> bool {
        self.relinquish_requested.load(Ordering::Acquire)
    }

    fn take_for_pump(&self) -> Option<VoiceAudioIo> {
        let mut token = self.token.lock();
        if !self.pump_may_take() {
            return None;
        }
        token.take()
    }

    fn try_take_for_pump(&self) -> Option<VoiceAudioIo> {
        let mut token = self.token.try_lock()?;
        if !self.pump_may_take() {
            return None;
        }
        token.take()
    }

    fn take_for_lifecycle(&self) -> Option<VoiceAudioIo> {
        if !self.lifecycle_may_take() {
            return None;
        }
        let mut token = self.token.lock();
        if !self.lifecycle_may_take() {
            return None;
        }
        token.take()
    }

    fn try_return_from_pump(&self, audio_io: &mut Option<VoiceAudioIo>) {
        let Some(owned) = audio_io.take() else {
            return;
        };
        let Some(mut token) = self.token.try_lock() else {
            *audio_io = Some(owned);
            return;
        };
        assert!(token.is_none());
        *token = Some(owned);
        assert!(audio_io.is_none());
    }

    fn deliver_from_lifecycle(&self, audio_io: &mut Option<VoiceAudioIo>) {
        let Some(owned) = audio_io.take() else {
            return;
        };
        let mut token = self.token.lock();
        if !self.pump_is_active() {
            *audio_io = Some(owned);
            self.relinquish_requested.store(false, Ordering::Release);
            return;
        }
        assert!(token.is_none());
        *token = Some(owned);
        self.relinquish_requested.store(false, Ordering::Release);
        assert!(audio_io.is_none());
    }

    fn deactivate_pump(&self, audio_io: &mut Option<VoiceAudioIo>) {
        let mut token = self.token.lock();
        if let Some(owned) = audio_io.take() {
            assert!(token.is_none());
            *token = Some(owned);
        }
        self.pump_active.store(false, Ordering::Release);
        assert!(!self.pump_is_active());
    }

    fn cancel_pump_activation(&self) {
        self.pump_active.store(false, Ordering::Release);
        assert!(!self.pump_is_active());
    }

    fn cancel_relinquish(&self) {
        self.relinquish_requested.store(false, Ordering::Release);
        assert!(!self.relinquish_is_requested());
    }

    fn pump_may_take(&self) -> bool {
        if !self.pump_is_active() {
            return false;
        }
        !self.relinquish_is_requested()
    }

    fn lifecycle_may_take(&self) -> bool {
        if !self.pump_is_active() {
            return true;
        }
        self.relinquish_is_requested()
    }
}

impl PowerThrottlingOutcomeProbe {
    fn new() -> Self {
        Self {
            value: AtomicU8::new(PowerThrottlingOutcome::default() as u8),
        }
    }

    fn snapshot(&self) -> PowerThrottlingOutcome {
        match self.value.load(Ordering::Acquire) {
            0 => PowerThrottlingOutcome::NotApplicable,
            1 => PowerThrottlingOutcome::NotAttempted,
            2 => PowerThrottlingOutcome::Disabled,
            3 => PowerThrottlingOutcome::PlatformDenied,
            4 => PowerThrottlingOutcome::Unsupported,
            _ => unreachable!("power throttling outcome is written only by its probe"),
        }
    }

    #[cfg(target_os = "windows")]
    fn publish(&self, outcome: PowerThrottlingOutcome) {
        self.value.store(outcome as u8, Ordering::Release);
    }
}

struct AudioIoShared {
    commands: SyncSender<LifecycleCommand>,
    ownership: AudioIoOwnership,
    local_playout_free: ArrayQueue<LocalPlayoutBuffer>,
    local_playout: ArrayQueue<OwnedLocalPlayoutFrame>,
    local_playout_dispatch_dropped_samples: AtomicU64,
    shutdown: AtomicBool,
    lifecycle_worker_panicked: AtomicBool,
    capture_running: AtomicBool,
    playout_running: AtomicBool,
    capture_channels: AtomicU8,
    muted: Arc<AtomicBool>,
    deafened: Arc<AtomicBool>,
    master_gain: Arc<MasterGain>,
    input_gain: Arc<InputGain>,
    echo_reference_enabled: AtomicBool,
    auto_gain_enabled: AtomicBool,
    capture_os_effects: AtomicBool,
    input_device_id: ArcSwapOption<String>,
    output_device_id: ArcSwapOption<String>,
    built_default_input_id: ArcSwapOption<String>,
    built_default_output_id: ArcSwapOption<String>,
    remote: Arc<RemotePlayout>,
    streams_remote: Option<Arc<RemotePlayout>>,
    streams_output: Option<Arc<Mutex<StreamsOutput>>>,
    streams_output_choice: ArcSwap<StreamsOutputChoice>,
    capture_processing_state: ArcSwap<CaptureProcessingState>,
    counters: ArcSwap<AudioIoCounters>,
    capture_callback_priority_request: AudioCallbackPriorityRequest,
    playout_callback_priority_request: AudioCallbackPriorityRequest,
    power_throttling_outcome: PowerThrottlingOutcomeProbe,
}

#[derive(Clone)]
pub struct AudioIoController {
    shared: Arc<AudioIoShared>,
}

pub struct AudioIoRuntime {
    controller: AudioIoController,
    thread: Option<JoinHandle<()>>,
}

pub struct AudioIoPump {
    controller: AudioIoController,
    audio_io: Option<VoiceAudioIo>,
    device_recovery: Option<PendingDeviceRecovery>,
}

impl AudioIoRuntime {
    pub fn start() -> Result<Self, AudioIoError> {
        Self::start_with(VoiceAudioIo::for_lifecycle())
    }

    pub(crate) fn start_with(audio_io: VoiceAudioIo) -> Result<Self, AudioIoError> {
        let worker_claim = claim_lifecycle_worker()?;
        let muted = audio_io.muted_handle();
        let deafened = audio_io.deafened_handle();
        let master_gain = audio_io.master_gain_handle();
        let input_gain = audio_io.input_gain_handle();
        let echo_reference_enabled = audio_io.echo_reference_enabled();
        let auto_gain_enabled = audio_io.auto_gain_enabled();
        let capture_callback_priority_request = audio_io.capture_callback_priority_request();
        let playout_callback_priority_request = audio_io.playout_callback_priority_request();
        let initial_processing_state = audio_io.capture_processing_state();
        let initial_counters = audio_io.counters();
        let remote = audio_io.remote_playout();
        let streams_remote = audio_io.streams_remote_playout();
        let streams_output = audio_io.streams_output();
        let (commands, receiver) = sync_channel(LIFECYCLE_COMMAND_CAP);
        let shared = Arc::new(AudioIoShared {
            commands,
            ownership: AudioIoOwnership::new(),
            local_playout_free: create_local_playout_buffer_pool(),
            local_playout: ArrayQueue::new(LOCAL_PLAYOUT_QUEUE_CAP),
            local_playout_dispatch_dropped_samples: AtomicU64::new(0),
            shutdown: AtomicBool::new(false),
            lifecycle_worker_panicked: AtomicBool::new(false),
            capture_running: AtomicBool::new(false),
            playout_running: AtomicBool::new(false),
            capture_channels: AtomicU8::new(crate::audio::mix::SOURCE_CHANNELS_MONO),
            muted,
            deafened,
            master_gain,
            input_gain,
            echo_reference_enabled: AtomicBool::new(echo_reference_enabled),
            auto_gain_enabled: AtomicBool::new(auto_gain_enabled),
            capture_os_effects: AtomicBool::new(audio_io.capture_os_effects()),
            input_device_id: ArcSwapOption::empty(),
            output_device_id: ArcSwapOption::empty(),
            built_default_input_id: ArcSwapOption::empty(),
            built_default_output_id: ArcSwapOption::empty(),
            remote,
            streams_remote,
            streams_output,
            streams_output_choice: ArcSwap::from_pointee(StreamsOutputChoice::default()),
            capture_processing_state: ArcSwap::from_pointee(initial_processing_state),
            counters: ArcSwap::from_pointee(initial_counters),
            capture_callback_priority_request,
            playout_callback_priority_request,
            power_throttling_outcome: PowerThrottlingOutcomeProbe::new(),
        });
        let lifecycle = lifecycle_entry(audio_io, receiver);
        let thread_shared = Arc::clone(&shared);
        let thread = std::thread::Builder::new()
            .name("voice-audio-lifecycle".to_string())
            .spawn(move || {
                let worker_claim = worker_claim;
                let result = catch_unwind(AssertUnwindSafe(|| {
                    prepare_realtime_scheduling();
                    #[cfg(target_os = "windows")]
                    let _power_throttling = match PowerThrottlingGuard::disable_current_thread() {
                        Ok(guard) => {
                            thread_shared
                                .power_throttling_outcome
                                .publish(PowerThrottlingOutcome::Disabled);
                            Some(guard)
                        }
                        Err(RtError::PlatformDenied(_)) => {
                            thread_shared
                                .power_throttling_outcome
                                .publish(PowerThrottlingOutcome::PlatformDenied);
                            None
                        }
                        Err(RtError::Unsupported) => {
                            thread_shared
                                .power_throttling_outcome
                                .publish(PowerThrottlingOutcome::Unsupported);
                            None
                        }
                        Err(RtError::AlreadyAcquired) => {
                            unreachable!("power throttling does not use realtime priority state")
                        }
                    };
                    lifecycle(Arc::clone(&thread_shared));
                }));
                if result.is_err() {
                    thread_shared
                        .lifecycle_worker_panicked
                        .store(true, Ordering::Release);
                    record_lifecycle_worker_panic();
                }
                drop(worker_claim);
                if let Err(payload) = result {
                    resume_unwind(payload);
                }
            })
            .map_err(|_| AudioIoError::LifecycleThreadSpawn)?;
        Ok(Self {
            controller: AudioIoController { shared },
            thread: Some(thread),
        })
    }

    pub fn controller(&self) -> AudioIoController {
        self.controller.clone()
    }
}

impl Drop for AudioIoRuntime {
    fn drop(&mut self) {
        self.controller
            .shared
            .shutdown
            .store(true, Ordering::Release);
        let _ = self
            .controller
            .shared
            .commands
            .try_send(LifecycleCommand::Shutdown);
        if let Some(thread) = self.thread.take() {
            finish_lifecycle_worker(thread);
        }
    }
}

impl AudioIoController {
    fn request(&self, operation: LifecycleOperation) -> Result<(), AudioIoError> {
        self.require_healthy_lifecycle_worker()?;
        let (acknowledgement, result) = sync_channel(1);
        let command = LifecycleCommand::Execute(LifecycleRequest {
            operation,
            acknowledgement,
        });
        match self.shared.commands.try_send(command) {
            Ok(()) => {}
            Err(TrySendError::Full(_)) => {
                self.require_healthy_lifecycle_worker()?;
                return Err(AudioIoError::LifecycleCommandQueueFull);
            }
            Err(TrySendError::Disconnected(_)) => {
                self.require_healthy_lifecycle_worker()?;
                return Err(AudioIoError::LifecycleUnavailable);
            }
        }
        match result.recv_timeout(LIFECYCLE_COMMAND_TIMEOUT) {
            Ok(result) => {
                self.require_healthy_lifecycle_worker()?;
                result
            }
            Err(RecvTimeoutError::Timeout) => {
                self.require_healthy_lifecycle_worker()?;
                Err(AudioIoError::LifecycleCommandTimedOut)
            }
            Err(RecvTimeoutError::Disconnected) => {
                self.require_healthy_lifecycle_worker()?;
                Err(AudioIoError::LifecycleUnavailable)
            }
        }
    }

    fn require_healthy_lifecycle_worker(&self) -> Result<(), AudioIoError> {
        if self
            .shared
            .lifecycle_worker_panicked
            .load(Ordering::Acquire)
        {
            return Err(AudioIoError::LifecycleWorkerPanicked);
        }
        Ok(())
    }

    pub fn start_call_audio(&self) -> Result<(), AudioIoError> {
        self.request(LifecycleOperation::StartCallAudio)
    }

    pub fn start_playout(&self) -> Result<(), AudioIoError> {
        self.request(LifecycleOperation::StartPlayout)
    }

    pub fn set_capture_enabled(&self, enabled: bool) -> Result<(), AudioIoError> {
        self.request(LifecycleOperation::SetCaptureEnabled(enabled))
    }

    pub fn set_capture_channels(&self, channels: u8) -> Result<(), AudioIoError> {
        assert!(channels >= crate::audio::mix::SOURCE_CHANNELS_MONO);
        assert!(channels <= crate::audio::mix::SOURCE_CHANNELS_STEREO);
        self.request(LifecycleOperation::SetCaptureChannels(channels))
    }

    pub fn capture_channels(&self) -> u8 {
        let channels = self.shared.capture_channels.load(Ordering::Acquire);
        assert!(channels >= crate::audio::mix::SOURCE_CHANNELS_MONO);
        assert!(channels <= crate::audio::mix::SOURCE_CHANNELS_STEREO);
        channels
    }

    pub fn set_capture_processing(
        &self,
        echo_reference_enabled: bool,
        auto_gain_enabled: bool,
    ) -> Result<(), AudioIoError> {
        if echo_reference_enabled == self.echo_reference_enabled()
            && auto_gain_enabled == self.auto_gain_enabled()
        {
            return Ok(());
        }
        self.request(LifecycleOperation::SetCaptureProcessing {
            echo_reference_enabled,
            auto_gain_enabled,
        })
    }

    pub fn echo_reference_enabled(&self) -> bool {
        self.shared.echo_reference_enabled.load(Ordering::Acquire)
    }

    pub fn auto_gain_enabled(&self) -> bool {
        self.shared.auto_gain_enabled.load(Ordering::Acquire)
    }

    pub fn set_capture_os_effects(&self, enabled: bool) -> Result<(), AudioIoError> {
        if enabled == self.capture_os_effects() {
            return Ok(());
        }
        self.request(LifecycleOperation::SetCaptureOsEffects(enabled))
    }

    pub fn capture_os_effects(&self) -> bool {
        self.shared.capture_os_effects.load(Ordering::Acquire)
    }

    pub fn set_input_device(
        &self,
        device_id: Option<String>,
        input_channels: InputChannels,
    ) -> Result<(), AudioIoError> {
        if let Some(device_id) = device_id.as_deref() {
            assert!(validate_device_id(device_id).is_ok());
        }
        self.request(LifecycleOperation::SetInputDevice(
            device_id,
            input_channels,
        ))
    }

    pub fn input_device_id(&self) -> Option<String> {
        self.shared.input_device_id.load_full().as_deref().cloned()
    }

    pub fn set_output_device(&self, device_id: Option<String>) -> Result<(), AudioIoError> {
        if let Some(device_id) = device_id.as_deref() {
            assert!(validate_device_id(device_id).is_ok());
        }
        self.request(LifecycleOperation::SetOutputDevice(device_id))
    }

    pub fn output_device_id(&self) -> Option<String> {
        self.shared.output_device_id.load_full().as_deref().cloned()
    }

    pub fn set_streams_output(&self, choice: StreamsOutputChoice) -> Result<(), AudioIoError> {
        if let StreamsOutputChoice::Device(id) = &choice {
            assert!(validate_device_id(id).is_ok());
        }
        self.request(LifecycleOperation::SetStreamsOutput(choice.clone()))?;
        self.shared.streams_output_choice.store(Arc::new(choice));
        Ok(())
    }

    pub fn streams_output_choice(&self) -> StreamsOutputChoice {
        self.shared.streams_output_choice.load().as_ref().clone()
    }

    pub fn stop_all(&self) -> Result<(), AudioIoError> {
        self.request(LifecycleOperation::StopAll)
    }

    fn enqueue_device_recovery(
        &self,
        lost: bool,
        loopback_due: bool,
    ) -> Result<Receiver<Result<(), AudioIoError>>, AudioIoError> {
        self.require_healthy_lifecycle_worker()?;
        let (acknowledgement, result) = sync_channel(1);
        let request = LifecycleRequest {
            operation: LifecycleOperation::RecoverLostDevices { lost, loopback_due },
            acknowledgement,
        };
        match self
            .shared
            .commands
            .try_send(LifecycleCommand::Execute(request))
        {
            Ok(()) => Ok(result),
            Err(TrySendError::Full(_)) => {
                self.require_healthy_lifecycle_worker()?;
                Err(AudioIoError::LifecycleCommandQueueFull)
            }
            Err(TrySendError::Disconnected(_)) => {
                self.require_healthy_lifecycle_worker()?;
                Err(AudioIoError::LifecycleUnavailable)
            }
        }
    }

    pub fn set_muted(&self, muted: bool) {
        self.shared.muted.store(muted, Ordering::Release);
    }

    pub fn is_muted(&self) -> bool {
        self.shared.muted.load(Ordering::Acquire)
    }

    pub fn set_deafened(&self, deafened: bool) {
        self.shared.deafened.store(deafened, Ordering::Release);
    }

    pub fn is_deafened(&self) -> bool {
        self.shared.deafened.load(Ordering::Acquire)
    }

    pub fn set_output_gain_q12(&self, gain_q12: u32) {
        self.shared.master_gain.set_target_q12(gain_q12);
    }

    pub fn output_gain_q12(&self) -> u32 {
        self.shared.master_gain.target_q12()
    }

    pub fn set_input_gain_q12(&self, gain_q12: u32) {
        self.shared.input_gain.set_q12(gain_q12);
    }

    pub fn input_gain_q12(&self) -> u32 {
        self.shared.input_gain.q12()
    }

    pub fn capture_processing_state(&self) -> CaptureProcessingState {
        **self.shared.capture_processing_state.load()
    }

    pub fn is_capturing(&self) -> bool {
        self.shared.capture_running.load(Ordering::Acquire)
    }

    pub fn is_playing(&self) -> bool {
        self.shared.playout_running.load(Ordering::Acquire)
    }

    pub fn has_active_transport(&self) -> bool {
        if self.is_capturing() {
            return true;
        }
        self.is_playing()
    }

    pub fn counters(&self) -> AudioIoCounters {
        let mut counters = **self.shared.counters.load();
        counters.lifecycle_power_throttling_outcome =
            self.shared.power_throttling_outcome.snapshot();
        counters.playout_local_dropped_samples = counters
            .playout_local_dropped_samples
            .checked_add(
                self.shared
                    .local_playout_dispatch_dropped_samples
                    .load(Ordering::Relaxed),
            )
            .expect("local playout dropped-sample counter fits u64");
        counters
    }

    pub fn push_local_playout(&self, frame: LocalPlayoutFrame<'_>) -> Result<usize, AudioIoError> {
        assert!(!frame.samples.is_empty());
        assert!(frame.channels >= SOURCE_CHANNELS_MONO);
        assert!(frame.channels <= SOURCE_CHANNELS_STEREO);
        let sample_count = frame.samples.len();
        let channel_count = usize::from(frame.channels);
        assert!(sample_count.is_multiple_of(channel_count));
        assert!(sample_count <= LOCAL_PLAYOUT_SAMPLES_MAX);
        if !self.is_playing() {
            return Err(AudioIoError::PlayoutNotRunning);
        }
        let Some(mut samples) = self.shared.local_playout_free.pop() else {
            return Err(AudioIoError::LocalPlayoutQueueFull);
        };
        samples[..sample_count].copy_from_slice(frame.samples);
        let frames = sample_count / channel_count;
        let owned = OwnedLocalPlayoutFrame {
            channels: frame.channels,
            sample_count,
            samples,
        };
        match self.shared.local_playout.push(owned) {
            Ok(()) => Ok(frames),
            Err(owned) => {
                let result = self.shared.local_playout_free.push(owned.samples);
                assert!(result.is_ok());
                Err(AudioIoError::LocalPlayoutQueueFull)
            }
        }
    }

    fn record_local_playout_dispatch_drop(&self, channels: u8, sample_count: usize) {
        assert!(channels >= SOURCE_CHANNELS_MONO);
        assert!(channels <= SOURCE_CHANNELS_STEREO);
        assert!(sample_count.is_multiple_of(usize::from(channels)));
        let frame_count = sample_count / usize::from(channels);
        let output_samples = frame_count
            .checked_mul(usize::from(SOURCE_CHANNELS_STEREO))
            .expect("local playout dropped-sample count fits usize");
        let output_samples =
            u64::try_from(output_samples).expect("local playout dropped-sample count fits u64");
        self.shared
            .local_playout_dispatch_dropped_samples
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |current| {
                current.checked_add(output_samples)
            })
            .expect("local playout dropped-sample counter fits u64");
    }

    pub fn clear_pump_queues(&self) {
        assert!(!self.shared.ownership.pump_is_active());
        for _ in 0..LOCAL_PLAYOUT_QUEUE_CAP {
            let Some(frame) = self.shared.local_playout.pop() else {
                break;
            };
            let result = self.shared.local_playout_free.push(frame.samples);
            assert!(result.is_ok());
        }
        assert!(self.shared.local_playout.is_empty());
    }

    pub fn acquire_pump(&self) -> Result<AudioIoPump, AudioIoError> {
        self.require_healthy_lifecycle_worker()?;
        if !self.shared.ownership.try_activate_pump() {
            return Err(AudioIoError::PumpAlreadyActive);
        }
        match self.shared.commands.try_send(LifecycleCommand::PumpAcquire) {
            Ok(()) => {}
            Err(TrySendError::Full(_)) => {
                self.shared.ownership.cancel_pump_activation();
                self.require_healthy_lifecycle_worker()?;
                return Err(AudioIoError::LifecycleCommandQueueFull);
            }
            Err(TrySendError::Disconnected(_)) => {
                self.shared.ownership.cancel_pump_activation();
                self.require_healthy_lifecycle_worker()?;
                return Err(AudioIoError::LifecycleUnavailable);
            }
        }
        let deadline = Instant::now() + PUMP_HANDOFF_TIMEOUT;
        loop {
            if let Err(error) = self.require_healthy_lifecycle_worker() {
                self.shared.ownership.cancel_pump_activation();
                return Err(error);
            }
            if let Some(audio_io) = self.shared.ownership.take_for_pump() {
                return Ok(AudioIoPump {
                    controller: self.clone(),
                    audio_io: Some(audio_io),
                    device_recovery: None,
                });
            }
            if Instant::now() >= deadline {
                self.shared.ownership.cancel_pump_activation();
                return Err(AudioIoError::PumpHandoffTimedOut);
            }
            std::thread::sleep(LIFECYCLE_WAIT);
        }
    }
}

impl AudioIoPump {
    pub fn reconcile(&mut self) -> Result<(), AudioIoError> {
        self.controller.require_healthy_lifecycle_worker()?;
        if self.controller.shared.ownership.relinquish_is_requested() {
            if let Some(audio_io) = self.audio_io.as_ref() {
                self.publish_counters_for(audio_io);
            }
            self.controller
                .shared
                .ownership
                .try_return_from_pump(&mut self.audio_io);
            return self.poll_device_recovery();
        }
        if self.audio_io.is_none() {
            self.audio_io = self.controller.shared.ownership.try_take_for_pump();
        }
        self.poll_device_recovery()?;
        let Some(audio_io) = self.audio_io.as_mut() else {
            return Ok(());
        };
        for _ in 0..LOCAL_PLAYOUT_QUEUE_CAP {
            let Some(frame) = self.controller.shared.local_playout.pop() else {
                break;
            };
            let result = audio_io.push_local_playout(LocalPlayoutFrame {
                channels: frame.channels,
                samples: &frame.samples[..frame.sample_count],
            });
            let dispatch_error = match result {
                Ok(_) => None,
                Err(AudioIoError::PlayoutNotRunning) => {
                    self.controller
                        .record_local_playout_dispatch_drop(frame.channels, frame.sample_count);
                    None
                }
                Err(error) => Some(error),
            };
            let result = self
                .controller
                .shared
                .local_playout_free
                .push(frame.samples);
            assert!(result.is_ok());
            if let Some(error) = dispatch_error {
                return Err(error);
            }
        }
        Ok(())
    }

    pub fn drain_capture_frame_at(
        &mut self,
        out: &mut [i16],
        references: &mut EchoReferenceFrames,
    ) -> Result<Option<u64>, AudioIoError> {
        let Some(audio_io) = self.audio_io.as_mut() else {
            return Ok(None);
        };
        audio_io.drain_capture_frame_at(out, references)
    }

    pub fn capture_channels(&self) -> u8 {
        self.audio_io.as_ref().map_or_else(
            || self.controller.capture_channels(),
            VoiceAudioIo::capture_channels,
        )
    }

    pub fn is_muted(&self) -> bool {
        self.controller.is_muted()
    }

    pub fn remote_playout(&self) -> &Arc<RemotePlayout> {
        &self.controller.shared.remote
    }

    pub fn streams_remote_playout(&self) -> Option<&Arc<RemotePlayout>> {
        self.controller.shared.streams_remote.as_ref()
    }

    pub fn streams_playout_device(&self) -> Option<PlayoutDevice> {
        self.audio_io
            .as_ref()
            .and_then(VoiceAudioIo::streams_playout_device)
    }

    pub fn playout_device(&self) -> Option<PlayoutDevice> {
        self.audio_io
            .as_ref()
            .and_then(VoiceAudioIo::playout_device)
    }

    pub fn request_device_recovery(&mut self) -> Result<(), AudioIoError> {
        self.poll_device_recovery()?;
        if self.device_recovery.is_some() {
            return Ok(());
        }
        let now = Instant::now();
        if let Some(audio_io) = self.audio_io.as_mut() {
            audio_io.watch_capture_stall(now);
        }
        let (lost, loopback_due) = self.audio_io.as_ref().map_or((false, false), |audio_io| {
            (
                audio_io.has_lost_device(),
                audio_io.output_loopback_due(now),
            )
        });
        let result = self
            .controller
            .enqueue_device_recovery(lost, loopback_due)?;
        self.device_recovery = Some(PendingDeviceRecovery {
            result,
            deadline: Instant::now() + LIFECYCLE_COMMAND_TIMEOUT,
        });
        Ok(())
    }

    pub fn publish_counters(&self) {
        if let Some(audio_io) = self.audio_io.as_ref() {
            self.publish_counters_for(audio_io);
        }
    }

    fn publish_counters_for(&self, audio_io: &VoiceAudioIo) {
        publish_audio_io_snapshot(&self.controller.shared, audio_io);
    }

    fn poll_device_recovery(&mut self) -> Result<(), AudioIoError> {
        if let Err(error) = self.controller.require_healthy_lifecycle_worker() {
            self.device_recovery = None;
            return Err(error);
        }
        let Some(pending) = self.device_recovery.as_ref() else {
            return Ok(());
        };
        match pending.result.try_recv() {
            Ok(result) => {
                self.device_recovery = None;
                result
            }
            Err(TryRecvError::Empty) if Instant::now() < pending.deadline => Ok(()),
            Err(TryRecvError::Empty) => {
                self.device_recovery = None;
                Err(AudioIoError::LifecycleCommandTimedOut)
            }
            Err(TryRecvError::Disconnected) => {
                self.device_recovery = None;
                self.controller.require_healthy_lifecycle_worker()?;
                Err(AudioIoError::LifecycleUnavailable)
            }
        }
    }
}

impl Drop for AudioIoPump {
    fn drop(&mut self) {
        if let Some(audio_io) = self.audio_io.as_ref() {
            self.publish_counters_for(audio_io);
        }
        self.controller
            .shared
            .ownership
            .deactivate_pump(&mut self.audio_io);
    }
}

fn lifecycle_entry(
    audio_io: VoiceAudioIo,
    receiver: Receiver<LifecycleCommand>,
) -> impl FnOnce(Arc<AudioIoShared>) + Send {
    move |shared| {
        lifecycle_loop(audio_io, receiver, shared);
    }
}

fn lifecycle_loop(
    audio_io: VoiceAudioIo,
    receiver: Receiver<LifecycleCommand>,
    shared: Arc<AudioIoShared>,
) {
    let mut audio_io = Some(audio_io);
    while !shared.shutdown.load(Ordering::Acquire) {
        service_audio_callback_priority_requests(&shared);
        if audio_io.is_none() {
            audio_io = shared.ownership.take_for_lifecycle();
        }
        let command = match receiver.recv_timeout(LIFECYCLE_IDLE_WAIT) {
            Ok(command) => command,
            Err(RecvTimeoutError::Timeout) => continue,
            Err(RecvTimeoutError::Disconnected) => break,
        };
        match command {
            LifecycleCommand::Execute(request) => {
                let result = execute_lifecycle_request(&mut audio_io, &shared, request.operation);
                service_audio_callback_priority_requests(&shared);
                let _ = request.acknowledgement.send(result);
            }
            LifecycleCommand::PumpAcquire => {
                if shared.ownership.pump_is_active() {
                    return_to_active_pump(&mut audio_io, &shared);
                }
            }
            LifecycleCommand::Shutdown => break,
        }
    }
    shared.ownership.request_relinquish();
    if audio_io.is_none() {
        let deadline = Instant::now() + PUMP_HANDOFF_TIMEOUT;
        while audio_io.is_none() {
            if Instant::now() >= deadline {
                break;
            }
            audio_io = shared.ownership.take_for_lifecycle();
            if audio_io.is_none() {
                std::thread::sleep(LIFECYCLE_WAIT);
            }
        }
    }
    let Some(mut audio_io) = audio_io else {
        record_stranded_lifecycle_ownership();
        return;
    };
    audio_io.stop_all();
}

fn service_audio_callback_priority_requests(shared: &AudioIoShared) {
    shared.capture_callback_priority_request.service_pending();
    shared.playout_callback_priority_request.service_pending();
}

fn execute_lifecycle_request(
    audio_io: &mut Option<VoiceAudioIo>,
    shared: &AudioIoShared,
    operation: LifecycleOperation,
) -> Result<(), AudioIoError> {
    let result = execute_with_audio_io(audio_io, shared, operation);
    if let Some(streams) = shared.streams_output.as_ref() {
        sync_streams_output(streams, Instant::now());
    }
    result
}

fn execute_with_audio_io(
    audio_io: &mut Option<VoiceAudioIo>,
    shared: &AudioIoShared,
    operation: LifecycleOperation,
) -> Result<(), AudioIoError> {
    if let LifecycleOperation::RecoverLostDevices { lost, loopback_due } = operation
        && !recovery_poll_needs_audio_io(shared, lost, loopback_due)
    {
        return Ok(());
    }
    acquire_from_pump(audio_io, shared)?;
    #[cfg(target_os = "macos")]
    let retry = operation.clone();
    let result = apply_owned_lifecycle_operation(audio_io, shared, operation);
    #[cfg(target_os = "macos")]
    let result = match owned_audio_io(audio_io).take_voice_processing_stage_request() {
        Some(stage_request) => {
            assert_eq!(result, Err(AudioIoError::VoiceProcessingStageRequired));
            return_to_active_pump(audio_io, shared);
            let staged = stage_request.prepare();
            acquire_from_pump(audio_io, shared)?;
            owned_audio_io(audio_io).offer_staged_voice_processing(staged);
            let result = apply_owned_lifecycle_operation(audio_io, shared, retry);
            owned_audio_io(audio_io).discard_staged_voice_processing();
            result
        }
        None => result,
    };
    return_to_active_pump(audio_io, shared);
    result
}

fn owned_audio_io(audio_io: &mut Option<VoiceAudioIo>) -> &mut VoiceAudioIo {
    audio_io
        .as_mut()
        .expect("audio lifecycle owns audio io after acquisition")
}

fn apply_owned_lifecycle_operation(
    audio_io: &mut Option<VoiceAudioIo>,
    shared: &AudioIoShared,
    operation: LifecycleOperation,
) -> Result<(), AudioIoError> {
    let audio_io = owned_audio_io(audio_io);
    let result = apply_lifecycle_operation(audio_io, operation);
    publish_audio_io_snapshot(shared, audio_io);
    result
}

fn acquire_from_pump(
    audio_io: &mut Option<VoiceAudioIo>,
    shared: &AudioIoShared,
) -> Result<(), AudioIoError> {
    if audio_io.is_some() {
        return Ok(());
    }
    shared.ownership.request_relinquish();
    let deadline = Instant::now() + PUMP_HANDOFF_TIMEOUT;
    loop {
        if let Some(returned) = shared.ownership.take_for_lifecycle() {
            *audio_io = Some(returned);
            return Ok(());
        }
        if Instant::now() >= deadline {
            shared.ownership.cancel_relinquish();
            return Err(AudioIoError::PumpHandoffTimedOut);
        }
        std::thread::sleep(LIFECYCLE_WAIT);
    }
}

fn return_to_active_pump(audio_io: &mut Option<VoiceAudioIo>, shared: &AudioIoShared) {
    shared.ownership.deliver_from_lifecycle(audio_io);
}

fn apply_lifecycle_operation(
    audio_io: &mut VoiceAudioIo,
    operation: LifecycleOperation,
) -> Result<(), AudioIoError> {
    let result = match operation {
        LifecycleOperation::StartCallAudio => audio_io.start_call_audio(),
        LifecycleOperation::StartPlayout => audio_io.start_playout(),
        LifecycleOperation::SetCaptureEnabled(enabled) => {
            if enabled {
                audio_io.start_capture()
            } else {
                audio_io.stop_capture()
            }
        }
        LifecycleOperation::SetCaptureChannels(channels) => audio_io.set_capture_channels(channels),
        LifecycleOperation::SetCaptureProcessing {
            echo_reference_enabled,
            auto_gain_enabled,
        } => audio_io.set_capture_processing(echo_reference_enabled, auto_gain_enabled),
        LifecycleOperation::SetCaptureOsEffects(enabled) => {
            audio_io.set_capture_os_effects(enabled)
        }
        LifecycleOperation::SetInputDevice(device_id, input_channels) => {
            audio_io.set_input_device(device_id, input_channels)
        }
        LifecycleOperation::SetOutputDevice(device_id) => audio_io.set_output_device(device_id),
        LifecycleOperation::SetStreamsOutput(choice) => {
            audio_io.set_streams_output(choice);
            Ok(())
        }
        LifecycleOperation::StopAll => {
            audio_io.stop_all();
            Ok(())
        }
        LifecycleOperation::RecoverLostDevices { .. } => audio_io.recover_lost_devices(),
    };
    #[cfg(any(target_os = "windows", target_os = "linux"))]
    audio_io.sync_output_loopback(Instant::now());
    audio_io.refresh_streams_output();
    result
}

fn recovery_poll_needs_audio_io(shared: &AudioIoShared, lost: bool, loopback_due: bool) -> bool {
    lost || loopback_due
        || followed_default_changed(shared)
        || explicit_output_loopback_target_changed(shared)
}

#[cfg(target_os = "linux")]
fn explicit_output_loopback_target_changed(shared: &AudioIoShared) -> bool {
    let Some(output_device_id) = shared.output_device_id.load_full() else {
        return false;
    };
    let explicit = match shared.counters.load().output_loopback {
        OutputLoopbackStatus::AecDisabled | OutputLoopbackStatus::NoCaptureReference => {
            return false;
        }
        status => status == OutputLoopbackStatus::ExplicitOutputDevice,
    };
    let is_default =
        default_device_id(DeviceDirection::Output).as_deref() == Some(output_device_id.as_str());
    explicit == is_default
}

#[cfg(not(target_os = "linux"))]
fn explicit_output_loopback_target_changed(shared: &AudioIoShared) -> bool {
    let _ = shared;
    false
}

fn followed_default_changed(shared: &AudioIoShared) -> bool {
    let input = shared.capture_running.load(Ordering::Acquire)
        && shared.input_device_id.load().is_none()
        && published_id_differs(
            &shared.built_default_input_id,
            default_device_id(DeviceDirection::Input),
        );
    if input {
        return true;
    }
    shared.playout_running.load(Ordering::Acquire)
        && shared.output_device_id.load().is_none()
        && published_id_differs(
            &shared.built_default_output_id,
            default_device_id(DeviceDirection::Output),
        )
}

fn published_id_differs(published: &ArcSwapOption<String>, current: Option<String>) -> bool {
    published.load().as_deref().map(String::as_str) != current.as_deref()
}

fn publish_audio_io_snapshot(shared: &AudioIoShared, audio_io: &VoiceAudioIo) {
    shared
        .capture_running
        .store(audio_io.is_capturing(), Ordering::Release);
    shared
        .playout_running
        .store(audio_io.is_playing(), Ordering::Release);
    shared
        .capture_channels
        .store(audio_io.capture_channels(), Ordering::Release);
    shared
        .echo_reference_enabled
        .store(audio_io.echo_reference_enabled(), Ordering::Release);
    shared
        .auto_gain_enabled
        .store(audio_io.auto_gain_enabled(), Ordering::Release);
    shared
        .capture_os_effects
        .store(audio_io.capture_os_effects(), Ordering::Release);
    shared.input_device_id.store(
        audio_io
            .input_device_id()
            .map(|value| Arc::new(value.to_string())),
    );
    shared.output_device_id.store(
        audio_io
            .output_device_id()
            .map(|value| Arc::new(value.to_string())),
    );
    shared.built_default_input_id.store(
        audio_io
            .built_default_input_id()
            .map(|value| Arc::new(value.to_string())),
    );
    shared.built_default_output_id.store(
        audio_io
            .built_default_output_id()
            .map(|value| Arc::new(value.to_string())),
    );
    shared
        .capture_processing_state
        .store(Arc::new(audio_io.capture_processing_state()));
    let mut counters = audio_io.counters();
    counters.lifecycle_power_throttling_outcome = shared.power_throttling_outcome.snapshot();
    shared.counters.store(Arc::new(counters));
}
