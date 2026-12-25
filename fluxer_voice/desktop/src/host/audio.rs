// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{Receiver, RecvTimeoutError, SyncSender, sync_channel};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use parking_lot::Mutex;

use super::capture::DeviceFrame;
use super::protocol::StreamsOutputMode;
use super::ring::Ring;
use crate::audio::io::{
    AudioIoController, AudioIoError, AudioIoPump, AudioIoRuntime, CHROMIUM_TRANSPORT_SUFFIXES,
    CaptureError, CaptureProcessingState, DeviceDirection, DeviceInfo, EchoCanceller,
    INPUT_GAIN_Q12_MAX, INPUT_GAIN_UNITY_Q12, InputChannels, LocalPlayoutFrame, PlayoutBucket,
    PlayoutDevice, REMOTE_PLAYOUT_STREAMS_MAX, RemotePacket, RemotePlayout, RemotePlayoutStats,
    StreamsOutputChoice, list_devices, playout_bucket, validate_device_id,
};
use crate::audio::mix::{SOURCE_CHANNELS_MONO, SOURCE_CHANNELS_STEREO};
use fluxer_voice_client_core::playout::{PlayoutStreamConfig, SpeakingEdge};

pub const AUDIO_FAILURES_QUEUED_MAX: usize = 16;
pub const AUDIO_CONTROLS_QUEUED_MAX: usize = 64;
pub const DEVICE_FRAMES_PER_TICK_MAX: usize = 16;
pub const DEVICE_RECOVERY_INTERVAL: Duration = Duration::from_millis(500);
pub const HOT_PLUG_INTERVAL: Duration = Duration::from_secs(2);
pub const AUDIO_THREADS: usize = 2;
const PREDECESSOR_POLL_INTERVAL: Duration = Duration::from_millis(10);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AudioFailure {
    Microphone,
    MicrophonePermission,
    Playout,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AudioProcessing {
    pub echo_reference: bool,
    pub auto_gain: bool,
    pub os_effects: bool,
}

impl Default for AudioProcessing {
    fn default() -> Self {
        Self {
            echo_reference: true,
            auto_gain: true,
            os_effects: false,
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub enum DeviceChoice {
    #[default]
    Default,
    Id(String),
    Label(String),
}

impl DeviceChoice {
    #[must_use]
    pub fn resolve(&self, devices: &[DeviceInfo]) -> Option<String> {
        match self {
            Self::Default => None,
            Self::Id(id) => devices
                .iter()
                .any(|device| device.id == *id)
                .then(|| id.clone()),
            Self::Label(label) => {
                let base = without_chromium_suffix(label);
                devices
                    .iter()
                    .find(|device| device.label == *label)
                    .or_else(|| {
                        devices
                            .iter()
                            .find(|device| without_chromium_suffix(&device.label) == base)
                    })
                    .map(|device| device.id.clone())
            }
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub enum StreamsChoice {
    #[default]
    SameAsVoice,
    SystemDefault,
    Device(DeviceChoice),
}

#[must_use]
pub fn streams_choice(
    mode: StreamsOutputMode,
    device_id: Option<String>,
    label: Option<String>,
) -> Option<StreamsChoice> {
    let device = match (device_id, label) {
        (Some(id), _) if validate_device_id(&id).is_ok() => Some(DeviceChoice::Id(id)),
        (None, Some(label)) if validate_device_id(&label).is_ok() => {
            Some(DeviceChoice::Label(label))
        }
        (None, None) => None,
        _ => return None,
    };
    match (mode, device) {
        (StreamsOutputMode::SameAsVoice, None) => Some(StreamsChoice::SameAsVoice),
        (StreamsOutputMode::SystemDefault, None) => Some(StreamsChoice::SystemDefault),
        (StreamsOutputMode::Device, Some(device)) => Some(StreamsChoice::Device(device)),
        _ => None,
    }
}

#[derive(Debug)]
pub struct RemoteRoutes {
    streams: Vec<u32>,
}

impl Default for RemoteRoutes {
    fn default() -> Self {
        Self {
            streams: Vec::with_capacity(REMOTE_PLAYOUT_STREAMS_MAX),
        }
    }
}

impl RemoteRoutes {
    pub fn route(&mut self, stream: u32, bucket: PlayoutBucket) -> PlayoutBucket {
        self.forget(stream);
        if bucket == PlayoutBucket::Voice || self.streams.len() >= REMOTE_PLAYOUT_STREAMS_MAX {
            return PlayoutBucket::Voice;
        }
        self.streams.push(stream);
        assert!(self.streams.len() <= REMOTE_PLAYOUT_STREAMS_MAX);
        PlayoutBucket::Streams
    }

    pub fn bucket(&self, stream: u32) -> PlayoutBucket {
        if self.streams.contains(&stream) {
            PlayoutBucket::Streams
        } else {
            PlayoutBucket::Voice
        }
    }

    pub fn forget(&mut self, stream: u32) {
        self.streams.retain(|routed| *routed != stream);
    }

    pub fn clear(&mut self) {
        self.streams.clear();
    }
}

fn without_chromium_suffix(label: &str) -> &str {
    let Some((base, suffix)) = label
        .strip_suffix(')')
        .and_then(|rest| rest.rsplit_once(" ("))
    else {
        return label;
    };
    if is_usb_model_id(suffix) || is_mac_transport(suffix) {
        base
    } else {
        label
    }
}

fn is_usb_model_id(suffix: &str) -> bool {
    suffix.len() == 9
        && suffix.char_indices().all(|(index, c)| {
            if index == 4 {
                c == ':'
            } else {
                c.is_ascii_hexdigit()
            }
        })
}

fn is_mac_transport(suffix: &str) -> bool {
    cfg!(target_os = "macos") && CHROMIUM_TRANSPORT_SUFFIXES.contains(&suffix)
}

pub trait AudioDevices: Send {
    fn start(&mut self);

    fn stop(&mut self);

    fn threads(&self) -> usize;

    fn set_capture(&mut self, channels: Option<u16>);

    fn set_processing(&mut self, processing: AudioProcessing);

    fn set_input_device(&mut self, choice: DeviceChoice, channels: InputChannels);

    fn set_output_device(&mut self, choice: DeviceChoice);

    fn set_streams_output(&mut self, choice: StreamsChoice) {
        let _ = choice;
    }

    fn set_deafened(&mut self, deafened: bool);

    fn set_input_gain_q12(&mut self, gain_q12: u32);

    fn poll(&mut self, failed: &mut dyn FnMut(AudioFailure));

    fn ready(&mut self) -> bool;

    fn capture_callbacks(&self) -> Option<u64>;

    fn drain_capture(&mut self, frame: &mut DeviceFrame) -> bool;

    fn add_remote(&mut self, stream: u32, config: PlayoutStreamConfig) -> bool;

    fn push_local(&mut self, channels: u8, samples: &[i16]) -> bool;

    fn push_remote(&mut self, stream: u32, packet: RemotePacket<'_>) -> bool;

    fn set_remote_gain(&mut self, stream: u32, gain: f32, pan: f32);

    fn set_remote_minimum_delay(&mut self, stream: u32, minimum: Duration);

    fn remove_remote(&mut self, stream: u32) -> bool;

    fn take_remote_events(
        &mut self,
        edges: &mut Vec<SpeakingEdge>,
        stats: &mut Vec<RemotePlayoutStats>,
    );

    fn playout_device(&mut self) -> Option<PlayoutDevice>;

    fn playout_device_for(&mut self, stream: u32) -> Option<PlayoutDevice> {
        let _ = stream;
        self.playout_device()
    }

    fn echo_canceller(&self) -> EchoCanceller;

    fn capture_processing(&self) -> CaptureProcessingState {
        CaptureProcessingState::default()
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
struct Desired {
    capture: Option<u16>,
    processing: AudioProcessing,
    input: DeviceChoice,
    input_channels: InputChannels,
    output: DeviceChoice,
    streams: StreamsChoice,
}

#[derive(Debug, PartialEq, Eq)]
enum Control {
    Capture(Option<u16>),
    Processing(AudioProcessing),
    Input(DeviceChoice, InputChannels),
    InputChannels(InputChannels),
    Output(DeviceChoice),
    Streams(StreamsChoice),
    Stop,
}

impl Control {
    fn failure(&self) -> AudioFailure {
        match self {
            Self::Output(_) | Self::Streams(_) | Self::Stop => AudioFailure::Playout,
            Self::Capture(_) | Self::Processing(_) | Self::Input(..) | Self::InputChannels(_) => {
                AudioFailure::Microphone
            }
        }
    }

    fn record(&self, desired: &mut Desired) {
        match self {
            Self::Capture(channels) => desired.capture = *channels,
            Self::Processing(processing) => desired.processing = *processing,
            Self::Input(choice, channels) => {
                desired.input.clone_from(choice);
                desired.input_channels = *channels;
            }
            Self::InputChannels(channels) => desired.input_channels = *channels,
            Self::Output(choice) => desired.output.clone_from(choice),
            Self::Streams(choice) => desired.streams.clone_from(choice),
            Self::Stop => {}
        }
    }
}

struct WorkerShared {
    ready: Mutex<Option<(AudioIoPump, AudioIoController)>>,
    failures: Ring<AudioFailure>,
    stop: AtomicBool,
}

impl WorkerShared {
    fn fail(&self, failure: AudioFailure) {
        self.failures.push(failure);
    }
}

struct Worker {
    controls: SyncSender<Control>,
    shared: Arc<WorkerShared>,
    join: JoinHandle<()>,
}

type WorkerBody = Arc<dyn Fn(&WorkerShared, &Receiver<Control>, Desired) + Send + Sync>;

pub struct NativeAudio {
    desired: Desired,
    deafened: bool,
    input_gain_q12: u32,
    body: WorkerBody,
    worker: Option<Worker>,
    retiring: Option<JoinHandle<()>>,
    io: Option<AudioIoPump>,
    controller: Option<AudioIoController>,
    spawn_failed: bool,
    io_failed: Option<AudioFailure>,
    next_recovery: Instant,
    routes: RemoteRoutes,
}

impl NativeAudio {
    #[must_use]
    pub fn new() -> Self {
        Self::with_body(Arc::new(run_worker))
    }

    fn with_body(body: WorkerBody) -> Self {
        Self {
            desired: Desired::default(),
            deafened: false,
            input_gain_q12: INPUT_GAIN_UNITY_Q12,
            body,
            worker: None,
            retiring: None,
            io: None,
            controller: None,
            spawn_failed: false,
            io_failed: None,
            next_recovery: Instant::now(),
            routes: RemoteRoutes::default(),
        }
    }

    fn remote_for(&self, stream: u32) -> Option<&Arc<RemotePlayout>> {
        let io = self.io.as_ref()?;
        match self.routes.bucket(stream) {
            PlayoutBucket::Voice => Some(io.remote_playout()),
            PlayoutBucket::Streams => io
                .streams_remote_playout()
                .or_else(|| Some(io.remote_playout())),
        }
    }

    fn send(&mut self, control: Control) {
        let Some(worker) = &self.worker else {
            return;
        };
        let failure = control.failure();
        if worker.controls.try_send(control).is_err() {
            worker.shared.fail(failure);
        }
    }

    fn take_ready(&mut self) {
        if self.io.is_some() {
            return;
        }
        let Some(worker) = &self.worker else {
            return;
        };
        let Some((io, controller)) = worker
            .shared
            .ready
            .try_lock()
            .and_then(|mut slot| slot.take())
        else {
            return;
        };
        controller.set_deafened(self.deafened);
        controller.set_input_gain_q12(self.input_gain_q12);
        self.io = Some(io);
        self.controller = Some(controller);
        self.next_recovery = Instant::now() + DEVICE_RECOVERY_INTERVAL;
    }
}

impl Default for NativeAudio {
    fn default() -> Self {
        Self::new()
    }
}

impl Drop for NativeAudio {
    fn drop(&mut self) {
        self.stop();
    }
}

impl AudioDevices for NativeAudio {
    fn start(&mut self) {
        if self.worker.is_some() {
            return;
        }
        let (controls, receiver) = sync_channel(AUDIO_CONTROLS_QUEUED_MAX);
        let shared = Arc::new(WorkerShared {
            ready: Mutex::new(None),
            failures: Ring::new(AUDIO_FAILURES_QUEUED_MAX),
            stop: AtomicBool::new(false),
        });
        let worker_shared = Arc::clone(&shared);
        let mut desired = self.desired.clone();
        let body = Arc::clone(&self.body);
        let predecessor = self.retiring.take();
        match thread::Builder::new()
            .name("fluxer-voice-audio".to_owned())
            .spawn(move || {
                if let Some(predecessor) = predecessor
                    && !await_predecessor(predecessor, &worker_shared, &receiver, &mut desired)
                {
                    return;
                }
                body(&worker_shared, &receiver, desired);
            }) {
            Ok(join) => {
                self.worker = Some(Worker {
                    controls,
                    shared,
                    join,
                });
            }
            Err(_) => self.spawn_failed = true,
        }
    }

    fn stop(&mut self) {
        self.io = None;
        self.controller = None;
        self.io_failed = None;
        self.routes.clear();
        let Some(worker) = self.worker.take() else {
            return;
        };
        worker.shared.stop.store(true, Ordering::Release);
        let _ = worker.controls.try_send(Control::Stop);
        drop(worker.controls);
        drop(worker.shared.ready.lock().take());
        self.retiring = Some(worker.join);
    }

    fn threads(&self) -> usize {
        if self.worker.is_some() {
            AUDIO_THREADS
        } else {
            0
        }
    }

    fn set_capture(&mut self, channels: Option<u16>) {
        if self.desired.capture == channels {
            return;
        }
        self.desired.capture = channels;
        self.send(Control::Capture(channels));
    }

    fn set_processing(&mut self, processing: AudioProcessing) {
        if self.desired.processing == processing {
            return;
        }
        self.desired.processing = processing;
        self.send(Control::Processing(processing));
    }

    fn set_input_device(&mut self, choice: DeviceChoice, channels: InputChannels) {
        let control = if self.desired.input != choice {
            Control::Input(choice, channels)
        } else if self.desired.input_channels != channels {
            Control::InputChannels(channels)
        } else {
            return;
        };
        control.record(&mut self.desired);
        self.send(control);
    }

    fn set_output_device(&mut self, choice: DeviceChoice) {
        if self.desired.output == choice {
            return;
        }
        self.desired.output.clone_from(&choice);
        self.send(Control::Output(choice));
    }

    fn set_streams_output(&mut self, choice: StreamsChoice) {
        if self.desired.streams == choice {
            return;
        }
        self.desired.streams.clone_from(&choice);
        self.send(Control::Streams(choice));
    }

    fn set_deafened(&mut self, deafened: bool) {
        self.deafened = deafened;
        if let Some(controller) = &self.controller {
            controller.set_deafened(deafened);
        }
    }

    fn set_input_gain_q12(&mut self, gain_q12: u32) {
        assert!(gain_q12 <= INPUT_GAIN_Q12_MAX);
        self.input_gain_q12 = gain_q12;
        if let Some(controller) = &self.controller {
            controller.set_input_gain_q12(gain_q12);
        }
    }

    fn poll(&mut self, failed: &mut dyn FnMut(AudioFailure)) {
        if std::mem::take(&mut self.spawn_failed) {
            failed(AudioFailure::Playout);
        }
        if let Some(worker) = &self.worker {
            while let Some(failure) = worker.shared.failures.pop() {
                failed(failure);
            }
        }
        self.take_ready();
        let Some(io) = self.io.as_mut() else {
            return;
        };
        let mut outcome = io.reconcile();
        let now = Instant::now();
        if now >= self.next_recovery {
            self.next_recovery = now + DEVICE_RECOVERY_INTERVAL;
            io.publish_counters();
            outcome = outcome.and(io.request_device_recovery());
        }
        let failure = outcome.err().map(|error| io_failure(&error));
        if let Some(reported) = failure
            && failure != self.io_failed
        {
            failed(reported);
        }
        self.io_failed = failure;
    }

    fn ready(&mut self) -> bool {
        self.take_ready();
        self.io.is_some()
    }

    fn capture_callbacks(&self) -> Option<u64> {
        self.io.as_ref()?;
        Some(self.controller.as_ref()?.counters().capture_callbacks)
    }

    fn drain_capture(&mut self, frame: &mut DeviceFrame) -> bool {
        let Some(io) = self.io.as_mut() else {
            return false;
        };
        let channels = u16::from(io.capture_channels());
        let (pcm, references) = frame.parts_mut(channels);
        match io.drain_capture_frame_at(pcm, references) {
            Ok(Some(pts_us)) => {
                frame.pts_us = pts_us;
                true
            }
            Ok(None) | Err(_) => false,
        }
    }

    fn add_remote(&mut self, stream: u32, config: PlayoutStreamConfig) -> bool {
        let Some(io) = self.io.as_ref() else {
            return false;
        };
        let bucket = playout_bucket(config.music, io.streams_remote_playout().is_some());
        self.routes.route(stream, bucket);
        self.remote_for(stream)
            .is_some_and(|remote| remote.add(stream, config))
    }

    fn push_local(&mut self, channels: u8, samples: &[i16]) -> bool {
        if self.io.is_none() || samples.is_empty() {
            return false;
        }
        self.controller.as_ref().is_some_and(|controller| {
            controller
                .push_local_playout(LocalPlayoutFrame { channels, samples })
                .is_ok()
        })
    }

    fn push_remote(&mut self, stream: u32, packet: RemotePacket<'_>) -> bool {
        self.remote_for(stream)
            .is_some_and(|remote| remote.push(stream, packet))
    }

    fn set_remote_gain(&mut self, stream: u32, gain: f32, pan: f32) {
        if let Some(remote) = self.remote_for(stream) {
            remote.set_gain(stream, gain, pan);
        }
    }

    fn set_remote_minimum_delay(&mut self, stream: u32, minimum: Duration) {
        if let Some(remote) = self.remote_for(stream) {
            remote.set_minimum_delay(stream, minimum);
        }
    }

    fn remove_remote(&mut self, stream: u32) -> bool {
        let removed = self
            .remote_for(stream)
            .is_none_or(|remote| remote.remove(stream));
        if removed {
            self.routes.forget(stream);
        }
        removed
    }

    fn take_remote_events(
        &mut self,
        edges: &mut Vec<SpeakingEdge>,
        stats: &mut Vec<RemotePlayoutStats>,
    ) {
        if let Some(io) = self.io.as_ref() {
            for remote in core::iter::once(io.remote_playout()).chain(io.streams_remote_playout()) {
                remote.take_edges(edges);
                remote.take_stats(stats);
            }
        }
    }

    fn playout_device(&mut self) -> Option<PlayoutDevice> {
        self.io.as_ref()?.playout_device()
    }

    fn playout_device_for(&mut self, stream: u32) -> Option<PlayoutDevice> {
        let io = self.io.as_ref()?;
        if self.routes.bucket(stream) == PlayoutBucket::Streams
            && let Some(device) = io.streams_playout_device()
        {
            return Some(device);
        }
        io.playout_device()
    }

    fn echo_canceller(&self) -> EchoCanceller {
        self.controller
            .as_ref()
            .map(|controller| controller.counters().echo_canceller)
            .unwrap_or_default()
    }

    fn capture_processing(&self) -> CaptureProcessingState {
        self.controller
            .as_ref()
            .map(AudioIoController::capture_processing_state)
            .unwrap_or_default()
    }
}

fn await_predecessor(
    predecessor: JoinHandle<()>,
    shared: &WorkerShared,
    controls: &Receiver<Control>,
    desired: &mut Desired,
) -> bool {
    while !predecessor.is_finished() && !shared.stop.load(Ordering::Acquire) {
        match controls.recv_timeout(PREDECESSOR_POLL_INTERVAL) {
            Ok(Control::Stop) | Err(RecvTimeoutError::Disconnected) => {
                let _ = predecessor.join();
                return false;
            }
            Ok(control) => control.record(desired),
            Err(RecvTimeoutError::Timeout) => {}
        }
    }
    let _ = predecessor.join();
    !shared.stop.load(Ordering::Acquire)
}

type StartRuntime = fn() -> Result<AudioIoRuntime, AudioIoError>;

fn run_worker(shared: &WorkerShared, controls: &Receiver<Control>, desired: Desired) {
    run_worker_with(shared, controls, desired, AudioIoRuntime::start);
}

fn run_worker_with(
    shared: &WorkerShared,
    controls: &Receiver<Control>,
    mut desired: Desired,
    start: StartRuntime,
) {
    let mut reported = false;
    let (runtime, controller) = loop {
        if let Some(started) = start_runtime(shared, &desired, start) {
            break started;
        }
        if !std::mem::replace(&mut reported, true) {
            shared.fail(AudioFailure::Playout);
        }
        if !wait_for_retry(shared, controls, &mut desired) {
            return;
        }
    };
    let mut next_hot_plug = Instant::now() + HOT_PLUG_INTERVAL;
    while !shared.stop.load(Ordering::Acquire) {
        let wait = next_hot_plug.saturating_duration_since(Instant::now());
        match controls.recv_timeout(wait) {
            Ok(Control::Stop) | Err(RecvTimeoutError::Disconnected) => break,
            Ok(control) => apply_control(shared, &controller, &mut desired, control),
            Err(RecvTimeoutError::Timeout) => {
                follow_hot_plug(shared, &controller, &desired);
                next_hot_plug = Instant::now() + HOT_PLUG_INTERVAL;
            }
        }
    }
    drop(shared.ready.lock().take());
    drop(runtime);
}

fn start_runtime(
    shared: &WorkerShared,
    desired: &Desired,
    start: StartRuntime,
) -> Option<(AudioIoRuntime, AudioIoController)> {
    let runtime = start().ok()?;
    let controller = runtime.controller();
    open_transport(shared, &controller, desired);
    let io = controller.acquire_pump().ok()?;
    *shared.ready.lock() = Some((io, controller.clone()));
    Some((runtime, controller))
}

fn wait_for_retry(
    shared: &WorkerShared,
    controls: &Receiver<Control>,
    desired: &mut Desired,
) -> bool {
    let deadline = Instant::now() + HOT_PLUG_INTERVAL;
    while !shared.stop.load(Ordering::Acquire) {
        match controls.recv_timeout(deadline.saturating_duration_since(Instant::now())) {
            Ok(Control::Stop) | Err(RecvTimeoutError::Disconnected) => return false,
            Ok(control) => control.record(desired),
            Err(RecvTimeoutError::Timeout) => return true,
        }
    }
    false
}

fn open_transport(shared: &WorkerShared, controller: &AudioIoController, desired: &Desired) {
    let input = resolve_choice(DeviceDirection::Input, &desired.input);
    let output = resolve_choice(DeviceDirection::Output, &desired.output);
    if controller
        .set_input_device(input.unwrap_or_default(), desired.input_channels)
        .and(controller.set_capture_processing(
            desired.processing.echo_reference,
            desired.processing.auto_gain,
        ))
        .and(controller.set_capture_os_effects(desired.processing.os_effects))
        .is_err()
    {
        shared.fail(AudioFailure::Microphone);
    }
    if controller
        .set_output_device(output.unwrap_or_default())
        .is_err()
    {
        shared.fail(AudioFailure::Playout);
    }
    if let Some(streams) = resolve_streams_choice(&desired.streams)
        && controller.set_streams_output(streams).is_err()
    {
        shared.fail(AudioFailure::Playout);
    }
    let started = match desired.capture {
        Some(channels) => start_capture(controller, channels),
        None => controller.start_playout(),
    };
    if let Err(error) = started {
        shared.fail(refine_failure(
            &error,
            failure_of(desired.capture.is_some()),
        ));
    }
}

fn start_capture(controller: &AudioIoController, channels: u16) -> Result<(), AudioIoError> {
    let channels = if channels >= u16::from(SOURCE_CHANNELS_STEREO) {
        SOURCE_CHANNELS_STEREO
    } else {
        SOURCE_CHANNELS_MONO
    };
    controller.set_capture_channels(channels)?;
    controller.start_call_audio()
}

fn io_failure(error: &AudioIoError) -> AudioFailure {
    let failure = match error {
        AudioIoError::Capture(_)
        | AudioIoError::CaptureReplacementRollback { .. }
        | AudioIoError::CaptureNotRunning
        | AudioIoError::EchoReferenceInit => AudioFailure::Microphone,
        _ => AudioFailure::Playout,
    };
    refine_failure(error, failure)
}

fn refine_failure(error: &AudioIoError, failure: AudioFailure) -> AudioFailure {
    match error {
        AudioIoError::Capture(CaptureError::PermissionDenied)
        | AudioIoError::CaptureReplacementRollback {
            replacement: CaptureError::PermissionDenied,
            ..
        } => AudioFailure::MicrophonePermission,
        _ => failure,
    }
}

fn failure_of(microphone: bool) -> AudioFailure {
    if microphone {
        AudioFailure::Microphone
    } else {
        AudioFailure::Playout
    }
}

fn apply_control(
    shared: &WorkerShared,
    controller: &AudioIoController,
    desired: &mut Desired,
    control: Control,
) {
    control.record(desired);
    let outcome = match &control {
        Control::Capture(Some(channels)) => start_capture(controller, *channels),
        Control::Capture(None) => controller.set_capture_enabled(false),
        Control::Processing(processing) => controller
            .set_capture_processing(processing.echo_reference, processing.auto_gain)
            .and(controller.set_capture_os_effects(processing.os_effects)),
        Control::Input(choice, channels) => match resolve_choice(DeviceDirection::Input, choice) {
            Some(target) => controller.set_input_device(target, *channels),
            None => Err(AudioIoError::LifecycleUnavailable),
        },
        Control::InputChannels(channels) => {
            controller.set_input_device(controller.input_device_id(), *channels)
        }
        Control::Output(choice) => match resolve_choice(DeviceDirection::Output, choice) {
            Some(target) => controller.set_output_device(target),
            None => Err(AudioIoError::LifecycleUnavailable),
        },
        Control::Streams(choice) => match resolve_streams_choice(choice) {
            Some(target) => controller.set_streams_output(target),
            None => Err(AudioIoError::LifecycleUnavailable),
        },
        Control::Stop => Ok(()),
    };
    if let Err(error) = outcome {
        shared.fail(refine_failure(&error, control.failure()));
    }
}

fn resolve_choice(direction: DeviceDirection, choice: &DeviceChoice) -> Option<Option<String>> {
    if *choice == DeviceChoice::Default {
        return Some(None);
    }
    let devices = list_devices(direction).ok()?;
    Some(choice.resolve(&devices))
}

fn resolve_streams_choice(choice: &StreamsChoice) -> Option<StreamsOutputChoice> {
    match choice {
        StreamsChoice::SameAsVoice => Some(StreamsOutputChoice::SameAsVoice),
        StreamsChoice::SystemDefault => Some(StreamsOutputChoice::SystemDefault),
        StreamsChoice::Device(device) => {
            Some(match resolve_choice(DeviceDirection::Output, device)? {
                Some(id) => StreamsOutputChoice::Device(id),
                None => StreamsOutputChoice::SystemDefault,
            })
        }
    }
}

fn follow_hot_plug(shared: &WorkerShared, controller: &AudioIoController, desired: &Desired) {
    if desired.input != DeviceChoice::Default
        && let Some(target) = resolve_choice(DeviceDirection::Input, &desired.input)
        && target != controller.input_device_id()
        && controller
            .set_input_device(target, desired.input_channels)
            .is_err()
    {
        shared.fail(AudioFailure::Microphone);
    }
    if desired.output != DeviceChoice::Default
        && let Some(target) = resolve_choice(DeviceDirection::Output, &desired.output)
        && target != controller.output_device_id()
        && controller.set_output_device(target).is_err()
    {
        shared.fail(AudioFailure::Playout);
    }
    if matches!(desired.streams, StreamsChoice::Device(_))
        && let Some(target) = resolve_streams_choice(&desired.streams)
        && target != controller.streams_output_choice()
        && controller.set_streams_output(target).is_err()
    {
        shared.fail(AudioFailure::Playout);
    }
}
