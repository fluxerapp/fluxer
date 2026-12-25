// SPDX-License-Identifier: AGPL-3.0-or-later

use std::mem::size_of;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::ptr;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{
    Receiver, RecvTimeoutError, SyncSender, TryRecvError, TrySendError, sync_channel,
};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use crate::rt::QuarantinedWorkers;
use cpal::{SampleFormat, StreamConfig};
use parking_lot::Mutex;
use windows::Wdk::System::SystemServices::RtlGetVersion;
use windows::Win32::Foundation::{CloseHandle, E_NOINTERFACE, HANDLE, WAIT_FAILED, WAIT_OBJECT_0};
use windows::Win32::Media::Audio::{
    AUDCLNT_BUFFERFLAGS_DATA_DISCONTINUITY, AUDCLNT_BUFFERFLAGS_SILENT,
    AUDCLNT_BUFFERFLAGS_TIMESTAMP_ERROR, AUDCLNT_E_UNSUPPORTED_FORMAT, AUDCLNT_SHAREMODE_SHARED,
    AUDCLNT_STREAMFLAGS_AUTOCONVERTPCM, AUDCLNT_STREAMFLAGS_EVENTCALLBACK,
    AUDCLNT_STREAMFLAGS_SRC_DEFAULT_QUALITY, AUDCLNT_STREAMOPTIONS_NONE, AUDCLNT_STREAMOPTIONS_RAW,
    AUDIO_DUCKING_OPTIONS_DO_NOT_DUCK_OTHER_STREAMS, AudioCategory_Communications,
    AudioCategory_Other, AudioClientProperties, AudioSessionDisconnectReason, AudioSessionState,
    IAudioCaptureClient, IAudioClient2, IAudioClientDuckingControl, IAudioSessionControl,
    IAudioSessionEvents, IAudioSessionEvents_Impl, IMMDevice, IMMDeviceEnumerator,
    MMDeviceEnumerator, WAVE_FORMAT_PCM, WAVEFORMATEX, WAVEFORMATEXTENSIBLE,
    WAVEFORMATEXTENSIBLE_0,
};
use windows::Win32::Media::KernelStreaming::{
    KSAUDIO_SPEAKER_DIRECTOUT, KSDATAFORMAT_SUBTYPE_PCM, WAVE_FORMAT_EXTENSIBLE,
};
use windows::Win32::Media::Multimedia::KSDATAFORMAT_SUBTYPE_IEEE_FLOAT;
use windows::Win32::Storage::EnhancedStorage::PKEY_Devices_AudioDevice_RawProcessingSupported;
use windows::Win32::System::Com::{
    CLSCTX_ALL, COINIT_MULTITHREADED, CoCreateInstance, CoInitializeEx, CoTaskMemFree,
    CoUninitialize, IAgileObject, IAgileObject_Impl, STGM_READ,
};
use windows::Win32::System::Performance::{QueryPerformanceCounter, QueryPerformanceFrequency};
use windows::Win32::System::SystemInformation::OSVERSIONINFOW;
use windows::Win32::System::Threading::{CreateEventW, INFINITE, SetEvent, WaitForMultipleObjects};
use windows::core::{GUID, PCWSTR, implement};

use crate::audio::io::capture::{
    CaptureDuckingState, CaptureDuckingStep, CaptureEffectsProbeState, CaptureOsEffects,
    CaptureProcessingState, CaptureProcessor, WindowsCaptureError, WindowsCaptureStage,
};
use crate::audio::io::capture_path::{
    CapturePathRequest, CaptureStreamCategory, OpenedCapturePath, WindowsCapturePath,
    ducking_control_supported, open_capture_path,
};

const WASAPI_DEVICE_ID_PREFIX: &str = "wasapi:";
const ENDPOINT_ID_UTF16_MAX: usize = 4_096;
const CAPTURE_DEVICE_OPEN_BUDGET: Duration = Duration::from_secs(2);
const STREAM_INITIALISATION_TIMEOUT: Duration = CAPTURE_DEVICE_OPEN_BUDGET
    .saturating_add(crate::audio::io::capture_effects::EFFECT_ACTIVATION_TIMEOUT);
const STREAM_CONTROL_TIMEOUT: Duration = Duration::from_secs(2);
const CONTROL_QUEUE_CAPACITY: usize = 4;
pub(crate) const CAPTURE_PACKETS_PER_WAKE_MAX: usize = 32;
const WINDOWS_CAPTURE_WORKER_CONCURRENCY_MAX: usize = 4;
const WINDOWS_CAPTURE_WORKER_SHUTDOWN_TIMEOUT: Duration = Duration::from_secs(2);
const WINDOWS_CAPTURE_WORKER_JOIN_POLL_INTERVAL: Duration = Duration::from_millis(5);
const WINDOWS_CAPTURE_CLEANUP_FAILURES_MAX: usize = 3;

const _: () = assert!(ENDPOINT_ID_UTF16_MAX > 1);
const _: () = assert!(CONTROL_QUEUE_CAPACITY > 0);
const _: () = assert!(CAPTURE_PACKETS_PER_WAKE_MAX > 0);
const _: () = assert!(WINDOWS_CAPTURE_WORKER_CONCURRENCY_MAX > 0);
const _: () = assert!(
    STREAM_INITIALISATION_TIMEOUT.as_millis()
        > crate::audio::io::capture_effects::EFFECT_ACTIVATION_TIMEOUT.as_millis()
);

struct WindowsCaptureWorkerRegistry {
    active: usize,
    quarantine: QuarantinedWorkers,
}

static WINDOWS_CAPTURE_WORKER_REGISTRY: Mutex<WindowsCaptureWorkerRegistry> =
    Mutex::new(WindowsCaptureWorkerRegistry {
        active: 0,
        quarantine: QuarantinedWorkers::new(WINDOWS_CAPTURE_WORKER_CONCURRENCY_MAX),
    });

struct WindowsCaptureWorkerClaim;

impl Drop for WindowsCaptureWorkerClaim {
    fn drop(&mut self) {
        let panicked = thread::panicking();
        let mut registry = WINDOWS_CAPTURE_WORKER_REGISTRY.lock();
        assert!(registry.active > 0);
        registry.active -= 1;
        if panicked {
            registry.quarantine.record_panic();
        }
    }
}

fn claim_windows_capture_worker() -> Result<WindowsCaptureWorkerClaim, WindowsCaptureError> {
    let mut registry = WINDOWS_CAPTURE_WORKER_REGISTRY.lock();
    registry.quarantine.reap();
    if registry.quarantine.panicked() {
        return Err(WindowsCaptureError::stage(
            WindowsCaptureStage::WorkerPanicked,
        ));
    }
    if !registry.quarantine.is_empty() {
        return Err(WindowsCaptureError::stage(
            WindowsCaptureStage::WorkerQuarantined,
        ));
    }
    if registry.active >= WINDOWS_CAPTURE_WORKER_CONCURRENCY_MAX {
        return Err(WindowsCaptureError::stage(
            WindowsCaptureStage::WorkerCapacity,
        ));
    }
    registry.active += 1;
    assert!(registry.active <= WINDOWS_CAPTURE_WORKER_CONCURRENCY_MAX);
    Ok(WindowsCaptureWorkerClaim)
}

fn quarantine_windows_capture_worker(worker: JoinHandle<()>) {
    WINDOWS_CAPTURE_WORKER_REGISTRY
        .lock()
        .quarantine
        .admit(worker);
}

fn record_windows_capture_worker_panic() {
    WINDOWS_CAPTURE_WORKER_REGISTRY
        .lock()
        .quarantine
        .record_panic();
}

struct WindowsCaptureCleanupFailures {
    failures: [Option<WindowsCaptureError>; WINDOWS_CAPTURE_CLEANUP_FAILURES_MAX],
}

impl WindowsCaptureCleanupFailures {
    fn new() -> Self {
        Self {
            failures: [None; WINDOWS_CAPTURE_CLEANUP_FAILURES_MAX],
        }
    }

    fn push(&mut self, error: WindowsCaptureError) {
        let slot = self
            .failures
            .iter_mut()
            .find(|slot| slot.is_none())
            .expect("Windows capture cleanup failure capacity exceeded");
        *slot = Some(error);
    }

    fn iter(&self) -> impl Iterator<Item = WindowsCaptureError> + '_ {
        self.failures.iter().flatten().copied()
    }
}

pub(crate) struct CaptureWasapiRequest {
    pub device_id: String,
    pub config: StreamConfig,
    pub sample_format: SampleFormat,
    pub processor: CaptureProcessor,
    pub os_effects: bool,
    pub device_lost: Arc<AtomicBool>,
}

fn client_properties(path: WindowsCapturePath) -> AudioClientProperties {
    AudioClientProperties {
        cbSize: size_of::<AudioClientProperties>() as u32,
        bIsOffload: false.into(),
        eCategory: match path.category() {
            CaptureStreamCategory::Communications => AudioCategory_Communications,
            CaptureStreamCategory::Other => AudioCategory_Other,
        },
        Options: if path.raw() {
            AUDCLNT_STREAMOPTIONS_RAW
        } else {
            AUDCLNT_STREAMOPTIONS_NONE
        },
    }
}

fn windows_build() -> u32 {
    let mut info = OSVERSIONINFOW {
        dwOSVersionInfoSize: size_of::<OSVERSIONINFOW>() as u32,
        ..Default::default()
    };
    let status = unsafe { RtlGetVersion(&mut info) };
    if status.is_err() {
        return 0;
    }
    info.dwBuildNumber
}

pub(crate) struct ComApartment;

impl ComApartment {
    pub(crate) fn initialise() -> Result<Self, WindowsCaptureError> {
        unsafe {
            CoInitializeEx(None, COINIT_MULTITHREADED)
                .ok()
                .map_err(|error| {
                    WindowsCaptureError::code(
                        WindowsCaptureStage::ComInitialisation,
                        error.code().0,
                    )
                })?;
        }
        Ok(Self)
    }
}

impl Drop for ComApartment {
    fn drop(&mut self) {
        unsafe {
            CoUninitialize();
        }
    }
}

pub(crate) struct OwnedHandle(HANDLE);

impl OwnedHandle {
    pub(crate) fn create(stage: WindowsCaptureStage) -> Result<Self, WindowsCaptureError> {
        let handle = unsafe { CreateEventW(None, false, false, PCWSTR::null()) }
            .map_err(|error| WindowsCaptureError::code(stage, error.code().0))?;
        if handle.is_invalid() {
            return Err(WindowsCaptureError::stage(stage));
        }
        Ok(Self(handle))
    }

    pub(crate) fn raw(&self) -> HANDLE {
        self.0
    }
}

impl Drop for OwnedHandle {
    fn drop(&mut self) {
        if self.0.is_invalid() {
            return;
        }
        if let Err(error) = unsafe { CloseHandle(self.0) } {
            eprintln!("audio-io: Windows capture event close failed: {error}");
        }
    }
}

unsafe impl Send for OwnedHandle {}
unsafe impl Sync for OwnedHandle {}

#[implement(IAudioSessionEvents, IAgileObject)]
struct CaptureSessionEvents {
    control_event: Arc<OwnedHandle>,
    disconnected: Arc<AtomicBool>,
}

impl IAgileObject_Impl for CaptureSessionEvents_Impl {}

impl IAudioSessionEvents_Impl for CaptureSessionEvents_Impl {
    fn OnDisplayNameChanged(
        &self,
        _new_display_name: &PCWSTR,
        _event_context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnIconPathChanged(
        &self,
        _new_icon_path: &PCWSTR,
        _event_context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnSimpleVolumeChanged(
        &self,
        _new_volume: f32,
        _new_mute: windows::core::BOOL,
        _event_context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnChannelVolumeChanged(
        &self,
        _channel_count: u32,
        _new_channel_volume_array: *const f32,
        _changed_channel: u32,
        _event_context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnGroupingParamChanged(
        &self,
        _new_grouping_param: *const GUID,
        _event_context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnStateChanged(&self, _new_state: AudioSessionState) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnSessionDisconnected(
        &self,
        _disconnect_reason: AudioSessionDisconnectReason,
    ) -> windows::core::Result<()> {
        self.disconnected.store(true, Ordering::Release);
        unsafe { SetEvent(self.control_event.raw()) }
    }
}

struct AudioSessionNotification {
    session_control: IAudioSessionControl,
    events: IAudioSessionEvents,
    disconnected: Arc<AtomicBool>,
}

impl AudioSessionNotification {
    fn register(
        audio_client: &IAudioClient2,
        control_event: Arc<OwnedHandle>,
    ) -> Result<Self, WindowsCaptureError> {
        assert!(!control_event.raw().is_invalid());
        let disconnected = Arc::new(AtomicBool::new(false));
        let events: IAudioSessionEvents = CaptureSessionEvents {
            control_event,
            disconnected: Arc::clone(&disconnected),
        }
        .into();
        let session_control = unsafe { audio_client.GetService::<IAudioSessionControl>() }
            .map_err(|error| {
                WindowsCaptureError::code(WindowsCaptureStage::SessionControl, error.code().0)
            })?;
        unsafe {
            session_control
                .RegisterAudioSessionNotification(&events)
                .map_err(|error| {
                    WindowsCaptureError::code(
                        WindowsCaptureStage::SessionNotificationRegistration,
                        error.code().0,
                    )
                })?;
        }
        Ok(Self {
            session_control,
            events,
            disconnected,
        })
    }

    fn disconnected(&self) -> bool {
        self.disconnected.load(Ordering::Acquire)
    }

    fn ensure_connected(&self) -> Result<(), WindowsCaptureError> {
        if self.disconnected() {
            return Err(WindowsCaptureError::stage(
                WindowsCaptureStage::SessionDisconnected,
            ));
        }
        Ok(())
    }
}

impl Drop for AudioSessionNotification {
    fn drop(&mut self) {
        if let Err(error) = unsafe {
            self.session_control
                .UnregisterAudioSessionNotification(&self.events)
        } {
            let error = WindowsCaptureError::code(
                WindowsCaptureStage::SessionNotificationUnregistration,
                error.code().0,
            );
            eprintln!("audio-io: Windows capture cleanup failed: {error}");
        }
    }
}

fn opt_out_of_ducking_other_streams(audio_client: &IAudioClient2) -> CaptureDuckingStep {
    let result = unsafe { audio_client.GetService::<IAudioClientDuckingControl>() }.and_then(
        |control| unsafe {
            control
                .SetDuckingOptionsForCurrentStream(AUDIO_DUCKING_OPTIONS_DO_NOT_DUCK_OTHER_STREAMS)
        },
    );
    ducking_step(result)
}

pub(crate) fn ducking_step(result: windows::core::Result<()>) -> CaptureDuckingStep {
    match result {
        Ok(()) => CaptureDuckingStep::Applied,
        Err(error) if error.code() == E_NOINTERFACE => CaptureDuckingStep::Unsupported,
        Err(error) => CaptureDuckingStep::Failed(error.code().0),
    }
}

enum WindowsCaptureCommand {
    Play(SyncSender<Result<(), WindowsCaptureError>>),
    Pause(SyncSender<Result<(), WindowsCaptureError>>),
    Terminate,
}

struct WindowsCaptureReady {
    processing_state: CaptureProcessingState,
}

pub(crate) struct WindowsCaptureStream {
    commands: SyncSender<WindowsCaptureCommand>,
    control_event: Arc<OwnedHandle>,
    cancelled: Arc<AtomicBool>,
    worker: Option<JoinHandle<()>>,
}

impl WindowsCaptureStream {
    pub(crate) fn play(&self) -> Result<(), WindowsCaptureError> {
        self.send_control(WindowsCaptureCommand::Play)
    }

    pub(crate) fn pause(&self) -> Result<(), WindowsCaptureError> {
        self.send_control(WindowsCaptureCommand::Pause)
    }

    fn send_control(
        &self,
        command: fn(SyncSender<Result<(), WindowsCaptureError>>) -> WindowsCaptureCommand,
    ) -> Result<(), WindowsCaptureError> {
        let (result_tx, result_rx) = sync_channel(1);
        self.commands
            .try_send(command(result_tx))
            .map_err(|error| match error {
                TrySendError::Full(_) => {
                    WindowsCaptureError::stage(WindowsCaptureStage::ControlQueue)
                }
                TrySendError::Disconnected(_) => {
                    WindowsCaptureError::stage(WindowsCaptureStage::WorkerStopped)
                }
            })?;
        unsafe {
            SetEvent(self.control_event.raw()).map_err(|error| {
                WindowsCaptureError::code(WindowsCaptureStage::ControlEvent, error.code().0)
            })?;
        }
        result_rx
            .recv_timeout(STREAM_CONTROL_TIMEOUT)
            .map_err(|error| match error {
                RecvTimeoutError::Timeout => {
                    WindowsCaptureError::stage(WindowsCaptureStage::ControlTimeout)
                }
                RecvTimeoutError::Disconnected => {
                    WindowsCaptureError::stage(WindowsCaptureStage::WorkerStopped)
                }
            })?
    }

    fn shutdown(&mut self) -> WindowsCaptureCleanupFailures {
        let Some(worker) = self.worker.take() else {
            return WindowsCaptureCleanupFailures::new();
        };
        shutdown_windows_capture_worker(WindowsCaptureShutdownRequest {
            commands: &self.commands,
            control_event: self.control_event.as_ref(),
            cancelled: self.cancelled.as_ref(),
            worker,
        })
    }
}

impl Drop for WindowsCaptureStream {
    fn drop(&mut self) {
        let failures = self.shutdown();
        for error in failures.iter() {
            eprintln!("audio-io: Windows capture drop cleanup failed: {error}");
        }
    }
}

struct WindowsCaptureShutdownRequest<'a> {
    commands: &'a SyncSender<WindowsCaptureCommand>,
    control_event: &'a OwnedHandle,
    cancelled: &'a AtomicBool,
    worker: JoinHandle<()>,
}

fn shutdown_windows_capture_worker(
    request: WindowsCaptureShutdownRequest<'_>,
) -> WindowsCaptureCleanupFailures {
    let WindowsCaptureShutdownRequest {
        commands,
        control_event,
        cancelled,
        worker,
    } = request;
    cancelled.store(true, Ordering::Release);
    let mut failures = WindowsCaptureCleanupFailures::new();
    if !worker.is_finished() {
        match commands.try_send(WindowsCaptureCommand::Terminate) {
            Ok(()) | Err(TrySendError::Disconnected(_)) => {}
            Err(TrySendError::Full(_)) => failures.push(WindowsCaptureError::stage(
                WindowsCaptureStage::ControlQueue,
            )),
        }
        if let Err(error) = unsafe { SetEvent(control_event.raw()) } {
            failures.push(WindowsCaptureError::code(
                WindowsCaptureStage::ControlEvent,
                error.code().0,
            ));
        }
    }
    if let Some(error) = settle_windows_capture_worker(worker) {
        failures.push(error);
    }
    failures
}

fn settle_windows_capture_worker(worker: JoinHandle<()>) -> Option<WindowsCaptureError> {
    let deadline = Instant::now() + WINDOWS_CAPTURE_WORKER_SHUTDOWN_TIMEOUT;
    while !worker.is_finished() {
        let Some(remaining) = deadline.checked_duration_since(Instant::now()) else {
            quarantine_windows_capture_worker(worker);
            return Some(WindowsCaptureError::stage(
                WindowsCaptureStage::WorkerShutdownTimeout,
            ));
        };
        std::thread::park_timeout(remaining.min(WINDOWS_CAPTURE_WORKER_JOIN_POLL_INTERVAL));
    }
    if worker.join().is_err() {
        record_windows_capture_worker_panic();
        return Some(WindowsCaptureError::stage(
            WindowsCaptureStage::WorkerPanicked,
        ));
    }
    None
}

fn windows_capture_startup_error(
    primary: WindowsCaptureError,
    shutdown: WindowsCaptureShutdownRequest<'_>,
) -> WindowsCaptureError {
    let failures = shutdown_windows_capture_worker(shutdown);
    primary.with_cleanup(failures.iter())
}

struct WorkerRequest {
    endpoint_id: Vec<u16>,
    config: StreamConfig,
    sample_format: SampleFormat,
    processor: CaptureProcessor,
    os_effects: bool,
    device_lost: Arc<AtomicBool>,
    commands: Receiver<WindowsCaptureCommand>,
    control_event: Arc<OwnedHandle>,
    cancelled: Arc<AtomicBool>,
    initialised: SyncSender<Result<WindowsCaptureReady, WindowsCaptureError>>,
}

struct CaptureContext {
    session_notification: AudioSessionNotification,
    capture_client: IAudioCaptureClient,
    audio_client: IAudioClient2,
    buffer_event: OwnedHandle,
    buffer_frames: u32,
    channels: u16,
    sample_rate: u32,
    performance_frequency: i64,
    pts_us_next: Option<u64>,
    sample_format: SampleFormat,
    processor: CaptureProcessor,
    _com: ComApartment,
}

struct CaptureInitialisation<'a> {
    endpoint_id: &'a [u16],
    config: StreamConfig,
    sample_format: SampleFormat,
    processor: CaptureProcessor,
    os_effects: bool,
    control_event: Arc<OwnedHandle>,
}

struct AudioClientInitialisation {
    audio_client: IAudioClient2,
    buffer_event: OwnedHandle,
    buffer_frames: u32,
}

pub(crate) fn open(
    request: CaptureWasapiRequest,
) -> Result<(WindowsCaptureStream, CaptureProcessingState), WindowsCaptureError> {
    let endpoint_id = parse_endpoint_id(&request.device_id)?;
    let control_event = Arc::new(OwnedHandle::create(WindowsCaptureStage::ControlEvent)?);
    let cancelled = Arc::new(AtomicBool::new(false));
    let (commands_tx, commands_rx) = sync_channel(CONTROL_QUEUE_CAPACITY);
    let (initialised_tx, initialised_rx) = sync_channel(1);
    let device_lost = Arc::clone(&request.device_lost);
    let worker_request = WorkerRequest {
        endpoint_id,
        config: request.config,
        sample_format: request.sample_format,
        processor: request.processor,
        os_effects: request.os_effects,
        device_lost: Arc::clone(&device_lost),
        commands: commands_rx,
        control_event: Arc::clone(&control_event),
        cancelled: Arc::clone(&cancelled),
        initialised: initialised_tx,
    };
    let worker_claim = claim_windows_capture_worker()?;
    let worker = thread::Builder::new()
        .name("fluxer-wasapi-capture".to_string())
        .spawn(move || {
            let result = catch_unwind(AssertUnwindSafe(|| capture_worker(worker_request)));
            if result.is_err() {
                device_lost.store(true, Ordering::Release);
                record_windows_capture_worker_panic();
            }
            drop(worker_claim);
            if let Err(payload) = result {
                resume_unwind(payload);
            }
        })
        .map_err(|_| WindowsCaptureError::stage(WindowsCaptureStage::WorkerSpawn))?;
    let ready = match initialised_rx.recv_timeout(STREAM_INITIALISATION_TIMEOUT) {
        Ok(Ok(ready)) => ready,
        Ok(Err(error)) => {
            return Err(windows_capture_startup_error(
                error,
                WindowsCaptureShutdownRequest {
                    commands: &commands_tx,
                    control_event: control_event.as_ref(),
                    cancelled: cancelled.as_ref(),
                    worker,
                },
            ));
        }
        Err(RecvTimeoutError::Timeout) => {
            return Err(windows_capture_startup_error(
                WindowsCaptureError::stage(WindowsCaptureStage::WorkerInitialisationTimeout),
                WindowsCaptureShutdownRequest {
                    commands: &commands_tx,
                    control_event: control_event.as_ref(),
                    cancelled: cancelled.as_ref(),
                    worker,
                },
            ));
        }
        Err(RecvTimeoutError::Disconnected) => {
            return Err(windows_capture_startup_error(
                WindowsCaptureError::stage(WindowsCaptureStage::WorkerInitialisation),
                WindowsCaptureShutdownRequest {
                    commands: &commands_tx,
                    control_event: control_event.as_ref(),
                    cancelled: cancelled.as_ref(),
                    worker,
                },
            ));
        }
    };
    let processing_state = ready.processing_state;
    Ok((
        WindowsCaptureStream {
            commands: commands_tx,
            control_event,
            cancelled,
            worker: Some(worker),
        },
        processing_state,
    ))
}

pub(crate) fn parse_endpoint_id(device_id: &str) -> Result<Vec<u16>, WindowsCaptureError> {
    let endpoint_id = device_id
        .strip_prefix(WASAPI_DEVICE_ID_PREFIX)
        .filter(|endpoint_id| !endpoint_id.is_empty())
        .ok_or_else(|| WindowsCaptureError::stage(WindowsCaptureStage::EndpointId))?;
    if endpoint_id.contains('\0') {
        return Err(WindowsCaptureError::stage(WindowsCaptureStage::EndpointId));
    }
    let mut wide: Vec<u16> = endpoint_id.encode_utf16().collect();
    if wide.len() >= ENDPOINT_ID_UTF16_MAX {
        return Err(WindowsCaptureError::stage(
            WindowsCaptureStage::EndpointIdLength,
        ));
    }
    wide.push(0);
    Ok(wide)
}

fn capture_worker(request: WorkerRequest) {
    let WorkerRequest {
        endpoint_id,
        config,
        sample_format,
        processor,
        os_effects,
        device_lost,
        commands,
        control_event,
        cancelled,
        initialised,
    } = request;
    let initialisation = initialise_capture(CaptureInitialisation {
        endpoint_id: &endpoint_id,
        config,
        sample_format,
        processor,
        os_effects,
        control_event: Arc::clone(&control_event),
    });
    let (mut context, processing_state) = match initialisation {
        Ok(parts) => parts,
        Err(error) => {
            let _ = initialised.send(Err(error));
            return;
        }
    };
    if initialised
        .send(Ok(WindowsCaptureReady { processing_state }))
        .is_err()
    {
        return;
    }
    if cancelled.load(Ordering::Acquire) {
        return;
    }
    if run_capture(
        &mut context,
        &commands,
        control_event.raw(),
        cancelled.as_ref(),
    )
    .is_err()
    {
        device_lost.store(true, Ordering::Release);
    }
}

fn initialise_capture(
    request: CaptureInitialisation<'_>,
) -> Result<(CaptureContext, CaptureProcessingState), WindowsCaptureError> {
    let CaptureInitialisation {
        endpoint_id,
        config,
        sample_format,
        processor,
        os_effects: os_effects_requested,
        control_event,
    } = request;
    let _com = ComApartment::initialise()?;
    let enumerator: IMMDeviceEnumerator =
        unsafe { CoCreateInstance(&MMDeviceEnumerator, None, CLSCTX_ALL) }.map_err(|error| {
            WindowsCaptureError::code(WindowsCaptureStage::DeviceEnumerator, error.code().0)
        })?;
    let endpoint_id = PCWSTR(endpoint_id.as_ptr());
    let device = unsafe { enumerator.GetDevice(endpoint_id) }
        .map_err(|error| WindowsCaptureError::code(WindowsCaptureStage::Device, error.code().0))?;
    let raw_processing_supported = raw_processing_supported(&device)?;
    let path_request = CapturePathRequest {
        os_effects: os_effects_requested,
        raw_supported: raw_processing_supported,
        ducking_control_supported: ducking_control_supported(windows_build()),
    };
    let OpenedCapturePath {
        client:
            AudioClientInitialisation {
                audio_client,
                buffer_event,
                buffer_frames,
            },
        path,
        other_streams,
    } = open_capture_path(
        path_request,
        |path| initialise_audio_client(&device, path, config, sample_format),
        |opened| opt_out_of_ducking_other_streams(&opened.audio_client),
    )?;
    let capture_client =
        unsafe { audio_client.GetService::<IAudioCaptureClient>() }.map_err(|error| {
            WindowsCaptureError::code(WindowsCaptureStage::CaptureService, error.code().0)
        })?;
    let session_notification =
        AudioSessionNotification::register(&audio_client, Arc::clone(&control_event))?;
    let ducking = CaptureDuckingState {
        other_streams,
        session: CaptureDuckingStep::NotApplicable,
    };
    let (effects_probe, os_effects) =
        match crate::audio::io::capture_effects::probe(endpoint_id, control_event.raw()) {
            Ok(effects) => (CaptureEffectsProbeState::Observed, effects),
            Err(error) => (
                CaptureEffectsProbeState::Failed(error),
                CaptureOsEffects::default(),
            ),
        };
    session_notification.ensure_connected()?;
    let processing_state = CaptureProcessingState {
        mode: path.processing_mode(),
        os_effects_requested,
        raw_processing_supported: Some(raw_processing_supported),
        effects_probe,
        ducking,
        os_effects,
        voice_processing_fallback: None,
        voice_processing_fallback_code: None,
        ..CaptureProcessingState::default()
    };
    let performance_frequency = performance_counter_frequency()?;
    Ok((
        CaptureContext {
            session_notification,
            capture_client,
            audio_client,
            buffer_event,
            buffer_frames,
            channels: config.channels,
            sample_rate: config.sample_rate,
            performance_frequency,
            pts_us_next: None,
            sample_format,
            processor,
            _com,
        },
        processing_state,
    ))
}

fn initialise_audio_client(
    device: &IMMDevice,
    path: WindowsCapturePath,
    config: StreamConfig,
    sample_format: SampleFormat,
) -> Result<AudioClientInitialisation, WindowsCaptureError> {
    let audio_client: IAudioClient2 =
        unsafe { device.Activate(CLSCTX_ALL, None) }.map_err(|error| {
            WindowsCaptureError::code(WindowsCaptureStage::AudioClient, error.code().0)
        })?;
    let properties = client_properties(path);
    unsafe {
        audio_client
            .SetClientProperties(&properties)
            .map_err(|error| {
                WindowsCaptureError::code(WindowsCaptureStage::ClientProperties, error.code().0)
            })?;
    }
    let format = capture_format(config, sample_format)?;
    let stream_flags = capture_stream_flags(format_support(&audio_client, &format.Format))?;
    unsafe {
        audio_client
            .Initialize(
                AUDCLNT_SHAREMODE_SHARED,
                stream_flags,
                0,
                0,
                &format.Format,
                None,
            )
            .map_err(|error| {
                WindowsCaptureError::code(WindowsCaptureStage::Initialisation, error.code().0)
            })?;
    }
    let buffer_frames = unsafe { audio_client.GetBufferSize() }.map_err(|error| {
        WindowsCaptureError::code(WindowsCaptureStage::BufferSize, error.code().0)
    })?;
    if buffer_frames == 0 {
        return Err(WindowsCaptureError::stage(WindowsCaptureStage::BufferSize));
    }
    let buffer_event = OwnedHandle::create(WindowsCaptureStage::BufferEvent)?;
    unsafe {
        audio_client
            .SetEventHandle(buffer_event.raw())
            .map_err(|error| {
                WindowsCaptureError::code(WindowsCaptureStage::EventHandle, error.code().0)
            })?;
    }
    Ok(AudioClientInitialisation {
        audio_client,
        buffer_event,
        buffer_frames,
    })
}

fn raw_processing_supported(device: &IMMDevice) -> Result<bool, WindowsCaptureError> {
    let properties = unsafe { device.OpenPropertyStore(STGM_READ) }.map_err(|error| {
        WindowsCaptureError::code(WindowsCaptureStage::PropertyStore, error.code().0)
    })?;
    let value = unsafe { properties.GetValue(&PKEY_Devices_AudioDevice_RawProcessingSupported) }
        .map_err(|error| {
            WindowsCaptureError::code(WindowsCaptureStage::RawSupportProperty, error.code().0)
        })?;
    if value.is_empty() {
        return Ok(false);
    }
    bool::try_from(&value).map_err(|error| {
        WindowsCaptureError::code(WindowsCaptureStage::RawSupportPropertyType, error.code().0)
    })
}

fn capture_format(
    config: StreamConfig,
    sample_format: SampleFormat,
) -> Result<WAVEFORMATEXTENSIBLE, WindowsCaptureError> {
    if config.channels == 0 {
        return Err(WindowsCaptureError::stage(WindowsCaptureStage::Format));
    }
    if config.sample_rate == 0 {
        return Err(WindowsCaptureError::stage(WindowsCaptureStage::Format));
    }
    let (format_tag, sample_bytes, valid_bits, sub_format) = match sample_format {
        SampleFormat::I16 => (WAVE_FORMAT_PCM, 2u16, 16u16, KSDATAFORMAT_SUBTYPE_PCM),
        SampleFormat::F32 => (
            WAVE_FORMAT_EXTENSIBLE,
            4u16,
            32u16,
            KSDATAFORMAT_SUBTYPE_IEEE_FLOAT,
        ),
        _ => {
            return Err(WindowsCaptureError::stage(WindowsCaptureStage::Format));
        }
    };
    let block_align = config
        .channels
        .checked_mul(sample_bytes)
        .ok_or_else(|| WindowsCaptureError::stage(WindowsCaptureStage::Format))?;
    let average_bytes_per_second = config
        .sample_rate
        .checked_mul(u32::from(block_align))
        .ok_or_else(|| WindowsCaptureError::stage(WindowsCaptureStage::Format))?;
    let cb_size = if sample_format == SampleFormat::F32 {
        (size_of::<WAVEFORMATEXTENSIBLE>() - size_of::<WAVEFORMATEX>()) as u16
    } else {
        0
    };
    Ok(WAVEFORMATEXTENSIBLE {
        Format: WAVEFORMATEX {
            wFormatTag: format_tag as u16,
            nChannels: config.channels,
            nSamplesPerSec: config.sample_rate,
            nAvgBytesPerSec: average_bytes_per_second,
            nBlockAlign: block_align,
            wBitsPerSample: sample_bytes * 8,
            cbSize: cb_size,
        },
        Samples: WAVEFORMATEXTENSIBLE_0 {
            wValidBitsPerSample: valid_bits,
        },
        dwChannelMask: KSAUDIO_SPEAKER_DIRECTOUT,
        SubFormat: sub_format,
    })
}

const CAPTURE_STREAM_FLAGS: u32 = AUDCLNT_STREAMFLAGS_EVENTCALLBACK;
const CAPTURE_STREAM_FLAGS_CONVERTED: u32 = AUDCLNT_STREAMFLAGS_EVENTCALLBACK
    | AUDCLNT_STREAMFLAGS_AUTOCONVERTPCM
    | AUDCLNT_STREAMFLAGS_SRC_DEFAULT_QUALITY;

fn format_support(audio_client: &IAudioClient2, format: &WAVEFORMATEX) -> i32 {
    let mut closest_match = ptr::null_mut();
    let result = unsafe {
        audio_client.IsFormatSupported(AUDCLNT_SHAREMODE_SHARED, format, Some(&mut closest_match))
    };
    if !closest_match.is_null() {
        unsafe {
            CoTaskMemFree(Some(closest_match.cast()));
        }
    }
    result.0
}

fn capture_stream_flags(format_support: i32) -> Result<u32, WindowsCaptureError> {
    const S_OK: i32 = 0;
    const S_FALSE: i32 = 1;
    match format_support {
        S_OK => Ok(CAPTURE_STREAM_FLAGS),
        S_FALSE => Ok(CAPTURE_STREAM_FLAGS_CONVERTED),
        code if code == AUDCLNT_E_UNSUPPORTED_FORMAT.0 => Ok(CAPTURE_STREAM_FLAGS_CONVERTED),
        code => Err(WindowsCaptureError::code(WindowsCaptureStage::Format, code)),
    }
}

fn run_capture(
    context: &mut CaptureContext,
    commands: &Receiver<WindowsCaptureCommand>,
    control_event: HANDLE,
    cancelled: &AtomicBool,
) -> Result<(), WindowsCaptureError> {
    let mut playing = false;
    loop {
        if cancelled.load(Ordering::Acquire) {
            return stop_if_playing(context, playing);
        }
        let wait = unsafe {
            WaitForMultipleObjects(
                &[control_event, context.buffer_event.raw()],
                false,
                INFINITE,
            )
        };
        if wait == WAIT_FAILED {
            return Err(WindowsCaptureError::code(
                WindowsCaptureStage::Wait,
                windows::core::Error::from_thread().code().0,
            ));
        }
        if wait == WAIT_OBJECT_0 {
            if cancelled.load(Ordering::Acquire) {
                return stop_if_playing(context, playing);
            }
            context.session_notification.ensure_connected()?;
            match process_commands(context, commands, &mut playing)? {
                WorkerAction::Continue => {}
                WorkerAction::Terminate => return Ok(()),
            }
            continue;
        }
        if wait.0 == WAIT_OBJECT_0.0 + 1 {
            if playing {
                process_input(context)?;
            }
            continue;
        }
        return Err(WindowsCaptureError::code(
            WindowsCaptureStage::Wait,
            wait.0 as i32,
        ));
    }
}

enum WorkerAction {
    Continue,
    Terminate,
}

fn process_commands(
    context: &mut CaptureContext,
    commands: &Receiver<WindowsCaptureCommand>,
    playing: &mut bool,
) -> Result<WorkerAction, WindowsCaptureError> {
    loop {
        let command = match commands.try_recv() {
            Ok(command) => command,
            Err(TryRecvError::Empty) => return Ok(WorkerAction::Continue),
            Err(TryRecvError::Disconnected) => {
                stop_if_playing(context, *playing)?;
                *playing = false;
                return Ok(WorkerAction::Terminate);
            }
        };
        match command {
            WindowsCaptureCommand::Play(result) => {
                if *playing {
                    let _ = result.send(Ok(()));
                    continue;
                }
                match unsafe { context.audio_client.Start() } {
                    Ok(()) => {
                        *playing = true;
                        let _ = result.send(Ok(()));
                    }
                    Err(error) => {
                        let error =
                            WindowsCaptureError::code(WindowsCaptureStage::Start, error.code().0);
                        let _ = result.send(Err(error));
                        return Err(error);
                    }
                }
            }
            WindowsCaptureCommand::Pause(result) => {
                if !*playing {
                    let _ = result.send(Ok(()));
                    continue;
                }
                match unsafe { context.audio_client.Stop() } {
                    Ok(()) => {
                        *playing = false;
                        match unsafe { context.audio_client.Reset() } {
                            Ok(()) => {
                                context.pts_us_next = None;
                                let _ = result.send(Ok(()));
                            }
                            Err(error) => {
                                let error = WindowsCaptureError::code(
                                    WindowsCaptureStage::Reset,
                                    error.code().0,
                                );
                                let _ = result.send(Err(error));
                                return Err(error);
                            }
                        }
                    }
                    Err(error) => {
                        let error =
                            WindowsCaptureError::code(WindowsCaptureStage::Stop, error.code().0);
                        let _ = result.send(Err(error));
                        return Err(error);
                    }
                }
            }
            WindowsCaptureCommand::Terminate => {
                stop_if_playing(context, *playing)?;
                *playing = false;
                return Ok(WorkerAction::Terminate);
            }
        }
    }
}

fn stop_if_playing(context: &CaptureContext, playing: bool) -> Result<(), WindowsCaptureError> {
    if !playing {
        return Ok(());
    }
    unsafe { context.audio_client.Stop() }
        .map_err(|error| WindowsCaptureError::code(WindowsCaptureStage::Stop, error.code().0))
}

fn process_input(context: &mut CaptureContext) -> Result<(), WindowsCaptureError> {
    for _ in 0..CAPTURE_PACKETS_PER_WAKE_MAX {
        let packet_frames =
            unsafe { context.capture_client.GetNextPacketSize() }.map_err(|error| {
                WindowsCaptureError::code(WindowsCaptureStage::PacketSize, error.code().0)
            })?;
        if packet_frames == 0 {
            return Ok(());
        }
        if packet_frames > context.buffer_frames {
            return Err(WindowsCaptureError::stage(
                WindowsCaptureStage::CaptureBuffer,
            ));
        }
        process_packet(context, packet_frames)?;
    }
    Ok(())
}

fn process_packet(
    context: &mut CaptureContext,
    expected_frames: u32,
) -> Result<(), WindowsCaptureError> {
    let mut data = ptr::null_mut();
    let mut frames = 0;
    let mut flags = 0;
    let mut qpc_position = 0;
    let buffer_result = unsafe {
        context.capture_client.GetBuffer(
            &mut data,
            &mut frames,
            &mut flags,
            None,
            Some(&mut qpc_position),
        )
    };
    if let Err(error) = buffer_result {
        return Err(WindowsCaptureError::code(
            WindowsCaptureStage::CaptureBuffer,
            error.code().0,
        ));
    }
    let processing_result =
        if capture_packet_frame_count_valid(frames, expected_frames, context.buffer_frames) {
            process_capture_packet(context, data, frames, flags, qpc_position)
        } else {
            Err(WindowsCaptureError::stage(
                WindowsCaptureStage::CaptureBuffer,
            ))
        };
    let release_result = unsafe {
        context
            .capture_client
            .ReleaseBuffer(frames)
            .map_err(|error| {
                WindowsCaptureError::code(WindowsCaptureStage::ReleaseBuffer, error.code().0)
            })
    };
    combine_packet_processing_and_release(processing_result, release_result)
}

fn capture_packet_frame_count_valid(frames: u32, expected_frames: u32, buffer_frames: u32) -> bool {
    if frames == 0 {
        return false;
    }
    if frames != expected_frames {
        return false;
    }
    if frames > buffer_frames {
        return false;
    }
    true
}

fn process_capture_packet(
    context: &mut CaptureContext,
    data: *mut u8,
    frames: u32,
    flags: u32,
    qpc_position: u64,
) -> Result<(), WindowsCaptureError> {
    if !wasapi_packet_flags_supported(flags) {
        return Err(WindowsCaptureError::stage(
            WindowsCaptureStage::CaptureBuffer,
        ));
    }
    let discontinuity = flags & AUDCLNT_BUFFERFLAGS_DATA_DISCONTINUITY.0 as u32 != 0;
    if discontinuity {
        context.pts_us_next = None;
    }
    let capture_pts_us = capture_packet_timestamp_us(context, flags, qpc_position, frames)?;
    if discontinuity {
        context.processor.note_capture_discontinuity(capture_pts_us);
    }
    let packet_duration_us = u64::from(frames)
        .checked_mul(1_000_000)
        .ok_or_else(|| WindowsCaptureError::stage(WindowsCaptureStage::CaptureBuffer))?
        / u64::from(context.sample_rate);
    context.pts_us_next = Some(
        capture_pts_us
            .checked_add(packet_duration_us)
            .ok_or_else(|| WindowsCaptureError::stage(WindowsCaptureStage::CaptureBuffer))?,
    );
    let is_silent = flags & AUDCLNT_BUFFERFLAGS_SILENT.0 as u32 != 0;
    if is_silent {
        context
            .processor
            .process_silence_at(frames as usize, capture_pts_us);
        return Ok(());
    }
    process_samples(context, data, frames, capture_pts_us)
}

pub(crate) fn wasapi_packet_flags_supported(flags: u32) -> bool {
    let supported_flags = AUDCLNT_BUFFERFLAGS_SILENT.0 as u32
        | AUDCLNT_BUFFERFLAGS_TIMESTAMP_ERROR.0 as u32
        | AUDCLNT_BUFFERFLAGS_DATA_DISCONTINUITY.0 as u32;
    flags & !supported_flags == 0
}

fn capture_packet_timestamp_us(
    context: &CaptureContext,
    flags: u32,
    qpc_position: u64,
    frames: u32,
) -> Result<u64, WindowsCaptureError> {
    let timestamp_error = flags & AUDCLNT_BUFFERFLAGS_TIMESTAMP_ERROR.0 as u32 != 0;
    if timestamp_error && let Some(pts_us_next) = context.pts_us_next {
        return Ok(pts_us_next);
    }
    let timestamp_us = if timestamp_error {
        let packet_duration_us = u64::from(frames)
            .checked_mul(1_000_000)
            .ok_or_else(|| WindowsCaptureError::stage(WindowsCaptureStage::CaptureBuffer))?
            / u64::from(context.sample_rate);
        current_performance_timestamp_us(context.performance_frequency)?
            .checked_sub(packet_duration_us)
            .ok_or_else(|| WindowsCaptureError::stage(WindowsCaptureStage::CaptureBuffer))?
    } else {
        qpc_position / 10
    };
    if timestamp_us == 0 {
        return Err(WindowsCaptureError::stage(
            WindowsCaptureStage::CaptureBuffer,
        ));
    }
    Ok(timestamp_us)
}

fn performance_counter_frequency() -> Result<i64, WindowsCaptureError> {
    let mut frequency = 0i64;
    unsafe {
        QueryPerformanceFrequency(&mut frequency).map_err(|error| {
            WindowsCaptureError::code(WindowsCaptureStage::PerformanceFrequency, error.code().0)
        })?;
    }
    if frequency <= 0 {
        return Err(WindowsCaptureError::stage(
            WindowsCaptureStage::PerformanceFrequency,
        ));
    }
    Ok(frequency)
}

fn current_performance_timestamp_us(
    performance_frequency: i64,
) -> Result<u64, WindowsCaptureError> {
    assert!(performance_frequency > 0);
    let mut counter = 0i64;
    unsafe {
        QueryPerformanceCounter(&mut counter).map_err(|error| {
            WindowsCaptureError::code(WindowsCaptureStage::PerformanceCounter, error.code().0)
        })?;
    }
    if counter <= 0 {
        return Err(WindowsCaptureError::stage(
            WindowsCaptureStage::PerformanceCounter,
        ));
    }
    let timestamp_us = i128::from(counter)
        .checked_mul(1_000_000)
        .ok_or_else(|| WindowsCaptureError::stage(WindowsCaptureStage::PerformanceCounter))?
        / i128::from(performance_frequency);
    u64::try_from(timestamp_us)
        .map_err(|_| WindowsCaptureError::stage(WindowsCaptureStage::PerformanceCounter))
}

fn combine_packet_processing_and_release(
    processing: Result<(), WindowsCaptureError>,
    release: Result<(), WindowsCaptureError>,
) -> Result<(), WindowsCaptureError> {
    match (processing, release) {
        (Ok(()), Ok(())) => Ok(()),
        (Err(error), Ok(())) | (Ok(()), Err(error)) => Err(error),
        (Err(processing), Err(release)) => Err(processing.with_cleanup([release])),
    }
}

fn process_samples(
    context: &mut CaptureContext,
    data: *mut u8,
    frames: u32,
    capture_pts_us: u64,
) -> Result<(), WindowsCaptureError> {
    if data.is_null() {
        return Err(WindowsCaptureError::stage(
            WindowsCaptureStage::CaptureBuffer,
        ));
    }
    let sample_count = usize::try_from(frames)
        .ok()
        .and_then(|frames| frames.checked_mul(usize::from(context.channels)))
        .ok_or_else(|| WindowsCaptureError::stage(WindowsCaptureStage::CaptureBuffer))?;
    match context.sample_format {
        SampleFormat::I16 => {
            let samples = unsafe { std::slice::from_raw_parts(data.cast::<i16>(), sample_count) };
            context.processor.process_i16_at(samples, capture_pts_us);
        }
        SampleFormat::F32 => {
            let samples = unsafe { std::slice::from_raw_parts(data.cast::<f32>(), sample_count) };
            context.processor.process_f32_at(samples, capture_pts_us);
        }
        _ => {
            return Err(WindowsCaptureError::stage(WindowsCaptureStage::Format));
        }
    }
    Ok(())
}
