// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, OnceLock};

use fluxer_voice_client_core::IdentityHandle;
use fluxer_voice_client_core::dave::NativeDaveFactory;
use fluxer_voice_dave::sys::safe::max_supported_protocol_version;
use napi::bindgen_prelude::{
    Buffer, Float32Array, FromNapiValue, Function, JsValue, Object, Result, Status, Uint8Array,
    Unknown,
};
use napi::threadsafe_function::{ThreadsafeFunction, ThreadsafeFunctionCallMode};
use napi_derive::napi;

use crate::audio::enhanced::{
    EnhancedAvailability, enhanced_noise_availability, start_enhanced_noise_probe,
};
use crate::audio::io::{AudioBackend, DeviceDirection, DeviceInfo, audio_backend, list_devices};
use crate::host::audio::NativeAudio;
use crate::host::convert;
use crate::host::mic::OpusMicEncoders;
use crate::host::protocol::{
    AudioDeviceDirection, EncodedVideoMeta, PUMP_COMMAND_KINDS, PumpCommand, PumpEvent,
    VideoCodecName,
};
use crate::host::pump::{EncodedVideo, EventSink, HostInput, encoded_video_fits};
use crate::host::thread::PumpThread;
use crate::screen_audio::ScreenAudioPcm;
use crate::video::hw_probe::{
    HardwareEncoders, SettledHardware, settle_hardware_probe, settled_hardware_probe,
    start_hardware_probe,
};

const ENGINE: &str = "native";
const HARDWARE_PROBE_READY: &str = "ready";
const HARDWARE_PROBE_PENDING: &str = "pending";
const ENHANCED_NOISE_AVAILABLE: &str = "available";
const ENHANCED_NOISE_UNAVAILABLE: &str = "unavailable";
const ENHANCED_NOISE_PENDING: &str = "pending";
pub const EVENTS_QUEUED_MAX: usize = 4_096;

type EventCallback =
    ThreadsafeFunction<PumpEvent, Unknown<'static>, PumpEvent, Status, false, true, 0>;

#[napi(object)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NativeCapabilities {
    pub engine: String,
    pub native: bool,
    pub dave_protocol_version: u32,
    pub dave_ready: bool,
    pub enhanced_noise: String,
    pub hardware_encoders: Vec<NativeHardwareEncoder>,
    pub screen_encoders: Vec<NativeScreenEncoder>,
    pub hardware_probe: String,
    pub virtual_audio: bool,
    pub audio_backend: NativeAudioBackends,
    pub direct: bool,
}

#[napi(object)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NativeAudioBackends {
    pub input: String,
    pub output: String,
    pub screen_audio: String,
    pub detail: Option<String>,
}

const SCREEN_AUDIO_SYSTEM: &str = "system";
const SCREEN_AUDIO_UNAVAILABLE: &str = "unavailable";

pub fn audio_backends() -> NativeAudioBackends {
    let backend = audio_backend();
    #[cfg(feature = "virtual-audio")]
    let detail = crate::audio::io::virtual_audio::active()
        .and_then(|audio| audio.load_error().map(str::to_owned));
    #[cfg(not(feature = "virtual-audio"))]
    let detail = None;
    NativeAudioBackends {
        input: backend.as_str().to_owned(),
        output: backend.as_str().to_owned(),
        screen_audio: match backend {
            AudioBackend::System => SCREEN_AUDIO_SYSTEM,
            AudioBackend::Virtual => SCREEN_AUDIO_UNAVAILABLE,
        }
        .to_owned(),
        detail,
    }
}

#[napi(object)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NativeHardwareEncoder {
    pub encoder: String,
    pub backend: String,
    pub codec: VideoCodecName,
    pub compiled: bool,
    pub device: bool,
    pub confirmed: bool,
}

#[napi(object)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NativeScreenEncoder {
    pub codec: VideoCodecName,
    pub hardware: bool,
    pub software: bool,
}

#[napi(object)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ScreenSource {
    pub id: String,
    pub name: String,
}

#[napi(object)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AudioDevice {
    pub id: String,
    pub name: String,
    pub direction: AudioDeviceDirection,
    pub is_default: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Admission {
    Queue,
    Coalesce,
    Drop,
}

#[derive(Clone, Default)]
pub struct EventBacklog(Arc<AtomicUsize>);

impl EventBacklog {
    #[must_use]
    pub fn admission(&self, event: &PumpEvent) -> Admission {
        if self.has_room() {
            return Admission::Queue;
        }
        match event {
            PumpEvent::RemoteVideoAccessUnit { .. } | PumpEvent::ScreenPreviewSurface { .. } => {
                Admission::Drop
            }
            PumpEvent::Stats { .. } => Admission::Coalesce,
            _ => Admission::Queue,
        }
    }

    #[must_use]
    pub fn has_room(&self) -> bool {
        self.pending() < EVENTS_QUEUED_MAX
    }

    pub fn queued(&self) {
        self.0.fetch_add(1, Ordering::AcqRel);
    }

    pub fn delivered(&self) {
        let _ = self
            .0
            .try_update(Ordering::AcqRel, Ordering::Acquire, |pending| {
                pending.checked_sub(1)
            });
    }

    #[must_use]
    pub fn pending(&self) -> usize {
        self.0.load(Ordering::Acquire)
    }
}

#[derive(Default)]
pub struct EventGate {
    backlog: EventBacklog,
    parked_stats: Option<PumpEvent>,
}

impl EventGate {
    #[must_use]
    pub fn new(backlog: EventBacklog) -> Self {
        Self {
            backlog,
            parked_stats: None,
        }
    }

    pub fn post(&mut self, event: PumpEvent, send: &mut dyn FnMut(PumpEvent) -> bool) -> bool {
        match self.backlog.admission(&event) {
            Admission::Drop => false,
            Admission::Coalesce => {
                self.parked_stats = Some(event);
                true
            }
            Admission::Queue => {
                if matches!(event, PumpEvent::Stats { .. }) {
                    self.parked_stats = None;
                } else if let Some(stats) = self.parked_stats.take() {
                    let _ = self.send(stats, send);
                }
                self.send(event, send)
            }
        }
    }

    pub fn flush(&mut self, send: &mut dyn FnMut(PumpEvent) -> bool) {
        if self.backlog.has_room()
            && let Some(stats) = self.parked_stats.take()
        {
            let _ = self.send(stats, send);
        }
    }

    #[must_use]
    pub fn parked(&self) -> bool {
        self.parked_stats.is_some()
    }

    fn send(&self, event: PumpEvent, send: &mut dyn FnMut(PumpEvent) -> bool) -> bool {
        self.backlog.queued();
        let queued = send(event);
        if !queued {
            self.backlog.delivered();
        }
        queued
    }
}

struct JsEvents {
    callback: EventCallback,
    gate: EventGate,
}

impl JsEvents {
    fn call(callback: &EventCallback) -> impl FnMut(PumpEvent) -> bool + '_ {
        move |event| callback.call(event, ThreadsafeFunctionCallMode::NonBlocking) == Status::Ok
    }
}

impl EventSink for JsEvents {
    fn post(&mut self, event: PumpEvent) -> bool {
        self.gate.post(event, &mut Self::call(&self.callback))
    }

    fn flush(&mut self) {
        self.gate.flush(&mut Self::call(&self.callback));
    }
}

#[napi]
#[must_use]
pub fn move_proof(resume_credential: Uint8Array, move_id: String) -> String {
    fluxer_voice_client_core::migrate::move_proof(&resume_credential, &move_id)
}

#[napi]
pub fn discard_preview_handle(nt_handle: i64) -> Result<()> {
    #[cfg(target_os = "windows")]
    {
        crate::preview::surface_win::discard(nt_handle).map_err(|error| surface_error(&error))
    }
    #[cfg(not(target_os = "windows"))]
    {
        let _ = nt_handle;
        Ok(())
    }
}

#[napi]
pub fn discard_remote_preview_handle(endpoint: String, nt_handle: i64) -> Result<()> {
    #[cfg(target_os = "windows")]
    {
        crate::preview::SurfaceChannel::connect(&endpoint)
            .and_then(|mut channel| channel.discard(nt_handle))
            .map_err(|error| surface_error(&error))
    }
    #[cfg(not(target_os = "windows"))]
    {
        let _ = (endpoint, nt_handle);
        Ok(())
    }
}

#[napi]
#[derive(Default)]
pub struct FluxerVoiceNative {
    pump: Option<PumpThread>,
    shut_down: bool,
}

#[napi]
impl FluxerVoiceNative {
    #[napi(constructor)]
    #[must_use]
    pub fn new() -> Self {
        start_hardware_probe();
        start_enhanced_noise_probe();
        Self::default()
    }

    #[napi]
    #[must_use]
    pub fn get_capabilities(&self) -> NativeCapabilities {
        capabilities()
    }

    #[napi]
    #[must_use]
    pub fn get_settled_capabilities(&self) -> NativeCapabilities {
        capabilities_from(Some(settle_hardware_probe()))
    }

    #[napi]
    #[must_use]
    pub fn list_screen_sources(&self) -> Vec<ScreenSource> {
        Vec::new()
    }

    #[napi]
    pub fn list_audio_devices(&self) -> Result<Vec<AudioDevice>> {
        let mut devices = Vec::new();
        for (direction, wire) in [
            (DeviceDirection::Input, AudioDeviceDirection::Input),
            (DeviceDirection::Output, AudioDeviceDirection::Output),
        ] {
            let listed = list_devices(direction)
                .map_err(|error| napi::Error::from_reason(error.to_string()))?;
            devices.extend(audio_devices(wire, listed));
        }
        Ok(devices)
    }

    #[napi]
    pub fn on_event(&mut self, callback: Function<'_, PumpEvent, Unknown<'static>>) -> Result<()> {
        if self.shut_down || self.pump.is_some() {
            return Err(napi::Error::new(
                Status::InvalidArg,
                "the event callback is attached once, before the first command",
            ));
        }
        let backlog = EventBacklog::default();
        let delivered = backlog.clone();
        let callback: EventCallback = callback
            .build_threadsafe_function::<PumpEvent>()
            .weak::<true>()
            .build_callback(move |context| {
                delivered.delivered();
                Ok(context.value)
            })?;
        let events = JsEvents {
            callback,
            gate: EventGate::new(backlog),
        };
        let pump = PumpThread::spawn(
            Box::new(events),
            Box::new(OpusMicEncoders),
            Box::new(NativeAudio::new()),
        )
        .map_err(|error| napi::Error::from_reason(error.to_string()))?;
        self.pump = Some(pump);
        Ok(())
    }

    #[napi]
    pub fn command(&self, command: Unknown<'_>) -> Result<bool> {
        let pump = self.running()?;
        let value = command.value();
        match unsafe { PumpCommand::from_napi_value(value.env, value.value) } {
            Ok(command) => Ok(pump.command(HostInput::Command(Box::new(command)))),
            Err(error) => {
                let object = unsafe { Object::from_napi_value(value.env, value.value) }?;
                match object.get::<String>("kind")? {
                    Some(kind) if !PUMP_COMMAND_KINDS.contains(&kind.as_str()) => {
                        let generation = object.get::<i64>("generation").ok().flatten();
                        Ok(pump.command(HostInput::Unsupported {
                            command: kind,
                            generation,
                        }))
                    }
                    _ => Err(error),
                }
            }
        }
    }

    #[napi]
    pub fn push_encoded_video(&self, buffer: Uint8Array, meta: EncodedVideoMeta) -> Result<bool> {
        let pump = self.running()?;
        if !encoded_video_fits(buffer.len()) {
            pump.refuse_video();
            return Ok(false);
        }
        Ok(pump.push_video(EncodedVideo {
            meta,
            data: buffer.to_vec(),
        }))
    }

    #[napi]
    pub fn push_screen_audio_pcm(
        &self,
        samples: Float32Array,
        sample_rate: u32,
        channels: u32,
        generation: Option<i64>,
    ) -> Result<bool> {
        let pump = self.running()?;
        if generation.is_some_and(|generation| generation <= 0)
            || audio_backend() == AudioBackend::Virtual
        {
            return Ok(false);
        }
        Ok(ScreenAudioPcm::new(samples.to_vec(), sample_rate, channels)
            .map(|pcm| match generation {
                Some(generation) => pcm.for_generation(generation),
                None => pcm,
            })
            .is_some_and(|pcm| pump.push_screen_audio(pcm)))
    }

    #[napi]
    pub fn shutdown(&mut self) {
        self.shut_down = true;
        if let Some(mut pump) = self.pump.take() {
            pump.shutdown();
        }
    }

    fn running(&self) -> Result<&PumpThread> {
        self.pump
            .as_ref()
            .filter(|pump| pump.is_running())
            .ok_or_else(|| {
                napi::Error::new(
                    Status::GenericFailure,
                    "the native voice engine is not running",
                )
            })
    }
}

#[napi(object, object_from_js = false)]
pub struct TakenSurface {
    pub io_surface: Option<Buffer>,
    pub nt_handle: Option<Buffer>,
    pub fds: Option<Vec<i32>>,
}

#[napi]
pub struct FluxerVoiceSurfaceReceiver {
    #[cfg(any(target_os = "linux", target_os = "macos", target_os = "windows"))]
    receiver: Option<crate::preview::SurfaceReceiver>,
    endpoint: String,
}

fn surface_error(error: &crate::preview::surface::SurfaceError) -> napi::Error {
    napi::Error::from_reason(error.to_string())
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "windows"))]
fn surface_receiver_closed() -> napi::Error {
    napi::Error::from_reason("the preview surface receiver is closed")
}

#[napi]
impl FluxerVoiceSurfaceReceiver {
    #[napi(constructor)]
    pub fn new(peer_pid: i32) -> Result<Self> {
        #[cfg(any(target_os = "linux", target_os = "macos"))]
        {
            let receiver = crate::preview::SurfaceReceiver::bind(peer_pid)
                .map_err(|error| surface_error(&error))?;
            let endpoint = receiver.endpoint().to_owned();
            Ok(Self {
                receiver: Some(receiver),
                endpoint,
            })
        }
        #[cfg(target_os = "windows")]
        {
            let _ = peer_pid;
            Ok(Self {
                receiver: Some(crate::preview::SurfaceReceiver::default()),
                endpoint: crate::preview::SurfaceReceiver::endpoint(),
            })
        }
        #[cfg(not(any(target_os = "linux", target_os = "macos", target_os = "windows")))]
        {
            let _ = peer_pid;
            Err(napi::Error::from_reason(
                "preview surfaces are not shared on this platform",
            ))
        }
    }

    #[napi(getter)]
    #[must_use]
    pub fn endpoint(&self) -> String {
        self.endpoint.clone()
    }

    #[napi]
    pub fn set_peer(&mut self, peer_pid: i32) {
        #[cfg(any(target_os = "linux", target_os = "macos"))]
        if let Some(receiver) = self.receiver.as_mut() {
            receiver.set_peer(peer_pid);
        }
        #[cfg(not(any(target_os = "linux", target_os = "macos")))]
        let _ = peer_pid;
    }

    #[napi]
    pub fn take(&mut self, slot: u32, nt_handle: Option<i64>) -> Result<TakenSurface> {
        #[cfg(target_os = "macos")]
        {
            let _ = nt_handle;
            let raw = self
                .receiver
                .as_mut()
                .ok_or_else(surface_receiver_closed)?
                .take(slot)
                .map_err(|error| surface_error(&error))?;
            Ok(TakenSurface {
                io_surface: Some(Buffer::from((raw as usize).to_ne_bytes().to_vec())),
                nt_handle: None,
                fds: None,
            })
        }
        #[cfg(target_os = "linux")]
        {
            let _ = nt_handle;
            let fds = self
                .receiver
                .as_mut()
                .ok_or_else(surface_receiver_closed)?
                .take(slot)
                .map_err(|error| surface_error(&error))?;
            Ok(TakenSurface {
                io_surface: None,
                nt_handle: None,
                fds: Some(fds),
            })
        }
        #[cfg(target_os = "windows")]
        {
            let value =
                nt_handle.ok_or_else(|| napi::Error::from_reason("an NT handle is required"))?;
            let raw = self
                .receiver
                .as_mut()
                .ok_or_else(surface_receiver_closed)?
                .adopt(slot, value)
                .map_err(|error| surface_error(&error))?;
            Ok(TakenSurface {
                io_surface: None,
                nt_handle: Some(Buffer::from((raw as usize).to_ne_bytes().to_vec())),
                fds: None,
            })
        }
        #[cfg(not(any(target_os = "linux", target_os = "macos", target_os = "windows")))]
        {
            let _ = (slot, nt_handle);
            Err(napi::Error::from_reason(
                "preview surfaces are not shared on this platform",
            ))
        }
    }

    #[napi]
    pub fn release(&mut self, slot: u32) {
        #[cfg(any(target_os = "linux", target_os = "macos", target_os = "windows"))]
        if let Some(receiver) = self.receiver.as_mut() {
            receiver.release(slot);
        }
        #[cfg(not(any(target_os = "linux", target_os = "macos", target_os = "windows")))]
        let _ = slot;
    }

    #[napi]
    pub fn close(&mut self) {
        #[cfg(any(target_os = "linux", target_os = "macos", target_os = "windows"))]
        {
            self.receiver = None;
        }
    }

    #[napi(getter)]
    #[must_use]
    pub fn held(&self) -> u32 {
        #[cfg(any(target_os = "linux", target_os = "macos", target_os = "windows"))]
        {
            self.receiver.as_ref().map_or(0, |receiver| {
                u32::try_from(receiver.held()).unwrap_or(u32::MAX)
            })
        }
        #[cfg(not(any(target_os = "linux", target_os = "macos", target_os = "windows")))]
        {
            0
        }
    }
}

fn audio_devices(
    direction: AudioDeviceDirection,
    listed: Vec<DeviceInfo>,
) -> impl Iterator<Item = AudioDevice> {
    listed.into_iter().map(move |device| AudioDevice {
        id: device.id,
        name: device.label,
        direction,
        is_default: device.is_default,
    })
}

fn capabilities() -> NativeCapabilities {
    capabilities_from(settled_hardware_probe())
}

fn capabilities_from(settled: Option<SettledHardware<'_>>) -> NativeCapabilities {
    let (screen, hardware_encoders, hardware_probe) = match settled {
        Some(settled) => (
            settled.screen.to_vec(),
            settled
                .encoders
                .rows()
                .iter()
                .map(|status| NativeHardwareEncoder {
                    encoder: status.row.encoder.to_owned(),
                    backend: status.row.backend.as_str().to_owned(),
                    codec: convert::wire_codec_name(status.row.codec),
                    compiled: status.compiled,
                    device: status.device,
                    confirmed: settled.encoders.probed(status.row) == Some(true),
                })
                .collect(),
            HARDWARE_PROBE_READY,
        ),
        None => (
            HardwareEncoders::none().screen_codecs(),
            Vec::new(),
            HARDWARE_PROBE_PENDING,
        ),
    };
    NativeCapabilities {
        engine: ENGINE.to_owned(),
        native: true,
        dave_protocol_version: u32::from(max_supported_protocol_version()),
        dave_ready: dave_ready(),
        enhanced_noise: enhanced_noise_wire(enhanced_noise_availability()).to_owned(),
        hardware_encoders,
        screen_encoders: screen
            .into_iter()
            .map(|support| NativeScreenEncoder {
                codec: convert::wire_codec_name(support.codec),
                hardware: support.hardware,
                software: support.software,
            })
            .collect(),
        hardware_probe: hardware_probe.to_owned(),
        virtual_audio: cfg!(feature = "virtual-audio"),
        audio_backend: audio_backends(),
        direct: crate::host::pump::DIRECT_MEDIA_SUPPORTED,
    }
}

fn enhanced_noise_wire(availability: EnhancedAvailability) -> &'static str {
    match availability {
        EnhancedAvailability::Available => ENHANCED_NOISE_AVAILABLE,
        EnhancedAvailability::Unavailable => ENHANCED_NOISE_UNAVAILABLE,
        EnhancedAvailability::Pending => ENHANCED_NOISE_PENDING,
    }
}

fn dave_ready() -> bool {
    static READY: OnceLock<bool> = OnceLock::new();
    *READY.get_or_init(|| {
        NativeDaveFactory::ephemeral(IdentityHandle(0))
            .and_then(|factory| factory.public_key())
            .is_some_and(|key| !key.is_empty())
    })
}
