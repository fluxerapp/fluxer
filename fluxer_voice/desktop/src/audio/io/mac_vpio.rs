// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::UnsafeCell;
use std::ffi::c_void;
use std::mem::{MaybeUninit, size_of};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::ptr::{NonNull, null, null_mut};
use std::slice;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, AtomicUsize, Ordering};

use objc2_audio_toolbox::{
    AURenderCallbackStruct, AUVoiceIOOtherAudioDuckingConfiguration,
    AUVoiceIOOtherAudioDuckingLevel, AudioComponentDescription, AudioComponentFindNext,
    AudioComponentInstanceDispose, AudioComponentInstanceNew, AudioOutputUnitStart,
    AudioOutputUnitStop, AudioUnit, AudioUnitInitialize, AudioUnitRender,
    AudioUnitRenderActionFlags, AudioUnitSetProperty, AudioUnitUninitialize,
    kAUVoiceIOErr_UnexpectedNumberOfInputChannels, kAUVoiceIOProperty_BypassVoiceProcessing,
    kAUVoiceIOProperty_OtherAudioDuckingConfiguration, kAUVoiceIOProperty_VoiceProcessingEnableAGC,
    kAudioOutputUnitProperty_CurrentDevice, kAudioOutputUnitProperty_SetInputCallback,
    kAudioUnitManufacturer_Apple, kAudioUnitProperty_MaximumFramesPerSlice,
    kAudioUnitProperty_SetRenderCallback, kAudioUnitProperty_StreamFormat, kAudioUnitScope_Global,
    kAudioUnitScope_Input, kAudioUnitScope_Output, kAudioUnitSubType_VoiceProcessingIO,
    kAudioUnitType_Output,
};
use objc2_core_audio::{
    AudioConvertHostTimeToNanos, AudioGetCurrentHostTime, AudioObjectAddPropertyListener,
    AudioObjectGetPropertyData, AudioObjectID, AudioObjectPropertyAddress,
    AudioObjectRemovePropertyListener, kAudioDevicePropertyBufferFrameSizeRange,
    kAudioDevicePropertyDeviceIsAlive, kAudioDevicePropertyNominalSampleRate,
    kAudioDevicePropertyTransportType, kAudioDeviceTransportTypeAggregate,
    kAudioHardwarePropertyTranslateUIDToDevice, kAudioObjectPropertyElementMain,
    kAudioObjectPropertyScopeGlobal, kAudioObjectSystemObject,
};
use objc2_core_audio_types::{
    AudioBuffer, AudioBufferList, AudioStreamBasicDescription, AudioTimeStamp, AudioTimeStampFlags,
    AudioValueRange, kAudioFormatFlagIsFloat, kAudioFormatFlagIsPacked,
    kAudioFormatFlagsNativeEndian, kAudioFormatLinearPCM,
};
use objc2_core_foundation::CFString;
use objc2_foundation::{NSOperatingSystemVersion, NSProcessInfo};

use crate::audio::io::capture::{CaptureProcessor, MacVoiceProcessingFallbackReason};
use crate::audio::io::convert::{DEVICE_CALLBACK_CHUNKS_MAX, DEVICE_CHUNK_SAMPLES_MAX};
use crate::audio::io::playout::{OutputCallback, OutputCallbackTiming, PlayoutDeviceLifecycle};

const INPUT_ELEMENT: u32 = 1;
const OUTPUT_ELEMENT: u32 = 0;
const GLOBAL_ELEMENT: u32 = 0;
const OTHER_AUDIO_DUCKING_MIN_MACOS_MAJOR: isize = 14;
const DEVICE_LISTENERS_MAX: usize = 4;
const PARAM_ERROR: i32 = -50;
const DEVICE_RATE_SETTLE_US: u64 = 2_000_000;
const VOICE_PROCESSING_CALLBACK_FRAMES_MAX: usize =
    DEVICE_CHUNK_SAMPLES_MAX * DEVICE_CALLBACK_CHUNKS_MAX;
const VOICE_PROCESSING_DUPLEX_MAX: usize = 8;
const _: () = assert!(VOICE_PROCESSING_DUPLEX_MAX > 0);

static VOICE_PROCESSING_DUPLEX_ACTIVE: AtomicUsize = AtomicUsize::new(0);
static VOICE_PROCESSING_CLEANUP_QUARANTINED: AtomicUsize = AtomicUsize::new(0);

pub fn voice_processing_units_active() -> usize {
    VOICE_PROCESSING_DUPLEX_ACTIVE.load(Ordering::Acquire)
}

pub fn voice_processing_cleanup_quarantined() -> usize {
    VOICE_PROCESSING_CLEANUP_QUARANTINED.load(Ordering::Acquire)
}

struct VoiceProcessingCleanupPermit;

impl Drop for VoiceProcessingCleanupPermit {
    fn drop(&mut self) {
        let previous = VOICE_PROCESSING_DUPLEX_ACTIVE.fetch_sub(1, Ordering::Release);
        assert!(previous > 0);
        assert!(previous <= VOICE_PROCESSING_DUPLEX_MAX);
    }
}

fn claim_voice_processing_cleanup_permit()
-> Result<VoiceProcessingCleanupPermit, MacVoiceProcessingError> {
    if VOICE_PROCESSING_CLEANUP_QUARANTINED.load(Ordering::Acquire) > 0 {
        return Err(MacVoiceProcessingError::reason(
            MacVoiceProcessingFallbackReason::CleanupQuarantine,
        ));
    }
    VOICE_PROCESSING_DUPLEX_ACTIVE
        .try_update(Ordering::AcqRel, Ordering::Acquire, |active| {
            if active >= VOICE_PROCESSING_DUPLEX_MAX {
                return None;
            }
            Some(active + 1)
        })
        .map_err(|_| {
            MacVoiceProcessingError::reason(MacVoiceProcessingFallbackReason::InstanceCapacity)
        })?;
    let permit = VoiceProcessingCleanupPermit;
    if VOICE_PROCESSING_CLEANUP_QUARANTINED.load(Ordering::Acquire) > 0 {
        drop(permit);
        return Err(MacVoiceProcessingError::reason(
            MacVoiceProcessingFallbackReason::CleanupQuarantine,
        ));
    }
    Ok(permit)
}

fn quarantine_voice_processing_cleanup(permit: VoiceProcessingCleanupPermit) {
    let previous = VOICE_PROCESSING_CLEANUP_QUARANTINED.fetch_add(1, Ordering::AcqRel);
    assert!(previous < VOICE_PROCESSING_DUPLEX_MAX);
    drop(permit);
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct MacVoiceProcessingError {
    pub reason: MacVoiceProcessingFallbackReason,
    pub code: Option<i32>,
}

impl MacVoiceProcessingError {
    fn status(reason: MacVoiceProcessingFallbackReason, code: i32) -> Self {
        Self {
            reason,
            code: Some(code),
        }
    }

    fn reason(reason: MacVoiceProcessingFallbackReason) -> Self {
        Self { reason, code: None }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct MacVoiceProcessingFormat {
    pub rate_hz: u32,
    pub input_buffer_frames_min: u32,
    pub input_buffer_frames_max: u32,
    pub output_buffer_frames_min: u32,
    pub output_buffer_frames_max: u32,
}

pub(crate) struct MacVoiceProcessingTopologyRequest<'a> {
    pub input_uid: &'a str,
    pub output_uid: &'a str,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct MacVoiceProcessingTopology {
    input_device_id: AudioObjectID,
    output_device_id: AudioObjectID,
    pub format: MacVoiceProcessingFormat,
}

pub(crate) struct MacVoiceProcessingRequest {
    pub topology: MacVoiceProcessingTopology,
    pub capture: CaptureProcessor,
    pub playout: OutputCallback,
    pub capture_device_lost: Arc<AtomicBool>,
    pub playout_device_lifecycle: Arc<PlayoutDeviceLifecycle>,
    pub agc_enabled: bool,
}

struct CallbackContext {
    unit: AudioUnit,
    capture: UnsafeCell<CaptureProcessor>,
    playout: UnsafeCell<OutputCallback>,
    capture_scratch: UnsafeCell<Box<[f32]>>,
    capture_device_lost: Arc<AtomicBool>,
    playout_device_lifecycle: Arc<PlayoutDeviceLifecycle>,
}

unsafe impl Sync for CallbackContext {}

#[derive(Default)]
struct DeviceRates {
    input_hz: AtomicU32,
    output_hz: AtomicU32,
    armed_at_us: AtomicU64,
}

impl DeviceRates {
    fn arm(&self, input_hz: Option<u32>, output_hz: Option<u32>, now_us: u64) {
        self.input_hz
            .store(input_hz.unwrap_or(0), Ordering::Release);
        self.output_hz
            .store(output_hz.unwrap_or(0), Ordering::Release);
        self.armed_at_us.store(now_us.max(1), Ordering::Release);
    }

    fn notice_marks_loss(&self, input: bool, reading: Option<u32>, now_us: u64) -> bool {
        let armed_at_us = self.armed_at_us.load(Ordering::Acquire);
        if armed_at_us == 0 {
            return false;
        }
        let Some(reading) = reading else {
            return true;
        };
        let rate = if input {
            &self.input_hz
        } else {
            &self.output_hz
        };
        if now_us.saturating_sub(armed_at_us) < DEVICE_RATE_SETTLE_US {
            rate.store(reading, Ordering::Release);
            return false;
        }
        rate.load(Ordering::Acquire) != reading
    }
}

struct DeviceListenerState {
    input_device_id: AudioObjectID,
    output_device_id: AudioObjectID,
    rates: DeviceRates,
    capture_device_lost: Arc<AtomicBool>,
    playout_device_lifecycle: Arc<PlayoutDeviceLifecycle>,
}

#[derive(Clone, Copy)]
struct DeviceListener {
    device_id: AudioObjectID,
    address: AudioObjectPropertyAddress,
}

#[derive(Clone, Copy)]
struct DeviceBufferFrameRange {
    minimum: u32,
    maximum: u32,
}

pub(crate) struct MacVoiceProcessingDuplex {
    unit: AudioUnit,
    context: Option<Box<CallbackContext>>,
    listener_state: Option<Box<DeviceListenerState>>,
    listeners: [Option<DeviceListener>; DEVICE_LISTENERS_MAX],
    listeners_len: usize,
    initialised: bool,
    started: bool,
    cleanup_permit: Option<VoiceProcessingCleanupPermit>,
}

unsafe impl Send for MacVoiceProcessingDuplex {}

pub(crate) fn resolve_topology(
    request: MacVoiceProcessingTopologyRequest<'_>,
) -> Result<MacVoiceProcessingTopology, MacVoiceProcessingError> {
    let input_device_id = translate_device_uid(
        request.input_uid,
        MacVoiceProcessingFallbackReason::InputDeviceResolution,
        MacVoiceProcessingFallbackReason::InputDeviceUnavailable,
    )?;
    let output_device_id = translate_device_uid(
        request.output_uid,
        MacVoiceProcessingFallbackReason::OutputDeviceResolution,
        MacVoiceProcessingFallbackReason::OutputDeviceUnavailable,
    )?;
    validate_device(
        input_device_id,
        MacVoiceProcessingFallbackReason::InputDeviceUnavailable,
        MacVoiceProcessingFallbackReason::AggregateInputDevice,
    )?;
    validate_device(
        output_device_id,
        MacVoiceProcessingFallbackReason::OutputDeviceUnavailable,
        MacVoiceProcessingFallbackReason::AggregateOutputDevice,
    )?;
    let format = resolve_format(input_device_id, output_device_id)?;
    Ok(MacVoiceProcessingTopology {
        input_device_id,
        output_device_id,
        format,
    })
}

impl MacVoiceProcessingDuplex {
    pub(crate) fn open(
        request: MacVoiceProcessingRequest,
    ) -> Result<Self, MacVoiceProcessingError> {
        let cleanup_permit = claim_voice_processing_cleanup_permit()?;
        let (unit, cleanup_permit) = create_voice_processing_unit(cleanup_permit)?;
        let listener_state = Box::new(DeviceListenerState {
            input_device_id: request.topology.input_device_id,
            output_device_id: request.topology.output_device_id,
            rates: DeviceRates::default(),
            capture_device_lost: Arc::clone(&request.capture_device_lost),
            playout_device_lifecycle: Arc::clone(&request.playout_device_lifecycle),
        });
        let context = Box::new(CallbackContext {
            unit,
            capture: UnsafeCell::new(request.capture),
            playout: UnsafeCell::new(request.playout),
            capture_scratch: UnsafeCell::new(
                vec![0.0; VOICE_PROCESSING_CALLBACK_FRAMES_MAX].into_boxed_slice(),
            ),
            capture_device_lost: request.capture_device_lost,
            playout_device_lifecycle: request.playout_device_lifecycle,
        });
        let mut duplex = Self {
            unit,
            context: Some(context),
            listener_state: Some(listener_state),
            listeners: [None; DEVICE_LISTENERS_MAX],
            listeners_len: 0,
            initialised: false,
            started: false,
            cleanup_permit: Some(cleanup_permit),
        };
        duplex.configure(request.topology, request.agc_enabled)?;
        Ok(duplex)
    }

    pub(crate) fn start(&mut self) -> Result<(), MacVoiceProcessingError> {
        assert!(self.initialised);
        assert!(!self.started);
        let status = unsafe { AudioOutputUnitStart(self.unit) };
        status_result(status, MacVoiceProcessingFallbackReason::Start)?;
        self.started = true;
        let state = self
            .listener_state
            .as_deref()
            .expect("voice processing listener state exists while the unit runs");
        state.rates.arm(
            device_sample_rate(state.input_device_id).ok(),
            device_sample_rate(state.output_device_id).ok(),
            current_host_time_us(),
        );
        Ok(())
    }

    fn configure(
        &mut self,
        topology: MacVoiceProcessingTopology,
        agc_enabled: bool,
    ) -> Result<(), MacVoiceProcessingError> {
        bind_devices(self.unit, topology)?;
        configure_formats(self.unit, topology.format)?;
        configure_processing(self.unit, agc_enabled)?;
        configure_callbacks(
            self.unit,
            self.context
                .as_deref_mut()
                .expect("voice processing callback context exists during setup"),
        )?;
        self.register_device_listeners(topology)?;
        let status = unsafe { AudioUnitInitialize(self.unit) };
        status_result(status, MacVoiceProcessingFallbackReason::Initialisation)?;
        self.initialised = true;
        Ok(())
    }

    fn register_device_listeners(
        &mut self,
        topology: MacVoiceProcessingTopology,
    ) -> Result<(), MacVoiceProcessingError> {
        self.register_listener(topology.input_device_id, kAudioDevicePropertyDeviceIsAlive)?;
        self.register_listener(
            topology.input_device_id,
            kAudioDevicePropertyNominalSampleRate,
        )?;
        self.register_listener(topology.output_device_id, kAudioDevicePropertyDeviceIsAlive)?;
        self.register_listener(
            topology.output_device_id,
            kAudioDevicePropertyNominalSampleRate,
        )
    }

    fn register_listener(
        &mut self,
        device_id: AudioObjectID,
        selector: u32,
    ) -> Result<(), MacVoiceProcessingError> {
        let address = property_address(selector);
        if self
            .listeners
            .iter()
            .flatten()
            .any(|listener| listener.device_id == device_id && listener.address == address)
        {
            return Ok(());
        }
        assert!(self.listeners_len < DEVICE_LISTENERS_MAX);
        let client_data = self
            .listener_state
            .as_deref_mut()
            .expect("voice processing listener state exists during setup")
            as *mut DeviceListenerState;
        let status = unsafe {
            AudioObjectAddPropertyListener(
                device_id,
                NonNull::from(&address),
                Some(device_property_changed),
                client_data.cast(),
            )
        };
        status_result(status, MacVoiceProcessingFallbackReason::DeviceListener)?;
        self.listeners[self.listeners_len] = Some(DeviceListener { device_id, address });
        self.listeners_len += 1;
        Ok(())
    }

    fn remove_device_listeners(&mut self) -> bool {
        let client_data = self
            .listener_state
            .as_deref_mut()
            .expect("voice processing listener state exists during teardown")
            as *mut DeviceListenerState;
        let mut removed = true;
        for listener in self.listeners[..self.listeners_len].iter().flatten() {
            let status = unsafe {
                AudioObjectRemovePropertyListener(
                    listener.device_id,
                    NonNull::from(&listener.address),
                    Some(device_property_changed),
                    client_data.cast(),
                )
            };
            removed &= status == 0;
        }
        self.listeners_len = 0;
        removed
    }
}

impl Drop for MacVoiceProcessingDuplex {
    fn drop(&mut self) {
        let listeners_removed = self.remove_device_listeners();
        let stopped = !self.started || unsafe { AudioOutputUnitStop(self.unit) } == 0;
        self.started = false;
        let callbacks_cleared = clear_callbacks(self.unit);
        let uninitialised = !self.initialised || unsafe { AudioUnitUninitialize(self.unit) } == 0;
        self.initialised = false;
        let disposed = unsafe { AudioComponentInstanceDispose(self.unit) } == 0;
        let callbacks_detached = stopped && uninitialised && callbacks_cleared && disposed;
        if !callbacks_detached {
            if let Some(context) = self.context.as_ref() {
                context.capture_device_lost.store(true, Ordering::Release);
                context.playout_device_lifecycle.mark_lost();
            }
            let context = self
                .context
                .take()
                .expect("voice processing callback context exists during teardown");
            let _retained = Box::leak(context);
        }
        if !listeners_removed {
            let listener_state = self
                .listener_state
                .take()
                .expect("voice processing listener state exists during teardown");
            let _retained = Box::leak(listener_state);
        }
        if !callbacks_detached || !listeners_removed {
            let permit = self
                .cleanup_permit
                .take()
                .expect("voice processing duplex owns its cleanup permit");
            quarantine_voice_processing_cleanup(permit);
        }
    }
}

fn resolve_format(
    input_device_id: AudioObjectID,
    output_device_id: AudioObjectID,
) -> Result<MacVoiceProcessingFormat, MacVoiceProcessingError> {
    let input_rate = device_sample_rate(input_device_id)?;
    let input_range = device_buffer_range(
        input_device_id,
        MacVoiceProcessingFallbackReason::InputBufferRange,
    )?;
    let output_range = device_buffer_range(
        output_device_id,
        MacVoiceProcessingFallbackReason::OutputBufferRange,
    )?;
    if input_range.minimum as usize > VOICE_PROCESSING_CALLBACK_FRAMES_MAX
        || output_range.minimum as usize > VOICE_PROCESSING_CALLBACK_FRAMES_MAX
    {
        return Err(MacVoiceProcessingError::reason(
            MacVoiceProcessingFallbackReason::BufferFramesUnsupported,
        ));
    }
    Ok(MacVoiceProcessingFormat {
        rate_hz: input_rate,
        input_buffer_frames_min: input_range.minimum,
        input_buffer_frames_max: input_range.maximum,
        output_buffer_frames_min: output_range.minimum,
        output_buffer_frames_max: output_range.maximum,
    })
}

fn device_sample_rate(device_id: AudioObjectID) -> Result<u32, MacVoiceProcessingError> {
    let rate: f64 = read_device_property(
        device_id,
        kAudioDevicePropertyNominalSampleRate,
        MacVoiceProcessingFallbackReason::SampleRateUnavailable,
    )?;
    if !rate.is_finite() || rate < 1.0 || rate > f64::from(u32::MAX) {
        return Err(MacVoiceProcessingError::reason(
            MacVoiceProcessingFallbackReason::SampleRateUnavailable,
        ));
    }
    let rounded = rate.round();
    if (rate - rounded).abs() > f64::EPSILON {
        return Err(MacVoiceProcessingError::reason(
            MacVoiceProcessingFallbackReason::SampleRateUnavailable,
        ));
    }
    Ok(rounded as u32)
}

fn device_buffer_range(
    device_id: AudioObjectID,
    reason: MacVoiceProcessingFallbackReason,
) -> Result<DeviceBufferFrameRange, MacVoiceProcessingError> {
    let range: AudioValueRange =
        read_device_property(device_id, kAudioDevicePropertyBufferFrameSizeRange, reason)?;
    let minimum = bounded_frame_count(range.mMinimum.ceil())
        .ok_or_else(|| MacVoiceProcessingError::reason(reason))?;
    let maximum = bounded_frame_count(range.mMaximum.floor())
        .ok_or_else(|| MacVoiceProcessingError::reason(reason))?;
    if minimum == 0 || minimum > maximum {
        return Err(MacVoiceProcessingError::reason(reason));
    }
    Ok(DeviceBufferFrameRange { minimum, maximum })
}

fn bounded_frame_count(value: f64) -> Option<u32> {
    if !value.is_finite() || value < 0.0 || value > f64::from(u32::MAX) {
        return None;
    }
    Some(value as u32)
}

fn translate_device_uid(
    uid: &str,
    api_reason: MacVoiceProcessingFallbackReason,
    missing_reason: MacVoiceProcessingFallbackReason,
) -> Result<AudioObjectID, MacVoiceProcessingError> {
    let uid = CFString::from_str(uid);
    let uid_ref: *const CFString = &*uid;
    let address = property_address(kAudioHardwarePropertyTranslateUIDToDevice);
    let mut device_id = 0;
    let mut data_size = size_of::<AudioObjectID>() as u32;
    let status = unsafe {
        AudioObjectGetPropertyData(
            kAudioObjectSystemObject as AudioObjectID,
            NonNull::from(&address),
            size_of::<*const CFString>() as u32,
            (&uid_ref as *const *const CFString).cast(),
            NonNull::from(&mut data_size),
            NonNull::from(&mut device_id).cast(),
        )
    };
    status_result(status, api_reason)?;
    if device_id == 0 || data_size != size_of::<AudioObjectID>() as u32 {
        return Err(MacVoiceProcessingError::reason(missing_reason));
    }
    Ok(device_id)
}

fn validate_device(
    device_id: AudioObjectID,
    unavailable_reason: MacVoiceProcessingFallbackReason,
    aggregate_reason: MacVoiceProcessingFallbackReason,
) -> Result<(), MacVoiceProcessingError> {
    let alive: u32 = read_device_property(
        device_id,
        kAudioDevicePropertyDeviceIsAlive,
        unavailable_reason,
    )?;
    if alive == 0 {
        return Err(MacVoiceProcessingError::reason(unavailable_reason));
    }
    let transport: u32 = read_device_property(
        device_id,
        kAudioDevicePropertyTransportType,
        unavailable_reason,
    )?;
    classify_transport(transport, aggregate_reason)
}

fn classify_transport(
    transport: u32,
    aggregate_reason: MacVoiceProcessingFallbackReason,
) -> Result<(), MacVoiceProcessingError> {
    if transport == kAudioDeviceTransportTypeAggregate {
        return Err(MacVoiceProcessingError::reason(aggregate_reason));
    }
    Ok(())
}

fn read_device_property<T: Copy>(
    device_id: AudioObjectID,
    selector: u32,
    reason: MacVoiceProcessingFallbackReason,
) -> Result<T, MacVoiceProcessingError> {
    let address = property_address(selector);
    let mut value = MaybeUninit::<T>::uninit();
    let mut data_size = size_of::<T>() as u32;
    let status = unsafe {
        AudioObjectGetPropertyData(
            device_id,
            NonNull::from(&address),
            0,
            null(),
            NonNull::from(&mut data_size),
            NonNull::new(value.as_mut_ptr().cast()).expect("property destination is non-null"),
        )
    };
    status_result(status, reason)?;
    if data_size != size_of::<T>() as u32 {
        return Err(MacVoiceProcessingError::status(reason, PARAM_ERROR));
    }
    Ok(unsafe { value.assume_init() })
}

fn property_address(selector: u32) -> AudioObjectPropertyAddress {
    AudioObjectPropertyAddress {
        mSelector: selector,
        mScope: kAudioObjectPropertyScopeGlobal,
        mElement: kAudioObjectPropertyElementMain,
    }
}

fn create_voice_processing_unit(
    cleanup_permit: VoiceProcessingCleanupPermit,
) -> Result<(AudioUnit, VoiceProcessingCleanupPermit), MacVoiceProcessingError> {
    let description = AudioComponentDescription {
        componentType: kAudioUnitType_Output,
        componentSubType: kAudioUnitSubType_VoiceProcessingIO,
        componentManufacturer: kAudioUnitManufacturer_Apple,
        componentFlags: 0,
        componentFlagsMask: 0,
    };
    let component = unsafe { AudioComponentFindNext(null_mut(), NonNull::from(&description)) };
    if component.is_null() {
        return Err(MacVoiceProcessingError::reason(
            MacVoiceProcessingFallbackReason::ComponentUnavailable,
        ));
    }
    let mut unit = null_mut();
    let status = unsafe { AudioComponentInstanceNew(component, NonNull::from(&mut unit)) };
    if status != 0 {
        if !unit.is_null() {
            let dispose_status = unsafe { AudioComponentInstanceDispose(unit) };
            if dispose_status != 0 {
                quarantine_voice_processing_cleanup(cleanup_permit);
                return Err(MacVoiceProcessingError::status(
                    MacVoiceProcessingFallbackReason::CleanupQuarantine,
                    dispose_status,
                ));
            }
        }
        return Err(MacVoiceProcessingError::status(
            MacVoiceProcessingFallbackReason::InstanceCreation,
            status,
        ));
    }
    if unit.is_null() {
        return Err(MacVoiceProcessingError::reason(
            MacVoiceProcessingFallbackReason::InstanceCreation,
        ));
    }
    Ok((unit, cleanup_permit))
}

fn bind_devices(
    unit: AudioUnit,
    topology: MacVoiceProcessingTopology,
) -> Result<(), MacVoiceProcessingError> {
    set_unit_property(UnitPropertyRequest {
        unit,
        property: kAudioOutputUnitProperty_CurrentDevice,
        scope: kAudioUnitScope_Global,
        element: INPUT_ELEMENT,
        value: &topology.input_device_id,
        reason: MacVoiceProcessingFallbackReason::InputDeviceBinding,
    })?;
    set_unit_property(UnitPropertyRequest {
        unit,
        property: kAudioOutputUnitProperty_CurrentDevice,
        scope: kAudioUnitScope_Global,
        element: OUTPUT_ELEMENT,
        value: &topology.output_device_id,
        reason: MacVoiceProcessingFallbackReason::OutputDeviceBinding,
    })
}

fn configure_formats(
    unit: AudioUnit,
    format: MacVoiceProcessingFormat,
) -> Result<(), MacVoiceProcessingError> {
    let maximum_frames = VOICE_PROCESSING_CALLBACK_FRAMES_MAX as u32;
    set_unit_property(UnitPropertyRequest {
        unit,
        property: kAudioUnitProperty_MaximumFramesPerSlice,
        scope: kAudioUnitScope_Global,
        element: OUTPUT_ELEMENT,
        value: &maximum_frames,
        reason: MacVoiceProcessingFallbackReason::StreamFormat,
    })?;
    let stream_format = mono_float_format(format.rate_hz);
    set_unit_property(UnitPropertyRequest {
        unit,
        property: kAudioUnitProperty_StreamFormat,
        scope: kAudioUnitScope_Output,
        element: INPUT_ELEMENT,
        value: &stream_format,
        reason: MacVoiceProcessingFallbackReason::StreamFormat,
    })?;
    set_unit_property(UnitPropertyRequest {
        unit,
        property: kAudioUnitProperty_StreamFormat,
        scope: kAudioUnitScope_Input,
        element: OUTPUT_ELEMENT,
        value: &stream_format,
        reason: MacVoiceProcessingFallbackReason::StreamFormat,
    })
}

fn configure_processing(unit: AudioUnit, agc_enabled: bool) -> Result<(), MacVoiceProcessingError> {
    let bypass_voice_processing = 0u32;
    set_unit_property(UnitPropertyRequest {
        unit,
        property: kAUVoiceIOProperty_BypassVoiceProcessing,
        scope: kAudioUnitScope_Global,
        element: INPUT_ELEMENT,
        value: &bypass_voice_processing,
        reason: MacVoiceProcessingFallbackReason::ProcessingConfiguration,
    })?;
    let agc_enabled = u32::from(agc_enabled);
    set_unit_property(UnitPropertyRequest {
        unit,
        property: kAUVoiceIOProperty_VoiceProcessingEnableAGC,
        scope: kAudioUnitScope_Global,
        element: INPUT_ELEMENT,
        value: &agc_enabled,
        reason: MacVoiceProcessingFallbackReason::ProcessingConfiguration,
    })?;
    if let Some(ducking) = other_audio_ducking(macos_at_least(OTHER_AUDIO_DUCKING_MIN_MACOS_MAJOR))
    {
        let _ = set_unit_property(UnitPropertyRequest {
            unit,
            property: kAUVoiceIOProperty_OtherAudioDuckingConfiguration,
            scope: kAudioUnitScope_Global,
            element: GLOBAL_ELEMENT,
            value: &ducking,
            reason: MacVoiceProcessingFallbackReason::ProcessingConfiguration,
        });
    }
    Ok(())
}

fn macos_at_least(major: isize) -> bool {
    NSProcessInfo::processInfo().isOperatingSystemAtLeastVersion(NSOperatingSystemVersion {
        majorVersion: major,
        minorVersion: 0,
        patchVersion: 0,
    })
}

fn other_audio_ducking(supported: bool) -> Option<AUVoiceIOOtherAudioDuckingConfiguration> {
    supported.then_some(AUVoiceIOOtherAudioDuckingConfiguration {
        mEnableAdvancedDucking: 0,
        mDuckingLevel: AUVoiceIOOtherAudioDuckingLevel::Min,
    })
}

fn configure_callbacks(
    unit: AudioUnit,
    context: &mut CallbackContext,
) -> Result<(), MacVoiceProcessingError> {
    let refcon = context as *mut CallbackContext;
    let capture_callback = AURenderCallbackStruct {
        inputProc: Some(capture_input_callback),
        inputProcRefCon: refcon.cast(),
    };
    set_unit_property(UnitPropertyRequest {
        unit,
        property: kAudioOutputUnitProperty_SetInputCallback,
        scope: kAudioUnitScope_Global,
        element: INPUT_ELEMENT,
        value: &capture_callback,
        reason: MacVoiceProcessingFallbackReason::CallbackConfiguration,
    })?;
    let playout_callback = AURenderCallbackStruct {
        inputProc: Some(playout_render_callback),
        inputProcRefCon: refcon.cast(),
    };
    set_unit_property(UnitPropertyRequest {
        unit,
        property: kAudioUnitProperty_SetRenderCallback,
        scope: kAudioUnitScope_Input,
        element: OUTPUT_ELEMENT,
        value: &playout_callback,
        reason: MacVoiceProcessingFallbackReason::CallbackConfiguration,
    })
}

fn clear_callbacks(unit: AudioUnit) -> bool {
    let callback = AURenderCallbackStruct {
        inputProc: None,
        inputProcRefCon: null_mut(),
    };
    let capture_status = unsafe {
        AudioUnitSetProperty(
            unit,
            kAudioOutputUnitProperty_SetInputCallback,
            kAudioUnitScope_Global,
            INPUT_ELEMENT,
            (&callback as *const AURenderCallbackStruct).cast(),
            size_of::<AURenderCallbackStruct>() as u32,
        )
    };
    let playout_status = unsafe {
        AudioUnitSetProperty(
            unit,
            kAudioUnitProperty_SetRenderCallback,
            kAudioUnitScope_Input,
            OUTPUT_ELEMENT,
            (&callback as *const AURenderCallbackStruct).cast(),
            size_of::<AURenderCallbackStruct>() as u32,
        )
    };
    capture_status == 0 && playout_status == 0
}

fn mono_float_format(rate_hz: u32) -> AudioStreamBasicDescription {
    AudioStreamBasicDescription {
        mSampleRate: f64::from(rate_hz),
        mFormatID: kAudioFormatLinearPCM,
        mFormatFlags: kAudioFormatFlagIsFloat
            | kAudioFormatFlagsNativeEndian
            | kAudioFormatFlagIsPacked,
        mBytesPerPacket: size_of::<f32>() as u32,
        mFramesPerPacket: 1,
        mBytesPerFrame: size_of::<f32>() as u32,
        mChannelsPerFrame: 1,
        mBitsPerChannel: 32,
        mReserved: 0,
    }
}

struct UnitPropertyRequest<'a, T> {
    unit: AudioUnit,
    property: u32,
    scope: u32,
    element: u32,
    value: &'a T,
    reason: MacVoiceProcessingFallbackReason,
}

fn set_unit_property<T>(
    request: UnitPropertyRequest<'_, T>,
) -> Result<(), MacVoiceProcessingError> {
    let UnitPropertyRequest {
        unit,
        property,
        scope,
        element,
        value,
        reason,
    } = request;
    let status = unsafe {
        AudioUnitSetProperty(
            unit,
            property,
            scope,
            element,
            (value as *const T).cast(),
            size_of::<T>() as u32,
        )
    };
    status_result(status, reason)
}

fn status_result(
    status: i32,
    reason: MacVoiceProcessingFallbackReason,
) -> Result<(), MacVoiceProcessingError> {
    if status == 0 {
        return Ok(());
    }
    if status == kAUVoiceIOErr_UnexpectedNumberOfInputChannels {
        return Err(MacVoiceProcessingError::status(
            MacVoiceProcessingFallbackReason::UnexpectedInputChannels,
            status,
        ));
    }
    Err(MacVoiceProcessingError::status(reason, status))
}

unsafe extern "C-unwind" fn capture_input_callback(
    refcon: NonNull<c_void>,
    action_flags: NonNull<AudioUnitRenderActionFlags>,
    timestamp: NonNull<AudioTimeStamp>,
    bus_number: u32,
    frames: u32,
    _data: *mut AudioBufferList,
) -> i32 {
    let context = unsafe { refcon.cast::<CallbackContext>().as_ref() };
    if bus_number != INPUT_ELEMENT {
        return capture_failure(context, PARAM_ERROR);
    }
    let result = catch_unwind(AssertUnwindSafe(|| unsafe {
        capture_input(context, action_flags, timestamp, frames)
    }));
    match result {
        Ok(status) => status,
        Err(_) => capture_failure(context, PARAM_ERROR),
    }
}

fn capture_failure(context: &CallbackContext, status: i32) -> i32 {
    context.capture_device_lost.store(true, Ordering::Release);
    status
}

unsafe fn capture_input(
    context: &CallbackContext,
    action_flags: NonNull<AudioUnitRenderActionFlags>,
    timestamp: NonNull<AudioTimeStamp>,
    frames: u32,
) -> i32 {
    let frames = frames as usize;
    let scratch = unsafe { &mut **context.capture_scratch.get() };
    if frames == 0 || frames > scratch.len() {
        return capture_failure(context, PARAM_ERROR);
    }
    let bytes = frames
        .checked_mul(size_of::<f32>())
        .and_then(|value| u32::try_from(value).ok())
        .expect("bounded capture callback byte count fits u32");
    let mut buffer_list = AudioBufferList {
        mNumberBuffers: 1,
        mBuffers: [AudioBuffer {
            mNumberChannels: 1,
            mDataByteSize: bytes,
            mData: scratch.as_mut_ptr().cast(),
        }],
    };
    let status = unsafe {
        AudioUnitRender(
            context.unit,
            action_flags.as_ptr(),
            timestamp,
            INPUT_ELEMENT,
            frames as u32,
            NonNull::from(&mut buffer_list),
        )
    };
    if status != 0 {
        return capture_failure(context, status);
    }
    let rendered = &buffer_list.mBuffers[0];
    if buffer_list.mNumberBuffers != 1
        || rendered.mNumberChannels != 1
        || rendered.mData != scratch.as_mut_ptr().cast()
        || rendered.mDataByteSize != bytes
    {
        return capture_failure(context, PARAM_ERROR);
    }
    let capture_pts_us = unsafe { timestamp_to_microseconds(timestamp) };
    let processor = unsafe { &mut *context.capture.get() };
    processor.process_f32_at(&scratch[..frames], capture_pts_us);
    0
}

unsafe extern "C-unwind" fn playout_render_callback(
    refcon: NonNull<c_void>,
    action_flags: NonNull<AudioUnitRenderActionFlags>,
    timestamp: NonNull<AudioTimeStamp>,
    bus_number: u32,
    frames: u32,
    data: *mut AudioBufferList,
) -> i32 {
    let context = unsafe { refcon.cast::<CallbackContext>().as_ref() };
    if bus_number != OUTPUT_ELEMENT {
        return unsafe { playout_failure(context, action_flags, frames, data) };
    }
    let result = catch_unwind(AssertUnwindSafe(|| unsafe {
        render_playout(context, action_flags, timestamp, frames, data)
    }));
    match result {
        Ok(status) => status,
        Err(_) => unsafe { playout_failure(context, action_flags, frames, data) },
    }
}

unsafe fn playout_failure(
    context: &CallbackContext,
    action_flags: NonNull<AudioUnitRenderActionFlags>,
    frames: u32,
    data: *mut AudioBufferList,
) -> i32 {
    context.playout_device_lifecycle.mark_lost();
    unsafe {
        (*action_flags.as_ptr())
            .insert(AudioUnitRenderActionFlags::UnitRenderAction_OutputIsSilence);
        silence_playout(frames, data);
    }
    PARAM_ERROR
}

unsafe fn render_playout(
    context: &CallbackContext,
    action_flags: NonNull<AudioUnitRenderActionFlags>,
    timestamp: NonNull<AudioTimeStamp>,
    frames: u32,
    data: *mut AudioBufferList,
) -> i32 {
    if frames == 0 || frames as usize > VOICE_PROCESSING_CALLBACK_FRAMES_MAX || data.is_null() {
        return unsafe { playout_failure(context, action_flags, frames, data) };
    }
    let list = unsafe { &mut *data };
    if list.mNumberBuffers != 1 {
        return unsafe { playout_failure(context, action_flags, frames, data) };
    }
    let buffer = &mut list.mBuffers[0];
    let required_bytes = (frames as usize)
        .checked_mul(size_of::<f32>())
        .expect("bounded playout callback byte count fits usize");
    if buffer.mNumberChannels != 1
        || buffer.mData.is_null()
        || (buffer.mDataByteSize as usize) < required_bytes
    {
        return unsafe { playout_failure(context, action_flags, frames, data) };
    }
    let out = unsafe { slice::from_raw_parts_mut(buffer.mData.cast::<f32>(), frames as usize) };
    let callback = unsafe { &mut *context.playout.get() };
    let timing = unsafe { playout_callback_timing(timestamp) };
    callback.fill_f32(out, timing);
    buffer.mDataByteSize = required_bytes as u32;
    0
}

unsafe fn playout_callback_timing(
    timestamp: NonNull<AudioTimeStamp>,
) -> Option<OutputCallbackTiming> {
    let timestamp = unsafe { timestamp.as_ref() };
    if !timestamp
        .mFlags
        .contains(AudioTimeStampFlags::HostTimeValid)
        || timestamp.mHostTime == 0
    {
        return None;
    }
    let callback_host_time = unsafe { AudioGetCurrentHostTime() };
    if callback_host_time == 0 {
        return None;
    }
    let playback_ns = unsafe { AudioConvertHostTimeToNanos(timestamp.mHostTime) };
    let callback_ns = unsafe { AudioConvertHostTimeToNanos(callback_host_time) };
    OutputCallbackTiming::from_device_timestamps(playback_ns, callback_ns)
}

unsafe fn silence_playout(frames: u32, data: *mut AudioBufferList) {
    if data.is_null() {
        return;
    }
    let list = unsafe { &mut *data };
    if list.mNumberBuffers == 0 {
        return;
    }
    let buffer = &mut list.mBuffers[0];
    if buffer.mData.is_null() {
        return;
    }
    let available = buffer.mDataByteSize as usize / size_of::<f32>();
    let samples = available.min(frames as usize);
    let out = unsafe { slice::from_raw_parts_mut(buffer.mData.cast::<f32>(), samples) };
    out.fill(0.0);
}

unsafe fn timestamp_to_microseconds(timestamp: NonNull<AudioTimeStamp>) -> u64 {
    let timestamp = unsafe { timestamp.as_ref() };
    let host_time = if timestamp
        .mFlags
        .contains(AudioTimeStampFlags::HostTimeValid)
    {
        timestamp.mHostTime
    } else {
        unsafe { AudioGetCurrentHostTime() }
    };
    unsafe { AudioConvertHostTimeToNanos(host_time) / 1_000 }
}

fn current_host_time_us() -> u64 {
    unsafe { AudioConvertHostTimeToNanos(AudioGetCurrentHostTime()) / 1_000 }
}

fn device_change_marks_loss(
    state: &DeviceListenerState,
    device_id: AudioObjectID,
    selector: u32,
) -> bool {
    if selector == kAudioDevicePropertyDeviceIsAlive {
        return read_device_property::<u32>(
            device_id,
            kAudioDevicePropertyDeviceIsAlive,
            MacVoiceProcessingFallbackReason::DeviceListener,
        )
        .ok()
        .is_none_or(|alive| alive == 0);
    }
    if selector == kAudioDevicePropertyNominalSampleRate {
        return state.rates.notice_marks_loss(
            device_id == state.input_device_id,
            device_sample_rate(device_id).ok(),
            current_host_time_us(),
        );
    }
    true
}

unsafe extern "C-unwind" fn device_property_changed(
    device_id: AudioObjectID,
    address_count: u32,
    addresses: NonNull<AudioObjectPropertyAddress>,
    client_data: *mut c_void,
) -> i32 {
    if client_data.is_null() {
        return PARAM_ERROR;
    }
    let state = unsafe { &*client_data.cast::<DeviceListenerState>() };
    let addresses =
        unsafe { std::slice::from_raw_parts(addresses.as_ptr(), address_count as usize) };
    let lost = addresses.is_empty()
        || addresses
            .iter()
            .any(|address| device_change_marks_loss(state, device_id, address.mSelector));
    if !lost {
        return 0;
    }
    if device_id == state.input_device_id {
        state.capture_device_lost.store(true, Ordering::Release);
    }
    if device_id == state.output_device_id {
        state.playout_device_lifecycle.mark_lost();
    }
    0
}
