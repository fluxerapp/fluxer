// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::c_void;
use std::ptr;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use windows::Win32::Foundation::{
    CloseHandle, E_POINTER, E_UNEXPECTED, HANDLE, WAIT_FAILED, WAIT_OBJECT_0, WAIT_TIMEOUT,
};
use windows::Win32::Media::Audio::{
    AUDIO_EFFECT, AUDIO_EFFECT_STATE_ON, ActivateAudioInterfaceAsync,
    IActivateAudioInterfaceAsyncOperation, IActivateAudioInterfaceCompletionHandler,
    IActivateAudioInterfaceCompletionHandler_Impl, IAudioEffectsManager,
};
use windows::Win32::Media::KernelStreaming::{
    AUDIO_EFFECT_TYPE_ACOUSTIC_ECHO_CANCELLATION, AUDIO_EFFECT_TYPE_AUTOMATIC_GAIN_CONTROL,
    AUDIO_EFFECT_TYPE_DEEP_NOISE_SUPPRESSION, AUDIO_EFFECT_TYPE_NOISE_SUPPRESSION,
};
use windows::Win32::System::Com::{CoTaskMemFree, IAgileObject, IAgileObject_Impl};
use windows::Win32::System::Threading::{CreateEventW, SetEvent, WaitForMultipleObjects};
use windows::core::{Interface, PCWSTR, implement};

use crate::audio::io::capture::{CaptureEffectsProbeError, CaptureOsEffects};

pub(crate) const EFFECT_ACTIVATION_TIMEOUT: Duration = Duration::from_millis(1_500);
const EFFECT_COUNT_MAX: u32 = 64;

const _: () = assert!(EFFECT_ACTIVATION_TIMEOUT.as_millis() > 0);
const _: () = assert!(EFFECT_ACTIVATION_TIMEOUT.as_millis() <= u32::MAX as u128);
const _: () = assert!(EFFECT_COUNT_MAX > 0);

struct OwnedHandle(HANDLE);

impl OwnedHandle {
    fn new(handle: HANDLE) -> Result<Self, CaptureEffectsProbeError> {
        if handle.is_invalid() {
            return Err(CaptureEffectsProbeError::CreateCompletionEvent(0));
        }
        Ok(Self(handle))
    }

    fn raw(&self) -> HANDLE {
        self.0
    }
}

impl Drop for OwnedHandle {
    fn drop(&mut self) {
        if !self.0.is_invalid()
            && let Err(error) = unsafe { CloseHandle(self.0) }
        {
            eprintln!("audio-io: capture effect event close failed: {error}");
        }
    }
}

unsafe impl Send for OwnedHandle {}
unsafe impl Sync for OwnedHandle {}

struct CompletionShared {
    done_event: Arc<OwnedHandle>,
    result: Mutex<Option<Result<IAudioEffectsManager, i32>>>,
}

unsafe impl Send for CompletionShared {}
unsafe impl Sync for CompletionShared {}

#[implement(IActivateAudioInterfaceCompletionHandler, IAgileObject)]
struct EffectsCompletionHandler {
    shared: Arc<CompletionShared>,
}

impl IAgileObject_Impl for EffectsCompletionHandler_Impl {}

impl IActivateAudioInterfaceCompletionHandler_Impl for EffectsCompletionHandler_Impl {
    fn ActivateCompleted(
        &self,
        operation: windows::core::Ref<IActivateAudioInterfaceAsyncOperation>,
    ) -> windows::core::Result<()> {
        let outcome = unsafe {
            let Some(operation) = operation.as_ref() else {
                return self.complete(Err(E_POINTER.0));
            };
            let mut activation_result = windows::core::HRESULT(0);
            let mut unknown = None;
            match operation.GetActivateResult(&mut activation_result, &mut unknown) {
                Err(error) => Err(error.code().0),
                Ok(()) if activation_result.0 < 0 => Err(activation_result.0),
                Ok(()) => match unknown {
                    Some(unknown) => unknown
                        .cast::<IAudioEffectsManager>()
                        .map_err(|error| error.code().0),
                    None => Err(E_UNEXPECTED.0),
                },
            }
        };
        self.complete(outcome)
    }
}

impl EffectsCompletionHandler {
    fn complete(&self, outcome: Result<IAudioEffectsManager, i32>) -> windows::core::Result<()> {
        let mut result = self
            .shared
            .result
            .lock()
            .expect("capture effect activation mutex poisoned");
        if result.is_some() {
            return E_UNEXPECTED.ok();
        }
        *result = Some(outcome);
        drop(result);
        unsafe { SetEvent(self.shared.done_event.raw())? };
        Ok(())
    }
}

struct EffectsBuffer(*mut AUDIO_EFFECT);

impl Drop for EffectsBuffer {
    fn drop(&mut self) {
        if !self.0.is_null() {
            unsafe {
                CoTaskMemFree(Some(self.0.cast::<c_void>()));
            }
        }
    }
}

pub(crate) fn probe(
    endpoint_id: PCWSTR,
    cancel_event: HANDLE,
) -> Result<CaptureOsEffects, CaptureEffectsProbeError> {
    let manager = activate_manager(endpoint_id, cancel_event)?;
    active_effects(&manager)
}

fn activate_manager(
    endpoint_id: PCWSTR,
    cancel_event: HANDLE,
) -> Result<IAudioEffectsManager, CaptureEffectsProbeError> {
    let done_event = unsafe { CreateEventW(None, true, false, PCWSTR::null()) }
        .map_err(|error| CaptureEffectsProbeError::CreateCompletionEvent(error.code().0))?;
    let done_event = Arc::new(OwnedHandle::new(done_event)?);
    let shared = Arc::new(CompletionShared {
        done_event: Arc::clone(&done_event),
        result: Mutex::new(None),
    });
    let handler: IActivateAudioInterfaceCompletionHandler = EffectsCompletionHandler {
        shared: Arc::clone(&shared),
    }
    .into();
    let operation = unsafe {
        ActivateAudioInterfaceAsync(endpoint_id, &IAudioEffectsManager::IID, None, &handler)
    }
    .map_err(|error| CaptureEffectsProbeError::Activation(error.code().0))?;
    let wait = unsafe {
        WaitForMultipleObjects(
            &[done_event.raw(), cancel_event],
            false,
            u32::try_from(EFFECT_ACTIVATION_TIMEOUT.as_millis())
                .expect("capture effect activation timeout fits in uint32 milliseconds"),
        )
    };
    drop(operation);
    if wait == WAIT_TIMEOUT {
        if shared
            .result
            .lock()
            .expect("capture effect activation mutex poisoned")
            .is_some()
        {
            return Err(CaptureEffectsProbeError::ActivationSignal);
        }
        return Err(CaptureEffectsProbeError::ActivationTimeout);
    }
    if wait == WAIT_FAILED {
        return Err(CaptureEffectsProbeError::ActivationWaitFailed(
            windows::core::Error::from_thread().code().0,
        ));
    }
    if wait == WAIT_OBJECT_0 {
        return shared
            .result
            .lock()
            .expect("capture effect activation mutex poisoned")
            .take()
            .ok_or(CaptureEffectsProbeError::ActivationCompletion(0))?
            .map_err(CaptureEffectsProbeError::ActivationCompletion);
    }
    if wait.0 == WAIT_OBJECT_0.0 + 1 {
        return Err(CaptureEffectsProbeError::ActivationCancelled);
    }
    Err(CaptureEffectsProbeError::ActivationWaitResult(wait.0))
}

fn active_effects(
    manager: &IAudioEffectsManager,
) -> Result<CaptureOsEffects, CaptureEffectsProbeError> {
    let mut effects_ptr = ptr::null_mut();
    let mut effect_count = 0;
    unsafe {
        manager
            .GetAudioEffects(&mut effects_ptr, &mut effect_count)
            .map_err(|error| CaptureEffectsProbeError::EffectQuery(error.code().0))?;
    }
    let effects_buffer = EffectsBuffer(effects_ptr);
    if effect_count > EFFECT_COUNT_MAX {
        return Err(CaptureEffectsProbeError::EffectCountExceeded(effect_count));
    }
    if effect_count > 0 && effects_buffer.0.is_null() {
        return Err(CaptureEffectsProbeError::EffectBufferMissing);
    }
    let effects = if effect_count == 0 {
        &[][..]
    } else {
        unsafe { std::slice::from_raw_parts(effects_buffer.0, effect_count as usize) }
    };
    let mut active = CaptureOsEffects::default();
    for effect in effects
        .iter()
        .filter(|effect| effect.state == AUDIO_EFFECT_STATE_ON)
    {
        match effect.id {
            AUDIO_EFFECT_TYPE_ACOUSTIC_ECHO_CANCELLATION => {
                active.acoustic_echo_cancellation = true;
            }
            AUDIO_EFFECT_TYPE_NOISE_SUPPRESSION => {
                active.noise_suppression = true;
            }
            AUDIO_EFFECT_TYPE_AUTOMATIC_GAIN_CONTROL => {
                active.automatic_gain_control = true;
            }
            AUDIO_EFFECT_TYPE_DEEP_NOISE_SUPPRESSION => {
                active.deep_noise_suppression = true;
            }
            _ => {}
        }
    }
    Ok(active)
}
