// SPDX-License-Identifier: AGPL-3.0-or-later

use core::ffi::c_void;
use core::marker::PhantomData;
use core::mem::size_of;
use std::rc::Rc;

use windows::Win32::Foundation::HANDLE;
use windows::Win32::System::Threading::{
    GetCurrentThread, SetThreadInformation, THREAD_POWER_THROTTLING_CURRENT_VERSION,
    THREAD_POWER_THROTTLING_EXECUTION_SPEED, THREAD_POWER_THROTTLING_STATE, ThreadPowerThrottling,
};

use crate::rt::RtError;

pub struct PowerThrottlingGuard {
    handle: HANDLE,
    not_send: PhantomData<Rc<()>>,
}

impl PowerThrottlingGuard {
    pub fn disable_current_thread() -> Result<Self, RtError> {
        let handle = unsafe { GetCurrentThread() };
        if handle.is_invalid() {
            return Err(RtError::PlatformDenied(0));
        }
        set_power_throttling_state(handle, THREAD_POWER_THROTTLING_EXECUTION_SPEED, 0)?;
        Ok(Self {
            handle,
            not_send: PhantomData,
        })
    }
}

impl Drop for PowerThrottlingGuard {
    fn drop(&mut self) {
        if let Err(error) = set_power_throttling_state(self.handle, 0, 0) {
            eprintln!("fluxer-rt-thread: failed to restore Windows power throttling: {error}");
        }
    }
}

fn set_power_throttling_state(
    handle: HANDLE,
    control_mask: u32,
    state_mask: u32,
) -> Result<(), RtError> {
    let state = THREAD_POWER_THROTTLING_STATE {
        Version: THREAD_POWER_THROTTLING_CURRENT_VERSION,
        ControlMask: control_mask,
        StateMask: state_mask,
    };
    unsafe {
        SetThreadInformation(
            handle,
            ThreadPowerThrottling,
            (&state as *const THREAD_POWER_THROTTLING_STATE).cast::<c_void>(),
            size_of::<THREAD_POWER_THROTTLING_STATE>() as u32,
        )
    }
    .map_err(|error| RtError::PlatformDenied(error.code().0))
}
