// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::{Mutex, PoisonError};

use windows::Win32::Graphics::Dxgi::IDXGIDevice;
use windows::Win32::System::Com::CoIncrementMTAUsage;
use windows::Win32::System::WinRT::{RO_INIT_MULTITHREADED, RoInitialize, RoUninitialize};

pub(super) const DXGI_GPU_THREAD_PRIORITY_MAX: i32 = 7;

static PROCESS_MTA_HELD: Mutex<bool> = Mutex::new(false);

fn hold_process_mta() -> Result<(), String> {
    let mut held = PROCESS_MTA_HELD
        .lock()
        .unwrap_or_else(PoisonError::into_inner);
    if *held {
        return Ok(());
    }
    unsafe { CoIncrementMTAUsage() }
        .map_err(|error| format!("CoIncrementMTAUsage for WGC failed: {error}"))?;
    *held = true;
    Ok(())
}

pub(super) struct WinRtApartment;

impl WinRtApartment {
    pub(super) fn initialize() -> Result<Self, String> {
        hold_process_mta()?;
        unsafe { RoInitialize(RO_INIT_MULTITHREADED) }
            .map_err(|error| format!("RoInitialize(MTA) for WGC failed: {error}"))?;
        Ok(Self)
    }
}

impl Drop for WinRtApartment {
    fn drop(&mut self) {
        unsafe { RoUninitialize() };
    }
}

pub(super) fn raise_gpu_thread_priority(device: &IDXGIDevice) -> Result<(), String> {
    unsafe { device.SetGPUThreadPriority(DXGI_GPU_THREAD_PRIORITY_MAX) }
        .map_err(|error| format!("IDXGIDevice.SetGPUThreadPriority failed: {error}"))
}
