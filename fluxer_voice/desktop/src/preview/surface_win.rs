// SPDX-License-Identifier: AGPL-3.0-or-later

use std::os::windows::io::{AsRawHandle, FromRawHandle, OwnedHandle};

use windows::Win32::Foundation::{
    DUPLICATE_CLOSE_SOURCE, DUPLICATE_SAME_ACCESS, DuplicateHandle, HANDLE,
};
use windows::Win32::System::Threading::{GetCurrentProcess, OpenProcess, PROCESS_DUP_HANDLE};

use super::surface::{PREVIEW_SURFACE_SLOTS_MAX, SurfaceError};

pub struct SurfaceChannel {
    target: OwnedHandle,
}

unsafe impl Send for SurfaceChannel {}

fn handle_value(value: i64) -> Result<isize, SurfaceError> {
    isize::try_from(value)
        .ok()
        .filter(|raw| *raw != 0 && *raw != -1)
        .ok_or_else(|| SurfaceError::Export(value.to_string()))
}

pub fn discard(value: i64) -> Result<(), SurfaceError> {
    let raw = handle_value(value)?;
    drop(unsafe { OwnedHandle::from_raw_handle(raw as *mut _) });
    Ok(())
}

pub fn endpoint_process_id(endpoint: &str) -> Result<u32, SurfaceError> {
    endpoint
        .parse::<u32>()
        .ok()
        .filter(|pid| *pid != 0)
        .ok_or_else(|| SurfaceError::Endpoint(endpoint.to_owned()))
}

impl SurfaceChannel {
    pub fn connect(endpoint: &str) -> Result<Self, SurfaceError> {
        let pid = endpoint_process_id(endpoint)?;
        let process = unsafe { OpenProcess(PROCESS_DUP_HANDLE, false, pid) }
            .map_err(|error| SurfaceError::Channel(format!("OpenProcess: {error}")))?;
        Ok(Self {
            target: unsafe { OwnedHandle::from_raw_handle(process.0) },
        })
    }

    pub fn send(&mut self, shared: &OwnedHandle) -> Result<i64, SurfaceError> {
        let mut duplicated = HANDLE::default();
        unsafe {
            DuplicateHandle(
                GetCurrentProcess(),
                HANDLE(shared.as_raw_handle()),
                HANDLE(self.target.as_raw_handle()),
                &mut duplicated,
                0,
                false,
                DUPLICATE_SAME_ACCESS,
            )
        }
        .map_err(|error| SurfaceError::Export(format!("DuplicateHandle: {error}")))?;
        if duplicated.is_invalid() {
            return Err(SurfaceError::Export(
                "DuplicateHandle returned no handle".to_owned(),
            ));
        }
        Ok(duplicated.0 as isize as i64)
    }

    pub fn discard(&mut self, value: i64) -> Result<(), SurfaceError> {
        let raw = handle_value(value)?;
        unsafe {
            DuplicateHandle(
                HANDLE(self.target.as_raw_handle()),
                HANDLE(raw as *mut _),
                HANDLE::default(),
                std::ptr::null_mut(),
                0,
                false,
                DUPLICATE_CLOSE_SOURCE,
            )
        }
        .map_err(|error| SurfaceError::Export(format!("DuplicateHandle close: {error}")))
    }
}

pub struct SurfaceReceiver {
    taken: Vec<(u32, OwnedHandle)>,
}

impl Default for SurfaceReceiver {
    fn default() -> Self {
        Self {
            taken: Vec::with_capacity(PREVIEW_SURFACE_SLOTS_MAX),
        }
    }
}

impl SurfaceReceiver {
    #[must_use]
    pub fn endpoint() -> String {
        std::process::id().to_string()
    }

    pub fn adopt(&mut self, slot: u32, value: i64) -> Result<isize, SurfaceError> {
        let raw = handle_value(value)?;
        self.release(slot);
        if self.taken.len() == PREVIEW_SURFACE_SLOTS_MAX {
            self.taken.remove(0);
        }
        self.taken
            .push((slot, unsafe { OwnedHandle::from_raw_handle(raw as *mut _) }));
        Ok(raw)
    }

    pub fn release(&mut self, slot: u32) {
        self.taken.retain(|(taken, _)| *taken != slot);
    }

    #[must_use]
    pub fn held(&self) -> usize {
        self.taken.len()
    }
}
