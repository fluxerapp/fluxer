// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::capture::source_id::{DesktopSourceId, ScreenIdentity};
use crate::capture::stall::{ForegroundMode, ForegroundProbe};
use crate::capture::window_match::{WindowCandidate, WindowIdentity, pick_replacement};
use std::ffi::c_void;
use windows::Win32::Foundation::{HWND, LPARAM, RECT};
use windows::Win32::Graphics::Dwm::{DWMWA_CLOAKED, DwmGetWindowAttribute};
use windows::Win32::Graphics::Dxgi::{
    CreateDXGIFactory1, DXGI_ADAPTER_FLAG_SOFTWARE, DXGI_ERROR_NOT_FOUND, IDXGIFactory1,
};
use windows::Win32::Graphics::Gdi::{
    EnumDisplayMonitors, HDC, HMONITOR, MONITOR_DEFAULTTONULL, MonitorFromWindow,
};
use windows::Win32::UI::Shell::{
    QUNS_BUSY, QUNS_PRESENTATION_MODE, QUNS_RUNNING_D3D_FULL_SCREEN, SHQueryUserNotificationState,
};
use windows::Win32::UI::WindowsAndMessaging::{
    EnumWindows, GetClassNameW, GetForegroundWindow, GetShellWindow, GetWindowPlacement,
    GetWindowThreadProcessId, IsIconic, IsWindow, IsWindowVisible, WINDOWPLACEMENT,
};
use windows::core::BOOL;

const ADAPTER_LIMIT: u32 = 16;
const OUTPUT_LIMIT: u32 = 16;
const MONITOR_LIMIT: usize = 16;
const CLASS_NAME_CAPACITY: usize = 256;
const CANDIDATE_LIMIT: usize = 64;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum WindowState {
    Normal,
    Minimized,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct ResolvedTarget {
    pub target: WgcTarget,
    pub window_state: WindowState,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum WgcTarget {
    Monitor(isize),
    Window(isize),
}

impl WgcTarget {
    pub(super) fn is_window(self) -> bool {
        matches!(self, Self::Window(_))
    }
}

pub(super) fn resolve(source_id: &str) -> Result<ResolvedTarget, String> {
    let monitor = |target| ResolvedTarget {
        target,
        window_state: WindowState::Normal,
    };
    match DesktopSourceId::parse(source_id).map_err(|error| error.to_string())? {
        DesktopSourceId::Window(raw) => resolve_window(raw),
        DesktopSourceId::Screen(ScreenIdentity::NativeHandle(raw)) => {
            resolve_monitor_handle(raw).map(monitor)
        }
        DesktopSourceId::Screen(ScreenIdentity::Ordinal(ordinal)) => {
            resolve_monitor_ordinal(ordinal).map(monitor)
        }
    }
}

fn resolve_window(raw: u64) -> Result<ResolvedTarget, String> {
    let raw =
        isize::try_from(raw).map_err(|_| format!("window handle {raw:#x} is out of range"))?;
    let window = HWND(raw as *mut c_void);
    if !unsafe { IsWindow(Some(window)) }.as_bool() {
        return Err(format!("window {raw:#x} no longer exists"));
    }
    let window_state = if window_minimized(raw) {
        WindowState::Minimized
    } else {
        WindowState::Normal
    };
    Ok(ResolvedTarget {
        target: WgcTarget::Window(raw),
        window_state,
    })
}

pub(super) fn window_minimized(raw: isize) -> bool {
    unsafe { IsIconic(HWND(raw as *mut c_void)) }.as_bool()
}

pub(super) fn window_restored_size(raw: isize) -> Option<(i32, i32)> {
    let mut placement = WINDOWPLACEMENT {
        length: size_of::<WINDOWPLACEMENT>() as u32,
        ..Default::default()
    };
    unsafe { GetWindowPlacement(HWND(raw as *mut c_void), &mut placement) }.ok()?;
    let rect = placement.rcNormalPosition;
    Some((rect.right - rect.left, rect.bottom - rect.top))
}

fn window_class_name(window: HWND) -> Option<String> {
    let mut buffer = [0u16; CLASS_NAME_CAPACITY];
    let length = unsafe { GetClassNameW(window, &mut buffer) };
    let length = usize::try_from(length).ok().filter(|length| *length > 0)?;
    Some(String::from_utf16_lossy(
        &buffer[..length.min(CLASS_NAME_CAPACITY)],
    ))
}

fn window_process_id(window: HWND) -> u32 {
    let mut process_id = 0u32;
    unsafe { GetWindowThreadProcessId(window, Some(&mut process_id as *mut u32)) };
    process_id
}

fn window_cloaked(window: HWND) -> bool {
    let mut cloaked = 0u32;
    let queried = unsafe {
        DwmGetWindowAttribute(
            window,
            DWMWA_CLOAKED,
            (&mut cloaked as *mut u32).cast(),
            size_of::<u32>() as u32,
        )
    };
    queried.is_ok() && cloaked != 0
}

pub(super) fn window_identity(raw: isize) -> Result<WindowIdentity, String> {
    let window = HWND(raw as *mut c_void);
    let process_id = window_process_id(window);
    if process_id == 0 {
        return Err(format!("window {raw:#x} has no owning process"));
    }
    let class_name =
        window_class_name(window).ok_or_else(|| format!("window {raw:#x} has no class name"))?;
    Ok(WindowIdentity {
        process_id,
        class_name,
    })
}

pub(super) fn find_replacement_window(identity: &WindowIdentity, previous: isize) -> Option<isize> {
    struct Search<'a> {
        identity: &'a WindowIdentity,
        candidates: Vec<WindowCandidate>,
    }

    unsafe extern "system" fn collect(window: HWND, param: LPARAM) -> BOOL {
        let search = unsafe { &mut *(param.0 as *mut Search<'_>) };
        if search.candidates.len() == CANDIDATE_LIMIT {
            return BOOL(0);
        }
        if window_process_id(window) != search.identity.process_id {
            return BOOL(1);
        }
        let Some(class_name) = window_class_name(window) else {
            return BOOL(1);
        };
        if class_name != search.identity.class_name {
            return BOOL(1);
        }
        search.candidates.push(WindowCandidate {
            handle: window.0 as isize,
            process_id: search.identity.process_id,
            class_name,
            visible: unsafe { IsWindowVisible(window) }.as_bool(),
            cloaked: window_cloaked(window),
            minimized: unsafe { IsIconic(window) }.as_bool(),
        });
        BOOL(1)
    }

    let mut search = Search {
        identity,
        candidates: Vec::with_capacity(CANDIDATE_LIMIT),
    };
    let _ = unsafe {
        EnumWindows(
            Some(collect),
            LPARAM(&mut search as *mut Search<'_> as isize),
        )
    };
    pick_replacement(identity, previous, &search.candidates)
}

pub(super) fn foreground_probe(monitor: HMONITOR) -> ForegroundProbe {
    let foreground = unsafe { GetForegroundWindow() };
    let on_target_monitor = !foreground.is_invalid()
        && foreground != unsafe { GetShellWindow() }
        && unsafe { MonitorFromWindow(foreground, MONITOR_DEFAULTTONULL) } == monitor;
    let mode = match unsafe { SHQueryUserNotificationState() } {
        Ok(QUNS_RUNNING_D3D_FULL_SCREEN) => ForegroundMode::D3dFullScreen,
        Ok(QUNS_PRESENTATION_MODE) => ForegroundMode::Presentation,
        Ok(QUNS_BUSY) => ForegroundMode::FullScreen,
        _ => ForegroundMode::Windowed,
    };
    ForegroundProbe {
        mode,
        on_target_monitor,
    }
}

fn resolve_monitor_handle(raw: u64) -> Result<WgcTarget, String> {
    let raw =
        isize::try_from(raw).map_err(|_| format!("monitor handle {raw:#x} is out of range"))?;
    let active = enumerate_monitors()?;
    if !active.iter().any(|monitor| monitor.0 as isize == raw) {
        return Err(format!("monitor {raw:#x} is no longer active"));
    }
    Ok(WgcTarget::Monitor(raw))
}

fn resolve_monitor_ordinal(ordinal: u64) -> Result<WgcTarget, String> {
    let factory = unsafe { CreateDXGIFactory1::<IDXGIFactory1>() }
        .map_err(|error| format!("CreateDXGIFactory1 for screen source mapping: {error}"))?;
    let mut attached = 0u64;
    for adapter_index in 0..ADAPTER_LIMIT {
        let adapter = match unsafe { factory.EnumAdapters1(adapter_index) } {
            Ok(adapter) => adapter,
            Err(error) if error.code() == DXGI_ERROR_NOT_FOUND => break,
            Err(error) => {
                return Err(format!(
                    "adapter enumeration failed at index {adapter_index}: {error}"
                ));
            }
        };
        let adapter_desc = unsafe { adapter.GetDesc1() }
            .map_err(|error| format!("adapter description failed: {error}"))?;
        if adapter_desc.Flags & DXGI_ADAPTER_FLAG_SOFTWARE.0 as u32 != 0 {
            continue;
        }
        for output_index in 0..OUTPUT_LIMIT {
            let output = match unsafe { adapter.EnumOutputs(output_index) } {
                Ok(output) => output,
                Err(error) if error.code() == DXGI_ERROR_NOT_FOUND => break,
                Err(error) => {
                    return Err(format!(
                        "output enumeration failed at index {output_index}: {error}"
                    ));
                }
            };
            let desc = unsafe { output.GetDesc() }
                .map_err(|error| format!("output description failed: {error}"))?;
            if !desc.AttachedToDesktop.as_bool() {
                continue;
            }
            if attached == ordinal {
                if desc.Monitor.is_invalid() {
                    return Err(format!("screen {ordinal} has no monitor handle"));
                }
                return Ok(WgcTarget::Monitor(desc.Monitor.0 as isize));
            }
            attached += 1;
        }
    }
    Err(format!(
        "screen {ordinal} is out of range, {attached} attached output(s) found"
    ))
}

fn enumerate_monitors() -> Result<Vec<HMONITOR>, String> {
    struct Enumeration {
        monitors: Vec<HMONITOR>,
        overflow: bool,
    }

    unsafe extern "system" fn collect(
        monitor: HMONITOR,
        _: HDC,
        _: *mut RECT,
        param: LPARAM,
    ) -> BOOL {
        let enumeration = unsafe { &mut *(param.0 as *mut Enumeration) };
        if enumeration.monitors.len() == MONITOR_LIMIT {
            enumeration.overflow = true;
            return BOOL(0);
        }
        enumeration.monitors.push(monitor);
        BOOL(1)
    }

    let mut enumeration = Enumeration {
        monitors: Vec::with_capacity(MONITOR_LIMIT),
        overflow: false,
    };
    let completed = unsafe {
        EnumDisplayMonitors(
            None,
            None,
            Some(collect),
            LPARAM(&mut enumeration as *mut Enumeration as isize),
        )
    };
    if enumeration.overflow {
        return Err(format!("more than {MONITOR_LIMIT} monitors are active"));
    }
    if !completed.as_bool() {
        return Err("EnumDisplayMonitors failed".to_owned());
    }
    Ok(enumeration.monitors)
}
