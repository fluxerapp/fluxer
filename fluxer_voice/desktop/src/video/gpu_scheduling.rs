// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video::hw_probe::Backend;
use crate::video::lease::PixelFormat;

const WDDM_2_7_CAPS_HW_SCH_ENABLED: u32 = 1 << 1;
const HW_SCH_MODE_DISABLED: u32 = 1;
const HW_SCH_MODE_ENABLED: u32 = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum HardwareScheduling {
    Enabled,
    Disabled,
    #[default]
    Unknown,
}

impl HardwareScheduling {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Enabled => "enabled",
            Self::Disabled => "disabled",
            Self::Unknown => "unknown",
        }
    }

    pub const fn from_wddm_2_7_caps(value: u32) -> Self {
        if value & WDDM_2_7_CAPS_HW_SCH_ENABLED != 0 {
            Self::Enabled
        } else {
            Self::Disabled
        }
    }

    pub const fn from_hw_sch_mode(value: u32) -> Self {
        match value {
            HW_SCH_MODE_ENABLED => Self::Enabled,
            HW_SCH_MODE_DISABLED => Self::Disabled,
            _ => Self::Unknown,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SchedulingClass {
    Idle,
    BelowNormal,
    Normal,
    AboveNormal,
    High,
    Realtime,
}

impl SchedulingClass {
    pub const fn from_raw(value: i32) -> Option<Self> {
        match value {
            0 => Some(Self::Idle),
            1 => Some(Self::BelowNormal),
            2 => Some(Self::Normal),
            3 => Some(Self::AboveNormal),
            4 => Some(Self::High),
            5 => Some(Self::Realtime),
            _ => None,
        }
    }

    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Idle => "idle",
            Self::BelowNormal => "below-normal",
            Self::Normal => "normal",
            Self::AboveNormal => "above-normal",
            Self::High => "high",
            Self::Realtime => "realtime",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct GpuSchedulingReport {
    pub hardware_scheduling: HardwareScheduling,
    pub scheduling_class: Option<SchedulingClass>,
}

pub const fn d3d11_encoder_input(
    hardware_scheduling: HardwareScheduling,
    hdr: bool,
    encoder: Option<Backend>,
) -> PixelFormat {
    match (hardware_scheduling, hdr, encoder) {
        (HardwareScheduling::Enabled, false, Some(Backend::Nvenc)) => PixelFormat::Bgra,
        _ => PixelFormat::Nv12,
    }
}

#[cfg(target_os = "windows")]
pub use self::windows_query::{process_scheduling_class, query_hardware_scheduling};

#[cfg(not(target_os = "windows"))]
pub const fn process_scheduling_class() -> Option<SchedulingClass> {
    None
}

#[cfg(target_os = "windows")]
mod windows_query {
    use super::{HardwareScheduling, SchedulingClass};
    use windows::Wdk::Graphics::Direct3D::{
        D3DKMT_CLOSEADAPTER, D3DKMT_OPENADAPTERFROMLUID, D3DKMT_QUERYADAPTERINFO,
        D3DKMT_SCHEDULINGPRIORITYCLASS, D3DKMT_WDDM_2_7_CAPS, D3DKMTCloseAdapter,
        D3DKMTGetProcessSchedulingPriorityClass, D3DKMTOpenAdapterFromLuid, D3DKMTQueryAdapterInfo,
        KMTQAITYPE_WDDM_2_7_CAPS,
    };
    use windows::Win32::Foundation::LUID;
    use windows::Win32::System::Registry::{HKEY_LOCAL_MACHINE, RRF_RT_REG_DWORD, RegGetValueW};
    use windows::Win32::System::Threading::GetCurrentProcess;
    use windows::core::w;

    pub fn query_hardware_scheduling(adapter_luid: u64) -> HardwareScheduling {
        match adapter_caps(adapter_luid) {
            Some(value) => HardwareScheduling::from_wddm_2_7_caps(value),
            None => registry_hw_sch_mode(),
        }
    }

    fn adapter_caps(adapter_luid: u64) -> Option<u32> {
        let mut open = D3DKMT_OPENADAPTERFROMLUID {
            AdapterLuid: LUID {
                LowPart: adapter_luid as u32,
                HighPart: (adapter_luid >> 32) as i32,
            },
            hAdapter: 0,
        };
        if unsafe { D3DKMTOpenAdapterFromLuid(&mut open) }.is_err() {
            return None;
        }
        let mut caps = D3DKMT_WDDM_2_7_CAPS::default();
        let mut query = D3DKMT_QUERYADAPTERINFO {
            hAdapter: open.hAdapter,
            Type: KMTQAITYPE_WDDM_2_7_CAPS,
            pPrivateDriverData: (&raw mut caps).cast(),
            PrivateDriverDataSize: size_of::<D3DKMT_WDDM_2_7_CAPS>() as u32,
        };
        let queried = unsafe { D3DKMTQueryAdapterInfo(&mut query) };
        let close = D3DKMT_CLOSEADAPTER {
            hAdapter: open.hAdapter,
        };
        let _closed = unsafe { D3DKMTCloseAdapter(&close) };
        if queried.is_err() {
            return None;
        }
        Some(unsafe { caps.Anonymous.Value })
    }

    fn registry_hw_sch_mode() -> HardwareScheduling {
        let mut value = 0u32;
        let mut size = size_of::<u32>() as u32;
        let status = unsafe {
            RegGetValueW(
                HKEY_LOCAL_MACHINE,
                w!("SYSTEM\\CurrentControlSet\\Control\\GraphicsDrivers"),
                w!("HwSchMode"),
                RRF_RT_REG_DWORD,
                None,
                Some((&raw mut value).cast()),
                Some(&mut size),
            )
        };
        if status.is_err() {
            return HardwareScheduling::Unknown;
        }
        HardwareScheduling::from_hw_sch_mode(value)
    }

    pub fn process_scheduling_class() -> Option<SchedulingClass> {
        let mut class = D3DKMT_SCHEDULINGPRIORITYCLASS(-1);
        let status =
            unsafe { D3DKMTGetProcessSchedulingPriorityClass(GetCurrentProcess(), &mut class) };
        if status.is_err() {
            return None;
        }
        SchedulingClass::from_raw(class.0)
    }
}
