// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::CpuPressure;

pub const PRESSURE_SAMPLE_INTERVAL_US: u64 = 1_000_000;

const UTILIZATION_THRESHOLDS: [f64; 4] = [0.3, 0.6, 0.9, 1.0];
const UTILIZATION_THRESHOLD_DELTA: f64 = 0.03;
const PRESSURE_LEVELS: [CpuPressure; 4] = [
    CpuPressure::Nominal,
    CpuPressure::Fair,
    CpuPressure::Serious,
    CpuPressure::Critical,
];

pub trait PressureProbe: Send {
    fn sample(&mut self) -> Option<CpuPressure>;

    fn power_saving(&mut self) -> bool {
        false
    }
}

#[must_use]
pub fn send_pressure_steps(pressure: CpuPressure, power_saving: bool) -> u8 {
    let pressure = match pressure {
        CpuPressure::Nominal | CpuPressure::Fair => 0,
        CpuPressure::Serious => 1,
        CpuPressure::Critical => 2,
    };
    pressure.max(u8::from(power_saving))
}

#[cfg(target_os = "linux")]
#[must_use]
pub fn linux_power_saving(platform_profile: Option<&str>, energy_preference: Option<&str>) -> bool {
    platform_profile.is_some_and(|profile| profile.trim() == "low-power")
        || energy_preference.is_some_and(|preference| preference.trim() == "power")
}

fn level_index(pressure: CpuPressure) -> usize {
    PRESSURE_LEVELS
        .iter()
        .position(|level| *level == pressure)
        .expect("every pressure has a level")
}

#[must_use]
pub fn pressure_from_utilization(utilization: f64, last: Option<CpuPressure>) -> CpuPressure {
    let utilization = if utilization.is_finite() {
        utilization.clamp(0.0, 1.0)
    } else {
        1.0
    };
    let index = UTILIZATION_THRESHOLDS
        .iter()
        .position(|threshold| utilization <= *threshold)
        .unwrap_or(UTILIZATION_THRESHOLDS.len() - 1);
    let Some(last) = last.map(level_index) else {
        return PRESSURE_LEVELS[index];
    };
    let one_down = last.checked_sub(1) == Some(index);
    if one_down && UTILIZATION_THRESHOLDS[index] - utilization < UTILIZATION_THRESHOLD_DELTA {
        return PRESSURE_LEVELS[last];
    }
    PRESSURE_LEVELS[index]
}

#[must_use]
pub fn pressure_from_thermal_state(state: isize) -> CpuPressure {
    match state {
        isize::MIN..=0 => CpuPressure::Nominal,
        1 => CpuPressure::Fair,
        2 => CpuPressure::Serious,
        _ => CpuPressure::Critical,
    }
}

#[must_use]
pub fn pressure_from_memory_level(level: i32) -> CpuPressure {
    match level {
        4.. => CpuPressure::Critical,
        2..=3 => CpuPressure::Serious,
        _ => CpuPressure::Nominal,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CpuTimes {
    pub busy: u64,
    pub total: u64,
}

impl CpuTimes {
    #[must_use]
    pub fn utilization_since(self, earlier: Self) -> Option<f64> {
        let total = self.total.checked_sub(earlier.total)?;
        let busy = self.busy.checked_sub(earlier.busy)?;
        (total > 0).then(|| busy.min(total) as f64 / total as f64)
    }
}

#[must_use]
pub fn parse_proc_stat(text: &str) -> Option<CpuTimes> {
    let line = text.lines().find(|line| line.starts_with("cpu "))?;
    let fields: Vec<u64> = line
        .split_ascii_whitespace()
        .skip(1)
        .map(str::parse)
        .collect::<Result<_, _>>()
        .ok()?;
    if fields.len() < 4 {
        return None;
    }
    let idle = fields[3] + fields.get(4).copied().unwrap_or(0);
    let total: u64 = fields.iter().take(8).sum();
    Some(CpuTimes {
        busy: total.checked_sub(idle)?,
        total,
    })
}

#[derive(Default)]
pub struct CpuLoadPressure {
    previous: Option<CpuTimes>,
    last: Option<CpuPressure>,
}

impl CpuLoadPressure {
    pub fn observe(&mut self, times: CpuTimes) -> Option<CpuPressure> {
        let previous = self.previous.replace(times)?;
        let utilization = times.utilization_since(previous)?;
        let pressure = pressure_from_utilization(utilization, self.last);
        self.last = Some(pressure);
        Some(pressure)
    }
}

#[cfg(target_os = "linux")]
fn cpu_times() -> Option<CpuTimes> {
    parse_proc_stat(&std::fs::read_to_string("/proc/stat").ok()?)
}

#[cfg(target_os = "windows")]
fn cpu_times() -> Option<CpuTimes> {
    use windows::Win32::Foundation::FILETIME;
    use windows::Win32::System::Threading::GetSystemTimes;

    fn ticks(time: FILETIME) -> u64 {
        (u64::from(time.dwHighDateTime) << 32) | u64::from(time.dwLowDateTime)
    }

    let mut idle = FILETIME::default();
    let mut kernel = FILETIME::default();
    let mut user = FILETIME::default();
    unsafe { GetSystemTimes(Some(&mut idle), Some(&mut kernel), Some(&mut user)) }.ok()?;
    let total = ticks(kernel) + ticks(user);
    Some(CpuTimes {
        busy: total.checked_sub(ticks(idle))?,
        total,
    })
}

#[cfg(target_os = "macos")]
fn memory_pressure_level() -> Option<i32> {
    let mut level: libc::c_int = 0;
    let mut size = std::mem::size_of::<libc::c_int>();
    let status = unsafe {
        libc::sysctlbyname(
            c"kern.memorystatus_vm_pressure_level".as_ptr(),
            (&raw mut level).cast(),
            &raw mut size,
            std::ptr::null_mut(),
            0,
        )
    };
    (status == 0 && size == std::mem::size_of::<libc::c_int>()).then_some(level)
}

#[cfg(target_os = "macos")]
#[derive(Default)]
pub struct OsPressure;

#[cfg(target_os = "macos")]
impl OsPressure {
    #[must_use]
    pub fn new() -> Self {
        Self
    }
}

#[cfg(target_os = "macos")]
impl PressureProbe for OsPressure {
    fn sample(&mut self) -> Option<CpuPressure> {
        let thermal = objc2_foundation::NSProcessInfo::processInfo().thermalState();
        let thermal = pressure_from_thermal_state(thermal.0);
        let memory =
            memory_pressure_level().map_or(CpuPressure::Nominal, pressure_from_memory_level);
        Some(thermal.max(memory))
    }

    fn power_saving(&mut self) -> bool {
        objc2_foundation::NSProcessInfo::processInfo().isLowPowerModeEnabled()
    }
}

#[cfg(any(target_os = "linux", target_os = "windows"))]
const POWER_SAVING_REFRESH_SAMPLES: u32 = 15;

#[cfg(any(target_os = "linux", target_os = "windows"))]
#[derive(Default)]
pub struct OsPressure {
    load: CpuLoadPressure,
    power_saving: bool,
    power_saving_age: Option<u32>,
}

#[cfg(any(target_os = "linux", target_os = "windows"))]
impl OsPressure {
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }
}

#[cfg(any(target_os = "linux", target_os = "windows"))]
impl PressureProbe for OsPressure {
    fn sample(&mut self) -> Option<CpuPressure> {
        self.load.observe(cpu_times()?)
    }

    fn power_saving(&mut self) -> bool {
        match self.power_saving_age {
            Some(age) if age + 1 < POWER_SAVING_REFRESH_SAMPLES => {
                self.power_saving_age = Some(age + 1);
            }
            _ => {
                self.power_saving = os_power_saving();
                self.power_saving_age = Some(0);
            }
        }
        self.power_saving
    }
}

#[cfg(target_os = "linux")]
fn os_power_saving() -> bool {
    let read = |path: &str| std::fs::read_to_string(path).ok();
    linux_power_saving(
        read("/sys/firmware/acpi/platform_profile").as_deref(),
        read("/sys/devices/system/cpu/cpufreq/policy0/energy_performance_preference").as_deref(),
    )
}

#[cfg(target_os = "windows")]
fn os_power_saving() -> bool {
    use windows::Win32::System::Power::{GetSystemPowerStatus, SYSTEM_POWER_STATUS};

    let mut status = SYSTEM_POWER_STATUS::default();
    unsafe { GetSystemPowerStatus(&mut status) }.is_ok() && status.SystemStatusFlag == 1
}

#[cfg(not(any(target_os = "macos", target_os = "linux", target_os = "windows")))]
#[derive(Default)]
pub struct OsPressure;

#[cfg(not(any(target_os = "macos", target_os = "linux", target_os = "windows")))]
impl OsPressure {
    #[must_use]
    pub fn new() -> Self {
        Self
    }
}

#[cfg(not(any(target_os = "macos", target_os = "linux", target_os = "windows")))]
impl PressureProbe for OsPressure {
    fn sample(&mut self) -> Option<CpuPressure> {
        None
    }
}
