// SPDX-License-Identifier: AGPL-3.0-or-later

use cpal::traits::{DeviceTrait, HostTrait};
use cpal::{Device, SampleFormat, SupportedStreamConfig, SupportedStreamConfigRange};

use crate::audio::io::convert::{
    CHANNELS_MAX, DEVICE_SAMPLE_RATE_HZ_MAX, DEVICE_SAMPLE_RATE_HZ_MIN, SAMPLE_RATE_HZ,
};

pub const DEVICE_ID_BYTES_MAX: usize = 4_096;

pub const DEVICE_LABEL_LEN_MAX: usize = 256;

pub const DEVICE_LIST_LEN_MAX: usize = 512;

pub const CHROMIUM_TRANSPORT_SUFFIXES: [&str; 13] = [
    "Built-in",
    "Aggregate",
    "AutoAggregate",
    "Virtual",
    "PCI",
    "FireWire",
    "Bluetooth",
    "Bluetooth LE",
    "HDMI",
    "DisplayPort",
    "AirPlay",
    "AVB",
    "Thunderbolt",
];

#[cfg(target_os = "macos")]
const VOICE_PROCESSING_AGGREGATE_DEVICE_LABEL: &str = "VPAUAggregateAudioDevice";

const PIPEWIRE_VIRTUAL_DEFAULT_NODES: [&str; 3] =
    ["sink_default", "input_default", "output_default"];

#[cfg(target_os = "linux")]
const PIPEWIRE_DEFAULT_NAME_KEY: &str = "name";

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DeviceDirection {
    Input,
    Output,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DeviceIdError {
    Empty,
    TooLong { bytes: usize },
}

impl core::fmt::Display for DeviceIdError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            DeviceIdError::Empty => write!(f, "audio device id must be non-empty"),
            DeviceIdError::TooLong { bytes } => write!(
                f,
                "audio device id length {bytes} exceeds {DEVICE_ID_BYTES_MAX} bytes"
            ),
        }
    }
}

impl std::error::Error for DeviceIdError {}

pub fn validate_device_id(device_id: &str) -> Result<(), DeviceIdError> {
    if device_id.trim().is_empty() {
        return Err(DeviceIdError::Empty);
    }
    if device_id.len() > DEVICE_ID_BYTES_MAX {
        return Err(DeviceIdError::TooLong {
            bytes: device_id.len(),
        });
    }
    Ok(())
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AudioBackend {
    System,
    Virtual,
}

impl AudioBackend {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::System => "system",
            Self::Virtual => "virtual",
        }
    }
}

pub fn audio_backend() -> AudioBackend {
    #[cfg(feature = "virtual-audio")]
    if super::virtual_audio::is_active() {
        return AudioBackend::Virtual;
    }
    AudioBackend::System
}

pub(crate) fn audio_host() -> cpal::Host {
    #[cfg(feature = "virtual-audio")]
    if let Some(audio) = super::virtual_audio::active() {
        return audio.cpal_host();
    }
    cpal::default_host()
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeviceInfo {
    pub id: String,
    pub label: String,
    pub is_default: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DeviceError {
    HostUnavailable,
    NoDefaultDevice { direction: DeviceDirection },
    DeviceNotFound,
    ConfigUnavailable,
    NoSupportedConfig,
}

impl core::fmt::Display for DeviceError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            DeviceError::HostUnavailable => write!(f, "default audio host unavailable"),
            DeviceError::NoDefaultDevice { direction } => {
                write!(f, "no default {direction:?} device")
            }
            DeviceError::DeviceNotFound => write!(f, "requested device id not found"),
            DeviceError::ConfigUnavailable => write!(f, "device configuration unavailable"),
            DeviceError::NoSupportedConfig => {
                write!(
                    f,
                    "device exposes no compatible 16-bit or float stream configuration between {DEVICE_SAMPLE_RATE_HZ_MIN} and {DEVICE_SAMPLE_RATE_HZ_MAX} Hz"
                )
            }
        }
    }
}

impl std::error::Error for DeviceError {}

fn device_label(device: &Device) -> Option<String> {
    let Ok(description) = device.description() else {
        return None;
    };
    let raw = description.name();
    if raw.trim().is_empty() {
        return None;
    }
    Some(truncate_label(raw))
}

fn truncate_label(raw: &str) -> String {
    if raw.len() <= DEVICE_LABEL_LEN_MAX {
        return raw.to_string();
    }
    let mut end = DEVICE_LABEL_LEN_MAX;
    while end > 0 && !raw.is_char_boundary(end) {
        end -= 1;
    }
    assert!(end <= raw.len());
    raw[..end].to_string()
}

#[cfg(target_os = "macos")]
fn display_label(device: &Device, direction: DeviceDirection, name: String) -> String {
    device
        .id()
        .ok()
        .filter(|id| id.host() == cpal::HostId::CoreAudio)
        .and_then(|id| super::mac_device_label::chromium_device_label(id.id(), direction))
        .map_or(name, |label| truncate_label(&label))
}

#[cfg(not(target_os = "macos"))]
fn display_label(_device: &Device, _direction: DeviceDirection, name: String) -> String {
    name
}

fn device_id(device: &Device) -> Option<String> {
    let id = device.id().ok()?.to_string();
    if validate_device_id(&id).is_err() {
        return None;
    }
    Some(id)
}

fn is_selectable_device_label(label: &str) -> bool {
    #[cfg(target_os = "macos")]
    {
        label != VOICE_PROCESSING_AGGREGATE_DEVICE_LABEL
    }
    #[cfg(not(target_os = "macos"))]
    {
        let _ = label;
        true
    }
}

fn is_excluded_default_device(device: &Device) -> bool {
    let Some(label) = device_label(device) else {
        return false;
    };
    !is_selectable_device_label(&label)
}

pub fn default_device_id(direction: DeviceDirection) -> Option<String> {
    let host = audio_host();
    match direction {
        DeviceDirection::Input => host.default_input_device().as_ref().and_then(device_id),
        DeviceDirection::Output => host.default_output_device().as_ref().and_then(device_id),
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct SystemDefault<'a> {
    device_id: Option<&'a str>,
    pipewire_node: Option<&'a str>,
}

fn listed_device(
    id: String,
    label: String,
    pipewire_node: Option<&str>,
    system_default: SystemDefault<'_>,
) -> Option<DeviceInfo> {
    let is_default = match pipewire_node {
        Some(node) if PIPEWIRE_VIRTUAL_DEFAULT_NODES.contains(&node) => return None,
        Some(node) => system_default.pipewire_node == Some(node),
        None => system_default.device_id == Some(id.as_str()),
    };
    Some(DeviceInfo {
        id,
        label,
        is_default,
    })
}

#[cfg(target_os = "linux")]
fn pipewire_node(device: &Device) -> Option<String> {
    let id = device.id().ok()?;
    (id.host() == cpal::HostId::PipeWire).then(|| id.id().to_owned())
}

#[cfg(not(target_os = "linux"))]
fn pipewire_node(_device: &Device) -> Option<String> {
    None
}

#[cfg(target_os = "linux")]
fn pipewire_default_node(host: &cpal::Host, direction: DeviceDirection) -> Option<String> {
    if host.id() != cpal::HostId::PipeWire {
        return None;
    }
    super::pipewire_default::default_node_name(direction)
}

#[cfg(not(target_os = "linux"))]
fn pipewire_default_node(_host: &cpal::Host, _direction: DeviceDirection) -> Option<String> {
    None
}

#[cfg(target_os = "linux")]
pub(crate) fn parse_pipewire_default_node(value: &str) -> Option<String> {
    let mut rest = value.trim_start().strip_prefix('{')?;
    loop {
        rest = rest.trim_start();
        if rest.starts_with('}') {
            return None;
        }
        let (key, after_key) = parse_json_string(rest)?;
        let after_colon = after_key.trim_start().strip_prefix(':')?;
        let (value, after_value) = parse_json_string(after_colon.trim_start())?;
        if key == PIPEWIRE_DEFAULT_NAME_KEY {
            return (!value.is_empty() && validate_device_id(&value).is_ok()).then_some(value);
        }
        rest = after_value.trim_start();
        rest = rest.strip_prefix(',').unwrap_or(rest);
    }
}

#[cfg(target_os = "linux")]
fn parse_json_string(input: &str) -> Option<(String, &str)> {
    let body = input.strip_prefix('"')?;
    let mut out = String::new();
    let mut chars = body.char_indices();
    while let Some((index, c)) = chars.next() {
        match c {
            '"' => return Some((out, &body[index + 1..])),
            '\\' => {
                let (_, escaped) = chars.next()?;
                out.push(match escaped {
                    '"' => '"',
                    '\\' => '\\',
                    '/' => '/',
                    _ => return None,
                });
            }
            _ => out.push(c),
        }
        if out.len() > DEVICE_ID_BYTES_MAX {
            return None;
        }
    }
    None
}

pub fn list_devices(direction: DeviceDirection) -> Result<Vec<DeviceInfo>, DeviceError> {
    let host = audio_host();
    let default_id = default_device_id(direction);
    let default_node = pipewire_default_node(&host, direction);
    let system_default = SystemDefault {
        device_id: default_id.as_deref(),
        pipewire_node: default_node.as_deref(),
    };
    let devices = match direction {
        DeviceDirection::Input => host.input_devices(),
        DeviceDirection::Output => host.output_devices(),
    }
    .map_err(|_| DeviceError::HostUnavailable)?;
    let mut out: Vec<DeviceInfo> = Vec::new();
    for device in devices {
        if out.len() >= DEVICE_LIST_LEN_MAX {
            break;
        }
        let Some(id) = device_id(&device) else {
            continue;
        };
        let Some(label) = device_label(&device) else {
            continue;
        };
        if !is_selectable_device_label(&label) {
            continue;
        }
        let node = pipewire_node(&device);
        let label = display_label(&device, direction, label);
        let Some(listed) = listed_device(id, label, node.as_deref(), system_default) else {
            continue;
        };
        out.push(listed);
    }
    assert!(out.len() <= DEVICE_LIST_LEN_MAX);
    Ok(out)
}

pub fn resolve_device(
    direction: DeviceDirection,
    selected_id: Option<&str>,
) -> Result<Device, DeviceError> {
    let host = audio_host();
    if let Some(target) = selected_id {
        let devices = match direction {
            DeviceDirection::Input => host.input_devices(),
            DeviceDirection::Output => host.output_devices(),
        }
        .map_err(|_| DeviceError::HostUnavailable)?;
        for device in devices {
            if device_id(&device).as_deref() != Some(target) {
                continue;
            }
            let Some(label) = device_label(&device) else {
                return Err(DeviceError::DeviceNotFound);
            };
            if !is_selectable_device_label(&label) {
                return Err(DeviceError::DeviceNotFound);
            }
            return Ok(device);
        }
        return Err(DeviceError::DeviceNotFound);
    }
    let device = match direction {
        DeviceDirection::Input => host
            .default_input_device()
            .ok_or(DeviceError::NoDefaultDevice {
                direction: DeviceDirection::Input,
            }),
        DeviceDirection::Output => {
            host.default_output_device()
                .ok_or(DeviceError::NoDefaultDevice {
                    direction: DeviceDirection::Output,
                })
        }
    }?;
    if is_excluded_default_device(&device) {
        return Err(DeviceError::NoDefaultDevice { direction });
    }
    Ok(device)
}

struct ConfigCandidate {
    sample_rate_hz: u32,
    rate_distance_hz: u32,
    channel_shortfall: u16,
    channel_distance: u16,
    format_rank: u8,
    range: SupportedStreamConfigRange,
}

fn supported_format_rank(format: SampleFormat) -> Option<u8> {
    match format {
        SampleFormat::F32 => Some(1),
        SampleFormat::I16 => Some(0),
        _ => None,
    }
}

fn score_range(
    range: SupportedStreamConfigRange,
    requested_channels: u16,
) -> Option<ConfigCandidate> {
    let format_rank = supported_format_rank(range.sample_format())?;
    let channels = range.channels();
    if channels == 0 {
        return None;
    }
    if channels > CHANNELS_MAX {
        return None;
    }
    let minimum_rate_hz = range.min_sample_rate().max(DEVICE_SAMPLE_RATE_HZ_MIN);
    let maximum_rate_hz = range.max_sample_rate().min(DEVICE_SAMPLE_RATE_HZ_MAX);
    if minimum_rate_hz > maximum_rate_hz {
        return None;
    }
    let sample_rate_hz = SAMPLE_RATE_HZ.clamp(minimum_rate_hz, maximum_rate_hz);
    Some(ConfigCandidate {
        sample_rate_hz,
        rate_distance_hz: sample_rate_hz.abs_diff(SAMPLE_RATE_HZ),
        channel_shortfall: requested_channels.saturating_sub(channels),
        channel_distance: channels.abs_diff(requested_channels),
        format_rank,
        range,
    })
}

fn pick_config_from_ranges(
    ranges: impl Iterator<Item = SupportedStreamConfigRange>,
    requested_channels: u16,
) -> Result<SupportedStreamConfig, DeviceError> {
    let candidate = ranges
        .filter_map(|range| score_range(range, requested_channels))
        .min_by_key(|candidate| {
            (
                candidate.channel_shortfall,
                candidate.rate_distance_hz,
                candidate.channel_distance,
                core::cmp::Reverse(candidate.format_rank),
            )
        })
        .ok_or(DeviceError::NoSupportedConfig)?;
    Ok(candidate.range.with_sample_rate(candidate.sample_rate_hz))
}

pub fn pick_config(
    device: &Device,
    direction: DeviceDirection,
    requested_channels: u16,
) -> Result<SupportedStreamConfig, DeviceError> {
    assert!((1..=CHANNELS_MAX).contains(&requested_channels));
    match direction {
        DeviceDirection::Input => pick_config_from_ranges(
            device
                .supported_input_configs()
                .map_err(|_| DeviceError::ConfigUnavailable)?,
            requested_channels,
        ),
        DeviceDirection::Output => pick_config_from_ranges(
            device
                .supported_output_configs()
                .map_err(|_| DeviceError::ConfigUnavailable)?,
            requested_channels,
        ),
    }
}
