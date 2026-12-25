// SPDX-License-Identifier: AGPL-3.0-or-later

use std::path::{Path, PathBuf};

use serde::Deserialize;

use crate::audio::io::convert::{CHANNELS_MAX, validate_sample_rate};

pub const VIRTUAL_AUDIO_ENV: &str = "FLUXER_VOICE_VIRTUAL_AUDIO";
pub const VIRTUAL_DEVICES_MAX: usize = 16;
pub const VIRTUAL_DEVICE_ID_BYTES_MAX: usize = 64;
pub const VIRTUAL_SKEW_PPM_MAX: i32 = 100_000;
pub const VIRTUAL_PERIOD_FRAMES_MIN: u32 = 16;
pub const VIRTUAL_PERIOD_FRAMES_MAX: u32 = 4_096;
const CONFIG_BYTES_MAX: u64 = 1 << 20;
const DEFAULT_PERIOD_MS: u32 = 10;
const DEFAULT_OUTPUT_RATE_HZ: u32 = 48_000;
const DEFAULT_OUTPUT_CHANNELS: u16 = 2;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum VirtualAudioError {
    Read(String),
    Parse(String),
    Invalid(String),
    Media(String),
    Record(String),
}

impl core::fmt::Display for VirtualAudioError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            Self::Read(detail) => write!(f, "virtual audio config unreadable: {detail}"),
            Self::Parse(detail) => write!(f, "virtual audio config malformed: {detail}"),
            Self::Invalid(detail) => write!(f, "virtual audio config invalid: {detail}"),
            Self::Media(detail) => write!(f, "virtual audio input file unusable: {detail}"),
            Self::Record(detail) => write!(f, "virtual audio recording failed: {detail}"),
        }
    }
}

impl std::error::Error for VirtualAudioError {}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum InputFileFormat {
    #[default]
    Wav,
    F32,
}

#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct VirtualInputConfig {
    pub id: String,
    pub label: Option<String>,
    pub file: PathBuf,
    #[serde(default)]
    pub format: InputFileFormat,
    pub sample_rate: Option<u32>,
    pub channels: Option<u16>,
    #[serde(default)]
    pub skew_ppm: i32,
    pub period_frames: Option<u32>,
    #[serde(default)]
    pub default: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct VirtualOutputConfig {
    pub id: String,
    pub label: Option<String>,
    pub record: Option<PathBuf>,
    pub sample_rate: Option<u32>,
    pub channels: Option<u16>,
    #[serde(default)]
    pub skew_ppm: i32,
    pub period_frames: Option<u32>,
    #[serde(default)]
    pub default: bool,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct VirtualAudioConfig {
    #[serde(default)]
    pub inputs: Vec<VirtualInputConfig>,
    #[serde(default)]
    pub outputs: Vec<VirtualOutputConfig>,
}

impl VirtualAudioConfig {
    pub fn read(path: &Path) -> Result<Self, VirtualAudioError> {
        let metadata =
            std::fs::metadata(path).map_err(|error| VirtualAudioError::Read(error.to_string()))?;
        if metadata.len() > CONFIG_BYTES_MAX {
            return Err(VirtualAudioError::Read(format!(
                "{} bytes exceeds {CONFIG_BYTES_MAX}",
                metadata.len()
            )));
        }
        let text = std::fs::read_to_string(path)
            .map_err(|error| VirtualAudioError::Read(error.to_string()))?;
        let mut config = Self::parse(&text)?;
        if let Some(base) = path.parent() {
            config.resolve_paths(base);
        }
        Ok(config)
    }

    pub fn parse(text: &str) -> Result<Self, VirtualAudioError> {
        let config: Self = serde_json::from_str(text)
            .map_err(|error| VirtualAudioError::Parse(error.to_string()))?;
        config.validate()?;
        Ok(config)
    }

    fn resolve_paths(&mut self, base: &Path) {
        for input in &mut self.inputs {
            if input.file.is_relative() {
                input.file = base.join(&input.file);
            }
        }
        for output in &mut self.outputs {
            if let Some(record) = output.record.as_mut()
                && record.is_relative()
            {
                *record = base.join(&*record);
            }
        }
    }

    fn validate(&self) -> Result<(), VirtualAudioError> {
        if self.inputs.len() + self.outputs.len() > VIRTUAL_DEVICES_MAX {
            return Err(invalid(format!("more than {VIRTUAL_DEVICES_MAX} devices")));
        }
        let mut ids: Vec<&str> = Vec::new();
        for input in &self.inputs {
            validate_common(&input.id, input.skew_ppm, input.period_frames, &mut ids)?;
            if let Some(rate) = input.sample_rate {
                validate_rate(&input.id, rate)?;
            }
            if let Some(channels) = input.channels {
                validate_channels(&input.id, channels)?;
            }
            if input.format == InputFileFormat::F32
                && (input.sample_rate.is_none() || input.channels.is_none())
            {
                return Err(invalid(format!(
                    "{}: a raw f32 input needs sampleRate and channels",
                    input.id
                )));
            }
        }
        for output in &self.outputs {
            validate_common(&output.id, output.skew_ppm, output.period_frames, &mut ids)?;
            validate_rate(
                &output.id,
                output.sample_rate.unwrap_or(DEFAULT_OUTPUT_RATE_HZ),
            )?;
            validate_channels(
                &output.id,
                output.channels.unwrap_or(DEFAULT_OUTPUT_CHANNELS),
            )?;
        }
        if self.inputs.iter().filter(|input| input.default).count() > 1
            || self.outputs.iter().filter(|output| output.default).count() > 1
        {
            return Err(invalid(
                "more than one default device in a direction".to_owned(),
            ));
        }
        Ok(())
    }
}

pub(crate) fn output_rate_hz(output: &VirtualOutputConfig) -> u32 {
    output.sample_rate.unwrap_or(DEFAULT_OUTPUT_RATE_HZ)
}

pub(crate) fn output_channels(output: &VirtualOutputConfig) -> u16 {
    output.channels.unwrap_or(DEFAULT_OUTPUT_CHANNELS)
}

pub(crate) fn period_frames(configured: Option<u32>, rate_hz: u32) -> u32 {
    configured.unwrap_or(rate_hz * DEFAULT_PERIOD_MS / 1_000)
}

fn invalid(detail: String) -> VirtualAudioError {
    VirtualAudioError::Invalid(detail)
}

fn validate_common<'a>(
    id: &'a str,
    skew_ppm: i32,
    period: Option<u32>,
    ids: &mut Vec<&'a str>,
) -> Result<(), VirtualAudioError> {
    let id_ok = !id.is_empty()
        && id.len() <= VIRTUAL_DEVICE_ID_BYTES_MAX
        && id
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.'));
    if !id_ok {
        return Err(invalid(format!(
            "device id {id:?} must be 1 to {VIRTUAL_DEVICE_ID_BYTES_MAX} of [A-Za-z0-9._-]"
        )));
    }
    if ids.contains(&id) {
        return Err(invalid(format!("device id {id:?} is used twice")));
    }
    ids.push(id);
    if skew_ppm.unsigned_abs() > VIRTUAL_SKEW_PPM_MAX.unsigned_abs() {
        return Err(invalid(format!(
            "{id}: skewPpm {skew_ppm} exceeds ±{VIRTUAL_SKEW_PPM_MAX}"
        )));
    }
    if let Some(period) = period
        && !(VIRTUAL_PERIOD_FRAMES_MIN..=VIRTUAL_PERIOD_FRAMES_MAX).contains(&period)
    {
        return Err(invalid(format!(
            "{id}: periodFrames {period} outside {VIRTUAL_PERIOD_FRAMES_MIN} to {VIRTUAL_PERIOD_FRAMES_MAX}"
        )));
    }
    Ok(())
}

fn validate_rate(id: &str, rate: u32) -> Result<(), VirtualAudioError> {
    validate_sample_rate(rate)
        .map(|_| ())
        .map_err(|_| invalid(format!("{id}: sampleRate {rate} is not supported")))
}

fn validate_channels(id: &str, channels: u16) -> Result<(), VirtualAudioError> {
    if channels == 0 || channels > CHANNELS_MAX {
        return Err(invalid(format!(
            "{id}: channels {channels} outside 1 to {CHANNELS_MAX}"
        )));
    }
    Ok(())
}
