// SPDX-License-Identifier: AGPL-3.0-or-later

use std::path::Path;
use std::sync::Arc;

use super::config::{InputFileFormat, VirtualAudioError, VirtualInputConfig};

const MEDIA_BYTES_MAX: u64 = 1 << 30;
const WAVE_FORMAT_PCM: u16 = 1;
const WAVE_FORMAT_IEEE_FLOAT: u16 = 3;
const WAVE_FORMAT_EXTENSIBLE: u16 = 0xFFFE;

#[derive(Debug, Clone)]
pub(crate) struct InputMedia {
    pub(crate) rate_hz: u32,
    pub(crate) channels: u16,
    pub(crate) samples: Arc<[f32]>,
}

#[derive(Debug, Clone, Copy)]
struct WavFormat {
    tag: u16,
    channels: u16,
    rate_hz: u32,
    bits: u16,
}

fn media_error(path: &Path, detail: impl core::fmt::Display) -> VirtualAudioError {
    VirtualAudioError::Media(format!("{}: {detail}", path.display()))
}

pub(crate) fn load_input(input: &VirtualInputConfig) -> Result<InputMedia, VirtualAudioError> {
    let path = input.file.as_path();
    let length = std::fs::metadata(path)
        .map_err(|error| media_error(path, error))?
        .len();
    if length > MEDIA_BYTES_MAX {
        return Err(media_error(path, format!("{length} bytes is too large")));
    }
    let bytes = std::fs::read(path).map_err(|error| media_error(path, error))?;
    let media = match input.format {
        InputFileFormat::Wav => parse_wav(&bytes).map_err(|detail| media_error(path, detail))?,
        InputFileFormat::F32 => InputMedia {
            rate_hz: input.sample_rate.expect("validated raw input rate"),
            channels: input.channels.expect("validated raw input channels"),
            samples: f32_samples(&bytes).map_err(|detail| media_error(path, detail))?,
        },
    };
    if let Some(rate) = input.sample_rate
        && rate != media.rate_hz
    {
        return Err(media_error(
            path,
            format!("file rate {} differs from sampleRate {rate}", media.rate_hz),
        ));
    }
    if let Some(channels) = input.channels
        && channels != media.channels
    {
        return Err(media_error(
            path,
            format!(
                "file has {} channels, config sets {channels}",
                media.channels
            ),
        ));
    }
    if media.samples.is_empty()
        || !media
            .samples
            .len()
            .is_multiple_of(usize::from(media.channels))
    {
        return Err(media_error(path, "no whole frames"));
    }
    Ok(media)
}

fn f32_samples(bytes: &[u8]) -> Result<Arc<[f32]>, String> {
    if !bytes.len().is_multiple_of(4) {
        return Err("raw f32 length is not a multiple of 4".to_owned());
    }
    Ok(bytes
        .as_chunks::<4>()
        .0
        .iter()
        .map(|chunk| f32::from_le_bytes(*chunk))
        .collect())
}

fn read_u16(bytes: &[u8], at: usize) -> Option<u16> {
    Some(u16::from_le_bytes(bytes.get(at..at + 2)?.try_into().ok()?))
}

fn read_u32(bytes: &[u8], at: usize) -> Option<u32> {
    Some(u32::from_le_bytes(bytes.get(at..at + 4)?.try_into().ok()?))
}

fn parse_format(chunk: &[u8]) -> Result<WavFormat, String> {
    let field = |value: Option<u16>| value.ok_or_else(|| "short fmt chunk".to_owned());
    let mut tag = field(read_u16(chunk, 0))?;
    let channels = field(read_u16(chunk, 2))?;
    let rate_hz = read_u32(chunk, 4).ok_or_else(|| "short fmt chunk".to_owned())?;
    let bits = field(read_u16(chunk, 14))?;
    if tag == WAVE_FORMAT_EXTENSIBLE {
        tag = field(read_u16(chunk, 24))?;
    }
    Ok(WavFormat {
        tag,
        channels,
        rate_hz,
        bits,
    })
}

pub(crate) fn parse_wav(bytes: &[u8]) -> Result<InputMedia, String> {
    if bytes.get(0..4) != Some(b"RIFF") || bytes.get(8..12) != Some(b"WAVE") {
        return Err("not a RIFF WAVE file".to_owned());
    }
    let mut at = 12;
    let mut format: Option<WavFormat> = None;
    while at + 8 <= bytes.len() {
        let id = &bytes[at..at + 4];
        let size = read_u32(bytes, at + 4).ok_or_else(|| "truncated chunk".to_owned())? as usize;
        let body_start = at + 8;
        let body_end = body_start.saturating_add(size).min(bytes.len());
        let body = &bytes[body_start..body_end];
        match id {
            b"fmt " => format = Some(parse_format(body)?),
            b"data" => {
                let format = format.ok_or_else(|| "data before fmt".to_owned())?;
                return decode(format, body);
            }
            _ => {}
        }
        at = body_start.saturating_add(size).saturating_add(size & 1);
    }
    Err("no data chunk".to_owned())
}

fn decode(format: WavFormat, body: &[u8]) -> Result<InputMedia, String> {
    if format.channels == 0 || format.rate_hz == 0 {
        return Err("zero channels or rate".to_owned());
    }
    let samples: Arc<[f32]> = match (format.tag, format.bits) {
        (WAVE_FORMAT_PCM, 16) => body
            .as_chunks::<2>()
            .0
            .iter()
            .map(|chunk| f32::from(i16::from_le_bytes(*chunk)) / 32_768.0)
            .collect(),
        (WAVE_FORMAT_PCM, 24) => body
            .as_chunks::<3>()
            .0
            .iter()
            .map(|chunk| {
                let value = i32::from_le_bytes([0, chunk[0], chunk[1], chunk[2]]) >> 8;
                value as f32 / 8_388_608.0
            })
            .collect(),
        (WAVE_FORMAT_PCM, 32) => body
            .as_chunks::<4>()
            .0
            .iter()
            .map(|chunk| {
                let value = i32::from_le_bytes(*chunk);
                (f64::from(value) / 2_147_483_648.0) as f32
            })
            .collect(),
        (WAVE_FORMAT_IEEE_FLOAT, 32) => f32_samples(&body[..body.len() - body.len() % 4])?,
        (tag, bits) => return Err(format!("unsupported WAVE format {tag} with {bits} bits")),
    };
    let whole = samples.len() - samples.len() % usize::from(format.channels);
    Ok(InputMedia {
        rate_hz: format.rate_hz,
        channels: format.channels,
        samples: Arc::from(&samples[..whole]),
    })
}
