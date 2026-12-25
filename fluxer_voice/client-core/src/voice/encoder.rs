// SPDX-License-Identifier: AGPL-3.0-or-later

use core::ffi::c_int;

use fluxer_voice_opus_sys as opus;

use super::policy::{OpusSettings, inband_fec_for};
use crate::dsp::{FRAME_SAMPLES, SAMPLE_RATE_HZ};

pub const OPUS_PACKET_BYTES_MAX: usize = 1275;

pub const VOICE_BITRATE_BPS_MIN: u32 = 6_000;

pub const VOICE_BITRATE_BPS_MAX: u32 = 510_000;

const CHANNELS_MAX: usize = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum VoiceEncoderError {
    #[error("the encoder takes 1 or 2 channels, not {0}")]
    Channels(u16),
    #[error("a 10 ms frame has {expected} samples, not {len}")]
    FrameLength { len: usize, expected: usize },
    #[error("opus_encoder_init failed with {0}")]
    Init(i32),
    #[error("opus_encoder_ctl {request} failed with {code}")]
    Configure { request: i32, code: i32 },
    #[error("opus_encode_float failed with {0}")]
    Encode(i32),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VoiceEncoderConfig {
    pub channels: u16,
    pub bitrate_bps: u32,
    pub music: bool,
}

#[derive(Clone, Copy)]
#[repr(C, align(16))]
struct Block([u8; 16]);

pub struct VoiceEncoder {
    state: Vec<Block>,
    channels: usize,
    pcm: [f32; 2 * FRAME_SAMPLES * CHANNELS_MAX],
    half: bool,
    packet: [u8; OPUS_PACKET_BYTES_MAX],
    bitrate_bps: u32,
    settings: OpusSettings,
}

impl core::fmt::Debug for VoiceEncoder {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("VoiceEncoder")
            .field("channels", &self.channels)
            .field("bitrate_bps", &self.bitrate_bps)
            .field("settings", &self.settings)
            .finish_non_exhaustive()
    }
}

impl VoiceEncoder {
    pub fn new(config: VoiceEncoderConfig) -> Result<Self, VoiceEncoderError> {
        if !(1..=CHANNELS_MAX as u16).contains(&config.channels) {
            return Err(VoiceEncoderError::Channels(config.channels));
        }
        let channels = c_int::from(config.channels);
        let size = usize::try_from(unsafe { opus::opus_encoder_get_size(channels) })
            .map_err(|_| VoiceEncoderError::Init(0))?;
        let mut state = vec![Block([0; 16]); size.div_ceil(size_of::<Block>())];
        let (application, signal) = if config.music {
            (opus::OPUS_APPLICATION_AUDIO, opus::OPUS_SIGNAL_MUSIC)
        } else {
            (opus::OPUS_APPLICATION_VOIP, opus::OPUS_SIGNAL_VOICE)
        };
        let code = unsafe {
            opus::opus_encoder_init(
                state.as_mut_ptr().cast(),
                SAMPLE_RATE_HZ as i32,
                channels,
                application,
            )
        };
        if code != opus::OPUS_OK {
            return Err(VoiceEncoderError::Init(code));
        }
        let mut encoder = Self {
            state,
            channels: usize::from(config.channels),
            pcm: [0.0; 2 * FRAME_SAMPLES * CHANNELS_MAX],
            half: false,
            packet: [0; OPUS_PACKET_BYTES_MAX],
            bitrate_bps: 0,
            settings: OpusSettings::default(),
        };
        encoder.ctl(opus::OPUS_SET_SIGNAL_REQUEST, signal)?;
        encoder.ctl(opus::OPUS_SET_VBR_REQUEST, 1)?;
        encoder.set_bitrate(config.bitrate_bps)?;
        encoder.write_settings(OpusSettings::default())?;
        Ok(encoder)
    }

    fn ctl(&mut self, request: c_int, value: c_int) -> Result<(), VoiceEncoderError> {
        let code =
            unsafe { opus::opus_encoder_ctl(self.state.as_mut_ptr().cast(), request, value) };
        if code == opus::OPUS_OK {
            Ok(())
        } else {
            Err(VoiceEncoderError::Configure { request, code })
        }
    }

    fn write_settings(&mut self, settings: OpusSettings) -> Result<(), VoiceEncoderError> {
        self.ctl(
            opus::OPUS_SET_COMPLEXITY_REQUEST,
            c_int::from(settings.complexity),
        )?;
        self.ctl(
            opus::OPUS_SET_PACKET_LOSS_PERC_REQUEST,
            c_int::from(settings.packet_loss_perc),
        )?;
        self.ctl(opus::OPUS_SET_DTX_REQUEST, c_int::from(settings.dtx))?;
        self.settings = settings;
        Ok(())
    }

    pub fn set_bitrate(&mut self, bps: u32) -> Result<(), VoiceEncoderError> {
        let bps = bps.clamp(VOICE_BITRATE_BPS_MIN, VOICE_BITRATE_BPS_MAX);
        if bps == self.bitrate_bps {
            return Ok(());
        }
        self.ctl(opus::OPUS_SET_BITRATE_REQUEST, bps as c_int)?;
        self.ctl(
            opus::OPUS_SET_INBAND_FEC_REQUEST,
            inband_fec_for(bps).value(),
        )?;
        self.bitrate_bps = bps;
        Ok(())
    }

    pub fn apply(&mut self, settings: OpusSettings) -> Result<(), VoiceEncoderError> {
        if settings == self.settings {
            return Ok(());
        }
        self.write_settings(settings)
    }

    pub fn bitrate_bps(&self) -> u32 {
        self.bitrate_bps
    }

    pub fn settings(&self) -> OpusSettings {
        self.settings
    }

    pub fn reset(&mut self) -> Result<(), VoiceEncoderError> {
        self.half = false;
        let code = unsafe {
            opus::opus_encoder_ctl(self.state.as_mut_ptr().cast(), opus::OPUS_RESET_STATE)
        };
        if code == opus::OPUS_OK {
            Ok(())
        } else {
            Err(VoiceEncoderError::Configure {
                request: opus::OPUS_RESET_STATE,
                code,
            })
        }
    }

    pub fn push_10ms(&mut self, pcm: &[f32]) -> Result<Option<&[u8]>, VoiceEncoderError> {
        let expected = FRAME_SAMPLES * self.channels;
        if pcm.len() != expected {
            return Err(VoiceEncoderError::FrameLength {
                len: pcm.len(),
                expected,
            });
        }
        let offset = if self.half { expected } else { 0 };
        self.pcm[offset..offset + expected].copy_from_slice(pcm);
        if !self.half {
            self.half = true;
            return Ok(None);
        }
        self.half = false;
        let written = unsafe {
            opus::opus_encode_float(
                self.state.as_mut_ptr().cast(),
                self.pcm.as_ptr(),
                (2 * FRAME_SAMPLES) as c_int,
                self.packet.as_mut_ptr(),
                OPUS_PACKET_BYTES_MAX as i32,
            )
        };
        let len = usize::try_from(written).map_err(|_| VoiceEncoderError::Encode(written))?;
        Ok(Some(&self.packet[..len]))
    }
}
