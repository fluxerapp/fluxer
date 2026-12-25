// SPDX-License-Identifier: AGPL-3.0-or-later

use core::ffi::c_int;

use fluxer_voice_opus_sys as opus;

use super::{PACKET_SAMPLES_MAX, PLAYOUT_SAMPLE_RATE_HZ};

pub const DECODER_COMPLEXITY_DESKTOP: u8 = 5;

pub const DECODER_COMPLEXITY_WEB: u8 = 4;

const CHANNELS_MAX: usize = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum VoiceDecoderError {
    #[error("the decoder takes 1 or 2 channels, not {0}")]
    Channels(u16),
    #[error("opus_decoder_init failed with {0}")]
    Init(i32),
    #[error("opus_decoder_ctl {request} failed with {code}")]
    Configure { request: i32, code: i32 },
    #[error("opus_decode_float failed with {0}")]
    Decode(i32),
    #[error("the output has room for {len} samples, {needed} are needed")]
    Output { len: usize, needed: usize },
}

#[derive(Clone, Copy)]
#[repr(C, align(16))]
struct Block([u8; 16]);

pub struct VoiceDecoder {
    state: Vec<Block>,
    channels: usize,
    complexity: u8,
}

impl core::fmt::Debug for VoiceDecoder {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("VoiceDecoder")
            .field("channels", &self.channels)
            .field("complexity", &self.complexity)
            .finish_non_exhaustive()
    }
}

#[must_use]
pub fn opus_packet_samples(payload: &[u8]) -> Option<usize> {
    let len = i32::try_from(payload.len()).ok()?;
    if len == 0 {
        return None;
    }
    let samples = unsafe {
        opus::opus_packet_get_nb_samples(payload.as_ptr(), len, PLAYOUT_SAMPLE_RATE_HZ as i32)
    };
    usize::try_from(samples)
        .ok()
        .filter(|samples| (1..=PACKET_SAMPLES_MAX).contains(samples))
}

#[must_use]
pub fn opus_packet_has_lbrr(payload: &[u8]) -> bool {
    let Ok(len) = i32::try_from(payload.len()) else {
        return false;
    };
    len > 0 && unsafe { opus::opus_packet_has_lbrr(payload.as_ptr(), len) } > 0
}

impl VoiceDecoder {
    pub fn new(channels: u16, complexity: u8) -> Result<Self, VoiceDecoderError> {
        if !(1..=CHANNELS_MAX as u16).contains(&channels) {
            return Err(VoiceDecoderError::Channels(channels));
        }
        let size = usize::try_from(unsafe { opus::opus_decoder_get_size(c_int::from(channels)) })
            .map_err(|_| VoiceDecoderError::Init(0))?;
        let mut decoder = Self {
            state: vec![Block([0; 16]); size.div_ceil(size_of::<Block>())],
            channels: usize::from(channels),
            complexity,
        };
        let code = unsafe {
            opus::opus_decoder_init(
                decoder.state.as_mut_ptr().cast(),
                PLAYOUT_SAMPLE_RATE_HZ as i32,
                c_int::from(channels),
            )
        };
        if code != opus::OPUS_OK {
            return Err(VoiceDecoderError::Init(code));
        }
        decoder.set_complexity(complexity)?;
        Ok(decoder)
    }

    #[must_use]
    pub fn channels(&self) -> usize {
        self.channels
    }

    pub fn set_complexity(&mut self, complexity: u8) -> Result<(), VoiceDecoderError> {
        let complexity = complexity.min(10);
        let code = unsafe {
            opus::opus_decoder_ctl(
                self.state.as_mut_ptr().cast(),
                opus::OPUS_SET_COMPLEXITY_REQUEST,
                c_int::from(complexity),
            )
        };
        if code != opus::OPUS_OK {
            return Err(VoiceDecoderError::Configure {
                request: opus::OPUS_SET_COMPLEXITY_REQUEST,
                code,
            });
        }
        self.complexity = complexity;
        Ok(())
    }

    pub fn reset(&mut self) {
        let code = unsafe {
            opus::opus_decoder_ctl(self.state.as_mut_ptr().cast(), opus::OPUS_RESET_STATE)
        };
        assert_eq!(code, opus::OPUS_OK);
    }

    pub fn decode(&mut self, payload: &[u8], out: &mut [f32]) -> Result<usize, VoiceDecoderError> {
        self.run(Some(payload), PACKET_SAMPLES_MAX, false, out)
    }

    pub fn decode_fec(
        &mut self,
        next: &[u8],
        samples: usize,
        out: &mut [f32],
    ) -> Result<usize, VoiceDecoderError> {
        self.run(Some(next), samples, true, out)
    }

    pub fn conceal(&mut self, samples: usize, out: &mut [f32]) -> Result<usize, VoiceDecoderError> {
        self.run(None, samples, false, out)
    }

    fn run(
        &mut self,
        payload: Option<&[u8]>,
        samples: usize,
        fec: bool,
        out: &mut [f32],
    ) -> Result<usize, VoiceDecoderError> {
        assert!(samples > 0 && samples <= PACKET_SAMPLES_MAX);
        let needed = samples * self.channels;
        if out.len() < needed {
            return Err(VoiceDecoderError::Output {
                len: out.len(),
                needed,
            });
        }
        let (data, len) = match payload {
            Some(payload) => (
                payload.as_ptr(),
                i32::try_from(payload.len()).map_err(|_| VoiceDecoderError::Decode(-1))?,
            ),
            None => (core::ptr::null(), 0),
        };
        let decoded = unsafe {
            opus::opus_decode_float(
                self.state.as_mut_ptr().cast(),
                data,
                len,
                out.as_mut_ptr(),
                c_int::try_from(samples).expect("a frame fits c_int"),
                c_int::from(fec),
            )
        };
        let decoded = usize::try_from(decoded).map_err(|_| VoiceDecoderError::Decode(decoded))?;
        assert!(decoded <= samples);
        Ok(decoded)
    }
}
