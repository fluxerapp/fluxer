// SPDX-License-Identifier: AGPL-3.0-or-later

use core::ffi::c_int;
use core::ptr::NonNull;

use fluxer_voice_client_core::voice::InbandFec as FecMode;
use opusic_c::sys;
use opusic_c::{
    Application, Bandwidth, Bitrate, Channels as OpusChannels, Encoder as OpusInnerEncoder,
    InbandFec, SampleRate, Signal,
};

use crate::audio::opus::AudioCodecError;

pub const SAMPLE_RATE_HZ: u32 = 48_000;

pub const FRAME_DURATION_MS: u32 = 20;

pub const SAMPLES_PER_CHANNEL_20MS: usize =
    (SAMPLE_RATE_HZ as usize * FRAME_DURATION_MS as usize) / 1000;

const SAMPLES_PER_CHANNEL_10MS: usize = SAMPLE_RATE_HZ as usize / 100;

const OPUS_DECODE_SAMPLES_PER_CHANNEL_MAX: usize = SAMPLE_RATE_HZ as usize * 120 / 1000;

pub const CHANNELS_MONO: u8 = 1;

pub const CHANNELS_STEREO: u8 = 2;

pub const OPUS_PACKET_LEN_MAX: usize = 1275;

pub const OPUS_ENCODE_BUFFER_LEN: usize = 4_000;

pub const OPUS_DTX_PACKET_LEN_MAX: usize = 2;

pub const BITRATE_BPS_MIN: u32 = 6_000;

pub const BITRATE_BPS_MAX: u32 = 510_000;

pub const COMPLEXITY_MAX: u8 = 10;

pub const DRED_DURATION_FRAMES_MAX: u8 = 104;

pub const DRED_RECOVER_SAMPLES_MAX: usize =
    DRED_DURATION_FRAMES_MAX as usize * SAMPLES_PER_CHANNEL_10MS;

pub const DECODER_COMPLEXITY_DEEP_PLC: u8 = 5;

pub const FEC_PACKET_LOSS_PERC_DEFAULT: u8 = 10;

const _: () = assert!(FEC_PACKET_LOSS_PERC_DEFAULT <= 100);

const PCM_I16_FULL_SCALE: f32 = 32_768.0;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AudioChannels {
    Mono,
    Stereo,
}

impl AudioChannels {
    pub fn count(self) -> u8 {
        match self {
            AudioChannels::Mono => CHANNELS_MONO,
            AudioChannels::Stereo => CHANNELS_STEREO,
        }
    }

    pub fn samples_per_frame(self) -> usize {
        let count = usize::from(self.count());
        let total = SAMPLES_PER_CHANNEL_20MS * count;
        assert!(total > 0);
        total
    }

    fn opus(self) -> OpusChannels {
        match self {
            AudioChannels::Mono => OpusChannels::Mono,
            AudioChannels::Stereo => OpusChannels::Stereo,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AudioApplication {
    Voip,
    Audio,
    RestrictedLowDelay,
}

impl AudioApplication {
    fn opus(self) -> Application {
        match self {
            AudioApplication::Voip => Application::Voip,
            AudioApplication::Audio => Application::Audio,
            AudioApplication::RestrictedLowDelay => Application::LowDelay,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AudioSignal {
    Auto,
    Voice,
    Music,
}

impl AudioSignal {
    fn opus(self) -> Signal {
        match self {
            AudioSignal::Auto => Signal::Auto,
            AudioSignal::Voice => Signal::Voice,
            AudioSignal::Music => Signal::Music,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AudioBandwidth {
    Narrowband,
    Mediumband,
    Wideband,
    Superwideband,
    Fullband,
}

impl AudioBandwidth {
    fn opus(self) -> Bandwidth {
        match self {
            AudioBandwidth::Narrowband => Bandwidth::Narrow,
            AudioBandwidth::Mediumband => Bandwidth::Medium,
            AudioBandwidth::Wideband => Bandwidth::Wide,
            AudioBandwidth::Superwideband => Bandwidth::Superwide,
            AudioBandwidth::Fullband => Bandwidth::Full,
        }
    }
}

fn inband_fec_mode(enabled: bool) -> InbandFec {
    if enabled {
        InbandFec::Mode1
    } else {
        InbandFec::Off
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct OpusEncoderConfig {
    pub channels: AudioChannels,
    pub bitrate_bps: u32,
    pub complexity: u8,
    pub vbr: bool,
    pub vbr_constraint: bool,
    pub signal: AudioSignal,
    pub application: AudioApplication,
    pub max_bandwidth: AudioBandwidth,
    pub dtx: bool,
    pub inband_fec: bool,
    pub packet_loss_perc: u8,
    pub dred_duration_frames: u8,
}

impl OpusEncoderConfig {
    pub fn voice(channels: AudioChannels, bitrate_bps: u32) -> Self {
        Self {
            channels,
            bitrate_bps,
            complexity: COMPLEXITY_MAX,
            vbr: true,
            vbr_constraint: true,
            signal: AudioSignal::Voice,
            application: AudioApplication::Voip,
            max_bandwidth: AudioBandwidth::Fullband,
            dtx: true,
            inband_fec: true,
            packet_loss_perc: FEC_PACKET_LOSS_PERC_DEFAULT,
            dred_duration_frames: 0,
        }
    }

    pub fn music(channels: AudioChannels, bitrate_bps: u32) -> Self {
        Self {
            channels,
            bitrate_bps,
            complexity: COMPLEXITY_MAX,
            vbr: true,
            vbr_constraint: false,
            signal: AudioSignal::Music,
            application: AudioApplication::Audio,
            max_bandwidth: AudioBandwidth::Fullband,
            dtx: false,
            inband_fec: true,
            packet_loss_perc: FEC_PACKET_LOSS_PERC_DEFAULT,
            dred_duration_frames: 0,
        }
    }

    fn validate(&self) -> Result<(), AudioCodecError> {
        if !(BITRATE_BPS_MIN..=BITRATE_BPS_MAX).contains(&self.bitrate_bps) {
            return Err(AudioCodecError::BitrateOutOfRange {
                bitrate_bps: self.bitrate_bps,
            });
        }
        if self.complexity > COMPLEXITY_MAX {
            return Err(AudioCodecError::ComplexityOutOfRange {
                complexity: self.complexity,
            });
        }
        if self.packet_loss_perc > 100 {
            return Err(AudioCodecError::PacketLossPercOutOfRange {
                percent: self.packet_loss_perc,
            });
        }
        if self.dred_duration_frames > DRED_DURATION_FRAMES_MAX {
            return Err(AudioCodecError::DredDurationOutOfRange {
                frames: self.dred_duration_frames,
            });
        }
        Ok(())
    }
}

pub struct OpusEncoder {
    inner: OpusInnerEncoder,
    channels: AudioChannels,
    bitrate_bps: u32,
    dred_duration_frames: u8,
    samples_per_frame: usize,
    pcm_f32: Vec<f32>,
    scratch: Vec<u8>,
}

impl OpusEncoder {
    pub fn new(config: OpusEncoderConfig) -> Result<Self, AudioCodecError> {
        config.validate()?;
        assert!(config.bitrate_bps >= BITRATE_BPS_MIN);
        assert!(config.bitrate_bps <= BITRATE_BPS_MAX);
        assert!(config.complexity <= COMPLEXITY_MAX);
        assert!(config.packet_loss_perc <= 100);
        assert!(config.dred_duration_frames <= DRED_DURATION_FRAMES_MAX);
        let mut inner = OpusInnerEncoder::new(
            config.channels.opus(),
            SampleRate::Hz48000,
            config.application.opus(),
        )
        .map_err(|_| AudioCodecError::EncoderInit)?;
        Self::configure(&mut inner, &config)?;
        let samples_per_frame = config.channels.samples_per_frame();
        assert!(samples_per_frame > 0);
        Ok(Self {
            inner,
            channels: config.channels,
            bitrate_bps: config.bitrate_bps,
            dred_duration_frames: config.dred_duration_frames,
            samples_per_frame,
            pcm_f32: vec![0.0; samples_per_frame],
            scratch: vec![0u8; OPUS_ENCODE_BUFFER_LEN],
        })
    }

    fn configure(
        inner: &mut OpusInnerEncoder,
        config: &OpusEncoderConfig,
    ) -> Result<(), AudioCodecError> {
        inner
            .set_bitrate(Bitrate::Value(config.bitrate_bps))
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        inner
            .set_complexity(config.complexity)
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        inner
            .set_vbr(config.vbr)
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        inner
            .set_vbr_constraint(config.vbr_constraint)
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        inner
            .set_signal(config.signal.opus())
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        inner
            .set_max_bandwidth(config.max_bandwidth.opus())
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        inner
            .set_dtx(config.dtx)
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        inner
            .set_inband_fec(inband_fec_mode(config.inband_fec))
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        inner
            .set_packet_loss(config.packet_loss_perc)
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        inner
            .set_dred_duration(config.dred_duration_frames)
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        Ok(())
    }

    pub fn channels(&self) -> AudioChannels {
        self.channels
    }

    pub fn bitrate_bps(&self) -> u32 {
        assert!(self.bitrate_bps >= BITRATE_BPS_MIN);
        self.bitrate_bps
    }

    pub fn dred_duration_frames(&self) -> u8 {
        assert!(self.dred_duration_frames <= DRED_DURATION_FRAMES_MAX);
        self.dred_duration_frames
    }

    pub fn samples_per_frame(&self) -> usize {
        assert!(self.samples_per_frame > 0);
        self.samples_per_frame
    }

    pub fn set_bitrate(&mut self, bitrate_bps: u32) -> Result<(), AudioCodecError> {
        if !(BITRATE_BPS_MIN..=BITRATE_BPS_MAX).contains(&bitrate_bps) {
            return Err(AudioCodecError::BitrateOutOfRange { bitrate_bps });
        }
        assert!(bitrate_bps >= BITRATE_BPS_MIN);
        assert!(bitrate_bps <= BITRATE_BPS_MAX);
        self.inner
            .set_bitrate(Bitrate::Value(bitrate_bps))
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        self.bitrate_bps = bitrate_bps;
        Ok(())
    }

    pub fn set_packet_loss_perc(&mut self, percent: u8) -> Result<(), AudioCodecError> {
        if percent > 100 {
            return Err(AudioCodecError::PacketLossPercOutOfRange { percent });
        }
        assert!(percent <= 100);
        self.inner
            .set_packet_loss(percent)
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        Ok(())
    }

    pub fn set_complexity(&mut self, complexity: u8) -> Result<(), AudioCodecError> {
        if complexity > COMPLEXITY_MAX {
            return Err(AudioCodecError::ComplexityOutOfRange { complexity });
        }
        self.inner
            .set_complexity(complexity)
            .map_err(|_| AudioCodecError::EncoderConfigure)
    }

    pub fn set_dtx(&mut self, dtx: bool) -> Result<(), AudioCodecError> {
        self.inner
            .set_dtx(dtx)
            .map_err(|_| AudioCodecError::EncoderConfigure)
    }

    pub fn set_inband_fec(&mut self, mode: FecMode) -> Result<(), AudioCodecError> {
        let mode = match mode {
            FecMode::Mode1 => InbandFec::Mode1,
            FecMode::Mode2 => InbandFec::Mode2,
        };
        self.inner
            .set_inband_fec(mode)
            .map_err(|_| AudioCodecError::EncoderConfigure)
    }

    pub fn reset(&mut self) -> Result<(), AudioCodecError> {
        self.inner
            .reset()
            .map_err(|_| AudioCodecError::EncoderConfigure)
    }

    pub fn set_dred_duration_frames(&mut self, frames: u8) -> Result<(), AudioCodecError> {
        if frames > DRED_DURATION_FRAMES_MAX {
            return Err(AudioCodecError::DredDurationOutOfRange { frames });
        }
        assert!(frames <= DRED_DURATION_FRAMES_MAX);
        self.inner
            .set_dred_duration(frames)
            .map_err(|_| AudioCodecError::EncoderConfigure)?;
        self.dred_duration_frames = frames;
        Ok(())
    }

    pub fn encode(&mut self, pcm: &[i16]) -> Result<OpusEncodeOutcome<'_>, AudioCodecError> {
        self.validate_frame_len(pcm.len())?;
        assert_eq!(pcm.len(), self.samples_per_frame);
        assert_eq!(self.pcm_f32.len(), self.samples_per_frame);
        for (dst, &src) in self.pcm_f32.iter_mut().zip(pcm) {
            *dst = f32::from(src) / PCM_I16_FULL_SCALE;
        }
        Self::encode_float_frame(&mut self.inner, &self.pcm_f32, &mut self.scratch)
    }

    pub fn encode_float(&mut self, pcm: &[f32]) -> Result<OpusEncodeOutcome<'_>, AudioCodecError> {
        self.validate_frame_len(pcm.len())?;
        Self::validate_float_samples(pcm)?;
        Self::encode_float_frame(&mut self.inner, pcm, &mut self.scratch)
    }

    fn validate_frame_len(&self, len: usize) -> Result<(), AudioCodecError> {
        if len != self.samples_per_frame {
            return Err(AudioCodecError::FrameSize {
                len,
                expected: self.samples_per_frame,
            });
        }
        assert!(len > 0);
        assert_eq!(len, self.samples_per_frame);
        Ok(())
    }

    fn validate_float_samples(pcm: &[f32]) -> Result<(), AudioCodecError> {
        for (index, sample) in pcm.iter().enumerate() {
            if !sample.is_finite() {
                return Err(AudioCodecError::NonFinitePcmSample { index });
            }
            if !(-1.0..=1.0).contains(sample) {
                return Err(AudioCodecError::PcmSampleOutOfRange { index });
            }
        }
        Ok(())
    }

    fn encode_float_frame<'a>(
        inner: &mut OpusInnerEncoder,
        pcm: &[f32],
        scratch: &'a mut [u8],
    ) -> Result<OpusEncodeOutcome<'a>, AudioCodecError> {
        assert!(!pcm.is_empty());
        assert_eq!(scratch.len(), OPUS_ENCODE_BUFFER_LEN);
        let written = inner
            .encode_float_to_slice(pcm, scratch)
            .map_err(|_| AudioCodecError::Encode)?;
        assert!(written <= OPUS_ENCODE_BUFFER_LEN);
        assert!(written >= 1);
        if written > OPUS_PACKET_LEN_MAX {
            return Err(AudioCodecError::PacketTooLarge {
                len: written,
                limit: OPUS_PACKET_LEN_MAX,
            });
        }
        if written <= OPUS_DTX_PACKET_LEN_MAX {
            return Ok(OpusEncodeOutcome::Discontinuous {
                packet: &scratch[..written],
            });
        }
        Ok(OpusEncodeOutcome::Transmit {
            packet: &scratch[..written],
        })
    }
}

#[derive(Debug)]
pub enum OpusEncodeOutcome<'a> {
    Transmit { packet: &'a [u8] },
    Discontinuous { packet: &'a [u8] },
}

fn create_decoder(channels: AudioChannels) -> Result<NonNull<sys::OpusDecoder>, AudioCodecError> {
    let mut error: c_int = 0;
    let ptr = unsafe {
        sys::opus_decoder_create(
            sys::opus_int32::try_from(SAMPLE_RATE_HZ)
                .expect("Opus sample rate must fit opus_int32"),
            c_int::from(channels.count()),
            &mut error,
        )
    };
    if error != sys::OPUS_OK {
        if !ptr.is_null() {
            unsafe { sys::opus_decoder_destroy(ptr) };
        }
        return Err(AudioCodecError::DecoderInit);
    }
    NonNull::new(ptr).ok_or(AudioCodecError::DecoderInit)
}

fn set_decoder_complexity(inner: NonNull<sys::OpusDecoder>) -> Result<(), AudioCodecError> {
    let ret = unsafe {
        sys::opus_decoder_ctl(
            inner.as_ptr(),
            sys::OPUS_SET_COMPLEXITY_REQUEST,
            c_int::from(DECODER_COMPLEXITY_DEEP_PLC),
        )
    };
    if ret != sys::OPUS_OK {
        return Err(AudioCodecError::DecoderConfigure);
    }
    Ok(())
}

fn create_dred_decoder() -> Result<NonNull<sys::OpusDREDDecoder>, AudioCodecError> {
    let mut error: c_int = 0;
    let ptr = unsafe { sys::opus_dred_decoder_create(&mut error) };
    if error != sys::OPUS_OK {
        if !ptr.is_null() {
            unsafe { sys::opus_dred_decoder_destroy(ptr) };
        }
        return Err(AudioCodecError::DredInit);
    }
    NonNull::new(ptr).ok_or(AudioCodecError::DredInit)
}

fn create_dred_state() -> Result<NonNull<sys::OpusDRED>, AudioCodecError> {
    let mut error: c_int = 0;
    let ptr = unsafe { sys::opus_dred_alloc(&mut error) };
    if error != sys::OPUS_OK {
        if !ptr.is_null() {
            unsafe { sys::opus_dred_free(ptr) };
        }
        return Err(AudioCodecError::DredInit);
    }
    NonNull::new(ptr).ok_or(AudioCodecError::DredInit)
}

pub struct OpusDecoder {
    inner: NonNull<sys::OpusDecoder>,
    dred_decoder: NonNull<sys::OpusDREDDecoder>,
    dred_state: NonNull<sys::OpusDRED>,
    channels: AudioChannels,
    samples_per_frame: usize,
}

unsafe impl Send for OpusDecoder {}

impl OpusDecoder {
    pub fn new(channels: AudioChannels) -> Result<Self, AudioCodecError> {
        let samples_per_frame = channels.samples_per_frame();
        assert!(samples_per_frame > 0);
        let inner = create_decoder(channels)?;
        if let Err(err) = set_decoder_complexity(inner) {
            unsafe { sys::opus_decoder_destroy(inner.as_ptr()) };
            return Err(err);
        }
        let dred_decoder = match create_dred_decoder() {
            Ok(ptr) => ptr,
            Err(err) => {
                unsafe { sys::opus_decoder_destroy(inner.as_ptr()) };
                return Err(err);
            }
        };
        let dred_state = match create_dred_state() {
            Ok(ptr) => ptr,
            Err(err) => {
                unsafe {
                    sys::opus_dred_decoder_destroy(dred_decoder.as_ptr());
                    sys::opus_decoder_destroy(inner.as_ptr());
                }
                return Err(err);
            }
        };
        Ok(Self {
            inner,
            dred_decoder,
            dred_state,
            channels,
            samples_per_frame,
        })
    }

    pub fn channels(&self) -> AudioChannels {
        self.channels
    }

    pub fn samples_per_frame(&self) -> usize {
        assert!(self.samples_per_frame > 0);
        self.samples_per_frame
    }

    pub fn reset(&mut self) -> Result<(), AudioCodecError> {
        let ret = unsafe { sys::opus_decoder_ctl(self.inner.as_ptr(), sys::OPUS_RESET_STATE) };
        if ret != sys::OPUS_OK {
            return Err(AudioCodecError::DecoderConfigure);
        }
        Ok(())
    }

    pub fn complexity(&self) -> Result<u8, AudioCodecError> {
        let mut value: c_int = 0;
        let ret = unsafe {
            sys::opus_decoder_ctl(
                self.inner.as_ptr(),
                sys::OPUS_GET_COMPLEXITY_REQUEST,
                &mut value,
            )
        };
        if ret != sys::OPUS_OK {
            return Err(AudioCodecError::DecoderConfigure);
        }
        assert!((0..=c_int::from(COMPLEXITY_MAX)).contains(&value));
        Ok(u8::try_from(value).expect("validated decoder complexity must fit u8"))
    }

    pub fn decode(&mut self, packet: &[u8], out: &mut [i16]) -> Result<usize, AudioCodecError> {
        validate_packet(packet)?;
        self.decode_native(Some(packet), out, false)
    }

    pub fn decode_lost(&mut self, out: &mut [i16]) -> Result<usize, AudioCodecError> {
        self.decode_native(None, out, false)
    }

    pub fn decode_fec(
        &mut self,
        next_packet: &[u8],
        out: &mut [i16],
    ) -> Result<usize, AudioCodecError> {
        validate_packet(next_packet)?;
        self.decode_native(Some(next_packet), out, true)
    }

    fn decode_native(
        &mut self,
        packet: Option<&[u8]>,
        out: &mut [i16],
        fec: bool,
    ) -> Result<usize, AudioCodecError> {
        let out_len = out.len();
        if out_len < self.samples_per_frame {
            return Err(AudioCodecError::OutputTooSmall {
                len: out_len,
                need: self.samples_per_frame,
            });
        }
        assert!(out_len >= self.samples_per_frame);
        let channels = usize::from(self.channels.count());
        assert!(channels >= 1);
        let per_channel = if packet.is_none() || fec {
            self.samples_per_frame / channels
        } else {
            (out_len / channels).min(OPUS_DECODE_SAMPLES_PER_CHANNEL_MAX)
        };
        let frame_size =
            c_int::try_from(per_channel).expect("bounded Opus frame size must fit c_int");
        let (data_ptr, data_len) = match packet {
            Some(bytes) => (
                bytes.as_ptr(),
                sys::opus_int32::try_from(bytes.len())
                    .expect("validated Opus packet length must fit opus_int32"),
            ),
            None => (core::ptr::null(), 0),
        };
        let fec_flag = c_int::from(fec);
        let decoded = unsafe {
            sys::opus_decode(
                self.inner.as_ptr(),
                data_ptr,
                data_len,
                out.as_mut_ptr(),
                frame_size,
                fec_flag,
            )
        };
        if decoded < 0 {
            return Err(AudioCodecError::Decode);
        }
        let decoded = usize::try_from(decoded).map_err(|_| AudioCodecError::Decode)?;
        let total = decoded
            .checked_mul(channels)
            .ok_or(AudioCodecError::Decode)?;
        assert!(total <= out_len);
        Ok(total)
    }

    pub fn dred_parse(
        &mut self,
        packet: &[u8],
        max_recover_samples: usize,
    ) -> Result<usize, AudioCodecError> {
        validate_packet(packet)?;
        let max_dred = sys::opus_int32::try_from(max_recover_samples.min(DRED_RECOVER_SAMPLES_MAX))
            .expect("bounded DRED recovery length must fit opus_int32");
        let mut dred_end: c_int = 0;
        let available = unsafe {
            sys::opus_dred_parse(
                self.dred_decoder.as_ptr(),
                self.dred_state.as_ptr(),
                packet.as_ptr(),
                sys::opus_int32::try_from(packet.len())
                    .expect("validated Opus packet length must fit opus_int32"),
                max_dred,
                sys::opus_int32::try_from(SAMPLE_RATE_HZ)
                    .expect("Opus sample rate must fit opus_int32"),
                &mut dred_end,
                0,
            )
        };
        if available < 0 {
            return Err(AudioCodecError::DredParse);
        }
        usize::try_from(available).map_err(|_| AudioCodecError::DredParse)
    }

    pub fn decode_dred(
        &mut self,
        dred_offset_samples: usize,
        out: &mut [i16],
    ) -> Result<usize, AudioCodecError> {
        let out_len = out.len();
        if out_len < self.samples_per_frame {
            return Err(AudioCodecError::OutputTooSmall {
                len: out_len,
                need: self.samples_per_frame,
            });
        }
        if dred_offset_samples > DRED_RECOVER_SAMPLES_MAX {
            return Err(AudioCodecError::DredOffsetOutOfRange {
                samples: dred_offset_samples,
            });
        }
        assert!(out_len >= self.samples_per_frame);
        assert!(dred_offset_samples <= DRED_RECOVER_SAMPLES_MAX);
        let channels = usize::from(self.channels.count());
        assert!(channels >= 1);
        let frame_size = sys::opus_int32::try_from(self.samples_per_frame / channels)
            .expect("bounded DRED frame size must fit opus_int32");
        let offset = sys::opus_int32::try_from(dred_offset_samples)
            .expect("validated DRED offset must fit opus_int32");
        let decoded = unsafe {
            sys::opus_decoder_dred_decode(
                self.inner.as_ptr(),
                self.dred_state.as_ptr(),
                offset,
                out.as_mut_ptr(),
                frame_size,
            )
        };
        if decoded < 0 {
            return Err(AudioCodecError::DredDecode);
        }
        let decoded = usize::try_from(decoded).map_err(|_| AudioCodecError::DredDecode)?;
        let total = decoded
            .checked_mul(channels)
            .ok_or(AudioCodecError::DredDecode)?;
        assert!(total <= out_len);
        Ok(total)
    }
}

pub fn opus_packet_samples_per_channel(packet: &[u8]) -> Result<usize, AudioCodecError> {
    validate_packet(packet)?;
    let len = sys::opus_int32::try_from(packet.len())
        .expect("validated Opus packet length must fit opus_int32");
    let sample_rate =
        sys::opus_int32::try_from(SAMPLE_RATE_HZ).expect("Opus sample rate must fit opus_int32");
    let samples = unsafe { sys::opus_packet_get_nb_samples(packet.as_ptr(), len, sample_rate) };
    if samples <= 0 {
        return Err(AudioCodecError::PacketDurationUnreadable);
    }
    Ok(usize::try_from(samples).expect("positive Opus sample count must fit usize"))
}

pub fn opus_packet_has_lbrr(packet: &[u8]) -> bool {
    if validate_packet(packet).is_err() {
        return false;
    }
    let len = sys::opus_int32::try_from(packet.len())
        .expect("validated Opus packet length must fit opus_int32");
    let present = unsafe { sys::opus_packet_has_lbrr(packet.as_ptr(), len) };
    present == 1
}

fn validate_packet(packet: &[u8]) -> Result<(), AudioCodecError> {
    if packet.is_empty() {
        return Err(AudioCodecError::EmptyPacket);
    }
    if packet.len() > OPUS_PACKET_LEN_MAX {
        return Err(AudioCodecError::PacketTooLarge {
            len: packet.len(),
            limit: OPUS_PACKET_LEN_MAX,
        });
    }
    assert!(!packet.is_empty());
    assert!(packet.len() <= OPUS_PACKET_LEN_MAX);
    Ok(())
}

impl Drop for OpusDecoder {
    fn drop(&mut self) {
        unsafe {
            sys::opus_dred_free(self.dred_state.as_ptr());
            sys::opus_dred_decoder_destroy(self.dred_decoder.as_ptr());
            sys::opus_decoder_destroy(self.inner.as_ptr());
        }
    }
}
