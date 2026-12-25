// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::voice::{
    OPUS_PACKET_BYTES_MAX, OpusSettings, PACKET_LOSS_PERC_MIN, inband_fec_for,
};

use super::protocol::VoiceProcessingMode;
use super::pump::{MicEncodeError, MicEncoder, MicEncoderConfig, MicEncoders};
use crate::audio::opus::{
    AudioChannels, BITRATE_BPS_MAX, BITRATE_BPS_MIN, CaptureEncoder, OpusEncodeOutcome,
    OpusEncoderConfig,
};

pub struct OpusMicEncoders;

impl MicEncoders for OpusMicEncoders {
    fn create(&mut self, config: MicEncoderConfig) -> Option<Box<dyn MicEncoder>> {
        let encoder: Box<dyn MicEncoder> = Box::new(OpusMicEncoder::open(config)?);
        Some(encoder)
    }
}

impl OpusMicEncoder {
    fn open(config: MicEncoderConfig) -> Option<Self> {
        let channels = match config.channels {
            1 => AudioChannels::Mono,
            2 => AudioChannels::Stereo,
            _ => return None,
        };
        let ceiling = config.bitrate_bps.clamp(BITRATE_BPS_MIN, BITRATE_BPS_MAX);
        let music = config.processing_mode == VoiceProcessingMode::Studio;
        let mut opus = if music {
            OpusEncoderConfig::music(channels, ceiling)
        } else {
            OpusEncoderConfig::voice(channels, ceiling)
        };
        opus.dtx = false;
        opus.packet_loss_perc = PACKET_LOSS_PERC_MIN;
        let mut encoder = CaptureEncoder::new(opus).ok()?;
        encoder
            .encoder_mut()
            .set_inband_fec(inband_fec_for(ceiling))
            .ok()?;
        Some(Self {
            encoder,
            ceiling,
            music,
        })
    }
}

struct OpusMicEncoder {
    encoder: CaptureEncoder,
    ceiling: u32,
    music: bool,
}

impl MicEncoder for OpusMicEncoder {
    fn encode(
        &mut self,
        pcm: &[f32],
        packet: &mut [u8; OPUS_PACKET_BYTES_MAX],
    ) -> Result<Option<usize>, MicEncodeError> {
        let mut written = None;
        self.encoder
            .push_10ms(pcm, |outcome| {
                let (OpusEncodeOutcome::Transmit { packet: encoded }
                | OpusEncodeOutcome::Discontinuous { packet: encoded }) = outcome;
                if encoded.len() <= packet.len() {
                    packet[..encoded.len()].copy_from_slice(encoded);
                    written = Some(encoded.len());
                }
            })
            .map_err(|_| MicEncodeError)?;
        Ok(written)
    }

    fn set_bitrate(&mut self, bps: u32) {
        let bps = bps.clamp(BITRATE_BPS_MIN, self.ceiling);
        let encoder = self.encoder.encoder_mut();
        let _ = encoder.set_bitrate(bps);
        let _ = encoder.set_inband_fec(inband_fec_for(bps));
    }

    fn apply(&mut self, settings: OpusSettings) {
        let encoder = self.encoder.encoder_mut();
        let _ = encoder.set_complexity(settings.complexity);
        let _ = encoder.set_packet_loss_perc(settings.packet_loss_perc);
        let _ = encoder.set_dtx(settings.dtx && !self.music);
    }

    fn set_ceiling(&mut self, bps: u32) {
        self.ceiling = bps.clamp(BITRATE_BPS_MIN, BITRATE_BPS_MAX);
        assert!(self.ceiling >= BITRATE_BPS_MIN);
        assert!(self.ceiling <= BITRATE_BPS_MAX);
    }

    fn reset(&mut self) {
        self.encoder.reset_frame();
        let _ = self.encoder.encoder_mut().reset();
    }
}
