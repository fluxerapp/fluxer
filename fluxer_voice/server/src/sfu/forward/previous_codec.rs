// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::{Duration, Instant};

use fluxer_voice_protocol::codec::contract::VoiceCodecMappings;

use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;

use crate::sfu::session::{MediaCodec, Session, TrackSource};

pub(crate) const PREVIOUS_CODEC_WINDOW: Duration = Duration::from_millis(1_500);
const PREVIOUS_CODEC_LAYERS_MAX: usize = 16;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct LayerCodec {
    ssrc: u32,
    rtx_ssrc: u32,
    codec: Option<MediaCodec>,
}

pub(super) fn layer_codecs(session: &Session) -> Vec<LayerCodec> {
    [TrackSource::Camera, TrackSource::ScreenVideo]
        .into_iter()
        .flat_map(|source| {
            session
                .all_video_layers(source)
                .map(move |layer| LayerCodec {
                    ssrc: layer.ssrc,
                    rtx_ssrc: layer.rtx_ssrc,
                    codec: session.codec_for_rid(source, Some(&layer.rid)),
                })
        })
        .collect()
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct PreviousLayerCodec {
    ssrc: u32,
    rtx_ssrc: u32,
    codec: VideoRtpCodec,
    payload_type: u8,
    rtx_payload_type: Option<u8>,
    until: Instant,
    superseded: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PreviousCodecIngress {
    Forward(VideoRtpCodec),
    Drop,
}

#[derive(Debug, Clone, Default)]
pub(super) struct PreviousVideoCodecs {
    generation: u64,
    layers: Vec<PreviousLayerCodec>,
}

impl PreviousVideoCodecs {
    pub(super) fn record(
        &mut self,
        session: &Session,
        codecs: &VoiceCodecMappings,
        before: &[LayerCodec],
        now: Instant,
    ) {
        if self.generation != session.generation {
            self.generation = session.generation;
            self.layers.clear();
        }
        self.layers.retain(|layer| now < layer.until);
        let after = layer_codecs(session);
        for previous in before {
            let Some(MediaCodec::Video(codec)) = previous.codec else {
                continue;
            };
            let Some(current) = after.iter().find(|layer| layer.ssrc == previous.ssrc) else {
                continue;
            };
            if current.codec.is_none() || current.codec == previous.codec {
                continue;
            }
            let Some(mapping) = codecs.video(codec) else {
                continue;
            };
            self.layers.retain(|layer| layer.ssrc != previous.ssrc);
            if self.layers.len() == PREVIOUS_CODEC_LAYERS_MAX {
                self.layers.remove(0);
            }
            self.layers.push(PreviousLayerCodec {
                ssrc: previous.ssrc,
                rtx_ssrc: previous.rtx_ssrc,
                codec,
                payload_type: mapping.media_payload_type,
                rtx_payload_type: mapping.rtx_payload_type,
                until: now + PREVIOUS_CODEC_WINDOW,
                superseded: false,
            });
        }
        assert!(self.layers.len() <= PREVIOUS_CODEC_LAYERS_MAX);
    }

    pub(super) fn is_empty(&self) -> bool {
        self.layers.is_empty()
    }

    pub(super) fn media_ingress(
        &self,
        generation: u64,
        ssrc: u32,
        payload_type: u8,
        now: Instant,
    ) -> Option<PreviousCodecIngress> {
        if self.generation != generation {
            return None;
        }
        let layer = self.layers.iter().find(|layer| {
            now < layer.until && layer.ssrc == ssrc && layer.payload_type == payload_type
        })?;
        Some(if layer.superseded {
            PreviousCodecIngress::Drop
        } else {
            PreviousCodecIngress::Forward(layer.codec)
        })
    }

    pub(super) fn supersede(&mut self, ssrc: u32) {
        for layer in &mut self.layers {
            if layer.ssrc == ssrc {
                layer.superseded = true;
            }
        }
    }

    pub(super) fn accepts(
        &self,
        generation: u64,
        ssrc: u32,
        payload_type: u8,
        now: Instant,
    ) -> bool {
        self.generation == generation
            && self.layers.iter().any(|layer| {
                now < layer.until
                    && ((layer.ssrc == ssrc && layer.payload_type == payload_type)
                        || (layer.rtx_ssrc != 0
                            && layer.rtx_ssrc == ssrc
                            && layer.rtx_payload_type == Some(payload_type)))
            })
    }
}
