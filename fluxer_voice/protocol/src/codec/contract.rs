// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    RTP_AUDIO_RED_PAYLOAD_TYPE, RTP_DYNAMIC_PAYLOAD_TYPE_MIN, RTP_PAYLOAD_TYPE_MAX,
    RTP_PROBE_PAYLOAD_TYPE, VOICE_CODEC_ADVERTISEMENTS_MAX, VOICE_CODEC_PRIORITY_MAX,
    VOICE_CODEC_PRIORITY_MIN, VOICE_CODEC_PRIORITY_STEP, VOICE_OPUS_PRIORITY,
};
use crate::video_rtp::codec::VideoRtpCodec;

const PAYLOAD_TYPE_TABLE_LEN: usize = RTP_PAYLOAD_TYPE_MAX as usize + 1;

pub const fn codec_advertisement_count_is_valid(count: usize) -> bool {
    count > 0 && count <= VOICE_CODEC_ADVERTISEMENTS_MAX
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CodecAdvertisement<'a> {
    pub name: &'a str,
    pub media_type: &'a str,
    pub priority: u32,
    pub payload_type: u32,
    pub rtx_payload_type: Option<u32>,
    pub encode: Option<bool>,
    pub decode: Option<bool>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoPayloadMapping {
    pub media_payload_type: u8,
    pub rtx_payload_type: Option<u8>,
    pub encode: bool,
    pub decode: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoPayloadTypes {
    pub primary: u8,
    pub rtx: Option<u8>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VoiceCodecMappings {
    opus_payload_type: u8,
    video: [Option<VideoPayloadMapping>; VideoRtpCodec::COUNT],
    video_count: u8,
}

const _: () = assert!(core::mem::size_of::<VoiceCodecMappings>() <= 64);

impl VoiceCodecMappings {
    fn empty() -> Self {
        Self {
            opus_payload_type: 0,
            video: [None; VideoRtpCodec::COUNT],
            video_count: 0,
        }
    }

    pub const fn opus_payload_type(&self) -> u8 {
        self.opus_payload_type
    }

    pub const fn has_video(&self) -> bool {
        self.video_count != 0
    }

    pub const fn video_count(&self) -> usize {
        self.video_count as usize
    }

    pub fn encodes_video(&self) -> bool {
        self.video.iter().flatten().any(|mapping| mapping.encode)
    }

    pub fn video(&self, codec: VideoRtpCodec) -> Option<VideoPayloadMapping> {
        self.video[codec.index()]
    }

    pub fn send_video_payload_types(&self, codec: VideoRtpCodec) -> Option<VideoPayloadTypes> {
        let mapping = self.video(codec)?;
        if !mapping.encode {
            return None;
        }
        Some(VideoPayloadTypes {
            primary: mapping.media_payload_type,
            rtx: mapping.rtx_payload_type,
        })
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CodecAdvertisementError {
    Empty,
    TooMany,
    InvalidIdentity,
    InvalidPriority,
    DuplicatePriority,
    InvalidPayloadType,
    ReservedPayloadType,
    DuplicatePayloadType,
    DuplicateCodec,
    InvalidCapabilities,
    InvalidOpusPriority,
    AudioRtx,
    MissingOpus,
}

impl core::fmt::Display for CodecAdvertisementError {
    fn fmt(&self, formatter: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        formatter.write_str(match self {
            Self::Empty => "codec advertisement list must be non-empty",
            Self::TooMany => "codec advertisement list exceeds its bounded maximum",
            Self::InvalidIdentity => "codec advertisement identity is unsupported or non-canonical",
            Self::InvalidPriority => "codec priority is out of range or not a multiple of 1000",
            Self::DuplicatePriority => "codec priority must be unique per media type",
            Self::InvalidPayloadType => "codec RTP payload type must be dynamic",
            Self::ReservedPayloadType => "codec RTP payload type is reserved",
            Self::DuplicatePayloadType => "codec RTP payload types must be globally unique",
            Self::DuplicateCodec => "codec advertisement identity must be unique",
            Self::InvalidCapabilities => {
                "codec must support its required encode and decode directions"
            }
            Self::InvalidOpusPriority => "Opus priority must be 1000",
            Self::AudioRtx => "audio codecs must not advertise RTX",
            Self::MissingOpus => "codec advertisement list must contain Opus",
        })
    }
}

impl std::error::Error for CodecAdvertisementError {}

struct CodecAdvertisementAccumulator {
    mappings: VoiceCodecMappings,
    claimed_payload_types: [bool; PAYLOAD_TYPE_TABLE_LEN],
    audio_priorities: [u32; VOICE_CODEC_ADVERTISEMENTS_MAX],
    video_priorities: [u32; VOICE_CODEC_ADVERTISEMENTS_MAX],
}

impl CodecAdvertisementAccumulator {
    fn empty() -> Self {
        Self {
            mappings: VoiceCodecMappings::empty(),
            claimed_payload_types: [false; PAYLOAD_TYPE_TABLE_LEN],
            audio_priorities: [0u32; VOICE_CODEC_ADVERTISEMENTS_MAX],
            video_priorities: [0u32; VOICE_CODEC_ADVERTISEMENTS_MAX],
        }
    }
}

pub fn validate_codec_advertisements<'a>(
    advertisements: impl IntoIterator<Item = CodecAdvertisement<'a>>,
) -> Result<VoiceCodecMappings, CodecAdvertisementError> {
    let mut accumulator = CodecAdvertisementAccumulator::empty();
    let mut count = 0usize;
    for advertisement in advertisements {
        if count == VOICE_CODEC_ADVERTISEMENTS_MAX {
            return Err(CodecAdvertisementError::TooMany);
        }
        count += 1;
        add_advertisement(&mut accumulator, advertisement)?;
    }
    if count == 0 {
        return Err(CodecAdvertisementError::Empty);
    }
    if accumulator.mappings.opus_payload_type == 0 {
        return Err(CodecAdvertisementError::MissingOpus);
    }
    assert!(accumulator.mappings.video_count as usize <= VideoRtpCodec::COUNT);
    Ok(accumulator.mappings)
}

fn add_advertisement(
    accumulator: &mut CodecAdvertisementAccumulator,
    advertisement: CodecAdvertisement<'_>,
) -> Result<(), CodecAdvertisementError> {
    validate_priority(advertisement.priority)?;
    match (advertisement.media_type, advertisement.name) {
        ("audio", "opus") => add_opus(accumulator, advertisement),
        ("video", name) => {
            let codec = VideoRtpCodec::from_protocol_name(name)
                .ok_or(CodecAdvertisementError::InvalidIdentity)?;
            add_video(accumulator, codec, advertisement)
        }
        _ => Err(CodecAdvertisementError::InvalidIdentity),
    }
}

fn add_opus(
    accumulator: &mut CodecAdvertisementAccumulator,
    advertisement: CodecAdvertisement<'_>,
) -> Result<(), CodecAdvertisementError> {
    if accumulator.mappings.opus_payload_type != 0 {
        return Err(CodecAdvertisementError::DuplicateCodec);
    }
    if advertisement.priority != VOICE_OPUS_PRIORITY {
        return Err(CodecAdvertisementError::InvalidOpusPriority);
    }
    if advertisement.rtx_payload_type.is_some() {
        return Err(CodecAdvertisementError::AudioRtx);
    }
    if advertisement.encode == Some(false) || advertisement.decode == Some(false) {
        return Err(CodecAdvertisementError::InvalidCapabilities);
    }
    let payload_type = validate_payload_type(advertisement.payload_type)?;
    claim_priority(&mut accumulator.audio_priorities, advertisement.priority)?;
    claim_payload_type(&mut accumulator.claimed_payload_types, payload_type)?;
    accumulator.mappings.opus_payload_type = payload_type;
    Ok(())
}

fn add_video(
    accumulator: &mut CodecAdvertisementAccumulator,
    codec: VideoRtpCodec,
    advertisement: CodecAdvertisement<'_>,
) -> Result<(), CodecAdvertisementError> {
    if accumulator.mappings.video(codec).is_some() {
        return Err(CodecAdvertisementError::DuplicateCodec);
    }
    let encode = advertisement.encode.unwrap_or(true);
    let decode = advertisement.decode.unwrap_or(true);
    if !encode && !decode {
        return Err(CodecAdvertisementError::InvalidCapabilities);
    }
    let media_payload_type = validate_payload_type(advertisement.payload_type)?;
    claim_priority(&mut accumulator.video_priorities, advertisement.priority)?;
    claim_payload_type(&mut accumulator.claimed_payload_types, media_payload_type)?;
    let rtx_payload_type = match advertisement.rtx_payload_type {
        Some(value) => {
            let payload_type = validate_payload_type(value)?;
            claim_payload_type(&mut accumulator.claimed_payload_types, payload_type)?;
            Some(payload_type)
        }
        None => None,
    };
    install_video_mapping(
        &mut accumulator.mappings,
        codec,
        VideoPayloadMapping {
            media_payload_type,
            rtx_payload_type,
            encode,
            decode,
        },
    );
    Ok(())
}

fn install_video_mapping(
    mappings: &mut VoiceCodecMappings,
    codec: VideoRtpCodec,
    mapping: VideoPayloadMapping,
) {
    assert!(mappings.video(codec).is_none());
    assert_ne!(Some(mapping.media_payload_type), mapping.rtx_payload_type);
    mappings.video[codec.index()] = Some(mapping);
    mappings.video_count += 1;
    assert!(mappings.video(codec).is_some());
    assert!(mappings.video_count as usize <= VideoRtpCodec::COUNT);
}

fn validate_priority(priority: u32) -> Result<(), CodecAdvertisementError> {
    if !(VOICE_CODEC_PRIORITY_MIN..=VOICE_CODEC_PRIORITY_MAX).contains(&priority) {
        return Err(CodecAdvertisementError::InvalidPriority);
    }
    if !priority.is_multiple_of(VOICE_CODEC_PRIORITY_STEP) {
        return Err(CodecAdvertisementError::InvalidPriority);
    }
    Ok(())
}

fn claim_priority(
    priorities: &mut [u32; VOICE_CODEC_ADVERTISEMENTS_MAX],
    priority: u32,
) -> Result<(), CodecAdvertisementError> {
    if priorities.contains(&priority) {
        return Err(CodecAdvertisementError::DuplicatePriority);
    }
    let slot = priorities
        .iter_mut()
        .find(|value| **value == 0)
        .ok_or(CodecAdvertisementError::TooMany)?;
    *slot = priority;
    Ok(())
}

fn validate_payload_type(value: u32) -> Result<u8, CodecAdvertisementError> {
    let payload_type =
        u8::try_from(value).map_err(|_| CodecAdvertisementError::InvalidPayloadType)?;
    if !(RTP_DYNAMIC_PAYLOAD_TYPE_MIN..=RTP_PAYLOAD_TYPE_MAX).contains(&payload_type) {
        return Err(CodecAdvertisementError::InvalidPayloadType);
    }
    if payload_type == RTP_PROBE_PAYLOAD_TYPE || payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE {
        return Err(CodecAdvertisementError::ReservedPayloadType);
    }
    Ok(payload_type)
}

fn claim_payload_type(
    claimed: &mut [bool; PAYLOAD_TYPE_TABLE_LEN],
    payload_type: u8,
) -> Result<(), CodecAdvertisementError> {
    let slot = &mut claimed[usize::from(payload_type)];
    if *slot {
        return Err(CodecAdvertisementError::DuplicatePayloadType);
    }
    *slot = true;
    Ok(())
}
