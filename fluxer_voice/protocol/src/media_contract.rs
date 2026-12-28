// SPDX-License-Identifier: AGPL-3.0-or-later

pub const VOICE_VIDEO_CODEC_COUNT: usize = 5;
pub const VOICE_CODEC_ADVERTISEMENTS_MAX: usize = VOICE_VIDEO_CODEC_COUNT + 1;
pub const VOICE_CODEC_PRIORITY_MIN: u32 = 1_000;
pub const VOICE_CODEC_PRIORITY_MAX: u32 = 100_000;
pub const VOICE_CODEC_PRIORITY_STEP: u32 = 1_000;
pub const VOICE_MICROPHONE_BITRATE_BPS_DEFAULT: u32 = 64_000;
pub const VOICE_OPUS_BITRATE_BPS_MAX: u32 = 510_000;
pub const VOICE_OPUS_PRIORITY: u32 = 1_000;
pub const VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX: usize = 4 * 1024 * 1024;
pub const VOICE_VIDEO_PROTECTION_OVERHEAD_BYTES_MAX: usize = 83;
pub const VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX: usize =
    VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX + VOICE_VIDEO_PROTECTION_OVERHEAD_BYTES_MAX;

pub const ACTIVE_MICROPHONE_DECODERS_MAX: usize = 256;
pub const ACTIVE_SCREEN_AUDIO_DECODERS_MAX: usize = 64;
pub const ACTIVE_AUDIO_DECODERS_MAX: usize =
    ACTIVE_MICROPHONE_DECODERS_MAX + ACTIVE_SCREEN_AUDIO_DECODERS_MAX;
pub const ACTIVE_VIDEO_DECODERS_MAX: usize = 64;
pub const ACTIVE_REMOTE_DECODERS_MAX: usize = ACTIVE_AUDIO_DECODERS_MAX + ACTIVE_VIDEO_DECODERS_MAX;
pub const RETIRED_VIDEO_DECODE_WORKERS_MAX: usize = 8;
pub const STREAM_STATS_MAX: usize = ACTIVE_REMOTE_DECODERS_MAX + RETIRED_VIDEO_DECODE_WORKERS_MAX;
pub const E2EE_ACTIVE_MEDIA_QUERY_PARTICIPANTS_MAX: usize = ACTIVE_REMOTE_DECODERS_MAX + 1;
pub const PARTICIPANT_RECOGNITION_BATCH_MAX: usize = 1_024;

pub const RTP_DYNAMIC_PAYLOAD_TYPE_MIN: u8 = 96;
pub const RTP_PAYLOAD_TYPE_MAX: u8 = 0x7f;
pub const RTP_PROBE_PAYLOAD_TYPE: u8 = 96;
pub const RTP_VIDEO_PAYLOAD_TYPE: u8 = 0x65;
pub const RTP_AUDIO_RED_PAYLOAD_TYPE: u8 = 122;
pub const RTP_VIDEO_FEC_PAYLOAD_TYPE: u8 = 111;
pub const AUDIO_PAYLOAD_TYPE: u8 = 0x78;
pub const RTP_VERSION: u8 = 2;
pub const RTP_HEADER_MIN_LEN: usize = 12;
pub const RTP_CSRC_COUNT_MAX: usize = 15;
pub const RTP_ONE_BYTE_EXTENSION_PROFILE: u16 = 0xBEDE;
pub const RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX: usize = 3;
pub const RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX: usize = 16;
const RTP_ONE_BYTE_EXTENSION_PAYLOAD_LEN_MAX: usize =
    RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX * (1 + RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX);
pub const RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX: usize = RTP_HEADER_MIN_LEN
    + RTP_CSRC_COUNT_MAX * size_of::<u32>()
    + 4
    + RTP_ONE_BYTE_EXTENSION_PAYLOAD_LEN_MAX.div_ceil(4) * 4;
pub const RTP_AUDIO_LEVEL_EXTENSION_ID: u8 = 1;
pub const RTP_TRANSPORT_CC_EXTENSION_ID: u8 = 5;
pub const RTP_TRANSPORT_CC_EXTENSION_LEN: usize = 2;
pub const RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID: u8 = 6;
pub const RTP_RID_EXTENSION_ID: u8 = 11;
pub const RTP_REPAIRED_RID_EXTENSION_ID: u8 = 12;
pub const RTP_RETRANSMIT_CACHE_CAP: usize = 1024;
pub const RTX_TRACKED_SSRC_MAX: usize = 8;
pub const AUDIO_RED_TIMESTAMP_OFFSET: u16 = 960;
pub const AUDIO_RED_BLOCK_LEN_MAX: usize = 1023;
pub const AUDIO_RED_PAYLOAD_LEN_MAX: usize = 5 + AUDIO_RED_BLOCK_LEN_MAX * 2;

pub const RTCP_TRANSPORT_CC_STATUS_MAX: usize = 512;
pub const RTCP_REPORTS_MAX: usize = 31;
pub const RTCP_FEEDBACK_MAX: usize = 64;
pub const RTCP_NACK_SEQUENCES_MAX: usize = 64;
pub const RTCP_CUMULATIVE_LOST_MIN: i32 = -0x0080_0000;
pub const RTCP_CUMULATIVE_LOST_MAX: i32 = 0x007F_FFFF;

pub const DATAGRAM_MEDIA: u8 = 0x00;
pub const DATAGRAM_RTX: u8 = 0x01;
pub const DATAGRAM_RTCP: u8 = 0x02;
pub const DATAGRAM_FEC: u8 = 0x04;
pub const STREAM_KEYFRAME: u8 = 0x03;
pub const CONTROL_REQUEST_KEYFRAME: u8 = 0x03;
pub const CONTROL_CLIENT_SETUP: u8 = 0x04;
pub const CONTROL_SERVER_SETUP: u8 = 0x05;
pub const CONTROL_EARLY_CLIENT_SETUP: u8 = 0x06;
pub const CONTROL_DIRECT_HELLO: u8 = 0x07;
pub const CONTROL_DIRECT_HELLO_ACK: u8 = 0x08;
pub const CONTROL_DIRECT_WANTS: u8 = 0x09;
pub const MEDIA_DATAGRAM_LEN_MAX: usize = 1150;
pub const MEDIA_DATAGRAM_KIND_LEN: usize = 1;
pub const VOICE_VIDEO_RTP_PAYLOAD_PREFIX_LEN_MAX: usize = 3;
pub const VOICE_VIDEO_RTP_FRAGMENT_BYTES_MIN: usize = MEDIA_DATAGRAM_LEN_MAX
    - MEDIA_DATAGRAM_KIND_LEN
    - RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX
    - VOICE_VIDEO_RTP_PAYLOAD_PREFIX_LEN_MAX;
pub const VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX: usize =
    VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX.div_ceil(VOICE_VIDEO_RTP_FRAGMENT_BYTES_MIN);
pub const VOICE_KEYFRAME_STREAM_PACKETS_MAX: usize = VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX;
pub const KEYFRAME_STREAM_PACKET_LEN_MAX: usize = MEDIA_DATAGRAM_LEN_MAX - MEDIA_DATAGRAM_KIND_LEN;
pub const KEYFRAME_STREAM_LEN_MAX: usize =
    1 + 4 + 8 + VOICE_KEYFRAME_STREAM_PACKETS_MAX * (8 + KEYFRAME_STREAM_PACKET_LEN_MAX);
pub const KEYFRAME_GROUP_ID_MAX: u32 = u32::MAX;
pub const CONTROL_MESSAGE_LEN_MAX: usize = 4096;

const _: () = assert!(RTP_CSRC_COUNT_MAX == 0x0F);
const _: () = assert!(RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX == 128);
const _: () = assert!(VOICE_VIDEO_RTP_FRAGMENT_BYTES_MIN == 1018);
const _: () = assert!(VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX == 4121);

pub const VOICE_VIDEO_CODECS: [VoiceVideoCodecReference; VOICE_VIDEO_CODEC_COUNT] = [
    VoiceVideoCodecReference::new("AV1", "av1", 5, 1_000, RTP_VIDEO_PAYLOAD_TYPE, 102),
    VoiceVideoCodecReference::new("H265", "h265", 4, 2_000, 103, 104),
    VoiceVideoCodecReference::new("H264", "h264", 3, 3_000, 105, 106),
    VoiceVideoCodecReference::new("VP8", "vp8", 1, 4_000, 107, 108),
    VoiceVideoCodecReference::new("VP9", "vp9", 2, 5_000, 109, 110),
];

pub struct VoiceVideoCodecReference {
    pub protocol_name: &'static str,
    pub internal_name: &'static str,
    pub codec_id: u8,
    pub priority: u32,
    pub payload_type: u8,
    pub rtx_payload_type: u8,
}

impl VoiceVideoCodecReference {
    const fn new(
        protocol_name: &'static str,
        internal_name: &'static str,
        codec_id: u8,
        priority: u32,
        payload_type: u8,
        rtx_payload_type: u8,
    ) -> Self {
        Self {
            protocol_name,
            internal_name,
            codec_id,
            priority,
            payload_type,
            rtx_payload_type,
        }
    }
}
