// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    CONTROL_MESSAGE_LEN_MAX, KEYFRAME_GROUP_ID_MAX, KEYFRAME_STREAM_LEN_MAX,
    KEYFRAME_STREAM_PACKET_LEN_MAX, MEDIA_DATAGRAM_KIND_LEN, MEDIA_DATAGRAM_LEN_MAX,
    VOICE_KEYFRAME_STREAM_PACKETS_MAX,
};
pub use crate::quic::protocol::{
    CONTROL_CLIENT_SETUP_TOKEN_LEN_MAX, MEDIA_DATAGRAM_TRANSPORT_LEN_MIN,
};
use crate::quic::protocol::{MediaControlKind, MediaDatagramKind, MediaStreamKind};
use crate::signalling::{
    VOICE_CONNECT_TOKEN_BYTES, VOICE_EARLY_MEDIA_BINDING_BYTES, VOICE_EARLY_MEDIA_TOKEN_LEN_MAX,
    VOICE_MEDIA_CAPABILITIES_REQUIRED, VOICE_MEDIA_CAPABILITIES_SUPPORTED,
};
use bytes::{Buf, BufMut, Bytes, BytesMut};
use zeroize::{Zeroize, Zeroizing};

const RTP_HEADER_LEN_MIN: usize = 12;
const RTP_VERSION: u8 = 2;

pub const CONTROL_FRAME_PREFIX_LEN_MAX: usize = 8;
pub const CONTROL_FRAME_LEN_MAX: usize = CONTROL_FRAME_PREFIX_LEN_MAX + CONTROL_MESSAGE_LEN_MAX;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MediaDatagram {
    Media(Bytes),
    Rtx(Bytes),
    Rtcp(Bytes),
    Fec(Bytes),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct KeyframeStreamHeader {
    pub ssrc: u32,
    pub group_id: u32,
}

pub type EarlyMediaBinding = [u8; VOICE_EARLY_MEDIA_BINDING_BYTES];

pub enum ClientSetupCredential {
    ConnectToken(Zeroizing<Vec<u8>>),
    VoiceToken {
        binding: Zeroizing<EarlyMediaBinding>,
        token: Zeroizing<Vec<u8>>,
    },
}

impl ClientSetupCredential {
    pub fn len(&self) -> usize {
        match self {
            Self::ConnectToken(token) | Self::VoiceToken { token, .. } => token.len(),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

pub struct DecodedClientSetup {
    pub capabilities: u64,
    pub credential: ClientSetupCredential,
}

impl std::fmt::Debug for DecodedClientSetup {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let kind = match self.credential {
            ClientSetupCredential::ConnectToken(_) => "connect_token",
            ClientSetupCredential::VoiceToken { .. } => "voice_token",
        };
        formatter
            .debug_struct("DecodedClientSetup")
            .field("capabilities", &self.capabilities)
            .field("credential", &kind)
            .field("credential_len", &self.credential.len())
            .finish()
    }
}

pub(crate) struct ControlFrameBounds {
    pub(crate) prefix_len: usize,
    pub(crate) frame_len: usize,
}

pub struct ClientSetupFrameDecoder {
    buffer: Option<BytesMut>,
    state: ClientSetupDecoderState,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ClientSetupDecoderState {
    Reading,
    Decoded,
    Terminal,
}

impl ClientSetupFrameDecoder {
    pub fn new() -> Self {
        Self {
            buffer: Some(BytesMut::with_capacity(CONTROL_FRAME_LEN_MAX)),
            state: ClientSetupDecoderState::Reading,
        }
    }

    pub fn buffered_len(&self) -> usize {
        self.buffer().len()
    }

    pub fn read_capacity(&self) -> usize {
        assert!(self.state == ClientSetupDecoderState::Reading);
        let remaining = CONTROL_FRAME_LEN_MAX
            .checked_sub(self.buffer().len())
            .expect("client setup frame buffer remains bounded");
        assert!(remaining > 0);
        remaining
    }

    pub fn extend_from_slice(&mut self, chunk: &[u8]) -> Result<(), FramingError> {
        assert!(self.state == ClientSetupDecoderState::Reading);
        if chunk.is_empty() {
            self.scrub_all();
            self.state = ClientSetupDecoderState::Terminal;
            return Err(FramingError::Empty);
        }
        let len = match self.buffer().len().checked_add(chunk.len()) {
            Some(len) => len,
            None => {
                self.scrub_all();
                self.state = ClientSetupDecoderState::Terminal;
                return Err(FramingError::LengthOverflow);
            }
        };
        if len > CONTROL_FRAME_LEN_MAX {
            self.scrub_all();
            self.state = ClientSetupDecoderState::Terminal;
            return Err(FramingError::FrameTooLarge {
                len,
                limit: CONTROL_FRAME_LEN_MAX,
            });
        }
        self.buffer_mut().extend_from_slice(chunk);
        assert_eq!(self.buffer().len(), len);
        Ok(())
    }

    pub fn try_decode(&mut self) -> Result<Option<DecodedClientSetup>, FramingError> {
        assert!(self.state == ClientSetupDecoderState::Reading);
        let bounds = match control_frame_bounds(self.buffer()) {
            Ok(Some(bounds)) => bounds,
            Ok(None) => return Ok(None),
            Err(error) => {
                self.scrub_all();
                self.state = ClientSetupDecoderState::Terminal;
                return Err(error);
            }
        };
        let setup = match decode_client_setup_payload(
            &self.buffer()[bounds.prefix_len..bounds.frame_len],
        ) {
            Ok(setup) => setup,
            Err(error) => {
                self.scrub_frame(bounds.frame_len);
                self.state = ClientSetupDecoderState::Terminal;
                return Err(error);
            }
        };
        self.scrub_frame(bounds.frame_len);
        self.state = ClientSetupDecoderState::Decoded;
        Ok(Some(setup))
    }

    pub fn into_remaining(mut self) -> BytesMut {
        assert!(self.state == ClientSetupDecoderState::Decoded);
        self.buffer
            .take()
            .expect("client setup frame decoder owns its buffer")
    }

    fn buffer(&self) -> &BytesMut {
        self.buffer
            .as_ref()
            .expect("client setup frame decoder owns its buffer")
    }

    fn buffer_mut(&mut self) -> &mut BytesMut {
        self.buffer
            .as_mut()
            .expect("client setup frame decoder owns its buffer")
    }

    fn scrub_frame(&mut self, frame_len: usize) {
        assert!(frame_len > 0);
        assert!(frame_len <= self.buffer().len());
        self.buffer_mut()[..frame_len].zeroize();
        self.buffer_mut().advance(frame_len);
    }

    fn scrub_all(&mut self) {
        let buffer = self.buffer_mut();
        buffer.as_mut().zeroize();
        buffer.clear();
    }
}

impl Default for ClientSetupFrameDecoder {
    fn default() -> Self {
        Self::new()
    }
}

impl Drop for ClientSetupFrameDecoder {
    fn drop(&mut self) {
        if self.buffer.is_some() {
            self.scrub_all();
        }
    }
}

#[derive(Clone, PartialEq, Eq)]
pub enum ControlMessage {
    ClientSetup {
        capabilities: u64,
        connect_token: Bytes,
    },
    ServerSetup {
        capabilities: u64,
    },
    RequestKeyframe {
        ssrc: u32,
    },
    EarlyClientSetup {
        capabilities: u64,
        binding: EarlyMediaBinding,
        voice_token: Bytes,
    },
}

impl std::fmt::Debug for ControlMessage {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::ClientSetup {
                capabilities,
                connect_token,
            } => formatter
                .debug_struct("ClientSetup")
                .field("capabilities", capabilities)
                .field("connect_token_len", &connect_token.len())
                .finish(),
            Self::ServerSetup { capabilities } => formatter
                .debug_struct("ServerSetup")
                .field("capabilities", capabilities)
                .finish(),
            Self::RequestKeyframe { ssrc } => formatter
                .debug_struct("RequestKeyframe")
                .field("ssrc", ssrc)
                .finish(),
            Self::EarlyClientSetup {
                capabilities,
                voice_token,
                ..
            } => formatter
                .debug_struct("EarlyClientSetup")
                .field("capabilities", capabilities)
                .field("voice_token_len", &voice_token.len())
                .finish(),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum FramingError {
    #[error("empty frame")]
    Empty,
    #[error("unknown frame kind {0}")]
    UnknownKind(u8),
    #[error("truncated varint")]
    TruncatedVarint,
    #[error("truncated frame")]
    Truncated,
    #[error("frame length does not fit this platform")]
    LengthOverflow,
    #[error("frame count exceeds limit {limit}")]
    TooManyFrames { limit: usize },
    #[error("frame length {len} exceeds limit {limit}")]
    FrameTooLarge { len: usize, limit: usize },
    #[error("trailing frame data")]
    TrailingData,
    #[error("keyframe group id {value} exceeds {limit}")]
    KeyframeGroupId { value: u64, limit: u64 },
    #[error("connect token length {len} must be {expected}")]
    ConnectTokenLength { len: usize, expected: usize },
    #[error("voice token length {len} must be 1..={limit}")]
    VoiceTokenLength { len: usize, limit: usize },
    #[error("ssrc must be non-zero")]
    SsrcZero,
    #[error("keyframe stream contains an invalid RTP packet")]
    InvalidKeyframePacket,
}

pub fn write_varint(buf: &mut impl BufMut, value: u64) {
    if value < (1 << 6) {
        buf.put_u8(value as u8);
    } else if value < (1 << 14) {
        buf.put_u16(value as u16 | 0x4000);
    } else if value < (1 << 30) {
        buf.put_u32(value as u32 | 0x8000_0000);
    } else {
        assert!(value < (1 << 62), "varint out of range");
        buf.put_u64(value | 0xc000_0000_0000_0000);
    }
}

pub fn varint_len(value: u64) -> usize {
    if value < (1 << 6) {
        return 1;
    }
    if value < (1 << 14) {
        return 2;
    }
    if value < (1 << 30) {
        return 4;
    }
    assert!(value < (1 << 62), "varint out of range");
    8
}

pub fn read_varint(buf: &mut impl Buf) -> Result<u64, FramingError> {
    if buf.remaining() < 1 {
        return Err(FramingError::TruncatedVarint);
    }
    let first = buf.chunk()[0];
    let len = 1usize << (first >> 6);
    if buf.remaining() < len {
        return Err(FramingError::TruncatedVarint);
    }
    let mut value = u64::from(first & 0x3f);
    buf.advance(1);
    let mut bytes_remaining = len
        .checked_sub(1)
        .expect("QUIC varint length is at least one byte");
    while bytes_remaining > 0 {
        value = (value << 8) | u64::from(buf.get_u8());
        bytes_remaining -= 1;
    }
    Ok(value)
}

fn read_frame_len(buf: &mut impl Buf) -> Result<usize, FramingError> {
    usize::try_from(read_varint(buf)?).map_err(|_| FramingError::LengthOverflow)
}

pub fn classify_media_datagram(data: &[u8]) -> Result<(MediaDatagramKind, &[u8]), FramingError> {
    if data.len() > MEDIA_DATAGRAM_LEN_MAX {
        return Err(FramingError::FrameTooLarge {
            len: data.len(),
            limit: MEDIA_DATAGRAM_LEN_MAX,
        });
    }
    let Some((&kind, payload)) = data.split_first() else {
        return Err(FramingError::Empty);
    };
    if payload.is_empty() {
        return Err(FramingError::Empty);
    }
    match MediaDatagramKind::from_value(kind) {
        Some(kind) => Ok((kind, payload)),
        None => Err(FramingError::UnknownKind(kind)),
    }
}

pub fn decode_media_datagram(data: Bytes) -> Result<MediaDatagram, FramingError> {
    let (kind, _) = classify_media_datagram(&data)?;
    let payload = data.slice(MEDIA_DATAGRAM_KIND_LEN..);
    match kind {
        MediaDatagramKind::Rtp => Ok(MediaDatagram::Media(payload)),
        MediaDatagramKind::Rtx => Ok(MediaDatagram::Rtx(payload)),
        MediaDatagramKind::Rtcp => Ok(MediaDatagram::Rtcp(payload)),
        MediaDatagramKind::Fec => Ok(MediaDatagram::Fec(payload)),
    }
}

pub fn encode_keyframe_header(buf: &mut impl BufMut, header: &KeyframeStreamHeader) {
    assert!(header.ssrc != 0);
    buf.put_u8(MediaStreamKind::Keyframe.value());
    buf.put_u32(header.ssrc);
    write_varint(buf, u64::from(header.group_id));
}

pub fn parse_keyframe_stream(
    data: Bytes,
) -> Result<(KeyframeStreamHeader, Vec<Bytes>), FramingError> {
    let mut packets = Vec::new();
    let header = parse_keyframe_stream_into(data, &mut packets)?;
    Ok((header, packets))
}

pub fn parse_keyframe_stream_into(
    data: Bytes,
    packets: &mut Vec<Bytes>,
) -> Result<KeyframeStreamHeader, FramingError> {
    assert!(packets.is_empty());
    let result = parse_keyframe_stream_inner(data, packets);
    if result.is_err() {
        packets.clear();
    }
    result
}

pub fn read_keyframe_stream_header(
    data: &mut impl Buf,
) -> Result<KeyframeStreamHeader, FramingError> {
    if data.remaining() < 1 {
        return Err(FramingError::Empty);
    }
    let kind = data.get_u8();
    if kind != MediaStreamKind::Keyframe.value() {
        return Err(FramingError::UnknownKind(kind));
    }
    if data.remaining() < 4 {
        return Err(FramingError::Truncated);
    }
    let ssrc = data.get_u32();
    if ssrc == 0 {
        return Err(FramingError::SsrcZero);
    }
    let encoded_group_id = read_varint(data)?;
    if encoded_group_id > u64::from(KEYFRAME_GROUP_ID_MAX) {
        return Err(FramingError::KeyframeGroupId {
            value: encoded_group_id,
            limit: u64::from(KEYFRAME_GROUP_ID_MAX),
        });
    }
    let group_id = u32::try_from(encoded_group_id).expect("bounded keyframe group ID fits u32");
    Ok(KeyframeStreamHeader { ssrc, group_id })
}

fn parse_keyframe_stream_inner(
    mut data: Bytes,
    packets: &mut Vec<Bytes>,
) -> Result<KeyframeStreamHeader, FramingError> {
    if data.len() > KEYFRAME_STREAM_LEN_MAX {
        return Err(FramingError::FrameTooLarge {
            len: data.len(),
            limit: KEYFRAME_STREAM_LEN_MAX,
        });
    }
    let KeyframeStreamHeader { ssrc, group_id } = read_keyframe_stream_header(&mut data)?;
    let mut payload_type = None;
    let mut next_sequence = None;
    let mut marker_seen = false;
    while data.remaining() > 0 {
        if marker_seen {
            return Err(FramingError::InvalidKeyframePacket);
        }
        if packets.len() >= VOICE_KEYFRAME_STREAM_PACKETS_MAX {
            return Err(FramingError::TooManyFrames {
                limit: VOICE_KEYFRAME_STREAM_PACKETS_MAX,
            });
        }
        let len = read_frame_len(&mut data)?;
        if len == 0 {
            return Err(FramingError::Empty);
        }
        if len > KEYFRAME_STREAM_PACKET_LEN_MAX {
            return Err(FramingError::FrameTooLarge {
                len,
                limit: KEYFRAME_STREAM_PACKET_LEN_MAX,
            });
        }
        if data.remaining() < len {
            return Err(FramingError::Truncated);
        }
        let packet = data.split_to(len);
        let identity = keyframe_packet_identity(&packet, ssrc, group_id)?;
        if let Some(expected_payload_type) = payload_type {
            if identity.payload_type != expected_payload_type {
                return Err(FramingError::InvalidKeyframePacket);
            }
        } else {
            payload_type = Some(identity.payload_type);
        }
        validate_keyframe_sequence(next_sequence, identity.sequence)?;
        next_sequence = Some(identity.sequence.wrapping_add(1));
        marker_seen = identity.marker;
        packets.push(packet);
    }
    if packets.is_empty() {
        return Err(FramingError::InvalidKeyframePacket);
    }
    if !marker_seen {
        return Err(FramingError::InvalidKeyframePacket);
    }
    Ok(KeyframeStreamHeader { ssrc, group_id })
}

fn validate_keyframe_sequence(
    expected_sequence: Option<u16>,
    actual_sequence: u16,
) -> Result<(), FramingError> {
    let Some(expected_sequence) = expected_sequence else {
        return Ok(());
    };
    if actual_sequence != expected_sequence {
        return Err(FramingError::InvalidKeyframePacket);
    }
    assert_eq!(actual_sequence, expected_sequence);
    Ok(())
}

struct KeyframePacketIdentity {
    payload_type: u8,
    sequence: u16,
    marker: bool,
}

fn keyframe_packet_identity(
    packet: &[u8],
    stream_ssrc: u32,
    group_id: u32,
) -> Result<KeyframePacketIdentity, FramingError> {
    if packet.len() < RTP_HEADER_LEN_MIN {
        return Err(FramingError::InvalidKeyframePacket);
    }
    if packet[0] >> 6 != RTP_VERSION {
        return Err(FramingError::InvalidKeyframePacket);
    }
    let timestamp = u32::from_be_bytes([packet[4], packet[5], packet[6], packet[7]]);
    let packet_ssrc = u32::from_be_bytes([packet[8], packet[9], packet[10], packet[11]]);
    if packet_ssrc != stream_ssrc {
        return Err(FramingError::InvalidKeyframePacket);
    }
    if timestamp != group_id {
        return Err(FramingError::InvalidKeyframePacket);
    }
    Ok(KeyframePacketIdentity {
        payload_type: packet[1] & 0x7f,
        sequence: u16::from_be_bytes([packet[2], packet[3]]),
        marker: packet[1] & 0x80 != 0,
    })
}

fn control_message_len(msg: &ControlMessage) -> usize {
    match msg {
        ControlMessage::ClientSetup {
            capabilities,
            connect_token,
        } => client_setup_len(*capabilities, connect_token.len()),
        ControlMessage::ServerSetup { capabilities } => 1 + varint_len(*capabilities),
        ControlMessage::RequestKeyframe { .. } => 5,
        ControlMessage::EarlyClientSetup {
            capabilities,
            voice_token,
            ..
        } => early_client_setup_len(*capabilities, voice_token.len()),
    }
}

fn early_client_setup_len(capabilities: u64, voice_token_len: usize) -> usize {
    assert!(voice_token_len_valid(voice_token_len));
    1usize
        .checked_add(varint_len(capabilities))
        .and_then(|len| len.checked_add(VOICE_EARLY_MEDIA_BINDING_BYTES))
        .and_then(|len| len.checked_add(varint_len(voice_token_len as u64)))
        .and_then(|len| len.checked_add(voice_token_len))
        .expect("bounded early client setup length fits usize")
}

pub fn voice_token_len_valid(len: usize) -> bool {
    (1..=VOICE_EARLY_MEDIA_TOKEN_LEN_MAX).contains(&len)
}

fn client_setup_len(capabilities: u64, connect_token_len: usize) -> usize {
    assert_eq!(connect_token_len, VOICE_CONNECT_TOKEN_BYTES);
    1usize
        .checked_add(varint_len(capabilities))
        .and_then(|len| len.checked_add(varint_len(connect_token_len as u64)))
        .and_then(|len| len.checked_add(connect_token_len))
        .expect("bounded client setup length fits usize")
}

fn encode_control_into(buf: &mut impl BufMut, msg: &ControlMessage) {
    match msg {
        ControlMessage::ClientSetup {
            capabilities,
            connect_token,
        } => encode_client_setup_into(buf, *capabilities, connect_token),
        ControlMessage::ServerSetup { capabilities } => {
            buf.put_u8(MediaControlKind::ServerSetup.value());
            write_varint(buf, *capabilities);
        }
        ControlMessage::RequestKeyframe { ssrc } => {
            assert!(*ssrc != 0);
            buf.put_u8(MediaControlKind::RequestKeyframe.value());
            buf.put_u32(*ssrc);
        }
        ControlMessage::EarlyClientSetup {
            capabilities,
            binding,
            voice_token,
        } => encode_early_client_setup_into(buf, *capabilities, binding, voice_token),
    }
}

fn encode_early_client_setup_into(
    buf: &mut impl BufMut,
    capabilities: u64,
    binding: &EarlyMediaBinding,
    voice_token: &[u8],
) {
    assert!(voice_token_len_valid(voice_token.len()));
    buf.put_u8(MediaControlKind::EarlyClientSetup.value());
    write_varint(buf, capabilities);
    buf.put_slice(binding);
    write_varint(buf, voice_token.len() as u64);
    buf.put_slice(voice_token);
}

fn encode_client_setup_into(buf: &mut impl BufMut, capabilities: u64, connect_token: &[u8]) {
    assert_eq!(connect_token.len(), VOICE_CONNECT_TOKEN_BYTES);
    buf.put_u8(MediaControlKind::ClientSetup.value());
    write_varint(buf, capabilities);
    write_varint(buf, connect_token.len() as u64);
    buf.put_slice(connect_token);
}

pub fn decode_control(mut data: Bytes) -> Result<ControlMessage, FramingError> {
    if data.len() > CONTROL_MESSAGE_LEN_MAX {
        return Err(FramingError::FrameTooLarge {
            len: data.len(),
            limit: CONTROL_MESSAGE_LEN_MAX,
        });
    }
    if data.remaining() < 1 {
        return Err(FramingError::Empty);
    }
    let ty = data[0];
    if ty == MediaControlKind::ClientSetup.value() {
        let fields = decode_client_setup_fields(&data)?;
        return Ok(ControlMessage::ClientSetup {
            capabilities: fields.capabilities,
            connect_token: data.slice(fields.connect_token_offset..),
        });
    }
    if ty == MediaControlKind::EarlyClientSetup.value() {
        let fields = decode_client_setup_fields(&data)?;
        let binding = fields
            .binding
            .expect("an early client setup always has a binding");
        return Ok(ControlMessage::EarlyClientSetup {
            capabilities: fields.capabilities,
            binding,
            voice_token: data.slice(fields.connect_token_offset..),
        });
    }
    data.advance(1);
    match MediaControlKind::from_value(ty) {
        Some(MediaControlKind::ClientSetup | MediaControlKind::EarlyClientSetup) => {
            unreachable!("client setup returned before advancing the control payload")
        }
        Some(MediaControlKind::ServerSetup) => {
            let capabilities = read_varint(&mut data)?;
            if data.has_remaining() {
                return Err(FramingError::TrailingData);
            }
            Ok(ControlMessage::ServerSetup { capabilities })
        }
        Some(MediaControlKind::RequestKeyframe) => {
            if data.remaining() < 4 {
                return Err(FramingError::Truncated);
            }
            if data.remaining() > 4 {
                return Err(FramingError::TrailingData);
            }
            let ssrc = data.get_u32();
            if ssrc == 0 {
                return Err(FramingError::SsrcZero);
            }
            Ok(ControlMessage::RequestKeyframe { ssrc })
        }
        None => Err(FramingError::UnknownKind(ty)),
    }
}

struct ClientSetupFields {
    binding: Option<EarlyMediaBinding>,
    capabilities: u64,
    connect_token_offset: usize,
}

fn decode_client_setup_fields(data: &[u8]) -> Result<ClientSetupFields, FramingError> {
    if data.len() > CONTROL_MESSAGE_LEN_MAX {
        return Err(FramingError::FrameTooLarge {
            len: data.len(),
            limit: CONTROL_MESSAGE_LEN_MAX,
        });
    }
    if data.is_empty() {
        return Err(FramingError::Empty);
    }
    let kind = data[0];
    let early = match MediaControlKind::from_value(kind) {
        Some(MediaControlKind::ClientSetup) => false,
        Some(MediaControlKind::EarlyClientSetup) => true,
        _ => return Err(FramingError::UnknownKind(kind)),
    };
    let mut payload = &data[1..];
    let capabilities = read_varint(&mut payload)?;
    let binding = if early {
        if payload.len() < VOICE_EARLY_MEDIA_BINDING_BYTES {
            return Err(FramingError::Truncated);
        }
        let mut binding = [0u8; VOICE_EARLY_MEDIA_BINDING_BYTES];
        binding.copy_from_slice(&payload[..VOICE_EARLY_MEDIA_BINDING_BYTES]);
        payload = &payload[VOICE_EARLY_MEDIA_BINDING_BYTES..];
        Some(binding)
    } else {
        None
    };
    let len = read_frame_len(&mut payload)?;
    if early && !voice_token_len_valid(len) {
        return Err(FramingError::VoiceTokenLength {
            len,
            limit: VOICE_EARLY_MEDIA_TOKEN_LEN_MAX,
        });
    }
    if !early && len != VOICE_CONNECT_TOKEN_BYTES {
        return Err(FramingError::ConnectTokenLength {
            len,
            expected: VOICE_CONNECT_TOKEN_BYTES,
        });
    }
    if payload.len() < len {
        return Err(FramingError::Truncated);
    }
    if payload.len() > len {
        return Err(FramingError::TrailingData);
    }
    let connect_token_offset = data
        .len()
        .checked_sub(payload.len())
        .expect("client setup token is a suffix of the control payload");
    assert_eq!(data.len() - connect_token_offset, len);
    Ok(ClientSetupFields {
        binding,
        capabilities,
        connect_token_offset,
    })
}

fn decode_client_setup_payload(data: &[u8]) -> Result<DecodedClientSetup, FramingError> {
    let mut fields = decode_client_setup_fields(data)?;
    let token = Zeroizing::new(data[fields.connect_token_offset..].to_vec());
    let credential = match fields.binding.take() {
        Some(mut binding) => {
            let credential = ClientSetupCredential::VoiceToken {
                binding: Zeroizing::new(binding),
                token,
            };
            binding.zeroize();
            credential
        }
        None => ClientSetupCredential::ConnectToken(token),
    };
    Ok(DecodedClientSetup {
        capabilities: fields.capabilities,
        credential,
    })
}

pub(crate) fn control_frame_bounds(
    buffer: &[u8],
) -> Result<Option<ControlFrameBounds>, FramingError> {
    if buffer.is_empty() {
        return Ok(None);
    }
    if buffer.len() > CONTROL_FRAME_LEN_MAX {
        return Err(FramingError::FrameTooLarge {
            len: buffer.len(),
            limit: CONTROL_FRAME_LEN_MAX,
        });
    }
    let mut cursor = buffer;
    let body_len = match read_varint(&mut cursor) {
        Ok(value) => usize::try_from(value).map_err(|_| FramingError::LengthOverflow)?,
        Err(FramingError::TruncatedVarint) => return Ok(None),
        Err(error) => return Err(error),
    };
    if body_len == 0 {
        return Err(FramingError::Empty);
    }
    if body_len > CONTROL_MESSAGE_LEN_MAX {
        return Err(FramingError::FrameTooLarge {
            len: body_len,
            limit: CONTROL_MESSAGE_LEN_MAX,
        });
    }
    let prefix_len = buffer.len() - cursor.len();
    let frame_len = prefix_len
        .checked_add(body_len)
        .ok_or(FramingError::LengthOverflow)?;
    if buffer.len() < frame_len {
        return Ok(None);
    }
    Ok(Some(ControlFrameBounds {
        prefix_len,
        frame_len,
    }))
}

pub fn try_decode_control_framed(
    buffer: &mut BytesMut,
) -> Result<Option<ControlMessage>, FramingError> {
    let Some(bounds) = control_frame_bounds(buffer)? else {
        return Ok(None);
    };
    let frame = buffer.split_to(bounds.frame_len).freeze();
    let message = decode_control(frame.slice(bounds.prefix_len..))?;
    Ok(Some(message))
}

pub fn negotiate_media_capabilities(client_capabilities: u64) -> Option<u64> {
    let negotiated = client_capabilities & VOICE_MEDIA_CAPABILITIES_SUPPORTED;
    let required = negotiated & VOICE_MEDIA_CAPABILITIES_REQUIRED;
    (required == VOICE_MEDIA_CAPABILITIES_REQUIRED).then_some(negotiated)
}

pub fn encode_control_framed(buf: &mut impl BufMut, msg: &ControlMessage) {
    let body_len = control_message_len(msg);
    write_varint(buf, body_len as u64);
    encode_control_into(buf, msg);
}

pub fn encode_client_setup_framed(buf: &mut impl BufMut, capabilities: u64, connect_token: &[u8]) {
    let body_len = client_setup_len(capabilities, connect_token.len());
    write_varint(buf, body_len as u64);
    encode_client_setup_into(buf, capabilities, connect_token);
}

pub fn encode_early_client_setup_framed(
    buf: &mut impl BufMut,
    capabilities: u64,
    binding: &EarlyMediaBinding,
    voice_token: &[u8],
) {
    let body_len = early_client_setup_len(capabilities, voice_token.len());
    write_varint(buf, body_len as u64);
    encode_early_client_setup_into(buf, capabilities, binding, voice_token);
}
