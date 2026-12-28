// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod bwe;
pub mod clock;
pub mod dave;
#[cfg(feature = "direct")]
pub mod direct;
pub mod dsp;
pub mod limits;
pub mod migrate;
pub mod playout;
pub mod qoe;
pub mod recv;
pub mod send;
pub mod session;
pub mod transport;
pub mod voice;

pub use clock::Micros;
pub use dave::{
    CommitOutcome, DaveBackend, DaveBackendFactory, DaveCipher, DaveCodec, DaveInbound,
    DaveOutbound, GroupFailure, IdentityHandle, MediaKind,
};
pub use fluxer_voice_protocol::qos::{MediaSinkState, MediaSinkStateEntry, MediaSinkStateKind};
use fluxer_voice_protocol::quic::framing::{
    EarlyMediaBinding, encode_early_client_setup_framed, negotiate_media_capabilities,
    voice_token_len_valid,
};
use fluxer_voice_protocol::rtp::VoiceRtpError;
pub use fluxer_voice_protocol::signalling::VoiceQosNegotiation;
use fluxer_voice_protocol::signalling::{
    VOICE_CONNECT_TOKEN_BYTES, VOICE_EARLY_MEDIA_BINDING_BYTES, VOICE_EARLY_MEDIA_TOKEN_LEN_MAX,
    VOICE_MEDIA_CAPABILITIES_SUPPORTED,
};
pub use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;
pub use fluxer_voice_protocol::video_rtp::temporal::TemporalLayer;
pub use migrate::{MoveError, MoveEvent, MoveOffer, PathSlot};
pub use recv::RecvStreamStats;
pub use recv::budget::{CpuPressure, DecodeTiming, MediaReceiveBudget};
pub use session::{
    AckLayer, AudioLimits, AudioSource, ClientSession, ConnectionId, DaveStats,
    DegradationPreference, EncodeLimits, EncoderSettings, LayerGrant, LayerLimit, LimitsAck,
    LimitsError, MediaError, MediaLimits, MediaProtection, MediaSession, MediaTrack,
    PeerConnection, PlayoutStream, PublishError, ReceiveReport, RemoteVideoGrant, RemoteVideoSink,
    RemoteVideoSinkState, ResizeKeyframe, RosterError, SessionDescription, SessionDescriptionError,
    SessionEvent, SessionStats, SinkStateError, SinkWant, SinkWantsError, SourceLimit,
    SsrcAssignment, SsrcKind, TransportFactory, UplinkStats, VideoFrame, VideoTrack, VoiceFrame,
};
pub use transport::{
    DatagramClass, EcnCounts, MediaTransport, PathInfo, SendError, Transmit, TransportEnd,
    TransportKind, drive,
};
use zeroize::{Zeroize, Zeroizing};

pub fn early_client_setup(
    binding: &[u8],
    voice_token: &[u8],
) -> Result<Zeroizing<Vec<u8>>, CoreError> {
    let binding = <EarlyMediaBinding>::try_from(binding)
        .map_err(|_| CoreError::EarlyMediaBindingLength { len: binding.len() })?;
    let binding = Zeroizing::new(binding);
    if !voice_token_len_valid(voice_token.len()) {
        return Err(CoreError::VoiceTokenLength {
            len: voice_token.len(),
        });
    }
    let mut frame = Zeroizing::new(Vec::new());
    encode_early_client_setup_framed(
        &mut *frame,
        VOICE_MEDIA_CAPABILITIES_SUPPORTED,
        &binding,
        voice_token,
    );
    Ok(frame)
}

#[derive(Clone)]
pub struct ConnectToken([u8; VOICE_CONNECT_TOKEN_BYTES]);

impl ConnectToken {
    #[must_use]
    pub fn new(bytes: [u8; VOICE_CONNECT_TOKEN_BYTES]) -> Self {
        Self(bytes)
    }

    pub fn from_slice(bytes: &[u8]) -> Result<Self, CoreError> {
        let array = <[u8; VOICE_CONNECT_TOKEN_BYTES]>::try_from(bytes)
            .map_err(|_| CoreError::ConnectTokenLength { len: bytes.len() })?;
        Ok(Self(array))
    }

    pub(crate) fn as_bytes(&self) -> &[u8; VOICE_CONNECT_TOKEN_BYTES] {
        &self.0
    }
}

impl std::fmt::Debug for ConnectToken {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("ConnectToken(..)")
    }
}

impl Drop for ConnectToken {
    fn drop(&mut self) {
        self.0.zeroize();
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LocalMember {
    pub user_id: u64,
    pub session_id: ConnectionId,
    pub identity: IdentityHandle,
}

impl LocalMember {
    #[must_use]
    pub fn connection(&self) -> PeerConnection {
        PeerConnection {
            user_id: self.user_id,
            session_id: self.session_id,
        }
    }
}

#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct ClientConfig {
    pub(crate) connect_token: ConnectToken,
    pub(crate) offered_capabilities: u64,
    pub(crate) local: LocalMember,
    pub(crate) local_ssrcs: Vec<SsrcAssignment>,
    pub(crate) local_grants: Vec<LayerGrant>,
    pub(crate) uplink_ceiling_bps: u32,
    pub(crate) media_protection: MediaProtection,
    pub(crate) publish: session::PublishGate,
}

impl ClientConfig {
    pub fn new(
        connect_token: ConnectToken,
        advertised_capabilities: u64,
        local: LocalMember,
        local_ssrcs: &[SsrcAssignment],
        local_grants: &[LayerGrant],
    ) -> Result<Self, CoreError> {
        let offered_capabilities = negotiate_media_capabilities(advertised_capabilities).ok_or(
            CoreError::MissingMediaCapabilities {
                advertised: advertised_capabilities,
            },
        )?;
        if local.connection().dave_user_id().is_none() {
            return Err(CoreError::InvalidLocalMember);
        }
        if local_ssrcs.is_empty() || !session::is_valid_ssrc_set(local_ssrcs) {
            return Err(CoreError::InvalidLocalSsrcs);
        }
        if !session::is_valid_grant_set(local_ssrcs, local_grants) {
            return Err(CoreError::InvalidLocalGrants);
        }
        Ok(Self {
            connect_token,
            offered_capabilities,
            local,
            local_ssrcs: local_ssrcs.to_vec(),
            local_grants: local_grants.to_vec(),
            uplink_ceiling_bps: bwe::DEFAULT_UPLINK_CEILING_BPS,
            media_protection: MediaProtection::Dave,
            publish: session::PublishGate::new(false, 0),
        })
    }

    #[must_use]
    pub fn with_media_protection(mut self, protection: MediaProtection) -> Self {
        self.media_protection = protection;
        self
    }

    #[must_use]
    pub fn with_receive_only(mut self, receive_only: bool, generation: u64) -> Self {
        self.publish = session::PublishGate::new(receive_only, generation);
        self
    }

    #[must_use]
    pub fn media_protection(&self) -> MediaProtection {
        self.media_protection
    }

    #[must_use]
    pub fn receive_only(&self) -> bool {
        self.publish.receive_only()
    }

    #[must_use]
    pub fn publish_generation(&self) -> u64 {
        self.publish.generation()
    }

    #[must_use]
    pub fn local(&self) -> LocalMember {
        self.local
    }

    #[must_use]
    pub fn with_uplink_ceiling_bps(mut self, ceiling_bps: u32) -> Self {
        self.uplink_ceiling_bps =
            ceiling_bps.clamp(bwe::UPLINK_CEILING_BPS_MIN, bwe::DEFAULT_UPLINK_CEILING_BPS);
        self
    }

    #[must_use]
    pub fn uplink_ceiling_bps(&self) -> u32 {
        self.uplink_ceiling_bps
    }
}

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum CoreError {
    #[error(transparent)]
    Rtp(#[from] VoiceRtpError),
    #[error("connect token length {len} must be 32")]
    ConnectTokenLength { len: usize },
    #[error("server media capabilities {advertised:#x} miss a required capability")]
    MissingMediaCapabilities { advertised: u64 },
    #[error("local user id must be non-zero")]
    InvalidLocalMember,
    #[error("invalid local ssrcs")]
    InvalidLocalSsrcs,
    #[error("invalid local layer grants")]
    InvalidLocalGrants,
    #[error("unknown simulcast rid")]
    UnknownRid,
    #[error("early media binding length {len} must be {VOICE_EARLY_MEDIA_BINDING_BYTES}")]
    EarlyMediaBindingLength { len: usize },
    #[error("voice token length {len} must be 1..={VOICE_EARLY_MEDIA_TOKEN_LEN_MAX}")]
    VoiceTokenLength { len: usize },
}
