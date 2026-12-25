// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct IdentityHandle(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MediaKind {
    Audio,
    Video,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DaveCodec {
    Opus,
    Vp8,
    Vp9,
    H264,
    H265,
    Av1,
}

impl DaveCodec {
    #[must_use]
    pub const fn media(self) -> MediaKind {
        match self {
            Self::Opus => MediaKind::Audio,
            Self::Vp8 | Self::Vp9 | Self::H264 | Self::H265 | Self::Av1 => MediaKind::Video,
        }
    }
}

impl From<VideoRtpCodec> for DaveCodec {
    fn from(codec: VideoRtpCodec) -> Self {
        match codec {
            VideoRtpCodec::Vp8 => Self::Vp8,
            VideoRtpCodec::Vp9 => Self::Vp9,
            VideoRtpCodec::H264 => Self::H264,
            VideoRtpCodec::H265 => Self::H265,
            VideoRtpCodec::Av1 => Self::Av1,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CommitOutcome {
    Applied,
    Ignored,
    Failed,
}

pub trait DaveBackend: DaveCipher {
    fn protocol_version(&self) -> u16;
    fn init(
        &mut self,
        version: u16,
        group_id: u64,
        self_user_id: &str,
        identity: IdentityHandle,
    ) -> bool;
    fn set_external_sender(&mut self, package: &[u8]);
    fn process_proposals(&mut self, proposals: &[u8], roster: &[u64], out: &mut Vec<u8>) -> bool;
    fn process_commit(&mut self, commit: &[u8]) -> CommitOutcome;
    fn process_welcome(&mut self, welcome: &[u8], roster: &[u64]) -> bool;
    fn key_package(&mut self, out: &mut Vec<u8>) -> bool;
    fn epoch_authenticator(&self, out: &mut Vec<u8>) -> bool;
    fn stream_preview_secret(&self, out: &mut Vec<u8>) -> bool;
    fn peer_public_key(&self, user_id: u64, out: &mut Vec<u8>) -> bool;
    fn members(&self, out: &mut Vec<u64>);
    fn apply_send_ratchet(&mut self, user_id: u64) -> bool;
    fn apply_recv_ratchet(&mut self, user_id: u64, transition_id: u16) -> bool;
}

pub trait DaveCipher {
    fn assign_ssrc_codec(&mut self, ssrc: u32, codec: DaveCodec);
    fn encrypt(
        &mut self,
        media: MediaKind,
        ssrc: u32,
        codec: DaveCodec,
        frame: &[u8],
        out: &mut Vec<u8>,
    ) -> bool;
    fn decrypt(&mut self, user_id: u64, media: MediaKind, frame: &[u8], out: &mut Vec<u8>) -> bool;
}

pub trait DaveBackendFactory {
    fn create(&mut self) -> Option<Box<dyn DaveBackend>>;

    fn spawn_host(
        &mut self,
        _self_user_id: u64,
        _wake: Box<dyn Fn() + Send>,
    ) -> Option<(super::DaveHostThread, Box<dyn super::DaveRemoteCipher>)> {
        None
    }
}
