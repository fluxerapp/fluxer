// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashSet;
use std::time::Duration;

use fluxer_voice_protocol::signalling::{VOICE_CERTIFICATE_SHA256S_MAX, VoiceCloseCode};
use tokio::time::Instant;

use crate::signalling::ready::{QuicTlsAuthentication, Ready};
use crate::signalling::session::Close;

pub const MEDIA_CONNECT_TIMEOUT: Duration = Duration::from_secs(20);
pub const MEDIA_RECOVERY_TIMEOUT: Duration = Duration::from_secs(20);

pub mod reason {
    pub const MEDIA_UNREACHABLE: &str = "media_unreachable";
    pub const MEDIA_LOST: &str = "media_lost";
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MediaGate {
    Awaiting { deadline: Instant },
    Connected,
    Lost { deadline: Instant },
}

impl MediaGate {
    pub fn after_ready(now: Instant) -> Self {
        Self::Awaiting {
            deadline: now + MEDIA_CONNECT_TIMEOUT,
        }
    }

    pub fn deadline(self) -> Option<Instant> {
        match self {
            Self::Awaiting { deadline } | Self::Lost { deadline } => Some(deadline),
            Self::Connected => None,
        }
    }

    pub fn connected(&mut self) {
        *self = Self::Connected;
    }

    pub fn lost(&mut self, now: Instant) {
        if *self == Self::Connected {
            *self = Self::Lost {
                deadline: now + MEDIA_RECOVERY_TIMEOUT,
            };
        }
    }

    pub fn expired(self) -> Close {
        match self {
            Self::Awaiting { .. } | Self::Connected => unreachable_close(),
            Self::Lost { .. } => lost_close(),
        }
    }
}

pub fn unreachable_close() -> Close {
    Close::new(
        VoiceCloseCode::Disconnected.value(),
        reason::MEDIA_UNREACHABLE,
    )
}

pub fn lost_close() -> Close {
    Close::new(
        VoiceCloseCode::VoiceServerCrashed.value(),
        reason::MEDIA_LOST,
    )
}

pub fn ready_valid(ready: &Ready) -> bool {
    let tls_valid = match &ready.tls {
        QuicTlsAuthentication::WebPki => true,
        QuicTlsAuthentication::CertificateHash(hashes) => {
            !hashes.is_empty()
                && hashes.len() <= VOICE_CERTIFICATE_SHA256S_MAX
                && hashes.iter().collect::<HashSet<_>>().len() == hashes.len()
        }
    };
    ready.ssrc > 0 && !ready.hostname.is_empty() && ready.quic_port >= 1 && tls_valid
}
