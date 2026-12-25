// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::{Arc, Mutex, OnceLock};

use tokio::sync::mpsc;
use tokio::time::Instant;
use tokio_util::sync::CancellationToken;

use crate::channel::api::{ChannelEvent, OwnerToken};
use crate::signalling::session::{InboundBudget, Outbound};

pub const DELIVERY_FRAMES_MAX: usize = 256;
pub const DELIVERY_BYTES_MAX: usize = 4 * 1024 * 1024;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SessionMessage {
    Channel(ChannelEvent),
    Close { code: u16, reason: String },
    Deliver { seq: u16, encoded: Outbound },
    MediaConnected { generation: u64 },
    MediaLost { generation: u64 },
    DeliveryOverloaded,
    OutboundEncodingFailed,
    ClientOps(Vec<(u8, fluxer_voice_protocol::link::room::ForwardedFrame)>),
}

impl SessionMessage {
    fn wire_bytes(&self) -> usize {
        match self {
            Self::Deliver { encoded, .. } => encoded.len(),
            _ => 0,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Revocation {
    DeliveryOverloaded,
    OutboundEncodingFailed,
}

impl Revocation {
    fn message(self) -> SessionMessage {
        match self {
            Self::DeliveryOverloaded => SessionMessage::DeliveryOverloaded,
            Self::OutboundEncodingFailed => SessionMessage::OutboundEncodingFailed,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
pub enum DeliveryError {
    #[error("session mailbox is full")]
    Full,
    #[error("session is gone")]
    Closed,
}

#[derive(Clone, Debug)]
pub struct SessionHandle {
    owner: OwnerToken,
    messages: mpsc::Sender<SessionMessage>,
    bytes: Arc<InboundBudget>,
    revoked: CancellationToken,
    revocation: Arc<OnceLock<Revocation>>,
    heard_at: Arc<Mutex<Instant>>,
}

#[derive(Debug)]
pub struct SessionInbox {
    messages: mpsc::Receiver<SessionMessage>,
    bytes: Arc<InboundBudget>,
    revoked: CancellationToken,
    revocation: Arc<OnceLock<Revocation>>,
    heard_at: Arc<Mutex<Instant>>,
}

pub fn session_mailbox(
    owner: OwnerToken,
    frames_max: usize,
    bytes_max: usize,
) -> (SessionHandle, SessionInbox) {
    let (messages, inbox) = mpsc::channel(frames_max);
    let bytes = InboundBudget::new(bytes_max);
    let revoked = CancellationToken::new();
    let revocation = Arc::new(OnceLock::new());
    let heard_at = Arc::new(Mutex::new(Instant::now()));
    (
        SessionHandle {
            owner,
            messages,
            bytes: bytes.clone(),
            revoked: revoked.clone(),
            revocation: revocation.clone(),
            heard_at: heard_at.clone(),
        },
        SessionInbox {
            messages: inbox,
            bytes,
            revoked,
            revocation,
            heard_at,
        },
    )
}

impl SessionHandle {
    pub fn owner(&self) -> OwnerToken {
        self.owner
    }

    pub fn is_closed(&self) -> bool {
        self.messages.is_closed()
    }

    pub fn heard_at(&self) -> Instant {
        *lock(&self.heard_at)
    }

    pub fn revoke(&self, revocation: Revocation) {
        let _ = self.revocation.set(revocation);
        self.revoked.cancel();
    }

    pub fn try_deliver(&self, message: SessionMessage) -> Result<(), DeliveryError> {
        if self.messages.is_closed() {
            return Err(DeliveryError::Closed);
        }
        let bytes = message.wire_bytes();
        if !self.bytes.reserve(bytes) {
            return Err(DeliveryError::Full);
        }
        self.messages.try_send(message).map_err(|error| {
            self.bytes.release(bytes);
            match error {
                mpsc::error::TrySendError::Full(_) => DeliveryError::Full,
                mpsc::error::TrySendError::Closed(_) => DeliveryError::Closed,
            }
        })
    }
}

fn lock(heard_at: &Mutex<Instant>) -> std::sync::MutexGuard<'_, Instant> {
    heard_at.lock().unwrap_or_else(|poison| poison.into_inner())
}

impl SessionInbox {
    pub fn heard(&self, at: Instant) {
        let mut heard_at = lock(&self.heard_at);
        *heard_at = (*heard_at).max(at);
    }

    pub fn heard_at(&self) -> Instant {
        *lock(&self.heard_at)
    }

    pub async fn recv(&mut self) -> Option<SessionMessage> {
        loop {
            if let Ok(message) = self.messages.try_recv() {
                self.bytes.release(message.wire_bytes());
                return Some(message);
            }
            if self.revoked.is_cancelled() {
                return self.revocation.get().map(|revocation| revocation.message());
            }
            tokio::select! {
                biased;
                () = self.revoked.cancelled() => {}
                message = self.messages.recv() => {
                    let message = message?;
                    self.bytes.release(message.wire_bytes());
                    return Some(message);
                }
            }
        }
    }
}
