// SPDX-License-Identifier: AGPL-3.0-or-later

pub(crate) mod merge;
pub(crate) mod pacer;

use std::time::Duration;

pub use fluxer_voice_protocol::migrate::claim::MoveProofSeed;
pub use fluxer_voice_protocol::migrate::steps::ClientMoveState;
use fluxer_voice_protocol::migrate::voice_migrate_id_valid;
pub use fluxer_voice_protocol::migrate::wire::{
    MoveFailure, MoveStatus, MoveStatusState, MoveSwitch, MoveSwitchMode, MoveSwitchTrack,
    ReadyMove, VOICE_MOVE_DEADLINE_MS_MAX, VOICE_MOVE_OLD_PATH_LAG_MS,
    VOICE_MOVE_RECEIVE_DEDUPE_WINDOW_MS,
};

use crate::session::VideoTrack;

pub const MOVE_DEDUPE_WINDOW: Duration =
    Duration::from_millis(VOICE_MOVE_RECEIVE_DEDUPE_WINDOW_MS as u64);

pub const MOVE_DEDUPE_ENTRIES_MAX: usize = 16_384;

pub const MOVE_AUDIO_MATCH: Duration = Duration::from_millis(200);

pub const MOVE_AUDIO_FLOWING_WINDOW: Duration = Duration::from_millis(500);

pub const MOVE_TRACK_ACTIVE_WINDOW: Duration = Duration::from_secs(2);

pub const MOVE_TRACK_STALLED_WINDOW: Duration = Duration::from_millis(500);

pub(crate) const MOVE_AUDIO_FRAME: Duration = Duration::from_millis(20);

pub(crate) const MOVE_OLD_PATH_LAG_MAX: Duration =
    Duration::from_millis(VOICE_MOVE_OLD_PATH_LAG_MS as u64);

pub const RESCUE_ATTACH_TIMEOUT: Duration = Duration::from_secs(5);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum PathSlot {
    A,
    B,
}

impl PathSlot {
    #[must_use]
    pub const fn other(self) -> Self {
        match self {
            Self::A => Self::B,
            Self::B => Self::A,
        }
    }

    #[must_use]
    pub const fn index(self) -> u8 {
        match self {
            Self::A => 0,
            Self::B => 1,
        }
    }

    #[must_use]
    pub const fn from_index(index: u8) -> Option<Self> {
        match index {
            0 => Some(Self::A),
            1 => Some(Self::B),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PathRole {
    Primary,
    Moving,
    Link(u8),
}

pub const LINK_SLOTS: usize = fluxer_voice_protocol::direct::VOICE_DIRECT_LINKS_MAX;

impl PathRole {
    #[must_use]
    pub const fn link_slot(self) -> Option<usize> {
        match self {
            Self::Link(slot) => Some(slot as usize),
            Self::Primary | Self::Moving => None,
        }
    }

    #[must_use]
    pub const fn is_link(self) -> bool {
        matches!(self, Self::Link(_))
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MoveOffer {
    pub move_id: String,
    pub deadline: Duration,
}

impl MoveOffer {
    pub fn new(move_id: impl Into<String>, deadline: Duration) -> Result<Self, MoveError> {
        let move_id = move_id.into();
        if !voice_migrate_id_valid(&move_id) {
            return Err(MoveError::InvalidOffer);
        }
        if deadline.is_zero()
            || deadline > Duration::from_millis(u64::from(VOICE_MOVE_DEADLINE_MS_MAX))
        {
            return Err(MoveError::InvalidOffer);
        }
        Ok(Self { move_id, deadline })
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum MoveError {
    #[error("media session ended")]
    SessionEnded,
    #[error("media session is not connected")]
    NotConnected,
    #[error("a move is already running")]
    Busy,
    #[error("invalid move offer")]
    InvalidOffer,
    #[error("unknown move")]
    UnknownMove,
    #[error("move input out of order")]
    OutOfOrder,
}

#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum MoveEvent {
    Status(MoveStatus),
    RequestTracks {
        move_id: String,
        ssrcs: Vec<u32>,
    },
    SourceSwitched {
        ssrc: u32,
    },
    PayloadMismatch {
        ssrc: u32,
        video: bool,
    },
    UplinkSwitched {
        track: VideoTrack,
    },
    Completed {
        primary: PathSlot,
        move_id: String,
        generation: u64,
    },
    Aborted {
        slot: PathSlot,
        move_id: String,
        generation: u64,
        reason: MoveFailure,
    },
    Detached {
        slot: PathSlot,
    },
    Reattached,
}

#[must_use]
pub fn move_proof(resume_credential: &[u8], move_id: &str) -> String {
    MoveProofSeed::derive(resume_credential).proof(move_id)
}
