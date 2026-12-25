// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::channel::api::RoomId;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum LeaveReason {
    ClientLeft,
    MediaLost,
    Removed,
    Timeout,
    MediaUnreachable,
    ServerShutdown,
}

impl LeaveReason {
    pub const ALL: [Self; 6] = [
        Self::ClientLeft,
        Self::MediaLost,
        Self::Removed,
        Self::Timeout,
        Self::MediaUnreachable,
        Self::ServerShutdown,
    ];

    pub const fn wire_name(self) -> &'static str {
        match self {
            Self::ClientLeft => "client_left",
            Self::MediaLost => "media_lost",
            Self::Removed => "removed",
            Self::Timeout => "timeout",
            Self::MediaUnreachable => "media_unreachable",
            Self::ServerShutdown => "server_shutdown",
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Participant {
    pub identity: String,
    pub metadata: String,
    pub joined_at_ms: u64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum NodeEvent {
    ParticipantJoined {
        room: RoomId,
        participant: Participant,
    },
    ParticipantLeft {
        room: RoomId,
        participant: Participant,
        reason: LeaveReason,
    },
    RoomFinished {
        room: RoomId,
    },
}

impl NodeEvent {
    pub const fn wire_name(&self) -> &'static str {
        match self {
            Self::ParticipantJoined { .. } => "participant_joined",
            Self::ParticipantLeft { .. } => "participant_left",
            Self::RoomFinished { .. } => "room_finished",
        }
    }

    pub fn room(&self) -> &RoomId {
        match self {
            Self::ParticipantJoined { room, .. }
            | Self::ParticipantLeft { room, .. }
            | Self::RoomFinished { room } => room,
        }
    }
}
