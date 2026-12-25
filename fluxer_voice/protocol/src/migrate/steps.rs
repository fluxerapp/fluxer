// SPDX-License-Identifier: AGPL-3.0-or-later
use super::wire::{
    VOICE_MOVE_ALIGN_TIMEOUT_MS, VOICE_MOVE_PARTICIPANT_DEADLINE_MS_DEFAULT,
    VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS,
};
use crate::qos::wire_enum;
pub const MIG_HAND_HOME_ATTEMPTS_MAX: u8 = 3;
pub const MIG_RESERVING_TIMEOUT_MS: u32 = 5_000;
pub const MIG_LINKING_TIMEOUT_MS: u32 = 10_000;
pub const MIG_HANDING_HOME_TIMEOUT_MS: u32 = 10_000;
pub const MIG_MOVING_TIMEOUT_MS: u32 = 120_000;
pub const MIG_UNLINKING_TIMEOUT_MS: u32 = 5_000;
pub const MIG_ABORTING_TIMEOUT_MS: u32 = MIG_MOVING_TIMEOUT_MS + MIG_UNLINKING_TIMEOUT_MS;
pub const MIG_PREPARING_JOIN_WAIT_MS: u32 = 10_000;

wire_enum!(RoomJobKind {
    Move => "move",
    Span => "span",
});

wire_enum!(RoomStep {
    Planned => "planned",
    Reserving => "reserving",
    Linking => "linking",
    HandingHome => "handing_home",
    Moving => "moving",
    Legacy => "legacy",
    Releasing => "releasing",
    Unlinking => "unlinking",
    Done => "done",
    Aborting => "aborting",
    Aborted => "aborted",
    Failed => "failed",
});

wire_enum!(RoomEvent {
    Start => "start",
    Prepared => "prepared",
    PrepareFailed => "prepare_failed",
    TargetsExhausted => "targets_exhausted",
    SpanReady => "span_ready",
    LinkFailed => "link_failed",
    Promoted => "promoted",
    HandHomeSkipped => "hand_home_skipped",
    HandHomeFailed => "hand_home_failed",
    ParticipantsDone => "participants_done",
    SpanKept => "span_kept",
    LegacyDone => "legacy_done",
    Deadline => "deadline",
    Released => "released",
    Unlinked => "unlinked",
    Abort => "abort",
    AbortDone => "abort_done",
    AbortFailed => "abort_failed",
    Timeout => "timeout",
});

wire_enum!(StepTimeout {
    Fixed => "fixed",
    JobDeadline => "job_deadline",
    TombstoneLifetime => "tombstone_lifetime",
    None => "none",
});

impl RoomStep {
    pub const fn is_terminal(self) -> bool {
        matches!(self, Self::Done | Self::Aborted | Self::Failed)
    }

    pub const fn timeout(self) -> (StepTimeout, Option<u32>, Option<RoomEvent>) {
        match self {
            Self::Reserving => (
                StepTimeout::Fixed,
                Some(MIG_RESERVING_TIMEOUT_MS),
                Some(RoomEvent::PrepareFailed),
            ),
            Self::Linking => (
                StepTimeout::Fixed,
                Some(MIG_LINKING_TIMEOUT_MS),
                Some(RoomEvent::LinkFailed),
            ),
            Self::HandingHome => (
                StepTimeout::Fixed,
                Some(MIG_HANDING_HOME_TIMEOUT_MS),
                Some(RoomEvent::HandHomeFailed),
            ),
            Self::Moving => (
                StepTimeout::Fixed,
                Some(MIG_MOVING_TIMEOUT_MS),
                Some(RoomEvent::ParticipantsDone),
            ),
            Self::Legacy => (StepTimeout::JobDeadline, None, Some(RoomEvent::Deadline)),
            Self::Releasing => (
                StepTimeout::TombstoneLifetime,
                None,
                Some(RoomEvent::Released),
            ),
            Self::Unlinking => (
                StepTimeout::Fixed,
                Some(MIG_UNLINKING_TIMEOUT_MS),
                Some(RoomEvent::Unlinked),
            ),
            Self::Aborting => (
                StepTimeout::Fixed,
                Some(MIG_ABORTING_TIMEOUT_MS),
                Some(RoomEvent::AbortFailed),
            ),
            Self::Planned | Self::Done | Self::Aborted | Self::Failed => {
                (StepTimeout::None, None, None)
            }
        }
    }

    pub const fn next(self, kind: RoomJobKind, event: RoomEvent) -> Option<Self> {
        let event = match (event, self.timeout()) {
            (RoomEvent::Timeout, (_, _, Some(on_timeout))) => on_timeout,
            (RoomEvent::Timeout, (_, _, None)) => return None,
            (event, _) => event,
        };
        match (self, kind, event) {
            (Self::Planned, _, RoomEvent::Start) => Some(Self::Reserving),
            (Self::Planned, _, RoomEvent::Abort) => Some(Self::Aborted),
            (Self::Reserving, _, RoomEvent::Prepared) => Some(Self::Linking),
            (Self::Reserving, _, RoomEvent::PrepareFailed) => Some(Self::Reserving),
            (Self::Reserving, _, RoomEvent::TargetsExhausted) => Some(Self::Failed),
            (Self::Linking, _, RoomEvent::SpanReady) => Some(Self::HandingHome),
            (Self::Linking, _, RoomEvent::LinkFailed) => Some(Self::Aborting),
            (
                Self::HandingHome,
                _,
                RoomEvent::Promoted | RoomEvent::HandHomeSkipped | RoomEvent::HandHomeFailed,
            ) => Some(Self::Moving),
            (Self::Moving, _, RoomEvent::ParticipantsDone) => Some(Self::Legacy),
            (Self::Moving, RoomJobKind::Span, RoomEvent::SpanKept) => Some(Self::Done),
            (Self::Legacy, RoomJobKind::Move, RoomEvent::LegacyDone | RoomEvent::Deadline) => {
                Some(Self::Releasing)
            }
            (Self::Legacy, RoomJobKind::Span, RoomEvent::LegacyDone | RoomEvent::Deadline) => {
                Some(Self::Done)
            }
            (Self::Releasing, RoomJobKind::Move, RoomEvent::Released) => Some(Self::Unlinking),
            (Self::Unlinking, RoomJobKind::Move, RoomEvent::Unlinked) => Some(Self::Done),
            (
                Self::Reserving
                | Self::Linking
                | Self::HandingHome
                | Self::Moving
                | Self::Legacy
                | Self::Releasing
                | Self::Unlinking,
                _,
                RoomEvent::Abort,
            ) => Some(Self::Aborting),
            (Self::Aborting, _, RoomEvent::AbortDone) => Some(Self::Aborted),
            (Self::Aborting, _, RoomEvent::AbortFailed) => Some(Self::Failed),
            _ => None,
        }
    }
}

wire_enum!(ParticipantPhase {
    Steady => "steady",
    Offered => "offered",
    Bound => "bound",
    Aligned => "aligned",
    Swapped => "swapped",
    Switched => "switched",
    Cut => "cut",
    Released => "released",
    Cancelled => "cancelled",
    Rescued => "rescued",
});

wire_enum!(ParticipantEvent {
    Prepare => "prepare",
    Ready => "ready",
    Aligned => "aligned",
    Swap => "swap",
    SignallingSwitched => "signalling_switched",
    Cut => "cut",
    PathClosed => "path_closed",
    Cancel => "cancel",
    Failed => "failed",
    AlignTimeout => "align_timeout",
    Deadline => "deadline",
    TargetLost => "target_lost",
    SourceLost => "source_lost",
    Left => "left",
});

wire_enum!(ClientMoveState {
    Steady => "steady",
    Offered => "offered",
    Bound => "bound",
    Aligned => "aligned",
    Switched => "switched",
});

impl ParticipantPhase {
    pub const fn is_terminal(self) -> bool {
        matches!(
            self,
            Self::Steady | Self::Released | Self::Cancelled | Self::Rescued
        )
    }

    pub const fn swapped(self) -> bool {
        matches!(self, Self::Swapped | Self::Switched | Self::Cut)
    }

    pub const fn timer(self) -> Option<(u32, ParticipantEvent)> {
        match self {
            Self::Offered | Self::Aligned => Some((
                VOICE_MOVE_PARTICIPANT_DEADLINE_MS_DEFAULT,
                ParticipantEvent::Deadline,
            )),
            Self::Bound => Some((VOICE_MOVE_ALIGN_TIMEOUT_MS, ParticipantEvent::AlignTimeout)),
            Self::Swapped | Self::Switched => Some((
                VOICE_MOVE_PARTICIPANT_DEADLINE_MS_DEFAULT,
                ParticipantEvent::Deadline,
            )),
            Self::Cut => Some((
                VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS,
                ParticipantEvent::PathClosed,
            )),
            Self::Steady | Self::Released | Self::Cancelled | Self::Rescued => None,
        }
    }

    pub const fn next(self, event: ParticipantEvent) -> Option<Self> {
        match (self, event) {
            (Self::Steady, ParticipantEvent::Prepare) => Some(Self::Offered),
            (Self::Offered, ParticipantEvent::Ready) => Some(Self::Bound),
            (Self::Bound, ParticipantEvent::Aligned) => Some(Self::Aligned),
            (Self::Aligned, ParticipantEvent::Swap) => Some(Self::Swapped),
            (Self::Swapped, ParticipantEvent::SignallingSwitched) => Some(Self::Switched),
            (Self::Switched, ParticipantEvent::Cut) => Some(Self::Cut),
            (Self::Swapped | Self::Switched, ParticipantEvent::Deadline) => Some(Self::Cut),
            (Self::Cut, ParticipantEvent::PathClosed) => Some(Self::Released),
            (
                Self::Offered | Self::Bound | Self::Aligned,
                ParticipantEvent::Cancel
                | ParticipantEvent::Failed
                | ParticipantEvent::Deadline
                | ParticipantEvent::TargetLost,
            ) => Some(Self::Cancelled),
            (Self::Bound, ParticipantEvent::AlignTimeout) => Some(Self::Cancelled),
            (Self::Swapped | Self::Switched | Self::Cut, ParticipantEvent::TargetLost) => {
                Some(Self::Rescued)
            }
            (Self::Offered | Self::Bound | Self::Aligned, ParticipantEvent::SourceLost) => {
                Some(Self::Rescued)
            }
            (Self::Swapped | Self::Switched | Self::Cut, ParticipantEvent::SourceLost) => {
                Some(Self::Released)
            }
            (
                Self::Offered
                | Self::Bound
                | Self::Aligned
                | Self::Swapped
                | Self::Switched
                | Self::Cut,
                ParticipantEvent::Left,
            ) => Some(Self::Released),
            _ => None,
        }
    }
}
