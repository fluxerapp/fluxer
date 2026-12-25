// SPDX-License-Identifier: AGPL-3.0-or-later

use serde::{Deserialize, Serialize};
use serde_json::Value;

use super::claim::{MigrateClaimKind, VOICE_MOVE_PROOF_TEXT_BYTES};
use super::{
    MigrateWireError, check, unique_nonzero_ssrcs, voice_migrate_certificate_hashes_valid,
    voice_migrate_gateway_endpoint_valid, voice_migrate_id_valid, voice_migrate_region_id_valid,
    voice_migrate_server_id_valid,
};
use crate::media_contract::ACTIVE_VIDEO_DECODERS_MAX;
use crate::qos::wire_enum;
use crate::signalling::VOICE_IDENTIFY_TOKEN_BYTES_MAX;

pub const VOICE_MOVE_DEADLINE_MS_MAX: u32 = 120_000;
pub const VOICE_MOVE_PARTICIPANT_DEADLINE_MS_DEFAULT: u32 = 10_000;
pub const VOICE_MOVE_STATUS_PER_SECOND_MAX: u32 = 4;
pub const VOICE_MOVE_STATUS_RTT_MS_MAX: u32 = 10_000;
pub const VOICE_MOVE_STATUS_GAP_MS_MAX: u32 = 60_000;
pub const VOICE_MOVE_STATUS_OVERLAP_MS_MAX: u32 = VOICE_MOVE_DEADLINE_MS_MAX;
pub const VOICE_MOVE_TRACKS_MAX: usize = ACTIVE_VIDEO_DECODERS_MAX;
pub const VOICE_MOVE_ALIGN_TIMEOUT_MS: u32 = 3_000;
pub const VOICE_MOVE_FORWARD_END_CAP_MS: u32 = 2_000;
pub const VOICE_MOVE_OLD_PATH_LAG_MS: u32 = 200;
pub const VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS: u32 = 2_000;
pub const VOICE_MOVE_KEYFRAME_COALESCE_MS: u32 = 300;
pub const VOICE_MOVE_RECEIVE_DEDUPE_WINDOW_MS: u32 = 2_000;

wire_enum!(MovePhase {
    Prepare => "prepare",
    Standby => "standby",
    Cancel => "cancel",
    Redirect => "redirect",
});

wire_enum!(MoveReason {
    Maintenance => "maintenance",
    Balance => "balance",
    Operator => "operator",
    Region => "region",
});

wire_enum!(MoveStatusState {
    Connecting => "connecting",
    Bound => "bound",
    Aligned => "aligned",
    Switched => "switched",
    Cut => "cut",
    Failed => "failed",
});

wire_enum!(MoveFailure {
    Connect => "connect",
    Refused => "refused",
    DaveBehind => "dave_behind",
    Deadline => "deadline",
    Transport => "transport",
    Cancelled => "cancelled",
});

wire_enum!(MoveSwitchMode {
    Continuous => "continuous",
    Keyframe => "keyframe",
});

wire_enum!(IdentifyMoveKind {
    Move => "move",
    Rescue => "rescue",
});

impl IdentifyMoveKind {
    pub const fn claim_kind(self) -> MigrateClaimKind {
        match self {
            Self::Move => MigrateClaimKind::Move,
            Self::Rescue => MigrateClaimKind::Rescue,
        }
    }
}

fn decode<T: serde::de::DeserializeOwned>(value: &Value) -> Result<T, MigrateWireError> {
    serde_json::from_value(value.clone()).map_err(MigrateWireError::malformed)
}

fn encode<T: Serialize>(value: &T) -> Value {
    serde_json::to_value(value).expect("a migration payload always serialises")
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MoveTarget {
    pub endpoint: String,
    pub token: String,
    pub certificate_hashes: Vec<String>,
    pub region_id: String,
    pub server_id: String,
    pub native_desktop: bool,
}

impl MoveTarget {
    pub fn validate(&self) -> Result<(), MigrateWireError> {
        check(
            voice_migrate_gateway_endpoint_valid(&self.endpoint),
            "target.endpoint",
        )?;
        check(
            !self.token.is_empty() && self.token.len() <= VOICE_IDENTIFY_TOKEN_BYTES_MAX,
            "target.token",
        )?;
        check(
            voice_migrate_certificate_hashes_valid(&self.certificate_hashes),
            "target.certificate_hashes",
        )?;
        check(
            voice_migrate_region_id_valid(&self.region_id),
            "target.region_id",
        )?;
        check(
            voice_migrate_server_id_valid(&self.server_id),
            "target.server_id",
        )
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Move {
    pub move_id: String,
    pub phase: MovePhase,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub target: Option<MoveTarget>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub deadline_ms: Option<u32>,
    pub reason: MoveReason,
}

impl Move {
    pub fn from_value(value: &Value) -> Result<Self, MigrateWireError> {
        let message: Self = decode(value)?;
        message.validate()?;
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }

    pub fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_id_valid(&self.move_id), "move_id")?;
        let has_target = !matches!(self.phase, MovePhase::Cancel);
        if has_target != self.target.is_some() {
            return Err(MigrateWireError::Inconsistent("target"));
        }
        if has_target != self.deadline_ms.is_some() {
            return Err(MigrateWireError::Inconsistent("deadline_ms"));
        }
        if let Some(target) = &self.target {
            target.validate()?;
        }
        if let Some(deadline_ms) = self.deadline_ms {
            check(
                (1..=VOICE_MOVE_DEADLINE_MS_MAX).contains(&deadline_ms),
                "deadline_ms",
            )?;
        }
        Ok(())
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MoveStatus {
    pub move_id: String,
    pub state: MoveStatusState,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reason: Option<MoveFailure>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub rtt_ms: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub gap_audio_ms: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub gap_video_ms: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub overlap_ms: Option<u32>,
}

impl MoveStatus {
    pub fn from_value(value: &Value) -> Result<Self, MigrateWireError> {
        let status: Self = decode(value)?;
        check(voice_migrate_id_valid(&status.move_id), "move_id")?;
        if (status.state == MoveStatusState::Failed) != status.reason.is_some() {
            return Err(MigrateWireError::Inconsistent("reason"));
        }
        Ok(status.clamped())
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }

    pub fn clamped(self) -> Self {
        let clamp = |value: Option<u32>, max: u32| value.map(|value| value.min(max));
        Self {
            rtt_ms: clamp(self.rtt_ms, VOICE_MOVE_STATUS_RTT_MS_MAX),
            gap_audio_ms: clamp(self.gap_audio_ms, VOICE_MOVE_STATUS_GAP_MS_MAX),
            gap_video_ms: clamp(self.gap_video_ms, VOICE_MOVE_STATUS_GAP_MS_MAX),
            overlap_ms: clamp(self.overlap_ms, VOICE_MOVE_STATUS_OVERLAP_MS_MAX),
            ..self
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MoveSwitchTrack {
    pub ssrc: u32,
    pub first_seq: u16,
    pub mode: MoveSwitchMode,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum MoveSwitch {
    Signalling {
        move_id: String,
        last_seq: u16,
    },
    Tracks {
        move_id: String,
        tracks: Vec<MoveSwitchTrack>,
    },
}

impl MoveSwitch {
    pub fn from_value(value: &Value) -> Result<Self, MigrateWireError> {
        let switch: Self = decode(value)?;
        check(voice_migrate_id_valid(switch.move_id()), "move_id")?;
        if let Self::Tracks { tracks, .. } = &switch {
            unique_nonzero_ssrcs(
                tracks.iter().map(|track| track.ssrc),
                VOICE_MOVE_TRACKS_MAX,
                "tracks.ssrc",
            )?;
        }
        Ok(switch)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }

    pub fn move_id(&self) -> &str {
        match self {
            Self::Signalling { move_id, .. } | Self::Tracks { move_id, .. } => move_id,
        }
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MoveTracks {
    pub move_id: String,
    pub ssrcs: Vec<u32>,
}

impl MoveTracks {
    pub fn from_value(value: &Value) -> Result<Self, MigrateWireError> {
        let tracks: Self = decode(value)?;
        check(voice_migrate_id_valid(&tracks.move_id), "move_id")?;
        unique_nonzero_ssrcs(tracks.ssrcs.iter().copied(), VOICE_MOVE_TRACKS_MAX, "ssrcs")?;
        Ok(tracks)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct IdentifyMove {
    pub move_id: String,
    pub kind: IdentifyMoveKind,
    pub source_server_id: String,
    pub proof: String,
}

impl IdentifyMove {
    pub fn from_value(value: &Value) -> Result<Self, MigrateWireError> {
        let identify: Self = decode(value)?;
        check(voice_migrate_id_valid(&identify.move_id), "move.move_id")?;
        check(
            voice_migrate_server_id_valid(&identify.source_server_id),
            "move.source_server_id",
        )?;
        check(
            identify.proof.len() == VOICE_MOVE_PROOF_TEXT_BYTES
                && identify
                    .proof
                    .bytes()
                    .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-' || byte == b'_'),
            "move.proof",
        )?;
        Ok(identify)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReadyMove {
    pub bound: bool,
    pub leaf_index: u32,
    pub epoch: u64,
    pub transition_id: u16,
}

impl ReadyMove {
    pub const UNGROUPED: Self = Self {
        bound: true,
        leaf_index: 0,
        epoch: 0,
        transition_id: 0,
    };

    pub fn from_value(value: &Value) -> Result<Self, MigrateWireError> {
        let ready: Self = decode(value)?;
        check(
            ready.epoch >= 1 || (ready.leaf_index == 0 && ready.transition_id == 0),
            "move.epoch",
        )?;
        Ok(ready)
    }

    pub const fn ungrouped(&self) -> bool {
        self.epoch == 0 && self.leaf_index == 0 && self.transition_id == 0
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }
}
