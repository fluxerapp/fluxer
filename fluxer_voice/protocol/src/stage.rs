// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

use crate::migrate::control::{LinkGrant, MIG_LINK_TTL_S_MAX, MigBody};
use crate::migrate::{
    MigrateWireError, check, voice_migrate_certificate_hashes_valid, voice_migrate_endpoint_valid,
    voice_migrate_room_valid, voice_migrate_server_id_valid,
};
use crate::qos::wire_enum;
use crate::signalling::{VOICE_DAVE_PROTOCOL_VERSION, VoiceCloseCode};

pub const VOICE_STAGE_CAPABILITY: &str = "stage.1";
pub const VOICE_STAGE_DAVE_PROTOCOL_VERSION: u16 = 0;
pub const STAGE_ROLE_METADATA_KEY: &str = "stage_role";
pub const STAGE_ROOM_METADATA_KEY: &str = "room";
pub const STAGE_GUILD_METADATA_KEY: &str = "guild_id";
pub const STAGE_DM_CALL_METADATA_KEY: &str = "dm_call";
pub const STAGE_CHILDREN_MAX: usize = 4_096;

wire_enum!(StageRole {
    Speaker => "speaker",
    Audience => "audience",
});

impl StageRole {
    pub const fn publishes(self) -> bool {
        matches!(self, Self::Speaker)
    }

    pub const fn listed(self) -> bool {
        matches!(self, Self::Speaker)
    }
}

wire_enum!(RoomKind {
    Voice => "voice",
    Stage => "stage",
});

wire_enum!(MediaProtection {
    Dave => "dave",
    Transport => "transport",
});

wire_enum!(StageNodeRole {
    Root => "root",
    Relay => "relay",
    Leaf => "leaf",
});

wire_enum!(StageParentFaultKind {
    Lapsed => "lapsed",
    Unreachable => "unreachable",
});

impl StageNodeRole {
    pub const fn has_parent(self) -> bool {
        !matches!(self, Self::Root)
    }

    pub const fn takes_children(self) -> bool {
        !matches!(self, Self::Leaf)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct StageFacts {
    stage: bool,
    role: StageRole,
}

#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
pub enum StageFactsError {
    #[error("the metadata claim is not a JSON object: {0}")]
    Malformed(String),
    #[error("stage metadata field {0} is not a string")]
    NotAString(&'static str),
    #[error("unknown stage role {0:?}")]
    UnknownRole(String),
    #[error("stage metadata field {0} does not fit the rest of the claim")]
    Inconsistent(&'static str),
    #[error("the stage metadata is for room {claimed:?}, not the connect room")]
    RoomMismatch { claimed: String },
}

impl StageFactsError {
    pub const fn code(&self) -> &'static str {
        match self {
            Self::Malformed(_) => "malformed",
            Self::NotAString(_) => "not_a_string",
            Self::UnknownRole(_) => "unknown_role",
            Self::Inconsistent(_) => "inconsistent",
            Self::RoomMismatch { .. } => "room_mismatch",
        }
    }
}

impl StageFacts {
    pub const VOICE: Self = Self {
        stage: false,
        role: StageRole::Speaker,
    };

    pub const fn in_stage(role: StageRole) -> Self {
        Self { stage: true, role }
    }

    pub const fn is_stage(self) -> bool {
        self.stage
    }

    pub const fn role(self) -> StageRole {
        self.role
    }

    pub const fn kind(self) -> RoomKind {
        if self.stage {
            RoomKind::Stage
        } else {
            RoomKind::Voice
        }
    }

    pub const fn media_protection(self) -> MediaProtection {
        self.kind().media_protection()
    }

    pub fn from_metadata(metadata: &str, room: &str) -> Result<Self, StageFactsError> {
        let fields: Map<String, Value> = serde_json::from_str(metadata)
            .map_err(|error| StageFactsError::Malformed(error.to_string()))?;
        let Some(role) = fields.get(STAGE_ROLE_METADATA_KEY) else {
            return if fields.contains_key(STAGE_ROOM_METADATA_KEY) {
                Err(StageFactsError::Inconsistent(STAGE_ROOM_METADATA_KEY))
            } else {
                Ok(Self::VOICE)
            };
        };
        let role = role
            .as_str()
            .ok_or(StageFactsError::NotAString(STAGE_ROLE_METADATA_KEY))?;
        let role = StageRole::from_wire_value(role)
            .ok_or_else(|| StageFactsError::UnknownRole(role.to_owned()))?;
        if fields.contains_key(STAGE_DM_CALL_METADATA_KEY) {
            return Err(StageFactsError::Inconsistent(STAGE_DM_CALL_METADATA_KEY));
        }
        if !fields
            .get(STAGE_GUILD_METADATA_KEY)
            .is_some_and(Value::is_string)
        {
            return Err(StageFactsError::Inconsistent(STAGE_GUILD_METADATA_KEY));
        }
        let claimed = fields
            .get(STAGE_ROOM_METADATA_KEY)
            .ok_or(StageFactsError::Inconsistent(STAGE_ROOM_METADATA_KEY))?
            .as_str()
            .ok_or(StageFactsError::NotAString(STAGE_ROOM_METADATA_KEY))?;
        if claimed != room {
            return Err(StageFactsError::RoomMismatch {
                claimed: claimed.to_owned(),
            });
        }
        Ok(Self::in_stage(role))
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, thiserror::Error)]
#[error(
    "a {} claim cannot join a {} room",
    .claim.wire_value(),
    .pinned.wire_value()
)]
pub struct RoomKindMismatch {
    pub pinned: RoomKind,
    pub claim: RoomKind,
}

impl RoomKindMismatch {
    pub const fn close_code(self) -> VoiceCloseCode {
        VoiceCloseCode::RoomKindMismatch
    }
}

impl RoomKind {
    pub const fn admits(self, facts: StageFacts) -> Result<(), RoomKindMismatch> {
        let claim = facts.kind();
        if matches!(
            (self, claim),
            (Self::Voice, Self::Voice) | (Self::Stage, Self::Stage)
        ) {
            Ok(())
        } else {
            Err(RoomKindMismatch {
                pinned: self,
                claim,
            })
        }
    }

    pub const fn media_protection(self) -> MediaProtection {
        match self {
            Self::Voice => MediaProtection::Dave,
            Self::Stage => MediaProtection::Transport,
        }
    }
}

impl MediaProtection {
    pub const fn end_to_end_encrypted(self) -> bool {
        matches!(self, Self::Dave)
    }

    pub const fn announced_dave_protocol_version(self, negotiated: u16) -> u16 {
        match self {
            Self::Dave => negotiated,
            Self::Transport => VOICE_STAGE_DAVE_PROTOCOL_VERSION,
        }
    }

    pub const fn accepts_dave_protocol_version(self, version: u16) -> bool {
        match self {
            Self::Dave => version == VOICE_DAVE_PROTOCOL_VERSION,
            Self::Transport => version == VOICE_STAGE_DAVE_PROTOCOL_VERSION,
        }
    }
}

fn link_grant_valid(grant: &LinkGrant, field: &'static str) -> Result<(), MigrateWireError> {
    let peer = &grant.peer;
    check(
        voice_migrate_server_id_valid(&peer.server_id)
            && voice_migrate_endpoint_valid(&peer.address)
            && !peer.certificate_hashes.is_empty()
            && voice_migrate_certificate_hashes_valid(&peer.certificate_hashes)
            && grant.generation >= 1
            && grant.secret != [0; 32]
            && (1..=MIG_LINK_TTL_S_MAX).contains(&grant.ttl_s),
        field,
    )
}

fn epochs(tree_epoch: u64, root_epoch: u64) -> Result<(), MigrateWireError> {
    check(tree_epoch >= 1, "tree_epoch")?;
    check(root_epoch >= 1, "root_epoch")
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StageAttach {
    pub room: String,
    pub tree_epoch: u64,
    pub root_epoch: u64,
    pub role: StageNodeRole,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub parent: Option<LinkGrant>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub child: Option<LinkGrant>,
}

impl MigBody for StageAttach {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_room_valid(&self.room), "room")?;
        epochs(self.tree_epoch, self.root_epoch)?;
        if let Some(parent) = &self.parent {
            link_grant_valid(parent, "parent")?;
        }
        if let Some(child) = &self.child {
            link_grant_valid(child, "child")?;
        }
        let consistent = match (self.role, &self.parent, &self.child) {
            (_, Some(_), Some(_)) => false,
            (StageNodeRole::Root, parent, _) => parent.is_none(),
            (StageNodeRole::Relay, parent, child) => parent.is_some() || child.is_some(),
            (StageNodeRole::Leaf, parent, _) => parent.is_some(),
        };
        if consistent {
            Ok(())
        } else {
            Err(MigrateWireError::Inconsistent("role"))
        }
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StageDetach {
    pub room: String,
    pub tree_epoch: u64,
}

impl MigBody for StageDetach {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_room_valid(&self.room), "room")?;
        check(self.tree_epoch >= 1, "tree_epoch")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StageStatusQuery {
    pub room: String,
}

impl MigBody for StageStatusQuery {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_room_valid(&self.room), "room")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StageParentFault {
    pub kind: StageParentFaultKind,
    pub peer: String,
    pub for_ms: u64,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StageStatus {
    pub room: String,
    pub tree_epoch: u64,
    pub root_epoch: u64,
    pub role: StageNodeRole,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub parent: Option<String>,
    pub children: Vec<String>,
    pub listeners: u64,
    pub speakers: u32,
    pub local_speakers: u32,
    pub egress_bps: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub parent_fault: Option<StageParentFault>,
}

impl MigBody for StageStatus {
    fn validate(&self) -> Result<(), MigrateWireError> {
        check(voice_migrate_room_valid(&self.room), "room")?;
        epochs(self.tree_epoch, self.root_epoch)?;
        check(
            self.parent
                .as_deref()
                .is_none_or(voice_migrate_server_id_valid),
            "parent",
        )?;
        check(self.parent.is_some() == self.role.has_parent(), "parent")?;
        check(
            self.children.len() <= STAGE_CHILDREN_MAX
                && (self.role.takes_children() || self.children.is_empty()),
            "children",
        )?;
        let mut children = BTreeSet::new();
        for child in &self.children {
            check(voice_migrate_server_id_valid(child), "children")?;
            if self.parent.as_ref() == Some(child) || !children.insert(child) {
                return Err(MigrateWireError::Duplicate("children"));
            }
        }
        let Some(fault) = &self.parent_fault else {
            return Ok(());
        };
        check(
            self.parent.is_some() && voice_migrate_server_id_valid(&fault.peer),
            "parent_fault",
        )?;
        let consistent = match fault.kind {
            StageParentFaultKind::Lapsed => self.parent.as_ref() == Some(&fault.peer),
            StageParentFaultKind::Unreachable => !children.contains(&fault.peer),
        };
        if consistent {
            Ok(())
        } else {
            Err(MigrateWireError::Inconsistent("parent_fault"))
        }
    }
}
