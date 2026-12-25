// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;

use serde::{Deserialize, Serialize};

use super::room::{Feedback, LINK_ROOM_WANTS_MAX, LINK_WANT_CLASS_MAX, PeerLeftReason};
use super::snapshot::{CodecState, ForwardSet, LinkWant, MediaAssignment, PeerGrants};
use super::{LinkWireError, check};
use crate::media_contract::RTCP_NACK_SEQUENCES_MAX;
use crate::migrate::control::SourceKey;
use crate::migrate::{
    voice_migrate_conn_valid, voice_migrate_room_valid, voice_migrate_server_id_valid,
    voice_migrate_user_id_valid,
};
use crate::qos::wire_enum;
use crate::signalling::{
    VOICE_RTP_RID_BYTES_MAX, VOICE_VIDEO_LAYERS_PER_SOURCE_MAX, VoiceMediaSource,
};
use crate::stage::StageNodeRole;

pub const ALPN_STAGE_LINK: &[u8] = b"flx-voice-stage-1";
pub const STAGE_ROSTER_CHANGES_MAX: usize = 1_024;
pub const STAGE_SPEAKING_EDGES_MAX: usize = 1_024;
pub const STAGE_SPEAKING_FLAGS_MASK: u8 = 0b111;
pub const STAGE_SPEAKER_VIDEO_LAYERS_MAX: usize =
    VoiceMediaSource::ALL.len() * (VOICE_VIDEO_LAYERS_PER_SOURCE_MAX + 1);

wire_enum!(StageDetachReason {
    Shrunk => "shrunk",
    Reparented => "reparented",
    Closed => "closed",
    Deposed => "deposed",
});

fn conn(value: &str, field: &'static str) -> Result<(), LinkWireError> {
    check(voice_migrate_conn_valid(value), field)
}

fn server(value: &str, field: &'static str) -> Result<(), LinkWireError> {
    check(voice_migrate_server_id_valid(value), field)
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StageHello {
    pub room: String,
    pub tree_epoch: u64,
    pub root_epoch: u64,
    pub role: StageNodeRole,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub parent: Option<String>,
}

impl StageHello {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(voice_migrate_room_valid(&self.room), "hello.room")?;
        check(self.tree_epoch >= 1, "hello.tree_epoch")?;
        check(self.root_epoch >= 1, "hello.root_epoch")?;
        check(
            self.parent.is_some() == self.role.has_parent(),
            "hello.parent",
        )?;
        self.parent
            .as_deref()
            .map_or(Ok(()), |parent| server(parent, "hello.parent"))
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StageSpeaker {
    pub user_id: String,
    pub conn: String,
    pub node: String,
    pub grants: PeerGrants,
    pub assignment: MediaAssignment,
    pub published: Vec<SourceKey>,
    pub codecs: CodecState,
}

impl StageSpeaker {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(
            voice_migrate_user_id_valid(&self.user_id),
            "speaker.user_id",
        )?;
        conn(&self.conn, "speaker.conn")?;
        server(&self.node, "speaker.node")?;
        check(
            self.assignment.video.len() <= STAGE_SPEAKER_VIDEO_LAYERS_MAX,
            "speaker.assignment.video",
        )?;
        let mut rids = BTreeSet::new();
        for layer in &self.assignment.video {
            check(
                !layer.rid.is_empty() && layer.rid.len() <= VOICE_RTP_RID_BYTES_MAX,
                "speaker.assignment.video",
            )?;
            if !rids.insert((layer.source, layer.rid.as_str())) {
                return Err(LinkWireError::Duplicate("speaker.assignment.rid"));
            }
        }
        let mut ssrcs = BTreeSet::new();
        for ssrc in self.assignment.ssrcs() {
            check(ssrc != 0, "speaker.assignment")?;
            if !ssrcs.insert(ssrc) {
                return Err(LinkWireError::Duplicate("speaker.assignment.ssrc"));
            }
        }
        let published: BTreeSet<SourceKey> = self.published.iter().copied().collect();
        if published.len() != self.published.len() {
            return Err(LinkWireError::Duplicate("speaker.published"));
        }
        check(!self.codecs.audio.is_empty(), "speaker.codecs")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SpeakerChange {
    Add(Box<StageSpeaker>),
    Update(Box<StageSpeaker>),
    Remove {
        conn: String,
        reason: PeerLeftReason,
    },
}

impl SpeakerChange {
    pub fn conn(&self) -> &str {
        match self {
            Self::Add(speaker) | Self::Update(speaker) => &speaker.conn,
            Self::Remove { conn, .. } => conn,
        }
    }

    pub fn speaker(&self) -> Option<&StageSpeaker> {
        match self {
            Self::Add(speaker) | Self::Update(speaker) => Some(speaker),
            Self::Remove { .. } => None,
        }
    }

    pub fn validate(&self) -> Result<(), LinkWireError> {
        match self.speaker() {
            Some(speaker) => speaker.validate(),
            None => conn(self.conn(), "change.conn"),
        }
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SpeakerRosterDelta {
    pub root_epoch: u64,
    pub seq: u64,
    pub changes: Vec<SpeakerChange>,
}

impl SpeakerRosterDelta {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(self.root_epoch >= 1, "roster.root_epoch")?;
        check(self.seq >= 1, "roster.seq")?;
        check(
            !self.changes.is_empty() && self.changes.len() <= STAGE_ROSTER_CHANGES_MAX,
            "roster.changes",
        )?;
        let mut conns = BTreeSet::new();
        for change in &self.changes {
            change.validate()?;
            if !conns.insert(change.conn()) {
                return Err(LinkWireError::Duplicate("roster.conn"));
            }
        }
        Ok(())
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SpeakerRequest {
    pub request: u64,
    pub origin: String,
    pub change: SpeakerChange,
}

impl SpeakerRequest {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(self.request >= 1, "request.request")?;
        server(&self.origin, "request.origin")?;
        self.change.validate()?;
        check(
            self.change
                .speaker()
                .is_none_or(|speaker| speaker.node == self.origin),
            "request.origin",
        )
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SpeakerRefusal {
    pub root_epoch: u64,
    pub origin: String,
    pub conn: String,
    pub ssrc: u32,
}

impl SpeakerRefusal {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(self.root_epoch >= 1, "refusal.root_epoch")?;
        server(&self.origin, "refusal.origin")?;
        conn(&self.conn, "refusal.conn")?;
        check(self.ssrc != 0, "refusal.ssrc")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SpeakerYield {
    pub origin: String,
    pub conn: String,
    pub ssrc: u32,
}

impl SpeakerYield {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        server(&self.origin, "yield.origin")?;
        conn(&self.conn, "yield.conn")?;
        check(self.ssrc != 0, "yield.ssrc")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StageSpeakingEdge {
    pub origin: String,
    pub conn: String,
    pub ssrc: u32,
    pub flags: u8,
    pub at_ms: u64,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct AudienceCount {
    pub tree_epoch: u64,
    pub listeners: u64,
    pub speakers: u32,
    pub nodes: u32,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Reroot {
    pub new_root: String,
    pub root_epoch: u64,
    pub seq: u64,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum StageMessage {
    Hello(StageHello),
    Roster(SpeakerRosterDelta),
    ForwardSet {
        root_epoch: u64,
        set: ForwardSet,
    },
    SpeakerRequest(SpeakerRequest),
    SpeakerRefused(SpeakerRefusal),
    SpeakerYield(SpeakerYield),
    SpeakingEdges(Vec<StageSpeakingEdge>),
    SpeakingFlags(Vec<StageSpeakingEdge>),
    AudienceCount(AudienceCount),
    Wants {
        version: u64,
        wants: Vec<LinkWant>,
    },
    Feedback {
        ssrc: u32,
        kind: Feedback,
    },
    Reroot(Reroot),
    Detach {
        tree_epoch: u64,
        reason: StageDetachReason,
    },
}

impl StageMessage {
    pub const fn root_epoch(&self) -> Option<u64> {
        match self {
            Self::Roster(delta) => Some(delta.root_epoch),
            Self::ForwardSet { root_epoch, .. } => Some(*root_epoch),
            Self::Reroot(reroot) => Some(reroot.root_epoch),
            Self::SpeakerRefused(refusal) => Some(refusal.root_epoch),
            _ => None,
        }
    }

    pub fn validate(&self) -> Result<(), LinkWireError> {
        match self {
            Self::Hello(hello) => hello.validate(),
            Self::Roster(delta) => delta.validate(),
            Self::ForwardSet { root_epoch, set } => {
                check(*root_epoch >= 1, "forward_set.root_epoch")?;
                set.validate()
            }
            Self::SpeakerRequest(request) => request.validate(),
            Self::SpeakerRefused(refusal) => refusal.validate(),
            Self::SpeakerYield(request) => request.validate(),
            Self::SpeakingEdges(edges) | Self::SpeakingFlags(edges) => {
                check(
                    !edges.is_empty() && edges.len() <= STAGE_SPEAKING_EDGES_MAX,
                    "edges",
                )?;
                let mut ssrcs = BTreeSet::new();
                for edge in edges {
                    server(&edge.origin, "edges.origin")?;
                    conn(&edge.conn, "edges.conn")?;
                    check(edge.ssrc != 0, "edges.ssrc")?;
                    check(edge.flags & !STAGE_SPEAKING_FLAGS_MASK == 0, "edges.flags")?;
                    if !ssrcs.insert(edge.ssrc) {
                        return Err(LinkWireError::Duplicate("edges.ssrc"));
                    }
                }
                Ok(())
            }
            Self::AudienceCount(count) => {
                check(count.tree_epoch >= 1, "count.tree_epoch")?;
                check(count.nodes >= 1, "count.nodes")
            }
            Self::Wants { wants, .. } => {
                check(wants.len() <= LINK_ROOM_WANTS_MAX, "wants")?;
                let mut ssrcs = BTreeSet::new();
                for want in wants {
                    check(want.ssrc != 0 && want.quality <= 100, "wants")?;
                    check(
                        want.class.is_none_or(|class| class <= LINK_WANT_CLASS_MAX),
                        "wants.class",
                    )?;
                    if !ssrcs.insert(want.ssrc) {
                        return Err(LinkWireError::Duplicate("wants.ssrc"));
                    }
                }
                Ok(())
            }
            Self::Feedback { ssrc, kind } => {
                check(*ssrc != 0, "ssrc")?;
                match kind {
                    Feedback::Nack(seqs) => check(
                        !seqs.is_empty() && seqs.len() <= RTCP_NACK_SEQUENCES_MAX,
                        "feedback.nack",
                    ),
                    Feedback::Remb(bps) => check(*bps >= 1, "feedback.remb"),
                    Feedback::Pli | Feedback::Fir => Ok(()),
                }
            }
            Self::Reroot(reroot) => {
                server(&reroot.new_root, "reroot.new_root")?;
                check(reroot.root_epoch >= 2, "reroot.root_epoch")
            }
            Self::Detach { tree_epoch, .. } => check(*tree_epoch >= 1, "detach.tree_epoch"),
        }
    }
}
