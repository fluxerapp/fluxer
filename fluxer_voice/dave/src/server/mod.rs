// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod commit;
pub mod early;
pub mod handover;
pub mod key_package;
pub mod membership;
pub mod mirror;
pub mod peers;
pub mod prompt;
pub mod proposal;
pub mod reference_set;
pub mod removal;
pub mod replacement;
pub mod replica;
pub mod room;
pub mod runtime;
pub mod state;
pub mod transition;

use std::sync::Arc;
use std::time::Duration;

use fluxer_voice_protocol::signalling::{VoiceCloseCode, VoiceOpcode};

pub use crate::transition::{
    PROPOSAL_HISTORY_BYTES_MAX, PROPOSALS_PAYLOAD_BYTES_MAX, SERVER_BINARY_PAYLOAD_BYTES_MAX,
    TRANSITION_BLOB_BYTES_MAX,
};
pub use early::{EarlyKeyPackages, EarlyOutcomes};
pub use handover::{HandoverContext, HandoverKeyPair, SealTo, SealedExternalSender};
pub use mirror::{DAVE_MIRROR_SCHEMA, DAVE_MIRROR_SCHEMA_OLDEST, dave_mirror_schema_accepted};
pub use peers::{PeerKey, PeerView, Roster};
pub use replica::{Replication, Role};
pub use room::{DaveRoom, Demotion};
pub use runtime::{DaveInput, DaveOutput, DaveRuntime, DaveTimer};
pub use state::{DaveGroup, RoundOutcomes};

pub const COMMIT_TIMEOUT: Duration = Duration::from_secs(10);
pub const TRANSITION_READY_TIMEOUT: Duration = Duration::from_secs(2);
pub const ROTATION_INTERVAL: Duration = Duration::from_secs(15 * 60);
pub const INITIAL_TRANSITION_ID: u16 = 0;
pub const TRANSITION_ID_MAX: u16 = u16::MAX;
pub const MLS_REFERENCE_BYTES: usize = 48;
pub const BOOTSTRAP_CANDIDATE_CAP: usize = 64;
pub const PENDING_KEY_PACKAGE_CAP: usize = 64;
pub const PENDING_KEY_PACKAGE_BYTES_MAX: usize = crate::sys::safe::DAVE_MLS_INPUT_BYTES_MAX;
pub const COMMIT_TIMEOUT_FAILURE_LIMIT: u32 = 2;
pub const INVALID_COMMIT_REPORT_LIMIT: u32 = 2;
pub const INVALID_COMMIT_BLAME_REPORTERS_MIN: usize = 2;
pub const COMMITTED_BY_HISTORY_MAX: usize = 4;
pub const COMMIT_PARSES_PER_PEER_MAX: u32 = 4;
pub const FOREIGN_COMMITS_PER_PEER_MAX: u32 = 3;
pub const ROUND_PROPOSALS_MAX: usize = crate::sys::safe::PROPOSAL_SETS_MAX;
pub const ROUND_PROPOSAL_BYTES_MAX: usize = PROPOSALS_PAYLOAD_BYTES_MAX;

pub type Payload = Arc<[u8]>;

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum DaveFrame {
    ExecuteTransition {
        transition_id: u16,
    },
    PrepareEpoch {
        transition_id: u16,
        epoch: u64,
        protocol_version: u16,
    },
    ExternalSenderPackage(Payload),
    Proposals(Payload),
    AnnounceCommit(Payload),
    Welcome(Payload),
}

impl DaveFrame {
    pub fn opcode(&self) -> VoiceOpcode {
        match self {
            Self::ExecuteTransition { .. } => VoiceOpcode::DaveExecuteTransition,
            Self::PrepareEpoch { .. } => VoiceOpcode::DavePrepareEpoch,
            Self::ExternalSenderPackage(_) => VoiceOpcode::MlsExternalSenderPackage,
            Self::Proposals(_) => VoiceOpcode::MlsProposals,
            Self::AnnounceCommit(_) => VoiceOpcode::MlsAnnounceCommit,
            Self::Welcome(_) => VoiceOpcode::MlsWelcome,
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum DaveEffect {
    Deliver { to: PeerKey, frame: DaveFrame },
    Close { to: PeerKey, close: DaveClose },
    ArmTransitionTimer { transition_id: u16, after: Duration },
    ArmCommitTimer { transition_id: u16, after: Duration },
    CancelCommitTimer,
    ArmRotationTimer { after: Duration },
    ArmEarlyKeyPackageTimer { after: Duration },
    ArmReplacementTimer { after: Duration },
    CancelRotationTimer,
    CancelTransitionTimer,
    RoundStarted { proposals: usize },
    Keyed { key: PeerKey },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DaveClose {
    MalformedCommitWelcome,
    InvalidCommitLimit,
}

impl DaveClose {
    pub fn code(self) -> VoiceCloseCode {
        match self {
            Self::MalformedCommitWelcome => VoiceCloseCode::DecodeError,
            Self::InvalidCommitLimit => VoiceCloseCode::SessionNoLongerValid,
        }
    }

    pub fn reason(self) -> &'static str {
        match self {
            Self::MalformedCommitWelcome => "invalid_dave_commit_welcome",
            Self::InvalidCommitLimit => "invalid_dave_commit_limit",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DaveFault {
    InvalidGroupId,
    InvalidProtocolVersion,
    LeafMirrorInvalid,
    ExternalSenderUnavailable,
    ExternalSenderPackageInvalid,
    ExternalSenderClosed,
    ProposalMetadataFailed,
    ProposalMergeFailed,
    RemoveProposalFailed,
    ReferenceSetInvalid,
    RoundStateInvalid,
    MirrorInvalid,
    MirrorSchema,
    ReplicaStepInvalid,
    ReplicaGap,
    ReplicaDiverged,
    NotSequencer,
    NotReplica,
    HandoverRefused,
}

pub type DaveResult<T = ()> = Result<T, DaveFault>;

pub fn valid_proposals_payload(payload: &[u8]) -> bool {
    !payload.is_empty() && payload.len() <= PROPOSALS_PAYLOAD_BYTES_MAX
}

fn deliver(out: &mut Vec<DaveEffect>, to: &str, frame: DaveFrame) {
    out.push(DaveEffect::Deliver {
        to: to.to_owned(),
        frame,
    });
}
