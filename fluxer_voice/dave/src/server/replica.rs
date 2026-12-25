// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;

use fluxer_voice_protocol::link::frame::{link_decode, link_encode};
use fluxer_voice_protocol::link::room::LINK_FORWARDED_FRAME_BYTES_MAX;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use super::peers::{PeerView, Roster};
use super::runtime::{DaveInput, DaveTimer};
use super::{DaveFault, DaveResult, Payload, PeerKey};

pub const DAVE_STEP_BYTES_MAX: usize = LINK_FORWARDED_FRAME_BYTES_MAX;
pub const DAVE_PEER_KEY_BYTES_MAX: usize = 128;

const ROSTER_DIGEST_DOMAIN: &[u8] = b"fluxer_voice_dave_roster:";

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub enum Role {
    #[default]
    Sequencer,
    Replica,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SignKind {
    Add,
    Remove,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct Signed {
    pub kind: SignKind,
    pub proposal: Option<Payload>,
}

#[derive(Debug, Default)]
pub(crate) enum Tape {
    #[default]
    Off,
    Record(Vec<Signed>),
    Replay(VecDeque<Signed>),
}

impl Tape {
    pub(crate) fn record(&mut self, kind: SignKind, proposal: Option<&Payload>) {
        if let Self::Record(signed) = self {
            signed.push(Signed {
                kind,
                proposal: proposal.cloned(),
            });
        }
    }
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct Replication {
    pub steps: Vec<Vec<u8>>,
    pub resync: bool,
}

impl Replication {
    pub fn is_empty(&self) -> bool {
        self.steps.is_empty() && !self.resync
    }
}

pub fn roster_digest(roster: &Roster) -> [u8; 32] {
    let mut hasher = Sha256::new();
    hasher.update(ROSTER_DIGEST_DOMAIN);
    hasher.update((roster.len() as u64).to_be_bytes());
    for (key, peer) in roster {
        for field in [key.as_str(), &peer.user_id, &peer.session_id] {
            hasher.update((field.len() as u64).to_be_bytes());
            hasher.update(field.as_bytes());
        }
        hasher.update([u8::from(peer.roster_pending)]);
        hasher.update(peer.dave_protocol_version.to_be_bytes());
    }
    hasher.finalize().into()
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct PeerWire {
    pub user_id: String,
    pub session_id: String,
    pub roster_pending: bool,
    pub dave_protocol_version: u16,
}

impl From<&PeerView> for PeerWire {
    fn from(peer: &PeerView) -> Self {
        Self {
            user_id: peer.user_id.clone(),
            session_id: peer.session_id.clone(),
            roster_pending: peer.roster_pending,
            dave_protocol_version: peer.dave_protocol_version,
        }
    }
}

impl From<PeerWire> for PeerView {
    fn from(peer: PeerWire) -> Self {
        Self {
            user_id: peer.user_id,
            session_id: peer.session_id,
            roster_pending: peer.roster_pending,
            dave_protocol_version: peer.dave_protocol_version,
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum StepOp {
    Joined {
        key: PeerKey,
    },
    Left {
        key: PeerKey,
        peer: PeerWire,
    },
    Replaced {
        key: PeerKey,
        peer: PeerWire,
    },
    Drive {
        key: PeerKey,
    },
    KeyPackage {
        key: PeerKey,
        #[serde(with = "bytes")]
        key_package: Vec<u8>,
    },
    EarlyKeyPackage {
        key: PeerKey,
        #[serde(with = "bytes")]
        key_package: Vec<u8>,
    },
    CommitWelcome {
        key: PeerKey,
        #[serde(with = "bytes")]
        payload: Vec<u8>,
    },
    TransitionReady {
        key: PeerKey,
        transition_id: u16,
    },
    InvalidCommitWelcome {
        key: PeerKey,
        transition_id: u16,
    },
    TimerExpired {
        timer: DaveTimer,
        generation: u64,
    },
    AnnounceReset {
        key: PeerKey,
    },
    HoldRounds,
    ReleaseRounds,
}

impl StepOp {
    pub(crate) fn of(input: &DaveInput<'_>) -> Self {
        match *input {
            DaveInput::MemberJoined { key } => Self::Joined {
                key: key.to_owned(),
            },
            DaveInput::MemberLeft { key, peer } => Self::Left {
                key: key.to_owned(),
                peer: peer.into(),
            },
            DaveInput::MemberReplaced { key, peer } => Self::Replaced {
                key: key.to_owned(),
                peer: peer.into(),
            },
            DaveInput::Drive { key } => Self::Drive {
                key: key.to_owned(),
            },
            DaveInput::KeyPackage { key, key_package } => Self::KeyPackage {
                key: key.to_owned(),
                key_package: key_package.to_vec(),
            },
            DaveInput::EarlyKeyPackage { key, key_package } => Self::EarlyKeyPackage {
                key: key.to_owned(),
                key_package: key_package.to_vec(),
            },
            DaveInput::CommitWelcome { key, payload } => Self::CommitWelcome {
                key: key.to_owned(),
                payload: payload.to_vec(),
            },
            DaveInput::TransitionReady { key, transition_id } => Self::TransitionReady {
                key: key.to_owned(),
                transition_id,
            },
            DaveInput::InvalidCommitWelcome { key, transition_id } => Self::InvalidCommitWelcome {
                key: key.to_owned(),
                transition_id,
            },
            DaveInput::TimerExpired { timer, generation } => {
                Self::TimerExpired { timer, generation }
            }
            DaveInput::AnnounceReset { key } => Self::AnnounceReset {
                key: key.to_owned(),
            },
            DaveInput::HoldRounds => Self::HoldRounds,
            DaveInput::ReleaseRounds => Self::ReleaseRounds,
        }
    }

    fn key(&self) -> Option<&str> {
        match self {
            Self::TimerExpired { .. } | Self::HoldRounds | Self::ReleaseRounds => None,
            Self::Joined { key }
            | Self::Left { key, .. }
            | Self::Replaced { key, .. }
            | Self::Drive { key }
            | Self::KeyPackage { key, .. }
            | Self::EarlyKeyPackage { key, .. }
            | Self::CommitWelcome { key, .. }
            | Self::TransitionReady { key, .. }
            | Self::InvalidCommitWelcome { key, .. }
            | Self::AnnounceReset { key } => Some(key),
        }
    }

    fn valid(&self) -> bool {
        self.key().is_none_or(peer_key_valid)
    }

    pub(crate) fn with_input<T>(&self, run: impl FnOnce(DaveInput<'_>) -> T) -> T {
        let left;
        let input = match self {
            Self::Joined { key } => DaveInput::MemberJoined { key },
            Self::Left { key, peer } => {
                left = PeerView::from(peer.clone());
                DaveInput::MemberLeft { key, peer: &left }
            }
            Self::Replaced { key, peer } => {
                left = PeerView::from(peer.clone());
                DaveInput::MemberReplaced { key, peer: &left }
            }
            Self::Drive { key } => DaveInput::Drive { key },
            Self::KeyPackage { key, key_package } => DaveInput::KeyPackage { key, key_package },
            Self::EarlyKeyPackage { key, key_package } => {
                DaveInput::EarlyKeyPackage { key, key_package }
            }
            Self::CommitWelcome { key, payload } => DaveInput::CommitWelcome { key, payload },
            Self::TransitionReady { key, transition_id } => DaveInput::TransitionReady {
                key,
                transition_id: *transition_id,
            },
            Self::InvalidCommitWelcome { key, transition_id } => DaveInput::InvalidCommitWelcome {
                key,
                transition_id: *transition_id,
            },
            Self::TimerExpired { timer, generation } => DaveInput::TimerExpired {
                timer: *timer,
                generation: *generation,
            },
            Self::AnnounceReset { key } => DaveInput::AnnounceReset { key },
            Self::HoldRounds => DaveInput::HoldRounds,
            Self::ReleaseRounds => DaveInput::ReleaseRounds,
        };
        run(input)
    }
}

pub(crate) fn peer_key_valid(key: &str) -> bool {
    !key.is_empty() && key.len() <= DAVE_PEER_KEY_BYTES_MAX
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct SignedWire {
    pub kind: SignKind,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        with = "optional_bytes"
    )]
    pub proposal: Option<Vec<u8>>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct StepWire {
    pub seq: u64,
    #[serde(with = "bytes::fixed")]
    pub roster: [u8; 32],
    pub op: StepOp,
    pub signed: Vec<SignedWire>,
}

impl StepWire {
    pub(crate) fn new(seq: u64, roster: &Roster, op: StepOp, signed: Vec<Signed>) -> Self {
        Self {
            seq,
            roster: roster_digest(roster),
            op,
            signed: signed
                .into_iter()
                .map(|entry| SignedWire {
                    kind: entry.kind,
                    proposal: entry.proposal.map(|proposal| proposal.to_vec()),
                })
                .collect(),
        }
    }

    pub(crate) fn encode(&self) -> Option<Vec<u8>> {
        link_encode(self)
            .ok()
            .filter(|bytes| bytes.len() <= DAVE_STEP_BYTES_MAX)
    }

    pub(crate) fn decode(bytes: &[u8]) -> DaveResult<Self> {
        if bytes.is_empty() || bytes.len() > DAVE_STEP_BYTES_MAX {
            return Err(DaveFault::ReplicaStepInvalid);
        }
        let step: Self = link_decode(bytes).map_err(|_| DaveFault::ReplicaStepInvalid)?;
        let signed_valid = step.signed.iter().all(|entry| {
            entry
                .proposal
                .as_ref()
                .is_none_or(|proposal| crate::server::valid_proposals_payload(proposal))
        });
        if step.seq == 0 || !step.op.valid() || !signed_valid {
            return Err(DaveFault::ReplicaStepInvalid);
        }
        Ok(step)
    }

    pub(crate) fn tape(&self) -> VecDeque<Signed> {
        self.signed
            .iter()
            .map(|entry| Signed {
                kind: entry.kind,
                proposal: entry.proposal.as_deref().map(Payload::from),
            })
            .collect()
    }
}

pub(crate) mod bytes {
    use serde::de::{SeqAccess, Visitor};
    use serde::{Deserializer, Serializer};

    pub fn serialize<S: Serializer>(bytes: &[u8], serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_bytes(bytes)
    }

    pub(crate) struct BytesVisitor;

    impl<'de> Visitor<'de> for BytesVisitor {
        type Value = Vec<u8>;

        fn expecting(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            formatter.write_str("bytes")
        }

        fn visit_bytes<E: serde::de::Error>(self, bytes: &[u8]) -> Result<Vec<u8>, E> {
            Ok(bytes.to_vec())
        }

        fn visit_byte_buf<E: serde::de::Error>(self, bytes: Vec<u8>) -> Result<Vec<u8>, E> {
            Ok(bytes)
        }

        fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Vec<u8>, A::Error> {
            let mut bytes = Vec::with_capacity(seq.size_hint().unwrap_or(0).min(4_096));
            while let Some(byte) = seq.next_element::<u8>()? {
                bytes.push(byte);
            }
            Ok(bytes)
        }
    }

    pub fn deserialize<'de, D: Deserializer<'de>>(deserializer: D) -> Result<Vec<u8>, D::Error> {
        deserializer.deserialize_bytes(BytesVisitor)
    }

    pub mod fixed {
        use serde::de::Error as _;
        use serde::{Deserializer, Serializer};

        pub fn serialize<S: Serializer, const N: usize>(
            bytes: &[u8; N],
            serializer: S,
        ) -> Result<S::Ok, S::Error> {
            serializer.serialize_bytes(bytes)
        }

        pub fn deserialize<'de, D: Deserializer<'de>, const N: usize>(
            deserializer: D,
        ) -> Result<[u8; N], D::Error> {
            let bytes = deserializer.deserialize_bytes(super::BytesVisitor)?;
            let len = bytes.len();
            bytes
                .try_into()
                .map_err(|_| D::Error::invalid_length(len, &"a fixed byte count"))
        }
    }
}

pub(crate) mod optional_bytes {
    use serde::{Deserialize, Deserializer, Serializer};

    #[derive(Deserialize)]
    struct Wrapped(#[serde(with = "super::bytes")] Vec<u8>);

    pub fn serialize<S: Serializer>(
        bytes: &Option<Vec<u8>>,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        match bytes {
            Some(bytes) => serializer.serialize_bytes(bytes),
            None => serializer.serialize_none(),
        }
    }

    pub fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<Option<Vec<u8>>, D::Error> {
        Ok(Option::<Wrapped>::deserialize(deserializer)?.map(|Wrapped(bytes)| bytes))
    }
}
