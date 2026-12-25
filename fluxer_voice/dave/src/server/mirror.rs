// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::time::Duration;

use fluxer_voice_protocol::link::frame::{LINK_SNAPSHOT_BYTES_MAX, link_decode, link_encode};
use fluxer_voice_protocol::link::room::LINK_DAVE_ROSTER_MEMBERS_MAX;
use serde::{Deserialize, Serialize};

use super::early::{
    EARLY_KEY_PACKAGE_BYTES_MAX, EARLY_KEY_PACKAGE_CAP, EarlyKeyPackages, EarlyOutcomes, Slot,
};
use super::handover::SealedExternalSender;
use super::reference_set::ReferenceSet;
use super::replacement::Replacements;
use super::replica::{Tape, bytes, peer_key_valid};
use super::runtime::{ArmedTimer, DaveRuntime, DaveTimer};
use super::state::{
    CommitParses, CommittedBy, LeafMirror, PendingKeyPackage, PendingTransition, Round,
    RoundJoiner, RoundOutcomes, SharedSender, Transition,
};
use super::{
    COMMITTED_BY_HISTORY_MAX, DaveFault, DaveFrame, DaveGroup, DaveResult, MLS_REFERENCE_BYTES,
    PENDING_KEY_PACKAGE_BYTES_MAX, Payload, PeerKey, valid_proposals_payload,
};
use crate::sys::safe::{DAVE_ROSTER_IDENTITY_BYTES_MAX, LeafKeys};

pub const DAVE_MIRROR_SCHEMA: u16 = 4;
pub const DAVE_MIRROR_SCHEMA_OLDEST: u16 = 3;
pub const DAVE_MIRROR_SCHEMA_COMMITTED_HISTORY: u16 = 4;
pub const DAVE_MIRROR_BYTES_MAX: usize = LINK_SNAPSHOT_BYTES_MAX as usize;
pub const DAVE_MIRROR_ENTRIES_MAX: usize = LINK_DAVE_ROSTER_MEMBERS_MAX;
pub const DAVE_MIRROR_TIMER_AFTER_MAX: Duration = Duration::from_secs(60 * 60);

const SCHEMA_PREFIX_BYTES: usize = 2;
const LEAF_KEY_BYTES_MAX: usize = DAVE_ROSTER_IDENTITY_BYTES_MAX;

pub fn dave_mirror_schema_accepted(schema: u16) -> bool {
    let oldest = DAVE_MIRROR_SCHEMA
        .saturating_sub(1)
        .max(DAVE_MIRROR_SCHEMA_OLDEST);
    schema != 0 && (oldest..=DAVE_MIRROR_SCHEMA).contains(&schema)
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct CallMirror {
    pub step_seq: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub sealed_sender: Option<SealedExternalSender>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct LeafEntry {
    identity: String,
    leaf: u32,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    keys: Option<LeafKeysMirror>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct LeafKeysMirror {
    #[serde(with = "bytes")]
    signature_key: Vec<u8>,
    #[serde(with = "bytes")]
    encryption_key: Vec<u8>,
}

impl From<&LeafKeys> for LeafKeysMirror {
    fn from(keys: &LeafKeys) -> Self {
        Self {
            signature_key: keys.signature_key.clone(),
            encryption_key: keys.encryption_key.clone(),
        }
    }
}

impl LeafKeysMirror {
    fn import(self) -> DaveResult<LeafKeys> {
        let valid = |key: &[u8]| !key.is_empty() && key.len() <= LEAF_KEY_BYTES_MAX;
        check(valid(&self.signature_key) && valid(&self.encryption_key))?;
        Ok(LeafKeys {
            signature_key: self.signature_key,
            encryption_key: self.encryption_key,
        })
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct KeyedBytes {
    key: String,
    #[serde(with = "bytes")]
    bytes: Vec<u8>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct KeyedCount {
    key: String,
    count: u64,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct KeyedIdentity {
    key: String,
    identity: String,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct ReplacementsMirror {
    awaiting: Vec<KeyedCount>,
    sweep: u64,
    armed: bool,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct JoinerMirror {
    key: String,
    identity: String,
    #[serde(with = "bytes")]
    proposal_refs: Vec<u8>,
    #[serde(with = "bytes")]
    welcome_refs: Vec<u8>,
    leaf_keys: LeafKeysMirror,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct ExcludedMirror {
    key: String,
    #[serde(with = "bytes")]
    proposal_refs: Vec<u8>,
    #[serde(with = "bytes")]
    welcome_refs: Vec<u8>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct RoundMirror {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    bootstrap_by: Option<String>,
    bootstrap_proposals: Vec<KeyedBytes>,
    bootstrap_proposal_order: Vec<String>,
    joiners: Vec<JoinerMirror>,
    commit_candidates: Vec<String>,
    #[serde(with = "bytes")]
    proposal_refs: Vec<u8>,
    #[serde(with = "bytes")]
    welcome_refs: Vec<u8>,
    candidate_excluded_refs: Vec<ExcludedMirror>,
    proposal_count: u64,
    timeout_failures: u32,
    removals: Vec<String>,
    rotation: bool,
    proposal_bytes: u64,
    commit_deadline_extended: bool,
    #[serde(with = "bytes")]
    issued: Vec<u8>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct PendingTransitionMirror {
    id: u16,
    required: Vec<String>,
    outstanding: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    joiners: Vec<String>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct PreparedMirror {
    key: String,
    transition_id: u16,
    epoch: u64,
    protocol_version: u16,
    #[serde(rename = "committer")]
    _committer: bool,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct CommittedByMirror {
    committer: String,
    recipients: Vec<String>,
    ready: Vec<String>,
    reporters: Vec<String>,
    charged: Vec<String>,
    blamed: bool,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct CommittedEntryMirror {
    transition_id: u16,
    committer: String,
    recipients: Vec<String>,
    voters: Vec<String>,
    ready: Vec<String>,
    reporters: Vec<String>,
    charged: Vec<String>,
    blamed: bool,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct TransitionMirror {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pending: Option<PendingTransitionMirror>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    epoch_id: Option<u16>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    committed_id: Option<u16>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    committed_by: Option<CommittedByMirror>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    committed: Vec<CommittedEntryMirror>,
    next_id: u16,
    prepared: Vec<PreparedMirror>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct OutcomesMirror {
    accepted: u64,
    timeouts: u64,
    invalid: u64,
    resets: u64,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct EarlySlotMirror {
    key: String,
    user_id: String,
    session_id: String,
    protocol_version: u16,
    #[serde(with = "bytes")]
    key_package: Vec<u8>,
    sweep: u64,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct EarlyOutcomesMirror {
    held: u64,
    used: u64,
    expired: u64,
    refused: u64,
    mismatched: u64,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct EarlyMirror {
    slots: Vec<EarlySlotMirror>,
    prompted: Vec<String>,
    due: Vec<String>,
    sweep: u64,
    armed: bool,
    outcomes: EarlyOutcomesMirror,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct TimerMirror {
    timer: DaveTimer,
    generation: u64,
    transition_id: u16,
    after_ms: u64,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct GroupMirror {
    group_id: u64,
    protocol_version: u16,
    epoch: u64,
    #[serde(with = "bytes")]
    package: Vec<u8>,
    leaves: Vec<LeafEntry>,
    free_leaves: Vec<u32>,
    next_leaf: u32,
    group_ready: bool,
    active_count: u64,
    members: Vec<String>,
    pending_keys: Vec<KeyedBytes>,
    key_package_retries: Vec<String>,
    invalid_commit_reports: Vec<KeyedCount>,
    pending_removals: Vec<KeyedIdentity>,
    replacements: ReplacementsMirror,
    round: RoundMirror,
    transition: TransitionMirror,
    outcomes: OutcomesMirror,
    foreign_commits: u64,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    rounds_held: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    early: Option<EarlyMirror>,
    timers: Vec<TimerMirror>,
    next_generation: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    call: Option<CallMirror>,
}

fn check(valid: bool) -> DaveResult {
    valid.then_some(()).ok_or(DaveFault::MirrorInvalid)
}

fn count(value: usize) -> u64 {
    value as u64
}

fn size(value: u64) -> DaveResult<usize> {
    usize::try_from(value).map_err(|_| DaveFault::MirrorInvalid)
}

fn keys<'a>(keys: impl IntoIterator<Item = &'a PeerKey>) -> Vec<String> {
    keys.into_iter().cloned().collect()
}

fn key_set(keys: Vec<String>) -> DaveResult<BTreeSet<PeerKey>> {
    check(keys.len() <= DAVE_MIRROR_ENTRIES_MAX)?;
    let len = keys.len();
    let set: BTreeSet<PeerKey> = keys.into_iter().collect();
    check(set.len() == len && set.iter().all(|key| peer_key_valid(key)))?;
    Ok(set)
}

fn keyed<V>(entries: impl IntoIterator<Item = (String, V)>) -> DaveResult<BTreeMap<PeerKey, V>> {
    let mut map = BTreeMap::new();
    for (key, value) in entries {
        check(peer_key_valid(&key) && map.len() < DAVE_MIRROR_ENTRIES_MAX)?;
        check(map.insert(key, value).is_none())?;
    }
    Ok(map)
}

fn identity_valid(identity: &str) -> bool {
    !identity.is_empty() && identity.len() <= 2 * super::replica::DAVE_PEER_KEY_BYTES_MAX
}

fn refs(bytes: Vec<u8>) -> DaveResult<ReferenceSet> {
    ReferenceSet::parse(&bytes).map_err(|_| DaveFault::MirrorInvalid)
}

fn binary(bytes: &[u8]) -> Payload {
    Payload::from(bytes)
}

impl GroupMirror {
    pub(crate) fn export(runtime: &DaveRuntime, call: Option<CallMirror>) -> Self {
        let group = runtime.room();
        let leaves = &group.leaves;
        Self {
            group_id: group.group_id,
            protocol_version: group.protocol_version,
            epoch: group.epoch,
            package: group.package.to_vec(),
            leaves: leaves
                .leaves
                .iter()
                .map(|(identity, leaf)| LeafEntry {
                    identity: identity.clone(),
                    leaf: *leaf,
                    keys: leaves.keys.get(identity).map(LeafKeysMirror::from),
                })
                .collect(),
            free_leaves: leaves.free.iter().copied().collect(),
            next_leaf: leaves.next,
            group_ready: group.group_ready,
            active_count: count(group.active_count),
            members: keys(&group.group_members),
            pending_keys: group
                .pending_keys
                .iter()
                .map(|(key, pending)| KeyedBytes {
                    key: key.clone(),
                    bytes: pending.package.to_vec(),
                })
                .collect(),
            key_package_retries: keys(&group.key_package_retries),
            invalid_commit_reports: group
                .invalid_commit_reports
                .iter()
                .map(|(key, reports)| KeyedCount {
                    key: key.clone(),
                    count: u64::from(*reports),
                })
                .collect(),
            pending_removals: group
                .pending_removals
                .iter()
                .map(|(key, identity)| KeyedIdentity {
                    key: key.clone(),
                    identity: identity.clone(),
                })
                .collect(),
            replacements: ReplacementsMirror {
                awaiting: group
                    .replacements
                    .awaiting
                    .iter()
                    .map(|(key, sweep)| KeyedCount {
                        key: key.clone(),
                        count: *sweep,
                    })
                    .collect(),
                sweep: group.replacements.sweep,
                armed: group.replacements.armed,
            },
            round: round_mirror(&group.round),
            transition: transition_mirror(&group.transition),
            outcomes: OutcomesMirror {
                accepted: group.outcomes.accepted,
                timeouts: group.outcomes.timeouts,
                invalid: group.outcomes.invalid,
                resets: group.outcomes.resets,
            },
            foreign_commits: group.foreign_commits,
            rounds_held: group.rounds_held,
            early: group.early.as_ref().map(early_mirror),
            timers: runtime
                .timers()
                .iter()
                .map(|(timer, armed)| TimerMirror {
                    timer: *timer,
                    generation: armed.generation,
                    transition_id: armed.transition_id,
                    after_ms: u64::try_from(armed.after.as_millis()).unwrap_or(u64::MAX),
                })
                .collect(),
            next_generation: runtime.next_generation(),
            call,
        }
    }

    fn fits_schema(&self, schema: u16) -> bool {
        if schema >= DAVE_MIRROR_SCHEMA_COMMITTED_HISTORY {
            self.transition.committed_by.is_none()
        } else {
            self.transition.committed.is_empty()
        }
    }

    pub(crate) fn encode(&self, schema: u16) -> DaveResult<Vec<u8>> {
        if !dave_mirror_schema_accepted(schema) || !self.fits_schema(schema) {
            return Err(DaveFault::MirrorSchema);
        }
        let body = link_encode(self).map_err(|_| DaveFault::MirrorInvalid)?;
        let mut bytes = Vec::with_capacity(SCHEMA_PREFIX_BYTES + body.len());
        bytes.extend_from_slice(&schema.to_be_bytes());
        bytes.extend_from_slice(&body);
        check(bytes.len() <= DAVE_MIRROR_BYTES_MAX)?;
        Ok(bytes)
    }

    pub(crate) fn decode(bytes: &[u8]) -> DaveResult<Self> {
        check(bytes.len() > SCHEMA_PREFIX_BYTES && bytes.len() <= DAVE_MIRROR_BYTES_MAX)?;
        let schema = u16::from_be_bytes([bytes[0], bytes[1]]);
        if !dave_mirror_schema_accepted(schema) {
            return Err(DaveFault::MirrorSchema);
        }
        match schema {
            DAVE_MIRROR_SCHEMA_OLDEST..=DAVE_MIRROR_SCHEMA => {
                let mirror: Self = link_decode(&bytes[SCHEMA_PREFIX_BYTES..])
                    .map_err(|_| DaveFault::MirrorInvalid)?;
                check(mirror.fits_schema(schema))?;
                Ok(mirror)
            }
            _ => Err(DaveFault::MirrorSchema),
        }
    }

    pub(crate) fn group_id(&self) -> u64 {
        self.group_id
    }

    pub(crate) fn protocol_version(&self) -> u16 {
        self.protocol_version
    }

    pub(crate) fn epoch(&self) -> u64 {
        self.epoch
    }

    pub(crate) fn take_call(&mut self) -> Option<CallMirror> {
        self.call.take()
    }

    pub(crate) fn import(self, sender: SharedSender, package: &Payload) -> DaveResult<DaveRuntime> {
        if self.protocol_version == 0 {
            return Err(DaveFault::InvalidProtocolVersion);
        }
        let sender_version = sender
            .lock()
            .map_err(|_| DaveFault::ExternalSenderClosed)?
            .version();
        check(self.protocol_version == sender_version && self.group_id != 0)?;
        if self.package[..] != package[..] {
            return Err(DaveFault::ExternalSenderPackageInvalid);
        }
        check(self.call.is_none() && self.early.is_some())?;
        let version = self.protocol_version;
        let leaves = leaf_mirror(self.leaves, self.free_leaves, self.next_leaf)?;
        let pending_keys = keyed(
            self.pending_keys
                .into_iter()
                .map(|entry| (entry.key, entry.bytes)),
        )?;
        check(pending_keys.values().all(|key_package| {
            !key_package.is_empty() && key_package.len() <= PENDING_KEY_PACKAGE_BYTES_MAX
        }))?;
        let invalid_commit_reports = keyed(
            self.invalid_commit_reports
                .into_iter()
                .map(|entry| (entry.key, entry.count)),
        )?
        .into_iter()
        .map(|(key, reports)| {
            Ok((
                key,
                u32::try_from(reports).map_err(|_| DaveFault::MirrorInvalid)?,
            ))
        })
        .collect::<DaveResult<BTreeMap<PeerKey, u32>>>()?;
        let pending_removals = keyed(
            self.pending_removals
                .into_iter()
                .map(|entry| (entry.key, entry.identity)),
        )?;
        check(
            pending_removals
                .values()
                .all(|identity| identity_valid(identity)),
        )?;
        let replacements = Replacements {
            awaiting: keyed(
                self.replacements
                    .awaiting
                    .into_iter()
                    .map(|entry| (entry.key, entry.count)),
            )?,
            sweep: self.replacements.sweep,
            armed: self.replacements.armed,
        };
        let early = self
            .early
            .map(|early| import_early(early, version))
            .transpose()?;
        let timers = import_timers(self.timers)?;
        let group_members = key_set(self.members)?;
        let transition = import_transition(self.transition, version)?;
        let room = DaveGroup {
            sender: Some(sender),
            package: package.clone(),
            group_id: self.group_id,
            protocol_version: version,
            epoch: self.epoch,
            leaves,
            group_ready: self.group_ready,
            active_count: size(self.active_count)?,
            group_members,
            pending_keys: pending_keys
                .into_iter()
                .map(|(key, bytes)| (key, PendingKeyPackage::parse(binary(&bytes))))
                .collect(),
            key_package_retries: key_set(self.key_package_retries)?,
            invalid_commit_reports,
            pending_removals,
            replacements,
            round: import_round(self.round)?,
            transition,
            outcomes: RoundOutcomes {
                accepted: self.outcomes.accepted,
                timeouts: self.outcomes.timeouts,
                invalid: self.outcomes.invalid,
                resets: self.outcomes.resets,
            },
            early,
            foreign_commits: self.foreign_commits,
            late_commits: 0,
            commit_parses: CommitParses::default(),
            rounds_held: self.rounds_held,
            tape: RefCell::new(Tape::Off),
        };
        check(room.active_count <= DAVE_MIRROR_ENTRIES_MAX)?;
        DaveRuntime::from_parts(room, timers, self.next_generation)
    }
}

fn leaf_mirror(entries: Vec<LeafEntry>, free: Vec<u32>, next: u32) -> DaveResult<LeafMirror> {
    check(entries.len() <= DAVE_MIRROR_ENTRIES_MAX && free.len() <= DAVE_MIRROR_ENTRIES_MAX)?;
    let mut mirror = LeafMirror {
        next,
        ..LeafMirror::default()
    };
    let mut used = BTreeSet::new();
    for entry in entries {
        check(identity_valid(&entry.identity) && entry.leaf < next && used.insert(entry.leaf))?;
        if let Some(keys) = entry.keys {
            mirror.keys.insert(entry.identity.clone(), keys.import()?);
        }
        check(mirror.leaves.insert(entry.identity, entry.leaf).is_none())?;
    }
    let free_len = free.len();
    mirror.free = free.into_iter().collect();
    check(
        mirror.free.len() == free_len
            && mirror
                .free
                .iter()
                .all(|leaf| *leaf < next && !used.contains(leaf))
            && (used.len() + mirror.free.len()) as u64 <= u64::from(next),
    )?;
    Ok(mirror)
}

fn round_mirror(round: &Round) -> RoundMirror {
    RoundMirror {
        bootstrap_by: round.bootstrap_by.clone(),
        bootstrap_proposals: round
            .bootstrap_proposals
            .iter()
            .map(|(key, proposal)| KeyedBytes {
                key: key.clone(),
                bytes: proposal.to_vec(),
            })
            .collect(),
        bootstrap_proposal_order: round.bootstrap_proposal_order.clone(),
        joiners: round
            .joiners
            .iter()
            .map(|(key, joiner)| JoinerMirror {
                key: key.clone(),
                identity: joiner.identity.clone(),
                proposal_refs: joiner.proposal_refs.as_bytes().to_vec(),
                welcome_refs: joiner.welcome_refs.as_bytes().to_vec(),
                leaf_keys: LeafKeysMirror::from(&joiner.leaf_keys),
            })
            .collect(),
        commit_candidates: keys(&round.commit_candidates),
        proposal_refs: round.proposal_refs.as_bytes().to_vec(),
        welcome_refs: round.welcome_refs.as_bytes().to_vec(),
        candidate_excluded_refs: round
            .candidate_excluded_refs
            .iter()
            .map(|(key, (proposal_refs, welcome_refs))| ExcludedMirror {
                key: key.clone(),
                proposal_refs: proposal_refs.as_bytes().to_vec(),
                welcome_refs: welcome_refs.as_bytes().to_vec(),
            })
            .collect(),
        proposal_count: count(round.proposal_count),
        timeout_failures: round.timeout_failures,
        removals: keys(&round.removals),
        rotation: round.rotation,
        proposal_bytes: count(round.proposal_bytes),
        commit_deadline_extended: round.commit_deadline_extended,
        issued: round.issued.iter().flatten().copied().collect(),
    }
}

fn import_round(round: RoundMirror) -> DaveResult<Round> {
    let bootstrap_proposals = keyed(
        round
            .bootstrap_proposals
            .into_iter()
            .map(|entry| (entry.key, entry.bytes)),
    )?;
    check(
        bootstrap_proposals
            .values()
            .all(|proposal| valid_proposals_payload(proposal)),
    )?;
    check(
        round.bootstrap_proposal_order.len() <= DAVE_MIRROR_ENTRIES_MAX
            && round
                .bootstrap_proposal_order
                .iter()
                .all(|key| peer_key_valid(key)),
    )?;
    check(round.bootstrap_by.as_deref().is_none_or(peer_key_valid))?;
    let joiners = keyed(round.joiners.into_iter().map(|joiner| {
        let key = joiner.key.clone();
        (key, joiner)
    }))?
    .into_iter()
    .map(|(key, joiner)| {
        check(identity_valid(&joiner.identity))?;
        Ok((
            key,
            RoundJoiner {
                identity: joiner.identity,
                proposal_refs: refs(joiner.proposal_refs)?,
                welcome_refs: refs(joiner.welcome_refs)?,
                leaf_keys: joiner.leaf_keys.import()?,
            },
        ))
    })
    .collect::<DaveResult<BTreeMap<PeerKey, RoundJoiner>>>()?;
    let candidate_excluded_refs = keyed(
        round
            .candidate_excluded_refs
            .into_iter()
            .map(|entry| (entry.key.clone(), entry)),
    )?
    .into_iter()
    .map(|(key, entry)| Ok((key, (refs(entry.proposal_refs)?, refs(entry.welcome_refs)?))))
    .collect::<DaveResult<_>>()?;
    let (issued, rest) = round.issued.as_chunks::<MLS_REFERENCE_BYTES>();
    check(rest.is_empty())?;
    let issued_len = issued.len();
    let issued: BTreeSet<[u8; MLS_REFERENCE_BYTES]> = issued.iter().copied().collect();
    check(issued.len() == issued_len)?;
    let proposal_refs = refs(round.proposal_refs)?;
    Ok(Round {
        bootstrap_by: round.bootstrap_by,
        bootstrap_proposals: bootstrap_proposals
            .into_iter()
            .map(|(key, proposal)| (key, binary(&proposal)))
            .collect(),
        bootstrap_proposal_order: round.bootstrap_proposal_order,
        joiners,
        commit_candidates: key_set(round.commit_candidates)?,
        proposal_refs,
        welcome_refs: refs(round.welcome_refs)?,
        candidate_excluded_refs,
        proposal_count: size(round.proposal_count)?,
        timeout_failures: round.timeout_failures,
        removals: key_set(round.removals)?,
        rotation: round.rotation,
        proposal_bytes: size(round.proposal_bytes)?,
        commit_deadline_extended: round.commit_deadline_extended,
        issued,
    })
}

fn transition_mirror(transition: &Transition) -> TransitionMirror {
    TransitionMirror {
        pending: transition
            .pending
            .as_ref()
            .map(|pending| PendingTransitionMirror {
                id: pending.id,
                required: keys(&pending.required),
                outstanding: keys(&pending.outstanding),
                joiners: keys(&pending.joiners),
            }),
        epoch_id: transition.epoch_id,
        committed_id: transition.committed_id,
        committed_by: None,
        committed: transition
            .committed_by
            .iter()
            .map(|committed_by| CommittedEntryMirror {
                transition_id: committed_by.transition_id,
                committer: committed_by.committer.clone(),
                recipients: keys(&committed_by.recipients),
                voters: keys(&committed_by.voters),
                ready: keys(&committed_by.ready),
                reporters: keys(&committed_by.reporters),
                charged: keys(&committed_by.charged),
                blamed: committed_by.blamed,
            })
            .collect(),
        next_id: transition.next_id,
        prepared: transition
            .prepared
            .iter()
            .filter_map(|(key, frame)| match frame {
                DaveFrame::PrepareEpoch {
                    transition_id,
                    epoch,
                    protocol_version,
                } => Some(PreparedMirror {
                    key: key.clone(),
                    transition_id: *transition_id,
                    epoch: *epoch,
                    protocol_version: *protocol_version,
                    _committer: true,
                }),
                _ => None,
            })
            .collect(),
    }
}

fn import_transition(transition: TransitionMirror, version: u16) -> DaveResult<Transition> {
    let pending = transition
        .pending
        .map(|pending| {
            let required = key_set(pending.required)?;
            let outstanding = key_set(pending.outstanding)?;
            let joiners = key_set(pending.joiners)?;
            check(outstanding.is_subset(&required) && joiners.is_subset(&required))?;
            Ok(PendingTransition {
                id: pending.id,
                required,
                outstanding,
                joiners,
            })
        })
        .transpose()?;
    let prepared = keyed(transition.prepared.into_iter().map(|prepared| {
        let key = prepared.key.clone();
        (key, prepared)
    }))?
    .into_iter()
    .map(|(key, prepared)| {
        check(prepared.protocol_version == version)?;
        Ok((
            key,
            DaveFrame::PrepareEpoch {
                transition_id: prepared.transition_id,
                epoch: prepared.epoch,
                protocol_version: prepared.protocol_version,
            },
        ))
    })
    .collect::<DaveResult<_>>()?;
    let committed_by = import_committed_history(
        transition.committed_by,
        transition.committed,
        transition.committed_id,
    )?;
    Ok(Transition {
        pending,
        epoch_id: transition.epoch_id,
        committed_id: transition.committed_id,
        committed_by,
        next_id: transition.next_id,
        prepared,
    })
}

fn import_committed_history(
    single: Option<CommittedByMirror>,
    entries: Vec<CommittedEntryMirror>,
    committed_id: Option<u16>,
) -> DaveResult<VecDeque<CommittedBy>> {
    check(single.is_none() || entries.is_empty())?;
    check(entries.len() <= COMMITTED_BY_HISTORY_MAX)?;
    let entries = match single {
        Some(single) => vec![CommittedEntryMirror {
            transition_id: committed_id.ok_or(DaveFault::MirrorInvalid)?,
            voters: single.recipients.clone(),
            committer: single.committer,
            recipients: single.recipients,
            ready: single.ready,
            reporters: single.reporters,
            charged: single.charged,
            blamed: single.blamed,
        }],
        None => entries,
    };
    check(
        entries
            .last()
            .is_none_or(|last| Some(last.transition_id) == committed_id),
    )?;
    let mut ids = BTreeSet::new();
    entries
        .into_iter()
        .map(|entry| {
            check(ids.insert(entry.transition_id))?;
            import_committed_by(entry)
        })
        .collect()
}

fn import_committed_by(committed_by: CommittedEntryMirror) -> DaveResult<CommittedBy> {
    let recipients = key_set(committed_by.recipients)?;
    let voters = key_set(committed_by.voters)?;
    let ready = key_set(committed_by.ready)?;
    let reporters = key_set(committed_by.reporters)?;
    let charged = key_set(committed_by.charged)?;
    check(
        peer_key_valid(&committed_by.committer)
            && !recipients.contains(&committed_by.committer)
            && voters.is_subset(&recipients)
            && ready.is_subset(&recipients)
            && reporters.is_subset(&recipients)
            && charged.is_subset(&reporters),
    )?;
    Ok(CommittedBy {
        transition_id: committed_by.transition_id,
        committer: committed_by.committer,
        recipients,
        voters,
        ready,
        reporters,
        charged,
        blamed: committed_by.blamed,
    })
}

fn early_mirror(early: &EarlyKeyPackages) -> EarlyMirror {
    EarlyMirror {
        slots: early
            .slots
            .iter()
            .map(|(key, slot)| EarlySlotMirror {
                key: key.clone(),
                user_id: slot.user_id.clone(),
                session_id: slot.session_id.clone(),
                protocol_version: slot.protocol_version,
                key_package: slot.key_package.to_vec(),
                sweep: slot.sweep,
            })
            .collect(),
        prompted: keys(&early.prompted),
        due: early.due.clone(),
        sweep: early.sweep,
        armed: early.armed,
        outcomes: EarlyOutcomesMirror {
            held: early.outcomes.held,
            used: early.outcomes.used,
            expired: early.outcomes.expired,
            refused: early.outcomes.refused,
            mismatched: early.outcomes.mismatched,
        },
    }
}

fn import_early(early: EarlyMirror, version: u16) -> DaveResult<EarlyKeyPackages> {
    check(early.slots.len() <= EARLY_KEY_PACKAGE_CAP)?;
    let slots = keyed(early.slots.into_iter().map(|slot| (slot.key.clone(), slot)))?;
    let mut bytes = 0usize;
    let mut imported = BTreeMap::new();
    for (key, slot) in slots {
        check(
            !slot.key_package.is_empty()
                && slot.protocol_version == version
                && identity_valid(&slot.user_id)
                && identity_valid(&slot.session_id),
        )?;
        bytes = bytes
            .checked_add(slot.key_package.len())
            .ok_or(DaveFault::MirrorInvalid)?;
        imported.insert(
            key,
            Slot {
                user_id: slot.user_id,
                session_id: slot.session_id,
                protocol_version: slot.protocol_version,
                key_package: binary(&slot.key_package),
                sweep: slot.sweep,
            },
        );
    }
    check(bytes <= EARLY_KEY_PACKAGE_BYTES_MAX)?;
    let due_len = early.due.len();
    let due: BTreeSet<&String> = early.due.iter().collect();
    check(due.len() == due_len && due.iter().all(|key| imported.contains_key(*key)))?;
    Ok(EarlyKeyPackages {
        slots: imported,
        prompted: key_set(early.prompted)?,
        due: early.due,
        bytes,
        sweep: early.sweep,
        armed: early.armed,
        outcomes: EarlyOutcomes {
            held: early.outcomes.held,
            used: early.outcomes.used,
            expired: early.outcomes.expired,
            refused: early.outcomes.refused,
            mismatched: early.outcomes.mismatched,
        },
    })
}

fn import_timers(timers: Vec<TimerMirror>) -> DaveResult<BTreeMap<DaveTimer, ArmedTimer>> {
    let mut armed = BTreeMap::new();
    for timer in timers {
        let after = Duration::from_millis(timer.after_ms);
        check(after <= DAVE_MIRROR_TIMER_AFTER_MAX)?;
        let entry = ArmedTimer {
            generation: timer.generation,
            transition_id: timer.transition_id,
            after,
        };
        check(armed.insert(timer.timer, entry).is_none())?;
    }
    Ok(armed)
}
