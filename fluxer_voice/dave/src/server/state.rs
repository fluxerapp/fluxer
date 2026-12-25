// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::sync::{Arc, Mutex, MutexGuard};

use sha2::{Digest, Sha256};

use super::early::{EarlyKeyPackages, EarlyOutcomes};
use super::reference_set::ReferenceSet;
use super::replacement::Replacements;
use super::replica::{SignKind, Tape};
use super::{
    COMMITTED_BY_HISTORY_MAX, DaveFault, DaveFrame, DaveResult, INVALID_COMMIT_BLAME_REPORTERS_MIN,
    MLS_REFERENCE_BYTES, Payload, PeerKey, SERVER_BINARY_PAYLOAD_BYTES_MAX,
};
use crate::identity::USER_ID_DECIMAL_BYTES_MAX;
use crate::sys::safe::{ExternalSender, LeafKeys, key_package_leaf_keys};

const EXTERNAL_SENDER_PREFIX: &[u8] = b"fluxer_voice_external_sender:";

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct LeafMirror {
    pub(crate) leaves: BTreeMap<String, u32>,
    pub(crate) keys: BTreeMap<String, LeafKeys>,
    pub(crate) free: BTreeSet<u32>,
    pub(crate) next: u32,
}

impl LeafMirror {
    pub fn add(&mut self, identity: &str) -> u32 {
        if let Some(leaf) = self.leaves.get(identity) {
            return *leaf;
        }
        let leaf = match reuse_leaf(&mut self.free) {
            Some(leaf) => leaf,
            None => {
                let leaf = self.next;
                self.next += 1;
                leaf
            }
        };
        self.leaves.insert(identity.to_owned(), leaf);
        leaf
    }

    pub fn release(&mut self, identity: &str) -> Option<u32> {
        let leaf = self.leaves.remove(identity)?;
        self.keys.remove(identity);
        self.free.insert(leaf);
        Some(leaf)
    }

    pub fn forget(&mut self, identity: &str) {
        self.leaves.remove(identity);
        self.keys.remove(identity);
    }

    pub fn set_keys(&mut self, identity: &str, keys: LeafKeys) -> bool {
        if !self.leaves.contains_key(identity) {
            return false;
        }
        self.keys.insert(identity.to_owned(), keys);
        true
    }

    pub fn keys(&self, identity: &str) -> Option<&LeafKeys> {
        self.keys.get(identity)
    }

    pub fn holders<'a>(&'a self, keys: &'a LeafKeys) -> impl Iterator<Item = &'a str> + 'a {
        self.keys
            .iter()
            .filter(move |(_, held)| held.shares_a_key_with(keys))
            .map(|(identity, _)| identity.as_str())
    }

    pub fn leaf(&self, identity: &str) -> Option<u32> {
        self.leaves.get(identity).copied()
    }

    pub fn contains(&self, identity: &str) -> bool {
        self.leaves.contains_key(identity)
    }

    pub fn len(&self) -> usize {
        self.leaves.len()
    }

    pub fn is_empty(&self) -> bool {
        self.leaves.is_empty()
    }

    pub fn clear(&mut self) {
        *self = Self::default();
    }
}

#[cfg(not(fluxer_voice_dave_seeded_leaf_fault))]
fn reuse_leaf(free: &mut BTreeSet<u32>) -> Option<u32> {
    free.pop_first()
}

#[cfg(fluxer_voice_dave_seeded_leaf_fault)]
fn reuse_leaf(free: &mut BTreeSet<u32>) -> Option<u32> {
    free.pop_last()
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RoundJoiner {
    pub identity: String,
    pub proposal_refs: ReferenceSet,
    pub welcome_refs: ReferenceSet,
    pub leaf_keys: LeafKeys,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct PendingKeyPackage {
    pub(crate) package: Payload,
    pub(crate) leaf_keys: Option<LeafKeys>,
}

impl PendingKeyPackage {
    pub(crate) fn parse(package: Payload) -> Self {
        let leaf_keys = key_package_leaf_keys(&package);
        Self { package, leaf_keys }
    }
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct Round {
    pub bootstrap_by: Option<PeerKey>,
    pub bootstrap_proposals: BTreeMap<PeerKey, Payload>,
    pub bootstrap_proposal_order: Vec<PeerKey>,
    pub joiners: BTreeMap<PeerKey, RoundJoiner>,
    pub commit_candidates: BTreeSet<PeerKey>,
    pub proposal_refs: ReferenceSet,
    pub welcome_refs: ReferenceSet,
    pub candidate_excluded_refs: BTreeMap<PeerKey, (ReferenceSet, ReferenceSet)>,
    pub proposal_count: usize,
    pub timeout_failures: u32,
    pub removals: BTreeSet<PeerKey>,
    pub rotation: bool,
    pub proposal_bytes: usize,
    pub commit_deadline_extended: bool,
    pub issued: BTreeSet<[u8; MLS_REFERENCE_BYTES]>,
}

impl Round {
    pub(crate) fn log_issued(&mut self) {
        self.issued.extend(
            self.proposal_refs
                .references()
                .filter_map(|reference| <[u8; MLS_REFERENCE_BYTES]>::try_from(reference).ok()),
        );
    }

    pub(crate) fn issued_all(&self, references: &[u8]) -> bool {
        let (chunks, rest) = references.as_chunks::<MLS_REFERENCE_BYTES>();
        rest.is_empty()
            && chunks
                .iter()
                .all(|reference| self.issued.contains(reference))
    }
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub(crate) struct CommitParses {
    window: (u64, Option<u16>),
    pub(crate) parses: BTreeMap<PeerKey, u32>,
    pub(crate) foreign: BTreeMap<PeerKey, u32>,
    pub(crate) candidates: BTreeMap<PeerKey, Vec<u8>>,
}

impl CommitParses {
    pub(crate) fn window(&mut self, epoch: u64, transition_id: Option<u16>) -> &mut Self {
        if self.window != (epoch, transition_id) {
            *self = Self {
                window: (epoch, transition_id),
                ..Self::default()
            };
        }
        self
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PendingTransition {
    pub id: u16,
    pub required: BTreeSet<PeerKey>,
    pub outstanding: BTreeSet<PeerKey>,
    pub joiners: BTreeSet<PeerKey>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct CommittedBy {
    pub transition_id: u16,
    pub committer: PeerKey,
    pub recipients: BTreeSet<PeerKey>,
    pub voters: BTreeSet<PeerKey>,
    pub ready: BTreeSet<PeerKey>,
    pub reporters: BTreeSet<PeerKey>,
    pub charged: BTreeSet<PeerKey>,
    pub blamed: bool,
}

impl CommittedBy {
    pub fn new(
        transition_id: u16,
        committer: PeerKey,
        recipients: BTreeSet<PeerKey>,
        voters: BTreeSet<PeerKey>,
    ) -> Self {
        Self {
            transition_id,
            committer,
            recipients,
            voters,
            ready: BTreeSet::new(),
            reporters: BTreeSet::new(),
            charged: BTreeSet::new(),
            blamed: false,
        }
    }

    pub fn forget(&mut self, key: &str) {
        self.recipients.remove(key);
        self.voters.remove(key);
        self.ready.remove(key);
        self.reporters.remove(key);
        self.charged.remove(key);
    }

    pub fn settled(&self) -> bool {
        self.recipients
            .iter()
            .all(|key| self.ready.contains(key) || self.reporters.contains(key))
    }

    pub fn reporters_outvote_the_committer(&self) -> bool {
        let votes = self.reporters.intersection(&self.voters).count();
        votes >= INVALID_COMMIT_BLAME_REPORTERS_MIN && votes * 2 > self.voters.len()
    }
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct Transition {
    pub pending: Option<PendingTransition>,
    pub epoch_id: Option<u16>,
    pub committed_id: Option<u16>,
    pub committed_by: VecDeque<CommittedBy>,
    pub next_id: u16,
    pub prepared: BTreeMap<PeerKey, DaveFrame>,
}

impl Transition {
    pub fn committed_by(&self, transition_id: u16) -> Option<&CommittedBy> {
        self.committed_by
            .iter()
            .find(|committed_by| committed_by.transition_id == transition_id)
    }

    pub fn committed_by_mut(&mut self, transition_id: u16) -> Option<&mut CommittedBy> {
        self.committed_by
            .iter_mut()
            .find(|committed_by| committed_by.transition_id == transition_id)
    }

    pub fn record_commit(&mut self, committed_by: CommittedBy) {
        self.committed_by.retain(|earlier| {
            earlier.transition_id != committed_by.transition_id && !earlier.settled()
        });
        self.committed_by.push_back(committed_by);
        while self.committed_by.len() > COMMITTED_BY_HISTORY_MAX {
            self.committed_by.pop_front();
        }
    }

    pub fn forget_reports(&mut self, key: &str) {
        for committed_by in &mut self.committed_by {
            committed_by.forget(key);
        }
    }
}

pub(crate) type SharedSender = Arc<Mutex<ExternalSender>>;

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct RoundOutcomes {
    pub accepted: u64,
    pub timeouts: u64,
    pub invalid: u64,
    pub resets: u64,
}

pub struct DaveGroup {
    pub(crate) sender: Option<SharedSender>,
    pub(crate) package: Payload,
    pub(crate) group_id: u64,
    pub(crate) protocol_version: u16,
    pub(crate) epoch: u64,
    pub(crate) leaves: LeafMirror,
    pub(crate) group_ready: bool,
    pub(crate) active_count: usize,
    pub(crate) group_members: BTreeSet<PeerKey>,
    pub(crate) pending_keys: BTreeMap<PeerKey, PendingKeyPackage>,
    pub(crate) key_package_retries: BTreeSet<PeerKey>,
    pub(crate) invalid_commit_reports: BTreeMap<PeerKey, u32>,
    pub(crate) pending_removals: BTreeMap<PeerKey, String>,
    pub(crate) replacements: Replacements,
    pub(crate) round: Round,
    pub(crate) transition: Transition,
    pub(crate) outcomes: RoundOutcomes,
    pub(crate) early: Option<EarlyKeyPackages>,
    pub(crate) foreign_commits: u64,
    pub(crate) late_commits: u64,
    pub(crate) commit_parses: CommitParses,
    pub(crate) rounds_held: bool,
    pub(crate) tape: RefCell<Tape>,
}

impl DaveGroup {
    pub fn new(dave_group_id: &str, protocol_version: u16) -> DaveResult<Self> {
        if protocol_version == 0 {
            return Err(DaveFault::InvalidProtocolVersion);
        }
        let group_id = group_id_to_u64(dave_group_id)?;
        let sender = ExternalSender::new(protocol_version, sender_id(dave_group_id))
            .ok_or(DaveFault::ExternalSenderUnavailable)?;
        let package = sender
            .marshalled_package()
            .ok_or(DaveFault::ExternalSenderUnavailable)?;
        if package.is_empty() || package.len() > SERVER_BINARY_PAYLOAD_BYTES_MAX {
            return Err(DaveFault::ExternalSenderPackageInvalid);
        }
        let mut call = Self::with_sender(
            group_id,
            protocol_version,
            Arc::new(Mutex::new(sender)),
            Payload::from(package),
        );
        call.early = Some(EarlyKeyPackages::default());
        Ok(call)
    }

    fn with_sender(
        group_id: u64,
        protocol_version: u16,
        sender: SharedSender,
        package: Payload,
    ) -> Self {
        Self {
            sender: Some(sender),
            package,
            group_id,
            protocol_version,
            epoch: 0,
            leaves: LeafMirror::default(),
            group_ready: false,
            active_count: 0,
            group_members: BTreeSet::new(),
            pending_keys: BTreeMap::new(),
            key_package_retries: BTreeSet::new(),
            invalid_commit_reports: BTreeMap::new(),
            pending_removals: BTreeMap::new(),
            replacements: Replacements::default(),
            round: Round::default(),
            transition: Transition::default(),
            outcomes: RoundOutcomes::default(),
            early: None,
            foreign_commits: 0,
            late_commits: 0,
            commit_parses: CommitParses::default(),
            rounds_held: false,
            tape: RefCell::new(Tape::Off),
        }
    }

    pub fn outcomes(&self) -> RoundOutcomes {
        self.outcomes
    }

    pub fn rounds_held(&self) -> bool {
        self.rounds_held
    }

    pub fn round_idle(&self) -> bool {
        super::commit::idle(self)
    }

    pub fn round_needs(&self, key: &str) -> bool {
        self.round.joiners.contains_key(key)
            || (!self.group_ready
                && (self.round.commit_candidates.contains(key)
                    || self
                        .round
                        .bootstrap_proposal_order
                        .iter()
                        .any(|candidate| candidate == key)))
    }

    pub fn holds_pending_key_package(&self, key: &str) -> bool {
        self.pending_keys.contains_key(key)
    }

    pub fn holds_key_package(&self, key: &str) -> bool {
        self.pending_keys.contains_key(key) || self.group_members.contains(key)
    }

    pub fn known_peers(&self) -> impl Iterator<Item = &PeerKey> {
        let mut known: BTreeSet<&PeerKey> = self.group_members.iter().collect();
        known.extend(self.pending_keys.keys());
        known.extend(self.transition.prepared.keys());
        known.into_iter()
    }

    pub fn member_count(&self) -> usize {
        self.group_members.len()
    }

    pub fn close(&mut self) {
        self.sender = None;
    }

    pub fn require_sender(&self) -> DaveResult<MutexGuard<'_, ExternalSender>> {
        self.sender
            .as_ref()
            .ok_or(DaveFault::ExternalSenderClosed)?
            .lock()
            .map_err(|_| DaveFault::ExternalSenderClosed)
    }

    pub(crate) fn signed(
        &self,
        kind: SignKind,
        sign: impl FnOnce(&ExternalSender) -> Option<Vec<u8>>,
    ) -> DaveResult<Option<Payload>> {
        let sender = self.require_sender()?;
        let mut tape = self.tape.borrow_mut();
        if let Tape::Replay(signed) = &mut *tape {
            return match signed.pop_front() {
                Some(entry) if entry.kind == kind => Ok(entry.proposal),
                _ => Err(DaveFault::ReplicaDiverged),
            };
        }
        let proposal = sign(&sender)
            .filter(|proposal| !proposal.is_empty())
            .map(Payload::from);
        tape.record(kind, proposal.as_ref());
        Ok(proposal)
    }

    pub fn foreign_commits(&self) -> u64 {
        self.foreign_commits
    }

    pub fn late_commits(&self) -> u64 {
        self.late_commits
    }

    pub fn group_id(&self) -> u64 {
        self.group_id
    }

    pub fn protocol_version(&self) -> u16 {
        self.protocol_version
    }

    pub fn epoch(&self) -> u64 {
        self.epoch
    }

    pub fn group_ready(&self) -> bool {
        self.group_ready
    }

    pub fn ungrouped(&self) -> bool {
        self.epoch == 0
            && !self.group_ready
            && self.group_members.is_empty()
            && self.round.bootstrap_by.is_none()
            && self.round.joiners.is_empty()
            && self.transition.pending.is_none()
    }

    pub fn executing_transition(&self) -> Option<u16> {
        let pending = self.transition.pending.as_ref()?;
        (pending.required.len() < self.group_members.len()
            && pending.required.is_subset(&self.group_members))
        .then_some(pending.id)
    }

    pub fn active_count(&self) -> usize {
        self.active_count
    }

    pub fn external_sender_package(&self) -> &Payload {
        &self.package
    }

    pub fn leaves(&self) -> &LeafMirror {
        &self.leaves
    }

    pub fn committed_transition(&self) -> Option<u16> {
        self.transition.committed_id
    }

    pub fn prepared_transition(&self, peer: &str) -> Option<u16> {
        match self.transition.prepared.get(peer) {
            Some(DaveFrame::PrepareEpoch { transition_id, .. }) => Some(*transition_id),
            _ => None,
        }
    }

    pub fn commit_candidates(&self) -> &BTreeSet<PeerKey> {
        &self.round.commit_candidates
    }

    pub fn replacements(&self) -> &Replacements {
        &self.replacements
    }

    pub fn early_outcomes(&self) -> EarlyOutcomes {
        self.early
            .as_ref()
            .map_or_else(EarlyOutcomes::default, EarlyKeyPackages::outcomes)
    }
}

pub fn mls_identity(user_id: &str, session_id: &str) -> String {
    format!("voice:{user_id}:{session_id}")
}

pub fn sender_id(dave_group_id: &str) -> u64 {
    let mut hasher = Sha256::new();
    hasher.update(EXTERNAL_SENDER_PREFIX);
    hasher.update(dave_group_id.as_bytes());
    let digest = hasher.finalize();
    let mut prefix = [0u8; 8];
    prefix.copy_from_slice(&digest[..8]);
    u64::from_be_bytes(prefix) | 1
}

pub fn group_id_to_u64(dave_group_id: &str) -> DaveResult<u64> {
    if dave_group_id.is_empty() || dave_group_id.len() > USER_ID_DECIMAL_BYTES_MAX {
        return Err(DaveFault::InvalidGroupId);
    }
    if !dave_group_id.bytes().all(|byte| byte.is_ascii_digit()) {
        return Err(DaveFault::InvalidGroupId);
    }
    let id: u64 = dave_group_id
        .parse()
        .map_err(|_| DaveFault::InvalidGroupId)?;
    if id == 0 || id.to_string() != dave_group_id {
        return Err(DaveFault::InvalidGroupId);
    }
    Ok(id)
}
