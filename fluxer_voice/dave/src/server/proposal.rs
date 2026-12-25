// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use super::peers::Roster;
use super::reference_set::ReferenceSet;
use super::replica::SignKind;
use super::{
    BOOTSTRAP_CANDIDATE_CAP, DaveEffect, DaveFault, DaveFrame, DaveGroup, DaveResult,
    MLS_REFERENCE_BYTES, PENDING_KEY_PACKAGE_CAP, PROPOSALS_PAYLOAD_BYTES_MAX, Payload, PeerKey,
    deliver, valid_proposals_payload,
};
use crate::identity::{derive_user_id, encode_composite_identity};

pub type ExcludedRefs = BTreeMap<PeerKey, (ReferenceSet, ReferenceSet)>;

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ProposalWithRefs {
    pub target: PeerKey,
    pub proposal: Payload,
    pub proposal_refs: ReferenceSet,
    pub welcome_refs: ReferenceSet,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RoundRefs {
    pub proposal_refs: ReferenceSet,
    pub welcome_refs: ReferenceSet,
    pub excluded: ExcludedRefs,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct BootstrapExtension {
    pub late_proposal: Payload,
    pub new_candidate_payload: Payload,
    pub late_proposal_refs: ReferenceSet,
    pub late_welcome_refs: ReferenceSet,
}

pub fn proposal_with_metadata(
    target: &str,
    proposal: Payload,
    room: &DaveGroup,
) -> DaveResult<ProposalWithRefs> {
    let metadata = room
        .require_sender()?
        .proposal_metadata(&proposal)
        .ok_or(DaveFault::ProposalMetadataFailed)?;
    let proposal_refs =
        ReferenceSet::parse(&metadata.proposal_refs).map_err(|_| DaveFault::ReferenceSetInvalid)?;
    let welcome_refs =
        ReferenceSet::parse(&metadata.welcome_refs).map_err(|_| DaveFault::ReferenceSetInvalid)?;
    Ok(ProposalWithRefs {
        target: target.to_owned(),
        proposal,
        proposal_refs,
        welcome_refs,
    })
}

pub fn sign_add_proposal(
    joiner: &str,
    key_package: &[u8],
    roster: &Roster,
    room: &DaveGroup,
) -> DaveResult<Option<Payload>> {
    let Some(peer) = roster.get(joiner) else {
        return Ok(None);
    };
    let Ok(identity) = encode_composite_identity(&peer.user_id, &peer.session_id) else {
        return Ok(None);
    };
    let expected_user_id = derive_user_id(identity.as_bytes());
    room.signed(SignKind::Add, |sender| {
        sender.add_proposal(room.group_id, room.epoch, expected_user_id, key_package)
    })
}

pub fn bootstrap_proposals(
    candidates: &[PeerKey],
    room: &DaveGroup,
) -> DaveResult<Vec<ProposalWithRefs>> {
    candidates
        .iter()
        .map(|target| {
            let proposal = room
                .round
                .bootstrap_proposals
                .get(target)
                .cloned()
                .ok_or(DaveFault::RoundStateInvalid)?;
            proposal_with_metadata(target, proposal, room)
        })
        .collect()
}

pub(crate) fn single_reference(set: &ReferenceSet) -> DaveResult<&[u8]> {
    match set.references().collect::<Vec<_>>()[..] {
        [reference] => Ok(reference),
        _ => Err(DaveFault::ReferenceSetInvalid),
    }
}

fn distinct_single_reference_set(references: &[&[u8]]) -> DaveResult<ReferenceSet> {
    if references.len() > BOOTSTRAP_CANDIDATE_CAP {
        return Err(DaveFault::ReferenceSetInvalid);
    }
    ReferenceSet::from_references(references).map_err(|_| DaveFault::ReferenceSetInvalid)
}

pub fn bootstrap_reference_state(proposals: &[ProposalWithRefs]) -> DaveResult<RoundRefs> {
    let mut proposal_refs = Vec::with_capacity(proposals.len());
    let mut welcome_refs = Vec::with_capacity(proposals.len());
    let mut excluded = ExcludedRefs::new();
    for proposal in proposals {
        proposal_refs.push(single_reference(&proposal.proposal_refs)?);
        welcome_refs.push(single_reference(&proposal.welcome_refs)?);
        excluded.insert(
            proposal.target.clone(),
            (
                proposal.proposal_refs.clone(),
                proposal.welcome_refs.clone(),
            ),
        );
    }
    Ok(RoundRefs {
        proposal_refs: distinct_single_reference_set(&proposal_refs)?,
        welcome_refs: distinct_single_reference_set(&welcome_refs)?,
        excluded,
    })
}

pub fn bootstrap_candidate_effects(
    candidates: &[PeerKey],
    proposals: &[ProposalWithRefs],
    round: &RoundRefs,
    room: &DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    for candidate in candidates {
        let others: Vec<&[u8]> = proposals
            .iter()
            .filter(|proposal| &proposal.target != candidate)
            .map(|proposal| &proposal.proposal[..])
            .collect();
        let merged = require_merged_proposals(&others, BOOTSTRAP_CANDIDATE_CAP, room)?;
        let payload = proposal_with_metadata(candidate, merged, room)?;
        let (excluded_proposal_refs, excluded_welcome_refs) = round
            .excluded
            .get(candidate)
            .ok_or(DaveFault::RoundStateInvalid)?;
        let expected_proposal_refs = round
            .proposal_refs
            .without(excluded_proposal_refs)
            .map_err(|_| DaveFault::ReferenceSetInvalid)?;
        let expected_welcome_refs = round
            .welcome_refs
            .without(excluded_welcome_refs)
            .map_err(|_| DaveFault::ReferenceSetInvalid)?;
        if payload.proposal_refs != expected_proposal_refs
            || payload.welcome_refs != expected_welcome_refs
            || !valid_proposals_payload(&payload.proposal)
        {
            return Err(DaveFault::ReferenceSetInvalid);
        }
        deliver(out, candidate, DaveFrame::Proposals(payload.proposal));
    }
    Ok(())
}

pub fn bootstrap_extension_payloads(
    key: &str,
    candidates: &BTreeSet<PeerKey>,
    room: &DaveGroup,
) -> DaveResult<BootstrapExtension> {
    let order = &room.round.bootstrap_proposal_order;
    let proposals = &room.round.bootstrap_proposals;
    let ordered: BTreeSet<&PeerKey> = order.iter().collect();
    let consistent = order.len() == candidates.len()
        && ordered.len() == order.len()
        && ordered.iter().copied().eq(candidates.iter())
        && candidates.len() < BOOTSTRAP_CANDIDATE_CAP
        && proposals.len() == candidates.len() + 1
        && proposals.contains_key(key);
    if !consistent {
        return Err(DaveFault::RoundStateInvalid);
    }
    let existing: Vec<&[u8]> = order
        .iter()
        .map(|target| {
            proposals
                .get(target)
                .map(|proposal| &proposal[..])
                .ok_or(DaveFault::RoundStateInvalid)
        })
        .collect::<DaveResult<_>>()?;
    let merged = require_merged_proposals(&existing, BOOTSTRAP_CANDIDATE_CAP, room)?;
    let new_candidate = proposal_with_metadata(key, merged, room)?;
    if new_candidate.proposal_refs != room.round.proposal_refs
        || new_candidate.welcome_refs != room.round.welcome_refs
    {
        return Err(DaveFault::ReferenceSetInvalid);
    }
    let late_proposal = proposals
        .get(key)
        .cloned()
        .ok_or(DaveFault::RoundStateInvalid)?;
    let late = proposal_with_metadata(key, late_proposal, room)?;
    if late.proposal_refs.as_bytes().len() != MLS_REFERENCE_BYTES
        || late.welcome_refs.as_bytes().len() != MLS_REFERENCE_BYTES
    {
        return Err(DaveFault::ReferenceSetInvalid);
    }
    Ok(BootstrapExtension {
        late_proposal: late.proposal,
        new_candidate_payload: new_candidate.proposal,
        late_proposal_refs: late.proposal_refs,
        late_welcome_refs: late.welcome_refs,
    })
}

pub fn bootstrap_extension_state(
    key: &str,
    candidates: &BTreeSet<PeerKey>,
    extension: &BootstrapExtension,
    room: &DaveGroup,
) -> DaveResult<(BTreeSet<PeerKey>, RoundRefs, usize)> {
    if room.round.candidate_excluded_refs.len() != room.round.bootstrap_proposal_order.len() {
        return Err(DaveFault::RoundStateInvalid);
    }
    let proposal_refs = room
        .round
        .proposal_refs
        .merge(&extension.late_proposal_refs)
        .map_err(|_| DaveFault::ReferenceSetInvalid)?;
    let welcome_refs = room
        .round
        .welcome_refs
        .merge(&extension.late_welcome_refs)
        .map_err(|_| DaveFault::ReferenceSetInvalid)?;
    let mut excluded = room.round.candidate_excluded_refs.clone();
    excluded.insert(
        key.to_owned(),
        (
            extension.late_proposal_refs.clone(),
            extension.late_welcome_refs.clone(),
        ),
    );
    let proposal_count = room.round.proposal_count + 1;
    if proposal_count != candidates.len() {
        return Err(DaveFault::RoundStateInvalid);
    }
    let mut extended = candidates.clone();
    extended.insert(key.to_owned());
    let refs = RoundRefs {
        proposal_refs,
        welcome_refs,
        excluded,
    };
    if !bootstrap_reference_state_valid(&extended, &refs, proposal_count) {
        return Err(DaveFault::ReferenceSetInvalid);
    }
    Ok((extended, refs, proposal_count))
}

pub fn bootstrap_reference_state_valid(
    candidates: &BTreeSet<PeerKey>,
    refs: &RoundRefs,
    proposal_count: usize,
) -> bool {
    let count = candidates.len();
    let well_formed = count > 1
        && count <= BOOTSTRAP_CANDIDATE_CAP
        && proposal_count == count - 1
        && refs.excluded.len() == count
        && refs.proposal_refs.len() == count
        && refs.welcome_refs.len() == count;
    well_formed && candidate_exclusions_valid(candidates, refs)
}

fn candidate_exclusions_valid(candidates: &BTreeSet<PeerKey>, refs: &RoundRefs) -> bool {
    let mut proposal_seen = BTreeSet::new();
    let mut welcome_seen = BTreeSet::new();
    for (key, (proposal_ref, welcome_ref)) in &refs.excluded {
        let entry_valid = candidates.contains(key)
            && proposal_ref.len() == 1
            && welcome_ref.len() == 1
            && refs.proposal_refs.contains(proposal_ref.as_bytes())
            && refs.welcome_refs.contains(welcome_ref.as_bytes());
        if !entry_valid {
            return false;
        }
        proposal_seen.insert(proposal_ref.as_bytes());
        welcome_seen.insert(welcome_ref.as_bytes());
    }
    proposal_seen.len() == refs.proposal_refs.len() && welcome_seen.len() == refs.welcome_refs.len()
}

pub fn require_merged_proposals(
    proposal_sets: &[&[u8]],
    sets_max: usize,
    room: &DaveGroup,
) -> DaveResult<Payload> {
    let total: usize = proposal_sets.iter().map(|set| set.len()).sum();
    if proposal_sets.is_empty()
        || proposal_sets.len() > sets_max
        || total > PROPOSALS_PAYLOAD_BYTES_MAX
    {
        return Err(DaveFault::ProposalMergeFailed);
    }
    room.require_sender()?
        .merge_proposals(proposal_sets)
        .filter(|merged| valid_proposals_payload(merged))
        .map(Payload::from)
        .ok_or(DaveFault::ProposalMergeFailed)
}

const REVOKE_FLAG: u8 = 1;

fn revoked_refs_bytes(count: usize) -> usize {
    count * (1 + MLS_REFERENCE_BYTES)
}

fn revoke_payload_bytes(count: usize) -> usize {
    let refs = revoked_refs_bytes(count);
    1 + mls_varint_bytes(refs) + refs
}

pub fn revoke_payload(refs: &ReferenceSet) -> DaveResult<Payload> {
    if refs.len() > PENDING_KEY_PACKAGE_CAP {
        return Err(DaveFault::ReferenceSetInvalid);
    }
    let mut payload = Vec::with_capacity(revoke_payload_bytes(refs.len()));
    payload.push(REVOKE_FLAG);
    push_mls_varint(&mut payload, revoked_refs_bytes(refs.len()));
    for reference in refs.references() {
        push_mls_varint(&mut payload, reference.len());
        payload.extend_from_slice(reference);
    }
    if payload.len() != revoke_payload_bytes(refs.len()) {
        return Err(DaveFault::ReferenceSetInvalid);
    }
    Ok(Payload::from(payload))
}

const MLS_VARINT_MAX: usize = (1 << 30) - 1;

const fn mls_varint_bytes(value: usize) -> usize {
    if value < 1 << 6 {
        1
    } else if value < 1 << 14 {
        2
    } else {
        4
    }
}

fn push_mls_varint(output: &mut Vec<u8>, value: usize) {
    assert!(value <= MLS_VARINT_MAX);
    match mls_varint_bytes(value) {
        1 => output.push(u8::try_from(value).expect("a one byte MLS varint fits u8")),
        2 => output.extend_from_slice(
            &(0x4000 | u16::try_from(value).expect("a two byte MLS varint fits u16")).to_be_bytes(),
        ),
        _ => output.extend_from_slice(
            &(0x8000_0000 | u32::try_from(value).expect("a four byte MLS varint fits u32"))
                .to_be_bytes(),
        ),
    }
}
