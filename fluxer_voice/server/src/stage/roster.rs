// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::sync::Arc;

use fluxer_voice_protocol::link::room::PeerLeftReason;
use fluxer_voice_protocol::link::stage::{
    STAGE_ROSTER_CHANGES_MAX, SpeakerChange, SpeakerRequest, SpeakerRosterDelta, StageSpeaker,
};

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum RosterEffect {
    Listed(Box<StageSpeaker>),
    Updated(Box<StageSpeaker>),
    Unlisted {
        conn: String,
        reason: PeerLeftReason,
    },
}

impl RosterEffect {
    pub fn conn(&self) -> &str {
        match self {
            Self::Listed(speaker) | Self::Updated(speaker) => &speaker.conn,
            Self::Unlisted { conn, .. } => conn,
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Applied {
    Applied(Vec<RosterEffect>),
    Duplicate,
    Stale,
    Gap { expected: u64, got: u64 },
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Sequenced {
    Applied(SpeakerRosterDelta, Vec<RosterEffect>),
    Unchanged,
    Clash { ssrc: u32, holder: String },
}

impl Sequenced {
    pub fn applied(self) -> Option<(SpeakerRosterDelta, Vec<RosterEffect>)> {
        match self {
            Self::Applied(delta, effects) => Some((delta, effects)),
            Self::Unchanged | Self::Clash { .. } => None,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Sync {
    Current,
    Resyncing,
    AwaitingSnapshot,
    Unbased,
}

#[derive(Clone, Debug)]
pub struct SpeakerRoster {
    local: Arc<str>,
    root_epoch: u64,
    seq: u64,
    speakers: BTreeMap<String, StageSpeaker>,
    ssrcs: BTreeMap<u32, String>,
    authority: bool,
    sync: Sync,
    next_request: u64,
}

impl SpeakerRoster {
    pub fn root(local: Arc<str>, root_epoch: u64) -> Self {
        Self {
            local,
            root_epoch,
            seq: 0,
            speakers: BTreeMap::new(),
            ssrcs: BTreeMap::new(),
            authority: true,
            sync: Sync::Current,
            next_request: 0,
        }
    }

    pub fn replica(local: Arc<str>, root_epoch: u64) -> Self {
        Self {
            authority: false,
            sync: Sync::Resyncing,
            ..Self::root(local, root_epoch)
        }
    }

    pub const fn authority(&self) -> bool {
        self.authority
    }

    pub const fn seq(&self) -> u64 {
        self.seq
    }

    pub const fn root_epoch(&self) -> u64 {
        self.root_epoch
    }

    pub fn len(&self) -> usize {
        self.speakers.len()
    }

    pub fn is_empty(&self) -> bool {
        self.speakers.is_empty()
    }

    pub fn speakers(&self) -> impl Iterator<Item = &StageSpeaker> {
        self.speakers.values()
    }

    pub fn speaker(&self, conn: &str) -> Option<&StageSpeaker> {
        self.speakers.get(conn)
    }

    pub fn ssrc_holder(&self, ssrc: u32) -> Option<&str> {
        self.ssrcs.get(&ssrc).map(String::as_str)
    }

    pub fn remote(&self) -> impl Iterator<Item = &StageSpeaker> {
        self.speakers
            .values()
            .filter(|speaker| speaker.node.as_str() != self.local.as_ref())
    }

    pub const fn resyncing(&self) -> bool {
        matches!(self.sync, Sync::Resyncing | Sync::AwaitingSnapshot)
    }

    fn effect(
        &self,
        change: &SpeakerChange,
        before: Option<&StageSpeaker>,
    ) -> Option<RosterEffect> {
        let node = change
            .speaker()
            .or(before)
            .map(|speaker| speaker.node.as_str())?;
        if node == self.local.as_ref() {
            return None;
        }
        match change {
            SpeakerChange::Add(speaker) | SpeakerChange::Update(speaker) => {
                Some(if before.is_some() {
                    RosterEffect::Updated(speaker.clone())
                } else {
                    RosterEffect::Listed(speaker.clone())
                })
            }
            SpeakerChange::Remove { conn, reason } => before.map(|_| RosterEffect::Unlisted {
                conn: conn.clone(),
                reason: *reason,
            }),
        }
    }

    fn apply_change(&mut self, change: &SpeakerChange) -> Option<RosterEffect> {
        let before = self.speakers.get(change.conn()).cloned();
        let effect = self.effect(change, before.as_ref());
        if let Some(before) = &before {
            self.release_ssrcs(before);
        }
        match change {
            SpeakerChange::Add(speaker) | SpeakerChange::Update(speaker) => {
                self.reserve_ssrcs(speaker);
                self.speakers
                    .insert(speaker.conn.clone(), speaker.as_ref().clone());
            }
            SpeakerChange::Remove { conn, .. } => {
                self.speakers.remove(conn);
            }
        }
        effect
    }

    fn reserve_ssrcs(&mut self, speaker: &StageSpeaker) {
        for ssrc in speaker.assignment.ssrcs() {
            self.ssrcs.insert(ssrc, speaker.conn.clone());
        }
    }

    fn release_ssrcs(&mut self, speaker: &StageSpeaker) {
        for ssrc in speaker.assignment.ssrcs() {
            if self.ssrcs.get(&ssrc) == Some(&speaker.conn) {
                self.ssrcs.remove(&ssrc);
            }
        }
    }

    fn clash(&self, change: &SpeakerChange) -> Option<(u32, String)> {
        let speaker = change.speaker()?;
        speaker.assignment.ssrcs().find_map(|ssrc| {
            self.ssrcs
                .get(&ssrc)
                .filter(|holder| **holder != speaker.conn)
                .map(|holder| (ssrc, holder.clone()))
        })
    }

    fn changes_effective(&self, change: &SpeakerChange) -> bool {
        match change {
            SpeakerChange::Add(speaker) | SpeakerChange::Update(speaker) => {
                self.speakers.get(&speaker.conn) != Some(speaker.as_ref())
            }
            SpeakerChange::Remove { conn, .. } => self.speakers.contains_key(conn),
        }
    }

    pub fn sequence(&mut self, change: SpeakerChange) -> Sequenced {
        assert!(self.authority, "only the root sequences the speaker roster");
        if !self.changes_effective(&change) {
            return Sequenced::Unchanged;
        }
        if let Some((ssrc, holder)) = self.clash(&change) {
            return Sequenced::Clash { ssrc, holder };
        }
        let effect = self.apply_change(&change);
        self.seq += 1;
        Sequenced::Applied(
            SpeakerRosterDelta {
                root_epoch: self.root_epoch,
                seq: self.seq,
                changes: vec![change],
            },
            effect.into_iter().collect(),
        )
    }

    pub fn sequence_from(&mut self, origin: &str, change: SpeakerChange) -> Sequenced {
        let elsewhere = !matches!(change, SpeakerChange::Add(_))
            && self
                .speakers
                .get(change.conn())
                .is_some_and(|speaker| speaker.node != origin);
        if elsewhere {
            return Sequenced::Unchanged;
        }
        self.sequence(change)
    }

    pub fn request(&mut self, change: SpeakerChange) -> SpeakerRequest {
        assert!(!self.authority, "the root sequences its own changes");
        self.next_request += 1;
        SpeakerRequest {
            request: self.next_request,
            origin: self.local.to_string(),
            change,
        }
    }

    pub fn apply(&mut self, delta: &SpeakerRosterDelta) -> Applied {
        if delta.root_epoch < self.root_epoch {
            return Applied::Stale;
        }
        self.root_epoch = delta.root_epoch;
        match self.sync {
            Sync::AwaitingSnapshot => return Applied::Applied(self.snapshot(delta)),
            Sync::Unbased => {
                self.seq = delta.seq - 1;
                self.sync = Sync::Current;
            }
            Sync::Current | Sync::Resyncing => {}
        }
        if delta.seq <= self.seq {
            return Applied::Duplicate;
        }
        if delta.seq != self.seq + 1 {
            self.sync = Sync::Resyncing;
            return Applied::Gap {
                expected: self.seq + 1,
                got: delta.seq,
            };
        }
        self.seq = delta.seq;
        let effects = delta
            .changes
            .iter()
            .filter_map(|change| self.apply_change(change))
            .collect();
        Applied::Applied(effects)
    }

    pub fn begin_resync(&mut self) -> bool {
        if self.sync == Sync::Resyncing {
            return false;
        }
        self.sync = Sync::Resyncing;
        true
    }

    pub fn begin_snapshot(&mut self) {
        self.sync = Sync::AwaitingSnapshot;
    }

    pub const fn awaiting_snapshot(&self) -> bool {
        matches!(self.sync, Sync::AwaitingSnapshot)
    }

    pub fn snapshot(&mut self, delta: &SpeakerRosterDelta) -> Vec<RosterEffect> {
        let next: BTreeMap<String, StageSpeaker> = delta
            .changes
            .iter()
            .filter_map(SpeakerChange::speaker)
            .map(|speaker| (speaker.conn.clone(), speaker.clone()))
            .collect();
        self.root_epoch = self.root_epoch.max(delta.root_epoch);
        self.seq = delta.seq;
        self.sync = Sync::Current;
        self.replace(next)
    }

    pub fn snapshot_empty(&mut self) -> Vec<RosterEffect> {
        self.sync = Sync::Unbased;
        self.replace(BTreeMap::new())
    }

    fn replace(&mut self, next: BTreeMap<String, StageSpeaker>) -> Vec<RosterEffect> {
        let mut effects = Vec::new();
        for (conn, before) in &self.speakers {
            if !next.contains_key(conn) && before.node.as_str() != self.local.as_ref() {
                effects.push(RosterEffect::Unlisted {
                    conn: conn.clone(),
                    reason: PeerLeftReason::RoleRelease,
                });
            }
        }
        for (conn, speaker) in &next {
            if speaker.node.as_str() == self.local.as_ref() {
                continue;
            }
            match self.speakers.get(conn) {
                None => effects.push(RosterEffect::Listed(Box::new(speaker.clone()))),
                Some(before) if before != speaker => {
                    effects.push(RosterEffect::Updated(Box::new(speaker.clone())));
                }
                Some(_) => {}
            }
        }
        self.ssrcs = next
            .values()
            .flat_map(|speaker| {
                speaker
                    .assignment
                    .ssrcs()
                    .map(|ssrc| (ssrc, speaker.conn.clone()))
            })
            .collect();
        self.speakers = next;
        effects
    }

    pub fn snapshot_delta(&self) -> Option<SpeakerRosterDelta> {
        if self.speakers.is_empty() {
            return None;
        }
        let changes: Vec<SpeakerChange> = self
            .speakers
            .values()
            .take(STAGE_ROSTER_CHANGES_MAX)
            .map(|speaker| SpeakerChange::Add(Box::new(speaker.clone())))
            .collect();
        Some(SpeakerRosterDelta {
            root_epoch: self.root_epoch,
            seq: self.seq.max(1),
            changes,
        })
    }

    pub fn take_authority(&mut self, root_epoch: u64) {
        assert!(root_epoch >= self.root_epoch);
        self.root_epoch = root_epoch;
        self.authority = true;
        self.sync = Sync::Current;
    }

    pub fn continue_after(&mut self, seq: u64) {
        assert!(self.authority, "only the root renumbers the speaker roster");
        self.seq = self.seq.max(seq) + 1;
    }

    pub fn hand_over(&mut self, root_epoch: u64) {
        assert!(root_epoch >= self.root_epoch);
        self.root_epoch = root_epoch;
        self.authority = false;
        self.sync = Sync::Current;
    }

    pub fn adopt_root_epoch(&mut self, root_epoch: u64) {
        self.root_epoch = self.root_epoch.max(root_epoch);
    }

    pub fn drop_authority(&mut self) {
        self.authority = false;
        self.sync = Sync::Resyncing;
    }
}
