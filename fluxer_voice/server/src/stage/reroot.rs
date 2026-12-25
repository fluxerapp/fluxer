// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::snapshot::ForwardSet;
use fluxer_voice_protocol::link::stage::{
    Reroot, STAGE_ROSTER_CHANGES_MAX, SpeakerRosterDelta, StageMessage, StageSpeaker,
};

use super::roster::SpeakerRoster;

pub const REROOT_HANDOVER_WAIT: Duration = Duration::from_secs(2);
pub const LATE_HANDOVER_WAIT: Duration = Duration::from_secs(10);
pub const DEPOSED_CLOSE_CODE: u16 = 1012;

pub fn handover(
    new_root: &str,
    root_epoch: u64,
    roster: &SpeakerRoster,
    forward: &ForwardSet,
) -> Vec<StageMessage> {
    assert!(root_epoch >= 2);
    let mut messages = vec![StageMessage::Reroot(Reroot {
        new_root: new_root.to_owned(),
        root_epoch,
        seq: roster.seq(),
    })];
    if let Some(mut snapshot) = roster.snapshot_delta() {
        snapshot.root_epoch = root_epoch;
        messages.push(StageMessage::Roster(snapshot));
    }
    messages.push(StageMessage::ForwardSet {
        root_epoch,
        set: forward.clone(),
    });
    messages
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Takeover {
    Awaiting {
        from: Option<Arc<str>>,
        root_epoch: u64,
        since: Instant,
    },
    Handing {
        from: Arc<str>,
        root_epoch: u64,
    },
}

impl Takeover {
    pub const fn root_epoch(&self) -> u64 {
        match self {
            Self::Awaiting { root_epoch, .. } | Self::Handing { root_epoch, .. } => *root_epoch,
        }
    }

    pub fn expired(&self, now: Instant) -> bool {
        matches!(self, Self::Awaiting { since, .. }
            if now.saturating_duration_since(*since) >= REROOT_HANDOVER_WAIT)
    }

    pub const fn from(&self) -> Option<&Arc<str>> {
        match self {
            Self::Awaiting { from, .. } => from.as_ref(),
            Self::Handing { from, .. } => Some(from),
        }
    }

    pub fn hands_from(&self, peer: &str) -> bool {
        match self {
            Self::Awaiting { from, .. } => from.as_deref() == Some(peer),
            Self::Handing { from, .. } => from.as_ref() == peer,
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct LateHandover {
    from: Option<Arc<str>>,
    replaced: Option<Arc<str>>,
    since: Instant,
    seq: u64,
    departed: BTreeSet<String>,
}

impl LateHandover {
    pub const fn new(since: Instant) -> Self {
        Self::replacing(since, None)
    }

    pub const fn replacing(since: Instant, replaced: Option<Arc<str>>) -> Self {
        Self {
            from: None,
            replaced,
            since,
            seq: 0,
            departed: BTreeSet::new(),
        }
    }

    pub fn replaced(&self) -> Option<&Arc<str>> {
        self.replaced.as_ref()
    }

    pub fn rerooted(&mut self, from: &Arc<str>, seq: u64) {
        self.from = Some(Arc::clone(from));
        self.seq = seq;
    }

    pub const fn seq(&self) -> u64 {
        self.seq
    }

    pub fn from_peer(&self, peer: &str) -> bool {
        self.from.as_deref() == Some(peer)
    }

    pub fn expired(&self, now: Instant) -> bool {
        now.saturating_duration_since(self.since) >= LATE_HANDOVER_WAIT
    }

    pub fn depart(&mut self, conn: &str) -> bool {
        if self.departed.contains(conn) {
            return true;
        }
        if self.departed.len() >= STAGE_ROSTER_CHANGES_MAX {
            return false;
        }
        self.departed.insert(conn.to_owned());
        true
    }

    pub fn missing<'a>(
        &self,
        local: &str,
        roster: &SpeakerRoster,
        snapshot: &'a SpeakerRosterDelta,
    ) -> Vec<&'a StageSpeaker> {
        snapshot
            .changes
            .iter()
            .filter_map(|change| change.speaker())
            .filter(|speaker| {
                speaker.node != local
                    && roster.speaker(&speaker.conn).is_none()
                    && !self.departed.contains(&speaker.conn)
            })
            .collect()
    }
}
