// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::sync::Arc;

use fluxer_voice_dave::server::replica::Replication;
use fluxer_voice_dave::server::{
    DaveGroup, DaveInput, DaveOutput, DaveResult, DaveRoom, DaveTimer, Demotion, PeerKey, PeerView,
    Roster, SealTo,
};
use fluxer_voice_protocol::link::snapshot::DaveGroupMirror;
use fluxer_voice_protocol::signalling::VOICE_DAVE_PROTOCOL_VERSION;
use fluxer_voice_protocol::stage::MediaProtection;
use sync_wrapper::SyncWrapper;

use crate::channel::api::RosterKey;
use crate::channel::roster::TimerId;
use crate::dave::metrics::{DaveMetrics, DaveTotals};

pub fn peer_key(key: &RosterKey) -> PeerKey {
    peer_key_of(&key.user_id.to_string(), &key.connection_id)
}

pub fn peer_key_of(user_id: &str, connection_id: &str) -> PeerKey {
    format!("{user_id}\0{connection_id}")
}

pub fn roster_key(key: &str) -> Option<RosterKey> {
    let (user_id, connection_id) = key.split_once('\0')?;
    Some(RosterKey {
        user_id: user_id.parse().ok()?,
        connection_id: connection_id.to_owned(),
    })
}

pub fn peer_view(key: &RosterKey, roster_pending: bool) -> PeerView {
    PeerView {
        user_id: key.user_id.to_string(),
        session_id: key.connection_id.clone(),
        roster_pending,
        dave_protocol_version: VOICE_DAVE_PROTOCOL_VERSION,
    }
}

pub struct DaveHost {
    room: Option<SyncWrapper<DaveRoom>>,
    timers: BTreeMap<DaveTimer, TimerId>,
    metrics: DaveMetrics,
    adopted_execute: Option<(u16, std::time::Instant)>,
}

impl DaveHost {
    pub fn new(
        channel_id: u64,
        protection: MediaProtection,
        totals: Arc<DaveTotals>,
    ) -> DaveResult<Self> {
        let room = match protection {
            MediaProtection::Dave => Some(SyncWrapper::new(DaveRoom::new(
                &channel_id.to_string(),
                VOICE_DAVE_PROTOCOL_VERSION,
            )?)),
            MediaProtection::Transport => None,
        };
        Ok(Self {
            room,
            timers: BTreeMap::new(),
            metrics: DaveMetrics::new(totals),
            adopted_execute: None,
        })
    }

    pub fn protection(&self) -> MediaProtection {
        if self.room.is_some() {
            MediaProtection::Dave
        } else {
            MediaProtection::Transport
        }
    }

    fn call_room(&mut self) -> &mut DaveRoom {
        self.room
            .as_mut()
            .expect("only a DAVE protected room has DAVE groups")
            .get_mut()
    }

    pub fn metrics(&self) -> &DaveMetrics {
        &self.metrics
    }

    pub fn metrics_mut(&mut self) -> &mut DaveMetrics {
        &mut self.metrics
    }

    pub fn export(
        &mut self,
        schema: u16,
        seal: Option<SealTo<'_>>,
    ) -> DaveResult<Option<DaveGroupMirror>> {
        match self.room.as_mut() {
            Some(room) => room.get_mut().export(schema, seal).map(Some),
            None => Ok(None),
        }
    }

    pub fn replicate(&mut self, on: bool) {
        let Some(room) = self.room.as_mut() else {
            return;
        };
        let room = room.get_mut();
        if on {
            room.start_replication();
        } else {
            room.stop_replication();
        }
    }

    pub fn replace_room(&mut self, room: DaveRoom) -> DaveRoom {
        let previous = std::mem::replace(self.call_room(), room);
        self.timers.clear();
        self.note_adoption();
        previous
    }

    pub fn promote(&mut self) -> Vec<DaveOutput> {
        let outputs = match self.room.as_mut() {
            Some(room) => room.get_mut().promote(),
            None => Vec::new(),
        };
        self.note_adoption();
        outputs
    }

    fn note_adoption(&mut self) {
        self.adopted_execute = self
            .room
            .as_mut()
            .and_then(|room| room.get_mut().call().room().executing_transition())
            .map(|transition_id| (transition_id, tokio::time::Instant::now().into_std()));
    }

    pub fn adopted_execute(&self, transition_id: u16) -> Option<std::time::Instant> {
        self.adopted_execute
            .filter(|(adopted, _)| *adopted == transition_id)
            .map(|(_, at)| at)
    }

    pub fn demote(&mut self) -> Demotion {
        match self.room.as_mut() {
            Some(room) => room.get_mut().demote(),
            None => Demotion::default(),
        }
    }

    pub fn take_replication(&mut self) -> Replication {
        match self.room.as_mut() {
            Some(room) => room.get_mut().take_replication(),
            None => Replication::default(),
        }
    }

    pub fn room(&mut self) -> &DaveGroup {
        self.call_room().call().room()
    }

    pub fn epoch(&mut self) -> u64 {
        self.room
            .as_mut()
            .map_or(0, |room| room.get_mut().call().room().epoch())
    }

    pub fn committed_transition(&mut self) -> Option<u16> {
        self.room
            .as_mut()
            .and_then(|room| room.get_mut().call().room().committed_transition())
    }

    pub fn group(&mut self) -> Option<&DaveGroup> {
        self.room.as_mut().map(|room| room.get_mut().group())
    }

    pub fn step(&mut self, input: DaveInput<'_>, roster: &Roster) -> DaveResult<Vec<DaveOutput>> {
        let Some(room) = self.room.as_mut() else {
            return Ok(Vec::new());
        };
        let room = room.get_mut();
        let before = room.group().outcomes();
        let early_before = room.group().early_outcomes();
        let outputs = room.step(input, roster);
        self.metrics
            .totals()
            .record_outcomes(before, room.group().outcomes());
        self.metrics
            .totals()
            .record_early(early_before, room.group().early_outcomes());
        outputs
    }

    pub fn armed(&mut self, timer: DaveTimer, id: TimerId) -> Option<TimerId> {
        assert!(self.room.is_some());
        self.timers.insert(timer, id)
    }

    pub fn disarm(&mut self, timer: DaveTimer) -> Option<TimerId> {
        self.timers.remove(&timer)
    }

    pub fn fired(&mut self, timer: DaveTimer, id: TimerId) {
        if self.timers.get(&timer) == Some(&id) {
            self.timers.remove(&timer);
        }
    }

    pub fn timer(&self, timer: DaveTimer) -> Option<TimerId> {
        self.timers.get(&timer).copied()
    }

    pub fn close(&mut self) {
        if let Some(room) = self.room.as_mut() {
            room.get_mut().close();
        }
        self.timers.clear();
    }
}
