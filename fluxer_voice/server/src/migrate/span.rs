// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;
use std::sync::Arc;
use std::time::Instant;

use fluxer_voice_protocol::link::room::{RoomDelta, RoomMessage};
use fluxer_voice_protocol::link::snapshot::{ForwardSet, PeerSnapshot};

use super::lease::{Authority, HomeLease, LeaseRefusal, SatelliteLease};
use super::replication::{
    AckRefusal, ApplyVerdict, Polled, ReplicaCursor, ReplicaState, Replicator,
};
use super::snapshot::SsrcIndex;
use super::speakers::{HomeSpeakers, SatelliteSpeakers, SpeakingEdge};
use super::topology::{
    OwnerRecord, OwnerRefusal, Rearranged, RoomRole, RoomTopology, TopologyRefusal,
};

#[derive(Debug, Eq, PartialEq, thiserror::Error)]
pub enum SpanRefusal {
    #[error("only the home sequences room changes")]
    NotHome,
    #[error("only a satellite applies replicated changes")]
    NotSatellite,
    #[error("the home has no lease and opens no DAVE step")]
    Held,
    #[error("a higher home epoch deposed this home, so it sequences nothing")]
    Demoted,
    #[error("the satellite waits for a snapshot from its new home")]
    AwaitingSnapshot,
    #[error("the home epoch is not newer than the room's")]
    StaleEpoch,
    #[error("the message did not come from the home")]
    NotFromHome,
    #[error("a node cannot hand the room to itself")]
    SelfHome,
    #[error("the replication acknowledgement was refused: {0:?}")]
    Ack(AckRefusal),
    #[error("the lease was refused: {0:?}")]
    Lease(LeaseRefusal),
    #[error("the owner change was refused: {0}")]
    Owner(#[from] OwnerRefusal),
    #[error("the topology change was refused: {0}")]
    Topology(#[from] TopologyRefusal),
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SpanRole {
    Home(Authority),
    Satellite { home: Arc<str> },
}

#[derive(Debug)]
enum SpanState<D> {
    Home {
        lease: HomeLease,
        replicator: Replicator<D>,
        speakers: HomeSpeakers,
    },
    Satellite {
        lease: SatelliteLease,
        cursor: ReplicaCursor,
        awaiting_snapshot: bool,
        resumable: bool,
        diverged: bool,
        speakers: SatelliteSpeakers,
    },
}

#[derive(Debug, Eq, PartialEq)]
pub enum Applied {
    Delta {
        ack: RoomMessage,
        delta: RoomDelta,
    },
    Owner {
        ack: RoomMessage,
    },
    Topology {
        ack: RoomMessage,
        released: Rearranged,
    },
    Repeat {
        ack: RoomMessage,
    },
    Resync {
        expected: u64,
    },
    ForwardSet,
}

#[derive(Debug, Eq, PartialEq)]
pub enum SwapAnswer {
    Written {
        message: RoomMessage,
        record: OwnerRecord,
    },
    Settled(OwnerRecord),
    Refused(OwnerRefusal),
}

#[derive(Debug, Eq, PartialEq)]
pub struct SpanRearranged<D> {
    pub topology: Rearranged,
    pub released: Vec<D>,
}

#[derive(Debug)]
pub struct RoomSpan<D> {
    topology: RoomTopology,
    state: SpanState<D>,
    fenced: u64,
}

impl<D> RoomSpan<D> {
    pub fn home(
        topology: RoomTopology,
        last_seq: u64,
        forward_set: &ForwardSet,
        now: Instant,
    ) -> Self {
        assert!(topology.role().is_home());
        let home_epoch = topology.home_epoch();
        Self {
            topology,
            state: SpanState::Home {
                lease: HomeLease::new(home_epoch),
                replicator: Replicator::new(last_seq),
                speakers: HomeSpeakers::seeded(forward_set, [], now),
            },
            fenced: home_epoch,
        }
    }

    pub fn satellite(topology: RoomTopology, snapshot_seq: u64, forward_set: ForwardSet) -> Self {
        assert!(!topology.role().is_home());
        let home_epoch = topology.home_epoch();
        Self {
            topology,
            state: SpanState::Satellite {
                lease: SatelliteLease::new(),
                cursor: ReplicaCursor::new(snapshot_seq),
                awaiting_snapshot: false,
                resumable: false,
                diverged: false,
                speakers: SatelliteSpeakers::new(home_epoch, forward_set),
            },
            fenced: home_epoch,
        }
    }

    pub fn topology(&self) -> &RoomTopology {
        &self.topology
    }

    pub fn role(&self, now: Instant) -> SpanRole {
        match (&self.state, self.topology.role()) {
            (SpanState::Home { lease, .. }, RoomRole::Home) => SpanRole::Home(lease.authority(now)),
            (SpanState::Satellite { .. }, RoomRole::Satellite { home }) => SpanRole::Satellite {
                home: Arc::clone(home),
            },
            _ => unreachable!("the span state and the topology role change together"),
        }
    }

    pub fn authority(&self, now: Instant) -> Option<Authority> {
        match self.role(now) {
            SpanRole::Home(authority) => Some(authority),
            SpanRole::Satellite { .. } => None,
        }
    }

    fn acting_home(&mut self) -> Result<(&mut HomeLease, &mut Replicator<D>), SpanRefusal> {
        let SpanState::Home {
            lease, replicator, ..
        } = &mut self.state
        else {
            return Err(SpanRefusal::NotHome);
        };
        if lease.is_demoted() {
            return Err(SpanRefusal::Demoted);
        }
        Ok((lease, replicator))
    }

    pub const fn applying(&self) -> bool {
        matches!(
            self.state,
            SpanState::Satellite {
                awaiting_snapshot: false,
                ..
            }
        )
    }

    pub fn last_seq(&self) -> u64 {
        match &self.state {
            SpanState::Home { replicator, .. } => replicator.last_seq(),
            SpanState::Satellite { cursor, .. } => cursor.applied(),
        }
    }

    pub fn lagging(&self) -> Vec<String> {
        match &self.state {
            SpanState::Home { replicator, .. } => replicator
                .satellites()
                .filter(|(_, state)| *state != super::replication::ReplicaState::Active)
                .map(|(node, _)| node.to_string())
                .collect(),
            SpanState::Satellite { .. } => Vec::new(),
        }
    }

    pub fn home_lease(&self) -> Option<&HomeLease> {
        match &self.state {
            SpanState::Home { lease, .. } => Some(lease),
            SpanState::Satellite { .. } => None,
        }
    }

    pub fn grant_lease(
        &mut self,
        home_epoch: u64,
        received_at: Instant,
    ) -> Result<(), SpanRefusal> {
        let SpanState::Home { lease, .. } = &mut self.state else {
            return Err(SpanRefusal::NotHome);
        };
        lease
            .grant(home_epoch, received_at)
            .map_err(SpanRefusal::Lease)
    }

    pub fn observe_home_epoch(&mut self, home_epoch: u64) -> bool {
        match &mut self.state {
            SpanState::Home { lease, .. } => lease.observe_epoch(home_epoch).is_err(),
            SpanState::Satellite { .. } => false,
        }
    }

    pub fn vouch(&mut self, satellite: &Arc<str>, vouch_ms: u32, received_at: Instant) -> bool {
        match &mut self.state {
            SpanState::Home { lease, .. } => lease.vouch(satellite, vouch_ms, received_at),
            SpanState::Satellite { .. } => false,
        }
    }

    pub fn satellite_lease_mut(&mut self) -> Option<&mut SatelliteLease> {
        match &mut self.state {
            SpanState::Satellite { lease, .. } => Some(lease),
            SpanState::Home { .. } => None,
        }
    }

    pub fn attach_satellite_at(
        &mut self,
        node: Arc<str>,
        snapshot_seq: u64,
    ) -> Result<u64, SpanRefusal> {
        let (_, replicator) = self.acting_home()?;
        if snapshot_seq > replicator.last_seq() {
            return Err(SpanRefusal::Ack(AckRefusal::AheadOfHome));
        }
        replicator.attach(node, snapshot_seq);
        Ok(snapshot_seq)
    }

    pub fn begin_resync(&mut self, node: &str) -> Result<Option<u64>, SpanRefusal> {
        let (_, replicator) = self.acting_home()?;
        Ok(replicator.begin_resync(node))
    }

    pub fn begin_resync_at(
        &mut self,
        node: &str,
        snapshot_seq: u64,
    ) -> Result<Option<u64>, SpanRefusal> {
        let (_, replicator) = self.acting_home()?;
        if snapshot_seq > replicator.last_seq() {
            return Err(SpanRefusal::Ack(AckRefusal::AheadOfHome));
        }
        Ok(replicator.begin_resync_at(node, snapshot_seq))
    }

    pub fn mark_lagging(&mut self, node: &str) -> Vec<D> {
        match &mut self.state {
            SpanState::Home { replicator, .. } => {
                if replicator.mark_lagging(node) {
                    replicator.poll_released()
                } else {
                    Vec::new()
                }
            }
            SpanState::Satellite { .. } => Vec::new(),
        }
    }

    pub fn resync_from(
        &mut self,
        imported: RoomTopology,
        snapshot_seq: u64,
        forward_set: ForwardSet,
    ) -> Result<RoomMessage, SpanRefusal> {
        let SpanState::Satellite { diverged, .. } = &mut self.state else {
            return Err(SpanRefusal::NotSatellite);
        };
        if imported.home() != self.topology.home()
            || imported.home_epoch() != self.topology.home_epoch()
        {
            return Err(SpanRefusal::NotFromHome);
        }
        *diverged = false;
        self.topology.adopt_peers(imported);
        self.resync(snapshot_seq, forward_set)
    }

    pub fn acked(&self, node: &str) -> Option<u64> {
        match &self.state {
            SpanState::Home { replicator, .. } => replicator.acked(node),
            SpanState::Satellite { .. } => None,
        }
    }

    pub fn replica_state(&self, node: &str) -> Option<ReplicaState> {
        match &self.state {
            SpanState::Home { replicator, .. } => replicator.state(node),
            SpanState::Satellite { .. } => None,
        }
    }

    pub fn replication_floor(&self) -> Option<u64> {
        match &self.state {
            SpanState::Home { replicator, .. } => replicator.floor(),
            SpanState::Satellite { .. } => None,
        }
    }

    pub fn replicate(
        &mut self,
        delta: RoomDelta,
        now: Instant,
    ) -> Result<RoomMessage, SpanRefusal> {
        let (lease, replicator) = self.acting_home()?;
        if matches!(delta, RoomDelta::Dave { .. }) && lease.authority(now) != Authority::Acting {
            return Err(SpanRefusal::Held);
        }
        let seq = replicator.replicate(now);
        match &delta {
            RoomDelta::PeerLeft { conn, .. } => {
                if let SpanState::Home { speakers, .. } = &mut self.state {
                    speakers.leave(conn);
                }
                self.topology.remove_owner(conn);
                self.topology.remove_remote(conn);
            }
            RoomDelta::PeerJoined(peer)
                if peer.owner.as_str() != self.topology.local().as_ref() =>
            {
                self.topology.insert_remote(peer.as_ref().clone());
            }
            RoomDelta::PeerGrants { conn, grants } => self.topology.regrant(conn, *grants),
            RoomDelta::PeerState { conn, frames } => self.topology.restate(conn, frames),
            _ => {}
        }
        Ok(RoomMessage::Delta { seq, delta })
    }

    pub fn announce_topology(&mut self, now: Instant) -> Result<RoomMessage, SpanRefusal> {
        let (_, replicator) = self.acting_home()?;
        let seq = replicator.replicate(now);
        Ok(RoomMessage::Topology {
            seq,
            topology_epoch: self.topology.topology_epoch(),
            nodes: self.topology.nodes().map(ToString::to_string).collect(),
        })
    }

    pub fn localize(&mut self, conn: &str) -> bool {
        self.topology.remove_remote(conn).is_some()
    }

    pub fn delocalize(&mut self, peer: PeerSnapshot) {
        if peer.owner.as_str() != self.topology.local().as_ref() {
            self.topology.insert_remote(peer);
        }
    }

    pub fn assign_owner(
        &mut self,
        user_id: &str,
        conn: &str,
        owner: &Arc<str>,
        now: Instant,
    ) -> Result<RoomMessage, SpanRefusal> {
        self.write_owner(user_id, conn, owner, now, false)
    }

    pub fn move_owner(
        &mut self,
        user_id: &str,
        conn: &str,
        owner: &Arc<str>,
        now: Instant,
    ) -> Result<RoomMessage, SpanRefusal> {
        self.write_owner(user_id, conn, owner, now, true)
    }

    pub fn swap_owner(
        &mut self,
        user_id: &str,
        conn: &str,
        owner: &Arc<str>,
        expected_epoch: u64,
        now: Instant,
    ) -> Result<SwapAnswer, SpanRefusal> {
        let local =
            owner.as_ref() == self.topology.local().as_ref() || !self.topology.contains(owner);
        let (lease, replicator) = self.acting_home()?;
        if lease.authority(now) != Authority::Acting {
            return Err(SpanRefusal::Held);
        }
        let replicating = local || replicator.state(owner) == Some(ReplicaState::Active);
        let Some(current) = self.topology.owners().get(conn).cloned() else {
            return Ok(SwapAnswer::Refused(OwnerRefusal::Unknown));
        };
        if current.owner_epoch > expected_epoch {
            return Ok(SwapAnswer::Settled(current));
        }
        if current.owner_epoch < expected_epoch {
            return Err(SpanRefusal::StaleEpoch);
        }
        if !replicating {
            return Ok(SwapAnswer::Refused(OwnerRefusal::NotReplicating));
        }
        match self.write_owner(user_id, conn, owner, now, true) {
            Ok(message) => {
                let record = self
                    .topology
                    .owners()
                    .get(conn)
                    .cloned()
                    .expect("the owner just written");
                Ok(SwapAnswer::Written { message, record })
            }
            Err(SpanRefusal::Owner(refusal)) => Ok(SwapAnswer::Refused(refusal)),
            Err(refusal) => Err(refusal),
        }
    }

    fn write_owner(
        &mut self,
        user_id: &str,
        conn: &str,
        owner: &Arc<str>,
        now: Instant,
        existing: bool,
    ) -> Result<RoomMessage, SpanRefusal> {
        let seq = self.acting_home()?.1.last_seq() + 1;
        let message = if existing {
            self.topology.move_owner(user_id, conn, owner, seq)?
        } else {
            self.topology.assign_owner(user_id, conn, owner, seq)?
        };
        let (_, replicator) = self.acting_home()?;
        assert_eq!(replicator.replicate(now), seq);
        Ok(message)
    }

    pub fn deliver(&mut self, seq: u64, delivery: D) -> Result<Option<D>, SpanRefusal> {
        if matches!(self.state, SpanState::Satellite { .. }) {
            return Ok(Some(delivery));
        }
        let (_, replicator) = self.acting_home()?;
        Ok(replicator.deliver(seq, delivery))
    }

    pub fn acknowledged(
        &mut self,
        from: &str,
        seq: u64,
        now: Instant,
    ) -> Result<Vec<D>, SpanRefusal> {
        let (_, replicator) = self.acting_home()?;
        replicator.ack(from, seq, now).map_err(SpanRefusal::Ack)
    }

    pub fn poll(&mut self, now: Instant) -> Polled<D> {
        match self.acting_home() {
            Ok((_, replicator)) => replicator.poll(now),
            Err(_) => Polled {
                released: Vec::new(),
                lagging: Vec::new(),
            },
        }
    }

    pub fn rearrange(
        &mut self,
        topology_epoch: u64,
        nodes: impl IntoIterator<Item = Arc<str>>,
        room: &str,
        index: &mut impl SsrcIndex,
    ) -> Result<SpanRearranged<D>, SpanRefusal> {
        let topology = self
            .topology
            .rearrange(topology_epoch, nodes, room, index)?;
        let mut released = Vec::new();
        if let SpanState::Home {
            lease, replicator, ..
        } = &mut self.state
        {
            for node in &topology.removed {
                lease.forget_satellite(node);
                released.extend(replicator.detach(node));
            }
            if lease.is_demoted() {
                released.clear();
            }
        }
        Ok(SpanRearranged { topology, released })
    }

    pub fn demote(&mut self, home: Arc<str>, home_epoch: u64) -> Result<Vec<D>, SpanRefusal> {
        let SpanState::Home {
            lease,
            replicator,
            speakers,
        } = &mut self.state
        else {
            return Err(SpanRefusal::NotHome);
        };
        if home_epoch <= self.topology.home_epoch() {
            return Err(SpanRefusal::StaleEpoch);
        }
        if home.as_ref() == self.topology.local().as_ref() {
            return Err(SpanRefusal::SelfHome);
        }
        lease.demote();
        let withheld = replicator.withhold();
        let cursor = ReplicaCursor::new(replicator.last_seq());
        self.fenced = self.fenced.max(home_epoch);
        let set = speakers.current().cloned().unwrap_or_default();
        let set_epoch = self.topology.home_epoch();
        self.topology.demote(home, home_epoch);
        self.state = SpanState::Satellite {
            lease: SatelliteLease::new(),
            cursor,
            awaiting_snapshot: true,
            resumable: true,
            diverged: false,
            speakers: SatelliteSpeakers::new(set_epoch, set),
        };
        Ok(withheld)
    }

    pub fn fence(&mut self, home_epoch: u64) -> Result<Vec<D>, SpanRefusal> {
        if home_epoch <= self.topology.home_epoch().max(self.fenced) {
            return Err(SpanRefusal::StaleEpoch);
        }
        self.fenced = home_epoch;
        match &mut self.state {
            SpanState::Home {
                lease, replicator, ..
            } => {
                lease.demote();
                Ok(replicator.withhold())
            }
            SpanState::Satellite { .. } => Ok(Vec::new()),
        }
    }

    pub const fn fenced_epoch(&self) -> u64 {
        self.fenced
    }

    pub fn observe_home(&mut self, home: Arc<str>, home_epoch: u64) -> Result<bool, SpanRefusal> {
        if home_epoch <= self.topology.home_epoch() {
            return Ok(false);
        }
        if home.as_ref() == self.topology.local().as_ref() {
            return Err(SpanRefusal::SelfHome);
        }
        match self.state {
            SpanState::Home { .. } => self.demote(home, home_epoch).map(|_| true),
            SpanState::Satellite { .. } => self.follow(home, home_epoch).map(|()| true),
        }
    }

    pub fn follow(&mut self, home: Arc<str>, home_epoch: u64) -> Result<(), SpanRefusal> {
        let SpanState::Satellite {
            awaiting_snapshot,
            resumable,
            ..
        } = &mut self.state
        else {
            return Err(SpanRefusal::NotSatellite);
        };
        if home_epoch <= self.topology.home_epoch() {
            return Err(SpanRefusal::StaleEpoch);
        }
        if home.as_ref() == self.topology.local().as_ref() {
            return Err(SpanRefusal::NotSatellite);
        }
        *awaiting_snapshot = true;
        *resumable = false;
        self.topology.demote(home, home_epoch);
        self.fenced = self.fenced.max(home_epoch);
        Ok(())
    }

    pub fn diverge(&mut self) {
        if let SpanState::Satellite {
            awaiting_snapshot,
            resumable,
            diverged,
            ..
        } = &mut self.state
        {
            *awaiting_snapshot = true;
            *resumable = false;
            *diverged = true;
        }
    }

    pub fn promote(
        &mut self,
        home_epoch: u64,
        now: Instant,
    ) -> Result<Option<RoomMessage>, SpanRefusal> {
        let SpanState::Satellite {
            cursor,
            awaiting_snapshot,
            resumable,
            speakers,
            ..
        } = &mut self.state
        else {
            return Err(SpanRefusal::NotSatellite);
        };
        if *awaiting_snapshot && !*resumable {
            return Err(SpanRefusal::AwaitingSnapshot);
        }
        if home_epoch <= self.topology.home_epoch().max(self.fenced) {
            return Err(SpanRefusal::StaleEpoch);
        }
        let mut home_speakers =
            HomeSpeakers::seeded(speakers.current(), speakers.provisional().cloned(), now);
        let replicator = Replicator::new(cursor.applied());
        let published = home_speakers.tick(now);
        self.topology.promote(home_epoch);
        self.fenced = home_epoch;
        self.state = SpanState::Home {
            lease: HomeLease::new(home_epoch),
            replicator,
            speakers: home_speakers,
        };
        Ok(published)
    }

    pub fn forward_set(&self) -> ForwardSet {
        match &self.state {
            SpanState::Home { speakers, .. } => speakers.current().cloned().unwrap_or_default(),
            SpanState::Satellite { speakers, .. } => speakers.current().clone(),
        }
    }

    pub fn resync(
        &mut self,
        snapshot_seq: u64,
        forward_set: ForwardSet,
    ) -> Result<RoomMessage, SpanRefusal> {
        let home_epoch = self.topology.home_epoch();
        let SpanState::Satellite {
            cursor,
            awaiting_snapshot,
            resumable,
            diverged,
            speakers,
            ..
        } = &mut self.state
        else {
            return Err(SpanRefusal::NotSatellite);
        };
        if *diverged {
            return Err(SpanRefusal::AwaitingSnapshot);
        }
        *cursor = ReplicaCursor::new(snapshot_seq);
        *awaiting_snapshot = false;
        *resumable = false;
        speakers.apply(home_epoch, forward_set);
        Ok(RoomMessage::ReplicationAck { seq: snapshot_seq })
    }

    pub fn apply(&mut self, from: &str, message: RoomMessage) -> Result<Applied, SpanRefusal> {
        let home_epoch = self.topology.home_epoch();
        let RoomRole::Satellite { home } = self.topology.role() else {
            return Err(SpanRefusal::NotSatellite);
        };
        if home.as_ref() != from {
            return Err(SpanRefusal::NotFromHome);
        }
        let SpanState::Satellite {
            cursor,
            awaiting_snapshot,
            speakers,
            ..
        } = &mut self.state
        else {
            return Err(SpanRefusal::NotSatellite);
        };
        let seq = match &message {
            RoomMessage::Delta { seq, .. }
            | RoomMessage::OwnerChange { seq, .. }
            | RoomMessage::Topology { seq, .. } => *seq,
            RoomMessage::ForwardSet(set) => {
                speakers.apply(home_epoch, set.clone());
                return Ok(Applied::ForwardSet);
            }
            _ => return Err(SpanRefusal::NotSatellite),
        };
        if *awaiting_snapshot {
            return Ok(Applied::Resync {
                expected: cursor.applied() + 1,
            });
        }
        match cursor.check(seq) {
            ApplyVerdict::Repeat => {
                return Ok(Applied::Repeat {
                    ack: RoomMessage::ReplicationAck {
                        seq: cursor.applied(),
                    },
                });
            }
            ApplyVerdict::Gap { expected } => return Ok(Applied::Resync { expected }),
            ApplyVerdict::Apply => {}
        }
        match message {
            RoomMessage::Delta { seq, delta } => {
                cursor.applied_through(seq);
                match &delta {
                    RoomDelta::PeerLeft { conn, .. } => {
                        speakers.leave(conn);
                        self.topology.remove_owner(conn);
                        self.topology.remove_remote(conn);
                    }
                    RoomDelta::PeerJoined(peer) => self.topology.joined(peer),
                    RoomDelta::PeerGrants { conn, grants } => {
                        self.topology.regrant(conn, *grants);
                    }
                    RoomDelta::PeerState { conn, frames } => self.topology.restate(conn, frames),
                    _ => {}
                }
                Ok(Applied::Delta {
                    ack: RoomMessage::ReplicationAck { seq },
                    delta,
                })
            }
            RoomMessage::OwnerChange {
                seq,
                user_id,
                conn,
                owner,
                owner_epoch,
            } => {
                self.topology
                    .apply_owner_change(&user_id, &conn, &owner, owner_epoch)?;
                cursor.applied_through(seq);
                Ok(Applied::Owner {
                    ack: RoomMessage::ReplicationAck { seq },
                })
            }
            RoomMessage::Topology {
                seq,
                topology_epoch,
                nodes,
            } => {
                let released = self
                    .topology
                    .follow_home(topology_epoch, nodes.into_iter().map(Arc::from))?;
                cursor.applied_through(seq);
                Ok(Applied::Topology {
                    ack: RoomMessage::ReplicationAck { seq },
                    released,
                })
            }
            _ => unreachable!("only sequenced messages reach the cursor"),
        }
    }

    pub fn speakers_tick(&mut self, now: Instant) -> Option<RoomMessage> {
        match &mut self.state {
            SpanState::Home {
                lease, speakers, ..
            } if !lease.is_demoted() => speakers.tick(now),
            SpanState::Home { .. } | SpanState::Satellite { .. } => None,
        }
    }

    pub fn speaking_edge(
        &mut self,
        conn: &str,
        edge: SpeakingEdge,
        now: Instant,
    ) -> Result<SpeakingOutcome, SpanRefusal> {
        match &mut self.state {
            SpanState::Home {
                lease, speakers, ..
            } => {
                if lease.is_demoted() {
                    return Err(SpanRefusal::Demoted);
                }
                Ok(SpeakingOutcome::Home(speakers.edge(conn, edge, now)))
            }
            SpanState::Satellite { speakers, .. } => Ok(SpeakingOutcome::Satellite {
                forward: speakers.edge(conn, edge),
            }),
        }
    }

    pub fn forwarded_speakers(&self) -> Option<BTreeSet<String>> {
        let (set, provisional): (ForwardSet, Vec<String>) = match &self.state {
            SpanState::Home { speakers, .. } => (speakers.current()?.clone(), Vec::new()),
            SpanState::Satellite { speakers, .. } => (
                speakers.current().clone(),
                speakers.provisional().cloned().collect(),
            ),
        };
        if set.version == 0 && provisional.is_empty() {
            return None;
        }
        Some(
            set.speakers
                .into_iter()
                .chain(set.priority)
                .chain(provisional)
                .collect(),
        )
    }
}

#[derive(Debug, Eq, PartialEq)]
pub enum SpeakingOutcome {
    Home(Option<RoomMessage>),
    Satellite { forward: bool },
}
