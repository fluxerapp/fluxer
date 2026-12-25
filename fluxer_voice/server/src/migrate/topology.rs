// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use fluxer_voice_protocol::link::room::RoomMessage;
use fluxer_voice_protocol::link::snapshot::{PeerFrame, PeerGrants, PeerSnapshot};
use fluxer_voice_protocol::migrate::VoiceSpanLimits;
use fluxer_voice_protocol::signalling::VoiceOpcode;

use super::snapshot::SsrcIndex;

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum RoomRole {
    Home,
    Satellite { home: Arc<str> },
}

impl RoomRole {
    pub const fn is_home(&self) -> bool {
        matches!(self, Self::Home)
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct OwnerRecord {
    pub user_id: String,
    pub owner: Arc<str>,
    pub owner_epoch: u64,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum OwnerRefusal {
    #[error("only the home writes the owner table")]
    NotHome,
    #[error("the owner change is not newer than the table")]
    StaleEpoch,
    #[error("the owner is not a node of the room's topology")]
    UnknownNode,
    #[error("the connection belongs to another user")]
    UserMismatch,
    #[error("the connection is not in the room")]
    Unknown,
    #[error("the new owner is not a current replica of the room")]
    NotReplicating,
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct OwnerTable {
    entries: BTreeMap<String, OwnerRecord>,
}

impl OwnerTable {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn get(&self, conn: &str) -> Option<&OwnerRecord> {
        self.entries.get(conn)
    }

    pub fn owned_by<'a>(&'a self, node: &'a str) -> impl Iterator<Item = &'a str> + 'a {
        self.entries
            .iter()
            .filter(move |(_, record)| record.owner.as_ref() == node)
            .map(|(conn, _)| conn.as_str())
    }

    pub fn iter(&self) -> impl Iterator<Item = (&str, &OwnerRecord)> {
        self.entries
            .iter()
            .map(|(conn, record)| (conn.as_str(), record))
    }

    pub fn assign(
        &mut self,
        role: &RoomRole,
        user_id: &str,
        conn: &str,
        owner: Arc<str>,
    ) -> Result<OwnerRecord, OwnerRefusal> {
        if !role.is_home() {
            return Err(OwnerRefusal::NotHome);
        }
        if let Some(current) = self.entries.get(conn)
            && current.user_id != user_id
        {
            return Err(OwnerRefusal::UserMismatch);
        }
        let owner_epoch = self
            .entries
            .get(conn)
            .map_or(1, |current| current.owner_epoch + 1);
        let record = OwnerRecord {
            user_id: user_id.to_owned(),
            owner,
            owner_epoch,
        };
        self.entries.insert(conn.to_owned(), record.clone());
        Ok(record)
    }

    pub fn reassign(
        &mut self,
        role: &RoomRole,
        user_id: &str,
        conn: &str,
        owner: Arc<str>,
    ) -> Result<OwnerRecord, OwnerRefusal> {
        if !self.entries.contains_key(conn) {
            return Err(OwnerRefusal::Unknown);
        }
        self.assign(role, user_id, conn, owner)
    }

    pub fn apply(&mut self, conn: &str, record: OwnerRecord) -> Result<(), OwnerRefusal> {
        if let Some(current) = self.entries.get(conn) {
            if current.user_id != record.user_id {
                return Err(OwnerRefusal::UserMismatch);
            }
            if record.owner_epoch <= current.owner_epoch {
                return Err(OwnerRefusal::StaleEpoch);
            }
        }
        self.entries.insert(conn.to_owned(), record);
        Ok(())
    }

    pub fn remove(&mut self, conn: &str) -> Option<OwnerRecord> {
        self.entries.remove(conn)
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RemotePeer {
    pub peer: Box<PeerSnapshot>,
}

impl RemotePeer {
    pub fn conn(&self) -> &str {
        &self.peer.conn
    }

    pub fn owner(&self) -> &str {
        &self.peer.owner
    }

    pub fn ssrcs(&self) -> impl Iterator<Item = u32> + '_ {
        self.peer.assignment.ssrcs()
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum TopologyRefusal {
    #[error("a room spans at most five nodes")]
    TooManyNodes,
    #[error("the topology epoch is not newer")]
    StaleTopology,
    #[error("the local node must stay in the topology")]
    LocalMissing,
    #[error("a satellite's home must stay in the topology")]
    HomeMissing,
    #[error("only a satellite follows its home's node set")]
    NotSatellite,
}

#[derive(Debug, Default, Eq, PartialEq)]
pub struct Rearranged {
    pub removed: Vec<Arc<str>>,
    pub released_peers: Vec<RemotePeer>,
    pub released_owners: Vec<String>,
    pub released_ssrcs: Vec<u32>,
}

#[derive(Debug)]
pub struct RoomTopology {
    local: Arc<str>,
    role: RoomRole,
    home_epoch: u64,
    topology_epoch: u64,
    nodes: BTreeSet<Arc<str>>,
    owners: OwnerTable,
    remote: BTreeMap<String, RemotePeer>,
}

impl RoomTopology {
    pub fn new(
        local: Arc<str>,
        role: RoomRole,
        home_epoch: u64,
        topology_epoch: u64,
        nodes: impl IntoIterator<Item = Arc<str>>,
    ) -> Result<Self, TopologyRefusal> {
        assert!(home_epoch >= 1);
        let nodes: BTreeSet<Arc<str>> = nodes.into_iter().collect();
        if !nodes.contains(&local) {
            return Err(TopologyRefusal::LocalMissing);
        }
        if nodes.len() > VoiceSpanLimits::ENVELOPE.nodes {
            return Err(TopologyRefusal::TooManyNodes);
        }
        if let RoomRole::Satellite { home } = &role {
            assert!(nodes.contains(home));
            assert_ne!(home, &local);
        }
        Ok(Self {
            local,
            role,
            home_epoch,
            topology_epoch,
            nodes,
            owners: OwnerTable::new(),
            remote: BTreeMap::new(),
        })
    }

    pub fn local(&self) -> &Arc<str> {
        &self.local
    }

    pub const fn role(&self) -> &RoomRole {
        &self.role
    }

    pub const fn home_epoch(&self) -> u64 {
        self.home_epoch
    }

    pub const fn topology_epoch(&self) -> u64 {
        self.topology_epoch
    }

    pub fn home(&self) -> &Arc<str> {
        match &self.role {
            RoomRole::Home => &self.local,
            RoomRole::Satellite { home } => home,
        }
    }

    pub fn spanned(&self) -> bool {
        self.nodes.len() > 1
    }

    pub fn nodes(&self) -> impl Iterator<Item = &Arc<str>> {
        self.nodes.iter()
    }

    pub fn peers(&self) -> impl Iterator<Item = &Arc<str>> {
        self.nodes.iter().filter(|node| **node != self.local)
    }

    pub fn contains(&self, node: &str) -> bool {
        self.nodes.contains(node)
    }

    pub fn owners(&self) -> &OwnerTable {
        &self.owners
    }

    pub fn rearrange(
        &mut self,
        topology_epoch: u64,
        nodes: impl IntoIterator<Item = Arc<str>>,
        room: &str,
        index: &mut impl SsrcIndex,
    ) -> Result<Rearranged, TopologyRefusal> {
        if topology_epoch <= self.topology_epoch {
            return Err(TopologyRefusal::StaleTopology);
        }
        let rearranged = self.take_nodes(topology_epoch, nodes)?;
        if !rearranged.removed.is_empty() {
            index.release_room_ssrcs(room, &rearranged.released_ssrcs);
        }
        Ok(rearranged)
    }

    pub fn follow_home(
        &mut self,
        topology_epoch: u64,
        nodes: impl IntoIterator<Item = Arc<str>>,
    ) -> Result<Rearranged, TopologyRefusal> {
        if self.role.is_home() {
            return Err(TopologyRefusal::NotSatellite);
        }
        if topology_epoch < self.topology_epoch {
            return Err(TopologyRefusal::StaleTopology);
        }
        self.take_nodes(topology_epoch, nodes)
    }

    fn take_nodes(
        &mut self,
        topology_epoch: u64,
        nodes: impl IntoIterator<Item = Arc<str>>,
    ) -> Result<Rearranged, TopologyRefusal> {
        let nodes: BTreeSet<Arc<str>> = nodes.into_iter().collect();
        if !nodes.contains(&self.local) {
            return Err(TopologyRefusal::LocalMissing);
        }
        if nodes.len() > VoiceSpanLimits::ENVELOPE.nodes {
            return Err(TopologyRefusal::TooManyNodes);
        }
        if let RoomRole::Satellite { home } = &self.role
            && !nodes.contains(home)
        {
            return Err(TopologyRefusal::HomeMissing);
        }
        let removed: Vec<Arc<str>> = self.nodes.difference(&nodes).cloned().collect();
        self.topology_epoch = topology_epoch;
        self.nodes = nodes;
        let mut rearranged = Rearranged {
            removed,
            ..Rearranged::default()
        };
        if rearranged.removed.is_empty() {
            return Ok(rearranged);
        }
        let gone = |owner: &str| rearranged.removed.iter().any(|node| node.as_ref() == owner);
        let released_conns: Vec<String> = self
            .remote
            .iter()
            .filter(|(_, remote)| gone(remote.owner()))
            .map(|(conn, _)| conn.clone())
            .collect();
        let released_owners: Vec<String> = self
            .owners
            .iter()
            .filter(|(_, record)| gone(&record.owner))
            .map(|(conn, _)| conn.to_owned())
            .collect();
        for conn in &released_owners {
            self.owners.remove(conn);
        }
        for conn in released_conns {
            let peer = self.remote.remove(&conn).expect("collected from the map");
            rearranged.released_ssrcs.extend(peer.ssrcs());
            rearranged.released_peers.push(peer);
        }
        rearranged.released_owners = released_owners;
        rearranged.released_ssrcs.sort_unstable();
        rearranged.released_ssrcs.dedup();
        Ok(rearranged)
    }

    pub fn demote(&mut self, home: Arc<str>, home_epoch: u64) {
        assert!(home_epoch > self.home_epoch);
        assert_ne!(home, self.local);
        self.nodes.insert(Arc::clone(&home));
        self.role = RoomRole::Satellite { home };
        self.home_epoch = home_epoch;
    }

    pub fn promote(&mut self, home_epoch: u64) {
        assert!(home_epoch > self.home_epoch);
        self.role = RoomRole::Home;
        self.home_epoch = home_epoch;
    }

    pub fn assign_owner(
        &mut self,
        user_id: &str,
        conn: &str,
        owner: &Arc<str>,
        seq: u64,
    ) -> Result<RoomMessage, OwnerRefusal> {
        self.write_owner(user_id, conn, owner, seq, false)
    }

    pub fn move_owner(
        &mut self,
        user_id: &str,
        conn: &str,
        owner: &Arc<str>,
        seq: u64,
    ) -> Result<RoomMessage, OwnerRefusal> {
        self.write_owner(user_id, conn, owner, seq, true)
    }

    fn write_owner(
        &mut self,
        user_id: &str,
        conn: &str,
        owner: &Arc<str>,
        seq: u64,
        existing: bool,
    ) -> Result<RoomMessage, OwnerRefusal> {
        if !self.nodes.contains(owner) {
            return Err(OwnerRefusal::UnknownNode);
        }
        let record = if existing {
            self.owners
                .reassign(&self.role, user_id, conn, Arc::clone(owner))?
        } else {
            self.owners
                .assign(&self.role, user_id, conn, Arc::clone(owner))?
        };
        if let Some(remote) = self.remote.get_mut(conn) {
            remote.peer.owner = owner.to_string();
            remote.peer.owner_epoch = record.owner_epoch;
        }
        Ok(RoomMessage::OwnerChange {
            seq,
            user_id: record.user_id,
            conn: conn.to_owned(),
            owner: owner.to_string(),
            owner_epoch: record.owner_epoch,
        })
    }

    pub fn apply_owner_change(
        &mut self,
        user_id: &str,
        conn: &str,
        owner: &str,
        owner_epoch: u64,
    ) -> Result<(), OwnerRefusal> {
        if self.role.is_home() {
            return Err(OwnerRefusal::NotHome);
        }
        let Some(owner) = self.nodes.get(owner).cloned() else {
            return Err(OwnerRefusal::UnknownNode);
        };
        self.owners.apply(
            conn,
            OwnerRecord {
                user_id: user_id.to_owned(),
                owner,
                owner_epoch,
            },
        )?;
        if let Some(remote) = self.remote.get_mut(conn) {
            remote.peer.owner = self.owners.get(conn).expect("applied").owner.to_string();
            remote.peer.owner_epoch = owner_epoch;
        }
        Ok(())
    }

    pub fn remove_owner(&mut self, conn: &str) -> Option<OwnerRecord> {
        self.owners.remove(conn)
    }

    pub fn import_owner(&mut self, conn: &str, record: OwnerRecord) {
        self.owners.entries.insert(conn.to_owned(), record);
    }

    pub fn adopt_peers(&mut self, imported: Self) {
        self.nodes.extend(imported.nodes);
        self.owners = imported.owners;
        self.remote = imported.remote;
    }

    pub fn owns_locally(&self, conn: &str) -> bool {
        self.owners
            .get(conn)
            .is_some_and(|record| record.owner == self.local)
    }

    pub fn insert_remote(&mut self, peer: PeerSnapshot) -> Option<RemotePeer> {
        assert_ne!(peer.owner.as_str(), self.local.as_ref());
        let conn = peer.conn.clone();
        self.remote.insert(
            conn,
            RemotePeer {
                peer: Box::new(peer),
            },
        )
    }

    pub fn joined(&mut self, peer: &PeerSnapshot) {
        let Some(owner) = self.nodes.get(peer.owner.as_str()).cloned() else {
            return;
        };
        let newer = self
            .owners
            .get(&peer.conn)
            .filter(|current| current.owner_epoch > peer.owner_epoch)
            .cloned();
        let Some(current) = newer else {
            self.import_owner(
                &peer.conn,
                OwnerRecord {
                    user_id: peer.user_id.clone(),
                    owner: Arc::clone(&owner),
                    owner_epoch: peer.owner_epoch,
                },
            );
            if owner != self.local {
                self.insert_remote(peer.clone());
            }
            return;
        };
        if current.owner != self.local {
            let mut peer = peer.clone();
            current.owner.as_ref().clone_into(&mut peer.owner);
            peer.owner_epoch = current.owner_epoch;
            self.insert_remote(peer);
        }
    }

    pub fn restate(&mut self, conn: &str, frames: &[PeerFrame]) {
        if let Some(remote) = self.remote.get_mut(conn) {
            restate_peer(&mut remote.peer, frames);
        }
    }

    pub fn regrant(&mut self, conn: &str, grants: PeerGrants) {
        if let Some(remote) = self.remote.get_mut(conn) {
            remote.peer.grants = grants;
        }
    }

    pub fn remove_remote(&mut self, conn: &str) -> Option<RemotePeer> {
        self.remote.remove(conn)
    }

    pub fn remote(&self, conn: &str) -> Option<&RemotePeer> {
        self.remote.get(conn)
    }

    pub fn remote_peers(&self) -> impl Iterator<Item = &RemotePeer> {
        self.remote.values()
    }

    pub fn remote_ssrc_owner(&self, ssrc: u32) -> Option<&RemotePeer> {
        self.remote
            .values()
            .find(|remote| remote.ssrcs().any(|owned| owned == ssrc))
    }
}

pub fn restate_peer(peer: &mut PeerSnapshot, frames: &[PeerFrame]) {
    let declared: Vec<serde_json::Value> = frames
        .iter()
        .filter(|frame| frame.op == VoiceOpcode::Video.value())
        .filter_map(|frame| serde_json::from_str(&frame.d).ok())
        .collect();
    for layer in &mut peer.assignment.video {
        layer.active = declared.iter().any(|d| {
            d["streams"].as_array().is_some_and(|streams| {
                streams.iter().any(|stream| {
                    stream["ssrc"].as_u64() == Some(u64::from(layer.ssrc))
                        && stream["active"].as_bool() != Some(false)
                })
            })
        });
    }
    peer.state = frames.to_vec();
}
