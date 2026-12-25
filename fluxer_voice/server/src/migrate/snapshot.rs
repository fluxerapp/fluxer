// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;
use std::sync::Arc;

use fluxer_voice_protocol::link::LinkWireError;
use fluxer_voice_protocol::link::room::RoomMessage;
use fluxer_voice_protocol::link::snapshot::{
    PeerSnapshot, RoomSnapshot, decode_snapshot, encode_snapshot,
};
use subtle::ConstantTimeEq;

use super::topology::{OwnerRecord, RoomRole, RoomTopology, TopologyRefusal};

pub trait SsrcIndex {
    fn reserve_room_ssrcs(&mut self, room: &str, ssrcs: &[u32]) -> Result<(), u32>;
    fn release_room_ssrcs(&mut self, room: &str, ssrcs: &[u32]);
}

#[derive(Debug, thiserror::Error)]
pub enum ImportRefusal {
    #[error("the snapshot is malformed: {0}")]
    Wire(#[from] LinkWireError),
    #[error("the snapshot digest does not match its announcement")]
    Digest,
    #[error("the snapshot is for room {0}, not the room being imported")]
    Room(String),
    #[error("ssrc {0} is already taken on this node")]
    SsrcClash(u32),
    #[error("the snapshot topology is invalid: {0}")]
    Topology(#[from] TopologyRefusal),
    #[error("the snapshot lists this node as its home")]
    SelfHome,
}

impl ImportRefusal {
    pub const fn code(&self) -> &'static str {
        match self {
            Self::SsrcClash(_) => "ssrc_clash",
            Self::Digest | Self::Wire(_) => "snapshot_invalid",
            Self::Room(_) | Self::SelfHome | Self::Topology(_) => "snapshot_mismatch",
        }
    }
}

#[derive(Debug)]
pub struct ImportedRoom {
    pub topology: RoomTopology,
    pub snapshot: RoomSnapshot,
    pub local_peers: Vec<PeerSnapshot>,
    pub reserved_ssrcs: Vec<u32>,
}

pub struct SnapshotExport {
    pub schema: u16,
    pub bytes: Vec<u8>,
    pub announcement: RoomMessage,
}

pub fn export_snapshot(
    snapshot: &RoomSnapshot,
    schema: u16,
    peer_frames_with_limits: bool,
) -> Result<SnapshotExport, LinkWireError> {
    let bytes = if peer_frames_with_limits {
        encode_snapshot(snapshot, schema)?
    } else {
        let mut legacy = snapshot.clone();
        legacy.downgrade_for_legacy_link();
        encode_snapshot(&legacy, schema)?
    };
    let announcement = RoomMessage::SnapshotSent {
        schema,
        bytes: bytes.len() as u64,
        digest: RoomSnapshot::digest(&bytes),
    };
    Ok(SnapshotExport {
        schema,
        bytes,
        announcement,
    })
}

pub fn snapshot_ssrcs(snapshot: &RoomSnapshot) -> Vec<u32> {
    let mut ssrcs: BTreeSet<u32> = snapshot.room_ssrcs.iter().copied().collect();
    for peer in &snapshot.peers {
        ssrcs.extend(peer.assignment.ssrcs());
    }
    ssrcs.into_iter().collect()
}

pub fn import_snapshot(
    room: &str,
    local: &Arc<str>,
    schema: u16,
    bytes: &[u8],
    digest: &[u8; 32],
    index: &mut impl SsrcIndex,
) -> Result<ImportedRoom, ImportRefusal> {
    let computed = RoomSnapshot::digest(bytes);
    if !bool::from(computed.ct_eq(digest)) {
        return Err(ImportRefusal::Digest);
    }
    let snapshot = decode_snapshot(schema, bytes)?;
    if snapshot.room != room {
        return Err(ImportRefusal::Room(snapshot.room));
    }
    if snapshot.home == local.as_ref() {
        return Err(ImportRefusal::SelfHome);
    }
    let home: Arc<str> = Arc::from(snapshot.home.as_str());
    let mut nodes: BTreeSet<Arc<str>> = BTreeSet::from([Arc::clone(&home), Arc::clone(local)]);
    nodes.extend(
        snapshot
            .peers
            .iter()
            .map(|peer| Arc::from(peer.owner.as_str())),
    );
    let mut topology = RoomTopology::new(
        Arc::clone(local),
        RoomRole::Satellite {
            home: Arc::clone(&home),
        },
        snapshot.home_epoch,
        snapshot.topology_epoch,
        nodes.iter().cloned(),
    )?;
    let reserved = snapshot_ssrcs(&snapshot);
    index
        .reserve_room_ssrcs(room, &reserved)
        .map_err(ImportRefusal::SsrcClash)?;
    let mut local_peers = Vec::new();
    for peer in &snapshot.peers {
        let owner = nodes
            .get(peer.owner.as_str())
            .cloned()
            .expect("every owner is a node of the topology");
        topology.import_owner(
            &peer.conn,
            OwnerRecord {
                user_id: peer.user_id.clone(),
                owner: Arc::clone(&owner),
                owner_epoch: peer.owner_epoch,
            },
        );
        if owner == *local {
            local_peers.push(peer.clone());
        } else {
            topology.insert_remote(peer.clone());
        }
    }
    Ok(ImportedRoom {
        topology,
        snapshot,
        local_peers,
        reserved_ssrcs: reserved,
    })
}
