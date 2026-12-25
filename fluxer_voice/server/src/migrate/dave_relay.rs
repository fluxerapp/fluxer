// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::sync::Arc;

use fluxer_voice_dave::server::PeerKey;
use fluxer_voice_protocol::link::room::{
    LINK_FORWARDED_FRAME_BYTES_MAX, RelayDirection, RoomMessage,
};

use super::topology::{RoomRole, RoomTopology};

const _: () =
    assert!(LINK_FORWARDED_FRAME_BYTES_MAX >= fluxer_voice_dave::transition::MLS_FRAME_BYTES_MAX);
const _: () = assert!(
    fluxer_voice_protocol::link::frame::LINK_CONTROL_FRAME_BYTES_MAX
        > LINK_FORWARDED_FRAME_BYTES_MAX
);

pub const DAVE_RELAY_EARLY_KEY_PACKAGE_OP: u8 = 35;
pub const DAVE_RELAY_TO_HOME_OPS: [u8; 5] = [23, 26, 28, 31, DAVE_RELAY_EARLY_KEY_PACKAGE_OP];
pub const DAVE_RELAY_TO_CLIENT_OPS: [u8; 7] = [21, 22, 24, 25, 27, 29, 30];
pub const DAVE_RELAY_WELCOME_OP: u8 = 30;
const WELCOME_TRANSITION_BYTES: usize = 2;

#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum RelayRefusal {
    #[error("only the home accepts client DAVE messages from a satellite")]
    NotHome,
    #[error("only a satellite delivers the home's DAVE messages to clients")]
    NotSatellite,
    #[error("the relaying node does not own the connection")]
    NotOwner,
    #[error("the DAVE opcode is not relayed in this direction")]
    Opcode,
    #[error("the relayed payload is empty or too large")]
    Payload,
    #[error("the message came from a node that is not the home")]
    NotFromHome,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RelayedInput {
    pub peer: PeerKey,
    pub conn: String,
    pub op: u8,
    pub payload: Vec<u8>,
}

fn payload_valid(payload: &[u8]) -> bool {
    !payload.is_empty() && payload.len() <= LINK_FORWARDED_FRAME_BYTES_MAX
}

pub fn relay_to_home(
    topology: &RoomTopology,
    conn: &str,
    op: u8,
    payload: Vec<u8>,
) -> Result<RoomMessage, RelayRefusal> {
    if topology.role().is_home() {
        return Err(RelayRefusal::NotSatellite);
    }
    if !DAVE_RELAY_TO_HOME_OPS.contains(&op) {
        return Err(RelayRefusal::Opcode);
    }
    if !payload_valid(&payload) {
        return Err(RelayRefusal::Payload);
    }
    if !topology.owns_locally(conn) {
        return Err(RelayRefusal::NotOwner);
    }
    Ok(RoomMessage::DaveRelay {
        conn: conn.to_owned(),
        direction: RelayDirection::ToHome,
        op,
        payload,
    })
}

pub fn accept_at_home(
    topology: &RoomTopology,
    from: &str,
    message: RoomMessage,
) -> Result<RelayedInput, RelayRefusal> {
    if !topology.role().is_home() {
        return Err(RelayRefusal::NotHome);
    }
    let RoomMessage::DaveRelay {
        conn,
        direction: RelayDirection::ToHome,
        op,
        payload,
    } = message
    else {
        return Err(RelayRefusal::Opcode);
    };
    if !DAVE_RELAY_TO_HOME_OPS.contains(&op) {
        return Err(RelayRefusal::Opcode);
    }
    if !payload_valid(&payload) {
        return Err(RelayRefusal::Payload);
    }
    let record = topology.owners().get(&conn).ok_or(RelayRefusal::NotOwner)?;
    if record.owner.as_ref() != from {
        return Err(RelayRefusal::NotOwner);
    }
    Ok(RelayedInput {
        peer: format!("{}\0{}", record.user_id, conn),
        conn,
        op,
        payload,
    })
}

pub fn fan_out_from_home(
    topology: &RoomTopology,
    op: u8,
    payload: &[u8],
    recipients: impl IntoIterator<Item = String>,
) -> BTreeMap<Arc<str>, Vec<RoomMessage>> {
    assert!(topology.role().is_home());
    assert!(DAVE_RELAY_TO_CLIENT_OPS.contains(&op));
    let mut by_node: BTreeMap<Arc<str>, Vec<RoomMessage>> = BTreeMap::new();
    for conn in recipients {
        let Some(record) = topology.owners().get(&conn) else {
            continue;
        };
        if record.owner == *topology.local() {
            continue;
        }
        by_node
            .entry(Arc::clone(&record.owner))
            .or_default()
            .push(RoomMessage::DaveRelay {
                conn,
                direction: RelayDirection::ToClient,
                op,
                payload: payload.to_vec(),
            });
    }
    by_node
}

pub fn deliver_at_satellite(
    topology: &RoomTopology,
    from: &str,
    message: RoomMessage,
) -> Result<RelayedInput, RelayRefusal> {
    let RoomRole::Satellite { home } = topology.role() else {
        return Err(RelayRefusal::NotSatellite);
    };
    if home.as_ref() != from {
        return Err(RelayRefusal::NotFromHome);
    }
    let RoomMessage::DaveRelay {
        conn,
        direction: RelayDirection::ToClient,
        op,
        payload,
    } = message
    else {
        return Err(RelayRefusal::Opcode);
    };
    if !DAVE_RELAY_TO_CLIENT_OPS.contains(&op) {
        return Err(RelayRefusal::Opcode);
    }
    if !payload_valid(&payload) {
        return Err(RelayRefusal::Payload);
    }
    let record = topology.owners().get(&conn).ok_or(RelayRefusal::NotOwner)?;
    if record.owner != *topology.local() {
        return Err(RelayRefusal::NotOwner);
    }
    Ok(RelayedInput {
        peer: format!("{}\0{}", record.user_id, conn),
        conn,
        op,
        payload,
    })
}

pub fn merge_welcomes(payloads: &[&[u8]]) -> Option<Vec<u8>> {
    let transition = payloads.first()?.get(..WELCOME_TRANSITION_BYTES)?;
    let mut welcomes = Vec::with_capacity(payloads.len());
    for payload in payloads {
        let (prefix, welcome) = payload.split_at_checked(WELCOME_TRANSITION_BYTES)?;
        if prefix != transition {
            return None;
        }
        welcomes.push(welcome);
    }
    let merged = fluxer_voice_dave::sys::safe::welcome_merge(&welcomes)?;
    let mut payload = Vec::with_capacity(WELCOME_TRANSITION_BYTES + merged.len());
    payload.extend_from_slice(transition);
    payload.extend_from_slice(&merged);
    payload_valid(&payload).then_some(payload)
}

pub fn split_welcomes(payload: &[u8], members: usize) -> Option<Vec<Vec<u8>>> {
    let (transition, welcome) = payload.split_at_checked(WELCOME_TRANSITION_BYTES)?;
    let split = fluxer_voice_dave::sys::safe::welcome_split(welcome, members)?;
    Some(
        split
            .into_iter()
            .map(|trimmed| [transition, trimmed.as_slice()].concat())
            .collect(),
    )
}

pub fn welcomes_as_relays(message: RoomMessage) -> Option<Vec<RoomMessage>> {
    let RoomMessage::DaveWelcomes { conns, payload } = message else {
        return None;
    };
    let split = split_welcomes(&payload, conns.len())?;
    Some(
        conns
            .into_iter()
            .zip(split)
            .map(|(conn, payload)| RoomMessage::DaveRelay {
                conn,
                direction: RelayDirection::ToClient,
                op: DAVE_RELAY_WELCOME_OP,
                payload,
            })
            .collect(),
    )
}

pub fn welcomes_at_satellite(
    topology: &RoomTopology,
    from: &str,
    message: RoomMessage,
) -> Result<(Vec<RelayedInput>, Vec<String>), RelayRefusal> {
    let RoomRole::Satellite { home } = topology.role() else {
        return Err(RelayRefusal::NotSatellite);
    };
    if home.as_ref() != from {
        return Err(RelayRefusal::NotFromHome);
    }
    let RoomMessage::DaveWelcomes { conns, payload } = message else {
        return Err(RelayRefusal::Opcode);
    };
    if !payload_valid(&payload) {
        return Err(RelayRefusal::Payload);
    }
    let split = split_welcomes(&payload, conns.len()).ok_or(RelayRefusal::Payload)?;
    let mut inputs = Vec::with_capacity(conns.len());
    let mut unowned = Vec::new();
    for (conn, payload) in conns.into_iter().zip(split) {
        match topology.owners().get(&conn) {
            Some(record) if record.owner == *topology.local() => inputs.push(RelayedInput {
                peer: format!("{}\0{}", record.user_id, conn),
                conn,
                op: DAVE_RELAY_WELCOME_OP,
                payload,
            }),
            _ => unowned.push(conn),
        }
    }
    Ok((inputs, unowned))
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RelayedFanout {
    pub peers: Vec<PeerKey>,
    pub unowned: Vec<String>,
    pub op: u8,
    pub payload: Vec<u8>,
}

pub fn fanout_at_satellite(
    topology: &RoomTopology,
    from: &str,
    message: RoomMessage,
) -> Result<RelayedFanout, RelayRefusal> {
    let RoomRole::Satellite { home } = topology.role() else {
        return Err(RelayRefusal::NotSatellite);
    };
    if home.as_ref() != from {
        return Err(RelayRefusal::NotFromHome);
    }
    let RoomMessage::DaveFanout { conns, op, payload } = message else {
        return Err(RelayRefusal::Opcode);
    };
    if !DAVE_RELAY_TO_CLIENT_OPS.contains(&op) {
        return Err(RelayRefusal::Opcode);
    }
    if !payload_valid(&payload) {
        return Err(RelayRefusal::Payload);
    }
    let mut peers = Vec::with_capacity(conns.len());
    let mut unowned = Vec::new();
    for conn in conns {
        match topology.owners().get(&conn) {
            Some(record) if record.owner == *topology.local() => {
                peers.push(format!("{}\0{}", record.user_id, conn));
            }
            _ => unowned.push(conn),
        }
    }
    Ok(RelayedFanout {
        peers,
        unowned,
        op,
        payload,
    })
}
