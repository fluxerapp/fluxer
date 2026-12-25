// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashSet;
use std::sync::Arc;

use fluxer_voice_protocol::link::snapshot::{ForwardSet, PeerSnapshot, ResumeState, TokenRecord};
use fluxer_voice_protocol::link::stage::StageSpeaker;
use fluxer_voice_protocol::migrate::claim::MoveProofSeed;

use crate::migrate::link_media::{MediaPeer, MediaView};

pub const STAGE_OWNER_EPOCH: u64 = 1;

pub fn peer_snapshot(speaker: &StageSpeaker, owner: &str) -> PeerSnapshot {
    PeerSnapshot {
        user_id: speaker.user_id.clone(),
        conn: speaker.conn.clone(),
        owner: owner.to_owned(),
        owner_epoch: STAGE_OWNER_EPOCH,
        token: TokenRecord {
            jtis: Vec::new(),
            token_nonce: String::new(),
            issued_at: 0,
            authorized_us: None,
        },
        move_proof_seed: MoveProofSeed::from_bytes([0; 32]),
        grants: speaker.grants,
        assignment: speaker.assignment.clone(),
        published: speaker.published.clone(),
        codecs: speaker.codecs.clone(),
        media_capabilities: 0,
        native_desktop: false,
        platform: 0,
        migrate_negotiated: None,
        qos: None,
        ladder: Vec::new(),
        strikes: Vec::new(),
        verifier: Vec::new(),
        resume: ResumeState::Attached,
        state: Vec::new(),
    }
}

pub fn forwarded(
    set: &ForwardSet,
    provisional: impl IntoIterator<Item = String>,
) -> Option<HashSet<String>> {
    if set.version == 0 {
        return None;
    }
    Some(
        set.speakers
            .iter()
            .chain(&set.priority)
            .cloned()
            .chain(provisional)
            .collect(),
    )
}

pub fn media_view<'a>(
    room: &str,
    channel_id: u64,
    local: &Arc<str>,
    peers: Vec<MediaPeer>,
    remotes: impl IntoIterator<Item = (&'a StageSpeaker, Arc<str>)>,
    forward: Option<&HashSet<String>>,
) -> MediaView {
    MediaView {
        room: room.to_owned(),
        channel_id,
        local: Arc::clone(local),
        peers,
        remotes: remotes
            .into_iter()
            .filter(|(_, owner)| owner != local)
            .map(|(speaker, owner)| peer_snapshot(speaker, &owner))
            .collect(),
        forward: forward.map(|set| set.iter().map(|conn| Arc::from(conn.as_str())).collect()),
        seed_wants: Vec::new(),
    }
}
