// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::migrate::control::MigRefusal;
use sha2::{Digest, Sha256};

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum LinkRefusal {
    MigrateOff,
    StaleFence,
    StaleEpoch,
    NotHome,
    UnknownRoom,
    Superseded,
    Joined,
    Expired,
    NoPlane,
    SelfPeer,
    RoomGone,
    Connect,
    AgreementRoom,
    SpanFull,
    Capacity,
    SnapshotReply,
    Snapshot,
    SnapshotLimits,
    Export,
    OfferOpen,
    OfferSnapshot,
    OfferAnnounce,
    PeerAbort,
    PeerAnswer,
    Install,
    Incompatible,
    BadRequest,
}

impl LinkRefusal {
    pub const ALL: [Self; 27] = [
        Self::MigrateOff,
        Self::StaleFence,
        Self::StaleEpoch,
        Self::NotHome,
        Self::UnknownRoom,
        Self::Superseded,
        Self::Joined,
        Self::Expired,
        Self::NoPlane,
        Self::SelfPeer,
        Self::RoomGone,
        Self::Connect,
        Self::AgreementRoom,
        Self::SpanFull,
        Self::Capacity,
        Self::SnapshotReply,
        Self::Snapshot,
        Self::SnapshotLimits,
        Self::Export,
        Self::OfferOpen,
        Self::OfferSnapshot,
        Self::OfferAnnounce,
        Self::PeerAbort,
        Self::PeerAnswer,
        Self::Install,
        Self::Incompatible,
        Self::BadRequest,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::MigrateOff => "migrate_off",
            Self::StaleFence => "stale_fence",
            Self::StaleEpoch => "stale_epoch",
            Self::NotHome => "not_home",
            Self::UnknownRoom => "unknown_room",
            Self::Superseded => "superseded",
            Self::Joined => "joined",
            Self::Expired => "expired",
            Self::NoPlane => "no_plane",
            Self::SelfPeer => "self_peer",
            Self::RoomGone => "room_gone",
            Self::Connect => "connect",
            Self::AgreementRoom => "agreement_room",
            Self::SpanFull => "span_full",
            Self::Capacity => "capacity",
            Self::SnapshotReply => "snapshot_reply",
            Self::Snapshot => "snapshot",
            Self::SnapshotLimits => "snapshot_limits",
            Self::Export => "export",
            Self::OfferOpen => "offer_open",
            Self::OfferSnapshot => "offer_snapshot",
            Self::OfferAnnounce => "offer_announce",
            Self::PeerAbort => "peer_abort",
            Self::PeerAnswer => "peer_answer",
            Self::Install => "install",
            Self::Incompatible => "incompatible",
            Self::BadRequest => "bad_request",
        }
    }

    pub const fn of(refusal: &MigRefusal) -> Self {
        match refusal {
            MigRefusal::NotActive { .. } | MigRefusal::MigrateOff | MigRefusal::MigrateManual => {
                Self::MigrateOff
            }
            MigRefusal::StaleFence { .. } => Self::StaleFence,
            MigRefusal::StaleEpoch { .. } => Self::StaleEpoch,
            MigRefusal::NotHome { .. } => Self::NotHome,
            MigRefusal::UnknownRoom => Self::UnknownRoom,
            MigRefusal::UnknownMove => Self::Superseded,
            MigRefusal::Expired => Self::Expired,
            MigRefusal::Capacity => Self::Capacity,
            MigRefusal::LinkIncompatible | MigRefusal::SsrcClash { .. } => Self::Incompatible,
            MigRefusal::BadRequest => Self::BadRequest,
        }
    }

    pub const fn with(self, refusal: MigRefusal) -> LinkRefused {
        LinkRefused {
            reason: self,
            refusal,
        }
    }

    pub const fn incompatible(self) -> LinkRefused {
        self.with(MigRefusal::LinkIncompatible)
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct LinkRefused {
    pub reason: LinkRefusal,
    pub refusal: MigRefusal,
}

impl From<MigRefusal> for LinkRefused {
    fn from(refusal: MigRefusal) -> Self {
        LinkRefusal::of(&refusal).with(refusal)
    }
}

pub fn room_hash(room: &str) -> String {
    hex::encode(&Sha256::digest(room.as_bytes())[..8])
}
