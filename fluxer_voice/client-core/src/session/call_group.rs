// SPDX-License-Identifier: AGPL-3.0-or-later

use super::MediaError;
use crate::dave::{DaveCodec, DaveGroup, DaveJob, GroupEvent, MediaKind, RemoteGroup};

pub(super) enum CallGroup {
    Local(Box<DaveGroup>),
    Remote(Box<RemoteGroup>),
}

impl CallGroup {
    pub(super) fn is_keyed(&self) -> bool {
        match self {
            Self::Local(group) => group.is_keyed(),
            Self::Remote(group) => group.is_keyed(),
        }
    }

    pub(super) fn can_open(&self) -> bool {
        match self {
            Self::Local(group) => group.can_open(),
            Self::Remote(group) => group.can_open(),
        }
    }

    pub(super) fn epoch(&self) -> u64 {
        match self {
            Self::Local(group) => group.epoch(),
            Self::Remote(group) => group.epoch(),
        }
    }

    pub(super) fn protocol_version(&self) -> u16 {
        match self {
            Self::Local(group) => group.protocol_version(),
            Self::Remote(group) => group.protocol_version(),
        }
    }

    pub(super) fn matches_epoch(&self, epoch: u64, transition_id: u16) -> bool {
        match self {
            Self::Local(group) => group.matches_epoch(epoch, transition_id),
            Self::Remote(group) => group.matches_epoch(epoch, transition_id),
        }
    }

    pub(super) fn jobs_watermark(&self) -> Option<u64> {
        match self {
            Self::Local(_) => None,
            Self::Remote(group) => (group.jobs_in_flight() > 0).then(|| group.next_seq()),
        }
    }

    pub(super) fn applied_before(&self, watermark: u64) -> bool {
        match self {
            Self::Local(_) => true,
            Self::Remote(group) => group.applied_before(watermark),
        }
    }

    pub(super) fn peer_public_key(&self, user_id: u64, out: &mut Vec<u8>) -> bool {
        match self {
            Self::Local(group) => group.peer_public_key(user_id, out),
            Self::Remote(group) => group.peer_public_key(user_id, out),
        }
    }

    pub(super) fn seal(
        &mut self,
        media: MediaKind,
        ssrc: u32,
        codec: DaveCodec,
        frame: &[u8],
    ) -> Result<&[u8], MediaError> {
        match self {
            Self::Local(group) => group.seal(media, ssrc, codec, frame),
            Self::Remote(group) => group.seal(media, ssrc, codec, frame),
        }
    }

    pub(super) fn open(&mut self, user_id: u64, codec: DaveCodec, frame: &[u8]) -> Option<&[u8]> {
        match self {
            Self::Local(group) => group.open(user_id, codec, frame),
            Self::Remote(group) => group.open(user_id, codec, frame),
        }
    }

    pub(super) fn swap_opened(&mut self, spare: Vec<u8>) -> Vec<u8> {
        match self {
            Self::Local(group) => group.swap_opened(spare),
            Self::Remote(group) => group.swap_opened(spare),
        }
    }

    pub(super) fn set_call_group_id(&mut self, group_id: u64) -> (bool, Option<DaveJob>) {
        match self {
            Self::Local(group) => (group.set_call_group_id(group_id), None),
            Self::Remote(group) => group.set_call_group_id(group_id),
        }
    }

    pub(super) fn send_early_key_package(
        &mut self,
        protocol_version: u16,
        events: &mut Vec<GroupEvent>,
    ) -> Option<DaveJob> {
        match self {
            Self::Local(group) => {
                group.send_early_key_package(protocol_version, events);
                None
            }
            Self::Remote(group) => Some(group.send_early_key_package(protocol_version)),
        }
    }
}
