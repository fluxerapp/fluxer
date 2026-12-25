// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use fluxer_voice_protocol::link::room::{LINK_ROOM_WANTS_MAX, RoomMessage};
use fluxer_voice_protocol::link::snapshot::LinkWant;

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Origin {
    Local,
    Link(Arc<str>),
}

pub fn merge_want(into: &mut LinkWant, want: &LinkWant) {
    assert_eq!(into.ssrc, want.ssrc);
    into.max_pixels = match (into.max_pixels, want.max_pixels) {
        (Some(left), Some(right)) => Some(left.max(right)),
        _ => None,
    };
    into.quality = into.quality.max(want.quality);
    into.focus |= want.focus;
    into.class = into.class.max(want.class);
}

#[derive(Debug, Default)]
pub struct AggregateWants {
    subscribers: BTreeMap<String, Vec<LinkWant>>,
    pinned: BTreeMap<u32, LinkWant>,
    sent: Vec<LinkWant>,
    version: u64,
}

impl AggregateWants {
    pub fn new() -> Self {
        Self::default()
    }

    pub const fn version(&self) -> u64 {
        self.version
    }

    pub fn current(&self) -> &[LinkWant] {
        &self.sent
    }

    pub fn seed(
        &mut self,
        wants: impl IntoIterator<Item = (String, Vec<LinkWant>)>,
    ) -> Option<RoomMessage> {
        for (subscriber, wants) in wants {
            self.subscribers.insert(subscriber, wants);
        }
        self.recompute()
    }

    pub fn set(&mut self, subscriber: &str, wants: Vec<LinkWant>) -> Option<RoomMessage> {
        if wants.is_empty() {
            self.subscribers.remove(subscriber);
        } else {
            self.subscribers.insert(subscriber.to_owned(), wants);
        }
        self.recompute()
    }

    pub fn pin(&mut self, wants: impl IntoIterator<Item = LinkWant>) -> Option<RoomMessage> {
        for want in wants {
            match self.pinned.get_mut(&want.ssrc) {
                Some(pinned) => merge_want(pinned, &want),
                None => {
                    self.pinned.insert(want.ssrc, want);
                }
            }
        }
        self.recompute()
    }

    pub fn unpin(&mut self, ssrcs: impl IntoIterator<Item = u32>) -> Option<RoomMessage> {
        for ssrc in ssrcs {
            self.pinned.remove(&ssrc);
        }
        self.recompute()
    }

    fn recompute(&mut self) -> Option<RoomMessage> {
        let mut union: BTreeMap<u32, LinkWant> = self.pinned.clone();
        for want in self.subscribers.values().flatten() {
            match union.get_mut(&want.ssrc) {
                Some(merged) => merge_want(merged, want),
                None => {
                    union.insert(want.ssrc, want.clone());
                }
            }
        }
        let wants: Vec<LinkWant> = union.into_values().take(LINK_ROOM_WANTS_MAX).collect();
        if wants == self.sent {
            return None;
        }
        self.sent = wants.clone();
        self.version += 1;
        Some(RoomMessage::Wants {
            version: self.version,
            wants,
        })
    }
}

#[derive(Debug, Default)]
struct RemoteWants {
    version: u64,
    wants: BTreeMap<u32, LinkWant>,
}

#[derive(Debug, Default)]
pub struct MeshRouter {
    remote: BTreeMap<Arc<str>, RemoteWants>,
}

impl MeshRouter {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn apply_wants(&mut self, node: &Arc<str>, version: u64, wants: Vec<LinkWant>) -> bool {
        let entry = self.remote.entry(Arc::clone(node)).or_default();
        if version <= entry.version {
            return false;
        }
        entry.version = version;
        entry.wants = wants.into_iter().map(|want| (want.ssrc, want)).collect();
        true
    }

    pub fn forget(&mut self, node: &str) {
        self.remote.remove(node);
    }

    pub fn relinked(&mut self, node: &str) {
        if let Some(remote) = self.remote.get_mut(node) {
            remote.version = 0;
        }
    }

    pub fn wanted_by<'a>(&'a self, node: &str) -> impl Iterator<Item = &'a LinkWant> + 'a {
        self.remote
            .get(node)
            .into_iter()
            .flat_map(|remote| remote.wants.values())
    }

    pub fn video_targets<'a>(
        &'a self,
        origin: &Origin,
        ssrc: u32,
    ) -> impl Iterator<Item = &'a Arc<str>> + 'a {
        let local = matches!(origin, Origin::Local);
        self.remote
            .iter()
            .filter(move |(_, remote)| local && remote.wants.contains_key(&ssrc))
            .map(|(node, _)| node)
    }

    pub fn audio_targets<'a>(
        &'a self,
        origin: &Origin,
        peers: impl Iterator<Item = &'a Arc<str>> + 'a,
        forwarded: bool,
    ) -> impl Iterator<Item = &'a Arc<str>> + 'a {
        let send = matches!(origin, Origin::Local) && forwarded;
        peers.filter(move |_| send)
    }

    pub fn lowest_wanted_quality(&self, ssrcs: &BTreeSet<u32>) -> Option<u8> {
        self.remote
            .values()
            .flat_map(|remote| remote.wants.values())
            .filter(|want| ssrcs.contains(&want.ssrc))
            .map(|want| want.quality)
            .min()
    }
}
