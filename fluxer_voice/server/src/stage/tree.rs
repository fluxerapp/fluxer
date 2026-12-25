// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;
use std::sync::Arc;
use std::time::Instant;

use fluxer_voice_protocol::stage::{STAGE_CHILDREN_MAX, StageNodeRole};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Epochs {
    pub tree: u64,
    pub root: u64,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum TreeLink {
    Parent(Arc<str>),
    Child(Arc<str>),
    None,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TreeRefusal {
    StaleTree { tree_epoch: u64 },
    StaleRoot { root_epoch: u64 },
    TooManyChildren,
    SelfLink,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RootChange {
    Kept,
    Advanced,
    HandOver,
    TakeOver,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Attached {
    pub root: RootChange,
    pub replaced_parent: Option<Arc<str>>,
    pub new_link: Option<Arc<str>>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RootObservation {
    Same,
    Older,
    Newer { deposed: bool },
}

#[derive(Clone, Debug)]
pub struct StageTree {
    local: Arc<str>,
    role: StageNodeRole,
    epochs: Epochs,
    parent: Option<Arc<str>>,
    children: BTreeSet<Arc<str>>,
    lapsed: Option<Instant>,
}

impl StageTree {
    pub fn new(local: Arc<str>, role: StageNodeRole, epochs: Epochs) -> Self {
        assert!(epochs.tree >= 1 && epochs.root >= 1);
        Self {
            local,
            role,
            epochs,
            parent: None,
            children: BTreeSet::new(),
            lapsed: None,
        }
    }

    pub const fn local(&self) -> &Arc<str> {
        &self.local
    }

    pub const fn role(&self) -> StageNodeRole {
        self.role
    }

    pub const fn epochs(&self) -> Epochs {
        self.epochs
    }

    pub fn parent(&self) -> Option<&Arc<str>> {
        self.parent.as_ref()
    }

    pub fn children(&self) -> impl Iterator<Item = &Arc<str>> {
        self.children.iter()
    }

    pub const fn is_root(&self) -> bool {
        matches!(self.role, StageNodeRole::Root)
    }

    pub const fn lapsed(&self) -> Option<Instant> {
        self.lapsed
    }

    pub fn is_parent(&self, peer: &str) -> bool {
        self.parent.as_deref() == Some(peer)
    }

    pub fn is_child(&self, peer: &str) -> bool {
        self.children.contains(peer)
    }

    pub fn is_neighbour(&self, peer: &str) -> bool {
        self.is_parent(peer) || self.is_child(peer)
    }

    pub fn neighbours(&self) -> impl Iterator<Item = &Arc<str>> {
        self.parent.iter().chain(self.children.iter())
    }

    pub fn forward_to<'a>(&'a self, from: &'a str) -> impl Iterator<Item = &'a Arc<str>> + 'a {
        self.neighbours().filter(move |peer| peer.as_ref() != from)
    }

    pub fn attach(
        &mut self,
        epochs: Epochs,
        role: StageNodeRole,
        link: TreeLink,
    ) -> Result<Attached, TreeRefusal> {
        if epochs.tree < self.epochs.tree {
            return Err(TreeRefusal::StaleTree {
                tree_epoch: self.epochs.tree,
            });
        }
        if epochs.root < self.epochs.root {
            return Err(TreeRefusal::StaleRoot {
                root_epoch: self.epochs.root,
            });
        }
        match &link {
            TreeLink::Parent(peer) | TreeLink::Child(peer) if *peer == self.local => {
                return Err(TreeRefusal::SelfLink);
            }
            TreeLink::Child(peer)
                if !self.children.contains(peer) && self.children.len() >= STAGE_CHILDREN_MAX =>
            {
                return Err(TreeRefusal::TooManyChildren);
            }
            _ => {}
        }
        let was_root = self.is_root();
        let now_root = matches!(role, StageNodeRole::Root);
        let root = if epochs.root > self.epochs.root {
            match (was_root, now_root) {
                (true, false) => RootChange::HandOver,
                (false, true) => RootChange::TakeOver,
                _ => RootChange::Advanced,
            }
        } else {
            RootChange::Kept
        };
        let mut attached = Attached {
            root,
            replaced_parent: None,
            new_link: None,
        };
        match link {
            TreeLink::Parent(peer) => {
                if self.parent.as_ref() != Some(&peer) {
                    attached.replaced_parent = self.parent.replace(Arc::clone(&peer));
                    attached.new_link = Some(Arc::clone(&peer));
                }
                self.children.remove(&peer);
                self.lapsed = None;
            }
            TreeLink::Child(peer) => {
                if self.parent.as_ref() == Some(&peer) {
                    self.parent = None;
                    self.lapsed = None;
                }
                if self.children.insert(Arc::clone(&peer)) {
                    attached.new_link = Some(peer);
                }
            }
            TreeLink::None => {}
        }
        if now_root && let Some(parent) = self.parent.take() {
            attached.replaced_parent.get_or_insert(parent);
            self.lapsed = None;
        }
        self.role = role;
        self.epochs = epochs;
        Ok(attached)
    }

    pub fn observe_root_epoch(&mut self, root_epoch: u64) -> RootObservation {
        match root_epoch.cmp(&self.epochs.root) {
            std::cmp::Ordering::Less => RootObservation::Older,
            std::cmp::Ordering::Equal => RootObservation::Same,
            std::cmp::Ordering::Greater => {
                self.epochs.root = root_epoch;
                RootObservation::Newer {
                    deposed: self.is_root(),
                }
            }
        }
    }

    pub fn depose(&mut self) {
        self.role = if self.children.is_empty() {
            StageNodeRole::Leaf
        } else {
            StageNodeRole::Relay
        };
    }

    pub fn parent_lost(&mut self, peer: &str, now: Instant) -> bool {
        if !self.is_parent(peer) || self.lapsed.is_some() {
            return false;
        }
        self.lapsed = Some(now);
        true
    }

    pub fn child_left(&mut self, peer: &str) -> bool {
        self.children.remove(peer)
    }
}
