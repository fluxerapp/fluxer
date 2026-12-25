// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::sync::Arc;

use crate::sfu::session::SessionKey;

use super::{
    KeyframeTarget, LayerSelection, PublisherSinkStreamMode, SinkWants, StagedPublisherSinkChange,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PublisherSinkMaintenancePhase {
    RemoveStaged,
    ReconcileExisting,
    AddChanges,
    ApplyDifferential,
    ApplyCurrent,
    Complete,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum MediaTrackingExpiryPhase {
    IngressReception,
    LayerRate,
    Downlink,
}

pub(super) struct PublisherSinkMaintenance {
    pub(super) publisher: SessionKey,
    pub(super) publisher_generation: u64,
    pub(super) publisher_plan_generation: u64,
    pub(super) mode: PublisherSinkStreamMode,
    pub(super) stream_generation: u64,
    pub(super) changes: BTreeMap<SessionKey, StagedPublisherSinkChange>,
    pub(super) existing_upper_bound: Option<SessionKey>,
    pub(super) existing_subscriber_after: Option<SessionKey>,
    pub(super) new_subscriber_after: Option<SessionKey>,
    pub(super) phase: PublisherSinkMaintenancePhase,
    pub(super) fence_layers: bool,
    pub(super) active_camera_edges: BTreeMap<SessionKey, Vec<Arc<str>>>,
    pub(super) active_screen_edges: BTreeMap<SessionKey, Vec<Arc<str>>>,
}

pub(super) struct CompletedPublisherSinkMaintenance {
    pub(super) publisher: SessionKey,
    pub(super) publisher_generation: u64,
    pub(super) publisher_plan_generation: u64,
    pub(super) active_camera_rids: Vec<Arc<str>>,
    pub(super) active_screen_rids: Vec<Arc<str>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PermissionChangeMaintenancePhase {
    IncomingPublishers,
    OutgoingSubscribers,
    RefreshPublisher,
    Complete,
}

pub(super) struct PermissionChangeMaintenance {
    pub(super) session: SessionKey,
    pub(super) session_generation: u64,
    pub(super) incoming_publisher_after: Option<SessionKey>,
    pub(super) outgoing_subscriber_after: Option<SessionKey>,
    pub(super) phase: PermissionChangeMaintenancePhase,
}

#[derive(Default)]
pub(super) struct PublisherSinkMaintenanceOutcome {
    pub(super) examined: usize,
    pub(super) keyframes: Vec<KeyframeTarget>,
    pub(super) completed: Vec<CompletedPublisherSinkMaintenance>,
    pub(super) changed_publishers: Vec<SessionKey>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum SessionSinkCleanupPhase {
    OutgoingWants,
    OutgoingSelections,
    IncomingPublishers,
    Complete,
}

pub(super) struct SessionSinkCleanup {
    pub(super) session: SessionKey,
    pub(super) session_generation: u64,
    pub(super) outgoing_wants: std::collections::btree_map::IntoIter<SessionKey, SinkWants>,
    pub(super) outgoing_selections:
        std::collections::btree_map::IntoIter<SessionKey, Arc<[LayerSelection]>>,
    pub(super) incoming_publishers: std::collections::btree_set::IntoIter<SessionKey>,
    pub(super) phase: SessionSinkCleanupPhase,
}
