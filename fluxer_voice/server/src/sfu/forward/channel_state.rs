// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};
use std::sync::Arc;
use std::time::Instant;

use fluxer_voice_protocol::rtp::rtcp_transport_cc::TransportCcReceiver;

use crate::sfu::egress_budget::ChannelEgressView;
use crate::sfu::ingress_qos::FrameBoundary;
use crate::sfu::ingress_report::PublisherReception;
use crate::sfu::media_write_epoch::{MediaWriteBarrier, PublisherSinkEpochSource};
use crate::sfu::nack_rtx::PublisherNackState;
use crate::sfu::session::{SessionKey, TrackSource};
use crate::sfu::session_table::SessionHandle;

use super::active_rid_index::ActiveRidIndex;
use super::bwe_estimator::DownlinkEstimate;
use super::bwe_publisher_allocation::{PublisherBweTable, PublisherMediaKey};
use super::bwe_subscriber_state::{LtrAckAggregator, PublisherDownlinkLoss};
use super::channel_audio_reserve::{AudioReserve, PublisherAudioReserve};
use super::channel_feedback_reports::{PublisherFeedbackSweep, ReceiverReportSweep};
use super::channel_periodic_maintenance::ChannelPeriodicMaintenanceLane;
use super::channel_sender_reports::SenderReportSweep;
use super::channel_video_admission_sweep::VideoAdmissionSweep;
use super::egress_continuity::EgressContinuities;
use super::keyframe_pli::KeyframePliTracker;
use super::layer_switch::{
    AutoLayerDecision, LayerSwitch, LayerSwitchKeyframeSweep, ObservedLayerRate,
    PublisherMediaHandleKey, SessionMediaKey,
};
use super::media_connections::ConnectedMediaSessions;
use super::mic_sequence::MicSequence;
use super::packet_history::PacketHistory;
use super::publisher_layer_wants::SentLayerWants;
use super::publisher_sink_maintenance::{
    MediaTrackingExpiryPhase, PermissionChangeMaintenance, PublisherSinkMaintenance,
    SessionSinkCleanup,
};
use super::sink_stream::{
    AppliedChannelSinkRevision, AppliedPublisherSinkCompletion, LayerSelection, SinkWants,
    StagedPublisherSinkStream,
};
use super::video_admission::SubscriberVideoAdmissions;
use super::video_budget::RetainedVideoBudget;

pub(super) struct ChannelSinkRouting {
    pub(super) connected_media: ConnectedMediaSessions,
    pub(super) publisher_epochs: HashMap<SessionKey, PublisherSinkEpochSource>,
    pub(super) teardown_barriers: Vec<MediaWriteBarrier>,
    pub(super) plan_generations: HashMap<SessionKey, u64>,
    pub(super) wants: BTreeMap<SessionKey, BTreeMap<SessionKey, SinkWants>>,
    pub(super) selections: BTreeMap<SessionKey, BTreeMap<SessionKey, Arc<[LayerSelection]>>>,
    pub(super) publisher_maintenance: VecDeque<PublisherSinkMaintenance>,
    pub(super) permission_maintenance: BTreeMap<SessionKey, PermissionChangeMaintenance>,
    pub(super) permission_maintenance_order: VecDeque<SessionKey>,
    pub(super) session_cleanup: VecDeque<SessionSinkCleanup>,
    pub(super) maintenance_pending: HashSet<SessionKey>,
    pub(super) layers_pending: HashSet<SessionKey>,
    pub(super) publishers_by_subscriber: BTreeMap<SessionKey, BTreeSet<SessionKey>>,
    pub(super) revision: Option<AppliedChannelSinkRevision>,
    pub(super) next_stream_generation: u64,
    pub(super) stream: Option<StagedPublisherSinkStream>,
    pub(super) deferred_cleanup: Option<StagedPublisherSinkStream>,
    pub(super) last_completion: Option<AppliedPublisherSinkCompletion>,
}

impl ChannelSinkRouting {
    pub(super) fn new() -> Self {
        Self {
            connected_media: ConnectedMediaSessions::default(),
            publisher_epochs: HashMap::new(),
            teardown_barriers: Vec::new(),
            plan_generations: HashMap::new(),
            wants: BTreeMap::new(),
            selections: BTreeMap::new(),
            publisher_maintenance: VecDeque::new(),
            permission_maintenance: BTreeMap::new(),
            permission_maintenance_order: VecDeque::new(),
            session_cleanup: VecDeque::new(),
            maintenance_pending: HashSet::new(),
            layers_pending: HashSet::new(),
            publishers_by_subscriber: BTreeMap::new(),
            revision: None,
            next_stream_generation: 0,
            stream: None,
            deferred_cleanup: None,
            last_completion: None,
        }
    }
}

pub(super) struct ChannelFeedbackCongestion {
    pub(super) nacks: HashMap<SessionKey, PublisherNackState>,
    pub(super) history: PacketHistory,
    pub(super) bwe: PublisherBweTable,
    pub(super) transport_cc: HashMap<SessionKey, TransportCcReceiver>,
    pub(super) downlink: BTreeMap<SessionHandle, DownlinkEstimate>,
    pub(super) downlink_expiry_after: Option<SessionHandle>,
    pub(super) ingress_reception: BTreeMap<u32, PublisherReception>,
    pub(super) ingress_reception_expiry_after: Option<u32>,
    pub(super) downlink_audio_loss: HashMap<SessionKey, PublisherDownlinkLoss>,
    pub(super) ltr_acks: HashMap<PublisherMediaKey, LtrAckAggregator>,
    pub(super) bitrate_ceiling_bps: u32,
}

impl ChannelFeedbackCongestion {
    pub(super) fn new(bitrate_ceiling_bps: u32) -> Self {
        Self {
            nacks: HashMap::new(),
            history: PacketHistory::default(),
            bwe: PublisherBweTable::default(),
            transport_cc: HashMap::new(),
            downlink: BTreeMap::new(),
            downlink_expiry_after: None,
            ingress_reception: BTreeMap::new(),
            ingress_reception_expiry_after: None,
            downlink_audio_loss: HashMap::new(),
            ltr_acks: HashMap::new(),
            bitrate_ceiling_bps,
        }
    }
}

pub(super) struct ChannelVideoAllocation {
    pub(super) layer_switch: HashMap<SessionMediaKey, LayerSwitch>,
    pub(super) layer_switch_subscribers: HashMap<PublisherMediaHandleKey, HashSet<SessionHandle>>,
    pub(super) layer_switch_pending: BTreeSet<SessionMediaKey>,
    pub(super) layer_switch_generation: u64,
    pub(super) auto_layer: HashMap<SessionMediaKey, AutoLayerDecision>,
    pub(super) admitted_video: HashMap<SessionKey, SubscriberVideoAdmissions>,
    pub(super) active_stream_limit_warned: HashSet<SessionKey>,
    pub(super) retained_budget: HashMap<SessionKey, RetainedVideoBudget>,
    pub(super) retained_budget_expiries: BTreeMap<(Instant, u64), SessionKey>,
    pub(super) next_retained_budget_expiry_id: u64,
    pub(super) layer_ceiling: HashMap<SessionMediaKey, u8>,
    pub(super) layer_max_fps: HashMap<SessionMediaKey, u16>,
    pub(super) admission_revision: u64,
    pub(super) next_admission_attempt_id: u64,
    pub(super) reconciliation_requested: bool,
    pub(super) admission_sweep: Option<VideoAdmissionSweep>,
    pub(super) egress: ChannelEgressView,
}

impl ChannelVideoAllocation {
    pub(super) fn new() -> Self {
        Self {
            layer_switch: HashMap::new(),
            layer_switch_subscribers: HashMap::new(),
            layer_switch_pending: BTreeSet::new(),
            layer_switch_generation: 0,
            auto_layer: HashMap::new(),
            admitted_video: HashMap::new(),
            active_stream_limit_warned: HashSet::new(),
            retained_budget: HashMap::new(),
            retained_budget_expiries: BTreeMap::new(),
            next_retained_budget_expiry_id: 0,
            layer_ceiling: HashMap::new(),
            layer_max_fps: HashMap::new(),
            admission_revision: 0,
            next_admission_attempt_id: 1,
            reconciliation_requested: false,
            admission_sweep: None,
            egress: ChannelEgressView::default(),
        }
    }
}

pub(super) struct ChannelMediaTracking {
    pub(super) layer_rates: BTreeMap<u32, ObservedLayerRate>,
    pub(super) layer_rate_expiry_after: Option<u32>,
    pub(super) expiry_phase: Option<MediaTrackingExpiryPhase>,
    pub(super) next_expiry_scan: Instant,
    pub(super) egress_continuity: EgressContinuities,
    pub(super) layer_frame_boundary: HashMap<u32, FrameBoundary>,
    pub(super) keyframe_pli_last: KeyframePliTracker,
    pub(super) layer_wants: HashMap<PublisherMediaKey, SentLayerWants>,
    pub(super) active_rids: ActiveRidIndex,
    pub(super) mic_sequences: HashMap<u32, MicSequence>,
}

impl ChannelMediaTracking {
    pub(super) fn new(next_expiry_scan: Instant) -> Self {
        Self {
            layer_rates: BTreeMap::new(),
            layer_rate_expiry_after: None,
            expiry_phase: None,
            next_expiry_scan,
            egress_continuity: EgressContinuities::default(),
            layer_frame_boundary: HashMap::new(),
            keyframe_pli_last: KeyframePliTracker::default(),
            layer_wants: HashMap::new(),
            active_rids: ActiveRidIndex::default(),
            mic_sequences: HashMap::new(),
        }
    }
}

pub(super) struct ChannelFanoutCursors {
    explicit: HashMap<PublisherMediaKey, SessionKey>,
    broadcast: HashMap<PublisherMediaKey, u64>,
}

impl ChannelFanoutCursors {
    pub(super) fn new() -> Self {
        Self {
            explicit: HashMap::new(),
            broadcast: HashMap::new(),
        }
    }

    pub(super) fn broadcast_start(&self, key: &PublisherMediaKey) -> Option<u64> {
        self.broadcast.get(key).copied()
    }

    pub(super) fn explicit_start(&self, key: &PublisherMediaKey) -> Option<&SessionKey> {
        self.explicit.get(key)
    }

    pub(super) fn record_broadcast_progress(&mut self, key: PublisherMediaKey, cursor: u64) {
        let _ = self.broadcast.insert(key, cursor);
    }

    pub(super) fn record_explicit_progress(&mut self, key: PublisherMediaKey, cursor: SessionKey) {
        let _ = self.explicit.insert(key, cursor);
    }

    pub(super) fn retain_publisher_sources(
        &mut self,
        publisher: &SessionKey,
        revoked_sources: &[TrackSource],
    ) {
        self.explicit.retain(|key, _| {
            if &key.publisher != publisher {
                return true;
            }
            !revoked_sources.contains(&key.source)
        });
        self.broadcast.retain(|key, _| {
            if &key.publisher != publisher {
                return true;
            }
            !revoked_sources.contains(&key.source)
        });
    }

    pub(super) fn remove(&mut self, key: &PublisherMediaKey) {
        self.explicit.remove(key);
        self.broadcast.remove(key);
    }
}

pub(super) struct ChannelMaintenanceSchedule {
    pub(super) sender_report_sweep: Option<SenderReportSweep>,
    pub(super) receiver_report_sweep: Option<ReceiverReportSweep>,
    pub(super) publisher_feedback_sweep: Option<PublisherFeedbackSweep>,
    pub(super) layer_switch_keyframe_sweep: Option<LayerSwitchKeyframeSweep>,
    pub(super) lane: ChannelPeriodicMaintenanceLane,
    pub(super) report_cycle_pending: bool,
    pub(super) housekeeping_grace_next: bool,
    pub(super) dave_holds_due: Option<Instant>,
}

impl ChannelMaintenanceSchedule {
    pub(super) fn new() -> Self {
        Self {
            sender_report_sweep: None,
            receiver_report_sweep: None,
            publisher_feedback_sweep: None,
            layer_switch_keyframe_sweep: None,
            lane: ChannelPeriodicMaintenanceLane::SenderReports,
            report_cycle_pending: false,
            housekeeping_grace_next: true,
            dave_holds_due: None,
        }
    }
}

pub(super) struct BroadcastMicrophoneBudget {
    reserve_by_publisher: HashMap<SessionKey, PublisherAudioReserve>,
    reserve_bps_total: u64,
    primary_bps_total: u64,
    grace_by_publisher: HashMap<SessionKey, (Instant, u64)>,
    grace_expiries: BTreeMap<(Instant, u64), SessionKey>,
    next_grace_id: u64,
}

impl BroadcastMicrophoneBudget {
    pub(super) fn new() -> Self {
        Self {
            reserve_by_publisher: HashMap::new(),
            reserve_bps_total: 0,
            primary_bps_total: 0,
            grace_by_publisher: HashMap::new(),
            grace_expiries: BTreeMap::new(),
            next_grace_id: 0,
        }
    }

    pub(super) fn totals_bps(&self) -> (u64, u64) {
        (self.reserve_bps_total, self.primary_bps_total)
    }

    pub(super) fn reserve_excluding(
        &self,
        publisher: &SessionKey,
        ceiling_bps: u32,
    ) -> AudioReserve {
        let excluded = self.reserve_by_publisher.get(publisher);
        let excluded_bps = excluded.map_or(0, |reserve| u64::from(reserve.bitrate_bps));
        let excluded_primary_bps = excluded.map_or(0, |reserve| u64::from(reserve.primary_bps));
        let remaining_bps = self
            .reserve_bps_total
            .checked_sub(excluded_bps)
            .expect("broadcast microphone reserve contains excluded publisher contribution");
        let remaining_primary_bps = self
            .primary_bps_total
            .checked_sub(excluded_primary_bps)
            .expect(
                "broadcast microphone primary reserve contains excluded publisher contribution",
            );
        let streams = self.reserve_by_publisher.len() - usize::from(excluded.is_some());
        AudioReserve {
            red_bps: u32::try_from(remaining_bps.min(u64::from(ceiling_bps)))
                .expect("bounded microphone reserve fits u32"),
            primary_bps: u32::try_from(remaining_primary_bps.min(u64::from(ceiling_bps)))
                .expect("bounded microphone primary reserve fits u32"),
            streams: u32::try_from(streams).unwrap_or(u32::MAX),
        }
    }

    pub(super) fn replace_reserve(
        &mut self,
        publisher: &SessionKey,
        next: Option<PublisherAudioReserve>,
    ) {
        let previous = match next {
            Some(reserve) => self.reserve_by_publisher.insert(publisher.clone(), reserve),
            None => self.reserve_by_publisher.remove(publisher),
        };
        self.reserve_bps_total = self
            .reserve_bps_total
            .checked_sub(previous.map_or(0, |reserve| u64::from(reserve.bitrate_bps)))
            .and_then(|total| {
                total.checked_add(next.map_or(0, |reserve| u64::from(reserve.bitrate_bps)))
            })
            .expect("broadcast microphone reserve total remains balanced");
        self.primary_bps_total = self
            .primary_bps_total
            .checked_sub(previous.map_or(0, |reserve| u64::from(reserve.primary_bps)))
            .and_then(|total| {
                total.checked_add(next.map_or(0, |reserve| u64::from(reserve.primary_bps)))
            })
            .expect("broadcast microphone primary reserve total remains balanced");
    }

    pub(super) fn remove_reserve(&mut self, publisher: &SessionKey) {
        self.replace_reserve(publisher, None);
    }

    pub(super) fn contains_reserve(&self, publisher: &SessionKey) -> bool {
        self.reserve_by_publisher.contains_key(publisher)
    }

    pub(super) fn schedule_grace(&mut self, publisher: &SessionKey, expires_at: Instant) {
        self.cancel_grace(publisher);
        self.next_grace_id = self
            .next_grace_id
            .checked_add(1)
            .expect("broadcast microphone grace identifier exhausted");
        let expiry_id = self.next_grace_id;
        assert!(
            self.grace_by_publisher
                .insert(publisher.clone(), (expires_at, expiry_id))
                .is_none()
        );
        assert!(
            self.grace_expiries
                .insert((expires_at, expiry_id), publisher.clone())
                .is_none()
        );
    }

    pub(super) fn ensure_grace(&mut self, publisher: &SessionKey, expires_at: Instant) {
        if self.grace_by_publisher.contains_key(publisher) {
            return;
        }
        self.schedule_grace(publisher, expires_at);
    }

    pub(super) fn cancel_grace(&mut self, publisher: &SessionKey) {
        let Some(expiry) = self.grace_by_publisher.remove(publisher) else {
            return;
        };
        assert!(self.grace_expiries.remove(&expiry).is_some());
    }

    pub(super) fn grace_due(&self, now: Instant) -> bool {
        self.grace_expiries
            .first_key_value()
            .is_some_and(|(&(expires_at, _), _)| now >= expires_at)
    }

    pub(super) fn take_expired_grace(&mut self, now: Instant, limit: usize) -> Vec<SessionKey> {
        assert!(limit > 0);
        let mut expired = Vec::with_capacity(limit);
        while expired.len() < limit {
            let Some((&(expires_at, expiry_id), _)) = self.grace_expiries.first_key_value() else {
                break;
            };
            if now < expires_at {
                break;
            }
            let (_, publisher) = self
                .grace_expiries
                .pop_first()
                .expect("observed microphone grace expiry remains present");
            let current = self.grace_by_publisher.get(&publisher).copied();
            if current != Some((expires_at, expiry_id)) {
                continue;
            }
            self.grace_by_publisher.remove(&publisher);
            expired.push(publisher);
        }
        expired
    }
}
