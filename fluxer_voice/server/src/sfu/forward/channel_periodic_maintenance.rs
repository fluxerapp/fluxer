// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

const CHANNEL_PERIODIC_MAINTENANCE_LANE_COUNT: usize = 6;

#[derive(Clone, Copy)]
pub(super) enum ChannelPeriodicMaintenanceLane {
    SenderReports,
    ReceiverReports,
    RetainedVideoBudgets,
    VideoAdmission,
    LayerSwitchKeyframes,
    Housekeeping,
}

impl ChannelPeriodicMaintenanceLane {
    fn next(self) -> Self {
        match self {
            Self::SenderReports => Self::ReceiverReports,
            Self::ReceiverReports => Self::RetainedVideoBudgets,
            Self::RetainedVideoBudgets => Self::VideoAdmission,
            Self::VideoAdmission => Self::LayerSwitchKeyframes,
            Self::LayerSwitchKeyframes => Self::Housekeeping,
            Self::Housekeeping => Self::SenderReports,
        }
    }
}

impl Channel {
    pub(super) fn start_periodic_report_cycle(&mut self, now: Instant) {
        assert!(!self.maintenance.report_cycle_pending);
        self.expire_dave_seal_holds(now);
        self.expire_unapplied_takeovers(now);
        self.size_packet_history();
        self.expire_publisher_sink_stream(now);
        self.start_stale_media_tracking_expiry(now);
        self.start_sender_report_sweep();
        self.start_receiver_report_sweep();
        self.request_video_admission_reconciliation();
        self.start_layer_switch_keyframe_sweep();
        self.maintenance.report_cycle_pending = true;
    }

    pub(super) fn size_packet_history(&mut self) {
        let Self {
            sessions, feedback, ..
        } = self;
        feedback
            .history
            .begin_sizing(|key| sessions.get(key).is_some());
        let mut layers = Vec::new();
        for session in sessions.iter_sessions() {
            layers.clear();
            for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
                if session.can_publish(source) {
                    layers.extend(
                        session
                            .all_video_layers(source)
                            .map(|layer| (layer.ssrc, layer.max_bitrate_bps)),
                    );
                }
            }
            feedback.history.reserve(&session.key, &layers);
        }
    }

    pub(super) fn advance_periodic_maintenance(
        &mut self,
        now: Instant,
        ntp_time: u64,
        limit: usize,
    ) -> Vec<SessionKey> {
        assert!(limit > 0);
        let mut examined = 0usize;
        let mut idle_lanes = 0usize;
        let mut changed_publishers = Vec::new();
        while examined < limit && idle_lanes < CHANNEL_PERIODIC_MAINTENANCE_LANE_COUNT {
            let lane = self.maintenance.lane;
            self.maintenance.lane = lane.next();
            let remaining = limit - examined;
            let lane_work = match lane {
                ChannelPeriodicMaintenanceLane::SenderReports => {
                    self.advance_sender_report_sweep(now, ntp_time, remaining)
                }
                ChannelPeriodicMaintenanceLane::ReceiverReports => {
                    self.advance_receiver_report_sweep(now, remaining)
                }
                ChannelPeriodicMaintenanceLane::RetainedVideoBudgets => {
                    self.advance_expired_retained_video_budgets(now, remaining)
                }
                ChannelPeriodicMaintenanceLane::VideoAdmission => {
                    let advance = self.advance_video_admission_reconciliation(now, remaining);
                    changed_publishers.extend(advance.changed_publishers);
                    advance.examined
                }
                ChannelPeriodicMaintenanceLane::LayerSwitchKeyframes => {
                    self.advance_layer_switch_keyframe_sweep(now, remaining)
                }
                ChannelPeriodicMaintenanceLane::Housekeeping => {
                    self.advance_housekeeping(now, remaining)
                }
            };
            assert!(lane_work <= remaining);
            if lane_work == 0 {
                idle_lanes += 1;
            } else {
                examined += lane_work;
                idle_lanes = 0;
            }
        }
        changed_publishers.sort();
        changed_publishers.dedup();
        changed_publishers
    }

    pub(super) fn periodic_maintenance_work_pending(&self, now: Instant) -> bool {
        self.maintenance.sender_report_sweep.is_some()
            || self.maintenance.receiver_report_sweep.is_some()
            || self.expired_retained_video_budget_pending(now)
            || self.video_admission_reconciliation_pending()
            || self.maintenance.layer_switch_keyframe_sweep.is_some()
            || self.housekeeping_work_pending(now)
    }

    pub(super) fn complete_periodic_report_cycle_if_idle(&mut self, now: Instant) -> bool {
        if !self.maintenance.report_cycle_pending || self.periodic_maintenance_work_pending(now) {
            return false;
        }
        self.maintenance.report_cycle_pending = false;
        true
    }
}
