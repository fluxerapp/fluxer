// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(super) struct ChannelPeriodicMaintenanceRegistration {
    channel: Arc<str>,
    registration_id: u64,
}

pub(super) struct ChannelPeriodicMaintenanceOwner {
    registrations: HashMap<Arc<str>, u64>,
    ready: VecDeque<ChannelPeriodicMaintenanceRegistration>,
    ready_pending: HashSet<ChannelPeriodicMaintenanceRegistration>,
    deadlines: BTreeMap<(Instant, u64), ChannelPeriodicMaintenanceRegistration>,
    deadline_by_registration: HashMap<ChannelPeriodicMaintenanceRegistration, (Instant, u64)>,
    next_registration_id: u64,
    next_deadline_id: u64,
}

impl ChannelPeriodicMaintenanceOwner {
    pub(super) fn new() -> Self {
        Self {
            registrations: HashMap::new(),
            ready: VecDeque::new(),
            ready_pending: HashSet::new(),
            deadlines: BTreeMap::new(),
            deadline_by_registration: HashMap::new(),
            next_registration_id: 0,
            next_deadline_id: 0,
        }
    }

    pub(super) fn register_channel(&mut self, channel: Arc<str>, due_at: Instant) {
        self.next_registration_id = self
            .next_registration_id
            .checked_add(1)
            .expect("channel periodic maintenance registration identifier exhausted");
        let registration = ChannelPeriodicMaintenanceRegistration {
            channel: Arc::clone(&channel),
            registration_id: self.next_registration_id,
        };
        assert!(
            self.registrations
                .insert(channel, registration.registration_id)
                .is_none()
        );
        self.schedule_deadline(registration, due_at);
    }

    pub(super) fn unregister_channel(&mut self, channel: &str) {
        let registration_id = self
            .registrations
            .remove(channel)
            .expect("registered channel periodic maintenance owner must exist");
        let registration = ChannelPeriodicMaintenanceRegistration {
            channel: Arc::from(channel),
            registration_id,
        };
        self.ready_pending.remove(&registration);
        let Some(deadline) = self.deadline_by_registration.remove(&registration) else {
            return;
        };
        assert!(self.deadlines.remove(&deadline).is_some());
    }

    pub(super) fn pop_due(
        &mut self,
        now: Instant,
    ) -> Option<ChannelPeriodicMaintenanceRegistration> {
        let (&(due_at, deadline_id), registration) = self.deadlines.first_key_value()?;
        if now < due_at {
            return None;
        }
        let registration = registration.clone();
        let (_, removed) = self
            .deadlines
            .pop_first()
            .expect("observed channel periodic maintenance deadline remains present");
        assert_eq!(removed, registration);
        assert_eq!(
            self.deadline_by_registration.remove(&registration),
            Some((due_at, deadline_id))
        );
        Some(registration)
    }

    pub(super) fn make_channel_ready(&mut self, channel: &str) -> bool {
        let Some(registration_id) = self.registrations.get(channel).copied() else {
            return false;
        };
        self.make_ready(ChannelPeriodicMaintenanceRegistration {
            channel: Arc::from(channel),
            registration_id,
        })
    }

    pub(super) fn make_ready(
        &mut self,
        registration: ChannelPeriodicMaintenanceRegistration,
    ) -> bool {
        if !self.registration_is_current(&registration)
            || !self.ready_pending.insert(registration.clone())
        {
            return false;
        }
        self.ready.push_back(registration);
        true
    }

    pub(super) fn pop_ready(&mut self) -> Option<(ChannelPeriodicMaintenanceRegistration, bool)> {
        let registration = self.ready.pop_front()?;
        let was_pending = self.ready_pending.remove(&registration);
        Some((registration, was_pending))
    }

    pub(super) fn requeue(&mut self, registration: ChannelPeriodicMaintenanceRegistration) {
        assert!(self.registration_is_current(&registration));
        assert!(self.ready_pending.insert(registration.clone()));
        self.ready.push_back(registration);
    }

    pub(super) fn schedule_next_deadline(
        &mut self,
        registration: ChannelPeriodicMaintenanceRegistration,
        due_at: Instant,
    ) {
        assert!(self.registration_is_current(&registration));
        self.schedule_deadline(registration, due_at);
    }

    pub(super) fn registration_is_current(
        &self,
        registration: &ChannelPeriodicMaintenanceRegistration,
    ) -> bool {
        self.registrations
            .get(&registration.channel)
            .is_some_and(|registration_id| *registration_id == registration.registration_id)
    }

    fn schedule_deadline(
        &mut self,
        registration: ChannelPeriodicMaintenanceRegistration,
        due_at: Instant,
    ) {
        assert!(!self.deadline_by_registration.contains_key(&registration));
        self.next_deadline_id = self
            .next_deadline_id
            .checked_add(1)
            .expect("channel periodic maintenance deadline identifier exhausted");
        let deadline = (due_at, self.next_deadline_id);
        assert!(
            self.deadlines
                .insert(deadline, registration.clone())
                .is_none()
        );
        assert!(
            self.deadline_by_registration
                .insert(registration, deadline)
                .is_none()
        );
    }
}

impl ChannelGraph {
    pub(super) fn schedule_periodic_channel_work(&mut self, channel: &str) {
        let now = crate::clock::now();
        let pending = self
            .channels
            .get(channel)
            .is_some_and(|entry| entry.periodic_maintenance_work_pending(now));
        if pending {
            self.periodic_maintenance.make_channel_ready(channel);
        }
    }

    fn activate_due_periodic_channel(&mut self, now: Instant) -> bool {
        let Some(registration) = self.periodic_maintenance.pop_due(now) else {
            return false;
        };
        assert!(
            self.periodic_maintenance
                .registration_is_current(&registration)
        );
        let channel = self
            .channels
            .get_mut(&registration.channel)
            .expect("registered periodic maintenance channel must exist");
        channel.reapply_source_qos(now);
        channel.sync_live_screens(now);
        let report = channel.qos_egress_report(now);
        channel.video.egress = self.egress.report_room(&registration.channel, report);
        channel.start_periodic_report_cycle(now);
        let channel_key = Arc::clone(&registration.channel);
        self.periodic_maintenance.make_ready(registration);
        self.schedule_publisher_sink_maintenance(&channel_key);
        true
    }

    fn advance_ready_periodic_channel(&mut self, now: Instant, ntp_time: u64) -> bool {
        let Some((registration, was_pending)) = self.periodic_maintenance.pop_ready() else {
            return false;
        };
        if !was_pending {
            return true;
        }
        assert!(
            self.periodic_maintenance
                .registration_is_current(&registration)
        );
        let changed_publishers =
            self.advance_registered_periodic_channel(&registration, now, ntp_time);
        for publisher in changed_publishers {
            self.refresh_publisher_layer_wants(&registration.channel, &publisher);
        }
        true
    }

    fn advance_registered_periodic_channel(
        &mut self,
        registration: &ChannelPeriodicMaintenanceRegistration,
        now: Instant,
        ntp_time: u64,
    ) -> Vec<SessionKey> {
        let channel = self
            .channels
            .get_mut(&registration.channel)
            .expect("ready periodic maintenance channel must exist");
        let changed_publishers = channel.advance_periodic_maintenance(now, ntp_time, 1);
        let pending = channel.periodic_maintenance_work_pending(now);
        let report_cycle_complete = channel.complete_periodic_report_cycle_if_idle(now);
        if pending {
            self.periodic_maintenance.requeue(registration.clone());
        }
        if report_cycle_complete {
            self.periodic_maintenance
                .schedule_next_deadline(registration.clone(), now + SENDER_REPORT_INTERVAL);
        }
        self.flush_media_sink_states(&registration.channel);
        changed_publishers
    }

    pub fn tick_sender_reports(&mut self, now: Instant, work_limit: usize) {
        assert!(work_limit > 0);
        assert!(work_limit <= CHANNEL_GRAPH_PERIODIC_WORK_MAX);
        self.purge_expired_connect_tokens(now);
        self.advance_publisher_sink_maintenance();
        let ntp_time = ntp_now();
        for _ in 0..work_limit {
            let activated = self.activate_due_periodic_channel(now);
            let advanced = self.advance_ready_periodic_channel(now, ntp_time);
            if !activated && !advanced {
                break;
            }
        }
    }
}
