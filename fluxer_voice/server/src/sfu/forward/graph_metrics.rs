// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

impl ChannelGraph {
    pub fn emit_control_event(&mut self, event: Outbound) {
        self.events.emit(event);
    }

    pub(super) fn parse_event_ids(
        &mut self,
        channel_key: &str,
        user_id: &str,
    ) -> Option<(u64, u64)> {
        let Ok(channel_id) = channel_key.parse() else {
            self.events.record_drop();
            return None;
        };
        let Ok(user_id) = user_id.parse() else {
            self.events.record_drop();
            return None;
        };
        Some((channel_id, user_id))
    }

    pub(super) fn emit_ingress_abuse(
        &mut self,
        channel_key: &str,
        publisher: &SessionKey,
        generation: u64,
        cause: IngressAbuseCause,
    ) {
        let Some((channel_id, user_id)) = self.parse_event_ids(channel_key, &publisher.user_id)
        else {
            return;
        };
        self.events.emit_lifecycle(Outbound::IngressAbuse {
            channel_id,
            user_id,
            session_id: publisher.session_id.to_string(),
            generation,
            cause,
        });
    }

    pub(super) fn emit_media_disconnected(
        &mut self,
        channel_key: &str,
        session: &SessionKey,
        generation: u64,
    ) {
        let Some((channel_id, user_id)) = self.parse_event_ids(channel_key, &session.user_id)
        else {
            return;
        };
        self.events.emit_lifecycle(Outbound::MediaDisconnected {
            channel_id,
            user_id,
            session_id: session.session_id.to_string(),
            generation,
        });
    }

    pub fn local_metrics_snapshot(&mut self) -> WorkerMetrics {
        let (channels, sessions, queue_depth) = self.local_occupancy();
        self.metrics.local_snapshot(channels, sessions, queue_depth)
    }

    pub(super) fn retire_metrics(&mut self) {
        let (channels, sessions, queue_depth) = self.local_occupancy();
        let _ = self.metrics.local_snapshot(channels, sessions, queue_depth);
        self.metrics.retire();
    }

    pub fn ingress_dropped_packets(&self) -> u64 {
        self.metrics.ingress_dropped_packets()
    }

    pub(super) fn local_occupancy(&self) -> (u32, u32, u64) {
        let channels =
            u32::try_from(self.channels.len()).expect("local channel count fits u32 metrics");
        let session_count = self
            .channels
            .values()
            .map(|channel| channel.sessions.session_count())
            .try_fold(0usize, |total, count| total.checked_add(count))
            .expect("local session count fits usize");
        let sessions = u32::try_from(session_count).expect("local session count fits u32 metrics");
        let queue_depth = self.quic_egress_queue_depth();
        (channels, sessions, queue_depth)
    }

    pub(super) fn quic_egress_queue_depth(&self) -> u64 {
        self.channels
            .values()
            .flat_map(|channel| {
                channel
                    .sinks
                    .connected_media
                    .connected_handles()
                    .filter_map(|handle| channel.sessions.get_handle(handle))
            })
            .filter_map(|session| session.quic.as_ref())
            .map(|handle| handle.media_queue_depth() as u64)
            .sum()
    }

    pub fn record_rtcp_feedback(&mut self, relay: &RtcpRelayRef<'_>) {
        self.metrics.record_rtcp_feedback(relay);
    }

    pub fn record_rtcp_feedback_drop(&mut self) {
        self.metrics.record_rtcp_feedback_drop();
    }

    pub fn record_unknown_ingress_drop(&mut self, bytes: u64) {
        self.metrics
            .record_ingress_drop(IngressDropReason::Untrusted, bytes);
    }
}
