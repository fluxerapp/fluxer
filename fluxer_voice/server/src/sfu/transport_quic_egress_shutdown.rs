// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::sfu::media_write_epoch::MediaWriteBarrier;
use crate::sfu::metrics::QuicMediaDropReason;
use crate::sfu::session::{SessionKey, TrackSource};

use super::transport_quic_egress::{
    EgressItem, EgressRing, lock_egress_ring, lock_keyframe_assembly, lock_keyframe_writes,
};
use super::transport_quic_egress_admission::QuicEgressSink;
use super::transport_quic_egress_fencing::{release_item_generation, sink_matches_release};
use super::transport_quic_keyframe_assembly::KeyframeSinkRelease;

impl EgressRing {
    fn release_sink(&mut self, publisher: &SessionKey, source: TrackSource) -> (usize, usize) {
        self.sink_generations.advance_sink(publisher, source);
        self.released_video_sinks.note(publisher, source);
        let mut dropped_packets = 0usize;
        let mut dropped_bytes = 0usize;
        let Self {
            realtime,
            recovery,
            media,
            sink_generations,
            ..
        } = self;
        for pending in [realtime, recovery, media] {
            pending.retain(|queued| match &queued.item {
                EgressItem::Media(egress) | EgressItem::Keyframe(egress)
                    if sink_matches_release(
                        &egress.publisher,
                        egress.source,
                        publisher,
                        source,
                    ) =>
                {
                    dropped_packets = dropped_packets
                        .checked_add(1)
                        .expect("bounded released egress packet count fits usize");
                    dropped_bytes = dropped_bytes
                        .checked_add(egress.payload_len())
                        .expect("bounded released egress bytes fit usize");
                    release_item_generation(sink_generations, &queued.item, queued.sink_generation);
                    false
                }
                EgressItem::SinkRtcp(egress)
                    if sink_matches_release(
                        &egress.publisher,
                        egress.source,
                        publisher,
                        source,
                    ) =>
                {
                    dropped_packets = dropped_packets
                        .checked_add(1)
                        .expect("bounded released RTCP packet count fits usize");
                    dropped_bytes = dropped_bytes
                        .checked_add(egress.datagram.len())
                        .expect("bounded released RTCP bytes fit usize");
                    release_item_generation(sink_generations, &queued.item, queued.sink_generation);
                    false
                }
                _ => true,
            });
        }
        (dropped_packets, dropped_bytes)
    }

    fn revoke_receive(&mut self) -> (usize, usize) {
        self.receive_enabled = false;
        self.sink_generations.advance_all();
        self.released_video_sinks.note_all();
        self.drop_queued(|item| !matches!(item, EgressItem::Rtcp(_)))
    }

    fn close(&mut self) -> (usize, usize) {
        self.open = false;
        let (received_packets, received_bytes) = self.revoke_receive();
        self.advance_rtcp_generation();
        let (feedback_packets, feedback_bytes) = self.drop_queued(|_| true);
        (
            received_packets
                .checked_add(feedback_packets)
                .expect("bounded closed egress packet count fits usize"),
            received_bytes
                .checked_add(feedback_bytes)
                .expect("bounded closed egress bytes fit usize"),
        )
    }

    fn drop_queued(&mut self, revoked: impl Fn(&EgressItem) -> bool) -> (usize, usize) {
        let mut dropped_packets = 0usize;
        let mut dropped_bytes = 0usize;
        let Self {
            realtime,
            recovery,
            media,
            sink_generations,
            ..
        } = self;
        for pending in [realtime, recovery, media] {
            pending.retain(|queued| {
                if !revoked(&queued.item) {
                    return true;
                }
                dropped_packets = dropped_packets
                    .checked_add(1)
                    .expect("bounded revoked egress packet count fits usize");
                dropped_bytes = dropped_bytes
                    .checked_add(queued.item.byte_len())
                    .expect("bounded revoked egress bytes fit usize");
                release_item_generation(sink_generations, &queued.item, queued.sink_generation);
                false
            });
        }
        (dropped_packets, dropped_bytes)
    }

    fn revoke_rtcp(&mut self) -> (usize, usize) {
        self.advance_rtcp_generation();
        let mut dropped_packets = 0usize;
        let mut dropped_bytes = 0usize;
        let Self {
            realtime,
            recovery,
            media,
            sink_generations,
            ..
        } = self;
        for pending in [realtime, recovery, media] {
            pending.retain(|queued| {
                if !matches!(&queued.item, EgressItem::Rtcp(_) | EgressItem::SinkRtcp(_)) {
                    return true;
                }
                dropped_packets = dropped_packets
                    .checked_add(1)
                    .expect("bounded revoked RTCP packet count fits usize");
                dropped_bytes = dropped_bytes
                    .checked_add(queued.item.byte_len())
                    .expect("bounded revoked RTCP bytes fit usize");
                release_item_generation(sink_generations, &queued.item, queued.sink_generation);
                false
            });
        }
        (dropped_packets, dropped_bytes)
    }

    fn advance_rtcp_generation(&mut self) {
        self.rtcp_generation = self
            .rtcp_generation
            .checked_add(1)
            .expect("RTCP generation exhausted");
    }

    fn enable_receive(&mut self) {
        self.receive_enabled = true;
    }
}

impl QuicEgressSink {
    pub(super) fn release_sink(&self, publisher: &SessionKey, source: TrackSource) {
        lock_keyframe_writes(&self.keyframe_writes).abort_sink(publisher, source);
        let mut assembly = lock_keyframe_assembly(&self.keyframe_assembly);
        let mut ring = lock_egress_ring(&self.ring);
        let (queued_packets, queued_bytes) = ring.release_sink(publisher, source);
        let (assembling_packets, assembling_bytes) = assembly.release_sink(
            KeyframeSinkRelease::new(&mut ring.sink_generations, publisher, source),
        );
        drop(ring);
        let dropped_packets = queued_packets
            .checked_add(assembling_packets)
            .expect("bounded released egress packet count fits usize");
        let dropped_bytes = queued_bytes
            .checked_add(assembling_bytes)
            .expect("bounded released egress bytes fit usize");
        if dropped_packets > 0 {
            self.metrics.record_media_drop_batch(
                QuicMediaDropReason::SinkReleased,
                dropped_packets,
                dropped_bytes,
            );
        }
    }

    pub(super) fn revoke_receive(&self) -> Option<MediaWriteBarrier> {
        self.revoke_with(EgressRing::revoke_receive)
    }

    pub(super) fn close(&self) -> Option<MediaWriteBarrier> {
        self.revoke_with(EgressRing::close)
    }

    fn revoke_with(
        &self,
        revoke: fn(&mut EgressRing) -> (usize, usize),
    ) -> Option<MediaWriteBarrier> {
        lock_keyframe_writes(&self.keyframe_writes).abort_all();
        let mut assembly = lock_keyframe_assembly(&self.keyframe_assembly);
        let mut ring = lock_egress_ring(&self.ring);
        let barrier = self.receive_epoch.advance();
        let (queued_packets, queued_bytes) = revoke(&mut ring);
        let (assembling_packets, assembling_bytes) = assembly.clear(&mut ring.sink_generations);
        drop(ring);
        let dropped_packets = queued_packets
            .checked_add(assembling_packets)
            .expect("bounded revoked egress packet count fits usize");
        let dropped_bytes = queued_bytes
            .checked_add(assembling_bytes)
            .expect("bounded revoked egress bytes fit usize");
        if dropped_packets > 0 {
            self.metrics.record_media_drop_batch(
                QuicMediaDropReason::SessionRevoked,
                dropped_packets,
                dropped_bytes,
            );
        }
        barrier
    }

    pub(super) fn revoke_rtcp(&self) -> Option<MediaWriteBarrier> {
        let mut ring = lock_egress_ring(&self.ring);
        let barrier = self.rtcp_epoch.advance();
        let (dropped_packets, dropped_bytes) = ring.revoke_rtcp();
        drop(ring);
        if dropped_packets > 0 {
            self.metrics.record_media_drop_batch(
                QuicMediaDropReason::RtcpRevoked,
                dropped_packets,
                dropped_bytes,
            );
        }
        barrier
    }

    pub(super) fn enable_receive(&self) {
        lock_egress_ring(&self.ring).enable_receive();
    }
}
