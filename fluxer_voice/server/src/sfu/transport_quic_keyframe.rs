// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::sfu::metrics::QuicMediaDropReason;

use super::QuicEgress;
use super::transport_quic_egress::{lock_egress_ring, lock_keyframe_assembly};
use super::transport_quic_egress_fencing::release_sink_generation;
use super::transport_quic_egress_generation::SinkGeneration;
use super::transport_quic_framing::egress_rtp_header;
use super::transport_quic_keyframe_assembly::KeyframeAssemblyFragment;
use super::transport_quic_session::QuicSession;

impl QuicSession {
    pub(super) fn assemble_keyframe(
        &mut self,
        egress: QuicEgress,
        sink_generation: SinkGeneration,
    ) {
        let payload_len = egress.payload_len();
        assert!(egress.transport_cc.is_none());
        let Some(header) = egress_rtp_header(&egress, None) else {
            self.metrics
                .record_media_drop(QuicMediaDropReason::EncodeFailed, payload_len);
            release_sink_generation(
                &self.media_ring,
                &egress.publisher,
                egress.source,
                sink_generation,
            );
            return;
        };
        let ssrc = egress.egress_ssrc;
        let group_id = egress.timestamp;
        let receive_epoch = self.receive_epoch.snapshot();
        let outcome = {
            lock_keyframe_assembly(&self.keyframe_assembly).push(
                &self.media_ring,
                KeyframeAssemblyFragment {
                    publisher: &egress.publisher,
                    publisher_epoch: &egress.publisher_epoch,
                    sink_media_epoch: &egress.sink_media_epoch,
                    receive_epoch: &receive_epoch,
                    source: egress.source,
                    ssrc,
                    group_id,
                    payload_type: egress.payload_type,
                    sequence: egress.sequence,
                    sink_generation,
                    header,
                    payload: egress.payload,
                    marker: egress.marker,
                    frame_start: egress.keyframe_start,
                    pacing_bps: egress.pacing_bps,
                    keyframe_bps: egress.keyframe_bps,
                    keyframe_admission: egress.keyframe_admission,
                },
            )
        };
        for (reason, packets, bytes) in outcome.media_drops() {
            self.metrics.record_media_drop_batch(reason, packets, bytes);
        }
        for (reason, events) in outcome.overloads() {
            self.metrics.record_keyframe_overloads(reason, events);
        }
        for (reason, events) in outcome.stream_drops() {
            self.metrics.record_keyframe_stream_drops(reason, events);
        }
        if outcome.close_for_overload {
            self.connection.close(
                fluxer_voice_protocol::quic::protocol::MEDIA_OVERLOAD_CLOSE_CODE,
                fluxer_voice_protocol::quic::protocol::MEDIA_OVERLOAD_REASON,
            );
            return;
        }
        if let Some(accumulator) = outcome.ready {
            self.flush_keyframe(ssrc, accumulator);
        }
    }

    pub(super) fn expire_keyframe_assembly(&mut self, now: std::time::Instant) {
        let outcome = {
            let mut assembly = lock_keyframe_assembly(&self.keyframe_assembly);
            let mut ring = lock_egress_ring(&self.media_ring);
            assembly.expire(now, &mut ring.sink_generations)
        };
        assert!(outcome.ready.is_none());
        for (reason, packets, bytes) in outcome.media_drops() {
            self.metrics.record_media_drop_batch(reason, packets, bytes);
        }
        for (reason, events) in outcome.stream_drops() {
            self.metrics.record_keyframe_stream_drops(reason, events);
        }
        if outcome.close_for_overload {
            self.connection.close(
                fluxer_voice_protocol::quic::protocol::MEDIA_OVERLOAD_CLOSE_CODE,
                fluxer_voice_protocol::quic::protocol::MEDIA_OVERLOAD_REASON,
            );
        }
    }
}
