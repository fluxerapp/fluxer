// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Instant;

use crate::sfu::session::{SessionKey, TrackSource};

use super::transport_quic_egress::{
    EgressItem, EgressRing, QueuedEgress, egress_lane, egress_lane_capacity, lock_egress_ring,
};
use super::transport_quic_egress_generation::{SinkGeneration, SinkGenerations};

impl EgressRing {
    pub(super) fn queued_is_current(&self, queued: &QueuedEgress) -> bool {
        self.admits(&queued.item) && self.queued_generation_is_current(queued)
    }

    pub(super) fn has_front_capacity_for(&self, queued: &QueuedEgress) -> bool {
        let lane = egress_lane(&queued.item);
        self.lane(lane).len() < egress_lane_capacity(lane)
    }
    pub(super) fn acquire_item_generation(&mut self, item: &EgressItem) -> Option<SinkGeneration> {
        match item {
            EgressItem::Media(egress) | EgressItem::Keyframe(egress) => Some(
                self.sink_generations
                    .acquire(&egress.publisher, egress.source),
            ),
            EgressItem::SinkRtcp(egress) => Some(
                self.sink_generations
                    .acquire(&egress.publisher, egress.source),
            ),
            EgressItem::Rtcp(_) => None,
        }
    }

    pub(super) fn queued_generation_is_current(&self, queued: &QueuedEgress) -> bool {
        if !queued.item.publisher_epoch_is_current() {
            return false;
        }
        match (&queued.item, queued.sink_generation, queued.rtcp_generation) {
            (EgressItem::Media(_) | EgressItem::Keyframe(_), Some(generation), None) => {
                self.sink_generations.is_current(generation)
            }
            (EgressItem::Rtcp(_), None, Some(generation)) => generation == self.rtcp_generation,
            (EgressItem::SinkRtcp(_), Some(sink_generation), Some(rtcp_generation)) => {
                if !self.sink_generations.is_current(sink_generation) {
                    return false;
                }
                rtcp_generation == self.rtcp_generation
            }
            _ => panic!("egress sink generation presence matches item kind"),
        }
    }

    pub(super) fn sink_generation_is_sendable(
        &self,
        sink_generation: Option<SinkGeneration>,
    ) -> bool {
        if !self.receive_enabled {
            return false;
        }
        let Some(generation) = sink_generation else {
            return true;
        };
        self.sink_generations.is_current(generation)
    }

    pub(super) fn rtcp_generation_is_sendable(&self, generation: u64) -> bool {
        self.open && generation == self.rtcp_generation
    }

    pub(super) fn release_queued_generation(&mut self, queued: &QueuedEgress) {
        release_item_generation(
            &mut self.sink_generations,
            &queued.item,
            queued.sink_generation,
        );
    }
}

pub(super) fn sink_matches_release(
    candidate_publisher: &SessionKey,
    candidate_source: TrackSource,
    released_publisher: &SessionKey,
    released_source: TrackSource,
) -> bool {
    if candidate_publisher != released_publisher {
        return false;
    }
    if candidate_source == released_source {
        return true;
    }
    if !released_source.is_video() {
        return false;
    }
    candidate_source == TrackSource::Rtx
}

pub(super) fn release_item_generation(
    generations: &mut SinkGenerations,
    item: &EgressItem,
    sink_generation: Option<SinkGeneration>,
) {
    match (item, sink_generation) {
        (EgressItem::Media(egress) | EgressItem::Keyframe(egress), Some(generation)) => {
            generations.release(&egress.publisher, egress.source, generation);
        }
        (EgressItem::SinkRtcp(egress), Some(generation)) => {
            generations.release(&egress.publisher, egress.source, generation);
        }
        (EgressItem::Rtcp(_), None) => {}
        _ => panic!("egress sink generation presence matches item kind"),
    }
}
pub(super) fn discard_expired_queued_egress(
    ring: &std::sync::Mutex<EgressRing>,
    queued: &QueuedEgress,
    now: Instant,
) {
    let mut ring = lock_egress_ring(ring);
    if ring.queued_is_current(queued) {
        queued.item.record_downlink_loss(now);
    }
    ring.release_queued_generation(queued);
}

pub(super) fn release_sink_generation(
    ring: &std::sync::Mutex<EgressRing>,
    publisher: &SessionKey,
    source: TrackSource,
    sink_generation: SinkGeneration,
) {
    lock_egress_ring(ring)
        .sink_generations
        .release(publisher, source, sink_generation);
}
