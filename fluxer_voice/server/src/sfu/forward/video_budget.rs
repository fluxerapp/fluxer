// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cmp::Ordering;
use std::sync::Arc;
use std::time::Instant;

use crate::sfu::qos::QosClass;
use crate::sfu::session::{SessionKey, TrackSource};

pub(super) const SCREEN_VIDEO_WEIGHT: u32 = 2;

pub(super) const CAMERA_VIDEO_WEIGHT: u32 = 1;

const _: () = assert!(SCREEN_VIDEO_WEIGHT > CAMERA_VIDEO_WEIGHT);

pub(super) struct VideoDemand {
    pub(super) publisher: SessionKey,
    pub(super) source: TrackSource,
    pub(super) weight: u32,
}

impl VideoDemand {
    pub(super) fn new(publisher: SessionKey, source: TrackSource) -> Self {
        let weight = if source == TrackSource::ScreenVideo {
            SCREEN_VIDEO_WEIGHT
        } else {
            CAMERA_VIDEO_WEIGHT
        };
        Self {
            publisher,
            source,
            weight,
        }
    }
}

pub(super) struct VideoAllocationPlan {
    pub(super) demand: VideoDemand,
    pub(super) minimum_bps: Option<u32>,
    pub(super) probe_bps: Option<u32>,
    pub(super) minimum_measured: bool,
    pub(super) temporal_minimum_bps: Option<u32>,
    pub(super) allocation_bps: u32,
    pub(super) previous_rank: Option<usize>,
    pub(super) was_ready: bool,
    pub(super) required_rid: Option<Arc<str>>,
    pub(super) last_keyframe_request: Option<Instant>,
    pub(super) single_layer: bool,
    pub(super) observed_bps: Option<u32>,
    pub(super) over_budget_since: Option<Instant>,
    pub(super) temporal_floor: bool,
    pub(super) unfunded_budget_bps: u32,
    pub(super) want_quality: u8,
    pub(super) publisher_class: QosClass,
    pub(super) paused_for_budget: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Incumbency {
    New,
    TemporalFloor,
    Running,
}

impl VideoAllocationPlan {
    fn cost_band(&self) -> u32 {
        const SIGNIFICANT_BITS: u32 = 3;
        self.minimum_bps.map_or(u32::MAX, |bps| {
            let shift = (u32::BITS - bps.leading_zeros()).saturating_sub(SIGNIFICANT_BITS);
            (bps >> shift) << shift
        })
    }

    pub(super) fn incumbency(&self) -> Incumbency {
        if self.previous_rank.is_none() {
            Incumbency::New
        } else if self.temporal_floor {
            Incumbency::TemporalFloor
        } else {
            Incumbency::Running
        }
    }
}

pub(super) struct RetainedVideoBudget {
    pub(super) bitrate_bps: u32,
    pub(super) basis: RetainedBudgetBasis,
    pub(super) expires_at: Instant,
    pub(super) expiry_id: u64,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum RetainedBudgetBasis {
    Estimate,
    Takeover,
}

pub(super) fn video_allocation_priority(
    left: &VideoAllocationPlan,
    right: &VideoAllocationPlan,
) -> Ordering {
    right
        .demand
        .weight
        .cmp(&left.demand.weight)
        .then_with(|| right.incumbency().cmp(&left.incumbency()))
        .then_with(|| left.cost_band().cmp(&right.cost_band()))
        .then_with(|| left.previous_rank.cmp(&right.previous_rank))
        .then_with(|| {
            left.demand
                .publisher
                .user_id
                .as_ref()
                .cmp(right.demand.publisher.user_id.as_ref())
        })
        .then_with(|| {
            left.demand
                .publisher
                .session_id
                .as_ref()
                .cmp(right.demand.publisher.session_id.as_ref())
        })
}
