// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::LINK_EGRESS_SHARE_PERCENT;
use fluxer_voice_protocol::rtp::congestion::{BITRATE_BPS_FLOOR, CongestionEstimator};
use fluxer_voice_protocol::rtp::pacer::LeakyBucketPacer;
use fluxer_voice_protocol::time::Micros;

use crate::sfu::qos::QosClass;

const LINK_START_BPS: u32 = 2_000_000;

pub const LINK_EGRESS_RATE_STALE: Duration = Duration::from_secs(2);

pub const fn link_share_bps(node_egress_budget_bps: u64) -> u64 {
    node_egress_budget_bps.saturating_mul(LINK_EGRESS_SHARE_PERCENT as u64) / 100
}

pub fn link_ceiling_bps(node_egress_budget_bps: u64) -> u32 {
    u32::try_from(link_share_bps(node_egress_budget_bps))
        .unwrap_or(u32::MAX)
        .max(BITRATE_BPS_FLOOR)
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct LinkLoad {
    pub node_bps: u64,
    pub room_bps: u64,
    pub room_links: usize,
}

impl LinkLoad {
    pub fn added_link_bps(&self) -> u64 {
        if self.room_links == 0 {
            0
        } else {
            self.room_bps / self.room_links as u64
        }
    }

    pub fn admits_link(&self, node_egress_budget_bps: u64) -> bool {
        let share = link_share_bps(node_egress_budget_bps);
        self.node_bps < share && self.node_bps.saturating_add(self.added_link_bps()) <= share
    }
}

#[derive(Clone, Copy, Debug)]
struct LinkRate {
    bps: u64,
    at: Instant,
}

#[derive(Debug, Default)]
pub struct LinkEgressMeter {
    rates: parking_lot::Mutex<HashMap<(String, Arc<str>), LinkRate>>,
}

impl LinkEgressMeter {
    pub fn report(&self, room: &str, peer: &Arc<str>, bps: u64, now: Instant) {
        self.rates.lock().insert(
            (room.to_owned(), Arc::clone(peer)),
            LinkRate { bps, at: now },
        );
    }

    pub fn forget(&self, room: &str, peer: &Arc<str>) {
        self.rates
            .lock()
            .remove(&(room.to_owned(), Arc::clone(peer)));
    }

    pub fn load(&self, room: &str, now: Instant) -> LinkLoad {
        let mut load = LinkLoad::default();
        for ((rated, _), rate) in self.rates.lock().iter() {
            let bps = if now.saturating_duration_since(rate.at) > LINK_EGRESS_RATE_STALE {
                0
            } else {
                rate.bps
            };
            load.node_bps = load.node_bps.saturating_add(bps);
            if rated == room {
                load.room_bps = load.room_bps.saturating_add(bps);
                load.room_links += 1;
            }
        }
        load
    }
}

pub struct LinkCongestion {
    estimator: CongestionEstimator,
    pacer: LeakyBucketPacer,
    origin: Instant,
}

impl std::fmt::Debug for LinkCongestion {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkCongestion")
            .field("target_bps", &self.estimator.target_bps())
            .finish_non_exhaustive()
    }
}

impl LinkCongestion {
    pub fn new(node_egress_budget_bps: u64, now: Instant) -> Self {
        let ceiling = link_ceiling_bps(node_egress_budget_bps);
        let estimator = CongestionEstimator::new(LINK_START_BPS, BITRATE_BPS_FLOOR, ceiling)
            .expect("the link ceiling is at or above the floor");
        let pacer = LeakyBucketPacer::new(estimator.target_bps());
        Self {
            estimator,
            pacer,
            origin: now,
        }
    }

    fn micros(&self, now: Instant) -> Micros {
        Micros(
            u64::try_from(now.saturating_duration_since(self.origin).as_micros())
                .unwrap_or(u64::MAX),
        )
    }

    pub fn target_bps(&self) -> u32 {
        self.estimator.target_bps()
    }

    pub fn observe_loss(&mut self, fraction_lost: u8) {
        self.estimator.observe_loss_fraction(fraction_lost);
        self.pacer.set_pacing_rate(self.estimator.target_bps());
    }

    pub fn observe_receiver_estimate(&mut self, bitrate_bps: u32) {
        self.estimator
            .observe_receiver_estimate_bitrate(bitrate_bps);
        self.pacer.set_pacing_rate(self.estimator.target_bps());
    }

    pub fn observe_throughput(&mut self, bitrate_bps: u32) {
        self.estimator.observe_measured_throughput(bitrate_bps);
        self.pacer.set_pacing_rate(self.estimator.target_bps());
    }

    pub fn set_demand(&mut self, demand_bps: u32) {
        self.estimator
            .set_demand_ceiling_bps(demand_bps.max(BITRATE_BPS_FLOOR));
        self.pacer.set_pacing_rate(self.estimator.target_bps());
    }

    pub fn try_send(&mut self, packet_len: usize, now: Instant) -> bool {
        let micros = self.micros(now);
        self.pacer.handle_timeout(micros);
        if !self.pacer.can_send() {
            return false;
        }
        self.pacer.register_send(packet_len);
        true
    }
}

#[derive(Debug, Default)]
pub struct LinkSubscriptionClass {
    remote: BTreeMap<String, QosClass>,
}

impl LinkSubscriptionClass {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn set(&mut self, subscriber: &str, class: QosClass) {
        self.remote.insert(subscriber.to_owned(), class);
    }

    pub fn remove(&mut self, subscriber: &str) {
        self.remote.remove(subscriber);
    }

    pub fn class(&self) -> QosClass {
        self.remote.values().copied().max().unwrap_or_default()
    }
}

pub fn shed_floor(lowest_wanted_quality: Option<u8>, asked_lower: bool) -> Option<u8> {
    if asked_lower {
        return None;
    }
    lowest_wanted_quality
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct BudgetShare {
    pub node: Arc<str>,
    pub egress_budget_bps: u64,
}

pub fn room_budget_shares(
    egress_budget_bps: u64,
    subscribers: &BTreeMap<Arc<str>, u32>,
) -> Vec<BudgetShare> {
    let total: u64 = subscribers.values().map(|count| u64::from(*count)).sum();
    if total == 0 {
        return subscribers
            .keys()
            .map(|node| BudgetShare {
                node: Arc::clone(node),
                egress_budget_bps: 0,
            })
            .collect();
    }
    let mut shares: Vec<BudgetShare> = subscribers
        .iter()
        .map(|(node, count)| BudgetShare {
            node: Arc::clone(node),
            egress_budget_bps: u64::try_from(
                u128::from(egress_budget_bps) * u128::from(*count) / u128::from(total),
            )
            .expect("a share is at most the budget"),
        })
        .collect();
    let assigned: u64 = shares.iter().map(|share| share.egress_budget_bps).sum();
    let mut remainder = egress_budget_bps - assigned;
    for share in shares.iter_mut().rev() {
        if remainder == 0 {
            break;
        }
        if subscribers[&share.node] > 0 {
            share.egress_budget_bps += 1;
            remainder -= 1;
        }
    }
    shares
}
