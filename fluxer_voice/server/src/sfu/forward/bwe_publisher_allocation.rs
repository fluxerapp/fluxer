// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::time::{Duration, Instant};

use fluxer_voice_protocol::rtp::congestion::BITRATE_BPS_FLOOR;

use crate::sfu::session::{SessionKey, TrackSource};

use super::bwe::elapsed_since;
use super::{BWE_ESTIMATE_STALE, REMB_EMIT_INTERVAL, channel_ceiling_bps};

const PUBLISHER_BWE_EXPIRY_PURGE_MAX: usize = 256;
const REMB_DECREASE_EMIT_PERCENT: u64 = 97;
const REMB_DECREASE_EMIT_INTERVAL: Duration = Duration::from_millis(200);

const _: () = assert!(REMB_DECREASE_EMIT_INTERVAL.as_millis() < REMB_EMIT_INTERVAL.as_millis());

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct PublisherMediaKey {
    pub(super) publisher: SessionKey,
    pub(super) source: TrackSource,
}

#[derive(Default)]
pub(super) struct PublisherBweTable {
    entries: HashMap<PublisherMediaKey, PublisherBwe>,
    sweep_keys: BTreeSet<PublisherMediaKey>,
}

impl PublisherBweTable {
    pub(super) fn get(&self, key: &PublisherMediaKey) -> Option<&PublisherBwe> {
        self.entries.get(key)
    }

    pub(super) fn get_mut(&mut self, key: &PublisherMediaKey) -> Option<&mut PublisherBwe> {
        self.entries.get_mut(key)
    }

    pub(super) fn get_or_create(
        &mut self,
        key: PublisherMediaKey,
        ceiling_bps: u32,
        has_simulcast: bool,
    ) -> Option<&mut PublisherBwe> {
        match self.entries.entry(key) {
            std::collections::hash_map::Entry::Occupied(entry) => Some(entry.into_mut()),
            std::collections::hash_map::Entry::Vacant(entry) => {
                let value = PublisherBwe::new(ceiling_bps, has_simulcast)?;
                assert!(self.sweep_keys.insert(entry.key().clone()));
                Some(entry.insert(value))
            }
        }
    }

    pub(super) fn remove(&mut self, key: &PublisherMediaKey) -> Option<PublisherBwe> {
        let removed = self.entries.remove(key);
        if removed.is_some() {
            assert!(self.sweep_keys.remove(key));
        } else {
            assert!(!self.sweep_keys.contains(key));
        }
        removed
    }

    pub(super) fn last_sweep_key(&self) -> Option<&PublisherMediaKey> {
        self.sweep_keys.last()
    }

    pub(super) fn next_sweep_key(
        &self,
        after: Option<&PublisherMediaKey>,
        upper_bound: &PublisherMediaKey,
    ) -> Option<PublisherMediaKey> {
        let next = match after {
            Some(after) => self
                .sweep_keys
                .range((std::ops::Bound::Excluded(after), std::ops::Bound::Unbounded))
                .next(),
            None => self.sweep_keys.first(),
        };
        next.filter(|key| *key <= upper_bound).cloned()
    }
}

pub(super) struct PublisherBwe {
    pub(super) target_bps: u32,
    subscriber_estimates: HashMap<SessionKey, SubscriberEstimate>,
    estimate_counts: BTreeMap<u32, usize>,
    expiries: BTreeMap<(Instant, u64), SessionKey>,
    next_expiry_id: u64,
    ceiling_bps: u32,
    has_simulcast: bool,
    last_emit: Option<Instant>,
    last_emitted_bps: u32,
}

struct SubscriberEstimate {
    bitrate_bps: u32,
    expires_at: Instant,
    expiry_id: u64,
}

impl PublisherBwe {
    pub(super) fn new(ceiling_bps: u32, has_simulcast: bool) -> Option<Self> {
        let ceiling = channel_ceiling_bps(ceiling_bps);
        Some(Self {
            target_bps: ceiling,
            subscriber_estimates: HashMap::new(),
            estimate_counts: BTreeMap::new(),
            expiries: BTreeMap::new(),
            next_expiry_id: 0,
            ceiling_bps: ceiling,
            has_simulcast,
            last_emit: None,
            last_emitted_bps: ceiling,
        })
    }

    pub(super) fn observe_estimate(
        &mut self,
        subscriber: &SessionKey,
        bitrate_bps: u32,
        ceiling_bps: u32,
        now: Instant,
    ) -> u32 {
        self.remove_estimate(subscriber);
        self.next_expiry_id = self
            .next_expiry_id
            .checked_add(1)
            .expect("publisher BWE expiry identifier exhausted");
        let expiry_id = self.next_expiry_id;
        let expires_at = now
            .checked_add(BWE_ESTIMATE_STALE)
            .expect("publisher BWE estimate expiry exceeds monotonic clock range");
        assert!(
            self.expiries
                .insert((expires_at, expiry_id), subscriber.clone())
                .is_none()
        );
        let count = self.estimate_counts.entry(bitrate_bps).or_default();
        *count = count
            .checked_add(1)
            .expect("publisher BWE estimate count exhausted");
        assert!(
            self.subscriber_estimates
                .insert(
                    subscriber.clone(),
                    SubscriberEstimate {
                        bitrate_bps,
                        expires_at,
                        expiry_id,
                    },
                )
                .is_none()
        );
        self.expire_stale(now);
        self.refresh_target(ceiling_bps)
    }

    pub(super) fn observe_unverified_estimate(
        &mut self,
        subscriber: &SessionKey,
        bitrate_bps: u32,
        ceiling_bps: u32,
        now: Instant,
    ) -> u32 {
        let rises = self
            .subscriber_estimates
            .get(subscriber)
            .is_some_and(|estimate| bitrate_bps >= estimate.bitrate_bps);
        if rises {
            return self.observe_estimate(subscriber, bitrate_bps, ceiling_bps, now);
        }
        self.expire_stale(now);
        self.target_bps
    }

    pub(super) fn expire_stale(&mut self, now: Instant) -> bool {
        let mut changed = false;
        for _ in 0..PUBLISHER_BWE_EXPIRY_PURGE_MAX {
            let Some((&(expires_at, expiry_id), _)) = self.expiries.first_key_value() else {
                break;
            };
            if now < expires_at {
                break;
            }
            let (_, subscriber) = self
                .expiries
                .pop_first()
                .expect("observed publisher BWE expiry remains present");
            let current = self
                .subscriber_estimates
                .get(&subscriber)
                .is_some_and(|estimate| estimate.expiry_id == expiry_id);
            if current {
                let estimate = self
                    .subscriber_estimates
                    .remove(&subscriber)
                    .expect("current publisher BWE estimate remains present");
                self.remove_estimate_count(estimate.bitrate_bps);
                changed = true;
            }
        }
        if changed {
            self.refresh_target(self.ceiling_bps);
        }
        changed
    }

    pub(super) fn forget_subscriber(&mut self, subscriber: &SessionKey) -> bool {
        if !self.remove_estimate(subscriber) {
            return false;
        }
        self.refresh_target(self.ceiling_bps);
        true
    }

    pub(super) fn is_empty(&self) -> bool {
        self.subscriber_estimates.is_empty()
    }

    fn refresh_target(&mut self, ceiling_bps: u32) -> u32 {
        let ceiling = channel_ceiling_bps(ceiling_bps);
        self.ceiling_bps = ceiling;
        let target_bps = publisher_allocation_target(&self.estimate_counts, self.has_simulcast)
            .unwrap_or(ceiling)
            .min(ceiling)
            .max(BITRATE_BPS_FLOOR);
        self.target_bps = target_bps;
        self.target_bps
    }

    fn remove_estimate(&mut self, subscriber: &SessionKey) -> bool {
        let Some(estimate) = self.subscriber_estimates.remove(subscriber) else {
            return false;
        };
        assert!(
            self.expiries
                .remove(&(estimate.expires_at, estimate.expiry_id))
                .is_some()
        );
        self.remove_estimate_count(estimate.bitrate_bps);
        true
    }

    fn remove_estimate_count(&mut self, bitrate_bps: u32) {
        let remove = {
            let count = self
                .estimate_counts
                .get_mut(&bitrate_bps)
                .expect("publisher BWE estimate count remains present");
            *count = count
                .checked_sub(1)
                .expect("publisher BWE estimate count underflow");
            *count == 0
        };
        if remove {
            self.estimate_counts.remove(&bitrate_bps);
        }
    }

    pub(super) fn should_emit(&self, now: Instant) -> bool {
        let Some(last) = self.last_emit else {
            return true;
        };
        let elapsed = elapsed_since(now, last, "publisher BWE emit clock moved backwards");
        if elapsed >= REMB_EMIT_INTERVAL {
            return true;
        }
        let decrease_floor_bps =
            u64::from(self.last_emitted_bps) * REMB_DECREASE_EMIT_PERCENT / 100;
        elapsed >= REMB_DECREASE_EMIT_INTERVAL && u64::from(self.target_bps) < decrease_floor_bps
    }

    pub(super) fn mark_emit(&mut self, now: Instant) {
        self.last_emit = Some(now);
        self.last_emitted_bps = self.target_bps;
    }
}

fn publisher_allocation_target(
    estimate_counts: &BTreeMap<u32, usize>,
    has_simulcast: bool,
) -> Option<u32> {
    if has_simulcast {
        return estimate_counts
            .last_key_value()
            .map(|(bitrate, _)| *bitrate);
    }
    let first = estimate_counts
        .first_key_value()
        .map(|(bitrate, _)| *bitrate)?;
    let mut observed = 0usize;
    for (bitrate, count) in estimate_counts {
        observed = observed
            .checked_add(*count)
            .expect("publisher BWE observed estimate count exhausted");
        if observed >= 2 {
            return Some(*bitrate);
        }
    }
    Some(first)
}
