// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;
use std::time::Instant;

use crate::sfu::session::SessionKey;

use super::bwe::elapsed_since;
use super::{DOWNLINK_LOSS_STALE, KEYFRAME_PLI_COALESCE_INTERVAL};

const DOWNLINK_LOSS_EXPIRY_PURGE_MAX: usize = 256;

pub(super) struct DownlinkLossSample {
    fraction_lost: u8,
    expires_at: Instant,
    expiry_id: u64,
    session_id: Arc<str>,
}

pub(super) struct PublisherDownlinkLoss {
    per_user: HashMap<Arc<str>, DownlinkLossSample>,
    expiries: BTreeMap<(Instant, u64), Arc<str>>,
    loss_counts: BTreeMap<u8, usize>,
    next_expiry_id: u64,
}

impl PublisherDownlinkLoss {
    pub(super) fn new() -> Self {
        Self {
            per_user: HashMap::new(),
            expiries: BTreeMap::new(),
            loss_counts: BTreeMap::new(),
            next_expiry_id: 0,
        }
    }

    pub(super) fn record(&mut self, subscriber: &SessionKey, fraction_lost: u8, now: Instant) {
        if let Some(existing) = self.per_user.remove(&subscriber.user_id) {
            assert!(
                self.expiries
                    .remove(&(existing.expires_at, existing.expiry_id))
                    .is_some()
            );
            self.decrement_loss_count(existing.fraction_lost);
        }
        self.next_expiry_id = self
            .next_expiry_id
            .checked_add(1)
            .expect("downlink loss expiry identifier exhausted");
        let expiry_id = self.next_expiry_id;
        let expires_at = now
            .checked_add(DOWNLINK_LOSS_STALE)
            .expect("downlink loss expiry exceeds monotonic clock range");
        let count = self.loss_counts.entry(fraction_lost).or_default();
        *count = count
            .checked_add(1)
            .expect("downlink loss sample count exhausted");
        assert!(
            self.expiries
                .insert((expires_at, expiry_id), Arc::clone(&subscriber.user_id))
                .is_none()
        );
        assert!(
            self.per_user
                .insert(
                    Arc::clone(&subscriber.user_id),
                    DownlinkLossSample {
                        fraction_lost,
                        expires_at,
                        expiry_id,
                        session_id: Arc::clone(&subscriber.session_id),
                    },
                )
                .is_none()
        );
    }

    pub(super) fn corroborated_loss(&mut self, now: Instant) -> u8 {
        self.purge_expired(now);
        let highest_loss = self
            .loss_counts
            .last_key_value()
            .map_or(0, |(loss, _)| *loss);
        let mut observed_users = 0usize;
        for (loss, count) in self.loss_counts.iter().rev() {
            observed_users = observed_users
                .checked_add(*count)
                .expect("corroborated downlink loss user count exhausted");
            if observed_users >= 2 {
                return *loss;
            }
        }
        highest_loss
    }

    fn purge_expired(&mut self, now: Instant) {
        for _ in 0..DOWNLINK_LOSS_EXPIRY_PURGE_MAX {
            let Some((&(expires_at, expiry_id), _)) = self.expiries.first_key_value() else {
                break;
            };
            if now < expires_at {
                break;
            }
            let (_, user_id) = self
                .expiries
                .pop_first()
                .expect("observed downlink loss expiry remains present");
            let Some(sample) = self.per_user.get(&user_id) else {
                continue;
            };
            if sample.expiry_id != expiry_id {
                continue;
            }
            let sample = self
                .per_user
                .remove(&user_id)
                .expect("observed downlink loss sample remains present");
            self.decrement_loss_count(sample.fraction_lost);
        }
    }

    pub(super) fn forget_subscriber(&mut self, subscriber: &SessionKey) {
        let Some(sample) = self.per_user.get(&subscriber.user_id) else {
            return;
        };
        if sample.session_id != subscriber.session_id {
            return;
        }
        let sample = self
            .per_user
            .remove(&subscriber.user_id)
            .expect("observed subscriber loss sample remains present");
        assert!(
            self.expiries
                .remove(&(sample.expires_at, sample.expiry_id))
                .is_some()
        );
        self.decrement_loss_count(sample.fraction_lost);
    }

    pub(super) fn is_empty(&self) -> bool {
        self.per_user.is_empty()
    }

    fn decrement_loss_count(&mut self, fraction_lost: u8) {
        let remove = {
            let count = self
                .loss_counts
                .get_mut(&fraction_lost)
                .expect("tracked downlink loss has a count");
            *count = count.checked_sub(1).expect("downlink loss count underflow");
            *count == 0
        };
        if remove {
            self.loss_counts.remove(&fraction_lost);
        }
    }
}

pub(super) fn ltr_reference_is_newer(candidate: u32, baseline: u32) -> bool {
    candidate != baseline && candidate.wrapping_sub(baseline) < 0x8000_0000
}

pub(super) struct LtrAckOutcome {
    pub(super) publisher: SessionKey,
    pub(super) reference_id: u32,
}

pub(super) struct LtrAckAggregator {
    per_subscriber: HashMap<SessionKey, Option<LtrSubscriberAck>>,
    reference_counts: BTreeMap<u64, usize>,
    missing_subscribers: usize,
    reference_anchor: Option<u64>,
    last_relayed_reference: Option<u32>,
    last_relayed_at: Option<Instant>,
}

struct LtrSubscriberAck {
    reference_id: u32,
    extended_reference: u64,
}

impl LtrAckAggregator {
    pub(super) fn new() -> Self {
        Self {
            per_subscriber: HashMap::new(),
            reference_counts: BTreeMap::new(),
            missing_subscribers: 0,
            reference_anchor: None,
            last_relayed_reference: None,
            last_relayed_at: None,
        }
    }

    pub(super) fn admit_subscriber(&mut self, subscriber: &SessionKey) {
        if self.per_subscriber.contains_key(subscriber) {
            return;
        }
        self.per_subscriber.insert(subscriber.clone(), None);
        self.missing_subscribers = self
            .missing_subscribers
            .checked_add(1)
            .expect("LTR missing subscriber count exhausted");
    }

    pub(super) fn observe(
        &mut self,
        subscriber: &SessionKey,
        reference_id: u32,
        now: Instant,
    ) -> Option<u32> {
        let current = self.per_subscriber.get(subscriber)?;
        let extended_reference = match current {
            Some(existing) => {
                if !ltr_reference_is_newer(reference_id, existing.reference_id) {
                    return None;
                }
                existing
                    .extended_reference
                    .checked_add(u64::from(reference_id.wrapping_sub(existing.reference_id)))
                    .expect("LTR extended reference exhausted")
            }
            None => extend_ltr_reference(reference_id, self.reference_anchor),
        };
        if let Some(Some(existing)) = self.per_subscriber.get(subscriber) {
            decrement_ltr_reference_count(&mut self.reference_counts, existing.extended_reference);
        } else {
            self.missing_subscribers = self
                .missing_subscribers
                .checked_sub(1)
                .expect("LTR missing subscriber count remains balanced");
        }
        let count = self.reference_counts.entry(extended_reference).or_default();
        *count = count
            .checked_add(1)
            .expect("LTR reference subscriber count exhausted");
        self.per_subscriber.insert(
            subscriber.clone(),
            Some(LtrSubscriberAck {
                reference_id,
                extended_reference,
            }),
        );
        self.reference_anchor = Some(
            self.reference_anchor
                .map_or(extended_reference, |anchor| anchor.max(extended_reference)),
        );
        if self.missing_subscribers != 0 {
            return None;
        }
        let common_extended = *self.reference_counts.first_key_value()?.0;
        let common_reference = common_extended as u32;
        if self
            .last_relayed_reference
            .is_some_and(|last| !ltr_reference_is_newer(common_reference, last))
            || self.last_relayed_at.is_some_and(|last| {
                elapsed_since(now, last, "LTR relay clock moved backwards")
                    < KEYFRAME_PLI_COALESCE_INTERVAL
            })
        {
            return None;
        }
        self.last_relayed_reference = Some(common_reference);
        self.last_relayed_at = Some(now);
        Some(common_reference)
    }

    pub(super) fn forget_subscriber(&mut self, subscriber: &SessionKey) {
        match self.per_subscriber.remove(subscriber) {
            Some(Some(ack)) => {
                decrement_ltr_reference_count(&mut self.reference_counts, ack.extended_reference);
            }
            Some(None) => {
                self.missing_subscribers = self
                    .missing_subscribers
                    .checked_sub(1)
                    .expect("LTR missing subscriber count remains balanced");
            }
            None => {}
        }
    }

    pub(super) fn is_empty(&self) -> bool {
        self.per_subscriber.is_empty()
    }
}

fn extend_ltr_reference(reference_id: u32, anchor: Option<u64>) -> u64 {
    let Some(anchor) = anchor else {
        return u64::from(reference_id);
    };
    let cycle = 1u64 << 32;
    let base = anchor & !(cycle - 1);
    let candidate = base | u64::from(reference_id);
    let mut nearest = candidate;
    let mut nearest_distance = candidate.abs_diff(anchor);
    if let Some(previous) = candidate.checked_sub(cycle) {
        let distance = previous.abs_diff(anchor);
        if distance < nearest_distance {
            nearest = previous;
            nearest_distance = distance;
        }
    }
    if let Some(next) = candidate.checked_add(cycle) {
        let distance = next.abs_diff(anchor);
        if distance < nearest_distance {
            nearest = next;
        }
    }
    nearest
}

fn decrement_ltr_reference_count(counts: &mut BTreeMap<u64, usize>, reference: u64) {
    let remove = {
        let count = counts
            .get_mut(&reference)
            .expect("LTR reference count must exist");
        *count = count
            .checked_sub(1)
            .expect("LTR reference count remains positive");
        *count == 0
    };
    if remove {
        counts.remove(&reference);
    }
}
