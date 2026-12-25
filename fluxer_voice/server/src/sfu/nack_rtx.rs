// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::{Duration, Instant};

use fluxer_voice_protocol::media_contract::{
    RTCP_NACK_SEQUENCES_MAX, VOICE_KEYFRAME_STREAM_PACKETS_MAX,
};

use crate::sfu::nack_ledger::{
    PUBLISHER_KEYFRAME_STREAM_PACKETS_MAX, PUBLISHER_NACK_RETRY_INTERVAL_US,
    PUBLISHER_RELIABLE_HOLD_MAX_NS, PublisherNackLedger, RecoveryTiming, UNMEASURED_TIMING,
};
pub use crate::sfu::nack_ledger::{
    PUBLISHER_NACK_BATCH_MAX, PublisherNackAction, PublisherNackEscalation, PublisherNackOutcome,
    PublisherPacket,
};
use crate::sfu::session_table::SessionHandle;

pub const PUBLISHER_NACK_SOURCES_MAX: usize = crate::sfu::session::VIDEO_LAYERS_MAX * 2;

pub const PUBLISHER_NACK_TICK_OUTCOMES_MAX: usize = PUBLISHER_NACK_SOURCES_MAX * 2;

const _: () = assert!(PUBLISHER_NACK_BATCH_MAX == RTCP_NACK_SEQUENCES_MAX);

const _: () = assert!(PUBLISHER_KEYFRAME_STREAM_PACKETS_MAX == VOICE_KEYFRAME_STREAM_PACKETS_MAX);

pub const PUBLISHER_NACK_RETRY_INTERVAL: Duration = Duration::from_millis(50);

const _: () =
    assert!(PUBLISHER_NACK_RETRY_INTERVAL.as_micros() == PUBLISHER_NACK_RETRY_INTERVAL_US as u128);

pub const PUBLISHER_NACK_RESEND_DELAY_MIN: Duration = Duration::from_millis(5);

pub const PUBLISHER_NACK_SLOT_IDLE_MAX: Duration = Duration::from_secs(1);

pub const PUBLISHER_RELIABLE_HOLD_MAX: Duration = Duration::from_secs(1);

const _: () =
    assert!(PUBLISHER_RELIABLE_HOLD_MAX.as_nanos() == PUBLISHER_RELIABLE_HOLD_MAX_NS as u128);

const SUBSCRIBER_RECOVERY_REQUESTS_MAX: usize = 128;

const SUBSCRIBER_RECOVERY_PER_TARGET_MAX: usize = 16;

const SUBSCRIBER_RECOVERY_MAX_AGE: Duration = Duration::from_secs(1);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SubscriberRecoveryAdmission {
    Dropped,
    Coalesced,
    Relay,
}

#[derive(Debug, Clone, Copy)]
pub struct SubscriberRecoveryBatch<'a> {
    pub media_ssrc: u32,
    pub sequences: &'a [u16],
    pub target: SessionHandle,
    pub now: Instant,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct SubscriberRecoveryOutcome {
    pub relay_len: usize,
    pub accepted: bool,
}

#[derive(Debug, Clone)]
pub enum PublisherRecoveryRoute {
    Broadcast,
    Targeted(Vec<SessionHandle>),
}

#[derive(Debug, Clone, Copy, Default)]
struct SubscriberRecoveryEntry {
    media_ssrc: u32,
    sequence: u16,
    target: Option<SessionHandle>,
    inserted_at: Option<Instant>,
    relayed_at: Option<Instant>,
}

#[derive(Debug)]
pub struct PublisherNackState {
    slots: Box<[PublisherNackSlot; PUBLISHER_NACK_SOURCES_MAX]>,
    subscriber_recoveries: [SubscriberRecoveryEntry; SUBSCRIBER_RECOVERY_REQUESTS_MAX],
    timing: RecoveryTiming,
}

impl Default for PublisherNackState {
    fn default() -> Self {
        Self {
            slots: vec![PublisherNackSlot::default(); PUBLISHER_NACK_SOURCES_MAX]
                .into_boxed_slice()
                .try_into()
                .expect("publisher NACK slot table has PUBLISHER_NACK_SOURCES_MAX slots"),
            subscriber_recoveries: [SubscriberRecoveryEntry::default();
                SUBSCRIBER_RECOVERY_REQUESTS_MAX],
            timing: UNMEASURED_TIMING,
        }
    }
}

impl PublisherNackState {
    pub fn set_round_trip_time(&mut self, rtt: Duration) {
        self.timing = measured_timing(rtt);
        for slot in self.slots.iter_mut() {
            slot.ledger.set_timing(self.timing);
        }
    }

    pub fn observe_at(
        &mut self,
        media_ssrc: u32,
        packet: PublisherPacket,
        now: Instant,
        out: &mut [u16],
    ) -> PublisherNackOutcome {
        if media_ssrc == 0 {
            return PublisherNackOutcome::default();
        }
        assert!(out.len() >= PUBLISHER_NACK_BATCH_MAX);
        let outcome = {
            let Some(slot) = self.slot_for(media_ssrc, now) else {
                return PublisherNackOutcome::default();
            };
            slot.last_active = Some(now);
            let now_ns = slot.since_epoch_ns(now);
            slot.ledger.observe(packet, now_ns, out)
        };
        self.register_emitted_nack(outcome, out, now);
        outcome
    }

    pub fn recover(&mut self, media_ssrc: u32, sequence: u16) {
        if media_ssrc == 0 {
            return;
        }
        let Some(slot) = self
            .slots
            .iter_mut()
            .find(|slot| slot.ledger.ssrc() == media_ssrc)
        else {
            return;
        };
        slot.ledger.recover(sequence);
    }

    pub fn next_due(&mut self, now: Instant, out: &mut [u16]) -> PublisherNackOutcome {
        assert!(out.len() >= PUBLISHER_NACK_BATCH_MAX);
        let mut outcome = PublisherNackOutcome::default();
        for slot in self.slots.iter_mut() {
            let now_ns = slot.since_epoch_ns(now);
            let due = slot.ledger.next_due(now_ns, out);
            if due.action != PublisherNackAction::None {
                outcome = due;
                break;
            }
        }
        self.register_emitted_nack(outcome, out, now);
        outcome
    }

    pub fn record_subscriber_recovery(
        &mut self,
        batch: SubscriberRecoveryBatch<'_>,
        relay: &mut [u16],
    ) -> SubscriberRecoveryOutcome {
        let SubscriberRecoveryBatch {
            media_ssrc,
            sequences,
            target,
            now,
        } = batch;
        let mut outcome = SubscriberRecoveryOutcome::default();
        if media_ssrc == 0 {
            return outcome;
        }
        assert!(relay.len() >= sequences.len());
        self.purge_subscriber_recoveries(now);
        for &sequence in sequences {
            match self.admit_subscriber_recovery(media_ssrc, sequence, target, now) {
                SubscriberRecoveryAdmission::Dropped => {}
                SubscriberRecoveryAdmission::Coalesced => outcome.accepted = true,
                SubscriberRecoveryAdmission::Relay => {
                    outcome.accepted = true;
                    relay[outcome.relay_len] = sequence;
                    outcome.relay_len += 1;
                }
            }
        }
        outcome
    }

    pub fn take_recovery_route(
        &mut self,
        media_ssrc: u32,
        sequence: u16,
        now: Instant,
    ) -> PublisherRecoveryRoute {
        self.purge_subscriber_recoveries(now);
        let mut targets = Vec::new();
        let mut broadcast = false;
        for entry in &mut self.subscriber_recoveries {
            if entry.inserted_at.is_none()
                || entry.media_ssrc != media_ssrc
                || entry.sequence != sequence
            {
                continue;
            }
            match entry.target {
                Some(target) => targets.push(target),
                None => broadcast = true,
            }
            *entry = SubscriberRecoveryEntry::default();
        }
        if broadcast || targets.is_empty() {
            return PublisherRecoveryRoute::Broadcast;
        }
        PublisherRecoveryRoute::Targeted(targets)
    }

    fn register_emitted_nack(&mut self, outcome: PublisherNackOutcome, out: &[u16], now: Instant) {
        if outcome.action != PublisherNackAction::Nack || outcome.media_ssrc == 0 {
            return;
        }
        assert!(outcome.lost_len > 0);
        for &sequence in &out[..outcome.lost_len] {
            self.write_broadcast_recovery(outcome.media_ssrc, sequence, now);
        }
    }

    fn write_broadcast_recovery(&mut self, media_ssrc: u32, sequence: u16, now: Instant) {
        let mut free = None;
        let mut oldest: Option<(usize, Instant)> = None;
        for (index, entry) in self.subscriber_recoveries.iter_mut().enumerate() {
            let Some(inserted_at) = entry.inserted_at else {
                if free.is_none() {
                    free = Some(index);
                }
                continue;
            };
            if entry.media_ssrc == media_ssrc && entry.sequence == sequence {
                *entry = SubscriberRecoveryEntry::default();
                if free.is_none() {
                    free = Some(index);
                }
                continue;
            }
            if oldest.is_none_or(|(_, at)| inserted_at < at) {
                oldest = Some((index, inserted_at));
            }
        }
        let index = free
            .or_else(|| oldest.map(|(index, _)| index))
            .expect("subscriber recovery ledger is nonempty");
        self.subscriber_recoveries[index] = SubscriberRecoveryEntry {
            media_ssrc,
            sequence,
            target: None,
            inserted_at: Some(now),
            relayed_at: Some(now),
        };
    }

    fn admit_subscriber_recovery(
        &mut self,
        media_ssrc: u32,
        sequence: u16,
        target: SessionHandle,
        now: Instant,
    ) -> SubscriberRecoveryAdmission {
        let mut matched = None;
        let mut broadcast = false;
        let mut held = 0usize;
        let mut free = None;
        let mut newest: Option<(usize, Instant)> = None;
        for (index, entry) in self.subscriber_recoveries.iter().enumerate() {
            let Some(inserted_at) = entry.inserted_at else {
                if free.is_none() {
                    free = Some(index);
                }
                continue;
            };
            if entry.media_ssrc == media_ssrc && entry.sequence == sequence {
                match entry.target {
                    None => broadcast = true,
                    Some(existing) if existing == target => matched = Some(index),
                    Some(_) => {}
                }
            }
            if entry.target == Some(target) {
                held += 1;
            }
            if entry.target.is_some() && newest.is_none_or(|(_, at)| inserted_at >= at) {
                newest = Some((index, inserted_at));
            }
        }
        if broadcast {
            return SubscriberRecoveryAdmission::Coalesced;
        }
        if let Some(index) = matched {
            let entry = &mut self.subscriber_recoveries[index];
            if entry.relayed_at.is_some_and(|relayed_at| {
                elapsed_since(now, relayed_at) < PUBLISHER_NACK_RETRY_INTERVAL
            }) {
                return SubscriberRecoveryAdmission::Coalesced;
            }
            entry.relayed_at = Some(now);
            return SubscriberRecoveryAdmission::Relay;
        }
        if held >= SUBSCRIBER_RECOVERY_PER_TARGET_MAX {
            return SubscriberRecoveryAdmission::Dropped;
        }
        let Some(index) = free.or_else(|| newest.map(|(index, _)| index)) else {
            return SubscriberRecoveryAdmission::Dropped;
        };
        self.subscriber_recoveries[index] = SubscriberRecoveryEntry {
            media_ssrc,
            sequence,
            target: Some(target),
            inserted_at: Some(now),
            relayed_at: Some(now),
        };
        SubscriberRecoveryAdmission::Relay
    }

    fn purge_subscriber_recoveries(&mut self, now: Instant) {
        for entry in &mut self.subscriber_recoveries {
            if entry.inserted_at.is_some_and(|inserted_at| {
                elapsed_since(now, inserted_at) >= SUBSCRIBER_RECOVERY_MAX_AGE
            }) {
                *entry = SubscriberRecoveryEntry::default();
            }
        }
    }

    fn slot_for(&mut self, media_ssrc: u32, now: Instant) -> Option<&mut PublisherNackSlot> {
        assert!(media_ssrc != 0);
        let mut free = None;
        let mut stalest: Option<(usize, Instant)> = None;
        for (index, slot) in self.slots.iter().enumerate() {
            if slot.ledger.ssrc() == media_ssrc {
                return Some(&mut self.slots[index]);
            }
            if slot.ledger.ssrc() == 0 {
                if free.is_none() {
                    free = Some(index);
                }
            } else if let Some(active) = slot.last_active
                && stalest.is_none_or(|(_, at)| active < at)
            {
                stalest = Some((index, active));
            }
        }
        let index = match free {
            Some(index) => index,
            None => {
                let (index, active) = stalest?;
                if elapsed_since(now, active) < PUBLISHER_NACK_SLOT_IDLE_MAX {
                    return None;
                }
                index
            }
        };
        self.slots[index].reset(media_ssrc, now);
        Some(&mut self.slots[index])
    }
}

#[derive(Debug, Clone, Default)]
struct PublisherNackSlot {
    ledger: PublisherNackLedger,
    epoch: Option<Instant>,
    last_active: Option<Instant>,
}

fn measured_timing(rtt: Duration) -> RecoveryTiming {
    RecoveryTiming {
        retry_interval_us: duration_us(rtt.max(PUBLISHER_NACK_RESEND_DELAY_MIN)),
        retry_age_us: duration_us(fluxer_voice_protocol::rtp::retransmit_history(Some(rtt))),
    }
}

impl PublisherNackSlot {
    fn reset(&mut self, ssrc: u32, now: Instant) {
        self.ledger.reset(ssrc);
        self.epoch = Some(now);
        self.last_active = Some(now);
    }

    fn since_epoch_ns(&self, now: Instant) -> i128 {
        let Some(epoch) = self.epoch else {
            return 0;
        };
        let (later, earlier, sign) = if now >= epoch {
            (now, epoch, 1)
        } else {
            (epoch, now, -1)
        };
        let span = i128::try_from(later.duration_since(earlier).as_nanos())
            .expect("a publisher NACK clock span fits i128 nanoseconds");
        sign * span
    }
}

fn duration_us(duration: Duration) -> u64 {
    u64::try_from(duration.as_micros()).expect("publisher NACK durations fit u64 microseconds")
}

fn elapsed_since(now: Instant, earlier: Instant) -> Duration {
    now.saturating_duration_since(earlier)
}
