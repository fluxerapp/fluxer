// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::time::Duration;

use fluxer_voice_protocol::media_contract::VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX;
use fluxer_voice_protocol::rtp::{LeakyBucketPacer, PACE_QUEUE_LIMIT};

use crate::clock::Micros;
use crate::clock::deadline_after;
use crate::transport::datagram_priority::{PacedKind, next_paced_kind, retransmit_fits};

pub const PACED_DATAGRAMS_MAX: usize = 2 * VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX;

pub const PACED_RETRANSMITS_MAX: usize = 512;

pub const PACE_INTERVAL: Duration = Duration::from_millis(5);

const PACE_SEND_BURST_BUDGET: Duration = Duration::from_millis(5);

const PACE_DRAIN_TIME_MIN: Duration = Duration::from_millis(1);

const BIT_MICROS_PER_BYTE: u128 = 8_000_000;

pub const RETRANSMIT_WINDOW: Duration = Duration::from_millis(500);

const RETRANSMIT_WINDOW_MILLIS: usize = 500;

const _: () = assert!(RETRANSMIT_WINDOW.as_millis() == RETRANSMIT_WINDOW_MILLIS as u128);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Repair {
    pub(crate) ssrc: u32,
    pub(crate) sequence: u16,
}

struct PacedDatagram {
    queued: Micros,
    transport_cc_offset: usize,
    repair: Option<Repair>,
    datagram: Vec<u8>,
}

pub(crate) struct Released {
    pub(crate) transport_cc_offset: usize,
    pub(crate) repair: Option<Repair>,
    pub(crate) datagram: Vec<u8>,
}

pub(crate) struct RetransmitBudget {
    spent: [u64; RETRANSMIT_WINDOW_MILLIS],
    newest_millis: Option<u64>,
    window_bytes: u64,
}

impl RetransmitBudget {
    pub(crate) fn new() -> Self {
        Self {
            spent: [0; RETRANSMIT_WINDOW_MILLIS],
            newest_millis: None,
            window_bytes: 0,
        }
    }

    fn advance(&mut self, now: Micros) -> usize {
        let millis = now.0 / 1_000;
        let window = RETRANSMIT_WINDOW_MILLIS as u64;
        if let Some(newest) = self.newest_millis
            && millis > newest
        {
            for step in 1..=(millis - newest).min(window) {
                let slot = usize::try_from((newest + step) % window).expect("a slot fits usize");
                assert!(self.window_bytes >= self.spent[slot]);
                self.window_bytes -= self.spent[slot];
                self.spent[slot] = 0;
            }
            if millis / window != newest / window {
                assert_eq!(self.window_bytes, self.spent.iter().sum::<u64>());
            }
        }
        let newest = self
            .newest_millis
            .map_or(millis, |newest| newest.max(millis));
        self.newest_millis = Some(newest);
        usize::try_from(newest % window).expect("a slot fits usize")
    }

    pub(crate) fn try_spend(&mut self, now: Micros, len: usize, target_bps: u32) -> bool {
        let slot = self.advance(now);
        let len = u64::try_from(len).expect("a datagram length fits u64");
        let window_micros =
            u64::try_from(RETRANSMIT_WINDOW.as_micros()).expect("the window fits u64");
        if !retransmit_fits(self.window_bytes, len, target_bps, window_micros) {
            return false;
        }
        self.spent[slot] += len;
        self.window_bytes += len;
        assert!(self.spent[slot] <= self.window_bytes);
        true
    }
}

pub(crate) struct PacedDatagrams {
    retransmits: VecDeque<PacedDatagram>,
    queue: VecDeque<PacedDatagram>,
    retransmit_bytes: u64,
    media_bytes: u64,
    pacing_bps: u32,
    pacer: LeakyBucketPacer,
    retransmit_pacer: LeakyBucketPacer,
}

impl PacedDatagrams {
    pub(crate) fn new(pacing_bps: u32) -> Self {
        Self {
            retransmits: VecDeque::with_capacity(PACED_RETRANSMITS_MAX),
            queue: VecDeque::with_capacity(PACED_DATAGRAMS_MAX),
            retransmit_bytes: 0,
            media_bytes: 0,
            pacing_bps,
            pacer: LeakyBucketPacer::with_burst_budget(pacing_bps, PACE_SEND_BURST_BUDGET),
            retransmit_pacer: LeakyBucketPacer::with_burst_budget(
                pacing_bps,
                PACE_SEND_BURST_BUDGET,
            ),
        }
    }

    pub(crate) fn set_rate(&mut self, now: Micros, pacing_bps: u32) {
        self.pacing_bps = pacing_bps;
        self.retransmit_pacer.set_pacing_rate(pacing_bps);
        self.pacer
            .set_pacing_rate(pacing_bps.max(self.drain_bps(now)));
    }

    fn expiry(&self) -> Option<Micros> {
        let retransmit = self
            .retransmits
            .front()
            .map(|paced| deadline_after(paced.queued, RETRANSMIT_WINDOW));
        let media = self
            .queue
            .front()
            .map(|paced| deadline_after(paced.queued, PACE_QUEUE_LIMIT));
        retransmit.into_iter().chain(media).min()
    }

    fn drain_bps(&self, now: Micros) -> u32 {
        let Some(oldest) = self.queue.front().map(|paced| paced.queued) else {
            return 0;
        };
        let left = deadline_after(oldest, PACE_QUEUE_LIMIT)
            .checked_duration_since(now)
            .unwrap_or(Duration::ZERO)
            .saturating_sub(PACE_INTERVAL)
            .max(PACE_DRAIN_TIME_MIN);
        let retransmits_ahead = u128::from(self.retransmit_bytes)
            .min(u128::from(self.pacing_bps) * left.as_micros() / BIT_MICROS_PER_BYTE);
        let owed = u128::from(self.media_bytes + self.pacer.debt_bytes()) + retransmits_ahead;
        let bps = owed * BIT_MICROS_PER_BYTE / left.as_micros();
        u32::try_from(bps).unwrap_or(u32::MAX)
    }

    pub(crate) fn advance(&mut self, now: Micros) {
        self.pacer.handle_timeout(now);
        self.retransmit_pacer.handle_timeout(now);
    }

    pub(crate) fn push(
        &mut self,
        now: Micros,
        transport_cc_offset: usize,
        datagram: Vec<u8>,
    ) -> bool {
        assert!(transport_cc_offset + 2 <= datagram.len());
        if self.queue.len() >= PACED_DATAGRAMS_MAX {
            return false;
        }
        self.media_bytes += u64::try_from(datagram.len()).expect("a datagram length fits u64");
        self.queue.push_back(PacedDatagram {
            queued: now,
            transport_cc_offset,
            repair: None,
            datagram,
        });
        assert!(self.queue.len() <= PACED_DATAGRAMS_MAX);
        true
    }

    pub(crate) fn retransmit_waits(&self, repair: Repair) -> bool {
        self.retransmits
            .iter()
            .any(|paced| paced.repair == Some(repair))
    }

    pub(crate) fn push_retransmit(
        &mut self,
        now: Micros,
        transport_cc_offset: usize,
        repair: Repair,
        datagram: Vec<u8>,
    ) -> bool {
        assert!(transport_cc_offset + 2 <= datagram.len());
        assert!(!self.retransmit_waits(repair));
        if self.retransmits.len() >= PACED_RETRANSMITS_MAX {
            return false;
        }
        self.retransmit_bytes += u64::try_from(datagram.len()).expect("a datagram length fits u64");
        self.retransmits.push_back(PacedDatagram {
            queued: now,
            transport_cc_offset,
            repair: Some(repair),
            datagram,
        });
        assert!(self.retransmits.len() <= PACED_RETRANSMITS_MAX);
        true
    }

    pub(crate) fn expire(&mut self, now: Micros) -> u64 {
        let mut expired = 0;
        for retransmit in [true, false] {
            loop {
                let queue = if retransmit {
                    &mut self.retransmits
                } else {
                    &mut self.queue
                };
                let Some(head) = queue.front() else {
                    break;
                };
                let limit = if retransmit {
                    RETRANSMIT_WINDOW
                } else {
                    PACE_QUEUE_LIMIT
                };
                if now < deadline_after(head.queued, limit) {
                    break;
                }
                let paced = queue.pop_front().expect("the head exists");
                self.forget(paced.repair.is_some(), &paced.datagram);
                expired += 1;
            }
        }
        expired
    }

    pub(crate) fn pop_ready(&mut self) -> Option<Released> {
        if !self.pacer.can_send() {
            return None;
        }
        let paced = match next_paced_kind(
            self.retransmits.len(),
            self.retransmit_pacer.can_send(),
            self.queue.len(),
        )? {
            PacedKind::Retransmission => self.retransmits.pop_front(),
            PacedKind::Media => self.queue.pop_front(),
        }
        .expect("the chosen queue contains a datagram");
        self.forget(paced.repair.is_some(), &paced.datagram);
        self.pacer.register_send(paced.datagram.len());
        if paced.repair.is_some() {
            self.retransmit_pacer.register_send(paced.datagram.len());
        }
        Some(Released {
            transport_cc_offset: paced.transport_cc_offset,
            repair: paced.repair,
            datagram: paced.datagram,
        })
    }

    fn forget(&mut self, retransmit: bool, datagram: &[u8]) {
        let len = u64::try_from(datagram.len()).expect("a datagram length fits u64");
        let bytes = if retransmit {
            &mut self.retransmit_bytes
        } else {
            &mut self.media_bytes
        };
        assert!(*bytes >= len);
        *bytes -= len;
        assert_eq!(self.retransmits.is_empty(), self.retransmit_bytes == 0);
        assert_eq!(self.queue.is_empty(), self.media_bytes == 0);
    }

    pub(crate) fn next_deadline(&self, now: Micros, host_room: bool) -> Option<Micros> {
        let expiry = self.expiry()?;
        let releasable = next_paced_kind(
            self.retransmits.len(),
            self.retransmit_pacer.can_send(),
            self.queue.len(),
        )
        .is_some();
        if host_room && self.pacer.can_send() && releasable {
            return Some(expiry);
        }
        Some(expiry.min(deadline_after(now, PACE_INTERVAL)))
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.queue.is_empty() && self.retransmits.is_empty()
    }

    pub(crate) fn clear(&mut self) {
        self.retransmits.clear();
        self.queue.clear();
        self.retransmit_bytes = 0;
        self.media_bytes = 0;
    }
}
