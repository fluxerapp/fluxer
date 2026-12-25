// SPDX-License-Identifier: AGPL-3.0-or-later

pub const PUBLISHER_NACK_BATCH_MAX: usize = 64;

pub const PUBLISHER_NACK_GAP_MAX: usize = 1_000;

pub const PUBLISHER_NACK_PROMPT_GAP_MAX: usize = 64;

const _: () = assert!(PUBLISHER_NACK_PROMPT_GAP_MAX <= PUBLISHER_NACK_GAP_MAX);

const _: () = assert!(PUBLISHER_NACK_GAP_MAX <= u16::MAX as usize);

pub const PUBLISHER_NACK_RETRY_INTERVAL_US: u64 = 50_000;

pub const PUBLISHER_NACK_RETRY_AGE_MAX_US: u64 = 500_000;

pub const PUBLISHER_NACK_ATTEMPTS_MAX: u8 = 10;

pub const PUBLISHER_KEYFRAME_STREAM_PACKETS_MAX: usize = 4_121;

pub const PUBLISHER_RELIABLE_HOLD_SPAN_MAX: usize =
    PUBLISHER_KEYFRAME_STREAM_PACKETS_MAX + PUBLISHER_NACK_GAP_MAX;

pub const PUBLISHER_RELIABLE_HOLD_MAX_NS: i128 = 1_000_000_000;

const RELIABLE_HOLD_WORDS: usize = PUBLISHER_RELIABLE_HOLD_SPAN_MAX.div_ceil(64);

const _: () = assert!(PUBLISHER_RELIABLE_HOLD_SPAN_MAX < u16::MAX as usize / 2);

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum PublisherNackAction {
    #[default]
    None,
    Nack,
    KeyframeNeeded(PublisherNackEscalation),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PublisherNackEscalation {
    GapTooLarge,
    LedgerFull,
    RetryAgeExpired,
    RetryAttemptsExhausted,
    ReliableHoldExpired,
}

impl PublisherNackEscalation {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::GapTooLarge => "gap_too_large",
            Self::LedgerFull => "ledger_full",
            Self::RetryAgeExpired => "retry_age_expired",
            Self::RetryAttemptsExhausted => "retry_attempts_exhausted",
            Self::ReliableHoldExpired => "reliable_hold_expired",
        }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PublisherNackOutcome {
    pub media_ssrc: u32,
    pub lost_len: usize,
    pub action: PublisherNackAction,
}

const NO_OUTCOME: PublisherNackOutcome = PublisherNackOutcome {
    media_ssrc: 0,
    lost_len: 0,
    action: PublisherNackAction::None,
};

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PublisherPacket {
    pub sequence: u16,
    pub reliable_keyframe: bool,
    pub keyframe_start: bool,
    pub marker: bool,
}

impl PublisherPacket {
    pub fn datagram(sequence: u16) -> Self {
        Self {
            sequence,
            reliable_keyframe: false,
            keyframe_start: false,
            marker: false,
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct ReliableHold {
    first: u16,
    len: u16,
    received: [u64; RELIABLE_HOLD_WORDS],
    received_len: u16,
    since_ns: Option<i128>,
    ledgered: bool,
}

const IDLE_HOLD: ReliableHold = ReliableHold {
    first: 0,
    len: 0,
    received: [0; RELIABLE_HOLD_WORDS],
    received_len: 0,
    since_ns: None,
    ledgered: false,
};

impl ReliableHold {
    fn is_active(&self) -> bool {
        self.since_ns.is_some()
    }

    fn offset(&self, sequence: u16) -> Option<usize> {
        if !self.is_active() {
            return None;
        }
        let offset = usize::from(sequence.wrapping_sub(self.first));
        if offset < usize::from(self.len) {
            return Some(offset);
        }
        None
    }

    fn is_received(&self, offset: usize) -> bool {
        self.received[offset / 64] & (1u64 << (offset % 64)) != 0
    }

    fn mark_offset(&mut self, offset: usize) {
        assert!(offset < usize::from(self.len));
        if self.is_received(offset) {
            return;
        }
        self.received[offset / 64] |= 1u64 << (offset % 64);
        self.received_len += 1;
        assert!(self.received_len <= self.len);
    }

    fn missing_len(&self) -> usize {
        usize::from(self.len - self.received_len)
    }

    fn begin(&mut self, first: u16, len: usize, ledgered: bool, now_ns: i128) {
        assert!(!self.is_active());
        assert!(len > 0 && len <= PUBLISHER_RELIABLE_HOLD_SPAN_MAX);
        *self = IDLE_HOLD;
        self.first = first;
        self.len = len as u16;
        self.since_ns = Some(now_ns);
        self.ledgered = ledgered;
    }

    fn extend_to(&mut self, received_through: u16, end: u16, ledgered: bool) -> bool {
        assert!(self.is_active());
        let old_len = usize::from(self.len);
        let received_end = usize::from(received_through.wrapping_sub(self.first)) + 1;
        let new_len = usize::from(end.wrapping_sub(self.first));
        if new_len > PUBLISHER_RELIABLE_HOLD_SPAN_MAX
            || received_end < old_len
            || new_len < received_end
        {
            return false;
        }
        self.len = new_len as u16;
        let mut offset = old_len;
        while offset < received_end {
            self.mark_offset(offset);
            offset += 1;
        }
        self.ledgered = self.ledgered && ledgered;
        true
    }

    fn expired(&self, now_ns: i128) -> bool {
        match self.since_ns {
            Some(since_ns) => now_ns - since_ns >= PUBLISHER_RELIABLE_HOLD_MAX_NS,
            None => false,
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct PendingNack {
    missing_at_us: u64,
    sent_at_us: u64,
    sequence: u16,
    retries: u8,
    deferred: bool,
}

const _: () = assert!(core::mem::size_of::<PendingNack>() == 24);

const EMPTY_PENDING: PendingNack = PendingNack {
    missing_at_us: 0,
    sent_at_us: 0,
    sequence: 0,
    retries: 0,
    deferred: false,
};

impl PendingNack {
    fn missing(sequence: u16, now_us: u64, deferred: bool) -> Self {
        Self {
            missing_at_us: now_us,
            sent_at_us: 0,
            sequence,
            retries: 0,
            deferred,
        }
    }

    fn sent(&self) -> bool {
        self.retries > 0
    }

    fn prompt_due(&self) -> bool {
        !self.sent() && !self.deferred
    }

    fn escalation(&self, now_us: u64, timing: RecoveryTiming) -> Option<PublisherNackEscalation> {
        assert!(now_us >= self.missing_at_us);
        if now_us - self.missing_at_us >= timing.retry_age_us {
            return Some(PublisherNackEscalation::RetryAgeExpired);
        }
        if self.retries >= PUBLISHER_NACK_ATTEMPTS_MAX && self.resend_due(now_us, timing) {
            return Some(PublisherNackEscalation::RetryAttemptsExhausted);
        }
        None
    }

    fn resend_due(&self, now_us: u64, timing: RecoveryTiming) -> bool {
        assert!(now_us >= self.missing_at_us);
        if self.sent() {
            assert!(now_us >= self.sent_at_us);
            return now_us - self.sent_at_us >= timing.retry_interval_us;
        }
        if self.deferred {
            return now_us - self.missing_at_us >= timing.retry_interval_us;
        }
        true
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum NackBatch {
    Prompt,
    Due,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RecoveryTiming {
    pub retry_interval_us: u64,
    pub retry_age_us: u64,
}

pub const UNMEASURED_TIMING: RecoveryTiming = RecoveryTiming {
    retry_interval_us: PUBLISHER_NACK_RETRY_INTERVAL_US,
    retry_age_us: PUBLISHER_NACK_RETRY_AGE_MAX_US,
};

#[derive(Debug, Clone)]
pub struct PublisherNackLedger {
    ssrc: u32,
    started: bool,
    reliable_keyframes: bool,
    last: u16,
    hold: ReliableHold,
    pending: Box<[PendingNack; PUBLISHER_NACK_GAP_MAX]>,
    pending_len: u16,
    clock_high_us: u64,
    timing: RecoveryTiming,
}

impl Default for PublisherNackLedger {
    fn default() -> Self {
        Self {
            ssrc: 0,
            started: false,
            reliable_keyframes: false,
            last: 0,
            hold: IDLE_HOLD,
            pending: vec![EMPTY_PENDING; PUBLISHER_NACK_GAP_MAX]
                .into_boxed_slice()
                .try_into()
                .expect("publisher NACK ledger has PUBLISHER_NACK_GAP_MAX entries"),
            pending_len: 0,
            clock_high_us: 0,
            timing: UNMEASURED_TIMING,
        }
    }
}

impl PublisherNackLedger {
    pub fn ssrc(&self) -> u32 {
        self.ssrc
    }

    pub fn set_timing(&mut self, timing: RecoveryTiming) {
        self.timing = timing;
    }

    pub fn reset(&mut self, ssrc: u32) {
        assert!(ssrc != 0);
        self.clear_pending();
        self.ssrc = ssrc;
        self.started = false;
        self.reliable_keyframes = false;
        self.last = 0;
        self.hold = IDLE_HOLD;
        self.clock_high_us = 0;
        assert!(self.pending_len() == 0);
    }

    pub fn observe(
        &mut self,
        packet: PublisherPacket,
        now_ns: i128,
        out: &mut [u16],
    ) -> PublisherNackOutcome {
        let sequence = packet.sequence;
        if packet.reliable_keyframe {
            self.reliable_keyframes = true;
        }
        self.recover(sequence);
        if !self.started {
            self.started = true;
            self.last = sequence;
            return NO_OUTCOME;
        }
        match self.observe_held(packet, now_ns, out) {
            Some(outcome) => outcome,
            None => observe_gap(self, sequence, now_ns, out),
        }
    }

    fn clock_us(&mut self, now_ns: i128) -> u64 {
        let elapsed_us = if now_ns > 0 {
            (now_ns / 1_000) as u64
        } else {
            0
        };
        if elapsed_us > self.clock_high_us {
            self.clock_high_us = elapsed_us;
        }
        self.clock_high_us
    }

    fn pending_len(&self) -> usize {
        usize::from(self.pending_len)
    }

    pub fn recover(&mut self, sequence: u16) {
        if let Some(offset) = self.hold.offset(sequence) {
            self.hold.mark_offset(offset);
            if self.hold.missing_len() == 0 {
                self.hold = IDLE_HOLD;
            }
        }
        let mut index = 0;
        while index < self.pending_len() {
            if self.pending[index].sequence == sequence {
                self.remove_pending(index);
                continue;
            }
            index += 1;
        }
    }

    fn remove_pending(&mut self, index: usize) {
        let last = self.pending_len() - 1;
        assert!(index <= last);
        self.pending[index] = self.pending[last];
        self.pending[last] = EMPTY_PENDING;
        self.pending_len -= 1;
    }

    fn push_pending(&mut self, sequence: u16, now_us: u64, deferred: bool) {
        let index = self.pending_len();
        assert!(index < PUBLISHER_NACK_GAP_MAX);
        self.pending[index] = PendingNack::missing(sequence, now_us, deferred);
        self.pending_len += 1;
    }

    fn clear_pending(&mut self) {
        let pending_len = self.pending_len();
        let mut index = 0;
        while index < pending_len {
            self.pending[index] = EMPTY_PENDING;
            index += 1;
        }
        self.pending_len = 0;
    }

    fn append_gap(&mut self, missing: usize, deferred: bool, now_ns: i128) -> bool {
        assert!(missing > 0);
        assert!(self.pending_len() <= PUBLISHER_NACK_GAP_MAX);
        if missing > PUBLISHER_NACK_GAP_MAX - self.pending_len() {
            return false;
        }
        let now_us = self.clock_us(now_ns);
        let mut sequence = self.last.wrapping_add(1);
        let mut appended = 0;
        while appended < missing {
            self.push_pending(sequence, now_us, deferred);
            sequence = sequence.wrapping_add(1);
            appended += 1;
        }
        true
    }

    fn withdraw_held_deferred(&mut self) {
        assert!(self.hold.is_active());
        let mut index = 0;
        while index < self.pending_len() {
            let entry = self.pending[index];
            if entry.deferred && self.hold.offset(entry.sequence).is_some() {
                self.remove_pending(index);
                continue;
            }
            index += 1;
        }
        self.hold.ledgered = false;
    }

    fn emit_nack(
        &mut self,
        batch: NackBatch,
        now_ns: i128,
        out: &mut [u16],
    ) -> PublisherNackOutcome {
        assert!(out.len() >= PUBLISHER_NACK_BATCH_MAX);
        let timing = self.timing;
        let now_us = self.clock_us(now_ns);
        let pending_len = self.pending_len();
        let mut lost_len = 0;
        let mut index = 0;
        while index < pending_len && lost_len < PUBLISHER_NACK_BATCH_MAX {
            let mut entry = self.pending[index];
            let due = match batch {
                NackBatch::Prompt => entry.prompt_due(),
                NackBatch::Due => entry.resend_due(now_us, timing),
            };
            if due {
                out[lost_len] = entry.sequence;
                lost_len += 1;
                assert!(entry.retries < u8::MAX);
                entry.retries += 1;
                entry.sent_at_us = now_us;
                self.pending[index] = entry;
            }
            index += 1;
        }
        assert!(lost_len <= PUBLISHER_NACK_BATCH_MAX);
        if lost_len == 0 {
            return NO_OUTCOME;
        }
        PublisherNackOutcome {
            media_ssrc: self.ssrc,
            lost_len,
            action: PublisherNackAction::Nack,
        }
    }

    fn hold_gap(&mut self, sequence: u16, missing: usize, ledgered: bool, now_ns: i128) -> bool {
        if !self.reliable_keyframes {
            return false;
        }
        if self.hold.is_active() {
            return self.hold.extend_to(self.last, sequence, ledgered);
        }
        if missing > PUBLISHER_RELIABLE_HOLD_SPAN_MAX {
            return false;
        }
        self.hold
            .begin(self.last.wrapping_add(1), missing, ledgered, now_ns);
        true
    }

    fn observe_held(
        &mut self,
        packet: PublisherPacket,
        now_ns: i128,
        out: &mut [u16],
    ) -> Option<PublisherNackOutcome> {
        let offset = self.hold.offset(packet.sequence)?;
        if packet.reliable_keyframe && packet.keyframe_start {
            self.withdraw_held_deferred();
            let mut earlier = 0;
            while earlier < offset {
                self.hold.mark_offset(earlier);
                earlier += 1;
            }
        }
        if packet.reliable_keyframe && packet.marker {
            return Some(self.release_hold(now_ns, out));
        }
        Some(NO_OUTCOME)
    }

    fn release_hold(&mut self, now_ns: i128, out: &mut [u16]) -> PublisherNackOutcome {
        assert!(self.hold.is_active());
        let missing = self.hold.missing_len();
        if missing == 0 {
            self.hold = IDLE_HOLD;
            return NO_OUTCOME;
        }
        self.withdraw_held_deferred();
        if missing > PUBLISHER_NACK_GAP_MAX - self.pending_len() {
            return NO_OUTCOME;
        }
        let now_us = self.clock_us(now_ns);
        let hold = self.hold;
        let mut offset = 0;
        while offset < usize::from(hold.len) {
            if !hold.is_received(offset) {
                self.push_pending(hold.first.wrapping_add(offset as u16), now_us, false);
            }
            offset += 1;
        }
        self.hold = IDLE_HOLD;
        self.emit_nack(NackBatch::Prompt, now_ns, out)
    }

    fn escalate(&mut self, reason: PublisherNackEscalation) -> PublisherNackOutcome {
        let media_ssrc = self.ssrc;
        self.hold = IDLE_HOLD;
        self.clear_pending();
        PublisherNackOutcome {
            media_ssrc,
            lost_len: 0,
            action: PublisherNackAction::KeyframeNeeded(reason),
        }
    }

    pub fn next_due(&mut self, now_ns: i128, out: &mut [u16]) -> PublisherNackOutcome {
        if self.hold.expired(now_ns) {
            if !self.hold.ledgered {
                return self.escalate(PublisherNackEscalation::ReliableHoldExpired);
            }
            self.hold = IDLE_HOLD;
        }
        if self.pending_len() == 0 {
            return NO_OUTCOME;
        }
        if let Some(reason) = self.expire_pending(now_ns) {
            return PublisherNackOutcome {
                media_ssrc: self.ssrc,
                lost_len: 0,
                action: PublisherNackAction::KeyframeNeeded(reason),
            };
        }
        self.emit_nack(NackBatch::Due, now_ns, out)
    }

    fn expire_pending(&mut self, now_ns: i128) -> Option<PublisherNackEscalation> {
        let timing = self.timing;
        let now_us = self.clock_us(now_ns);
        let mut reason = None;
        let mut index = 0;
        while index < self.pending_len() {
            match self.pending[index].escalation(now_us, timing) {
                Some(expired) => {
                    if reason.is_none() {
                        reason = Some(expired);
                    }
                    self.remove_pending(index);
                }
                None => index += 1,
            }
        }
        reason
    }
}

fn observe_gap(
    ledger: &mut PublisherNackLedger,
    sequence: u16,
    now_ns: i128,
    out: &mut [u16],
) -> PublisherNackOutcome {
    let delta = i32::from(sequence.wrapping_sub(ledger.last) as i16);
    if delta <= 0 {
        return NO_OUTCOME;
    }
    if delta == 1 {
        ledger.last = sequence;
        return NO_OUTCOME;
    }
    let missing = (delta - 1) as usize;
    if ledger.reliable_keyframes && missing > PUBLISHER_NACK_PROMPT_GAP_MAX {
        return observe_long_reliable_gap(ledger, sequence, missing, now_ns);
    }
    if missing > PUBLISHER_NACK_GAP_MAX {
        ledger.last = sequence;
        return ledger.escalate(PublisherNackEscalation::GapTooLarge);
    }
    if !ledger.append_gap(missing, false, now_ns) {
        let held = ledger.hold_gap(sequence, missing, false, now_ns);
        ledger.last = sequence;
        if held {
            return NO_OUTCOME;
        }
        return ledger.escalate(PublisherNackEscalation::LedgerFull);
    }
    ledger.last = sequence;
    ledger.emit_nack(NackBatch::Prompt, now_ns, out)
}

fn observe_long_reliable_gap(
    ledger: &mut PublisherNackLedger,
    sequence: u16,
    missing: usize,
    now_ns: i128,
) -> PublisherNackOutcome {
    assert!(ledger.reliable_keyframes);
    assert!(missing > PUBLISHER_NACK_PROMPT_GAP_MAX);
    let ledgered = missing <= PUBLISHER_NACK_GAP_MAX && ledger.append_gap(missing, true, now_ns);
    let held = ledger.hold_gap(sequence, missing, ledgered, now_ns);
    ledger.last = sequence;
    if held {
        return NO_OUTCOME;
    }
    if ledgered {
        return NO_OUTCOME;
    }
    if missing > PUBLISHER_NACK_GAP_MAX {
        return ledger.escalate(PublisherNackEscalation::GapTooLarge);
    }
    ledger.escalate(PublisherNackEscalation::LedgerFull)
}
