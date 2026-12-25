// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{HashMap, VecDeque};
use std::fmt::Write as _;
use std::ops::Deref;
use std::sync::{Arc, OnceLock};
use std::time::Duration;

use fluxer_voice_protocol::signalling::VoiceOpcode;
use serde_json::Value;
use tokio::time::Instant;

use crate::channel::api::OwnerToken;
use crate::signalling::api::{DeliveryError, SessionHandle, SessionMessage};
use crate::signalling::fanout::{CoalescingQueue, FrameKey, Overflow, QueueSnapshot, frame_key};
use crate::signalling::metrics::SignallingMetrics;
use crate::signalling::payload::{
    SERVER_BINARY_HEADER_BYTES, binary_header, binary_payload_bytes_max, encode_binary,
    frame_bytes_max,
};
use crate::signalling::session::{Outbound, SharedHeader};

pub const SEQ_SPACE: u32 = 0x1_0000;
pub const SEQ_MAX: i32 = u16::MAX as i32;
pub const RESUME_BUFFER_FRAMES_MAX: usize = 1024;
pub const RESUME_BUFFER_BYTES_MAX: usize = 4 * 1024 * 1024;
pub const CHANNEL_REPLAY_BYTES_MAX: usize = 64 * 1024 * 1024;
pub const DEFERRED_QUEUE_BYTES_MAX: usize = 4 * 1024 * 1024;
pub const RESUME_WINDOW: Duration = Duration::from_secs(60);
pub const RESUME_WINDOW_FLOOR: Duration = Duration::from_secs(1);

pub fn resume_deadline(heard_at: Instant, now: Instant) -> Instant {
    (heard_at + RESUME_WINDOW).max(now + RESUME_WINDOW_FLOOR)
}

#[derive(Clone, Debug)]
pub struct TextPayload {
    value: Arc<Value>,
    json: Arc<str>,
    downgraded: Arc<OnceLock<Option<TextPayload>>>,
}

impl TextPayload {
    pub fn new(value: Value) -> Self {
        let json = Arc::from(value.to_string());
        Self {
            value: Arc::new(value),
            json,
            downgraded: Arc::default(),
        }
    }

    pub fn json(&self) -> &str {
        &self.json
    }

    pub fn into_value(self) -> Value {
        Arc::unwrap_or_clone(self.value)
    }

    pub fn downgraded(&self, downgrade: impl FnOnce(&Value) -> Option<Value>) -> Option<Self> {
        self.downgraded
            .get_or_init(|| downgrade(&self.value).map(Self::new))
            .clone()
    }
}

impl Deref for TextPayload {
    type Target = Value;

    fn deref(&self) -> &Value {
        &self.value
    }
}

impl PartialEq for TextPayload {
    fn eq(&self, other: &Self) -> bool {
        self.json == other.json
    }
}

impl Eq for TextPayload {}

impl From<Value> for TextPayload {
    fn from(value: Value) -> Self {
        Self::new(value)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ServerFrame {
    Text { op: VoiceOpcode, d: TextPayload },
    Binary { op: VoiceOpcode, payload: Vec<u8> },
    Shared { op: VoiceOpcode, payload: Arc<[u8]> },
}

impl ServerFrame {
    pub fn text(op: VoiceOpcode, d: Value) -> Self {
        Self::Text {
            op,
            d: TextPayload::new(d),
        }
    }

    pub fn op(&self) -> VoiceOpcode {
        match self {
            Self::Text { op, .. } | Self::Binary { op, .. } | Self::Shared { op, .. } => *op,
        }
    }

    fn binary_payload_bytes(&self) -> Option<usize> {
        match self {
            Self::Text { .. } => None,
            Self::Binary { payload, .. } => Some(payload.len()),
            Self::Shared { payload, .. } => Some(payload.len()),
        }
    }

    fn frame_bytes_max(&self) -> usize {
        frame_bytes_max(self.op())
    }

    fn wire_bytes(&self, seq: u16) -> usize {
        match self {
            Self::Text { op, d } => text_envelope_bytes(op.value(), d.json().len(), seq),
            Self::Binary { payload, .. } => SERVER_BINARY_HEADER_BYTES + payload.len(),
            Self::Shared { payload, .. } => SERVER_BINARY_HEADER_BYTES + payload.len(),
        }
    }

    fn checked_wire_bytes(&self, seq: u16) -> Result<usize, EncodeError> {
        let bytes = self.wire_bytes(seq);
        if bytes > self.frame_bytes_max() {
            return Err(EncodeError::FrameTooLarge(bytes));
        }
        Ok(bytes)
    }

    fn replayable(&self) -> bool {
        !matches!(
            self,
            Self::Binary {
                op: VoiceOpcode::MlsWelcome,
                ..
            } | Self::Shared {
                op: VoiceOpcode::MlsWelcome,
                ..
            }
        )
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
pub enum EncodeError {
    #[error("encoded frame of {0} bytes exceeds the frame limit of its opcode")]
    FrameTooLarge(usize),
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Eviction {
    #[default]
    None,
    Count,
    Bytes,
    CountAndBytes,
    SequenceAmbiguity,
}

impl Eviction {
    fn merge(self, other: Self) -> Self {
        match (self, other) {
            (Self::SequenceAmbiguity, _) | (_, Self::SequenceAmbiguity) => Self::SequenceAmbiguity,
            (Self::None, reason) | (reason, Self::None) => reason,
            (Self::Count, Self::Count) => Self::Count,
            (Self::Bytes, Self::Bytes) => Self::Bytes,
            _ => Self::CountAndBytes,
        }
    }

    fn full(count: bool, bytes: bool) -> Self {
        match (count, bytes) {
            (false, false) => Self::None,
            (true, false) => Self::Count,
            (false, true) => Self::Bytes,
            (true, true) => Self::CountAndBytes,
        }
    }
}

const TEXT_ENVELOPE_OP: &str = "{\"op\":";
const TEXT_ENVELOPE_D: &str = ",\"d\":";
const TEXT_ENVELOPE_SEQ: &str = ",\"seq\":";
const TEXT_ENVELOPE_END: &str = "}";

fn decimal_digits(value: u16) -> usize {
    match value {
        0..=9 => 1,
        10..=99 => 2,
        100..=999 => 3,
        1_000..=9_999 => 4,
        _ => 5,
    }
}

fn text_envelope_bytes(op: u8, d_bytes: usize, seq: u16) -> usize {
    TEXT_ENVELOPE_OP.len()
        + decimal_digits(u16::from(op))
        + TEXT_ENVELOPE_D.len()
        + d_bytes
        + TEXT_ENVELOPE_SEQ.len()
        + decimal_digits(seq)
        + TEXT_ENVELOPE_END.len()
}

fn text_envelope(op: u8, d: &str, seq: u16) -> String {
    let mut text = String::with_capacity(text_envelope_bytes(op, d.len(), seq));
    text.push_str(TEXT_ENVELOPE_OP);
    write!(text, "{op}").expect("writing to a string cannot fail");
    text.push_str(TEXT_ENVELOPE_D);
    text.push_str(d);
    text.push_str(TEXT_ENVELOPE_SEQ);
    write!(text, "{seq}").expect("writing to a string cannot fail");
    text.push_str(TEXT_ENVELOPE_END);
    text
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Buffered {
    pub seq: u16,
    pub op: VoiceOpcode,
    replayable: bool,
    pub encoded: Outbound,
}

impl Buffered {
    pub fn new(seq: u16, frame: ServerFrame) -> Result<Self, EncodeError> {
        frame.checked_wire_bytes(seq)?;
        let op = frame.op();
        let replayable = frame.replayable();
        let encoded = match frame {
            ServerFrame::Text { op, d } => {
                Outbound::Text(text_envelope(op.value(), d.json(), seq).into())
            }
            ServerFrame::Binary { op, payload } => {
                Outbound::Binary(encode_binary(seq, op.value(), &payload))
            }
            ServerFrame::Shared { op, payload } => Outbound::SharedBinary {
                header: SharedHeader::Call(binary_header(seq, op.value())),
                payload,
            },
        };
        Ok(Self {
            seq,
            op,
            replayable,
            encoded,
        })
    }

    pub fn message(&self) -> SessionMessage {
        SessionMessage::Deliver {
            seq: self.seq,
            encoded: self.encoded.clone(),
        }
    }

    pub fn wire_bytes(&self) -> usize {
        self.encoded.len()
    }

    fn charged_bytes(&self) -> usize {
        match &self.encoded {
            Outbound::SharedBinary { header, .. } => header.as_bytes().len(),
            Outbound::Text(_) | Outbound::Binary(_) => self.wire_bytes(),
        }
    }

    fn shared_payload(&self) -> Option<&Arc<[u8]>> {
        match &self.encoded {
            Outbound::SharedBinary { payload, .. } => Some(payload),
            Outbound::Text(_) | Outbound::Binary(_) => None,
        }
    }

    fn replayable(&self) -> bool {
        self.replayable
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Retained {
    seq: u16,
    kept: Option<Buffered>,
}

impl Retained {
    fn new(entry: Buffered) -> Self {
        let seq = entry.seq;
        let kept = entry.replayable().then_some(entry);
        Self { seq, kept }
    }

    fn with_message(entry: Buffered) -> (Self, SessionMessage) {
        if entry.replayable() {
            let message = entry.message();
            return (Self::new(entry), message);
        }
        let seq = entry.seq;
        let message = SessionMessage::Deliver {
            seq,
            encoded: entry.encoded,
        };
        (Self { seq, kept: None }, message)
    }

    fn wire_bytes(&self) -> usize {
        self.kept.as_ref().map_or(0, Buffered::wire_bytes)
    }

    fn charged_bytes(&self) -> usize {
        self.kept.as_ref().map_or(0, Buffered::charged_bytes)
    }

    fn shared_payload(&self) -> Option<&Arc<[u8]>> {
        self.kept.as_ref().and_then(Buffered::shared_payload)
    }
}

fn next_seq(seq: i32) -> u16 {
    assert!((-1..=SEQ_MAX).contains(&seq));
    u16::try_from((seq + 1).rem_euclid(SEQ_SPACE as i32)).expect("the sequence wraps at u16")
}

fn is_origin(first: u16, seq_ack: i32, wrapped: bool) -> bool {
    match (first, wrapped) {
        (0, false) => seq_ack == -1,
        (0, true) => seq_ack == SEQ_MAX,
        (first, _) => seq_ack == i32::from(first) - 1,
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ResumeBuffer {
    seq: i32,
    acknowledged_seq: i32,
    wrapped: bool,
    wire_bytes: usize,
    charged_bytes: usize,
    unacknowledged_count: u32,
    resume_valid: bool,
    eviction: Eviction,
    frames: VecDeque<Retained>,
    shared_retained: Vec<Arc<[u8]>>,
    shared_released: Vec<Arc<[u8]>>,
    evicted_frames: u64,
}

impl Default for ResumeBuffer {
    fn default() -> Self {
        Self {
            seq: -1,
            acknowledged_seq: -1,
            wrapped: false,
            wire_bytes: 0,
            charged_bytes: 0,
            unacknowledged_count: 0,
            resume_valid: true,
            eviction: Eviction::None,
            frames: VecDeque::new(),
            shared_retained: Vec::new(),
            shared_released: Vec::new(),
            evicted_frames: 0,
        }
    }
}

impl ResumeBuffer {
    pub fn prepare_next(&self, frame: ServerFrame) -> Result<Buffered, EncodeError> {
        if let Some(bytes) = frame.binary_payload_bytes() {
            assert!(bytes <= binary_payload_bytes_max(frame.op()));
        }
        Buffered::new(next_seq(self.seq), frame)
    }

    pub fn frame_count(&self) -> usize {
        self.frames.len()
    }

    pub fn charged_bytes(&self) -> usize {
        self.charged_bytes
    }

    pub fn resume_valid(&self) -> bool {
        self.resume_valid
    }

    pub fn last_seq(&self) -> i32 {
        self.seq
    }

    pub fn next_seq(&self) -> u16 {
        next_seq(self.seq)
    }

    pub fn continue_after(&mut self, last_seq: u16) -> bool {
        if self.seq != -1 || !self.frames.is_empty() || self.unacknowledged_count != 0 {
            return false;
        }
        self.seq = i32::from(last_seq);
        self.acknowledged_seq = self.seq;
        true
    }

    pub fn eviction(&self) -> Eviction {
        self.eviction
    }

    fn push_retained(&mut self, entry: Retained, byte_limit: usize) -> Eviction {
        assert!(byte_limit <= RESUME_BUFFER_BYTES_MAX);
        assert_eq!(entry.seq, next_seq(self.seq));
        assert!(self.frames.len() <= RESUME_BUFFER_FRAMES_MAX);
        assert!(self.wire_bytes <= RESUME_BUFFER_BYTES_MAX);
        let prior = self.eviction;
        self.wrapped = self.wrapped || self.seq == SEQ_MAX;
        self.seq = i32::from(entry.seq);
        self.unacknowledged_count = (self.unacknowledged_count + 1).min(SEQ_SPACE);
        self.resume_valid = self.resume_valid && self.unacknowledged_count < SEQ_SPACE;
        let eviction = if self.resume_valid {
            self.append_capped(entry, byte_limit)
        } else {
            self.evicted_frames += self.frames.len() as u64;
            self.forget_all();
            Eviction::SequenceAmbiguity
        };
        assert!(self.frames.len() <= RESUME_BUFFER_FRAMES_MAX);
        assert!(self.wire_bytes <= RESUME_BUFFER_BYTES_MAX);
        assert!(self.charged_bytes <= byte_limit);
        self.eviction = prior.merge(eviction);
        if self.eviction == prior {
            Eviction::None
        } else {
            self.eviction
        }
    }

    fn append_capped(&mut self, entry: Retained, byte_limit: usize) -> Eviction {
        let entry_charge = entry.charged_bytes();
        let entry_wire = entry.wire_bytes();
        if entry_charge > byte_limit {
            self.evicted_frames += self.frames.len() as u64 + 1;
            self.forget_all();
            return Eviction::Bytes;
        }
        let mut eviction = Eviction::None;
        loop {
            let reason = Eviction::full(
                self.frames.len() >= RESUME_BUFFER_FRAMES_MAX,
                self.charged_bytes > byte_limit - entry_charge
                    || self.wire_bytes > RESUME_BUFFER_BYTES_MAX - entry_wire,
            );
            if reason == Eviction::None {
                break;
            }
            let oldest = self
                .frames
                .pop_front()
                .expect("a full buffer contains frames");
            self.forget(oldest);
            self.evicted_frames += 1;
            eviction = eviction.merge(reason);
        }
        self.wire_bytes += entry_wire;
        self.charged_bytes += entry_charge;
        if let Some(payload) = entry.shared_payload() {
            self.shared_retained.push(payload.clone());
        }
        self.frames.push_back(entry);
        eviction
    }

    fn forget(&mut self, entry: Retained) {
        assert!(entry.wire_bytes() <= self.wire_bytes);
        assert!(entry.charged_bytes() <= self.charged_bytes);
        self.wire_bytes -= entry.wire_bytes();
        self.charged_bytes -= entry.charged_bytes();
        if let Some(payload) = entry.shared_payload() {
            self.shared_released.push(payload.clone());
        }
    }

    fn forget_all(&mut self) {
        while let Some(entry) = self.frames.pop_front() {
            self.forget(entry);
        }
        assert_eq!(self.wire_bytes, 0);
        assert_eq!(self.charged_bytes, 0);
    }

    fn replay_start(&self, seq_ack: i32) -> Option<usize> {
        if !self.resume_valid {
            return None;
        }
        let Some(first) = self.frames.front() else {
            return (seq_ack == self.seq).then_some(0);
        };
        match self
            .frames
            .iter()
            .position(|frame| i32::from(frame.seq) == seq_ack)
        {
            Some(index) => Some(index + 1),
            None => is_origin(first.seq, seq_ack, self.wrapped).then_some(0),
        }
    }

    pub fn can_replay_after(&self, seq_ack: i32) -> bool {
        self.replay_start(seq_ack).is_some_and(|start| {
            self.frames
                .iter()
                .skip(start)
                .all(|frame| frame.kept.is_some())
        })
    }

    pub fn replay_after(&self, seq_ack: i32) -> Vec<Buffered> {
        assert!(self.resume_valid, "replay of an invalid resume buffer");
        let start = self.replay_start(seq_ack).unwrap_or(0);
        self.frames
            .iter()
            .skip(start)
            .filter_map(|frame| frame.kept.clone())
            .collect()
    }

    pub fn ack(&mut self, seq_ack: i32) {
        if !self.resume_valid {
            return;
        }
        assert!(self.frames.len() <= RESUME_BUFFER_FRAMES_MAX);
        assert!(self.wire_bytes <= RESUME_BUFFER_BYTES_MAX);
        if self.acknowledged_seq == seq_ack {
            return;
        }
        let Some(first) = self.frames.front().map(|frame| frame.seq) else {
            assert_eq!(self.wire_bytes, 0);
            if self.seq >= 0 && seq_ack == self.seq {
                self.acknowledged_seq = seq_ack;
                self.unacknowledged_count = 0;
                self.eviction = Eviction::None;
            }
            return;
        };
        let removed = acknowledged_prefix(first, self.frames.len(), seq_ack);
        if removed == 0 {
            if is_origin(first, seq_ack, self.wrapped) {
                self.acknowledged_seq = seq_ack;
                self.unacknowledged_count = u32::try_from(self.frames.len())
                    .expect("the buffer contains at most RESUME_BUFFER_FRAMES_MAX frames");
                self.eviction = Eviction::None;
            }
            return;
        }
        for _ in 0..removed {
            let frame = self
                .frames
                .pop_front()
                .expect("the acknowledged prefix is retained");
            self.forget(frame);
        }
        let remaining = u32::try_from(self.frames.len())
            .expect("the buffer contains at most RESUME_BUFFER_FRAMES_MAX frames");
        assert!(remaining <= self.unacknowledged_count);
        self.acknowledged_seq = seq_ack;
        self.unacknowledged_count = remaining;
        self.eviction = Eviction::None;
    }

    pub fn reset_history(&mut self) {
        self.forget_all();
        self.acknowledged_seq = self.seq;
        self.unacknowledged_count = 0;
        self.resume_valid = true;
        self.eviction = Eviction::None;
    }

    pub fn invalidate_history(&mut self) {
        self.forget_all();
        self.unacknowledged_count = 0;
        self.resume_valid = false;
    }
}

fn acknowledged_prefix(first: u16, frame_count: usize, seq_ack: i32) -> usize {
    if !(0..=SEQ_MAX).contains(&seq_ack) {
        return 0;
    }
    let offset = usize::try_from((seq_ack - i32::from(first)).rem_euclid(SEQ_SPACE as i32))
        .expect("a wrapped offset is non-negative");
    if offset < frame_count { offset + 1 } else { 0 }
}

#[derive(Debug, Default)]
pub struct ReplayAccounting {
    pub sessions: usize,
    private_bytes: usize,
    shared_bytes: usize,
    shared: HashMap<usize, SharedRetention>,
    metrics: Arc<SignallingMetrics>,
}

#[derive(Clone, Copy, Debug)]
struct SharedRetention {
    bytes: usize,
    holders: usize,
}

fn shared_key(payload: &Arc<[u8]>) -> usize {
    Arc::as_ptr(payload).cast::<u8>() as usize
}

impl ReplayAccounting {
    pub fn new(metrics: Arc<SignallingMetrics>) -> Self {
        Self {
            metrics,
            ..Self::default()
        }
    }

    pub fn retained_bytes(&self) -> usize {
        self.private_bytes + self.shared_bytes
    }

    pub fn shared_bytes(&self) -> usize {
        self.shared_bytes
    }

    fn peer_byte_limit(&self) -> usize {
        RESUME_BUFFER_BYTES_MAX.min(CHANNEL_REPLAY_BYTES_MAX / self.sessions.max(1))
    }

    fn admit(&mut self, buffer: &mut ResumeBuffer, entry: Retained) -> Eviction {
        assert!(buffer.charged_bytes() <= self.private_bytes);
        let others = self.private_bytes - buffer.charged_bytes();
        let incoming = entry
            .shared_payload()
            .filter(|payload| !self.shared.contains_key(&shared_key(payload)))
            .map_or(0, |payload| payload.len());
        let used = others + self.shared_bytes + incoming;
        let limit = self
            .peer_byte_limit()
            .min(CHANNEL_REPLAY_BYTES_MAX.saturating_sub(used));
        let before = buffer.charged_bytes();
        let eviction = buffer.push_retained(entry, limit);
        self.settle(before, buffer);
        eviction
    }

    fn settle(&mut self, before: usize, buffer: &mut ResumeBuffer) {
        assert!(before <= self.private_bytes);
        self.private_bytes = self.private_bytes - before + buffer.charged_bytes();
        for payload in std::mem::take(&mut buffer.shared_retained) {
            let retention = self
                .shared
                .entry(shared_key(&payload))
                .or_insert(SharedRetention {
                    bytes: payload.len(),
                    holders: 0,
                });
            if retention.holders == 0 {
                self.shared_bytes += retention.bytes;
            }
            retention.holders += 1;
        }
        for payload in std::mem::take(&mut buffer.shared_released) {
            let key = shared_key(&payload);
            let retention = self
                .shared
                .get_mut(&key)
                .expect("a released payload was retained");
            retention.holders -= 1;
            if retention.holders == 0 {
                self.shared_bytes -= retention.bytes;
                self.shared.remove(&key);
            }
        }
        self.metrics
            .record_replay_evictions(std::mem::take(&mut buffer.evicted_frames));
        assert!(self.retained_bytes() <= CHANNEL_REPLAY_BYTES_MAX);
    }
}

pub fn frame_wire_bytes(frame: &ServerFrame) -> Result<usize, EncodeError> {
    frame.checked_wire_bytes(u16::MAX)
}

#[derive(Debug, PartialEq, Eq)]
pub enum Delivered {
    Sent { seq: u16, eviction: Eviction },
    Retained { seq: u16, eviction: Eviction },
    Overloaded { seq: u16, eviction: Eviction },
}

#[derive(Debug, PartialEq, Eq)]
pub enum Deferral {
    Deferred,
    Overflow {
        limit: Overflow,
        incoming_frame_wire_bytes: usize,
    },
    Unkeyed,
}

#[derive(Debug, PartialEq, Eq)]
pub enum Offer {
    Sent { seq: u16, eviction: Eviction },
    Backpressured,
    Complete,
}

#[derive(Debug)]
pub struct Replay {
    pub frames: Vec<Buffered>,
    pub last_seq: i32,
    pub previous: Option<SessionHandle>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
pub enum ResumeRefused {
    #[error("the resume grace expired")]
    GraceExpired,
    #[error("the acknowledged sequence is outside the replay history")]
    Stale,
}

#[derive(Debug)]
pub struct PeerReplay {
    buffer: ResumeBuffer,
    deferred: CoalescingQueue<FrameKey, ServerFrame>,
    owner: Option<SessionHandle>,
    grace_deadline: Option<Instant>,
}

impl PeerReplay {
    pub fn new(owner: SessionHandle) -> Self {
        Self {
            buffer: ResumeBuffer::default(),
            deferred: CoalescingQueue::new(None, DEFERRED_QUEUE_BYTES_MAX),
            owner: Some(owner),
            grace_deadline: None,
        }
    }

    pub fn buffer(&self) -> &ResumeBuffer {
        &self.buffer
    }

    pub fn next_seq(&self) -> u16 {
        self.buffer.next_seq()
    }

    pub fn continue_after(&mut self, last_seq: u16) -> bool {
        self.buffer.continue_after(last_seq)
    }

    pub fn owner(&self) -> Option<OwnerToken> {
        self.owner.as_ref().map(SessionHandle::owner)
    }

    pub fn owner_current(&self, owner: OwnerToken) -> bool {
        self.owner() == Some(owner)
    }

    pub fn grace_deadline(&self) -> Option<Instant> {
        self.grace_deadline
    }

    pub fn grace_expired(&self, now: Instant) -> bool {
        self.grace_deadline.is_some_and(|deadline| now >= deadline)
    }

    pub fn deferred_snapshot(&self) -> QueueSnapshot {
        self.deferred.snapshot()
    }

    pub fn session(&self) -> Option<&SessionHandle> {
        self.owner.as_ref()
    }

    pub fn deferred_is_empty(&self) -> bool {
        self.deferred.is_empty()
    }

    pub fn release_owner(&mut self) -> Option<SessionHandle> {
        self.deferred.clear();
        self.owner.take()
    }

    pub fn start_grace(&mut self, deadline: Instant) {
        self.grace_deadline = Some(deadline);
    }

    pub fn suspend(&mut self, owner: OwnerToken, deadline: Instant) -> bool {
        if !self.owner_current(owner) {
            return false;
        }
        self.release_owner();
        self.start_grace(deadline);
        true
    }

    pub fn resume(
        &mut self,
        session: SessionHandle,
        seq_ack: i32,
        now: Instant,
        accounting: &mut ReplayAccounting,
    ) -> Result<Replay, ResumeRefused> {
        if self.grace_expired(now) {
            return Err(ResumeRefused::GraceExpired);
        }
        if !self.buffer.can_replay_after(seq_ack) {
            return Err(ResumeRefused::Stale);
        }
        let frames = self.buffer.replay_after(seq_ack);
        let last_seq = self.buffer.last_seq();
        self.acknowledge(seq_ack, accounting);
        self.grace_deadline = None;
        self.deferred.clear();
        let previous = self.owner.replace(session);
        Ok(Replay {
            frames,
            last_seq,
            previous,
        })
    }

    pub fn acknowledge(&mut self, seq_ack: i32, accounting: &mut ReplayAccounting) {
        let before = self.buffer.charged_bytes();
        self.buffer.ack(seq_ack);
        accounting.settle(before, &mut self.buffer);
    }

    pub fn reset_history(&mut self, accounting: &mut ReplayAccounting) {
        let before = self.buffer.charged_bytes();
        self.buffer.reset_history();
        accounting.settle(before, &mut self.buffer);
    }

    pub fn invalidate_history(&mut self, accounting: &mut ReplayAccounting) {
        let before = self.buffer.charged_bytes();
        self.buffer.invalidate_history();
        accounting.settle(before, &mut self.buffer);
    }

    pub fn deliver(
        &mut self,
        frame: ServerFrame,
        accounting: &mut ReplayAccounting,
    ) -> Result<Delivered, EncodeError> {
        let buffered = self.buffer.prepare_next(frame)?;
        let seq = buffered.seq;
        let Some(owner) = self.owner.as_ref() else {
            let eviction = accounting.admit(&mut self.buffer, Retained::new(buffered));
            return Ok(Delivered::Retained { seq, eviction });
        };
        let (retained, message) = Retained::with_message(buffered);
        let eviction = accounting.admit(&mut self.buffer, retained);
        Ok(match owner.try_deliver(message) {
            Ok(()) => Delivered::Sent { seq, eviction },
            Err(DeliveryError::Full) => Delivered::Overloaded { seq, eviction },
            Err(DeliveryError::Closed) => Delivered::Retained { seq, eviction },
        })
    }

    pub fn defer(&mut self, frame: ServerFrame) -> Result<Deferral, EncodeError> {
        let bytes = frame_wire_bytes(&frame)?;
        let Some(key) = frame_key(&frame) else {
            return Ok(Deferral::Unkeyed);
        };
        Ok(match self.deferred.put(key, frame, bytes) {
            Ok(()) => Deferral::Deferred,
            Err(limit) => Deferral::Overflow {
                limit,
                incoming_frame_wire_bytes: bytes,
            },
        })
    }

    pub fn offer_bootstrap(
        &mut self,
        frame: ServerFrame,
        accounting: &mut ReplayAccounting,
    ) -> Result<Offer, EncodeError> {
        let buffered = self.buffer.prepare_next(frame)?;
        let owner = self
            .owner
            .as_ref()
            .expect("bootstrap frames go to an attached owner");
        let (retained, message) = Retained::with_message(buffered);
        if owner.try_deliver(message).is_err() {
            return Ok(Offer::Backpressured);
        }
        let seq = retained.seq;
        let eviction = accounting.admit(&mut self.buffer, retained);
        Ok(Offer::Sent { seq, eviction })
    }

    pub fn offer_deferred(
        &mut self,
        accounting: &mut ReplayAccounting,
    ) -> Result<Offer, EncodeError> {
        let Some(frame) = self.deferred.peek().cloned() else {
            return Ok(Offer::Complete);
        };
        let offer = self.offer_bootstrap(frame, accounting)?;
        if let Offer::Sent { .. } = offer {
            self.deferred
                .take()
                .expect("the offered frame is still queued");
        }
        Ok(offer)
    }
}
