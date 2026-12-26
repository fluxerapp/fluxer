// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, VecDeque};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard};

use fluxer_voice_dave::server::{DaveFrame, DaveInput};
use fluxer_voice_protocol::signalling::{VoiceCloseCode, VoiceOpcode};
use serde_json::{Value, json};

use crate::channel::api::{OwnerToken, RosterKey};
use crate::signalling::payload::MLS_FRAME_BYTES_MAX;
use crate::signalling::resume::{RESUME_BUFFER_BYTES_MAX, ServerFrame};
use crate::signalling::session::Close;

pub const DAVE_CONTROL_ITEMS_MAX: usize = 512;
pub const DAVE_CONTROL_BYTES_MAX: usize = RESUME_BUFFER_BYTES_MAX;
pub const DAVE_COMMITS_QUEUED_MAX: usize = 64;
pub const DAVE_COMMITS_QUEUED_PER_CONNECTION_MAX: usize = 2;
pub const DAVE_CALL_ROOM_BYTES_MAX: usize = (DAVE_COMMITS_QUEUED_MAX + 1) * MLS_FRAME_BYTES_MAX;

pub const fn call_room_items(room_connections: usize) -> usize {
    let connections = if room_connections > DAVE_CONTROL_ITEMS_MAX {
        room_connections
    } else {
        DAVE_CONTROL_ITEMS_MAX
    };
    connections.saturating_add(DAVE_COMMITS_QUEUED_MAX)
}

pub const fn queued_items_max(room_connections: usize) -> usize {
    call_room_items(room_connections).saturating_mul(2)
}

pub mod reason {
    pub const INVALID_DAVE_FRAME: &str = "invalid_dave_frame";
    pub const INVALID_DAVE_TRANSITION_READY: &str = "invalid_dave_transition_ready";
    pub const INVALID_DAVE_COMMIT_WELCOME: &str = "invalid_dave_commit_welcome";
    pub const DAVE_CONTROL_OVERLOADED: &str = "dave_control_overloaded";
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DaveControl {
    KeyPackage(Vec<u8>),
    EarlyKeyPackage(Vec<u8>),
    CommitWelcome(Vec<u8>),
    TransitionReady(u16),
    InvalidCommitWelcome(u16),
}

impl DaveControl {
    pub fn input<'a>(&'a self, peer: &'a str) -> DaveInput<'a> {
        match self {
            Self::KeyPackage(key_package) => DaveInput::KeyPackage {
                key: peer,
                key_package,
            },
            Self::EarlyKeyPackage(key_package) => DaveInput::EarlyKeyPackage {
                key: peer,
                key_package,
            },
            Self::CommitWelcome(payload) => DaveInput::CommitWelcome { key: peer, payload },
            Self::TransitionReady(transition_id) => DaveInput::TransitionReady {
                key: peer,
                transition_id: *transition_id,
            },
            Self::InvalidCommitWelcome(transition_id) => DaveInput::InvalidCommitWelcome {
                key: peer,
                transition_id: *transition_id,
            },
        }
    }
}

pub fn transition_ready(d: &Value) -> Result<DaveControl, Close> {
    let transition_id = transition_id(d, reason::INVALID_DAVE_TRANSITION_READY)?;
    Ok(DaveControl::TransitionReady(transition_id))
}

pub fn invalid_commit_welcome(d: &Value) -> Result<DaveControl, Close> {
    let transition_id = transition_id(d, reason::INVALID_DAVE_COMMIT_WELCOME)?;
    Ok(DaveControl::InvalidCommitWelcome(transition_id))
}

pub fn key_package(payload: Vec<u8>) -> Result<DaveControl, Close> {
    if payload.is_empty() {
        return Err(Close::new(
            VoiceCloseCode::DecodeError.value(),
            reason::INVALID_DAVE_FRAME,
        ));
    }
    Ok(DaveControl::KeyPackage(payload))
}

pub fn binary(op: VoiceOpcode, payload: Vec<u8>) -> Result<DaveControl, Close> {
    match op {
        VoiceOpcode::MlsKeyPackage => key_package(payload),
        VoiceOpcode::MlsCommitWelcome => Ok(DaveControl::CommitWelcome(payload)),
        _ => Err(Close::new(
            VoiceCloseCode::DecodeError.value(),
            reason::INVALID_DAVE_COMMIT_WELCOME,
        )),
    }
}

fn transition_id(d: &Value, reason: &str) -> Result<u16, Close> {
    let decode_error = || Close::new(VoiceCloseCode::DecodeError.value(), reason);
    let object = d.as_object().ok_or_else(decode_error)?;
    object
        .get("transition_id")
        .filter(|_| object.len() == 1)
        .and_then(Value::as_u64)
        .and_then(|value| u16::try_from(value).ok())
        .ok_or_else(decode_error)
}

pub fn server_frame(frame: DaveFrame) -> ServerFrame {
    let op = frame.opcode();
    let d = match frame {
        DaveFrame::ExecuteTransition { transition_id } => {
            json!({"transition_id": transition_id})
        }
        DaveFrame::PrepareEpoch {
            transition_id,
            epoch,
            protocol_version,
        } => json!({
            "transition_id": transition_id,
            "epoch": epoch,
            "protocol_version": protocol_version,
        }),
        DaveFrame::Proposals(payload)
        | DaveFrame::AnnounceCommit(payload)
        | DaveFrame::ExternalSenderPackage(payload)
        | DaveFrame::Welcome(payload) => return ServerFrame::Shared { op, payload },
    };
    ServerFrame::text(op, d)
}

static DAVE_SEQUENCE: AtomicU64 = AtomicU64::new(1);

pub fn dave_sequence() -> u64 {
    DAVE_SEQUENCE.load(Ordering::SeqCst)
}

fn next_dave_sequence() -> u64 {
    DAVE_SEQUENCE.fetch_add(1, Ordering::SeqCst)
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Usage {
    pub items: usize,
    pub bytes: usize,
}

impl Usage {
    pub const fn new(items: usize, bytes: usize) -> Self {
        Self { items, bytes }
    }

    const fn one(wire_bytes: usize) -> Self {
        Self::new(1, wire_bytes)
    }

    fn admits(self, wire_bytes: usize, limit: Self) -> bool {
        self.items < limit.items && self.bytes.saturating_add(wire_bytes) <= limit.bytes
    }

    fn plus(self, other: Self) -> Self {
        Self::new(self.items + other.items, self.bytes + other.bytes)
    }

    fn minus(self, other: Self) -> Self {
        Self::new(self.items - other.items, self.bytes - other.bytes)
    }

    fn doubled(self) -> Self {
        self.plus(self)
    }

    fn is_empty(self) -> bool {
        self.items == 0
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CreditLimits {
    pub connection: Usage,
    pub room: Usage,
}

pub const fn call_credit(room_connections: usize) -> CreditLimits {
    CreditLimits {
        connection: Usage::new(DAVE_CONTROL_ITEMS_MAX, DAVE_CONTROL_BYTES_MAX),
        room: Usage::new(call_room_items(room_connections), DAVE_CALL_ROOM_BYTES_MAX),
    }
}

#[derive(Debug)]
struct Entry {
    owner: OwnerToken,
    queued: Usage,
    cancelled: Arc<AtomicBool>,
}

#[derive(Debug, Default)]
struct Ledger {
    entries: BTreeMap<RosterKey, Entry>,
    live: Usage,
    cancelled: Usage,
    cancelled_by: BTreeMap<RosterKey, Usage>,
    commits: usize,
    commits_by: BTreeMap<RosterKey, VecDeque<Arc<AtomicBool>>>,
}

enum Verdict {
    Admit,
    Refuse,
    Cancel(RosterKey),
}

impl Ledger {
    fn connection_live(&self, key: &RosterKey) -> Usage {
        self.entries
            .get(key)
            .map_or_else(Usage::default, |entry| entry.queued)
    }

    fn heaviest_connection(&self) -> Option<&RosterKey> {
        self.entries
            .iter()
            .fold(
                None,
                |heaviest: Option<(&RosterKey, usize)>, (key, entry)| match heaviest {
                    Some((_, bytes)) if entry.queued.bytes <= bytes => heaviest,
                    _ => Some((key, entry.queued.bytes)),
                },
            )
            .map(|(key, _)| key)
    }

    fn verdict(&self, key: &RosterKey, wire_bytes: usize, limits: CreditLimits) -> Verdict {
        let connection_live = self.connection_live(key);
        let connection_cancelled = self.cancelled_by.get(key).copied().unwrap_or_default();
        if !connection_live
            .plus(connection_cancelled)
            .admits(wire_bytes, limits.connection.doubled())
            || !self
                .live
                .plus(self.cancelled)
                .admits(wire_bytes, limits.room.doubled())
        {
            return Verdict::Refuse;
        }
        if !connection_live.admits(wire_bytes, limits.connection) {
            return Verdict::Refuse;
        }
        if self.live.admits(wire_bytes, limits.room) {
            return Verdict::Admit;
        }
        match self.heaviest_connection() {
            Some(victim) if victim != key => Verdict::Cancel(victim.clone()),
            _ => Verdict::Refuse,
        }
    }

    fn admit(&mut self, key: &RosterKey, owner: OwnerToken, wire_bytes: usize) -> Arc<AtomicBool> {
        let entry = self.entries.entry(key.clone()).or_insert_with(|| Entry {
            owner,
            queued: Usage::default(),
            cancelled: Arc::default(),
        });
        entry.queued = entry.queued.plus(Usage::one(wire_bytes));
        let cancelled = entry.cancelled.clone();
        self.live = self.live.plus(Usage::one(wire_bytes));
        cancelled
    }

    fn cancel(&mut self, key: &RosterKey) -> Option<OwnerToken> {
        let entry = self.entries.remove(key)?;
        entry.cancelled.store(true, Ordering::Release);
        self.live = self.live.minus(entry.queued);
        self.cancelled = self.cancelled.plus(entry.queued);
        let by = self.cancelled_by.entry(key.clone()).or_default();
        *by = by.plus(entry.queued);
        Some(entry.owner)
    }

    fn commit_admits(&self, key: &RosterKey) -> bool {
        self.commits < DAVE_COMMITS_QUEUED_MAX
            || self
                .commits_by
                .get(key)
                .is_some_and(|queued| queued.len() == DAVE_COMMITS_QUEUED_PER_CONNECTION_MAX)
    }

    fn queue_commit(&mut self, key: &RosterKey) -> Arc<AtomicBool> {
        let queued = self.commits_by.entry(key.clone()).or_default();
        assert!(queued.len() <= DAVE_COMMITS_QUEUED_PER_CONNECTION_MAX);
        if queued.len() == DAVE_COMMITS_QUEUED_PER_CONNECTION_MAX {
            let oldest = queued
                .pop_front()
                .expect("a connection at its commit cap has a queued commit");
            oldest.store(true, Ordering::Release);
            self.commits -= 1;
        }
        let superseded = Arc::<AtomicBool>::default();
        queued.push_back(superseded.clone());
        self.commits += 1;
        assert!(self.commits <= DAVE_COMMITS_QUEUED_MAX);
        superseded
    }

    fn release_commit(&mut self, key: &RosterKey, superseded: &Arc<AtomicBool>) {
        if superseded.load(Ordering::Acquire) {
            return;
        }
        let queued = self
            .commits_by
            .get_mut(key)
            .expect("a live queued commit is counted for its connection");
        let position = queued
            .iter()
            .position(|queued| Arc::ptr_eq(queued, superseded))
            .expect("a live queued commit is listed for its connection");
        queued.remove(position);
        if queued.is_empty() {
            self.commits_by.remove(key);
        }
        self.commits -= 1;
    }

    fn release(&mut self, key: &RosterKey, wire_bytes: usize, cancelled: bool) {
        let charge = Usage::one(wire_bytes);
        if cancelled {
            self.cancelled = self.cancelled.minus(charge);
            let by = self
                .cancelled_by
                .get_mut(key)
                .expect("a cancelled charge is counted for its connection");
            *by = by.minus(charge);
            if by.is_empty() {
                self.cancelled_by.remove(key);
            }
            return;
        }
        let entry = self
            .entries
            .get_mut(key)
            .expect("a live charge has its entry");
        entry.queued = entry.queued.minus(charge);
        if entry.queued.is_empty() {
            self.entries.remove(key);
        }
        self.live = self.live.minus(charge);
    }
}

#[derive(Debug)]
pub struct DaveCredit {
    ledger: Arc<Mutex<Ledger>>,
    limits: CreditLimits,
}

#[derive(Debug)]
pub enum Admission {
    Reserved(DaveReservation),
    Refused,
    DroppedCommit,
}

impl DaveCredit {
    pub fn new(limits: CreditLimits) -> Self {
        Self {
            ledger: Arc::default(),
            limits,
        }
    }

    pub fn for_room(room_connections: usize) -> Self {
        Self::new(call_credit(room_connections))
    }

    fn ledger(&self) -> MutexGuard<'_, Ledger> {
        self.ledger
            .lock()
            .expect("the dave credit lock is never poisoned")
    }

    pub fn admit(
        &self,
        key: &RosterKey,
        owner: OwnerToken,
        wire_bytes: usize,
        commit: bool,
    ) -> Admission {
        let sequence = next_dave_sequence();
        let mut ledger = self.ledger();
        if commit && !ledger.commit_admits(key) {
            return Admission::DroppedCommit;
        }
        loop {
            match ledger.verdict(key, wire_bytes, self.limits) {
                Verdict::Admit => {
                    let cancelled = ledger.admit(key, owner, wire_bytes);
                    let commit = commit.then(|| ledger.queue_commit(key));
                    return Admission::Reserved(DaveReservation {
                        ledger: self.ledger.clone(),
                        key: key.clone(),
                        wire_bytes,
                        cancelled,
                        sequence,
                        commit,
                    });
                }
                Verdict::Refuse => return Admission::Refused,
                Verdict::Cancel(victim) => {
                    ledger.cancel(&victim).expect("the victim is a live entry");
                }
            }
        }
    }

    pub fn reserved(&self) -> (usize, usize) {
        let ledger = self.ledger();
        let queued = ledger.live.plus(ledger.cancelled);
        (queued.items, queued.bytes)
    }
}

#[derive(Debug)]
pub struct DaveReservation {
    ledger: Arc<Mutex<Ledger>>,
    key: RosterKey,
    wire_bytes: usize,
    cancelled: Arc<AtomicBool>,
    sequence: u64,
    commit: Option<Arc<AtomicBool>>,
}

impl DaveReservation {
    pub fn cancelled(&self) -> bool {
        self.cancelled.load(Ordering::Acquire)
    }

    pub fn sequence(&self) -> u64 {
        self.sequence
    }
}

impl Drop for DaveReservation {
    fn drop(&mut self) {
        let mut ledger = self
            .ledger
            .lock()
            .expect("the dave credit lock is never poisoned");
        let cancelled = self.cancelled();
        ledger.release(&self.key, self.wire_bytes, cancelled);
        if let Some(superseded) = &self.commit {
            ledger.release_commit(&self.key, superseded);
        }
    }
}
