// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, HashMap, VecDeque};
use std::hash::Hash;
use std::sync::Arc;

use fluxer_voice_protocol::signalling::VoiceOpcode;
use serde_json::Value;

use crate::signalling::resume::{EncodeError, ServerFrame};

pub const EXAMINATION_BATCH_MAX: usize = 256;
pub const ORDERED_TASKS_MAX: usize = 1_024;
pub const REPLACEABLE_ITEMS_MAX: usize = 256;
pub const REPLACEABLE_WIRE_BYTES_MAX: usize = 4 * 1024 * 1024;
pub const REBUILD_KEYS_MAX: usize = 256;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Overflow {
    ItemLimit,
    WireByteLimit,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct QueueSnapshot {
    pub item_count: usize,
    pub item_limit: Option<usize>,
    pub wire_bytes: usize,
    pub wire_byte_limit: usize,
}

#[derive(Debug)]
pub struct CoalescingQueue<K, T> {
    next_sequence: u64,
    entries: HashMap<K, (u64, usize, T)>,
    order: BTreeMap<u64, K>,
    item_limit: Option<usize>,
    wire_bytes: usize,
    wire_byte_limit: usize,
}

impl<K: Clone + Eq + Hash, T> CoalescingQueue<K, T> {
    pub fn new(item_limit: Option<usize>, wire_byte_limit: usize) -> Self {
        Self {
            next_sequence: 0,
            entries: HashMap::new(),
            order: BTreeMap::new(),
            item_limit,
            wire_bytes: 0,
            wire_byte_limit,
        }
    }

    pub fn clear(&mut self) {
        self.next_sequence = 0;
        self.entries.clear();
        self.order.clear();
        self.wire_bytes = 0;
    }

    pub fn put(&mut self, key: K, item: T, item_wire_bytes: usize) -> Result<(), Overflow> {
        let (item_count, previous_bytes, previous_sequence) = match self.entries.get(&key) {
            Some((sequence, bytes, _)) => (self.entries.len(), *bytes, Some(*sequence)),
            None => (self.entries.len() + 1, 0, None),
        };
        assert!(previous_bytes <= self.wire_bytes);
        let wire_bytes = self.wire_bytes - previous_bytes + item_wire_bytes;
        if self.item_limit.is_some_and(|limit| item_count > limit) {
            return Err(Overflow::ItemLimit);
        }
        if wire_bytes > self.wire_byte_limit {
            return Err(Overflow::WireByteLimit);
        }
        if let Some(sequence) = previous_sequence {
            self.order.remove(&sequence);
        }
        self.next_sequence += 1;
        let sequence = self.next_sequence;
        self.order.insert(sequence, key.clone());
        self.entries.insert(key, (sequence, item_wire_bytes, item));
        self.wire_bytes = wire_bytes;
        Ok(())
    }

    pub fn take(&mut self) -> Option<T> {
        let (sequence, key) = self.order.pop_first()?;
        let (stored, bytes, item) = self
            .entries
            .remove(&key)
            .expect("every ordered key has an entry");
        assert_eq!(stored, sequence);
        assert!(bytes <= self.wire_bytes);
        self.wire_bytes -= bytes;
        Some(item)
    }

    pub fn retain(&mut self, mut keep: impl FnMut(&T) -> bool) {
        let order = &mut self.order;
        let mut released = 0;
        self.entries.retain(|_, (sequence, bytes, item)| {
            let kept = keep(item);
            if !kept {
                order.remove(sequence);
                released += *bytes;
            }
            kept
        });
        assert!(released <= self.wire_bytes);
        self.wire_bytes -= released;
    }

    pub fn peek(&self) -> Option<&T> {
        let (_, key) = self.order.first_key_value()?;
        self.entries.get(key).map(|(_, _, item)| item)
    }

    pub fn items(&self) -> impl Iterator<Item = &T> {
        self.entries.values().map(|(_, _, item)| item)
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn snapshot(&self) -> QueueSnapshot {
        QueueSnapshot {
            item_count: self.entries.len(),
            item_limit: self.item_limit,
            wire_bytes: self.wire_bytes,
            wire_byte_limit: self.wire_byte_limit,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Connection {
    pub user_id: String,
    pub session_id: String,
}

impl Connection {
    pub fn session_key(&self) -> String {
        format!("{}\0{}", self.user_id, self.session_id)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FrameKey {
    Membership(Connection),
    ClientFlags(Connection),
    ClientPlatform(Connection),
    Speaking(Connection, u64),
    Video(Connection),
    SessionUpdate,
    MediaSinkWants,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Phase {
    Speaking,
    Video,
}

pub type SelectionKey = (Phase, String);

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FanoutClass {
    Ordered,
    Replaceable {
        key: FrameKey,
        selection: SelectionKey,
    },
}

fn connection(d: &Value) -> Option<Connection> {
    Some(Connection {
        user_id: d.get("user_id")?.as_str()?.to_owned(),
        session_id: d.get("session_id")?.as_str()?.to_owned(),
    })
}

fn speaking_key(d: &Value) -> Option<FrameKey> {
    Some(FrameKey::Speaking(connection(d)?, d.get("ssrc")?.as_u64()?))
}

fn video_key(d: &Value) -> Option<FrameKey> {
    Some(FrameKey::Video(connection(d)?))
}

pub fn frame_key(frame: &ServerFrame) -> Option<FrameKey> {
    let ServerFrame::Text { op, d } = frame else {
        return None;
    };
    match op {
        VoiceOpcode::ClientsConnect => match (
            d.get("user_ids")?.as_array()?.as_slice(),
            d.get("session_ids")?.as_array()?.as_slice(),
        ) {
            ([user_id], [session_id]) => Some(FrameKey::Membership(Connection {
                user_id: user_id.as_str()?.to_owned(),
                session_id: session_id.as_str()?.to_owned(),
            })),
            _ => None,
        },
        VoiceOpcode::ClientDisconnect => Some(FrameKey::Membership(connection(d)?)),
        VoiceOpcode::ClientFlags => Some(FrameKey::ClientFlags(connection(d)?)),
        VoiceOpcode::ClientPlatform => Some(FrameKey::ClientPlatform(connection(d)?)),
        VoiceOpcode::Speaking => speaking_key(d),
        VoiceOpcode::Video => video_key(d),
        VoiceOpcode::SessionUpdate => Some(FrameKey::SessionUpdate),
        VoiceOpcode::MediaSinkWants => Some(FrameKey::MediaSinkWants),
        _ => None,
    }
}

pub fn fanout_class(frame: &ServerFrame) -> Option<FanoutClass> {
    match frame {
        ServerFrame::Text {
            op: VoiceOpcode::Speaking,
            d,
        } => {
            let key = speaking_key(d)?;
            let publisher = connection(d)?.session_key();
            Some(FanoutClass::Replaceable {
                key,
                selection: (Phase::Speaking, publisher),
            })
        }
        ServerFrame::Text {
            op: VoiceOpcode::Video,
            d,
        } => {
            let key = video_key(d)?;
            let publisher = connection(d)?.session_key();
            Some(FanoutClass::Replaceable {
                key,
                selection: (Phase::Video, publisher),
            })
        }
        _ => Some(FanoutClass::Ordered),
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Selection {
    All,
    Exact {
        speaking: BTreeSet<String>,
        video: BTreeSet<String>,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Scope {
    All,
    Exact(Vec<SelectionKey>),
}

impl Selection {
    pub fn from_scope(scope: Scope) -> Self {
        match scope {
            Scope::All => Self::All,
            Scope::Exact(keys) => {
                let mut speaking = BTreeSet::new();
                let mut video = BTreeSet::new();
                for (phase, key) in keys {
                    match phase {
                        Phase::Speaking => speaking.insert(key),
                        Phase::Video => video.insert(key),
                    };
                }
                Self::Exact { speaking, video }
            }
        }
    }

    fn phase_keys(&self, phase: Phase) -> Option<Vec<String>> {
        match self {
            Self::All => None,
            Self::Exact { speaking, video } => Some(
                match phase {
                    Phase::Speaking => speaking,
                    Phase::Video => video,
                }
                .iter()
                .cloned()
                .collect(),
            ),
        }
    }
}

#[derive(Debug)]
pub struct RebuildCursor<P> {
    selection: Selection,
    phase: Phase,
    publishers: Vec<String>,
    position: usize,
    roster: BTreeMap<String, P>,
}

#[derive(Debug, PartialEq, Eq)]
pub enum RebuildStep<'a, P> {
    Complete,
    Phase,
    Absent,
    Publisher {
        phase: Phase,
        key: String,
        publisher: &'a P,
    },
}

impl<P> RebuildCursor<P> {
    pub fn new(selection: Selection, roster: BTreeMap<String, P>) -> Self {
        let publishers = Self::publishers(&selection, Phase::Speaking, &roster);
        Self {
            selection,
            phase: Phase::Speaking,
            publishers,
            position: 0,
            roster,
        }
    }

    fn publishers(
        selection: &Selection,
        phase: Phase,
        roster: &BTreeMap<String, P>,
    ) -> Vec<String> {
        selection
            .phase_keys(phase)
            .unwrap_or_else(|| roster.keys().cloned().collect())
    }

    pub fn next_publisher(&mut self) -> RebuildStep<'_, P> {
        let Some(key) = self.publishers.get(self.position).cloned() else {
            return match self.phase {
                Phase::Speaking => {
                    self.phase = Phase::Video;
                    self.publishers = Self::publishers(&self.selection, Phase::Video, &self.roster);
                    self.position = 0;
                    RebuildStep::Phase
                }
                Phase::Video => RebuildStep::Complete,
            };
        };
        self.position += 1;
        match self.roster.get(&key) {
            None => RebuildStep::Absent,
            Some(publisher) => RebuildStep::Publisher {
                phase: self.phase,
                key,
                publisher,
            },
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum RecipientDelivery {
    Skipped,
    Frame(Arc<ServerFrame>),
    EncodingFailed(EncodeError),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Delivery<K = String> {
    Frame { key: K, frame: Arc<ServerFrame> },
    EncodingFailed { key: K, reason: EncodeError },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Broadcast<K = String> {
    recipients: Arc<[K]>,
    position: usize,
    excluded_key: Option<K>,
    excluded_delivery: RecipientDelivery,
    delivery: RecipientDelivery,
}

#[derive(Debug, PartialEq, Eq)]
pub enum Continuation<K = String> {
    More(Vec<Delivery<K>>),
    Complete {
        budget: usize,
        deliveries: Vec<Delivery<K>>,
    },
}

impl<K: Clone + PartialEq> Broadcast<K> {
    pub fn frame(recipients: Arc<[K]>, excluded_key: Option<K>, frame: ServerFrame) -> Self {
        Self {
            recipients,
            position: 0,
            excluded_key,
            excluded_delivery: RecipientDelivery::Skipped,
            delivery: RecipientDelivery::Frame(Arc::new(frame)),
        }
    }

    fn encoding_failure(mut self, reason: EncodeError) -> Self {
        self.excluded_delivery = RecipientDelivery::Skipped;
        self.delivery = RecipientDelivery::EncodingFailed(reason);
        self
    }

    fn coalesce_encoding_failure(&mut self, excluded_key: Option<&K>, reason: EncodeError) {
        assert!(matches!(
            self.delivery,
            RecipientDelivery::EncodingFailed(_)
        ));
        let Some(original) = self.excluded_key.as_ref() else {
            return;
        };
        if excluded_key != Some(original) && self.excluded_delivery == RecipientDelivery::Skipped {
            self.excluded_delivery = RecipientDelivery::EncodingFailed(reason);
        }
    }

    pub fn advance(&mut self, mut budget: usize) -> Continuation<K> {
        let mut deliveries = Vec::new();
        loop {
            if budget == 0 {
                return Continuation::More(deliveries);
            }
            let Some(key) = self.recipients.get(self.position).cloned() else {
                return Continuation::Complete { budget, deliveries };
            };
            self.position += 1;
            budget -= 1;
            let delivery = if self.excluded_key.as_ref() == Some(&key) {
                &self.excluded_delivery
            } else {
                &self.delivery
            };
            match delivery {
                RecipientDelivery::Skipped => {}
                RecipientDelivery::Frame(frame) => deliveries.push(Delivery::Frame {
                    key,
                    frame: frame.clone(),
                }),
                RecipientDelivery::EncodingFailed(reason) => {
                    deliveries.push(Delivery::EncodingFailed {
                        key,
                        reason: *reason,
                    });
                }
            }
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Running {
    Task,
    EncodingFailure,
}

#[derive(Debug)]
enum Active<T> {
    Idle,
    Running { id: u64, kind: Running, task: T },
    AwaitingRebuild { id: u64 },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PendingClass {
    Ordered,
    Replaceable,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RebuildKeys {
    All,
    Exact(BTreeSet<SelectionKey>),
}

impl RebuildKeys {
    fn add(&mut self, key: SelectionKey) {
        if let Self::Exact(keys) = self
            && !keys.contains(&key)
        {
            if keys.len() < REBUILD_KEYS_MAX {
                keys.insert(key);
            } else {
                *self = Self::All;
            }
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Collapse {
    pub reason: Overflow,
    pub incoming_wire_bytes: usize,
    pub queued: QueueSnapshot,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Admission {
    Run(u64),
    Queued,
    Backpressured,
    Collapsed(Collapse),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Dispatch {
    Idle,
    Run(u64),
    Rebuild(u64, Scope),
}

#[derive(Debug, PartialEq, Eq)]
pub enum Scheduled<'a, T> {
    Retired,
    Run(&'a T),
}

#[derive(Debug)]
pub struct FanoutQueue<K, T> {
    next_id: u64,
    active: Active<T>,
    ordered: VecDeque<T>,
    replaceable: CoalescingQueue<K, (SelectionKey, T)>,
    rebuild: Option<RebuildKeys>,
    encoding_failure: Option<T>,
    next_pending: PendingClass,
}

impl<K: Clone + Eq + Hash, T> Default for FanoutQueue<K, T> {
    fn default() -> Self {
        Self {
            next_id: 0,
            active: Active::Idle,
            ordered: VecDeque::new(),
            replaceable: CoalescingQueue::new(
                Some(REPLACEABLE_ITEMS_MAX),
                REPLACEABLE_WIRE_BYTES_MAX,
            ),
            rebuild: None,
            encoding_failure: None,
            next_pending: PendingClass::Ordered,
        }
    }
}

impl<K: Clone + Eq + Hash, T> FanoutQueue<K, T> {
    pub fn ordered_slots_available(&self, required: usize) -> bool {
        if self.encoding_failure_present() {
            return false;
        }
        let immediate = usize::from(matches!(self.active, Active::Idle));
        required <= ORDERED_TASKS_MAX - self.ordered.len() + immediate
    }

    pub fn admit_ordered(&mut self, task: T) -> Admission {
        if matches!(self.active, Active::Idle) {
            return self.start(task, Running::Task);
        }
        if self.ordered.len() < ORDERED_TASKS_MAX {
            self.ordered.push_back(task);
            Admission::Queued
        } else {
            Admission::Backpressured
        }
    }

    pub fn admit_replaceable(
        &mut self,
        key: K,
        selection: SelectionKey,
        wire_bytes: usize,
        task: T,
    ) -> Admission {
        if matches!(self.active, Active::Idle) {
            return self.start(task, Running::Task);
        }
        if let Some(keys) = self.rebuild.as_mut() {
            keys.add(selection);
            return Admission::Queued;
        }
        match self
            .replaceable
            .put(key, (selection.clone(), task), wire_bytes)
        {
            Ok(()) => Admission::Queued,
            Err(reason) => self.collapse(selection, reason, wire_bytes),
        }
    }

    pub fn forget_publisher(&mut self, publisher: &str) {
        self.replaceable
            .retain(|((_, selected), _)| selected.as_str() != publisher);
    }

    pub fn admit_encoding_failure(&mut self, task: T) -> Admission {
        if matches!(self.active, Active::Idle) {
            return self.start(task, Running::EncodingFailure);
        }
        self.encoding_failure = Some(task);
        Admission::Queued
    }

    fn pending_encoding_failure_mut(&mut self) -> Option<&mut T> {
        self.encoding_failure.as_mut()
    }

    pub fn running_task_mut(&mut self, id: u64) -> Option<&mut T> {
        match &mut self.active {
            Active::Running {
                id: active, task, ..
            } if *active == id => Some(task),
            _ => None,
        }
    }

    pub fn task_advanced(&mut self, task: T) {
        let Active::Running { task: active, .. } = &mut self.active else {
            panic!("only a running fanout task advances");
        };
        *active = task;
    }

    pub fn task_completed(&mut self) -> Dispatch {
        assert!(
            matches!(self.active, Active::Running { .. }),
            "only a running fanout task completes"
        );
        self.active = Active::Idle;
        if let Some(task) = self.encoding_failure.take() {
            let id = self.allocate_id();
            self.active = Active::Running {
                id,
                kind: Running::EncodingFailure,
                task,
            };
            return Dispatch::Run(id);
        }
        let pending = match self.next_pending {
            PendingClass::Ordered => match self.take_ordered() {
                None => self.take_replaceable(),
                pending => {
                    self.next_pending = PendingClass::Replaceable;
                    pending
                }
            },
            PendingClass::Replaceable => match self.take_replaceable() {
                None => self.take_ordered(),
                pending => {
                    self.next_pending = PendingClass::Ordered;
                    pending
                }
            },
        };
        match pending {
            None => Dispatch::Idle,
            Some(Pending::Task(task)) => {
                let id = self.allocate_id();
                self.active = Active::Running {
                    id,
                    kind: Running::Task,
                    task,
                };
                Dispatch::Run(id)
            }
            Some(Pending::Rebuild(scope)) => {
                let id = self.allocate_id();
                self.active = Active::AwaitingRebuild { id };
                Dispatch::Rebuild(id, scope)
            }
        }
    }

    pub fn rebuild_started(&mut self, id: u64, task: T) {
        assert!(
            matches!(self.active, Active::AwaitingRebuild { id: active } if active == id),
            "rebuild {id} is not awaiting its task"
        );
        self.active = Active::Running {
            id,
            kind: Running::Task,
            task,
        };
    }

    fn encoding_failure_present(&self) -> bool {
        matches!(
            self.active,
            Active::Running {
                kind: Running::EncodingFailure,
                ..
            }
        ) || self.encoding_failure.is_some()
    }

    fn collapse(
        &mut self,
        selection: SelectionKey,
        reason: Overflow,
        wire_bytes: usize,
    ) -> Admission {
        let collapse = Collapse {
            reason,
            incoming_wire_bytes: wire_bytes,
            queued: self.replaceable.snapshot(),
        };
        let mut keys = RebuildKeys::Exact(BTreeSet::new());
        for (queued, _) in self.replaceable.items() {
            keys.add(queued.clone());
        }
        keys.add(selection);
        self.replaceable.clear();
        self.rebuild = Some(keys);
        Admission::Collapsed(collapse)
    }

    fn start(&mut self, task: T, kind: Running) -> Admission {
        let id = self.allocate_id();
        self.active = Active::Running { id, kind, task };
        Admission::Run(id)
    }

    fn take_ordered(&mut self) -> Option<Pending<T>> {
        self.ordered.pop_front().map(Pending::Task)
    }

    fn take_replaceable(&mut self) -> Option<Pending<T>> {
        if let Some((_, task)) = self.replaceable.take() {
            return Some(Pending::Task(task));
        }
        match self.rebuild.take()? {
            RebuildKeys::All => Some(Pending::Rebuild(Scope::All)),
            RebuildKeys::Exact(keys) => {
                Some(Pending::Rebuild(Scope::Exact(keys.into_iter().collect())))
            }
        }
    }

    fn allocate_id(&mut self) -> u64 {
        self.next_id += 1;
        self.next_id
    }
}

enum Pending<T> {
    Task(T),
    Rebuild(Scope),
}

#[derive(Debug)]
pub enum FanoutTask<R, K = String> {
    Broadcast(Broadcast<K>),
    Rebuild(R),
}

#[derive(Debug, PartialEq, Eq)]
pub enum Outcome {
    Admitted(Option<Effect>),
    Backpressured,
}

#[derive(Debug, PartialEq, Eq)]
pub enum Effect {
    Schedule(u64),
    Collapsed(Collapse),
}

fn settle(admission: Admission) -> Outcome {
    match admission {
        Admission::Run(id) => Outcome::Admitted(Some(Effect::Schedule(id))),
        Admission::Queued => Outcome::Admitted(None),
        Admission::Collapsed(collapse) => Outcome::Admitted(Some(Effect::Collapsed(collapse))),
        Admission::Backpressured => Outcome::Backpressured,
    }
}

pub fn admit_ordered<R, K: Clone + PartialEq>(
    queue: &mut FanoutQueue<FrameKey, FanoutTask<R, K>>,
    frame: ServerFrame,
    excluded_key: Option<K>,
    recipients: Arc<[K]>,
) -> Outcome {
    settle(queue.admit_ordered(FanoutTask::Broadcast(Broadcast::frame(
        recipients,
        excluded_key,
        frame,
    ))))
}

pub fn admit_replaceable<R, K: Clone + PartialEq>(
    queue: &mut FanoutQueue<FrameKey, FanoutTask<R, K>>,
    class: (FrameKey, SelectionKey),
    wire_bytes: usize,
    frame: ServerFrame,
    excluded_key: Option<K>,
    recipients: Arc<[K]>,
) -> Outcome {
    let (key, selection) = class;
    settle(queue.admit_replaceable(
        key,
        selection,
        wire_bytes,
        FanoutTask::Broadcast(Broadcast::frame(recipients, excluded_key, frame)),
    ))
}

pub fn admit_encoding_failure<R, K: Clone + PartialEq>(
    queue: &mut FanoutQueue<FrameKey, FanoutTask<R, K>>,
    reason: EncodeError,
    frame: ServerFrame,
    excluded_key: Option<K>,
    recipients: Arc<[K]>,
) -> Outcome {
    match queue.pending_encoding_failure_mut() {
        Some(FanoutTask::Broadcast(pending)) => {
            pending.coalesce_encoding_failure(excluded_key.as_ref(), reason);
            Outcome::Admitted(None)
        }
        Some(FanoutTask::Rebuild(_)) => {
            panic!("a pending encoding failure is always a broadcast")
        }
        None => settle(queue.admit_encoding_failure(FanoutTask::Broadcast(
            Broadcast::frame(recipients, excluded_key, frame).encoding_failure(reason),
        ))),
    }
}
