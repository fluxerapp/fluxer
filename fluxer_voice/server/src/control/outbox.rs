// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::hash_map::Entry;
use std::collections::{HashMap, VecDeque};
use std::future::Future;
use std::hash::{BuildHasher, BuildHasherDefault, DefaultHasher};
use std::pin::Pin;
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, OnceLock};
use std::time::Duration;

use anyhow::Context as _;
use bytes::Bytes;
use futures::StreamExt as _;
use futures::stream::FuturesUnordered;
use quinn::rustls;
use serde_json::{Value, json};
use tokio::sync::mpsc;
use tokio::task::JoinHandle;
use tokio::time::Instant;
use tokio_util::sync::CancellationToken;
use url::Url;

use crate::auth::NodeCredentials;
use crate::channel::api::RoomId;
use crate::config::Config;
use crate::control::events::{LeaveReason, NodeEvent, Participant};
use crate::metrics::{EVENTS_QUEUE_DEPTH, Exposition, add, slot};
use fluxer_voice_protocol::migrate::control::ParticipantEventEpochs;
use fluxer_voice_protocol::quic::endpoint::crypto_provider;

pub const OUTBOX_LANES: usize = 4;
pub const LANE_ROOMS_IN_FLIGHT: usize = 16;
pub const OUTBOX_EVENTS_MAX: usize = 8_192;
pub const RETRY_DELAY_MIN: Duration = Duration::from_millis(250);
pub const RETRY_DELAY_MAX: Duration = Duration::from_secs(10);
pub const JOINED_MAX_AGE: Duration = Duration::from_secs(25);
pub const EVENT_MAX_AGE: Duration = Duration::from_secs(600);
pub const FLUSH_TIMEOUT: Duration = Duration::from_secs(5);
pub const POST_TIMEOUT: Duration = Duration::from_secs(5);
pub const CONNECT_TIMEOUT: Duration = Duration::from_secs(2);
pub const EVENT_BODY_VERSION: u64 = 1;
pub const EVENTS_SENT_TOTAL: &str = "fluxer_voice_events_sent_total";
pub const EVENTS_DROPPED_TOTAL: &str = "fluxer_voice_events_dropped_total";

const EVENT_NAMES: [&str; 3] = ["participant_joined", "participant_left", "room_finished"];
const SEND_OUTCOMES: [&str; 3] = ["accepted", "rejected", "failed"];

#[derive(Debug, Default)]
pub struct EventMetrics {
    queued: AtomicUsize,
    sent: [[AtomicU64; SEND_OUTCOMES.len()]; EVENT_NAMES.len()],
    dropped: [AtomicU64; EVENT_NAMES.len()],
}

impl EventMetrics {
    pub fn queued(&self) -> usize {
        self.queued.load(Ordering::Acquire)
    }

    fn sent(&self, name: &'static str, delivery: Delivery) {
        let outcome = match delivery {
            Delivery::Accepted => "accepted",
            Delivery::Rejected(_) => "rejected",
            Delivery::Failed => "failed",
        };
        add(&self.sent[slot(&EVENT_NAMES, name)][slot(&SEND_OUTCOMES, outcome)]);
    }

    fn dropped(&self, name: &'static str) {
        add(&self.dropped[slot(&EVENT_NAMES, name)]);
    }

    pub fn sent_total(&self, name: &'static str, outcome: &'static str) -> u64 {
        self.sent[slot(&EVENT_NAMES, name)][slot(&SEND_OUTCOMES, outcome)].load(Ordering::Relaxed)
    }

    pub fn dropped_total(&self, name: &'static str) -> u64 {
        self.dropped[slot(&EVENT_NAMES, name)].load(Ordering::Relaxed)
    }

    pub fn render(&self, out: &mut Exposition) {
        out.gauge(EVENTS_QUEUE_DEPTH, self.queued() as u64);
        out.labelled(
            EVENTS_SENT_TOTAL,
            "counter",
            EVENT_NAMES.iter().flat_map(|name| {
                SEND_OUTCOMES.iter().map(move |outcome| {
                    (
                        vec![("event", *name), ("outcome", *outcome)],
                        self.sent_total(name, outcome),
                    )
                })
            }),
        );
        out.labelled(
            EVENTS_DROPPED_TOTAL,
            "counter",
            EVENT_NAMES
                .iter()
                .map(|name| (vec![("event", *name)], self.dropped_total(name))),
        );
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Delivery {
    Accepted,
    Rejected(u16),
    Failed,
}

pub type SinkCall<'a> = Pin<Box<dyn Future<Output = Delivery> + Send + 'a>>;

pub trait EventSink: Send + Sync {
    fn post(&self, body: Bytes, token: String) -> SinkCall<'_>;
}

pub struct HttpSink {
    client: reqwest::Client,
    url: Url,
}

pub fn http_client() -> anyhow::Result<reqwest::Client> {
    use rustls_platform_verifier::BuilderVerifierExt as _;
    let tls = rustls::ClientConfig::builder_with_provider(crypto_provider())
        .with_safe_default_protocol_versions()
        .context("API TLS protocol versions")?
        .with_platform_verifier()
        .context("API TLS verifier")?
        .with_no_client_auth();
    reqwest::Client::builder()
        .tls_backend_preconfigured(tls)
        .http1_only()
        .redirect(reqwest::redirect::Policy::none())
        .connect_timeout(CONNECT_TIMEOUT)
        .timeout(POST_TIMEOUT)
        .user_agent(concat!("fluxer-voice/", env!("CARGO_PKG_VERSION")))
        .build()
        .context("API HTTP client")
}

impl HttpSink {
    pub fn new(url: Url) -> anyhow::Result<Self> {
        Ok(Self {
            client: http_client()?,
            url,
        })
    }
}

impl EventSink for HttpSink {
    fn post(&self, body: Bytes, token: String) -> SinkCall<'_> {
        Box::pin(async move {
            let response = self
                .client
                .post(self.url.clone())
                .bearer_auth(token)
                .header(reqwest::header::CONTENT_TYPE, "application/json")
                .body(body)
                .send()
                .await;
            match response {
                Ok(response) => classify(response.status().as_u16()),
                Err(error) => {
                    tracing::debug!(
                        event = "voice_event_post_failed",
                        error = %error,
                        "voice event post failed"
                    );
                    Delivery::Failed
                }
            }
        })
    }
}

pub fn classify(status: u16) -> Delivery {
    match status {
        200..=299 => Delivery::Accepted,
        400 | 413 | 422 => Delivery::Rejected(status),
        _ => Delivery::Failed,
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EventSource {
    pub boot_id: String,
    pub region_id: String,
    pub server_id: String,
}

pub trait EventGate: Send + Sync {
    fn finishes_room(&self, room: &RoomId) -> bool;
    fn epochs(&self, room: &RoomId, identity: &str) -> ParticipantEventEpochs;
}

pub type SharedEventGate = Arc<OnceLock<Arc<dyn EventGate>>>;

struct Queued {
    id: String,
    name: &'static str,
    room: RoomId,
    body: Bytes,
    enqueued: Instant,
    max_age: Duration,
}

struct Lanes {
    senders: Vec<mpsc::UnboundedSender<Queued>>,
    metrics: Arc<EventMetrics>,
    source: EventSource,
    clock_ms: fn() -> u64,
    seq: u64,
    gate: SharedEventGate,
}

impl Lanes {
    fn enqueue(&mut self, event: NodeEvent) {
        if event.room().is_stream() {
            return;
        }
        let gate = self.gate.get();
        let epochs = match (&event, gate) {
            (NodeEvent::RoomFinished { room }, Some(gate)) if !gate.finishes_room(room) => {
                return;
            }
            (
                NodeEvent::ParticipantJoined { room, participant }
                | NodeEvent::ParticipantLeft {
                    room, participant, ..
                },
                Some(gate),
            ) => gate.epochs(room, &participant.identity),
            _ => ParticipantEventEpochs::default(),
        };
        if self.metrics.queued() >= OUTBOX_EVENTS_MAX {
            self.metrics.dropped(event.wire_name());
            tracing::warn!(
                event = "voice_event_outbox_full",
                room = event.room().0.as_str(),
                name = event.wire_name(),
                "voice event outbox is full, event dropped"
            );
            return;
        }
        self.seq += 1;
        let id = format!("{}:{}", self.source.boot_id, self.seq);
        let body = event_body_with(&self.source, &id, &event, (self.clock_ms)(), epochs);
        let max_age = match event {
            NodeEvent::ParticipantJoined { .. } => JOINED_MAX_AGE,
            NodeEvent::ParticipantLeft { .. } | NodeEvent::RoomFinished { .. } => EVENT_MAX_AGE,
        };
        let lane = room_lane(event.room());
        let queued = Queued {
            id,
            name: event.wire_name(),
            room: event.room().clone(),
            body: Bytes::from(body),
            enqueued: Instant::now(),
            max_age,
        };
        self.metrics.queued.fetch_add(1, Ordering::AcqRel);
        if self.senders[lane].send(queued).is_err() {
            self.metrics.queued.fetch_sub(1, Ordering::AcqRel);
        }
    }
}

pub fn room_lane(room: &RoomId) -> usize {
    let hash = BuildHasherDefault::<DefaultHasher>::default().hash_one(room.0.as_str());
    usize::try_from(hash % OUTBOX_LANES as u64).expect("a lane index fits in usize")
}

pub fn event_body_with(
    source: &EventSource,
    id: &str,
    event: &NodeEvent,
    at_ms: u64,
    epochs: ParticipantEventEpochs,
) -> Vec<u8> {
    let mut body = json!({
        "v": EVENT_BODY_VERSION,
        "id": id,
        "boot_id": source.boot_id,
        "server": {"region_id": source.region_id, "server_id": source.server_id},
        "event": event.wire_name(),
        "at_ms": at_ms,
        "room": event.room().0,
    });
    let fields = body.as_object_mut().expect("the body is an object");
    match event {
        NodeEvent::ParticipantJoined { participant, .. } => {
            fields.insert("participant".to_owned(), participant_body(participant));
        }
        NodeEvent::ParticipantLeft {
            participant,
            reason,
            ..
        } => {
            fields.insert("participant".to_owned(), participant_body(participant));
            fields.insert(
                "reason".to_owned(),
                Value::from(LeaveReason::wire_name(*reason)),
            );
        }
        NodeEvent::RoomFinished { .. } => {}
    }
    if !matches!(event, NodeEvent::RoomFinished { .. }) {
        if let Some(topology_epoch) = epochs.topology_epoch {
            fields.insert("topology_epoch".to_owned(), Value::from(topology_epoch));
        }
        if let Some(owner_epoch) = epochs.owner_epoch {
            fields.insert("owner_epoch".to_owned(), Value::from(owner_epoch));
        }
    }
    serde_json::to_vec(&body).expect("a JSON value always serialises")
}

fn participant_body(participant: &Participant) -> Value {
    json!({
        "identity": participant.identity,
        "metadata": participant.metadata,
        "joined_at_ms": participant.joined_at_ms,
    })
}

pub fn retry_delay(attempt: u32, random: u64) -> Duration {
    let nominal = RETRY_DELAY_MIN
        .saturating_mul(1 << attempt.min(6))
        .min(RETRY_DELAY_MAX);
    let nominal_ms = u64::try_from(nominal.as_millis()).expect("at most 10 s in milliseconds");
    let half = nominal_ms / 2;
    Duration::from_millis(half + random % (nominal_ms - half + 1)).max(RETRY_DELAY_MIN)
}

struct Lane {
    sink: Arc<dyn EventSink>,
    credentials: Arc<NodeCredentials>,
    clock_ms: fn() -> u64,
    metrics: Arc<EventMetrics>,
}

impl Lane {
    async fn run(self, mut events: mpsc::UnboundedReceiver<Queued>) {
        let lane = &self;
        let mut rooms: HashMap<RoomId, VecDeque<Queued>> = HashMap::new();
        let mut ready: VecDeque<RoomId> = VecDeque::new();
        let mut in_flight = FuturesUnordered::new();
        let mut open = true;
        loop {
            while in_flight.len() < LANE_ROOMS_IN_FLIGHT
                && let Some(room) = ready.pop_front()
            {
                let event = rooms
                    .get_mut(&room)
                    .and_then(VecDeque::pop_front)
                    .expect("a ready room has a queued event");
                in_flight.push(async move {
                    lane.deliver(&event).await;
                    event.room
                });
            }
            tokio::select! {
                event = events.recv(), if open => match event {
                    Some(event) => match rooms.entry(event.room.clone()) {
                        Entry::Occupied(mut queue) => queue.get_mut().push_back(event),
                        Entry::Vacant(slot) => {
                            ready.push_back(slot.key().clone());
                            slot.insert(VecDeque::from([event]));
                        }
                    },
                    None => open = false,
                },
                Some(room) = in_flight.next(), if !in_flight.is_empty() => {
                    self.metrics.queued.fetch_sub(1, Ordering::AcqRel);
                    if rooms.get(&room).is_some_and(VecDeque::is_empty) {
                        rooms.remove(&room);
                    } else {
                        ready.push_back(room);
                    }
                }
                else => return,
            }
        }
    }

    async fn deliver(&self, event: &Queued) {
        let mut attempt = 0;
        loop {
            if event.enqueued.elapsed() > event.max_age {
                self.metrics.dropped(event.name);
                tracing::warn!(
                    event = "voice_event_expired",
                    id = event.id.as_str(),
                    room = event.room.0.as_str(),
                    name = event.name,
                    attempts = attempt,
                    "voice event expired before the API accepted it"
                );
                return;
            }
            let token =
                self.credentials
                    .sign_event(&event.id, &event.body, (self.clock_ms)() / 1_000);
            let delivery = self.sink.post(event.body.clone(), token).await;
            self.metrics.sent(event.name, delivery);
            match delivery {
                Delivery::Accepted => return,
                Delivery::Rejected(status) => {
                    tracing::warn!(
                        event = "voice_event_rejected",
                        id = event.id.as_str(),
                        room = event.room.0.as_str(),
                        name = event.name,
                        status,
                        "voice event rejected by the API"
                    );
                    return;
                }
                Delivery::Failed => {}
            }
            let delay = retry_delay(attempt, crate::entropy::u64().unwrap_or(0));
            attempt = attempt.saturating_add(1);
            tokio::time::sleep(delay).await;
        }
    }
}

pub struct Outbox {
    events: mpsc::UnboundedSender<NodeEvent>,
    closing: CancellationToken,
    dispatcher: JoinHandle<()>,
    lanes: Vec<JoinHandle<()>>,
    metrics: Arc<EventMetrics>,
    gate: SharedEventGate,
}

impl Outbox {
    pub fn from_config(config: &Config, boot_id: &str) -> anyhow::Result<Self> {
        let sink: Option<Arc<dyn EventSink>> = match &config.events_url {
            Some(url) => Some(Arc::new(HttpSink::new(url.clone())?)),
            None => None,
        };
        let credentials = NodeCredentials::from_config(config);
        let source = EventSource {
            boot_id: boot_id.to_owned(),
            region_id: config.region_id.clone(),
            server_id: config.server_id.clone(),
        };
        Ok(Self::start(
            source,
            sink,
            Arc::new(credentials),
            crate::auth::unix_now_ms,
        ))
    }

    pub fn start(
        source: EventSource,
        sink: Option<Arc<dyn EventSink>>,
        credentials: Arc<NodeCredentials>,
        clock_ms: fn() -> u64,
    ) -> Self {
        let (events, receiver) = mpsc::unbounded_channel();
        let closing = CancellationToken::new();
        let metrics = Arc::new(EventMetrics::default());
        let gate = SharedEventGate::default();
        let mut lanes = Vec::new();
        let dispatcher = match sink {
            Some(sink) => {
                let mut senders = Vec::with_capacity(OUTBOX_LANES);
                for _ in 0..OUTBOX_LANES {
                    let (sender, lane_events) = mpsc::unbounded_channel();
                    senders.push(sender);
                    let lane = Lane {
                        sink: sink.clone(),
                        credentials: credentials.clone(),
                        clock_ms,
                        metrics: metrics.clone(),
                    };
                    lanes.push(tokio::spawn(lane.run(lane_events)));
                }
                let lanes = Lanes {
                    senders,
                    metrics: metrics.clone(),
                    source,
                    clock_ms,
                    seq: 0,
                    gate: gate.clone(),
                };
                tokio::spawn(dispatch(receiver, lanes, closing.clone()))
            }
            None => tokio::spawn(discard(receiver, closing.clone())),
        };
        Self {
            events,
            closing,
            dispatcher,
            lanes,
            metrics,
            gate,
        }
    }

    pub fn attach_gate(&self, gate: Arc<dyn EventGate>) {
        let _ = self.gate.set(gate);
    }

    pub fn sender(&self) -> mpsc::UnboundedSender<NodeEvent> {
        self.events.clone()
    }

    pub fn queued(&self) -> usize {
        self.metrics.queued()
    }

    pub fn metrics(&self) -> Arc<EventMetrics> {
        self.metrics.clone()
    }

    pub async fn close(self, within: Duration) {
        self.closing.cancel();
        let _ = self.dispatcher.await;
        let aborts: Vec<_> = self.lanes.iter().map(JoinHandle::abort_handle).collect();
        let flushed = tokio::time::timeout(within, futures::future::join_all(self.lanes)).await;
        if flushed.is_err() {
            for abort in aborts {
                abort.abort();
            }
            tracing::warn!(
                event = "voice_event_flush_incomplete",
                undelivered = self.metrics.queued(),
                "voice events left undelivered at shutdown"
            );
        }
    }
}

async fn dispatch(
    mut receiver: mpsc::UnboundedReceiver<NodeEvent>,
    mut lanes: Lanes,
    closing: CancellationToken,
) {
    loop {
        tokio::select! {
            biased;
            () = closing.cancelled() => break,
            event = receiver.recv() => match event {
                Some(event) => lanes.enqueue(event),
                None => return,
            },
        }
    }
    while let Ok(event) = receiver.try_recv() {
        lanes.enqueue(event);
    }
}

async fn discard(mut receiver: mpsc::UnboundedReceiver<NodeEvent>, closing: CancellationToken) {
    loop {
        tokio::select! {
            () = closing.cancelled() => return,
            event = receiver.recv() => match event {
                Some(event) => tracing::debug!(
                    event = "voice_event_discarded",
                    room = event.room().0.as_str(),
                    name = event.wire_name(),
                    "EVENTS_URL is not set, voice event discarded"
                ),
                None => return,
            },
        }
    }
}
