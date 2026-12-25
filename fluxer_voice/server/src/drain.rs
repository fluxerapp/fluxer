// SPDX-License-Identifier: AGPL-3.0-or-later

use std::future::Future;
use std::pin::Pin;
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Duration;

use futures::future::join_all;
use tokio_util::sync::CancellationToken;
use url::Url;

use crate::auth::{NodeCredentials, unix_now, unix_now_ms};
use crate::channel::api::{ChannelCommand, ChannelHandle};
use crate::config::Config;
use crate::control::migrate::MigDesk;
use crate::control::outbox::{RETRY_DELAY_MAX, http_client, retry_delay};
use crate::control::view::ControlRooms;
use crate::http::NodeState;
use fluxer_voice_protocol::migrate::{VOICE_NODE_FEATURE_EVACUATE, VOICE_NODE_FEATURE_MIGRATE};

pub const EVACUATION_TIMEOUT: Duration = Duration::from_secs(5);
pub const STOPPING_LEAD: Duration = Duration::from_secs(2);
pub const DRAINING_BODY: &[u8] = br#"{"draining":true}"#;
pub const ACCEPTING_BODY: &[u8] = br#"{"draining":false}"#;
pub const STOPPING_BODY: &[u8] = br#"{"stopping":true}"#;
pub const STOPPING_FEATURE: &str = "stopping";
pub const EVACUATION_QUIET: Duration = Duration::from_secs(10);
pub const NODE_REPLY_BYTES_MAX: usize = 64 * 1024;

pub fn draining_body(draining: bool) -> &'static [u8] {
    if draining {
        DRAINING_BODY
    } else {
        ACCEPTING_BODY
    }
}

#[derive(Clone, Default)]
pub struct DrainTrigger {
    signals: Arc<AtomicUsize>,
    begin: CancellationToken,
    now: CancellationToken,
}

impl DrainTrigger {
    pub fn signal(&self) {
        if self.signals.fetch_add(1, Ordering::AcqRel) == 0 {
            tracing::info!(
                event = "voice_drain_signal",
                "draining, a second signal evacuates"
            );
            self.begin.cancel();
        } else {
            tracing::info!(event = "voice_drain_signal", "evacuating at once");
            self.evacuate();
        }
    }

    pub fn evacuate(&self) {
        self.signals.fetch_add(1, Ordering::AcqRel);
        self.begin.cancel();
        self.now.cancel();
    }
}

pub fn listen_for_signals(trigger: DrainTrigger) -> std::io::Result<()> {
    #[cfg(unix)]
    {
        use tokio::signal::unix::{SignalKind, signal};
        let mut terminate = signal(SignalKind::terminate())?;
        let mut interrupt = signal(SignalKind::interrupt())?;
        tokio::spawn(async move {
            loop {
                tokio::select! {
                    received = terminate.recv() => if received.is_none() { return },
                    received = interrupt.recv() => if received.is_none() { return },
                }
                trigger.signal();
            }
        });
    }
    #[cfg(not(unix))]
    tokio::spawn(async move {
        while tokio::signal::ctrl_c().await.is_ok() {
            trigger.signal();
        }
    });
    Ok(())
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct NodeReply {
    pub accepts_stopping: bool,
    pub accepts_evacuate: bool,
    pub accepts_migrate: bool,
}

pub fn evacuating_body(stop_grace: Duration) -> Vec<u8> {
    let stop_grace_ms = u64::try_from(stop_grace.as_millis())
        .unwrap_or(u64::MAX)
        .clamp(STOP_GRACE_MS_MIN, STOP_GRACE_MS_MAX);
    serde_json::to_vec(&serde_json::json!({
        "stopping": true,
        "evacuate": true,
        "stop_grace_ms": stop_grace_ms,
    }))
    .expect("a JSON value always serialises")
}

pub const STOP_GRACE_MS_MIN: u64 = 1_000;
pub const STOP_GRACE_MS_MAX: u64 = 24 * 60 * 60 * 1_000;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum NodeCallError {
    Rejected(String),
    Failed(String),
    Throttled {
        message: String,
        retry_after: Option<Duration>,
    },
}

impl NodeCallError {
    fn retry_delay(&self, attempt: u32) -> Duration {
        let backoff = retry_delay(attempt, crate::entropy::u64().unwrap_or(0));
        match self {
            Self::Throttled {
                retry_after: Some(retry_after),
                ..
            } => backoff.max(*retry_after),
            _ => backoff,
        }
    }
}

impl std::fmt::Display for NodeCallError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Rejected(message) | Self::Failed(message) | Self::Throttled { message, .. } => {
                formatter.write_str(message)
            }
        }
    }
}

pub fn retry_after(headers: &reqwest::header::HeaderMap) -> Option<Duration> {
    headers
        .get(reqwest::header::RETRY_AFTER)?
        .to_str()
        .ok()?
        .trim()
        .parse::<u64>()
        .ok()
        .map(|seconds| Duration::from_secs(seconds).min(RETRY_DELAY_MAX))
}

pub type NodeCall<'a, T> = Pin<Box<dyn Future<Output = Result<T, NodeCallError>> + Send + 'a>>;

pub trait NodeApi: Send + Sync {
    fn set_draining(&self, draining: bool) -> NodeCall<'_, NodeReply>;
    fn report_stopping(&self) -> NodeCall<'_, ()>;
    fn report_evacuating(&self, stop_grace: Duration) -> NodeCall<'_, bool>;
}

#[derive(serde::Deserialize)]
struct NodeResponse {
    #[serde(default)]
    features: Vec<String>,
}

pub fn parse_node_reply(body: &[u8]) -> NodeReply {
    serde_json::from_slice::<NodeResponse>(body)
        .map(|response| {
            let lists = |name: &str| response.features.iter().any(|feature| feature == name);
            NodeReply {
                accepts_stopping: lists(STOPPING_FEATURE),
                accepts_evacuate: lists(STOPPING_FEATURE) && lists(VOICE_NODE_FEATURE_EVACUATE),
                accepts_migrate: lists(VOICE_NODE_FEATURE_MIGRATE),
            }
        })
        .unwrap_or_default()
}

pub struct HttpNodeApi {
    client: reqwest::Client,
    url: Url,
    credentials: NodeCredentials,
}

impl HttpNodeApi {
    pub fn from_config(config: &Config) -> anyhow::Result<Option<Arc<dyn NodeApi>>> {
        let Some(url) = config.node_url.clone() else {
            return Ok(None);
        };
        let credentials = NodeCredentials::from_config(config);
        Ok(Some(Arc::new(Self {
            client: http_client()?,
            url,
            credentials,
        })))
    }

    async fn patch(&self, body: &[u8]) -> Result<reqwest::Response, NodeCallError> {
        let token = self.credentials.sign_node("PATCH", body, unix_now());
        let response = self
            .client
            .patch(self.url.clone())
            .bearer_auth(token)
            .header(reqwest::header::CONTENT_TYPE, "application/json")
            .body(body.to_vec())
            .send()
            .await
            .map_err(|error| NodeCallError::Failed(error.to_string()))?;
        let status = response.status();
        if status.is_success() {
            Ok(response)
        } else if status == reqwest::StatusCode::TOO_MANY_REQUESTS
            || status == reqwest::StatusCode::REQUEST_TIMEOUT
        {
            Err(NodeCallError::Throttled {
                message: format!("HTTP {status}"),
                retry_after: retry_after(response.headers()),
            })
        } else if status.is_client_error() {
            Err(NodeCallError::Rejected(format!("HTTP {status}")))
        } else {
            Err(NodeCallError::Failed(format!("HTTP {status}")))
        }
    }
}

async fn read_bounded(mut response: reqwest::Response, max: usize) -> Option<Vec<u8>> {
    let mut body = Vec::new();
    while let Some(chunk) = response.chunk().await.ok()? {
        if body.len() + chunk.len() > max {
            return None;
        }
        body.extend_from_slice(&chunk);
    }
    Some(body)
}

impl NodeApi for HttpNodeApi {
    fn set_draining(&self, draining: bool) -> NodeCall<'_, NodeReply> {
        Box::pin(async move {
            let response = self.patch(draining_body(draining)).await?;
            Ok(read_bounded(response, NODE_REPLY_BYTES_MAX)
                .await
                .map(|body| parse_node_reply(&body))
                .unwrap_or_default())
        })
    }

    fn report_stopping(&self) -> NodeCall<'_, ()> {
        Box::pin(async move {
            self.patch(STOPPING_BODY).await?;
            Ok(())
        })
    }

    fn report_evacuating(&self, stop_grace: Duration) -> NodeCall<'_, bool> {
        Box::pin(async move {
            let response = self.patch(&evacuating_body(stop_grace)).await?;
            Ok(response.status() == reqwest::StatusCode::ACCEPTED)
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DrainEnd {
    Empty,
    Timeout,
    Now,
}

pub struct Drain {
    node: Arc<NodeState>,
    rooms: Arc<dyn ControlRooms>,
    api: Option<Arc<dyn NodeApi>>,
    timeout: Duration,
    trigger: DrainTrigger,
    migrate: Option<Arc<MigDesk>>,
}

impl Drain {
    pub fn new(
        node: Arc<NodeState>,
        rooms: Arc<dyn ControlRooms>,
        api: Option<Arc<dyn NodeApi>>,
        timeout: Duration,
        trigger: DrainTrigger,
    ) -> Self {
        Self {
            node,
            rooms,
            api,
            timeout,
            trigger,
            migrate: None,
        }
    }

    #[must_use]
    pub fn with_migrate(mut self, desk: Arc<MigDesk>) -> Self {
        self.migrate = Some(desk);
        self
    }

    pub async fn run(self) -> DrainEnd {
        let accepting = CancellationToken::new();
        let reporting = self
            .api
            .clone()
            .filter(|_| !self.trigger.begin.is_cancelled())
            .map(|api| {
                let migrate = self.migrate.clone();
                let accepting = accepting.clone();
                tokio::spawn(async move {
                    let reply = report_draining(api, false, accepting).await;
                    learn_features(migrate.as_deref(), reply);
                    reply
                })
            });
        self.trigger.begin.cancelled().await;
        accepting.cancel();
        self.node.begin_drain(unix_now_ms(), self.timeout);
        tracing::info!(
            event = "voice_drain_started",
            sessions = self.node.sessions(),
            timeout_secs = self.timeout.as_secs(),
            "fluxer-voice draining"
        );
        let started = tokio::time::Instant::now();
        let marked = CancellationToken::new();
        let marking = self.api.clone().map(|api| {
            let marked = marked.clone();
            let migrate = self.migrate.clone();
            let timeout = self.timeout;
            tokio::spawn(async move {
                if let Some(reporting) = reporting {
                    let _ = reporting.await;
                }
                let reply = report_draining(api.clone(), true, marked).await;
                learn_features(migrate.as_deref(), reply);
                if reply.is_some_and(|reply| reply.accepts_evacuate) {
                    let stop_grace = timeout.saturating_sub(started.elapsed());
                    if report_evacuating(api, stop_grace).await == Some(true) {
                        tokio::spawn(watch_evacuation(migrate));
                    }
                }
                reply
            })
        });
        let end = tokio::select! {
            biased;
            () = self.trigger.now.cancelled() => DrainEnd::Now,
            () = self.node.wait_empty() => DrainEnd::Empty,
            () = tokio::time::sleep(self.timeout) => DrainEnd::Timeout,
        };
        let api = self.api.clone();
        let settled = CancellationToken::new();
        let stopping = tokio::spawn({
            let settled = settled.clone();
            async move {
                let reply = match marking {
                    Some(mut marking) => {
                        match tokio::time::timeout(EVACUATION_TIMEOUT, &mut marking).await {
                            Ok(joined) => joined.ok().flatten(),
                            Err(_) => {
                                marked.cancel();
                                marking.await.ok().flatten()
                            }
                        }
                    }
                    None => None,
                };
                if let (Some(api), Some(reply)) = (api, reply)
                    && reply.accepts_stopping
                {
                    report_stopping(api, &settled).await;
                }
                settled.cancel();
            }
        });
        if tokio::time::timeout(STOPPING_LEAD, settled.cancelled())
            .await
            .is_err()
        {
            tracing::warn!(
                event = "voice_drain_stopping_late",
                "the API has not taken the stopping report yet, evacuating anyway"
            );
        }
        evacuate(self.rooms.hosted()).await;
        let emptied = tokio::time::timeout(EVACUATION_TIMEOUT, self.node.wait_empty());
        let (_, emptied) = tokio::join!(stopping, emptied);
        if emptied.is_err() {
            tracing::warn!(
                event = "voice_drain_sessions_left",
                sessions = self.node.sessions(),
                "sessions still open after the evacuation"
            );
        }
        end
    }
}

fn learn_features(migrate: Option<&MigDesk>, reply: Option<NodeReply>) {
    if let (Some(migrate), Some(reply)) = (migrate, reply) {
        migrate
            .api_features()
            .set(reply.accepts_migrate, reply.accepts_evacuate);
    }
}

async fn report_evacuating(api: Arc<dyn NodeApi>, stop_grace: Duration) -> Option<bool> {
    let reporting = async {
        let mut attempt = 0;
        loop {
            let error = match api.report_evacuating(stop_grace).await {
                Ok(accepted) => {
                    tracing::info!(
                        event = "voice_drain_evacuation_reported",
                        accepted,
                        stop_grace_ms = u64::try_from(stop_grace.as_millis()).unwrap_or(u64::MAX),
                        "the API was asked to move this node's calls"
                    );
                    return Some(accepted);
                }
                Err(NodeCallError::Rejected(error)) => {
                    tracing::warn!(
                        event = "voice_drain_evacuation_rejected",
                        error = error.as_str(),
                        "the API refused the evacuation request, draining as before"
                    );
                    return None;
                }
                Err(error) => error,
            };
            tracing::warn!(
                event = "voice_drain_evacuation_failed",
                error = %error,
                attempts = attempt + 1,
                "the API was not asked to move this node's calls, retrying"
            );
            tokio::time::sleep(error.retry_delay(attempt)).await;
            attempt = attempt.saturating_add(1);
        }
    };
    tokio::time::timeout(EVACUATION_TIMEOUT, reporting)
        .await
        .ok()
        .flatten()
}

async fn watch_evacuation(migrate: Option<Arc<MigDesk>>) {
    let Some(migrate) = migrate else {
        return;
    };
    if !migrate.wait_called(EVACUATION_QUIET).await {
        tracing::warn!(
            event = "voice_drain_evacuation_silent",
            "the API made no migration call within 10 seconds, draining as before"
        );
    }
}

async fn report_draining(
    api: Arc<dyn NodeApi>,
    draining: bool,
    ended: CancellationToken,
) -> Option<NodeReply> {
    let mut attempt = 0;
    loop {
        let error = match api.set_draining(draining).await {
            Ok(reply) => return Some(reply),
            Err(error) => error,
        };
        tracing::warn!(
            event = "voice_drain_node_update_failed",
            error = %error,
            draining,
            attempts = attempt + 1,
            "the API was not told the draining state of this node, retrying"
        );
        let delay = error.retry_delay(attempt);
        attempt = attempt.saturating_add(1);
        tokio::select! {
            () = ended.cancelled() => return None,
            () = tokio::time::sleep(delay) => {}
        }
    }
}

async fn report_stopping(api: Arc<dyn NodeApi>, settled: &CancellationToken) {
    let reporting = async {
        let mut attempt = 0;
        loop {
            let error = match api.report_stopping().await {
                Ok(()) => {
                    settled.cancel();
                    tracing::info!(
                        event = "voice_drain_stopping_reported",
                        attempts = attempt + 1,
                        "the API was told this node is stopping"
                    );
                    return;
                }
                Err(NodeCallError::Rejected(error)) => {
                    settled.cancel();
                    tracing::warn!(
                        event = "voice_drain_stopping_rejected",
                        error = error.as_str(),
                        "the API refused the stopping report, not retrying"
                    );
                    return;
                }
                Err(error) => error,
            };
            tracing::warn!(
                event = "voice_drain_stopping_failed",
                error = %error,
                attempts = attempt + 1,
                "the API was not told this node is stopping, retrying"
            );
            tokio::time::sleep(error.retry_delay(attempt)).await;
            attempt = attempt.saturating_add(1);
        }
    };
    if tokio::time::timeout(EVACUATION_TIMEOUT, reporting)
        .await
        .is_err()
    {
        tracing::warn!(
            event = "voice_drain_stopping_unreported",
            "the API was not told this node is stopping within the evacuation timeout"
        );
    }
}

async fn evacuate(rooms: Vec<ChannelHandle>) {
    let answers = join_all(rooms.iter().map(|room| {
        room.call(
            |reply| ChannelCommand::Shutdown { reply },
            EVACUATION_TIMEOUT,
        )
    }))
    .await;
    for (room, answer) in rooms.iter().zip(answers) {
        if let Err(error) = answer {
            tracing::warn!(
                event = "voice_drain_room_unanswered",
                room = room.room().0.as_str(),
                error = %error,
                "a room did not answer the evacuation"
            );
        }
    }
}
