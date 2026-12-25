// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap};
use std::sync::{Arc, Mutex, RwLock, Weak};
use std::time::{Duration, Instant};

use fluxer_voice_protocol::signalling::VoiceMediaSource;
use tokio::sync::Notify;
use tokio_util::sync::CancellationToken;

use crate::channel::room::{MEDIA_MUTATION_DEADLINE, MediaPlane};
use crate::qos::{LayerGrant, QosAction, QosActuator, RoomContention, SourceSample};
use crate::sfu::api::SfuCallError;
use crate::sfu::control::proto::{Outbound, Request};
use crate::sfu::forward::{SharedChannelGraph, SharedChannelGraphState};
use crate::sfu::ingress_limit::ASSIGNED_RATE_HEADROOM_PERCENT;
use crate::sfu::metrics::SfuQosMetrics;
use crate::sfu::session::{QosAudioGrant, QosLayerGrant, QosSourceLevel, SessionKey, TrackSource};

pub const QOS_ACTIONS_PENDING_MAX: usize = 131_072;
pub const QOS_ACTION_RETRY_INITIAL: Duration = Duration::from_millis(100);
pub const QOS_ACTION_RETRY_MAX: Duration = Duration::from_millis(5_000);
pub const QOS_LEVEL_POLICE: u8 = 4;
pub const QOS_LEVEL_PAUSE: u8 = 5;

#[derive(Debug, Default)]
pub struct SfuQos {
    metrics: Arc<SfuQosMetrics>,
    graphs: RwLock<HashMap<Arc<str>, Weak<SharedChannelGraphState>>>,
}

impl SfuQos {
    pub fn new(metrics: Arc<SfuQosMetrics>) -> Self {
        Self {
            metrics,
            graphs: RwLock::default(),
        }
    }

    pub fn metrics(&self) -> &SfuQosMetrics {
        &self.metrics
    }

    pub fn register(&self, channel: &Arc<str>, graph: &SharedChannelGraph) {
        self.graphs
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(Arc::clone(channel), Arc::downgrade(graph));
    }

    pub fn unregister(&self, channel: &str, graph: &SharedChannelGraph) {
        let mut graphs = self
            .graphs
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if graphs
            .get(channel)
            .is_some_and(|held| held.ptr_eq(&Arc::downgrade(graph)) || held.strong_count() == 0)
        {
            graphs.remove(channel);
        }
    }

    pub fn graph(&self, channel: &str) -> Option<SharedChannelGraph> {
        self.graphs
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(channel)
            .and_then(Weak::upgrade)
    }

    fn sample(
        &self,
        channel: &str,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Option<SourceSample> {
        let graph = self.graph(channel)?;
        let (mut guard, now) = graph.lock_now();
        guard.session_qos_sample(channel, publisher, source, now)
    }

    fn generation(&self, channel: &str, publisher: &SessionKey) -> Option<u64> {
        let graph = self.graph(channel)?;
        let (guard, _) = graph.lock_now();
        guard.session_generation(channel, publisher)
    }
}

pub const fn track_source(source: VoiceMediaSource) -> TrackSource {
    match source {
        VoiceMediaSource::Camera => TrackSource::Camera,
        VoiceMediaSource::Screen => TrackSource::ScreenVideo,
    }
}

fn layer_grant(grant: &LayerGrant, max_long_edge: u32) -> QosLayerGrant {
    QosLayerGrant {
        ssrc: grant.ssrc,
        max_bitrate_bps: u32::try_from(grant.max_bitrate_bps).unwrap_or(u32::MAX),
        max_framerate: grant.max_framerate,
        max_pixels: grant.max_pixels,
        max_long_edge,
    }
}

fn level(source: VoiceMediaSource) -> QosSourceLevel {
    QosSourceLevel {
        source: track_source(source),
        level: None,
        shed_layers: None,
        pace_permille: None,
        thin_framerate: None,
    }
}

fn clamped_bps(bps: Option<u64>) -> Option<u32> {
    bps.map(|bps| u32::try_from(bps).unwrap_or(u32::MAX).max(1))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum ActionKind {
    Grants(TrackSource),
    Session,
    Contention,
    Room,
    Step(TrackSource),
    Shed(TrackSource),
    Pace(TrackSource),
    Thin(TrackSource),
    Headroom(TrackSource),
}

impl ActionKind {
    fn of(action: &QosAction) -> Self {
        match action {
            QosAction::SetGrants { source, .. } => Self::Grants(track_source(*source)),
            QosAction::SetSession { .. } => Self::Session,
            QosAction::SetContention { .. } => Self::Contention,
            QosAction::Pause { source } | QosAction::Resume { source } => {
                Self::Step(track_source(*source))
            }
            QosAction::Shed { source, .. } => Self::Shed(track_source(*source)),
            QosAction::Pace { source, .. } => Self::Pace(track_source(*source)),
            QosAction::Thin { source, .. } | QosAction::Unthin { source } => {
                Self::Thin(track_source(*source))
            }
            QosAction::Police { source, .. } => Self::Headroom(track_source(*source)),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct ActionSlot {
    channel_id: u64,
    user_id: u64,
    session_id: Arc<str>,
    kind: ActionKind,
}

impl ActionSlot {
    fn room(channel_id: u64) -> Self {
        Self {
            channel_id,
            user_id: 0,
            session_id: Arc::from(""),
            kind: ActionKind::Room,
        }
    }
}

#[derive(Debug)]
struct PendingAction {
    order: u64,
    request: Request,
}

#[derive(Debug, Default)]
struct PendingActions {
    slots: HashMap<ActionSlot, PendingAction>,
    order: BTreeMap<u64, ActionSlot>,
    next_order: u64,
}

#[derive(Debug, Default)]
struct ActionQueue {
    pending: Mutex<PendingActions>,
    wake: Notify,
}

impl ActionQueue {
    fn lock(&self) -> std::sync::MutexGuard<'_, PendingActions> {
        self.pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn enact(&self, slot: ActionSlot, request: Request) -> bool {
        {
            let mut guard = self.lock();
            let pending = &mut *guard;
            if let Some(previous) = pending.slots.remove(&slot) {
                pending.order.remove(&previous.order);
            } else if pending.slots.len() >= QOS_ACTIONS_PENDING_MAX {
                return false;
            }
            pending.next_order = pending
                .next_order
                .checked_add(1)
                .expect("qos action order exhausted");
            let order = pending.next_order;
            pending.order.insert(order, slot.clone());
            pending.slots.insert(slot, PendingAction { order, request });
        }
        self.wake.notify_one();
        true
    }

    fn next(&self) -> Option<(ActionSlot, PendingAction)> {
        let mut pending = self.lock();
        let (_, slot) = pending.order.pop_first()?;
        let action = pending
            .slots
            .remove(&slot)
            .expect("an ordered qos action keeps its slot");
        Some((slot, action))
    }

    fn reassert(&self, slot: ActionSlot, action: PendingAction) {
        let mut pending = self.lock();
        if pending.slots.contains_key(&slot) {
            return;
        }
        assert!(pending.order.insert(action.order, slot.clone()).is_none());
        pending.slots.insert(slot, action);
    }
}

#[derive(Debug)]
pub struct SfuQosActuator {
    hub: Arc<SfuQos>,
    actions: Arc<ActionQueue>,
}

impl SfuQosActuator {
    pub fn spawn(
        hub: Arc<SfuQos>,
        media: Arc<dyn MediaPlane>,
        shutdown: CancellationToken,
    ) -> Self {
        let actions = Arc::new(ActionQueue::default());
        tokio::spawn(drain_actions(Arc::clone(&actions), media, shutdown));
        Self { hub, actions }
    }

    fn request(
        &self,
        channel_id: u64,
        user_id: u64,
        session_id: &str,
        action: QosAction,
    ) -> Option<Request> {
        let channel = channel_id.to_string();
        let publisher = SessionKey::new(user_id.to_string(), session_id.to_owned());
        let generation = self.hub.generation(&channel, &publisher)?;
        let session_qos = |layers: Vec<QosLayerGrant>,
                           audio: Option<QosAudioGrant>,
                           levels: Vec<QosSourceLevel>,
                           grace_until: Option<Instant>,
                           deny: Option<u8>| Request::SetSessionQos {
            channel_id,
            user_id,
            session_id: session_id.to_owned(),
            generation,
            layers,
            audio,
            levels,
            grace_until,
            deny,
        };
        match action {
            QosAction::SetGrants {
                layers,
                grace_ms,
                max_long_edge,
                ..
            } => {
                let grace_until = (grace_ms > 0)
                    .then(|| crate::clock::now() + std::time::Duration::from_millis(grace_ms));
                Some(session_qos(
                    layers
                        .iter()
                        .map(|grant| layer_grant(grant, max_long_edge))
                        .collect(),
                    None,
                    Vec::new(),
                    grace_until,
                    None,
                ))
            }
            QosAction::SetSession {
                deny,
                mic_bps,
                screen_audio_bps,
                grace_ms,
                ..
            } => {
                let grace_until = (grace_ms > 0)
                    .then(|| crate::clock::now() + std::time::Duration::from_millis(grace_ms));
                Some(session_qos(
                    Vec::new(),
                    Some(QosAudioGrant {
                        mic_bps,
                        screen_audio_bps,
                    }),
                    Vec::new(),
                    grace_until,
                    Some(deny),
                ))
            }
            QosAction::SetContention {
                class,
                mode,
                egress_max_bps,
            } => Some(Request::SetSessionContention {
                channel_id,
                user_id,
                session_id: session_id.to_owned(),
                generation,
                class,
                mode,
                egress_max_bps: clamped_bps(egress_max_bps),
            }),
            QosAction::Shed { source, layers } => Some(session_qos(
                Vec::new(),
                None,
                vec![QosSourceLevel {
                    shed_layers: Some(layers),
                    ..level(source)
                }],
                None,
                None,
            )),
            QosAction::Pace { source, permille } => Some(session_qos(
                Vec::new(),
                None,
                vec![QosSourceLevel {
                    pace_permille: Some(u16::try_from(permille.min(1_000)).unwrap_or(1_000)),
                    ..level(source)
                }],
                None,
                None,
            )),
            QosAction::Thin { source, framerate } => Some(session_qos(
                Vec::new(),
                None,
                vec![QosSourceLevel {
                    thin_framerate: Some(framerate.max(1)),
                    ..level(source)
                }],
                None,
                None,
            )),
            QosAction::Unthin { source } => Some(session_qos(
                Vec::new(),
                None,
                vec![QosSourceLevel {
                    thin_framerate: Some(0),
                    ..level(source)
                }],
                None,
                None,
            )),
            QosAction::Pause { source } => Some(session_qos(
                Vec::new(),
                None,
                vec![QosSourceLevel {
                    level: Some(QOS_LEVEL_PAUSE),
                    ..level(source)
                }],
                None,
                None,
            )),
            QosAction::Resume { source } => Some(session_qos(
                Vec::new(),
                None,
                vec![QosSourceLevel {
                    level: Some(QOS_LEVEL_POLICE),
                    ..level(source)
                }],
                None,
                None,
            )),
            QosAction::Police {
                source,
                headroom_percent,
            } => Some(Request::SetIngressHeadroom {
                channel_id,
                user_id,
                session_id: session_id.to_owned(),
                generation,
                source: track_source(source),
                ssrc: None,
                headroom_percent: headroom_percent
                    .min(u32::try_from(ASSIGNED_RATE_HEADROOM_PERCENT).unwrap_or(u32::MAX)),
            }),
        }
    }
}

impl QosActuator for SfuQosActuator {
    fn sample(
        &self,
        channel_id: u64,
        user_id: u64,
        session_id: &str,
        source: VoiceMediaSource,
    ) -> Option<SourceSample> {
        let publisher = SessionKey::new(user_id.to_string(), session_id.to_owned());
        self.hub
            .sample(&channel_id.to_string(), &publisher, track_source(source))
    }

    fn apply_room(&self, channel_id: u64, policy: RoomContention) {
        if self.hub.graph(&channel_id.to_string()).is_none() {
            return;
        }
        let request = Request::SetRoomQos {
            channel_id,
            mode: policy.mode,
            video_ceiling_bps: clamped_bps(policy.video_ceiling_bps),
            egress_budget_bps: policy.egress_budget_bps.map(|bps| bps.max(1)),
            ingress_budget_bps: policy.ingress_budget_bps.map(|bps| bps.max(1)),
        };
        if !self.actions.enact(ActionSlot::room(channel_id), request) {
            tracing::warn!(
                event = "voice_qos_action_dropped",
                channel_id,
                "voice qos room action could not be held for the media plane"
            );
        }
    }

    fn apply(&self, channel_id: u64, user_id: u64, session_id: &str, action: QosAction) {
        let kind = ActionKind::of(&action);
        let Some(request) = self.request(channel_id, user_id, session_id, action) else {
            return;
        };
        let slot = ActionSlot {
            channel_id,
            user_id,
            session_id: Arc::from(session_id),
            kind,
        };
        if !self.actions.enact(slot, request) {
            tracing::warn!(
                event = "voice_qos_action_dropped",
                channel_id,
                "voice qos action could not be held for the media plane"
            );
        }
    }
}

const fn retriable(error: &SfuCallError) -> bool {
    matches!(
        error,
        SfuCallError::Exhausted | SfuCallError::DeadlineExceeded | SfuCallError::Stopped
    )
}

async fn drain_actions(
    actions: Arc<ActionQueue>,
    media: Arc<dyn MediaPlane>,
    shutdown: CancellationToken,
) {
    let mut backoff = QOS_ACTION_RETRY_INITIAL;
    loop {
        let Some((slot, action)) = actions.next() else {
            tokio::select! {
                () = shutdown.cancelled() => return,
                () = actions.wake.notified() => continue,
            }
        };
        let kind = crate::sfu::control::request_kind(&action.request);
        let outcome = tokio::select! {
            () = shutdown.cancelled() => return,
            outcome = media.call(
                action.request.clone(),
                tokio::time::Instant::now() + MEDIA_MUTATION_DEADLINE,
            ) => outcome,
        };
        match outcome {
            Ok(Outbound::Ok) => backoff = QOS_ACTION_RETRY_INITIAL,
            Ok(outbound) => {
                backoff = QOS_ACTION_RETRY_INITIAL;
                tracing::debug!(
                    event = "voice_qos_action_refused",
                    request = kind,
                    outcome = crate::sfu::control::outbound_kind(&outbound),
                    "voice qos action refused by media"
                );
            }
            Err(SfuCallError::ShuttingDown) => return,
            Err(error) if retriable(&error) => {
                tracing::warn!(
                    event = "voice_qos_action_retried",
                    request = kind,
                    error = %error,
                    retry_ms = u64::try_from(backoff.as_millis()).unwrap_or(u64::MAX),
                    "voice qos action failed and is reasserted"
                );
                actions.reassert(slot, action);
                tokio::select! {
                    () = shutdown.cancelled() => return,
                    () = tokio::time::sleep(backoff) => {}
                }
                backoff = backoff.saturating_mul(2).min(QOS_ACTION_RETRY_MAX);
            }
            Err(error) => tracing::warn!(
                event = "voice_qos_action_failed",
                request = kind,
                error = %error,
                "voice qos action failed"
            ),
        }
    }
}
