// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

use fluxer_voice_protocol::signalling::VoiceMediaSource;
use tokio::sync::mpsc::{Receiver, UnboundedReceiver};
use tokio_util::sync::CancellationToken;

use crate::channel::api::{ChannelCommand, MediaRemoval, RosterKey};
use crate::channel::registry::Registry;
use crate::channel::stage::strike_source;
use crate::sfu::api::Outbound;
use crate::sfu::control::proto::IngressAbuseCause;
use crate::sfu::metrics::add_atomic_counter;

#[derive(Debug, Default)]
pub struct RouterMetrics {
    unknown_room_events: AtomicU64,
    advisory_events_dropped: AtomicU64,
}

impl RouterMetrics {
    pub fn unknown_room_events(&self) -> u64 {
        self.unknown_room_events.load(Ordering::Relaxed)
    }

    pub fn advisory_events_dropped(&self) -> u64 {
        self.advisory_events_dropped.load(Ordering::Relaxed)
    }
}

pub struct SfuRouter {
    registry: Arc<Registry>,
    metrics: Arc<RouterMetrics>,
}

impl SfuRouter {
    pub fn new(registry: Arc<Registry>, metrics: Arc<RouterMetrics>) -> Self {
        Self { registry, metrics }
    }

    pub async fn run(
        self,
        mut lifecycle: UnboundedReceiver<Outbound>,
        mut advisory: Receiver<Outbound>,
        shutdown: CancellationToken,
    ) {
        let mut lifecycle_open = true;
        let mut advisory_open = true;
        while lifecycle_open || advisory_open {
            tokio::select! {
                biased;
                () = shutdown.cancelled() => return,
                event = lifecycle.recv(), if lifecycle_open => match event {
                    Some(event) => self.route(event),
                    None => lifecycle_open = false,
                },
                event = advisory.recv(), if advisory_open => match event {
                    Some(event) => self.route(event),
                    None => advisory_open = false,
                },
            }
        }
    }

    pub fn route(&self, event: Outbound) {
        match event {
            Outbound::MediaConnected {
                channel_id,
                user_id,
                session_id,
                generation,
            } => {
                let key = roster_key(user_id, session_id);
                self.lifecycle(
                    channel_id,
                    "media_connected",
                    ChannelCommand::MediaConnected { key, generation },
                );
            }
            Outbound::MediaDisconnected {
                channel_id,
                user_id,
                session_id,
                generation,
            } => {
                let key = roster_key(user_id, session_id);
                self.lifecycle(
                    channel_id,
                    "media_disconnected",
                    ChannelCommand::MediaRemove {
                        key,
                        generation,
                        cause: MediaRemoval::MediaDisconnected,
                    },
                );
            }
            Outbound::IngressAbuse {
                channel_id,
                user_id,
                session_id,
                generation,
                cause,
            } => {
                tracing::info!(
                    event = "voice_sfu_ingress_abuse",
                    channel_id,
                    user_id,
                    generation,
                    cause = cause.label(),
                    "voice sfu force removing a session"
                );
                let key = roster_key(user_id, session_id);
                let cause = match cause {
                    IngressAbuseCause::Flood | IngressAbuseCause::GrossOverrun => {
                        MediaRemoval::IngressAbuse
                    }
                    IngressAbuseCause::ListenOnly(source) => {
                        MediaRemoval::ListenOnlyPublish(strike_source(source))
                    }
                };
                self.lifecycle(
                    channel_id,
                    "ingress_abuse",
                    ChannelCommand::MediaRemove {
                        key,
                        generation,
                        cause,
                    },
                );
            }
            Outbound::PublisherLayerWants {
                channel_id,
                publisher,
                source,
                active_rids,
            } => {
                let Some(source) = VoiceMediaSource::from_wire_value(&source) else {
                    add_atomic_counter(&self.metrics.advisory_events_dropped, 1);
                    return;
                };
                let Some(room) = self.room(channel_id) else {
                    return;
                };
                let command = ChannelCommand::PublisherLayerWants {
                    key: roster_key(publisher.user_id, publisher.session_id),
                    generation: publisher.generation,
                    source,
                    layers_active: !active_rids.is_empty(),
                };
                if room.try_send(command).is_err() {
                    add_atomic_counter(&self.metrics.advisory_events_dropped, 1);
                    tracing::warn!(
                        event = "voice_publisher_layer_wants_dropped",
                        channel_id,
                        "voice publisher layer wants found the room mailbox full"
                    );
                }
            }
            Outbound::MediaSinkState {
                channel_id,
                subscriber,
                sinks,
            } => {
                let Some(room) = self.room(channel_id) else {
                    return;
                };
                room.post(ChannelCommand::MediaSinkState {
                    key: roster_key(subscriber.user_id, subscriber.session_id),
                    generation: subscriber.generation,
                    sinks,
                });
            }
            Outbound::ChannelEmpty { channel_id } => {
                tracing::debug!(channel_id, "voice sfu channel empty");
            }
            Outbound::Ok
            | Outbound::Error { .. }
            | Outbound::SessionAdded { .. }
            | Outbound::Stats { .. } => {
                tracing::error!(
                    event = "voice_sfu_unexpected_event",
                    kind = super::control::outbound_kind(&event),
                    "voice sfu emitted a reply as an event"
                );
            }
        }
    }

    fn room(&self, channel_id: u64) -> Option<crate::channel::api::ChannelHandle> {
        let room = self.registry.find_channel(channel_id);
        if room.is_none() {
            add_atomic_counter(&self.metrics.unknown_room_events, 1);
        }
        room
    }

    fn lifecycle(&self, channel_id: u64, kind: &'static str, command: ChannelCommand) {
        match self.room(channel_id) {
            Some(room) => room.post(command),
            None => tracing::warn!(
                event = "voice_sfu_event_unknown_room",
                kind,
                channel_id,
                "voice sfu event referenced a room this node does not host"
            ),
        }
    }
}

fn roster_key(user_id: u64, connection_id: String) -> RosterKey {
    RosterKey {
        user_id,
        connection_id,
    }
}
