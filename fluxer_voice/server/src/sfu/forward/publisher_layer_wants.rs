// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

pub(super) struct SentLayerWants {
    generation: u64,
    active: Vec<Arc<str>>,
}

impl SentLayerWants {
    fn told(&self, generation: u64, active: &[Arc<str>]) -> bool {
        self.generation == generation && self.active == active
    }
}

pub(super) fn emit_publisher_layer_wants(refresh: PublisherLayerWantsRefresh<'_>) {
    let PublisherLayerWantsRefresh {
        events,
        channel,
        channel_key,
        publisher,
        source,
    } = refresh;
    assert!(source.is_video());
    if channel.sinks.layers_pending.contains(publisher) {
        return;
    }
    let active = channel.publisher_active_rids(publisher, source);
    emit_known_publisher_layer_wants(KnownPublisherLayerWants {
        events,
        channel,
        channel_key,
        publisher,
        source,
        active,
    });
}

pub(super) fn emit_known_publisher_layer_wants(wants: KnownPublisherLayerWants<'_>) {
    let KnownPublisherLayerWants {
        events,
        channel,
        channel_key,
        publisher,
        source,
        active,
    } = wants;
    assert!(source.is_video());
    let key = PublisherMediaKey {
        publisher: publisher.clone(),
        source,
    };
    let Some(session) = channel.sessions.get(publisher) else {
        channel.tracking.layer_wants.remove(&key);
        return;
    };
    if !session.has_simulcast(source) {
        channel.tracking.layer_wants.remove(&key);
        return;
    }
    let generation = session.generation;
    if channel
        .tracking
        .layer_wants
        .get(&key)
        .is_some_and(|sent| sent.told(generation, &active))
    {
        return;
    }
    let (Ok(channel_id), Ok(user_id), Some(wire_source)) = (
        channel_key.parse(),
        publisher.user_id.parse(),
        source.wire_name(),
    ) else {
        events.record_drop();
        return;
    };
    let delivered = events.emit(Outbound::PublisherLayerWants {
        channel_id,
        publisher: crate::sfu::control::proto::SessionRef {
            user_id,
            session_id: publisher.session_id.to_string(),
            generation,
        },
        source: wire_source.to_string(),
        active_rids: active.iter().map(|rid| rid.to_string()).collect(),
    });
    if delivered {
        channel
            .tracking
            .layer_wants
            .insert(key, SentLayerWants { generation, active });
    }
}
