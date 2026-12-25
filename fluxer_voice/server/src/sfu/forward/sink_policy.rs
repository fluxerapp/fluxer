// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

impl Channel {
    pub(super) fn current_sink_wants(
        &self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
    ) -> Option<&SinkWants> {
        let wants = self.sinks.wants.get(publisher)?.get(subscriber)?;
        let publisher_handle = self.sessions.handle_for_key(publisher)?;
        let subscriber_handle = self.sessions.handle_for_key(subscriber)?;
        wants
            .handles_match(publisher_handle, subscriber_handle)
            .then_some(wants)
    }
}

pub(super) fn sink_media_epoch_of(
    sink_wants: Option<&SinkWants>,
    source: TrackSource,
) -> SinkMediaEpoch {
    if !source.is_video() {
        return SinkMediaEpoch::unfenced();
    }
    sink_wants
        .map(|wants| match source {
            TrackSource::Camera => wants.camera_media_epoch.snapshot(),
            TrackSource::ScreenVideo | TrackSource::Rtx => wants.screen_media_epoch.snapshot(),
            TrackSource::Mic | TrackSource::ScreenAudio => SinkMediaEpoch::unfenced(),
        })
        .unwrap_or_else(SinkMediaEpoch::unfenced)
}

pub(super) fn channel_sink_predecessor_is_current(
    applied: Option<AppliedChannelSinkRevision>,
    incarnation: u64,
    revision: u64,
    mode: PublisherSinkStreamMode,
) -> bool {
    match applied {
        None => revision == 1,
        Some(applied) if applied.incarnation == incarnation => {
            applied.revision.checked_add(1) == Some(revision)
        }
        Some(_) => mode == PublisherSinkStreamMode::Replacement && revision == 1,
    }
}

pub(super) fn stage_publisher_sink_connection(
    connection: StreamPublisherSinkConnection,
    publisher_generation: u64,
) -> StagedPublisherSinkConnection {
    StagedPublisherSinkConnection {
        wants: StagedSinkWants {
            sources: connection.sources,
            publisher_generation,
            subscriber_generation: connection.subscriber.generation,
            staged_stream_generation: 0,
        },
        selections: connection.selections,
    }
}
