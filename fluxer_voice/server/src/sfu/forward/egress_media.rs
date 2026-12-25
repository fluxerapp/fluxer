// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use fluxer_voice_protocol::rtp::red::audio_red_inner_payload_type;

pub(super) fn publisher_egress_params(
    publisher: &Session,
    source: TrackSource,
    rid: Option<&str>,
) -> Option<PublisherEgressParams> {
    let egress_ssrc = publisher.egress_ssrc_for(source)?;
    let payload_type = publisher.payload_for_rid(source, rid)?;
    let codec = publisher.codec_for_rid(source, rid)?;
    let opus_payload_type = source.is_audio().then_some(payload_type);
    Some(PublisherEgressParams {
        egress_ssrc,
        codec,
        opus_payload_type,
        previous_codec: false,
    })
}

fn subscriber_egress_payload_type(
    subscriber: &Session,
    source: TrackSource,
    publisher_codec: MediaCodec,
) -> Option<u8> {
    subscriber.subscriber_payload_type(source, publisher_codec)
}

pub(super) fn subscriber_egress_media<'a>(
    request: SubscriberEgressRequest<'a, '_>,
) -> Option<SubscriberEgressMedia<'a>> {
    let SubscriberEgressRequest {
        subscriber,
        source,
        publisher_codec,
        payload,
        red_primary_offset,
        strip_red,
    } = request;
    let payload_type = subscriber_egress_payload_type(subscriber, source, publisher_codec)?;
    let Some(primary_offset) = red_primary_offset else {
        return Some(SubscriberEgressMedia {
            payload_type,
            payload,
        });
    };
    audio_red_egress_media(
        payload_type,
        audio_red_inner_payload_type(payload.as_slice())?,
        payload,
        primary_offset,
        strip_red,
    )
}

pub(super) fn build_egress_packet<'a>(
    request: EgressPacketRequest<'a, '_>,
) -> Option<RoutedEgressPacket<'a>> {
    let EgressPacketRequest {
        downlink,
        continuity,
        ceiling,
        publisher,
        publisher_epoch,
        sink_media_epoch,
        subscriber,
        subscriber_handle,
        media_key,
        source,
        admission,
        meta,
        keyframe_start,
        recovery_only,
        payload,
        params,
        subscriber_payload_type,
        now,
    } = request;
    assert!(!keyframe_start || meta.keyframe);
    if !publisher.can_publish(source) {
        return None;
    }
    let subscriber_quic = subscriber.quic.as_ref()?;
    if !subscriber.is_connected() || !subscriber.can_receive() {
        return None;
    }
    if continuity.moving()
        && source.is_video()
        && !continuity.admits_move(super::move_handoff::MoveStep {
            key: media_key,
            meta,
            subscriber: &subscriber.key,
            egress_ssrc: params.egress_ssrc,
            layer: publisher
                .layer_rid_for_ssrc(meta.ssrc)
                .and_then(|(layer_source, rid)| publisher.layer_by_rid(layer_source, &rid))
                .map_or(0, |layer| layer.quality),
        })
    {
        return None;
    }
    if admission.is_some()
        && keyframe_start
        && let Some(state) = continuity.get_mut(&media_key)
    {
        state.resume_at(meta);
    }
    if let MediaCodec::Video(codec) = params.codec
        && !params.previous_codec
        && let Some(state) = continuity.get_mut(&media_key)
        && state.thins(meta, codec, payload.as_slice())
    {
        return None;
    }
    let (egress_ssrc, sequence, timestamp) =
        Channel::rewrite_egress_identity(EgressIdentityRewrite {
            continuity,
            media_key,
            egress_ssrc: params.egress_ssrc,
            meta,
        })?;
    let rtx_ssrc = if egress_ssrc == params.egress_ssrc {
        publisher.egress_rtx_ssrc_for(source).unwrap_or(0)
    } else {
        0
    };
    let downlink = downlink_entry_mut(downlink, subscriber_handle, ceiling, now);
    if meta.keyframe && source == TrackSource::Camera {
        downlink.note_camera_keyframe(egress_ssrc, payload.as_slice().len(), now);
    }
    let transport_cc = downlink.transport_cc_for_egress(meta.keyframe, now);
    let pacing = downlink.pacing(now);
    Some(RoutedEgressPacket {
        subscriber_quic,
        packet: EgressPacket {
            subscriber: subscriber.key.clone(),
            subscriber_generation: subscriber.generation,
            publisher: publisher.key.clone(),
            publisher_epoch: publisher_epoch.clone(),
            sink_media_epoch: sink_media_epoch.clone(),
            source,
            egress_ssrc,
            rtx_ssrc,
            payload_type: subscriber_payload_type,
            sequence,
            timestamp,
            marker: meta.marker,
            csrcs: meta.csrcs,
            keyframe: meta.keyframe,
            keyframe_start,
            recovery_only,
            admission,
            pacing_bps: pacing.pacing_bps,
            window_bps: pacing.window_bps,
            keyframe_bps: pacing.keyframe_bps,
            header_extension: meta.header_extension,
            transport_cc,
            payload: payload.to_owned_payload(),
        },
    })
}

pub(super) fn downlink_entry_mut(
    downlink: &mut BTreeMap<SessionHandle, DownlinkEstimate>,
    subscriber: SessionHandle,
    ceiling: u32,
    now: Instant,
) -> &mut DownlinkEstimate {
    match downlink.entry(subscriber) {
        std::collections::btree_map::Entry::Occupied(entry) => entry.into_mut(),
        std::collections::btree_map::Entry::Vacant(entry) => {
            let estimate = DownlinkEstimate::new(ceiling, now);
            entry.insert(estimate)
        }
    }
}
