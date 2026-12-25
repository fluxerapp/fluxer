// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;

use fluxer_voice_protocol::rtp::packet::RTX_ORIGINAL_SEQUENCE_LEN;

use crate::sfu::session::{Session, TrackSource};

use super::{EgressPayloadView, IngestMeta};

pub(super) type RtxLayerIdentity = Option<(Arc<str>, u32)>;
pub(super) type RtxMediaIdentity = (RtxLayerIdentity, u32);

pub(super) fn recovered_rtx_media_identity(
    session: &Session,
    media_source: TrackSource,
    rtx_ssrc: u32,
) -> Option<RtxMediaIdentity> {
    if session.has_simulcast(media_source) {
        let (_, rid, media_ssrc) = session.rtx_layer_for_ssrc(rtx_ssrc)?;
        assert!(!rid.is_empty());
        assert!(media_ssrc != 0);
        return Some((Some((rid, media_ssrc)), media_ssrc));
    }
    let media_ssrc = session.egress_ssrc_for(media_source)?;
    assert!(media_ssrc != 0);
    Some((None, media_ssrc))
}

pub(super) fn decapsulate_rtx(
    payload: EgressPayloadView<'_>,
) -> Option<(u16, EgressPayloadView<'_>)> {
    if payload.len() <= RTX_ORIGINAL_SEQUENCE_LEN {
        return None;
    }
    assert!(payload.len() > RTX_ORIGINAL_SEQUENCE_LEN);
    let bytes = payload.as_slice();
    let original_sequence = u16::from_be_bytes([bytes[0], bytes[1]]);
    let original_payload = payload.slice_from(RTX_ORIGINAL_SEQUENCE_LEN)?;
    assert!(!original_payload.is_empty());
    Some((original_sequence, original_payload))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum RtxMediaSource {
    Resolved(TrackSource),
    Ambiguous,
    Missing,
}

pub(super) fn resolve_rtx_media_source(session: &Session, meta: &IngestMeta) -> RtxMediaSource {
    assert!(matches!(
        session.source_for_ssrc(meta.ssrc),
        Some(TrackSource::Camera | TrackSource::ScreenVideo | TrackSource::Rtx)
    ));
    if let Some((source, _rid, _media_ssrc)) = session.rtx_layer_for_ssrc(meta.ssrc) {
        return RtxMediaSource::Resolved(source);
    }
    if let Some(source) = declared_video_source_for_ssrc(session, meta.ssrc) {
        return RtxMediaSource::Resolved(source);
    }
    match explicit_rtx_payload_type_source(session, meta.payload_type) {
        RtxMediaSource::Resolved(source) => return RtxMediaSource::Resolved(source),
        RtxMediaSource::Ambiguous => return RtxMediaSource::Ambiguous,
        RtxMediaSource::Missing => {}
    }
    match rtx_payload_type_source(session, meta.payload_type) {
        RtxMediaSource::Resolved(source) => return RtxMediaSource::Resolved(source),
        RtxMediaSource::Ambiguous => return RtxMediaSource::Ambiguous,
        RtxMediaSource::Missing => {}
    }
    match single_declared_video_source(session) {
        Some(source) => RtxMediaSource::Resolved(source),
        None if multiple_declared_video_sources(session) => RtxMediaSource::Ambiguous,
        None => RtxMediaSource::Missing,
    }
}

fn declared_video_source_for_ssrc(session: &Session, ssrc: u32) -> Option<TrackSource> {
    match session.source_for_ssrc(ssrc) {
        Some(TrackSource::Camera) => Some(TrackSource::Camera),
        Some(TrackSource::ScreenVideo) => Some(TrackSource::ScreenVideo),
        _ => None,
    }
}

fn rtx_payload_type_source(session: &Session, payload_type: u8) -> RtxMediaSource {
    if payload_type == 0 {
        return RtxMediaSource::Missing;
    }
    let mut matched = None;
    for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
        if !video_source_declared(session, source) {
            continue;
        }
        if session.payload_for(source) != Some(payload_type) {
            continue;
        }
        if matched.is_some() {
            return RtxMediaSource::Ambiguous;
        }
        matched = Some(source);
    }
    match matched {
        Some(source) => RtxMediaSource::Resolved(source),
        None => RtxMediaSource::Missing,
    }
}

fn explicit_rtx_payload_type_source(session: &Session, payload_type: u8) -> RtxMediaSource {
    if payload_type == 0 {
        return RtxMediaSource::Missing;
    }
    let mut matched = None;
    for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
        if !video_source_declared(session, source) {
            continue;
        }
        if session.rtx_payload_for(source) != Some(payload_type) {
            continue;
        }
        if matched.is_some() {
            return RtxMediaSource::Ambiguous;
        }
        matched = Some(source);
    }
    match matched {
        Some(source) => RtxMediaSource::Resolved(source),
        None => RtxMediaSource::Missing,
    }
}

fn single_declared_video_source(session: &Session) -> Option<TrackSource> {
    let camera = video_source_declared(session, TrackSource::Camera);
    let screen = video_source_declared(session, TrackSource::ScreenVideo);
    match (camera, screen) {
        (true, false) => Some(TrackSource::Camera),
        (false, true) => Some(TrackSource::ScreenVideo),
        _ => None,
    }
}

fn multiple_declared_video_sources(session: &Session) -> bool {
    video_source_declared(session, TrackSource::Camera)
        && video_source_declared(session, TrackSource::ScreenVideo)
}

fn video_source_declared(session: &Session, source: TrackSource) -> bool {
    match source {
        TrackSource::Camera => session.ssrcs.video != 0,
        TrackSource::ScreenVideo => session.ssrcs.screen_video != 0,
        _ => false,
    }
}
