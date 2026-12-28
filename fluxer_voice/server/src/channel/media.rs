// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;
use std::time::Duration;

use fluxer_voice_protocol::link::snapshot::{
    LINK_PEER_FRAME_BYTES_MAX, LINK_PEER_FRAME_OPS, LINK_PEER_FRAMES_MAX, PeerFrame,
};

use fluxer_voice_protocol::signalling::{
    VOICE_RTP_RID_BYTES_MAX, VOICE_SPEAKING_DELAY_FIELD, VOICE_VIDEO_LAYERS_PER_SOURCE_MAX,
    VOICE_VIDEO_REFUSED_FIELD, VOICE_VIDEO_SOURCE_FIELD, VOICE_VIDEO_STREAM_DECLARED_FIELDS,
    VOICE_VIDEO_STREAM_FIELDS, VOICE_VIDEO_STREAM_TYPE, VoiceCloseCode, VoiceMediaSource,
    VoiceOpcode, voice_camera_backup_rid, voice_video_fields_valid,
    voice_video_frame_without_granted_limits, voice_video_stream_fields_valid,
};
use serde_json::{Map, Value, json};
use tokio::time::Instant;

use crate::channel::api::{MediaPermissions, OwnerToken, RosterKey};
use crate::channel::fanout::PublisherFrames;
use crate::channel::qos::video_qos_fields;
use crate::channel::room::{MEDIA_MUTATION_DEADLINE, Room, TimerKind};
use crate::channel::roster::{Peer, TimerId};
use crate::limits::framerate_max;
use crate::sfu::api::{Request, STALE_SESSION_CODE};
use crate::signalling::payload::{
    SpeakingSource, speaking_flags_valid, speaking_flags_valid_for_source, speaking_has_priority,
    speaking_without_priority,
};
use crate::signalling::ready::{Ready, StreamOffer};
use crate::signalling::resume::ServerFrame;
use crate::signalling::session::reason;

pub const CAMERA_HOLD_TIMEOUT: Duration = Duration::from_millis(20_000);
const BAD_REQUEST_REASON: &str = "bad_request";
const SERVER_UNAVAILABLE_REASON: &str = "voice_server_unavailable";
const WORKER_MUTATION_FAILED_REASON: &str = "worker_mutation_failed";
const RATE_LIMITED_REASON: &str = "rate_limited";

#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
pub enum MediaRefusal {
    #[error("the media payload or source is invalid")]
    BadRequest,
    #[error("the session no longer owns its roster entry")]
    NoLongerValid,
    #[error("the room is gone")]
    Unavailable,
    #[error("the room did not answer in time")]
    Busy,
    #[error("the media plane refused the change")]
    WorkerMutationFailed,
    #[error("the node ingress budget has no room for a new screen share")]
    RateLimited,
}

impl MediaRefusal {
    pub fn close(self) -> (u16, &'static str) {
        match self {
            Self::BadRequest => (VoiceCloseCode::BadRequest.value(), BAD_REQUEST_REASON),
            Self::NoLongerValid => (VoiceCloseCode::SessionNoLongerValid.value(), ""),
            Self::Unavailable => (
                VoiceCloseCode::VoiceServerCrashed.value(),
                SERVER_UNAVAILABLE_REASON,
            ),
            Self::Busy => (VoiceCloseCode::VoiceServerCrashed.value(), ""),
            Self::WorkerMutationFailed => (
                VoiceCloseCode::VoiceServerCrashed.value(),
                WORKER_MUTATION_FAILED_REASON,
            ),
            Self::RateLimited => (VoiceCloseCode::RateLimited.value(), RATE_LIMITED_REASON),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AssignedLayer {
    pub source: VoiceMediaSource,
    pub rid: String,
    pub ssrc: u32,
    pub rtx_ssrc: u32,
    pub quality: u8,
    pub max_bitrate: u64,
    pub max_height: u32,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct MediaAssignment {
    pub base_ssrc: u32,
    pub screen_audio_ssrc: u32,
    pub layers: Vec<AssignedLayer>,
}

impl MediaAssignment {
    pub fn offers_camera_backup(&self) -> bool {
        self.layers
            .iter()
            .any(|layer| voice_camera_backup_rid(layer.source, &layer.rid))
    }

    pub fn from_ready(ready: &Ready) -> Self {
        Self {
            base_ssrc: ready.ssrc,
            screen_audio_ssrc: ready.screen_audio_ssrc,
            layers: ready
                .streams
                .iter()
                .map(|stream| AssignedLayer {
                    source: stream.source,
                    rid: stream.rid.clone(),
                    ssrc: stream.ssrc,
                    rtx_ssrc: stream.rtx_ssrc,
                    quality: stream.quality,
                    max_bitrate: stream.max_bitrate,
                    max_height: stream.max_height,
                })
                .collect(),
        }
    }

    pub(super) fn held_camera(&self, previous: Option<&SourceState>) -> Option<SourceState> {
        if self.base_ssrc == 0 {
            return None;
        }
        let streams = previous
            .map(|state| {
                state
                    .streams
                    .iter()
                    .filter_map(|stream| {
                        let layer = self.layers.iter().find(|layer| {
                            layer.source == VoiceMediaSource::Camera && layer.rid == stream.rid
                        })?;
                        Some(StreamState {
                            ssrc: layer.ssrc,
                            rid: layer.rid.clone(),
                            quality: layer.quality,
                            rtx_ssrc: if stream.rtx_ssrc == 0 {
                                0
                            } else {
                                layer.rtx_ssrc
                            },
                            active: stream.active,
                            declared: stream.declared,
                        })
                    })
                    .collect()
            })
            .unwrap_or_default();
        Some(SourceState {
            audio_ssrc: self.base_ssrc,
            streams,
        })
    }

    fn speaking_source(&self, ssrc: u32) -> Option<SpeakingSource> {
        if ssrc == self.base_ssrc {
            Some(SpeakingSource::Microphone)
        } else if ssrc == self.screen_audio_ssrc && ssrc != 0 {
            Some(SpeakingSource::Soundshare)
        } else {
            None
        }
    }

    fn layer(&self, source: VoiceMediaSource, ssrc: u32) -> Option<&AssignedLayer> {
        self.layers
            .iter()
            .find(|layer| layer.source == source && layer.ssrc == ssrc)
    }

    pub fn accepts(&self, declaration: &VideoDeclaration) -> bool {
        let source = declaration.source;
        let audio_valid = match source {
            VoiceMediaSource::Camera => declaration.audio_ssrc == self.base_ssrc,
            VoiceMediaSource::Screen => {
                declaration.audio_ssrc == 0 || declaration.audio_ssrc == self.screen_audio_ssrc
            }
        };
        let top_valid = match declaration.video_ssrc {
            0 => declaration.rtx_ssrc == 0 && declaration.streams.is_empty(),
            video => self.layer(source, video).is_some_and(|layer| {
                rtx_valid(declaration.rtx_ssrc, layer)
                    && declaration
                        .streams
                        .iter()
                        .any(|stream| stream.ssrc == video)
            }),
        };
        let assigned = self
            .layers
            .iter()
            .filter(|layer| layer.source == source)
            .count();
        let ssrcs: BTreeSet<u32> = declaration
            .streams
            .iter()
            .map(|stream| stream.ssrc)
            .collect();
        audio_valid
            && top_valid
            && declaration.streams.len() <= assigned
            && ssrcs.len() == declaration.streams.len()
            && declaration.streams.iter().all(|stream| {
                self.layer(source, stream.ssrc).is_some_and(|layer| {
                    layer.rid == stream.rid
                        && layer.quality == stream.quality
                        && rtx_valid(stream.rtx_ssrc, layer)
                })
            })
    }
}

fn rtx_valid(rtx_ssrc: u32, layer: &AssignedLayer) -> bool {
    rtx_ssrc == 0 || rtx_ssrc == layer.rtx_ssrc
}

pub fn offer_layers_valid(offers: &[StreamOffer]) -> bool {
    let unique: BTreeSet<&str> = offers.iter().map(|offer| offer.rid.as_str()).collect();
    unique.len() == offers.len()
        && offers.iter().all(|offer| {
            !offer.rid.is_empty()
                && offer.rid.len() <= VOICE_RTP_RID_BYTES_MAX
                && (1..=framerate_max(offer.source)).contains(&offer.max_framerate)
        })
        && VoiceMediaSource::ALL.iter().all(|source| {
            offers
                .iter()
                .filter(|offer| offer.source == *source)
                .count()
                <= VOICE_VIDEO_LAYERS_PER_SOURCE_MAX
        })
        && backup_offer_valid(offers)
}

fn backup_offer_valid(offers: &[StreamOffer]) -> bool {
    let backup = offers
        .iter()
        .any(|offer| voice_camera_backup_rid(VoiceMediaSource::Camera, &offer.rid));
    if !backup {
        return true;
    }
    offers.iter().any(|offer| {
        offer.source == VoiceMediaSource::Camera
            && !voice_camera_backup_rid(offer.source, &offer.rid)
    }) && offers
        .iter()
        .filter(|offer| voice_camera_backup_rid(VoiceMediaSource::Camera, &offer.rid))
        .all(|offer| offer.source == VoiceMediaSource::Camera)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SpeakingReport {
    pub ssrc: u32,
    pub speaking: u64,
}

pub fn parse_speaking(d: &Value) -> Result<SpeakingReport, MediaRefusal> {
    let object = d.as_object().ok_or(MediaRefusal::BadRequest)?;
    let delay_valid = match object.get(VOICE_SPEAKING_DELAY_FIELD) {
        None => true,
        Some(delay) => delay.is_u64() || delay.is_i64(),
    };
    let known = 2 + usize::from(object.contains_key(VOICE_SPEAKING_DELAY_FIELD));
    if object.len() != known || !delay_valid {
        return Err(MediaRefusal::BadRequest);
    }
    let ssrc = uint32(object, "ssrc").filter(|ssrc| *ssrc > 0);
    let speaking = uint32(object, "speaking").map(u64::from);
    match (ssrc, speaking) {
        (Some(ssrc), Some(speaking)) if speaking_flags_valid(speaking) => {
            Ok(SpeakingReport { ssrc, speaking })
        }
        _ => Err(MediaRefusal::BadRequest),
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StreamState {
    pub ssrc: u32,
    pub rid: String,
    pub quality: u8,
    pub rtx_ssrc: u32,
    pub active: bool,
    pub declared: DeclaredLimits,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct DeclaredLimits {
    pub max_framerate: Option<u32>,
    pub max_resolution: Option<DeclaredResolution>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct DeclaredResolution {
    pub fixed: bool,
    pub width: u32,
    pub height: u32,
}

impl DeclaredResolution {
    fn parse(value: &Value) -> Option<Self> {
        let object = value.as_object()?;
        let fixed = match object.get("type")?.as_str()? {
            "fixed" => true,
            "source" => false,
            _ => return None,
        };
        let dimension = |field| {
            object
                .get(field)?
                .as_u64()
                .and_then(|value| u32::try_from(value).ok())
        };
        Some(Self {
            fixed,
            width: dimension("width")?,
            height: dimension("height")?,
        })
    }

    fn wire(self) -> Value {
        json!({
            "type": if self.fixed { "fixed" } else { "source" },
            "width": self.width,
            "height": self.height,
        })
    }
}

impl DeclaredLimits {
    fn parse(object: &Map<String, Value>) -> Option<Self> {
        if let Some(bitrate) = object.get("max_bitrate") {
            bitrate.as_u64()?;
        }
        let max_framerate = match object.get("max_framerate") {
            None => None,
            Some(framerate) => Some(
                framerate
                    .as_u64()
                    .and_then(|value| u32::try_from(value).ok())?,
            ),
        };
        let max_resolution = match object.get("max_resolution") {
            None => None,
            Some(resolution) => Some(DeclaredResolution::parse(resolution)?),
        };
        Some(Self {
            max_framerate,
            max_resolution,
        })
    }

    fn write(self, stream: &mut Map<String, Value>) {
        if let Some(framerate) = self.max_framerate {
            stream.insert("max_framerate".to_owned(), Value::from(framerate));
        }
        if let Some(resolution) = self.max_resolution {
            stream.insert("max_resolution".to_owned(), resolution.wire());
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct VideoDeclaration {
    pub source: VoiceMediaSource,
    pub audio_ssrc: u32,
    pub video_ssrc: u32,
    pub rtx_ssrc: u32,
    pub streams: Vec<StreamState>,
}

pub fn parse_video(d: &Value, screen_main: bool) -> Result<VideoDeclaration, MediaRefusal> {
    let object = d.as_object().ok_or(MediaRefusal::BadRequest)?;
    let source = match object.get(VOICE_VIDEO_SOURCE_FIELD) {
        None => VoiceMediaSource::Camera,
        Some(value) if screen_main => value
            .as_str()
            .and_then(VoiceMediaSource::from_wire_value)
            .ok_or(MediaRefusal::BadRequest)?,
        Some(_) => return Err(MediaRefusal::BadRequest),
    };
    if !voice_video_fields_valid(
        object
            .keys()
            .map(String::as_str)
            .filter(|field| *field != VOICE_VIDEO_SOURCE_FIELD),
    ) {
        return Err(MediaRefusal::BadRequest);
    }
    let streams = object
        .get("streams")
        .and_then(Value::as_array)
        .filter(|streams| streams.len() <= VOICE_VIDEO_LAYERS_PER_SOURCE_MAX)
        .and_then(|streams| streams.iter().map(parse_stream).collect());
    match (
        uint32(object, "audio_ssrc"),
        uint32(object, "video_ssrc"),
        uint32(object, "rtx_ssrc"),
        streams,
    ) {
        (Some(audio_ssrc), Some(video_ssrc), Some(rtx_ssrc), Some(streams)) => {
            Ok(VideoDeclaration {
                source,
                audio_ssrc,
                video_ssrc,
                rtx_ssrc,
                streams,
            })
        }
        _ => Err(MediaRefusal::BadRequest),
    }
}

fn mirrored_declaration(d: &Value, room_source: VoiceMediaSource) -> Option<VideoDeclaration> {
    let source = match d.get(VOICE_VIDEO_SOURCE_FIELD) {
        None => room_source,
        Some(value) => VoiceMediaSource::from_wire_value(value.as_str()?)?,
    };
    let audio_ssrc = u32::try_from(d.get("audio_ssrc")?.as_u64()?).ok()?;
    let streams = d
        .get("streams")?
        .as_array()?
        .iter()
        .map(|stream| {
            let object = stream.as_object()?;
            let declared = !object.contains_key("max_bitrate");
            let kept: Map<String, Value> = object
                .iter()
                .filter(|(field, _)| {
                    VOICE_VIDEO_STREAM_FIELDS.contains(&field.as_str())
                        || (declared
                            && VOICE_VIDEO_STREAM_DECLARED_FIELDS.contains(&field.as_str()))
                })
                .map(|(field, value)| (field.clone(), value.clone()))
                .collect();
            parse_stream(&Value::Object(kept))
        })
        .collect::<Option<Vec<StreamState>>>()?;
    let primary = SourceState {
        audio_ssrc,
        streams: streams.clone(),
    }
    .primary()
    .map(|stream| (stream.ssrc, stream.rtx_ssrc));
    let (video_ssrc, rtx_ssrc) = primary.unwrap_or((0, 0));
    Some(VideoDeclaration {
        source,
        audio_ssrc,
        video_ssrc,
        rtx_ssrc,
        streams: if video_ssrc == 0 { Vec::new() } else { streams },
    })
}

fn parse_stream(entry: &Value) -> Option<StreamState> {
    let object = entry
        .as_object()
        .filter(|object| voice_video_stream_fields_valid(object.keys().map(String::as_str)))?;
    if object.get("type")?.as_str()? != VOICE_VIDEO_STREAM_TYPE {
        return None;
    }
    let rid = object
        .get("rid")?
        .as_str()
        .filter(|rid| !rid.is_empty() && rid.len() <= VOICE_RTP_RID_BYTES_MAX)?;
    let quality = uint32(object, "quality").filter(|quality| (1..=100).contains(quality))?;
    Some(StreamState {
        ssrc: uint32(object, "ssrc").filter(|ssrc| *ssrc > 0)?,
        rid: rid.to_owned(),
        quality: u8::try_from(quality).ok()?,
        rtx_ssrc: uint32(object, "rtx_ssrc")?,
        active: object.get("active")?.as_bool()?,
        declared: DeclaredLimits::parse(object)?,
    })
}

fn uint32(object: &Map<String, Value>, key: &str) -> Option<u32> {
    object
        .get(key)?
        .as_u64()
        .and_then(|value| u32::try_from(value).ok())
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SourceState {
    pub audio_ssrc: u32,
    pub streams: Vec<StreamState>,
}

impl SourceState {
    pub(super) fn primary(&self) -> Option<&StreamState> {
        let layers = || {
            self.streams
                .iter()
                .filter(|stream| !voice_camera_backup_rid(VoiceMediaSource::Camera, &stream.rid))
        };
        best_layer(layers().filter(|stream| stream.active)).or_else(|| best_layer(layers()))
    }

    pub(super) fn gated(&self, source: VoiceMediaSource, permissions: MediaPermissions) -> Self {
        let (audio, video) = match source {
            VoiceMediaSource::Camera => (permissions.publish_mic, permissions.publish_camera),
            VoiceMediaSource::Screen => (permissions.publish_screen, permissions.publish_screen),
        };
        Self {
            audio_ssrc: if audio { self.audio_ssrc } else { 0 },
            streams: if video {
                self.streams.clone()
            } else {
                Vec::new()
            },
        }
    }
}

fn best_layer<'a>(streams: impl Iterator<Item = &'a StreamState>) -> Option<&'a StreamState> {
    streams.fold(None, |best: Option<&StreamState>, stream| match best {
        Some(best) if best.quality >= stream.quality => Some(best),
        _ => Some(stream),
    })
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct PublishedMedia {
    pub microphone: Option<SpeakingReport>,
    pub soundshare: Option<SpeakingReport>,
    pub camera: Option<SourceState>,
    pub screen: Option<SourceState>,
}

impl PublishedMedia {
    fn speaking_mut(&mut self, source: SpeakingSource) -> &mut Option<SpeakingReport> {
        match source {
            SpeakingSource::Microphone => &mut self.microphone,
            SpeakingSource::Soundshare => &mut self.soundshare,
        }
    }

    pub(super) fn declared(&self, source: VoiceMediaSource) -> Option<&SourceState> {
        match source {
            VoiceMediaSource::Camera => self.camera.as_ref(),
            VoiceMediaSource::Screen => self.screen.as_ref(),
        }
    }

    fn declared_mut(&mut self, source: VoiceMediaSource) -> &mut Option<SourceState> {
        match source {
            VoiceMediaSource::Camera => &mut self.camera,
            VoiceMediaSource::Screen => &mut self.screen,
        }
    }
}

pub(super) fn speaking_frame(key: &RosterKey, report: SpeakingReport) -> Value {
    json!({
        "user_id": key.user_id.to_string(),
        "session_id": key.connection_id,
        "ssrc": report.ssrc,
        "speaking": report.speaking,
    })
}

pub(super) fn video_frame(key: &RosterKey, state: &SourceState) -> Value {
    let streams: Vec<Value> = state
        .streams
        .iter()
        .map(|stream| {
            let mut wire = json!({
                "type": VOICE_VIDEO_STREAM_TYPE,
                "rid": stream.rid,
                "ssrc": stream.ssrc,
                "rtx_ssrc": stream.rtx_ssrc,
                "quality": stream.quality,
                "active": stream.active,
            });
            if let Some(object) = wire.as_object_mut() {
                stream.declared.write(object);
            }
            wire
        })
        .collect();
    json!({
        "user_id": key.user_id.to_string(),
        "session_id": key.connection_id,
        "audio_ssrc": state.audio_ssrc,
        "video_ssrc": state.primary().map_or(0, |stream| stream.ssrc),
        "streams": streams,
    })
}

pub(super) fn mark_main_screen(peer: &Peer, source: VoiceMediaSource, frame: &mut Value) {
    if peer.screen_main
        && source == VoiceMediaSource::Screen
        && let Some(object) = frame.as_object_mut()
    {
        object.insert(
            VOICE_VIDEO_SOURCE_FIELD.to_owned(),
            Value::from(source.wire_value()),
        );
    }
}

pub(super) fn main_screen_frame(op: VoiceOpcode, d: &Value) -> bool {
    op == VoiceOpcode::Video
        && d.get(VOICE_VIDEO_SOURCE_FIELD).and_then(Value::as_str)
            == Some(VoiceMediaSource::Screen.wire_value())
}

impl Room {
    pub(super) fn reads_video_source(&self, key: &RosterKey) -> bool {
        self.roster.get(key).is_some_and(|peer| peer.video_source)
    }
}

pub(super) fn state_frames(
    key: &RosterKey,
    peer: &Peer,
    op: VoiceOpcode,
    qos_fields: bool,
) -> Vec<(VoiceOpcode, Value)> {
    let published = &peer.published;
    let permissions = peer.entry.grant.permissions();
    match op {
        VoiceOpcode::Speaking => published
            .microphone
            .into_iter()
            .chain(published.soundshare)
            .map(|report| (op, speaking_frame(key, report)))
            .collect(),
        VoiceOpcode::Video => VoiceMediaSource::ALL
            .iter()
            .filter_map(|&source| {
                let state = published.declared(source)?;
                let mut frame = video_frame(key, &state.gated(source, permissions));
                mark_main_screen(peer, source, &mut frame);
                if qos_fields {
                    video_qos_fields(peer, source, &mut frame);
                }
                Some((op, frame))
            })
            .collect(),
        _ => unreachable!("only speaking and video state is restored"),
    }
}

pub(super) fn silent_microphone(peer: &Peer) -> Option<SpeakingReport> {
    let ssrc = peer.media.base_ssrc;
    (ssrc != 0 && peer.entry.grant.permissions().publish_mic)
        .then_some(SpeakingReport { ssrc, speaking: 0 })
}

fn retained_speaking<'a>(key: &'a RosterKey, peer: &'a Peer) -> impl Iterator<Item = Value> + 'a {
    let published = &peer.published;
    [
        (peer.media.base_ssrc, published.microphone),
        (peer.media.screen_audio_ssrc, published.soundshare),
    ]
    .into_iter()
    .filter(|(ssrc, _)| *ssrc != 0)
    .map(move |(ssrc, retained)| {
        speaking_frame(
            key,
            retained.unwrap_or(SpeakingReport { ssrc, speaking: 0 }),
        )
    })
}

pub(super) fn rebuild_frames(key: &RosterKey, peer: &Peer) -> PublisherFrames {
    let speaking = retained_speaking(key, peer)
        .map(|d| ServerFrame::text(VoiceOpcode::Speaking, d))
        .collect();
    let video = state_frames(key, peer, VoiceOpcode::Video, true)
        .into_iter()
        .map(|(op, d)| ServerFrame::text(op, d))
        .collect();
    PublisherFrames { speaking, video }
}

pub(super) fn replay_frames(key: &RosterKey, peer: &Peer) -> Vec<(VoiceOpcode, Value)> {
    retained_speaking(key, peer)
        .map(|d| (VoiceOpcode::Speaking, d))
        .chain(state_frames(key, peer, VoiceOpcode::Video, true))
        .collect()
}

pub(super) fn peer_frames(key: &RosterKey, peer: &Peer) -> Vec<PeerFrame> {
    let (linked, dropped) = link_frames(replay_frames(key, peer));
    let reported = peer
        .link_frames_dropped
        .swap(!dropped.is_empty(), std::sync::atomic::Ordering::Relaxed);
    for (op, bytes) in dropped {
        if reported {
            tracing::debug!(
                event = "voice_span_peer_frame_dropped",
                user_id = key.user_id,
                op,
                bytes,
                "a peer state frame outside the link bounds was not sent to the span"
            );
        } else {
            tracing::warn!(
                event = "voice_span_peer_frame_dropped",
                user_id = key.user_id,
                op,
                bytes,
                "a peer state frame outside the link bounds was not sent to the span"
            );
        }
    }
    linked
}

fn link_frames(frames: Vec<(VoiceOpcode, Value)>) -> (Vec<PeerFrame>, Vec<(u8, usize)>) {
    let mut linked = Vec::with_capacity(frames.len().min(LINK_PEER_FRAMES_MAX));
    let mut dropped = Vec::new();
    for (op, d) in frames {
        let d = d.to_string();
        if linked.len() == LINK_PEER_FRAMES_MAX
            || d.len() > LINK_PEER_FRAME_BYTES_MAX
            || !LINK_PEER_FRAME_OPS.contains(&op.value())
        {
            dropped.push((op.value(), d.len()));
            continue;
        }
        linked.push(PeerFrame { op: op.value(), d });
    }
    (linked, dropped)
}

pub(super) fn strip_qos_fields(frame: &mut Value) {
    if let Some(stripped) = voice_video_frame_without_granted_limits(frame) {
        *frame = stripped;
    }
}

fn new_screen_publish(peer: &Peer, published: &PublishedMedia) -> Option<u64> {
    let permissions = peer.entry.grant.permissions();
    screen_activation_bps(
        &peer.media,
        (&peer.published, permissions),
        (published, permissions),
    )
}

fn screen_activation_bps(
    media: &MediaAssignment,
    before: (&PublishedMedia, MediaPermissions),
    after: (&PublishedMedia, MediaPermissions),
) -> Option<u64> {
    let screen = |(published, permissions): (&PublishedMedia, MediaPermissions)| {
        published
            .declared(VoiceMediaSource::Screen)
            .map(|state| state.gated(VoiceMediaSource::Screen, permissions))
            .unwrap_or_default()
    };
    if screen(before).primary().is_some() {
        return None;
    }
    let next = screen(after);
    next.primary()?;
    Some(
        next.streams
            .iter()
            .filter_map(|stream| media.layer(VoiceMediaSource::Screen, stream.ssrc))
            .map(|layer| layer.max_bitrate)
            .fold(0, u64::saturating_add),
    )
}

impl Room {
    pub(super) async fn speaking(
        &mut self,
        key: &RosterKey,
        owner: OwnerToken,
        report: SpeakingReport,
    ) -> Result<(), MediaRefusal> {
        if !self.owns(key, owner) {
            return Err(MediaRefusal::NoLongerValid);
        }
        let peer = self.roster.get(key).expect("an owned peer is present");
        let permissions = peer.entry.grant.permissions();
        let Some(source) = peer.media.speaking_source(report.ssrc) else {
            return Ok(());
        };
        let permitted = match source {
            SpeakingSource::Microphone => permissions.publish_mic,
            SpeakingSource::Soundshare => peer.entry.grant.soundshare(),
        };
        if !speaking_flags_valid_for_source(report.speaking, source) || !permitted {
            return Ok(());
        }
        let report = if speaking_has_priority(report.speaking) && !peer.entry.grant.priority_speaker
        {
            tracing::debug!(
                event = "voice_channel_ungranted_priority_dropped",
                room = self.id.0.as_str(),
                "voice channel cleared a priority bit the peer is not granted"
            );
            SpeakingReport {
                ssrc: report.ssrc,
                speaking: speaking_without_priority(report.speaking),
            }
        } else {
            report
        };
        if source == SpeakingSource::Microphone
            && let Err(code) = self.set_media_speaking(key, report).await
            && let Some(refusal) = self.media_refused("speaking", &code)
        {
            return Err(refusal);
        }
        self.publish_speaking(key, source, report);
        Ok(())
    }

    fn media_refused(&self, operation: &'static str, code: &str) -> Option<MediaRefusal> {
        if code == STALE_SESSION_CODE {
            tracing::info!(
                event = "voice_channel_media_generation_superseded",
                room = self.id.0.as_str(),
                operation,
                "voice channel media state change referred to a session generation the media plane no longer has"
            );
            return None;
        }
        tracing::warn!(
            event = "voice_channel_media_state_change_failed",
            room = self.id.0.as_str(),
            operation,
            code,
            "voice channel media state change refused by media"
        );
        Some(MediaRefusal::WorkerMutationFailed)
    }

    async fn set_media_speaking(
        &self,
        key: &RosterKey,
        report: SpeakingReport,
    ) -> Result<(), String> {
        let peer = self.roster.get(key).expect("a speaking peer is present");
        let request = Request::SetSpeaking {
            channel_id: self.channel_id,
            user_id: key.user_id,
            session_id: key.connection_id.clone(),
            ssrc: report.ssrc,
            active: report.speaking != 0,
            priority: speaking_has_priority(report.speaking),
            generation: peer.entry.generation,
        };
        self.media(request, MEDIA_MUTATION_DEADLINE).await
    }

    fn publish_speaking(
        &mut self,
        key: &RosterKey,
        source: SpeakingSource,
        report: SpeakingReport,
    ) {
        let peer = self
            .roster
            .get_mut(key)
            .expect("a speaking peer is present");
        *peer.published.speaking_mut(source) = (report.speaking != 0).then_some(report);
        self.broadcast(
            Some(key),
            VoiceOpcode::Speaking,
            speaking_frame(key, report),
        );
        self.stage_speaking(key, report);
        self.span_published(key);
    }

    pub(super) async fn video(
        &mut self,
        key: &RosterKey,
        owner: OwnerToken,
        mut declaration: VideoDeclaration,
    ) -> Result<(), MediaRefusal> {
        if !self.owns(key, owner) {
            return Err(MediaRefusal::NoLongerValid);
        }
        if self.id.is_stream() {
            declaration.source = VoiceMediaSource::Screen;
        }
        let peer = self.roster.get(key).expect("an owned peer is present");
        if !peer.media.accepts(&declaration) {
            return Err(MediaRefusal::BadRequest);
        }
        let source = declaration.source;
        let mut published = peer.published.clone();
        *published.declared_mut(source) = Some(SourceState {
            audio_ssrc: declaration.audio_ssrc,
            streams: declaration.streams,
        });
        if self.stage_hides(key) {
            self.stage_keep(key, source, published);
            return Ok(());
        }
        if source == VoiceMediaSource::Screen
            && self.qos_denied(key, VoiceMediaSource::Screen)
            && published
                .declared(VoiceMediaSource::Screen)
                .and_then(SourceState::primary)
                .is_some()
        {
            self.refuse_screen(key, reason::QOS_LIMIT).await;
            return Ok(());
        }
        if source == VoiceMediaSource::Screen
            && let Some(granted_bps) = new_screen_publish(peer, &published)
            && !self.screen_admitted(key, granted_bps)
        {
            self.refuse_screen(key, reason::INGRESS_FULL).await;
            return Ok(());
        }
        let request = self.declare_ssrcs_request(key, &published);
        if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
            return self.media_refused("video", &code).map_or(Ok(()), Err);
        }
        let peer = self
            .roster
            .get_mut(key)
            .expect("a publishing peer is present");
        peer.published = published;
        let hold = if source == VoiceMediaSource::Camera {
            peer.camera_hold.take()
        } else {
            None
        };
        self.timers.cancel(hold);
        self.qos_published(key, source);
        self.publish_video(key, source);
        Ok(())
    }

    pub(super) async fn keep_published(&mut self, key: &RosterKey, previous: PublishedMedia) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let camera = peer.media.held_camera(previous.camera.as_ref());
        let held_video = camera
            .as_ref()
            .is_some_and(|state| !state.streams.is_empty());
        let silent = silent_microphone(peer);
        peer.published.camera = camera;
        let published = peer.published.clone();
        if held_video {
            let request = self.declare_ssrcs_request(key, &published);
            if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
                self.media_refused("hold_camera", &code);
            }
            let timer = self.timers.arm(
                Instant::now() + CAMERA_HOLD_TIMEOUT,
                TimerKind::CameraHold(key.clone()),
            );
            if let Some(peer) = self.roster.get_mut(key) {
                peer.camera_hold = Some(timer);
            }
        }
        if published.camera.is_some() {
            self.qos_published(key, VoiceMediaSource::Camera);
            self.publish_video(key, VoiceMediaSource::Camera);
        }
        if previous.screen.is_some() {
            self.publish_video(key, VoiceMediaSource::Screen);
        }
        if let Some(report) = silent {
            self.publish_speaking(key, SpeakingSource::Microphone, report);
        }
    }

    pub(super) async fn adopt_published(&mut self, key: &RosterKey, frames: &[PeerFrame]) {
        let Some(peer) = self.roster.get(key) else {
            return;
        };
        let mut published = peer.published.clone();
        let mut speaking = None;
        for frame in frames {
            let Ok(d) = serde_json::from_str::<Value>(&frame.d) else {
                continue;
            };
            if frame.op == VoiceOpcode::Speaking.value() {
                let Ok(report) =
                    parse_speaking(&json!({"ssrc": d["ssrc"], "speaking": d["speaking"]}))
                else {
                    continue;
                };
                let Some(source) = peer.media.speaking_source(report.ssrc) else {
                    continue;
                };
                *published.speaking_mut(source) = (report.speaking != 0).then_some(report);
                if source == SpeakingSource::Microphone && report.speaking != 0 {
                    speaking = Some(report);
                }
            } else if frame.op == VoiceOpcode::Video.value()
                && let Some(declaration) = mirrored_declaration(&d, self.video_source())
                && peer.media.accepts(&declaration)
            {
                *published.declared_mut(declaration.source) = Some(SourceState {
                    audio_ssrc: declaration.audio_ssrc,
                    streams: declaration.streams,
                });
            }
        }
        let declared: Vec<VoiceMediaSource> = VoiceMediaSource::ALL
            .iter()
            .copied()
            .filter(|source| published.declared(*source).is_some())
            .collect();
        if !declared.is_empty() {
            let request = self.declare_ssrcs_request(key, &published);
            if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
                self.media_refused("adopt_video", &code);
            }
        }
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        peer.published = published;
        for source in declared {
            self.qos_published(key, source);
        }
        if let Some(report) = speaking
            && let Err(code) = self.set_media_speaking(key, report).await
        {
            self.media_refused("adopt_speaking", &code);
        }
    }

    pub(super) async fn camera_hold_expired(&mut self, key: &RosterKey, timer: TimerId) {
        let Some(peer) = self
            .roster
            .get_mut(key)
            .filter(|peer| peer.camera_hold == Some(timer))
        else {
            return;
        };
        peer.camera_hold = None;
        let mut published = peer.published.clone();
        published.camera = Some(SourceState {
            audio_ssrc: peer.media.base_ssrc,
            streams: Vec::new(),
        });
        let request = self.declare_ssrcs_request(key, &published);
        if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
            self.media_refused("camera_hold_expired", &code);
        }
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        peer.published = published;
        self.qos_published(key, VoiceMediaSource::Camera);
        self.publish_video(key, VoiceMediaSource::Camera);
    }

    pub(super) fn publish_video(&mut self, key: &RosterKey, source: VoiceMediaSource) {
        let peer = self.roster.get(key).expect("a publishing peer is present");
        let permissions = peer.entry.grant.permissions();
        let gated = peer
            .published
            .declared(source)
            .cloned()
            .unwrap_or_default()
            .gated(source, permissions);
        if source == VoiceMediaSource::Camera {
            self.camera_backup_reported(key, Instant::now());
        }
        let mut frame = video_frame(key, &gated);
        if let Some(peer) = self.roster.get(key) {
            mark_main_screen(peer, source, &mut frame);
            video_qos_fields(peer, source, &mut frame);
        }
        self.broadcast(Some(key), VoiceOpcode::Video, frame);
        self.sink.refresh(key);
        self.span_published(key);
    }

    fn declare_ssrcs_request(&self, key: &RosterKey, published: &PublishedMedia) -> Request {
        let peer = self.roster.get(key).expect("a declaring peer is present");
        let permissions = peer.entry.grant.permissions();
        let gate = |source| {
            published
                .declared(source)
                .map(|state| state.gated(source, permissions))
                .unwrap_or_default()
        };
        let camera = gate(VoiceMediaSource::Camera);
        let screen = gate(VoiceMediaSource::Screen);
        let camera_primary = camera.primary();
        let active_rids: BTreeSet<String> = camera
            .streams
            .iter()
            .chain(&screen.streams)
            .filter(|stream| stream.active)
            .map(|stream| stream.rid.clone())
            .collect();
        Request::DeclareSsrcs {
            channel_id: self.channel_id,
            user_id: key.user_id,
            session_id: key.connection_id.clone(),
            audio: camera.audio_ssrc,
            video: camera_primary.map_or(0, |stream| stream.ssrc),
            rtx: camera_primary.map_or(0, |stream| stream.rtx_ssrc),
            screen_audio: screen.audio_ssrc,
            screen_video: screen.primary().map_or(0, |stream| stream.ssrc),
            generation: peer.entry.generation,
            active_rids: active_rids.into_iter().collect(),
        }
    }

    pub(super) async fn drop_priority(&mut self, key: &RosterKey) {
        let Some(report) = self
            .roster
            .get(key)
            .and_then(|peer| peer.published.microphone)
            .filter(|report| speaking_has_priority(report.speaking))
        else {
            return;
        };
        let plain = SpeakingReport {
            ssrc: report.ssrc,
            speaking: speaking_without_priority(report.speaking),
        };
        if let Err(code) = self.set_media_speaking(key, plain).await {
            self.media_refused("drop_priority", &code);
        }
        self.publish_speaking(key, SpeakingSource::Microphone, plain);
    }

    pub(super) fn video_source(&self) -> VoiceMediaSource {
        if self.id.is_stream() {
            VoiceMediaSource::Screen
        } else {
            VoiceMediaSource::Camera
        }
    }

    async fn refuse_screen(&mut self, key: &RosterKey, refusal: &str) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        *peer.published.declared_mut(VoiceMediaSource::Screen) = None;
        let soundshare = peer.published.soundshare;
        let peer = self.roster.get(key).expect("a refused peer is present");
        let request = self.declare_ssrcs_request(key, &peer.published);
        if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
            self.media_refused("screen_refused", &code);
        }
        if let Some(report) = soundshare {
            self.publish_speaking(
                key,
                SpeakingSource::Soundshare,
                SpeakingReport {
                    ssrc: report.ssrc,
                    speaking: 0,
                },
            );
        }
        self.publish_video(key, VoiceMediaSource::Screen);
        if let Some(peer) = self.roster.get(key)
            && peer.screen_main
        {
            let mut frame = video_frame(key, &SourceState::default());
            mark_main_screen(peer, VoiceMediaSource::Screen, &mut frame);
            frame[VOICE_VIDEO_REFUSED_FIELD] = Value::from(refusal);
            self.deliver_to(key, VoiceOpcode::Video, frame);
            tracing::info!(
                event = "voice_channel_main_screen_refused",
                room = self.id.0.as_str(),
                refusal,
                "voice channel cleared a screen share on a voice connection"
            );
            return;
        }
        self.close_into_grace(key, VoiceCloseCode::Disconnected, refusal);
    }

    pub(super) async fn regate(
        &mut self,
        key: &RosterKey,
        previous: MediaPermissions,
        permissions: MediaPermissions,
    ) {
        for (source, revoked) in [
            (
                SpeakingSource::Microphone,
                previous.publish_mic && !permissions.publish_mic,
            ),
            (
                SpeakingSource::Soundshare,
                previous.publish_screen && !permissions.publish_screen,
            ),
        ] {
            let retained = self.roster.get(key).and_then(|peer| match source {
                SpeakingSource::Microphone => peer.published.microphone,
                SpeakingSource::Soundshare => peer.published.soundshare,
            });
            let Some(report) = retained.filter(|_| revoked) else {
                continue;
            };
            let silent = SpeakingReport {
                ssrc: report.ssrc,
                speaking: 0,
            };
            if source == SpeakingSource::Microphone
                && let Err(code) = self.set_media_speaking(key, silent).await
            {
                self.media_refused("regate_speaking", &code);
            }
            self.publish_speaking(key, source, silent);
        }
        if let Some(peer) = self.roster.get(key)
            && let Some(granted_bps) = screen_activation_bps(
                &peer.media,
                (&peer.published, previous),
                (&peer.published, permissions),
            )
            && !self.screen_admitted(key, granted_bps)
        {
            self.refuse_screen(key, reason::INGRESS_FULL).await;
        }
        for source in VoiceMediaSource::ALL.iter().copied() {
            let Some(peer) = self.roster.get(key) else {
                return;
            };
            let Some(declared) = peer.published.declared(source).cloned() else {
                continue;
            };
            if declared.gated(source, previous) == declared.gated(source, permissions) {
                continue;
            }
            let request = self.declare_ssrcs_request(key, &peer.published);
            if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
                self.media_refused("regate_video", &code);
            }
            self.publish_video(key, source);
        }
    }
}
