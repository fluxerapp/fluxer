// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::time::Duration;

use fluxer_voice_protocol::link::room::LINK_ROOM_WANTS_MAX;
use fluxer_voice_protocol::link::snapshot::{LinkWant, PeerSnapshot, SinkWants as LinkSinkWants};
use fluxer_voice_protocol::signalling::{
    VOICE_SINK_WANTS_MAX_FPS_FIELD, VOICE_SINK_WANTS_MAX_FPS_MAX, VoiceMediaSource, VoiceOpcode,
    voice_camera_backup_rid,
};
use serde_json::{Map, Value, json};
use sha2::{Digest, Sha256};
use tokio::time::Instant;

use crate::channel::api::{OwnerToken, RosterKey};
use crate::channel::media::MediaRefusal;
use crate::channel::room::{MEDIA_MUTATION_DEADLINE, Room, TimerKind};
use crate::channel::roster::{Peer, TimerId};
use crate::limits::ScreenAdmission;
use crate::migrate::link_media::layer_quality;
use crate::migrate::mesh::merge_want;
use crate::sfu::api::{Outbound, Request, STALE_SESSION_CODE};
use crate::sfu::control::proto::{
    CompactChannelSinkConnection, CompactChannelSinkPayload, CompactChannelSinkPublisher,
    ControlDecodeError, PublisherSinkConnectionOperation, PublisherSinkStreamPhase,
    SINK_CONNECTIONS_PER_APPEND_MAX, SessionRef, SinkWantSource,
    canonical_compact_channel_sink_payload,
};
use crate::sfu::forward::remote_publisher::REMOTE_PUBLISHER_GENERATION;
use crate::sfu::pixel_count::PixelCount;
use crate::sfu::qos::{ContentionAction, QosClass};
use crate::sfu::session::TrackSource;

pub const SINK_WANTS_SSRCS_MAX: usize = 256;
pub const SINK_BACKPRESSURE_RETRY: Duration = Duration::from_millis(25);
pub const SINK_BACKPRESSURE_WAIT: Duration = Duration::from_millis(30_000);
const SSRC_KEY_BYTES_MAX: usize = 10;
const QUALITY_MAX: u64 = 100;
const REFERENCE_ASPECT_WIDTH: u64 = 16;
const REFERENCE_ASPECT_HEIGHT: u64 = 9;
const GLOBAL_KEY: &str = "any";
const PIXEL_COUNTS_KEY: &str = "pixelCounts";
const BACKPRESSURE: &str = "channel_sink_backpressure";
const REVISION_GAP: &str = "channel_sink_revision_gap";
const REVISION_CONFLICT: &str = "channel_sink_revision_conflict";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SsrcWant {
    pub ssrc: u32,
    pub quality: u8,
    pub pixel_count: PixelCount,
    pub max_fps: Option<u16>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SinkWantsUpdate {
    pub wants: Vec<SsrcWant>,
}

pub fn parse(d: &Value) -> Result<SinkWantsUpdate, MediaRefusal> {
    let object = d.as_object().ok_or(MediaRefusal::BadRequest)?;
    let global = object.get(GLOBAL_KEY).map(quality).transpose()?;
    let pixel_counts = match object.get(PIXEL_COUNTS_KEY) {
        Some(value) => parse_pixel_counts(value)?,
        None => BTreeMap::new(),
    };
    let max_fps = match object.get(VOICE_SINK_WANTS_MAX_FPS_FIELD) {
        Some(value) => parse_max_fps(value)?,
        None => BTreeMap::new(),
    };
    let mut explicit = BTreeMap::new();
    for (key, value) in object {
        if key == GLOBAL_KEY || key == PIXEL_COUNTS_KEY || key == VOICE_SINK_WANTS_MAX_FPS_FIELD {
            continue;
        }
        if explicit.insert(ssrc_key(key)?, quality(value)?).is_some() {
            return Err(MediaRefusal::BadRequest);
        }
    }
    let named: BTreeSet<u32> = explicit
        .keys()
        .chain(pixel_counts.keys())
        .copied()
        .collect();
    if named.len() > SINK_WANTS_SSRCS_MAX {
        return Err(MediaRefusal::BadRequest);
    }
    let wants = named
        .into_iter()
        .filter_map(|ssrc| {
            let quality = explicit.get(&ssrc).copied().or(global)?;
            Some(SsrcWant {
                ssrc,
                quality,
                pixel_count: pixel_counts.get(&ssrc).copied().unwrap_or_default(),
                max_fps: max_fps.get(&ssrc).copied(),
            })
        })
        .collect();
    Ok(SinkWantsUpdate { wants })
}

fn quality(value: &Value) -> Result<u8, MediaRefusal> {
    value
        .as_u64()
        .filter(|quality| *quality <= QUALITY_MAX)
        .and_then(|quality| u8::try_from(quality).ok())
        .ok_or(MediaRefusal::BadRequest)
}

fn ssrc_key(key: &str) -> Result<u32, MediaRefusal> {
    if key.is_empty() || key.len() > SSRC_KEY_BYTES_MAX || !key.bytes().all(|b| b.is_ascii_digit())
    {
        return Err(MediaRefusal::BadRequest);
    }
    key.parse::<u64>()
        .ok()
        .and_then(|ssrc| u32::try_from(ssrc).ok())
        .filter(|ssrc| *ssrc > 0)
        .ok_or(MediaRefusal::BadRequest)
}

fn pixel_count(value: &Value) -> Option<PixelCount> {
    if let Some(integer) = value.as_u64() {
        let float = integer as f64;
        return (float as u64 == integer)
            .then_some(float)
            .and_then(PixelCount::new);
    }
    if value.is_i64() {
        return None;
    }
    value.as_f64().and_then(PixelCount::new)
}

fn parse_pixel_counts(value: &Value) -> Result<BTreeMap<u32, PixelCount>, MediaRefusal> {
    let object = value.as_object().ok_or(MediaRefusal::BadRequest)?;
    let mut counts = BTreeMap::new();
    for (key, value) in object {
        let count = pixel_count(value).ok_or(MediaRefusal::BadRequest)?;
        if counts.insert(ssrc_key(key)?, count).is_some() {
            return Err(MediaRefusal::BadRequest);
        }
    }
    Ok(counts)
}

fn parse_max_fps(value: &Value) -> Result<BTreeMap<u32, u16>, MediaRefusal> {
    let object = value.as_object().ok_or(MediaRefusal::BadRequest)?;
    if object.len() > SINK_WANTS_SSRCS_MAX {
        return Err(MediaRefusal::BadRequest);
    }
    let mut max_fps = BTreeMap::new();
    for (key, value) in object {
        let fps = value
            .as_u64()
            .filter(|fps| (1..=u64::from(VOICE_SINK_WANTS_MAX_FPS_MAX)).contains(fps))
            .and_then(|fps| u16::try_from(fps).ok())
            .ok_or(MediaRefusal::BadRequest)?;
        if max_fps.insert(ssrc_key(key)?, fps).is_some() {
            return Err(MediaRefusal::BadRequest);
        }
    }
    Ok(max_fps)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct Layer {
    pub(super) rid: String,
    pub(super) pixel_count: PixelCount,
    pub(super) quality: u8,
    pub(super) max_fps: Option<u16>,
}

impl Layer {
    fn paused(&self, source: SinkSource) -> bool {
        source.video().is_some() && self.quality == 0
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum SinkSource {
    Camera,
    Screen,
    ScreenAudio,
}

impl SinkSource {
    fn of_video(source: VoiceMediaSource) -> Self {
        match source {
            VoiceMediaSource::Camera => Self::Camera,
            VoiceMediaSource::Screen => Self::Screen,
        }
    }

    fn video(self) -> Option<VoiceMediaSource> {
        match self {
            Self::Camera => Some(VoiceMediaSource::Camera),
            Self::Screen => Some(VoiceMediaSource::Screen),
            Self::ScreenAudio => None,
        }
    }

    fn declared_as(self) -> VoiceMediaSource {
        match self {
            Self::Camera => VoiceMediaSource::Camera,
            Self::Screen | Self::ScreenAudio => VoiceMediaSource::Screen,
        }
    }

    fn wire_value(self) -> &'static str {
        let track = match self {
            Self::Camera => TrackSource::Camera,
            Self::Screen => TrackSource::ScreenVideo,
            Self::ScreenAudio => TrackSource::ScreenAudio,
        };
        track.wire_name().expect("a sink source has a wire name")
    }
}

pub(super) type Selection = BTreeMap<RosterKey, BTreeMap<SinkSource, Layer>>;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(super) struct PublisherQos {
    pub(super) layer_caps: BTreeMap<(RosterKey, VoiceMediaSource), u8>,
}

impl PublisherQos {
    fn cap(&self, key: &RosterKey, source: VoiceMediaSource) -> Option<u8> {
        self.layer_caps.get(&(key.clone(), source)).copied()
    }

    fn forget(&mut self, key: &RosterKey) {
        self.layer_caps.retain(|(publisher, _), _| publisher != key);
    }
}

#[derive(Debug)]
pub(super) struct SinkWants {
    pub(super) qos: PublisherQos,
    pub(super) incarnation: u64,
    pub(super) revision: u64,
    pub(super) selections: BTreeMap<RosterKey, Selection>,
    watchers: BTreeMap<RosterKey, BTreeSet<RosterKey>>,
    pub(super) dirty: BTreeSet<RosterKey>,
    pub(super) retry: Option<TimerId>,
    backpressure_since: Option<Instant>,
}

impl Default for SinkWants {
    fn default() -> Self {
        Self {
            qos: PublisherQos::default(),
            incarnation: new_incarnation(),
            revision: 0,
            selections: BTreeMap::new(),
            watchers: BTreeMap::new(),
            dirty: BTreeSet::new(),
            retry: None,
            backpressure_since: None,
        }
    }
}

fn new_incarnation() -> u64 {
    let mut bytes = [0u8; 8];
    crate::entropy::fill(&mut bytes).expect("the operating system provides randomness");
    u64::from_be_bytes(bytes) | 1
}

impl SinkWants {
    pub(super) fn refresh(&mut self, publisher: &RosterKey) {
        self.dirty.insert(publisher.clone());
    }

    fn select(&mut self, subscriber: &RosterKey, selection: Selection) -> bool {
        let previous = self.selections.remove(subscriber).unwrap_or_default();
        let publishers: BTreeSet<&RosterKey> = previous.keys().chain(selection.keys()).collect();
        let audience_changed = publishers.iter().any(|publisher| {
            camera_quality(previous.get(*publisher)) != camera_quality(selection.get(*publisher))
                || watches_screen(previous.get(*publisher))
                    != watches_screen(selection.get(*publisher))
        });
        for publisher in publishers {
            if previous.get(publisher) == selection.get(publisher) {
                continue;
            }
            self.dirty.insert(publisher.clone());
            let watchers = self.watchers.entry(publisher.clone()).or_default();
            if selection.contains_key(publisher) {
                watchers.insert(subscriber.clone());
            } else {
                watchers.remove(subscriber);
                if watchers.is_empty() {
                    self.watchers.remove(publisher);
                }
            }
        }
        if !selection.is_empty() {
            self.selections.insert(subscriber.clone(), selection);
        }
        audience_changed
    }

    pub(super) fn has_watchers(&self, publisher: &RosterKey) -> bool {
        self.watchers.contains_key(publisher)
    }

    pub(super) fn forget_subscriber(&mut self, key: &RosterKey) -> bool {
        let selection = self.selections.remove(key).unwrap_or_default();
        let audience_changed = selection
            .values()
            .any(|layers| watches_camera(Some(layers)) || watches_screen(Some(layers)));
        for publisher in selection.into_keys() {
            if let Some(watchers) = self.watchers.get_mut(&publisher) {
                watchers.remove(key);
                if watchers.is_empty() {
                    self.watchers.remove(&publisher);
                }
            }
            self.dirty.insert(publisher);
        }
        audience_changed
    }

    pub(super) fn remove_peer(&mut self, key: &RosterKey) -> bool {
        self.qos.forget(key);
        let audience_changed = self.forget_subscriber(key);
        for subscriber in self.watchers.remove(key).unwrap_or_default() {
            if let Some(selection) = self.selections.get_mut(&subscriber) {
                selection.remove(key);
                if selection.is_empty() {
                    self.selections.remove(&subscriber);
                }
            }
        }
        self.dirty.remove(key);
        audience_changed
    }

    pub(super) fn watches_any_video(&self, subscriber: &RosterKey) -> bool {
        self.selections.get(subscriber).is_some_and(|selection| {
            selection
                .values()
                .any(|layers| watches_camera(Some(layers)) || watches_screen(Some(layers)))
        })
    }

    pub(super) fn camera_wants<'a>(
        &'a self,
        publisher: &'a RosterKey,
    ) -> impl Iterator<Item = (&'a RosterKey, u8)> + 'a {
        self.watched(publisher).filter_map(|(subscriber, layers)| {
            layers
                .get(&SinkSource::Camera)
                .map(|layer| (subscriber, layer.quality))
        })
    }

    pub(super) fn screen_watchers<'a>(
        &'a self,
        publisher: &'a RosterKey,
    ) -> impl Iterator<Item = &'a RosterKey> + 'a {
        self.watched(publisher)
            .filter(|(_, layers)| watches_screen(Some(layers)))
            .map(|(subscriber, _)| subscriber)
    }

    fn watched(
        &self,
        publisher: &RosterKey,
    ) -> impl Iterator<Item = (&RosterKey, &BTreeMap<SinkSource, Layer>)> {
        self.watchers
            .get(publisher)
            .into_iter()
            .flatten()
            .filter_map(move |subscriber| {
                let layers = self.selections.get(subscriber)?.get(publisher)?;
                Some((subscriber, layers))
            })
    }

    pub(super) fn direct_max_fps(
        &self,
        subscriber: &RosterKey,
        publisher: &RosterKey,
        source: VoiceMediaSource,
    ) -> Option<u16> {
        self.selections
            .get(subscriber)?
            .get(publisher)?
            .get(&SinkSource::of_video(source))?
            .max_fps
    }

    pub(super) fn refresh_watched_by(&mut self, subscriber: &RosterKey) {
        if let Some(selection) = self.selections.get(subscriber) {
            self.dirty.extend(selection.keys().cloned());
        }
    }

    pub(super) fn clear(&mut self) {
        self.selections.clear();
        self.watchers.clear();
        self.dirty.clear();
        self.retry = None;
        self.backpressure_since = None;
    }
}

fn watches_screen(layers: Option<&BTreeMap<SinkSource, Layer>>) -> bool {
    layers.is_some_and(|layers| layers.contains_key(&SinkSource::Screen))
}

fn watches_camera(layers: Option<&BTreeMap<SinkSource, Layer>>) -> bool {
    camera_quality(layers).is_some()
}

fn camera_quality(layers: Option<&BTreeMap<SinkSource, Layer>>) -> Option<u8> {
    layers?.get(&SinkSource::Camera).map(|layer| layer.quality)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct SinkConnection {
    pub(super) subscriber: SessionRef,
    pub(super) sources: Vec<SinkWantSource>,
}

pub(super) fn transaction(
    channel_id: u64,
    incarnation: u64,
    revision: u64,
    publisher: &SessionRef,
    connections: &[SinkConnection],
) -> Result<Vec<Request>, ControlDecodeError> {
    let request = |phase, sequence, connection_count, payload_hash, compact, publisher_bytes| {
        Request::StreamPublisherSinkWants {
            channel_id,
            incarnation,
            revision,
            phase,
            publisher: publisher.clone(),
            sequence,
            connection_count,
            payload_hash,
            compact,
            publisher_bytes,
            differential: false,
        }
    };
    let mut requests = vec![request(
        PublisherSinkStreamPhase::Start,
        0,
        0,
        [0; 32],
        None,
        Vec::new(),
    )];
    let mut hash = [0u8; 32];
    let mut count = 0u64;
    let mut sequence = 0u32;
    for chunk in connections.chunks(SINK_CONNECTIONS_PER_APPEND_MAX) {
        let compact = compact_chunk(publisher, chunk);
        let bytes = canonical_compact_channel_sink_payload(&compact)?;
        let mut hasher = Sha256::new();
        hasher.update(hash);
        hasher.update(sequence.to_be_bytes());
        hasher.update(&bytes);
        hash = hasher.finalize().into();
        count += chunk.len() as u64;
        requests.push(request(
            PublisherSinkStreamPhase::Append,
            sequence,
            count,
            hash,
            Some(compact),
            bytes,
        ));
        sequence += 1;
    }
    requests.push(request(
        PublisherSinkStreamPhase::Commit,
        sequence,
        count,
        hash,
        None,
        Vec::new(),
    ));
    Ok(requests)
}

fn compact_chunk(publisher: &SessionRef, chunk: &[SinkConnection]) -> CompactChannelSinkPayload {
    let mut sessions = Vec::with_capacity(chunk.len() + 1);
    sessions.push(publisher.clone());
    let mut profiles: Vec<Vec<SinkWantSource>> = Vec::new();
    let mut connections = Vec::with_capacity(chunk.len());
    for connection in chunk {
        let profile_index = match profiles
            .iter()
            .position(|profile| *profile == connection.sources)
        {
            Some(index) => index,
            None => {
                profiles.push(connection.sources.clone());
                profiles.len() - 1
            }
        };
        connections.push(CompactChannelSinkConnection {
            subscriber_index: u32::try_from(sessions.len()).expect("a chunk index fits in u32"),
            profile_index: u32::try_from(profile_index).expect("a chunk index fits in u32"),
            operation: PublisherSinkConnectionOperation::Replace,
        });
        sessions.push(connection.subscriber.clone());
    }
    CompactChannelSinkPayload {
        sessions,
        profiles,
        publishers: vec![CompactChannelSinkPublisher {
            publisher_index: 0,
            connections,
        }],
    }
}

fn session_ref(key: &RosterKey, peer: &Peer) -> SessionRef {
    SessionRef {
        user_id: key.user_id,
        session_id: key.connection_id.clone(),
        generation: peer.entry.generation,
    }
}

fn layer_pixel_count(max_height: u32, quality: u8) -> u64 {
    let height = u64::from(max_height) * u64::from(quality);
    height * height * REFERENCE_ASPECT_WIDTH / (REFERENCE_ASPECT_HEIGHT * QUALITY_MAX * QUALITY_MAX)
}

fn rendered_quality(peer: &Peer, source: SinkSource, layer: &Layer) -> u8 {
    let Some(video) = source.video() else {
        return layer.quality;
    };
    let wanted = layer.pixel_count.value();
    if wanted == 0.0 {
        return layer.quality;
    }
    let mut layers: Vec<(u64, u8)> = peer
        .media
        .layers
        .iter()
        .filter(|assigned| {
            assigned.source == video && !voice_camera_backup_rid(video, &assigned.rid)
        })
        .map(|assigned| {
            (
                layer_pixel_count(assigned.max_height, assigned.quality),
                assigned.quality,
            )
        })
        .collect();
    layers.sort_unstable();
    layers
        .iter()
        .find(|(pixels, _)| *pixels as f64 >= wanted)
        .or(layers.last())
        .map_or(layer.quality, |(_, quality)| layer.quality.min(*quality))
}

fn primary_ssrc(peer: &Peer, source: VoiceMediaSource) -> u32 {
    let permissions = peer.entry.grant.permissions();
    peer.published
        .declared(source)
        .map(|state| state.gated(source, permissions))
        .and_then(|state| state.primary().map(|stream| stream.ssrc))
        .unwrap_or(0)
}

fn sink_ssrc(peer: &Peer, source: SinkSource) -> u32 {
    match source.video() {
        Some(video) => primary_ssrc(peer, video),
        None => {
            let declared = source.declared_as();
            peer.published
                .declared(declared)
                .map(|state| {
                    state
                        .gated(declared, peer.entry.grant.permissions())
                        .audio_ssrc
                })
                .unwrap_or(0)
        }
    }
}

#[derive(Clone, Copy)]
enum SinkPublisher<'a> {
    Local(&'a Peer),
    Remote(&'a PeerSnapshot),
}

impl SinkPublisher<'_> {
    fn session_ref(self, room: &Room, key: &RosterKey) -> SessionRef {
        match self {
            Self::Local(peer) => session_ref(key, peer),
            Self::Remote(_) => SessionRef {
                user_id: key.user_id,
                session_id: key.connection_id.clone(),
                generation: room
                    .arriving_publisher_generation(key)
                    .unwrap_or(REMOTE_PUBLISHER_GENERATION),
            },
        }
    }

    fn ssrc(self, source: SinkSource) -> u32 {
        match self {
            Self::Local(peer) => sink_ssrc(peer, source),
            Self::Remote(snapshot) => remote_sink_ssrc(snapshot, source),
        }
    }

    fn rendered_quality(self, source: SinkSource, layer: &Layer) -> u8 {
        match self {
            Self::Local(peer) => rendered_quality(peer, source, layer),
            Self::Remote(_) => layer.quality,
        }
    }

    fn video_layers(self, video: VoiceMediaSource) -> Vec<(u32, u8)> {
        match self {
            Self::Local(peer) => {
                let Some(state) = peer.published.declared(video) else {
                    return Vec::new();
                };
                state
                    .gated(video, peer.entry.grant.permissions())
                    .streams
                    .iter()
                    .filter(|stream| stream.active && stream.ssrc != 0)
                    .map(|stream| (stream.ssrc, stream.quality))
                    .collect()
            }
            Self::Remote(snapshot) => remote_video_layers(snapshot, video)
                .filter(|(layer, _)| layer.active && layer.ssrc != 0)
                .map(|(layer, quality)| (layer.ssrc, quality))
                .collect(),
        }
    }
}

const fn remote_grants_source(
    grants: &fluxer_voice_protocol::link::snapshot::PeerGrants,
    source: VoiceMediaSource,
) -> bool {
    match source {
        VoiceMediaSource::Camera => grants.video,
        VoiceMediaSource::Screen => grants.stream,
    }
}

fn remote_video_layers(
    snapshot: &PeerSnapshot,
    video: VoiceMediaSource,
) -> impl Iterator<Item = (&fluxer_voice_protocol::link::snapshot::VideoAssignment, u8)> {
    let granted = remote_grants_source(&snapshot.grants, video);
    let layers: Vec<_> = snapshot
        .assignment
        .video
        .iter()
        .filter(move |layer| granted && layer.source == video)
        .collect();
    let count = layers.len();
    layers
        .into_iter()
        .enumerate()
        .map(move |(index, layer)| (layer, layer_quality(&layer.rid, index, count)))
}

fn remote_sink_ssrc(snapshot: &PeerSnapshot, source: SinkSource) -> u32 {
    match source.video() {
        Some(video) => remote_video_layers(snapshot, video)
            .filter(|(layer, _)| !voice_camera_backup_rid(video, &layer.rid))
            .filter(|(layer, _)| layer.ssrc != 0)
            .max_by_key(|(layer, quality)| (layer.active, *quality))
            .map_or(0, |(layer, _)| layer.ssrc),
        None if snapshot.grants.stream => snapshot.assignment.screen_audio_ssrc,
        None => 0,
    }
}

enum Flushed {
    Applied,
    Backpressure,
    Resync,
    Stale,
    Failed,
}

impl Room {
    pub(super) fn update_sink_wants(
        &mut self,
        key: &RosterKey,
        owner: OwnerToken,
        update: SinkWantsUpdate,
    ) -> Result<(), MediaRefusal> {
        if !self.owns(key, owner) {
            return Err(MediaRefusal::NoLongerValid);
        }
        let mut sources: BTreeMap<u32, (&RosterKey, SinkSource, &str)> = BTreeMap::new();
        for (publisher, peer) in self.roster.after(None) {
            for source in VoiceMediaSource::ALL.iter().copied() {
                let Some(state) = peer.published.declared(source) else {
                    continue;
                };
                for stream in &state.streams {
                    sources.insert(
                        stream.ssrc,
                        (publisher, SinkSource::of_video(source), stream.rid.as_str()),
                    );
                }
                if source == VoiceMediaSource::Screen && state.audio_ssrc != 0 {
                    sources.insert(state.audio_ssrc, (publisher, SinkSource::ScreenAudio, ""));
                }
            }
        }
        for (publisher, snapshot) in self.remote_publishers() {
            for layer in &snapshot.assignment.video {
                if layer.ssrc != 0 {
                    sources.insert(
                        layer.ssrc,
                        (
                            publisher,
                            SinkSource::of_video(layer.source),
                            layer.rid.as_str(),
                        ),
                    );
                }
            }
            if snapshot.assignment.screen_audio_ssrc != 0 {
                sources.insert(
                    snapshot.assignment.screen_audio_ssrc,
                    (publisher, SinkSource::ScreenAudio, ""),
                );
            }
        }
        let mut selection = Selection::new();
        let reads_source = self.id.is_stream() || self.reads_video_source(key);
        for want in update.wants {
            let Some((publisher, source, rid)) = sources.get(&want.ssrc).copied() else {
                continue;
            };
            if publisher == key || (!reads_source && source != SinkSource::Camera) {
                continue;
            }
            let video = source.video().is_some();
            let pixel_count = if video {
                want.pixel_count
            } else {
                PixelCount::default()
            };
            selection.entry(publisher.clone()).or_default().insert(
                source,
                Layer {
                    rid: rid.to_owned(),
                    pixel_count,
                    quality: want.quality,
                    max_fps: want.max_fps.filter(|_| video),
                },
            );
        }
        if self.sink.select(key, selection) {
            self.codec_inputs_changed(Instant::now());
        }
        Ok(())
    }

    pub(super) fn wanted_ssrc(
        &self,
        subscriber: &RosterKey,
        publisher: &RosterKey,
        source: VoiceMediaSource,
    ) -> Option<u32> {
        let rid = &self
            .sink
            .selections
            .get(subscriber)?
            .get(publisher)?
            .get(&SinkSource::of_video(source))?
            .rid;
        if let Some(peer) = self.roster.get(publisher) {
            return peer
                .published
                .declared(source)?
                .streams
                .iter()
                .find(|stream| stream.rid == *rid)
                .map(|stream| stream.ssrc);
        }
        self.remote_publishers()
            .find(|(key, _)| *key == publisher)?
            .1
            .assignment
            .video
            .iter()
            .find(|layer| layer.source == source && layer.rid == *rid && layer.ssrc != 0)
            .map(|layer| layer.ssrc)
    }

    fn remote_publishers(&self) -> impl Iterator<Item = (&RosterKey, &PeerSnapshot)> {
        self.span
            .iter()
            .flat_map(|span| {
                span.remotes
                    .iter()
                    .filter(move |(_, remote)| remote.snapshot.owner != *span.local)
                    .map(|(key, remote)| (key, &remote.snapshot))
            })
            .chain(self.mode.remote_snapshots())
    }

    fn arriving_publisher_generation(&self, key: &RosterKey) -> Option<u64> {
        if let Some(reservation) = self.reservations.get(key) {
            return (reservation.arriving && !reservation.media_lost)
                .then_some(reservation.generation);
        }
        if let Some(pending) = self
            .pending
            .as_ref()
            .filter(|pending| pending.entry.key == *key)
        {
            return (pending.arrival.is_some() && !pending.media_lost)
                .then_some(pending.entry.generation);
        }
        self.arriving
            .get(key)
            .map(|arriving| arriving.peer.entry.generation)
    }

    fn sink_publisher(&self, key: &RosterKey) -> Option<SinkPublisher<'_>> {
        if let Some(peer) = self.roster.get(key) {
            return Some(SinkPublisher::Local(peer));
        }
        if let Some(snapshot) = self.mode.remote_snapshot(key) {
            return Some(SinkPublisher::Remote(snapshot));
        }
        let span = self.span.as_ref()?;
        span.remotes
            .get(key)
            .filter(|remote| remote.snapshot.owner != *span.local)
            .map(|remote| SinkPublisher::Remote(&remote.snapshot))
    }

    pub(super) fn mig_sink_wants(&self, subscribers: &BTreeSet<&str>) -> Vec<LinkSinkWants> {
        let mut exported = Vec::new();
        for (subscriber, selection) in &self.sink.selections {
            if !subscribers.contains(subscriber.connection_id.as_str()) {
                continue;
            }
            let class = self
                .roster
                .get(subscriber)
                .and_then(|peer| peer.qos.as_ref())
                .map(|qos| QosClass::clamped(qos.policy().fields.class).get());
            let mut wants: BTreeMap<u32, LinkWant> = BTreeMap::new();
            for (publisher, layers) in selection {
                if publisher == subscriber {
                    continue;
                }
                let Some(source_publisher) = self.sink_publisher(publisher) else {
                    continue;
                };
                for (source, layer) in layers {
                    let Some(video) = source.video() else {
                        continue;
                    };
                    if layer.paused(*source) {
                        continue;
                    }
                    let streams = source_publisher.video_layers(video);
                    let lowest = streams.iter().map(|(_, quality)| *quality).min();
                    let pixels = layer.pixel_count.value();
                    for (ssrc, quality) in streams.iter().copied().filter(|(_, quality)| {
                        *quality <= layer.quality || Some(*quality) == lowest
                    }) {
                        let want = LinkWant {
                            ssrc,
                            max_pixels: (pixels > 0.0).then(|| pixels.ceil() as u64),
                            quality: quality.min(100),
                            focus: layer.quality >= 100,
                            class,
                        };
                        wants
                            .entry(ssrc)
                            .and_modify(|merged| merge_want(merged, &want))
                            .or_insert(want);
                    }
                }
            }
            if !wants.is_empty() {
                exported.push(LinkSinkWants {
                    subscriber: subscriber.connection_id.clone(),
                    wants: wants.into_values().take(LINK_ROOM_WANTS_MAX).collect(),
                });
            }
        }
        exported
    }

    fn sink_connections(
        &self,
        publisher: &RosterKey,
        source_publisher: SinkPublisher<'_>,
    ) -> Vec<SinkConnection> {
        if self.direct_mesh_room() {
            return Vec::new();
        }
        self.sink
            .watched(publisher)
            .filter(|(subscriber, _)| !self.media_reserved(subscriber))
            .filter_map(|(subscriber, layers)| {
                let subscriber_peer = self
                    .roster
                    .get(subscriber)
                    .filter(|peer| !peer.media_withdrawn)?;
                let sources: Vec<SinkWantSource> = layers
                    .iter()
                    .filter(|(source, _)| source_publisher.ssrc(**source) != 0)
                    .map(|(source, layer)| SinkWantSource {
                        source: source.wire_value().to_owned(),
                        any: i32::from(!layer.paused(*source)),
                        quality: u32::from(source_publisher.rendered_quality(*source, layer)),
                        rid: layer.rid.clone(),
                        pixel_count: layer.pixel_count,
                        max_fps: layer.max_fps,
                    })
                    .collect();
                (!sources.is_empty()).then(|| SinkConnection {
                    subscriber: session_ref(subscriber, subscriber_peer),
                    sources,
                })
            })
            .collect()
    }

    fn watched_maxima(
        &self,
        publisher: &RosterKey,
        peer: &Peer,
    ) -> BTreeMap<VoiceMediaSource, (u8, PixelCount)> {
        let mut maxima: BTreeMap<VoiceMediaSource, (u8, PixelCount)> = BTreeMap::new();
        for (_, layers) in self.sink.watched(publisher) {
            for (sink_source, layer) in layers {
                let Some(source) = sink_source.video() else {
                    continue;
                };
                if layer.paused(*sink_source) {
                    continue;
                }
                let quality = rendered_quality(peer, *sink_source, layer);
                let entry = maxima.entry(source).or_insert((quality, layer.pixel_count));
                entry.0 = entry.0.max(quality);
                if layer.pixel_count.value() > entry.1.value() {
                    entry.1 = layer.pixel_count;
                }
            }
        }
        maxima
    }

    fn qos_capped_quality(
        &self,
        publisher: &RosterKey,
        source: VoiceMediaSource,
        quality: u8,
    ) -> u8 {
        let Some(cap) = self.sink.qos.cap(publisher, source) else {
            return quality;
        };
        if cap < quality {
            self.deps
                .qos
                .contention()
                .record(ContentionAction::PublisherLayerWants, true);
        }
        quality.min(cap)
    }

    fn publisher_sink_payload(&self, publisher: &RosterKey, peer: &Peer) -> Value {
        let maxima = self.watched_maxima(publisher, peer);
        let mut payload = Map::new();
        payload.insert(GLOBAL_KEY.to_owned(), json!(0));
        let mut pixel_counts = Map::new();
        for (source, (quality, pixel_count)) in maxima {
            let ssrc = primary_ssrc(peer, source);
            if ssrc == 0 {
                continue;
            }
            let quality = self.qos_capped_quality(publisher, source, quality);
            payload.insert(ssrc.to_string(), json!(quality));
            if pixel_count.value() != 0.0 {
                pixel_counts.insert(ssrc.to_string(), json!(pixel_count.value()));
            }
        }
        if !pixel_counts.is_empty() {
            payload.insert(PIXEL_COUNTS_KEY.to_owned(), Value::Object(pixel_counts));
        }
        Value::Object(payload)
    }

    pub(super) fn publisher_layer_wants(
        &mut self,
        key: &RosterKey,
        generation: u64,
        source: VoiceMediaSource,
        layers_active: bool,
    ) {
        let Some(peer) = self
            .roster
            .get(key)
            .filter(|peer| peer.entry.generation == generation)
        else {
            return;
        };
        let ssrc = primary_ssrc(peer, source);
        if ssrc == 0 {
            return;
        }
        let quality = if layers_active { QUALITY_MAX } else { 0 };
        let mut payload = Map::new();
        payload.insert(GLOBAL_KEY.to_owned(), json!(1));
        let mode = self.qos_mode(key);
        let merged: Vec<(u32, u8)> = self
            .watched_maxima(key, peer)
            .into_iter()
            .filter(|(other, _)| *other != source)
            .map(|(other, (other_quality, _))| {
                (
                    primary_ssrc(peer, other),
                    self.qos_capped_quality(key, other, other_quality),
                )
            })
            .filter(|(other_ssrc, _)| *other_ssrc != 0)
            .collect();
        let own = u8::try_from(quality).expect("a layer want quality fits u8");
        let own = if layers_active {
            self.qos_capped_quality(key, source, own)
        } else {
            own
        };
        if !merged.is_empty() {
            self.deps
                .qos
                .contention()
                .record_in(ContentionAction::PublisherLayerWants, mode);
        }
        if mode.orders_contention() {
            for (other_ssrc, other_quality) in merged {
                payload.insert(other_ssrc.to_string(), json!(other_quality));
            }
            payload.insert(ssrc.to_string(), json!(own));
        } else {
            payload.insert(ssrc.to_string(), json!(quality));
        }
        self.deliver_to(key, VoiceOpcode::MediaSinkWants, Value::Object(payload));
    }

    pub(super) fn set_publisher_layer_cap(
        &mut self,
        key: &RosterKey,
        source: VoiceMediaSource,
        quality: Option<u8>,
    ) {
        let slot = (key.clone(), source);
        let changed = match quality {
            Some(quality) => self.sink.qos.layer_caps.insert(slot, quality) != Some(quality),
            None => self.sink.qos.layer_caps.remove(&slot).is_some(),
        };
        if changed {
            self.sink.refresh(key);
        }
    }

    pub(super) fn screen_admitted(&self, key: &RosterKey, granted_bps: u64) -> bool {
        let class = self
            .roster
            .get(key)
            .and_then(|peer| peer.qos.as_ref())
            .map_or(QosClass::STANDARD, |qos| {
                QosClass::clamped(qos.policy().fields.class)
            });
        let request = ScreenAdmission {
            id: self.qos_screen_id(key),
            class,
            granted_bps,
            floor_bps: self.qos_screen_floor_bps(key),
        };
        self.deps
            .ingress
            .admit_screen_qos(&request, crate::clock::now())
    }

    fn media_reserved(&self, key: &RosterKey) -> bool {
        self.reservations.contains_key(key)
            || self
                .pending
                .as_ref()
                .is_some_and(|pending| pending.entry.key == *key)
    }

    pub(super) async fn flush_sink_wants(&mut self) {
        if self.sink.retry.is_some() || !self.media_open {
            return;
        }
        let mut resynced = false;
        while let Some(publisher) = self.sink.dirty.pop_first() {
            let payload = match self.sink_publisher(&publisher) {
                Some(SinkPublisher::Local(peer)) => {
                    Some(self.publisher_sink_payload(&publisher, peer))
                }
                Some(SinkPublisher::Remote(_)) => None,
                None => continue,
            };
            match self.send_sink_wants(&publisher).await {
                Flushed::Applied => {
                    self.sink.backpressure_since = None;
                    if let Some(payload) = payload {
                        self.deliver_to(&publisher, VoiceOpcode::MediaSinkWants, payload);
                    }
                }
                Flushed::Stale => {}
                Flushed::Resync if !resynced => {
                    resynced = true;
                    self.sink.incarnation = new_incarnation();
                    self.sink.revision = 0;
                    self.sink.dirty.insert(publisher);
                }
                Flushed::Resync => {
                    tracing::warn!(
                        event = "voice_channel_sink_wants_resync_failed",
                        room = self.id.0.as_str(),
                        "voice channel sink wants stayed out of revision after a resync"
                    );
                    self.sink.dirty.insert(publisher);
                    self.sink_retry_later();
                    return;
                }
                Flushed::Failed | Flushed::Backpressure => {
                    self.sink.dirty.insert(publisher);
                    self.sink_retry_later();
                    return;
                }
            }
        }
        self.sink.backpressure_since = None;
    }

    fn sink_retry_later(&mut self) {
        let now = Instant::now();
        let since = *self.sink.backpressure_since.get_or_insert(now);
        if now.duration_since(since) >= SINK_BACKPRESSURE_WAIT {
            tracing::error!(
                event = "voice_channel_sink_backpressure_timeout",
                room = self.id.0.as_str(),
                publishers = self.sink.dirty.len(),
                "voice channel sink wants stayed backpressured"
            );
            self.sink.dirty.clear();
            self.sink.backpressure_since = None;
            return;
        }
        self.sink.retry = Some(
            self.timers
                .arm(now + SINK_BACKPRESSURE_RETRY, TimerKind::SinkRetry),
        );
    }

    pub(super) fn sink_retry_due(&mut self, timer: TimerId) {
        if self.sink.retry == Some(timer) {
            self.sink.retry = None;
        }
    }

    async fn send_sink_wants(&mut self, publisher: &RosterKey) -> Flushed {
        let source_publisher = self
            .sink_publisher(publisher)
            .expect("a flushed publisher is present");
        let connections = self.sink_connections(publisher, source_publisher);
        let revision = self.sink.revision + 1;
        let requests = match transaction(
            self.channel_id,
            self.sink.incarnation,
            revision,
            &source_publisher.session_ref(self, publisher),
            &connections,
        ) {
            Ok(requests) => requests,
            Err(error) => {
                tracing::error!(
                    event = "voice_channel_sink_wants_unencodable",
                    room = self.id.0.as_str(),
                    error = ?error,
                    "voice channel sink wants could not be encoded"
                );
                return Flushed::Failed;
            }
        };
        let abort = abort_request(&requests[0]);
        for (index, request) in requests.into_iter().enumerate() {
            let outcome = self
                .deps
                .media
                .call(request, Instant::now() + MEDIA_MUTATION_DEADLINE)
                .await;
            let code = match outcome {
                Ok(Outbound::Error { code }) => code,
                Ok(_) => continue,
                Err(error) => error.to_string(),
            };
            if index > 0 {
                let _ = self
                    .deps
                    .media
                    .call(abort.clone(), Instant::now() + MEDIA_MUTATION_DEADLINE)
                    .await;
            }
            return match code.as_str() {
                BACKPRESSURE => Flushed::Backpressure,
                REVISION_GAP | REVISION_CONFLICT => Flushed::Resync,
                STALE_SESSION_CODE => Flushed::Stale,
                _ => {
                    tracing::warn!(
                        event = "voice_channel_sink_wants_refused",
                        room = self.id.0.as_str(),
                        code = code.as_str(),
                        "voice channel sink wants refused by media"
                    );
                    Flushed::Failed
                }
            };
        }
        self.sink.revision = revision;
        Flushed::Applied
    }
}

fn abort_request(start: &Request) -> Request {
    let mut abort = start.clone();
    if let Request::StreamPublisherSinkWants { phase, .. } = &mut abort {
        *phase = PublisherSinkStreamPhase::Abort;
    }
    abort
}
