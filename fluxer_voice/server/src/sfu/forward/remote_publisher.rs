// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use crate::migrate::link_egress::{LinkSubscriptionClass, shed_floor};
use crate::migrate::mesh::{MeshRouter, Origin, merge_want};
use crate::migrate::moves::PATH_CLOSE_AFTER_CUT;
use crate::sfu::egress_budget::{GuardedVideo, ReportedVideo, quality_ceiling};
use crate::sfu::qos::QosClass;
use crate::sfu::session::SessionPermissions;
use fluxer_voice_protocol::codec::contract::{CodecAdvertisement, validate_codec_advertisements};
use fluxer_voice_protocol::link::snapshot::LinkWant;
use fluxer_voice_protocol::media_contract::{
    AUDIO_PAYLOAD_TYPE, KEYFRAME_STREAM_LEN_MAX, KEYFRAME_STREAM_PACKET_LEN_MAX,
    VOICE_KEYFRAME_STREAM_PACKETS_MAX, VOICE_OPUS_PRIORITY,
};
use fluxer_voice_protocol::quic::framing::varint_len;
use fluxer_voice_protocol::rtp::packet::RtpFrame;
use fluxer_voice_protocol::rtp::red::audio_red_inner_payload_type;
use fluxer_voice_protocol::rtp::rtp_header_encode::build_rtp_header_bytes_with_csrcs_and_extensions;
use tokio::sync::mpsc;

pub const LINK_OPUS_PAYLOAD_TYPE: u8 = AUDIO_PAYLOAD_TYPE;
pub const LINK_EGRESS_QUEUE: usize = 4_096;
pub const LINK_EVENT_QUEUE: usize = 1_024;
pub const LINK_SUBSCRIBER_USER: &str = "link";
pub const REMOTE_PUBLISHER_GENERATION: u64 = 1;

const LINK_VIDEO_PAYLOAD_TYPE_BASE: u8 = 98;

pub const fn link_video_payload_type(codec: VideoRtpCodec) -> u8 {
    LINK_VIDEO_PAYLOAD_TYPE_BASE + 2 * codec.index() as u8
}

pub const fn link_video_rtx_payload_type(codec: VideoRtpCodec) -> u8 {
    link_video_payload_type(codec) + 1
}

pub fn link_subscriber(node: &str) -> SessionKey {
    SessionKey::new(LINK_SUBSCRIBER_USER, node)
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LinkEgress {
    Media {
        ssrc: u32,
        sequence: u16,
        packet: Bytes,
        sheddable: bool,
    },
    Keyframe {
        ssrc: u32,
        group_id: u32,
        packets: Vec<Bytes>,
    },
    Recovered {
        ssrc: u32,
        sequence: u16,
        packet: Bytes,
    },
    Alternate {
        rtx: bool,
        packet: Bytes,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LinkEvent {
    Speaking {
        conn: String,
        ssrc: u32,
        flags: u8,
        class: u8,
    },
    Installed {
        conn: String,
    },
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct RemoteCodecs {
    pub camera: Option<VideoRtpCodec>,
    pub screen: Option<VideoRtpCodec>,
    pub backup: Option<VideoRtpCodec>,
}

#[derive(Debug, Clone)]
pub struct RemotePublisher {
    pub key: SessionKey,
    pub node: Arc<str>,
    pub audio_ssrc: u32,
    pub screen_audio_ssrc: u32,
    pub layers: Vec<(TrackSource, VideoLayerAssignment)>,
    pub permissions: SessionPermissions,
    pub codecs: RemoteCodecs,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RemoteRefusal {
    NotSpanned,
    Local,
    Codecs,
    Ssrc(u32),
    Capacity,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum KeyframeInsert {
    Stored,
    Duplicate,
    Overflow,
    Dropped,
}

#[derive(Debug)]
struct PendingKeyframe {
    group_id: u32,
    packets: Vec<Bytes>,
    body_bytes: usize,
    dropped: bool,
}

impl PendingKeyframe {
    fn new(group_id: u32) -> Self {
        Self {
            group_id,
            packets: Vec::new(),
            body_bytes: keyframe_body_header_len(group_id),
            dropped: false,
        }
    }

    fn drop_frame(&mut self) {
        self.packets = Vec::new();
        self.body_bytes = keyframe_body_header_len(self.group_id);
        self.dropped = true;
    }

    fn insert(&mut self, sequence: u16, packet: Bytes) -> KeyframeInsert {
        if self.dropped {
            return KeyframeInsert::Dropped;
        }
        let at = match self.packets.first().map(|first| packet_sequence(first)) {
            None => 0,
            Some(first) => {
                let offset = |candidate: u16| candidate.wrapping_sub(first).wrapping_add(0x8000);
                let at = self
                    .packets
                    .partition_point(|stored| offset(packet_sequence(stored)) < offset(sequence));
                if self
                    .packets
                    .get(at)
                    .is_some_and(|stored| packet_sequence(stored) == sequence)
                {
                    return KeyframeInsert::Duplicate;
                }
                at
            }
        };
        let framed = varint_len(packet.len() as u64) + packet.len();
        let body_bytes = self.body_bytes + framed;
        if packet.len() > KEYFRAME_STREAM_PACKET_LEN_MAX
            || self.packets.len() >= VOICE_KEYFRAME_STREAM_PACKETS_MAX
            || body_bytes > KEYFRAME_STREAM_LEN_MAX
        {
            self.drop_frame();
            return KeyframeInsert::Overflow;
        }
        self.packets.insert(at, packet);
        self.body_bytes = body_bytes;
        assert!(self.packets.len() <= VOICE_KEYFRAME_STREAM_PACKETS_MAX);
        assert!(self.body_bytes <= KEYFRAME_STREAM_LEN_MAX);
        KeyframeInsert::Stored
    }
}

fn keyframe_body_header_len(group_id: u32) -> usize {
    1 + 4 + varint_len(u64::from(group_id))
}

fn packet_sequence(packet: &[u8]) -> u16 {
    u16::from_be_bytes([packet[2], packet[3]])
}

pub(crate) struct ChannelRemote {
    local: Arc<str>,
    events: mpsc::Sender<LinkEvent>,
    targets: BTreeMap<Arc<str>, mpsc::Sender<LinkEgress>>,
    publishers: HashMap<SessionKey, Arc<str>>,
    retired: HashMap<SessionKey, (Arc<str>, Instant)>,
    installed: HashMap<SessionKey, (RemotePublisher, QuicHandle)>,
    shadowed: HashMap<SessionKey, (RemotePublisher, QuicHandle)>,
    retained: HashSet<SessionKey>,
    direct_video: HashMap<SessionKey, HashSet<u32>>,
    held: HashSet<SessionKey>,
    router: MeshRouter,
    forward: Option<HashSet<Arc<str>>>,
    mic_starts: HashMap<Arc<str>, tokio::sync::oneshot::Sender<()>>,
    keyframes: HashMap<u32, PendingKeyframe>,
    dropped: u64,
    keyframes_dropped: u64,
}

impl ChannelRemote {
    fn new(local: Arc<str>, events: mpsc::Sender<LinkEvent>) -> Self {
        Self {
            local,
            events,
            targets: BTreeMap::new(),
            publishers: HashMap::new(),
            retired: HashMap::new(),
            installed: HashMap::new(),
            shadowed: HashMap::new(),
            retained: HashSet::new(),
            direct_video: HashMap::new(),
            held: HashSet::new(),
            router: MeshRouter::new(),
            forward: None,
            mic_starts: HashMap::new(),
            keyframes: HashMap::new(),
            dropped: 0,
            keyframes_dropped: 0,
        }
    }

    pub(crate) fn is_remote(&self, publisher: &SessionKey) -> bool {
        self.publishers.contains_key(publisher)
    }

    fn forwards(&self, conn: &str) -> Option<bool> {
        self.forward.as_ref().map(|set| set.contains(conn))
    }

    fn speaking(&self, session: &Session, class: QosClass) {
        let conn = session.key.session_id.as_ref();
        let ssrc = session.base_ssrc;
        let mut flags = 0u8;
        if session.speaking_active {
            flags |= crate::migrate::speakers::SPEAKING_VOICE;
            if session.speaking_priority {
                flags |= crate::migrate::speakers::SPEAKING_PRIORITY;
            }
        }
        let event = LinkEvent::Speaking {
            conn: conn.to_owned(),
            ssrc,
            flags,
            class: class.get(),
        };
        if self.events.try_send(event).is_err() {
            tracing::warn!(
                event = "voice_link_speaking_dropped",
                conn,
                "a speaking edge found the link event queue full"
            );
        }
    }

    fn shadow(&mut self, key: SessionKey, spec: (RemotePublisher, QuicHandle)) {
        self.retained.remove(&key);
        self.direct_video.remove(&key);
        self.shadowed.insert(key, spec);
    }

    fn unshadow(&mut self, key: &SessionKey) -> Option<(RemotePublisher, QuicHandle)> {
        self.retained.remove(key);
        self.direct_video.remove(key);
        self.shadowed.remove(key)
    }

    fn took_place(&self, conn: &str) {
        let event = LinkEvent::Installed {
            conn: conn.to_owned(),
        };
        if self.events.try_send(event).is_err() {
            tracing::warn!(
                event = "voice_link_installed_dropped",
                conn,
                "a remote copy took its place but the link event queue was full"
            );
        }
    }

    fn keyframe_dropped(&mut self, ssrc: u32, group_id: u32) {
        self.keyframes_dropped = self.keyframes_dropped.saturating_add(1);
        tracing::warn!(
            event = "voice_link_keyframe_dropped",
            ssrc,
            group_id,
            "a keyframe for the link went past the stream bound or never completed"
        );
    }

    fn pend_keyframe(&mut self, ssrc: u32, group_id: u32, sequence: u16, packet: Bytes) -> bool {
        let pending = self
            .keyframes
            .entry(ssrc)
            .or_insert_with(|| PendingKeyframe::new(group_id));
        if pending.group_id != group_id {
            *pending = PendingKeyframe::new(group_id);
        }
        match pending.insert(sequence, packet) {
            KeyframeInsert::Stored | KeyframeInsert::Duplicate => true,
            KeyframeInsert::Dropped => false,
            KeyframeInsert::Overflow => {
                self.keyframe_dropped(ssrc, group_id);
                false
            }
        }
    }

    fn abandon_keyframe(&mut self, ssrc: u32, timestamp: u32) {
        if self.keyframes.is_empty() {
            return;
        }
        let Some(pending) = self.keyframes.get_mut(&ssrc) else {
            return;
        };
        if pending.group_id == timestamp || pending.dropped {
            return;
        }
        let group_id = pending.group_id;
        pending.drop_frame();
        self.keyframe_dropped(ssrc, group_id);
    }

    fn send_keyframe(&mut self, ssrc: u32, sends: Vec<(Arc<str>, bool)>) {
        let pending = self
            .keyframes
            .remove(&ssrc)
            .expect("the keyframe is pending");
        if pending.dropped {
            return;
        }
        for (node, _) in sends {
            self.send(
                &node,
                LinkEgress::Keyframe {
                    ssrc,
                    group_id: pending.group_id,
                    packets: pending.packets.clone(),
                },
            );
        }
    }

    pub(super) fn send_alternates(&mut self, sends: Vec<crate::migrate::ingest::AlternateSend>) {
        use crate::migrate::ingest::AlternateSend;
        for send in sends {
            match send {
                AlternateSend::Datagram {
                    decider,
                    kind,
                    packet,
                } => self.send(
                    &decider,
                    LinkEgress::Alternate {
                        rtx: kind == fluxer_voice_protocol::link::datagram::LinkDatagramKind::Rtx,
                        packet,
                    },
                ),
                AlternateSend::Keyframe {
                    decider,
                    ssrc,
                    group_id,
                    packets,
                } => self.send(
                    &decider,
                    LinkEgress::Keyframe {
                        ssrc,
                        group_id,
                        packets,
                    },
                ),
            }
        }
    }

    fn send(&mut self, node: &Arc<str>, egress: LinkEgress) {
        let Some(target) = self.targets.get(node) else {
            return;
        };
        if target.try_send(egress).is_err() {
            self.dropped = self.dropped.saturating_add(1);
        }
    }
}

fn link_packet(meta: &IngestMeta, payload_type: u8, payload: &[u8]) -> Option<Bytes> {
    let frame = RtpFrame {
        payload_type,
        sequence: meta.sequence,
        timestamp: meta.timestamp,
        ssrc: meta.ssrc,
        marker: meta.marker,
        header_extension: None,
        payload: Bytes::new(),
    };
    let header = build_rtp_header_bytes_with_csrcs_and_extensions(
        &frame,
        meta.csrcs,
        meta.header_extension.as_slice(),
    )
    .ok()?;
    let mut packet = Vec::with_capacity(header.len() + payload.len());
    packet.extend_from_slice(header.as_slice());
    packet.extend_from_slice(payload);
    Some(Bytes::from(packet))
}

fn link_payload_type(
    session: &Session,
    source: TrackSource,
    rid: Option<&str>,
    payload_type: u8,
    previous_codec: Option<VideoRtpCodec>,
) -> Option<u8> {
    match session.codec_for_rid(source, rid)? {
        MediaCodec::Opus if payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE => {
            Some(RTP_AUDIO_RED_PAYLOAD_TYPE)
        }
        MediaCodec::Opus => Some(LINK_OPUS_PAYLOAD_TYPE),
        MediaCodec::Video(codec) => Some(link_video_payload_type(previous_codec.unwrap_or(codec))),
    }
}

pub(super) fn local_payload_type(
    session: &Session,
    source: TrackSource,
    ssrc: u32,
    link_payload: u8,
) -> Option<u8> {
    if source.is_audio() {
        return match link_payload {
            RTP_AUDIO_RED_PAYLOAD_TYPE => Some(RTP_AUDIO_RED_PAYLOAD_TYPE),
            LINK_OPUS_PAYLOAD_TYPE => session.opus_payload_type(),
            _ => None,
        };
    }
    let rid = session.layer_rid_for_ssrc(ssrc).map(|(_, rid)| rid);
    let MediaCodec::Video(codec) = session.codec_for_rid(source, rid.as_deref())? else {
        return None;
    };
    (link_payload == link_video_payload_type(codec))
        .then(|| session.payload_for_rid(source, rid.as_deref()))
        .flatten()
}

fn remote_codec_mappings(codecs: RemoteCodecs) -> Option<VoiceCodecMappings> {
    let mut video: Vec<VideoRtpCodec> = [codecs.camera, codecs.screen, codecs.backup]
        .into_iter()
        .flatten()
        .collect();
    video.sort_unstable_by_key(|codec| codec.index());
    video.dedup();
    let names: Vec<&'static str> = video.iter().map(|codec| codec.wire_name()).collect();
    let mut advertisements = vec![CodecAdvertisement {
        name: "opus",
        media_type: "audio",
        priority: VOICE_OPUS_PRIORITY,
        payload_type: u32::from(LINK_OPUS_PAYLOAD_TYPE),
        rtx_payload_type: None,
        encode: Some(true),
        decode: Some(true),
    }];
    for (index, (codec, name)) in video.iter().zip(&names).enumerate() {
        let priority = u32::try_from(index + 1).ok()? * 1_000;
        advertisements.push(CodecAdvertisement {
            name,
            media_type: "video",
            priority,
            payload_type: u32::from(link_video_payload_type(*codec)),
            rtx_payload_type: Some(u32::from(link_video_rtx_payload_type(*codec))),
            encode: Some(true),
            decode: Some(true),
        });
    }
    validate_codec_advertisements(advertisements).ok()
}

fn remote_codec_selection(codecs: RemoteCodecs) -> VideoCodecSelection {
    VideoCodecSelection {
        camera: Some(
            codecs
                .camera
                .or(codecs.screen)
                .unwrap_or(VideoRtpCodec::H264),
        ),
        screen: codecs.screen,
        backup: codecs.backup,
    }
}

fn pixel_bound(pixels: crate::sfu::pixel_count::PixelCount) -> Option<u64> {
    let value = pixels.value();
    (value > 0.0).then(|| value.ceil().min(u64::MAX as f64) as u64)
}

impl ChannelGraph {
    pub fn install_channel_remote(
        &mut self,
        channel: &str,
        local: Arc<str>,
        events: mpsc::Sender<LinkEvent>,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        if entry.remote.is_some() {
            return true;
        }
        let remote = ChannelRemote::new(local, events);
        let now = crate::clock::now();
        for session in entry.sessions.iter_sessions() {
            if session.speaking_active && session.mic_audio_allowed(now) {
                let class = entry.qos_class(&session.key);
                remote.speaking(session, class);
            }
        }
        entry.remote = Some(Box::new(remote));
        self.set_channel_span(channel, true)
    }

    pub fn channel_remote_installed(&self, channel: &str) -> bool {
        self.channels
            .get(channel)
            .is_some_and(|entry| entry.remote.is_some())
    }

    pub fn remove_channel_remote(&mut self, channel: &str) -> Vec<SessionKey> {
        let Some(remote) = self
            .channels
            .get_mut(channel)
            .and_then(|entry| entry.remote.take())
        else {
            return Vec::new();
        };
        let wanted: Vec<u32> = remote
            .targets
            .keys()
            .flat_map(|node| remote.router.wanted_by(node))
            .map(|want| want.ssrc)
            .collect();
        self.set_channel_span(channel, false);
        let removed: Vec<SessionKey> = remote.publishers.into_keys().collect();
        for key in &removed {
            self.remove_session(channel, key);
        }
        self.refresh_link_wanted_publishers(channel, &wanted);
        removed
    }

    pub fn set_link_targets(
        &mut self,
        channel: &str,
        targets: impl IntoIterator<Item = (Arc<str>, mpsc::Sender<LinkEgress>)>,
    ) -> bool {
        let Some(remote) = self.channel_remote_mut(channel) else {
            return false;
        };
        let previous = std::mem::take(&mut remote.targets);
        remote.targets = targets.into_iter().collect();
        let mut wanted = Vec::new();
        for (node, sender) in &previous {
            match remote.targets.get(node) {
                None => {
                    wanted.extend(remote.router.wanted_by(node).map(|want| want.ssrc));
                    remote.router.forget(node);
                }
                Some(current) if !current.same_channel(sender) => remote.router.relinked(node),
                Some(_) => {}
            }
        }
        self.refresh_link_wanted_publishers(channel, &wanted);
        true
    }

    fn channel_remote_mut(&mut self, channel: &str) -> Option<&mut ChannelRemote> {
        self.channels.get_mut(channel)?.remote.as_deref_mut()
    }

    pub fn remote_publishers(&self, channel: &str) -> Vec<(SessionKey, Arc<str>)> {
        self.channels
            .get(channel)
            .and_then(|entry| entry.remote.as_deref())
            .map(|remote| {
                remote
                    .publishers
                    .iter()
                    .map(|(key, node)| (key.clone(), Arc::clone(node)))
                    .collect()
            })
            .unwrap_or_default()
    }

    pub fn remote_publisher_for_ssrc(
        &self,
        channel: &str,
        ssrc: u32,
    ) -> Option<(SessionKey, Arc<str>)> {
        let entry = self.channels.get(channel)?;
        let remote = entry.remote.as_deref()?;
        let session = entry.sessions.get_by_ssrc(ssrc)?;
        let node = remote.publishers.get(&session.key)?;
        Some((session.key.clone(), Arc::clone(node)))
    }

    pub fn defers_remote_keyframe_request(
        &self,
        channel: &str,
        media_ssrc: u32,
        now: Instant,
    ) -> bool {
        self.channels
            .get(channel)
            .is_some_and(|entry| entry.defers_keyframe_request_to_the_stream_start(media_ssrc, now))
    }

    pub fn remote_feedback_node_for_ssrc(&self, channel: &str, ssrc: u32) -> Option<Arc<str>> {
        let entry = self.channels.get(channel)?;
        let remote = entry.remote.as_deref()?;
        let session = entry.sessions.get_by_ssrc(ssrc)?;
        remote
            .publishers
            .get(&session.key)
            .or_else(|| {
                remote
                    .shadowed
                    .get(&session.key)
                    .map(|(publisher, _)| &publisher.node)
            })
            .map(Arc::clone)
    }

    pub fn egress_budget_bps(&self) -> u64 {
        self.egress.budget_bps()
    }

    pub fn remote_source_for_ssrc(&self, channel: &str, ssrc: u32) -> Option<TrackSource> {
        self.channels
            .get(channel)?
            .sessions
            .get_by_ssrc(ssrc)?
            .source_for_ssrc(ssrc)
    }

    pub fn add_remote_publisher(
        &mut self,
        channel: &str,
        publisher: RemotePublisher,
        feedback: QuicHandle,
    ) -> Result<(), RemoteRefusal> {
        let local = {
            let entry = self
                .channels
                .get(channel)
                .ok_or(RemoteRefusal::NotSpanned)?;
            let remote = entry.remote.as_deref().ok_or(RemoteRefusal::NotSpanned)?;
            Arc::clone(&remote.local)
        };
        if publisher.node == local {
            return Err(RemoteRefusal::Local);
        }
        let codecs = remote_codec_mappings(publisher.codecs).ok_or(RemoteRefusal::Codecs)?;
        let key = publisher.key.clone();
        if self
            .channels
            .get(channel)
            .and_then(|entry| entry.sessions.get(&key))
            .is_some()
        {
            self.remove_remote_publisher(channel, &key);
            if self
                .channels
                .get(channel)
                .and_then(|entry| entry.sessions.get(&key))
                .is_some()
            {
                if let Some(remote) = self.channel_remote_mut(channel) {
                    remote.shadow(key, (publisher, feedback));
                }
                return Err(RemoteRefusal::Local);
            }
        }
        let spec = (publisher.clone(), feedback.clone());
        let admission = SessionAdmission {
            key: key.clone(),
            generation: REMOTE_PUBLISHER_GENERATION,
            permissions_generation: REMOTE_PUBLISHER_GENERATION,
            permissions: SessionPermissions {
                receive: false,
                ..publisher.permissions
            },
            base_ssrc: publisher.audio_ssrc,
        };
        match self.add_session_with_generation(channel, admission, None) {
            Ok(()) => {}
            Err(SessionError::DuplicateSsrc(ssrc)) => return Err(RemoteRefusal::Ssrc(ssrc)),
            Err(_) => return Err(RemoteRefusal::Capacity),
        }
        let installed = self.install_remote_media(channel, &publisher, codecs, feedback);
        if let Err(refusal) = installed {
            self.remove_session(channel, &key);
            return Err(refusal);
        }
        if let Some(remote) = self.channel_remote_mut(channel) {
            remote
                .publishers
                .insert(key.clone(), Arc::clone(&publisher.node));
            remote.installed.insert(key, spec);
        }
        Ok(())
    }

    fn install_remote_media(
        &mut self,
        channel: &str,
        publisher: &RemotePublisher,
        codecs: VoiceCodecMappings,
        feedback: QuicHandle,
    ) -> Result<(), RemoteRefusal> {
        let key = &publisher.key;
        self.declare_ssrcs(
            channel,
            key,
            DeclaredSsrcs {
                audio: publisher.audio_ssrc,
                screen_audio: publisher.screen_audio_ssrc,
                ..DeclaredSsrcs::default()
            },
        )
        .map_err(|error| match error {
            SessionError::DuplicateSsrc(ssrc) => RemoteRefusal::Ssrc(ssrc),
            _ => RemoteRefusal::Capacity,
        })?;
        let selection = remote_codec_selection(publisher.codecs);
        if codecs.has_video() || selection.screen.is_none() {
            let _ = self.apply_codec_states(channel, vec![(key.clone(), codecs, selection)]);
        }
        let now = crate::clock::now();
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            let assignments: Vec<VideoLayerAssignment> = publisher
                .layers
                .iter()
                .filter(|(layer_source, _)| *layer_source == source)
                .map(|(_, layer)| layer.clone())
                .collect();
            if assignments.is_empty() {
                continue;
            }
            self.assign_video_layers(VideoLayerAssignmentRequest {
                channel,
                key,
                source,
                assignments,
                now,
            })
            .map_err(|error| match error {
                SessionError::DuplicateSsrc(ssrc) => RemoteRefusal::Ssrc(ssrc),
                _ => RemoteRefusal::Capacity,
            })?;
        }
        let entry = self
            .channels
            .get_mut(channel)
            .expect("an admitted remote publisher keeps its channel");
        entry.sinks.layers_pending.remove(key);
        let session = entry
            .sessions
            .get_mut(key)
            .expect("an admitted remote publisher stays in its channel");
        session.quic = Some(feedback);
        Ok(())
    }

    pub(crate) fn supersede_remote_publisher(&mut self, channel: &str, key: &SessionKey) {
        let Some(spec) = self
            .channel_remote_mut(channel)
            .filter(|remote| remote.is_remote(key))
            .and_then(|remote| remote.installed.remove(key))
        else {
            return;
        };
        self.remove_remote_publisher(channel, key);
        if let Some(remote) = self.channel_remote_mut(channel) {
            remote.shadow(key.clone(), spec);
        }
    }

    pub fn remote_publisher_installed(&self, channel: &str, publisher: &RemotePublisher) -> bool {
        self.channels
            .get(channel)
            .and_then(|entry| entry.remote.as_deref())
            .and_then(|remote| remote.installed.get(&publisher.key))
            .is_some_and(|(held, _)| {
                held.node == publisher.node
                    && held.audio_ssrc == publisher.audio_ssrc
                    && held.screen_audio_ssrc == publisher.screen_audio_ssrc
                    && held.layers == publisher.layers
                    && held.codecs == publisher.codecs
            })
    }

    pub fn remove_remote_publisher(&mut self, channel: &str, key: &SessionKey) -> bool {
        let Some(remote) = self.channel_remote_mut(channel) else {
            return false;
        };
        remote.unshadow(key);
        remote.installed.remove(key);
        remote.retired.remove(key);
        if remote.publishers.remove(key).is_none() {
            return false;
        }
        self.remove_session(channel, key)
    }

    pub fn forget_shadowed_remotes(&mut self, channel: &str, wanted: impl Fn(&SessionKey) -> bool) {
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        let served: HashSet<SessionKey> = entry
            .remote
            .as_deref()
            .map(|remote| {
                remote
                    .shadowed
                    .keys()
                    .filter(|key| entry.old_link_path_serves(key))
                    .cloned()
                    .collect()
            })
            .unwrap_or_default();
        let sessions = &entry.sessions;
        let Some(remote) = entry.remote.as_deref_mut() else {
            return;
        };
        let ChannelRemote {
            shadowed,
            retained,
            direct_video,
            ..
        } = remote;
        retained.clear();
        shadowed.retain(|key, (publisher, _)| {
            if wanted(key) {
                return true;
            }
            let awaits_direct_video = !publisher.layers.is_empty()
                && (!direct_video.contains_key(key) || served.contains(key))
                && sessions.get(key).is_some();
            if awaits_direct_video {
                retained.insert(key.clone());
            }
            awaits_direct_video
        });
        direct_video.retain(|key, _| shadowed.contains_key(key));
    }

    pub(crate) fn hold_remote_for_arrival(
        &mut self,
        channel: &str,
        key: &SessionKey,
        audio: u32,
        layers: &[(u32, u32)],
    ) -> bool {
        let Some(entry) = self.channels.get(channel) else {
            return false;
        };
        if !entry.remote_publisher(key) {
            return false;
        }
        let Some(session) = entry.sessions.get(key) else {
            return false;
        };
        let held_layers = || {
            [TrackSource::Camera, TrackSource::ScreenVideo]
                .into_iter()
                .flat_map(|source| session.all_video_layers(source))
        };
        let same_media = session.base_ssrc == audio
            && layers.iter().all(|(ssrc, rtx)| {
                held_layers().any(|layer| layer.ssrc == *ssrc && layer.rtx_ssrc == *rtx)
            })
            && held_layers().all(|layer| layers.contains(&(layer.ssrc, layer.rtx_ssrc)));
        if !same_media {
            return false;
        }
        for ssrc in session.routing_ssrcs() {
            self.unregister_ssrc(ssrc, channel);
        }
        let remote = self
            .channel_remote_mut(channel)
            .expect("checked above that the channel is spanned");
        remote.publishers.remove(key);
        if let Some(spec) = remote.installed.remove(key) {
            remote.shadow(key.clone(), spec);
        }
        remote.held.insert(key.clone());
        true
    }

    pub(crate) fn release_held_remote(&mut self, channel: &str, key: &SessionKey) {
        let Some(remote) = self.channel_remote_mut(channel) else {
            return;
        };
        if !remote.held.remove(key) {
            return;
        }
        let spec = remote.unshadow(key);
        let ssrcs = self
            .channels
            .get(channel)
            .and_then(|entry| entry.sessions.get(key))
            .map(Session::routing_ssrcs)
            .unwrap_or_default();
        let (Some((publisher, feedback)), true) = (spec, self.try_claim_ssrcs(channel, &ssrcs))
        else {
            self.remove_session(channel, key);
            return;
        };
        let remote = self
            .channel_remote_mut(channel)
            .expect("checked above that the channel is spanned");
        remote
            .publishers
            .insert(key.clone(), Arc::clone(&publisher.node));
        remote.installed.insert(key.clone(), (publisher, feedback));
    }

    pub(super) fn convert_held_remote(
        &mut self,
        channel: &str,
        admission: &SessionAdmission,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        let key = &admission.key;
        if !entry
            .remote
            .as_deref_mut()
            .is_some_and(|remote| remote.held.remove(key))
        {
            return false;
        }
        let session = entry
            .sessions
            .get_mut(key)
            .expect("a held remote publisher stays in its channel");
        assert_eq!(session.base_ssrc, admission.base_ssrc);
        session.generation = admission.generation;
        session.permissions_generation = admission.permissions_generation;
        session.permissions = admission.permissions;
        session.quic = None;
        session.quic_bound_at = None;
        if let Some(subscribers) = entry.sinks.wants.get_mut(key) {
            for wants in subscribers.values_mut() {
                wants.publisher_generation = admission.generation;
            }
        }
        entry.invalidate_publisher_sink_stream_for_session(key);
        entry.mic_permissions_changed();
        self.schedule_publisher_sink_maintenance(channel);
        true
    }

    pub(crate) fn rehome_shadowed_remote(&mut self, channel: &str, key: &SessionKey) -> bool {
        if let Some(remote) = self.channel_remote_mut(channel)
            && remote.retained.contains(key)
        {
            remote.unshadow(key);
        }
        let Some(entry) = self.channels.get(channel) else {
            return false;
        };
        let Some((publisher, feedback)) = entry
            .remote
            .as_deref()
            .and_then(|remote| remote.shadowed.get(key))
            .cloned()
        else {
            return false;
        };
        let (Some(session), Some(handle)) =
            (entry.sessions.get(key), entry.sessions.handle_for_key(key))
        else {
            return false;
        };
        let same_media = session.base_ssrc == publisher.audio_ssrc
            && publisher.layers.iter().all(|(source, layer)| {
                session
                    .all_video_layers(*source)
                    .any(|held| held.ssrc == layer.ssrc && held.rtx_ssrc == layer.rtx_ssrc)
            });
        let Some(codecs) = remote_codec_mappings(publisher.codecs).filter(|_| same_media) else {
            return false;
        };
        let selection = remote_codec_selection(publisher.codecs);
        let selects_codecs = codecs.has_video() || selection.screen.is_none();
        let generation = session.generation;
        let ssrcs = session.routing_ssrcs();
        self.purge_session_connect_tokens(key);
        let entry = self
            .channels
            .get_mut(channel)
            .expect("checked above that the channel exists");
        entry.sinks.connected_media.detach(handle);
        entry.forget_subscriber(key, handle, generation);
        entry
            .tracking
            .layer_wants
            .retain(|media, _| &media.publisher != key);
        for ssrc in ssrcs {
            entry.tracking.keyframe_pli_last.remove(&ssrc);
            entry.forget_link_ssrc(ssrc);
        }
        let session = entry
            .sessions
            .get_mut(key)
            .expect("checked above that the session exists");
        session.generation = REMOTE_PUBLISHER_GENERATION;
        session.permissions_generation = REMOTE_PUBLISHER_GENERATION;
        session.permissions = SessionPermissions {
            receive: false,
            ..publisher.permissions
        };
        if !selects_codecs {
            session.replace_codec_map(codecs.clone());
        }
        let client = session.quic.replace(feedback.clone());
        entry.record_teardown_barrier(client.as_ref().and_then(QuicHandle::shutdown));
        if let Some(subscribers) = entry.sinks.wants.get_mut(key) {
            for wants in subscribers.values_mut() {
                wants.publisher_generation = REMOTE_PUBLISHER_GENERATION;
            }
        }
        entry.invalidate_publisher_sink_stream_for_session(key);
        let remote = entry
            .remote
            .as_deref_mut()
            .expect("checked above that the channel is spanned");
        remote.unshadow(key);
        remote
            .publishers
            .insert(key.clone(), Arc::clone(&publisher.node));
        remote.installed.insert(key.clone(), (publisher, feedback));
        remote.took_place(&key.session_id);
        entry.mic_permissions_changed();
        self.schedule_publisher_sink_maintenance(channel);
        if selects_codecs {
            let _ = self.apply_codec_states(channel, vec![(key.clone(), codecs, selection)]);
        }
        true
    }

    pub(crate) fn restore_shadowed_remote(&mut self, channel: &str, key: &SessionKey) {
        let Some((publisher, feedback)) = self
            .channel_remote_mut(channel)
            .filter(|remote| !remote.retained.contains(key))
            .and_then(|remote| remote.unshadow(key))
        else {
            return;
        };
        match self.add_remote_publisher(channel, publisher, feedback) {
            Ok(()) => {
                if let Some(remote) = self.channel_remote_mut(channel) {
                    remote.took_place(&key.session_id);
                }
            }
            Err(refusal) => tracing::warn!(
                event = "voice_link_remote_publisher_refused",
                refusal = ?refusal,
                "a remote publisher shadowed by a local session could not take its place"
            ),
        }
    }

    pub fn retarget_remote_publisher(
        &mut self,
        channel: &str,
        publisher: RemotePublisher,
        feedback: QuicHandle,
    ) -> bool {
        let Some(remote) = self.channel_remote_mut(channel) else {
            return false;
        };
        let same_media = remote
            .installed
            .get(&publisher.key)
            .is_some_and(|(held, _)| {
                held.audio_ssrc == publisher.audio_ssrc
                    && held.screen_audio_ssrc == publisher.screen_audio_ssrc
                    && held.layers == publisher.layers
                    && held.codecs == publisher.codecs
            });
        if !same_media || !remote.publishers.contains_key(&publisher.key) {
            return false;
        }
        let key = publisher.key.clone();
        let permissions = publisher.permissions;
        let now = crate::clock::now();
        remote.retired.retain(|_, (_, until)| *until > now);
        if let Some(previous) = remote
            .publishers
            .insert(key.clone(), Arc::clone(&publisher.node))
            .filter(|previous| *previous != publisher.node)
        {
            remote
                .retired
                .insert(key.clone(), (previous, now + PATH_CLOSE_AFTER_CUT));
        }
        remote.installed.insert(key.clone(), (publisher, feedback));
        self.regrant_remote_publisher(channel, &key, permissions)
    }

    pub(crate) fn remote_publisher_retired_from(
        &self,
        channel: &str,
        key: &SessionKey,
        from: &str,
        now: Instant,
    ) -> bool {
        self.channels
            .get(channel)
            .and_then(|entry| entry.remote.as_deref())
            .and_then(|remote| remote.retired.get(key))
            .is_some_and(|(node, until)| node.as_ref() == from && now < *until)
    }

    pub fn regrant_remote_publisher(
        &mut self,
        channel: &str,
        key: &SessionKey,
        permissions: SessionPermissions,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        if !entry
            .remote
            .as_deref()
            .is_some_and(|remote| remote.is_remote(key))
        {
            return false;
        }
        let Some(session) = entry.sessions.get_mut(key) else {
            return false;
        };
        session.permissions = SessionPermissions {
            receive: false,
            ..permissions
        };
        entry.mic_permissions_changed();
        true
    }

    pub(crate) fn watch_mic_start(
        &mut self,
        channel: &str,
        publisher: &SessionKey,
        via_link: bool,
    ) -> Option<tokio::sync::oneshot::Receiver<()>> {
        use crate::migrate::speakers::SPEAKER_SLOTS;
        let entry = self.channels.get_mut(channel)?;
        let remote = entry.remote.as_deref_mut()?;
        let current = remote.forward.as_ref()?;
        if current.len() >= SPEAKER_SLOTS
            || current.contains(&publisher.session_id)
            || remote.is_remote(publisher) != via_link
        {
            return None;
        }
        remote.mic_starts.retain(|_, sender| !sender.is_closed());
        if remote.mic_starts.len() >= SPEAKER_SLOTS
            || remote.mic_starts.contains_key(&publisher.session_id)
        {
            return None;
        }
        let (sender, ready) = tokio::sync::oneshot::channel();
        remote
            .mic_starts
            .insert(Arc::clone(&publisher.session_id), sender);
        if !via_link
            && let Some(session) = entry.sessions.get(publisher)
            && session.speaking_active
            && session.mic_audio_allowed(crate::clock::now())
        {
            entry.span_speaking_edge(publisher);
        }
        Some(ready)
    }

    pub fn set_forward_view(
        &mut self,
        channel: &str,
        forwarded: Option<HashSet<Arc<str>>>,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        let Some(remote) = entry.remote.as_deref_mut() else {
            return false;
        };
        for (_, sender) in remote.mic_starts.extract_if(|conn, sender| {
            sender.is_closed()
                || forwarded
                    .as_ref()
                    .is_none_or(|current| current.contains(conn))
        }) {
            let _ = sender.send(());
        }
        remote.forward = forwarded;
        entry.mic_permissions_changed();
        true
    }

    pub fn apply_link_wants(
        &mut self,
        channel: &str,
        node: &Arc<str>,
        version: u64,
        wants: Vec<LinkWant>,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        let Some(remote) = entry.remote.as_deref_mut() else {
            return false;
        };
        if !remote.targets.contains_key(node) {
            return false;
        }
        let ssrcs: Vec<u32> = remote
            .router
            .wanted_by(node)
            .map(|want| want.ssrc)
            .chain(wants.iter().map(|want| want.ssrc))
            .collect();
        if !remote.router.apply_wants(node, version, wants) {
            return false;
        }
        self.refresh_link_wanted_publishers(channel, &ssrcs);
        true
    }

    fn refresh_link_wanted_publishers(&mut self, channel: &str, ssrcs: &[u32]) {
        let Some(entry) = self.channels.get(channel) else {
            return;
        };
        let publishers: BTreeSet<SessionKey> = ssrcs
            .iter()
            .filter_map(|ssrc| entry.sessions.get_by_ssrc(*ssrc))
            .filter(|session| {
                entry
                    .remote
                    .as_deref()
                    .is_none_or(|remote| !remote.is_remote(&session.key))
            })
            .map(|session| session.key.clone())
            .collect();
        for publisher in publishers {
            self.refresh_publisher_layer_wants(channel, &publisher);
        }
    }

    pub fn link_wanted_rids(
        &self,
        channel: &str,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Vec<Arc<str>> {
        let Some(entry) = self.channels.get(channel) else {
            return Vec::new();
        };
        entry.link_wanted_rids(publisher, source)
    }

    pub fn link_wants(&self, channel: &str) -> Vec<LinkWant> {
        let Some(entry) = self.channels.get(channel) else {
            return Vec::new();
        };
        entry.link_wants()
    }

    pub(crate) fn relay_remote_keyframe_request(
        &mut self,
        channel: &str,
        media_ssrc: u32,
        now: Instant,
    ) -> KeyframeRelayDecision {
        let authorized = {
            let Some(entry) = self.channels.get(channel) else {
                return KeyframeRelayDecision::Denied;
            };
            let Some(remote) = entry.remote.as_deref() else {
                return KeyframeRelayDecision::Denied;
            };
            let Some(publisher) = entry.sessions.get_by_ssrc(media_ssrc) else {
                return KeyframeRelayDecision::Denied;
            };
            if remote.is_remote(&publisher.key) {
                return KeyframeRelayDecision::Denied;
            }
            let Some(source) = publisher.source_for_ssrc(media_ssrc) else {
                return KeyframeRelayDecision::Denied;
            };
            if !source.is_video() || !publisher.can_publish(source) {
                return KeyframeRelayDecision::Denied;
            }
            let Some(handle) = publisher.quic.clone() else {
                return KeyframeRelayDecision::Denied;
            };
            AuthorizedKeyframeRelay {
                handle,
                sender_ssrc: publisher.base_ssrc,
                media_ssrc,
            }
        };
        self.prepare_authorized_keyframe_relay(channel, authorized, now)
    }

    pub fn relay_link_nack(
        &mut self,
        channel: &str,
        media_ssrc: u32,
        lost: &[u16],
    ) -> Option<RtcpDatagram> {
        let entry = self.channels.get(channel)?;
        let remote = entry.remote.as_deref()?;
        let publisher = entry.sessions.get_by_ssrc(media_ssrc)?;
        if remote.is_remote(&publisher.key) || lost.is_empty() {
            return None;
        }
        let handle = publisher.quic.clone()?;
        let datagram = crate::sfu::rtcp::publisher_nack(publisher.base_ssrc, media_ssrc, lost)?;
        Some(RtcpDatagram::nack(handle, datagram, lost.len()))
    }

    pub fn observe_link_remb(
        &mut self,
        channel: &str,
        node: &str,
        media_ssrc: u32,
        bitrate_bps: u32,
        now: Instant,
    ) -> Option<RtcpDatagram> {
        let entry = self.channels.get_mut(channel)?;
        let remote = entry.remote.as_deref()?;
        let publisher = entry.sessions.get_by_ssrc(media_ssrc)?;
        if remote.is_remote(&publisher.key) || bitrate_bps == 0 {
            return None;
        }
        let key = publisher.key.clone();
        let source = publisher.source_for_ssrc(media_ssrc)?;
        if !source.is_video() {
            return None;
        }
        let target = entry.publisher_bwe_target_for_source(&key, source)?;
        let subscriber = link_subscriber(node);
        entry.observe_allocated_estimate_for_target(AllocatedEstimateObservation {
            subscriber: &subscriber,
            bitrate_bps,
            verified: true,
            publisher: &key,
            target,
            now,
        })
    }
}

pub(super) fn keyframe_handle(
    publisher: &Session,
    remote: Option<&ChannelRemote>,
) -> Option<QuicHandle> {
    publisher.quic.clone().or_else(|| {
        remote?
            .shadowed
            .get(&publisher.key)
            .map(|(_, feedback)| feedback.clone())
    })
}

impl Channel {
    pub(super) fn remote_publisher(&self, publisher: &SessionKey) -> bool {
        self.remote
            .as_deref()
            .is_some_and(|remote| remote.is_remote(publisher))
    }

    pub(super) fn publisher_keyframe_handle(&self, publisher: &Session) -> Option<QuicHandle> {
        keyframe_handle(publisher, self.remote.as_deref())
    }

    pub(super) fn note_direct_video(&mut self, publisher: &SessionKey, ssrc: u32, keyframe: bool) {
        let Some(remote) = self.remote.as_deref_mut() else {
            return;
        };
        if !remote.shadowed.contains_key(publisher) {
            return;
        }
        let changed = match remote.direct_video.get_mut(publisher) {
            Some(keyed) => keyframe && keyed.insert(ssrc),
            None => {
                let keyed = if keyframe {
                    HashSet::from([ssrc])
                } else {
                    HashSet::new()
                };
                remote.direct_video.insert(publisher.clone(), keyed);
                true
            }
        };
        if changed && remote.retained.contains(publisher) && !self.old_link_path_serves(publisher) {
            let remote = self
                .remote
                .as_deref_mut()
                .expect("checked above that the channel is spanned");
            remote.unshadow(publisher);
        }
    }

    pub(super) fn remote_copy_shadowed(&self, publisher: &SessionKey) -> bool {
        self.remote
            .as_deref()
            .is_some_and(|remote| remote.shadowed.contains_key(publisher))
    }

    pub(super) fn red_inner_payload_type(
        &self,
        publisher: &SessionKey,
        opus_payload_type: u8,
        payload: &[u8],
    ) -> u8 {
        if !self.remote_publisher(publisher) {
            return opus_payload_type;
        }
        audio_red_inner_payload_type(payload).unwrap_or(opus_payload_type)
    }

    pub(super) fn span_forwards(&self, publisher: &SessionKey) -> Option<bool> {
        self.remote.as_deref()?.forwards(&publisher.session_id)
    }

    pub(super) fn span_speaking_edge(&self, publisher: &SessionKey) {
        let Some(remote) = self.remote.as_deref() else {
            return;
        };
        if remote.is_remote(publisher) {
            return;
        }
        let Some(session) = self.sessions.get(publisher) else {
            return;
        };
        remote.speaking(session, self.qos_class(publisher));
    }

    pub(super) fn forget_link_ssrc(&mut self, ssrc: u32) {
        if let Some(remote) = self.remote.as_deref_mut() {
            remote.keyframes.remove(&ssrc);
        }
    }

    fn link_layer_quality(session: &Session, ssrc: u32) -> Option<(TrackSource, u8)> {
        let (source, rid) = session.layer_rid_for_ssrc(ssrc)?;
        let layer = session.layer_by_rid(source, &rid)?;
        Some((source, layer.quality))
    }

    fn link_shed_ceiling(&self, session: &Session, node: &Arc<str>, source: TrackSource) -> u8 {
        let Some(remote) = self.remote.as_deref() else {
            return u8::MAX;
        };
        let subscriber = link_subscriber(node);
        let Some(video) = GuardedVideo::new(session.key.clone(), subscriber, source) else {
            return u8::MAX;
        };
        let ceiling = quality_ceiling(
            session.video_layers_for(source),
            self.video.egress.steps_down(&video),
        );
        let ssrcs: BTreeSet<u32> = session
            .video_layers_for(source)
            .iter()
            .map(|layer| layer.ssrc)
            .filter(|ssrc| remote.router.wanted_by(node).any(|want| want.ssrc == *ssrc))
            .collect();
        let floor = shed_floor(
            ssrcs
                .iter()
                .filter_map(|ssrc| Self::link_layer_quality(session, *ssrc))
                .map(|(_, quality)| quality)
                .min(),
            false,
        );
        floor.map_or(ceiling, |floor| ceiling.max(floor))
    }

    pub(super) fn link_tap(
        &mut self,
        request: &ForwardPayloadRequest<'_>,
        recovered: bool,
        previous_codec: Option<VideoRtpCodec>,
    ) {
        if self.remote.is_none()
            || self.remote_publisher(request.publisher)
            || self.span_link_origin()
            || self.span_defers(request.meta.ssrc).is_some()
        {
            return;
        }
        let Some(session) = self.sessions.get(request.publisher) else {
            return;
        };
        let rid = if request.source.is_video() {
            session
                .layer_rid_for_ssrc(request.meta.ssrc)
                .map(|(_, rid)| rid)
        } else {
            None
        };
        let Some(payload_type) = link_payload_type(
            session,
            request.source,
            rid.as_deref(),
            request.meta.payload_type,
            previous_codec,
        ) else {
            return;
        };
        let Some(packet) = link_packet(request.meta, payload_type, request.payload.as_slice())
        else {
            return;
        };
        let remote = self.remote.as_deref().expect("checked above");
        let targets: Vec<Arc<str>> = if request.source.is_audio() {
            let forwarded = remote
                .forwards(&request.publisher.session_id)
                .unwrap_or(true);
            remote
                .router
                .audio_targets(&Origin::Local, remote.targets.keys(), forwarded)
                .cloned()
                .collect()
        } else {
            remote
                .router
                .video_targets(&Origin::Local, request.meta.ssrc)
                .cloned()
                .collect()
        };
        if targets.is_empty() {
            return;
        }
        let layer = if request.source.is_video() {
            Self::link_layer_quality(session, request.meta.ssrc)
        } else {
            None
        };
        let mut sends = Vec::with_capacity(targets.len());
        for node in &targets {
            let (sheddable, allowed) = match layer {
                Some((source, quality)) => {
                    let ceiling = self.link_shed_ceiling(session, node, source);
                    let lowest = session
                        .video_layers_for(source)
                        .iter()
                        .map(|layer| layer.quality)
                        .min()
                        .unwrap_or(quality);
                    (quality > lowest, quality <= ceiling || quality == lowest)
                }
                None => (false, true),
            };
            if allowed {
                sends.push((Arc::clone(node), sheddable));
            }
        }
        let remote = self.remote.as_deref_mut().expect("checked above");
        let meta = request.meta;
        if recovered {
            let pending_group = remote
                .keyframes
                .get(&meta.ssrc)
                .is_some_and(|pending| pending.group_id == meta.timestamp);
            if pending_group {
                if remote.pend_keyframe(meta.ssrc, meta.timestamp, meta.sequence, packet)
                    && meta.marker
                {
                    remote.send_keyframe(meta.ssrc, sends);
                } else if meta.marker {
                    remote.keyframes.remove(&meta.ssrc);
                }
                return;
            }
            for (node, _) in sends {
                remote.send(
                    &node,
                    LinkEgress::Recovered {
                        ssrc: meta.ssrc,
                        sequence: meta.sequence,
                        packet: packet.clone(),
                    },
                );
            }
            return;
        }
        if meta.keyframe {
            let pending = remote.pend_keyframe(meta.ssrc, meta.timestamp, meta.sequence, packet);
            if !meta.marker {
                return;
            }
            if pending {
                remote.send_keyframe(meta.ssrc, sends);
            } else {
                remote.keyframes.remove(&meta.ssrc);
            }
            return;
        }
        remote.abandon_keyframe(meta.ssrc, meta.timestamp);
        for (node, sheddable) in sends {
            remote.send(
                &node,
                LinkEgress::Media {
                    ssrc: meta.ssrc,
                    sequence: meta.sequence,
                    packet: packet.clone(),
                    sheddable,
                },
            );
        }
    }

    pub(super) fn link_wanted_rids(
        &self,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Vec<Arc<str>> {
        let Some(remote) = self.remote.as_deref() else {
            return Vec::new();
        };
        let Some(session) = self.sessions.get(publisher) else {
            return Vec::new();
        };
        let mut rids: Vec<Arc<str>> = session
            .video_layers_for(source)
            .iter()
            .filter(|layer| {
                remote.targets.keys().any(|node| {
                    remote
                        .router
                        .wanted_by(node)
                        .any(|want| want.ssrc == layer.ssrc)
                })
            })
            .map(|layer| Arc::clone(&layer.rid))
            .collect();
        rids.sort();
        rids.dedup();
        rids
    }

    fn link_wants(&self) -> Vec<LinkWant> {
        let Some(remote) = self.remote.as_deref() else {
            return Vec::new();
        };
        let mut wants: BTreeMap<u32, LinkWant> = BTreeMap::new();
        for publisher in self.sinks.selections.keys() {
            if !remote.is_remote(publisher) && !remote.shadowed.contains_key(publisher) {
                continue;
            }
            self.publisher_link_wants(remote, publisher, |want| match wants.get_mut(&want.ssrc) {
                Some(merged) => merge_want(merged, &want),
                None => {
                    wants.insert(want.ssrc, want);
                }
            });
        }
        wants.into_values().collect()
    }

    fn publisher_link_wants(
        &self,
        remote: &ChannelRemote,
        publisher: &SessionKey,
        mut visit: impl FnMut(LinkWant),
    ) {
        let (Some(session), Some(subscribers)) = (
            self.sessions.get(publisher),
            self.sinks.selections.get(publisher),
        ) else {
            return;
        };
        let direct = remote.direct_video.get(publisher);
        for (subscriber, selections) in subscribers {
            let Some(viewer) = self.sessions.get(subscriber) else {
                continue;
            };
            if !viewer.can_receive() || remote.is_remote(subscriber) {
                continue;
            }
            let class = self.qos_class(subscriber).get();
            selection_link_wants(session, selections, class, direct, &mut visit);
        }
    }

    pub(super) fn subscriber_link_wants(&self, subscriber: &SessionKey) -> Vec<LinkWant> {
        let Some(viewer) = self.sessions.get(subscriber) else {
            return Vec::new();
        };
        if !viewer.can_receive() {
            return Vec::new();
        }
        let class = self.qos_class(subscriber).get();
        let mut wants: BTreeMap<u32, LinkWant> = BTreeMap::new();
        for (publisher, subscribers) in &self.sinks.selections {
            let (Some(session), Some(selections)) =
                (self.sessions.get(publisher), subscribers.get(subscriber))
            else {
                continue;
            };
            if publisher == subscriber {
                continue;
            }
            selection_link_wants(session, selections, class, None, &mut |want| match wants
                .get_mut(&want.ssrc)
            {
                Some(merged) => merge_want(merged, &want),
                None => {
                    wants.insert(want.ssrc, want);
                }
            });
        }
        wants.into_values().collect()
    }

    fn old_link_path_serves(&self, publisher: &SessionKey) -> bool {
        let Some(remote) = self.remote.as_deref() else {
            return false;
        };
        let mut serves = false;
        self.publisher_link_wants(remote, publisher, |_| serves = true);
        serves
    }

    pub(super) fn link_egress_report(&self, now: Instant) -> Vec<(ReportedVideo, QosClass)> {
        let Some(remote) = self.remote.as_deref() else {
            return Vec::new();
        };
        let mut reported = Vec::new();
        for node in remote.targets.keys() {
            let wanted: BTreeMap<u32, Option<u8>> = remote
                .router
                .wanted_by(node)
                .map(|want| (want.ssrc, want.class))
                .collect();
            if wanted.is_empty() {
                continue;
            }
            let mut publishers: BTreeMap<SessionKey, BTreeSet<TrackSource>> = BTreeMap::new();
            for ssrc in wanted.keys() {
                let Some(session) = self.sessions.get_by_ssrc(*ssrc) else {
                    continue;
                };
                if remote.is_remote(&session.key) {
                    continue;
                }
                let Some((source, _)) = Self::link_layer_quality(session, *ssrc) else {
                    continue;
                };
                publishers
                    .entry(session.key.clone())
                    .or_default()
                    .insert(source);
            }
            for (publisher, sources) in publishers {
                let Some(session) = self.sessions.get(&publisher) else {
                    continue;
                };
                for source in sources {
                    let Some(video) =
                        GuardedVideo::new(publisher.clone(), link_subscriber(node), source)
                    else {
                        continue;
                    };
                    let layers: Vec<&VideoLayer> = session
                        .video_layers_for(source)
                        .iter()
                        .filter(|layer| layer.active)
                        .collect();
                    let mut qualities: Vec<u8> = layers.iter().map(|layer| layer.quality).collect();
                    qualities.sort_unstable_by(|left, right| right.cmp(left));
                    qualities.dedup();
                    let layer_rates_bps: Vec<u64> = qualities
                        .iter()
                        .map(|quality| {
                            layers
                                .iter()
                                .find(|layer| layer.quality == *quality)
                                .map_or(0, |layer| self.observed_link_rate_bps(layer.ssrc, now))
                        })
                        .collect();
                    let sent: Vec<&&VideoLayer> = layers
                        .iter()
                        .filter(|layer| wanted.contains_key(&layer.ssrc))
                        .collect();
                    let mut served = LinkSubscriptionClass::new();
                    for layer in session.video_layers_for(source) {
                        if let Some(Some(class)) = wanted.get(&layer.ssrc) {
                            served.set(&layer.ssrc.to_string(), QosClass::clamped(*class));
                        }
                    }
                    let top = sent.iter().map(|layer| layer.quality).max();
                    let layer_index = top
                        .and_then(|top| qualities.iter().position(|quality| *quality == top))
                        .unwrap_or(0);
                    let rate_bps = sent
                        .iter()
                        .map(|layer| self.observed_link_rate_bps(layer.ssrc, now))
                        .fold(0, u64::saturating_add);
                    reported.push((
                        ReportedVideo {
                            video,
                            layers: u8::try_from(qualities.len().max(1)).unwrap_or(u8::MAX),
                            layer_index: u8::try_from(layer_index).unwrap_or(0),
                            rate_bps,
                            layer_rates_bps,
                        },
                        served.class().max(self.qos_class(&publisher)),
                    ));
                }
            }
        }
        reported
    }

    fn observed_link_rate_bps(&self, ssrc: u32, now: Instant) -> u64 {
        self.tracking
            .layer_rates
            .get(&ssrc)
            .and_then(|rate| rate.estimate(now))
            .map_or(0, u64::from)
    }
}

fn selection_link_wants(
    session: &Session,
    selections: &[LayerSelection],
    class: u8,
    direct: Option<&HashSet<u32>>,
    visit: &mut impl FnMut(LinkWant),
) {
    for selection in selections {
        let quality = u8::try_from(selection.quality.min(100)).unwrap_or(100);
        let layers = session.video_layers_for(selection.source);
        let lowest = layers.iter().map(|layer| layer.quality).min();
        for layer in layers {
            if !layer.active
                || (layer.quality > quality && Some(layer.quality) != lowest)
                || direct.is_some_and(|keyed| keyed.contains(&layer.ssrc))
            {
                continue;
            }
            visit(LinkWant {
                ssrc: layer.ssrc,
                max_pixels: pixel_bound(selection.pixel_count),
                quality: layer.quality,
                focus: quality >= 100,
                class: Some(class),
            });
        }
    }
}
