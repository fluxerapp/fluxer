// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::Arc;

use fluxer_voice_protocol::codec::contract::{VideoPayloadMapping, VoiceCodecMappings};
use fluxer_voice_protocol::media_contract::RTP_AUDIO_RED_PAYLOAD_TYPE;
use fluxer_voice_protocol::signalling::{VOICE_CAMERA_BACKUP_RID, VOICE_RTP_RID_BYTES_MAX};
use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;

use bytes::Bytes;
use fluxer_voice_protocol::rtp::red::{build_audio_red, parse_audio_red};
use fluxer_voice_protocol::video_inspect::{
    DaveConformance, InspectScratch, KeyframeKind, packet_keyframe_kind, packet_layering,
    parse_dave_frame_trailer,
};

use crate::sfu::dave_seal::{DaveSealClock, DaveSealFrame, DaveSealHolds};
use crate::sfu::ingress_limit::{
    AbuseTracker, AssignedStreamCeiling, AssignedStreamLimit, AssignedStreamPacket, IngressCaps,
    IngressDecision, IngressLimiter, LendingRates, SourceCreditPool,
};
use crate::sfu::ingress_qos::{
    AudioRedCheck, FramePacket, KEYFRAME_NOT_KEY_CHARGE_FACTOR, LayerGrantSize, ResolutionOutcome,
    SessionIngressQos, SourceQosLevel, packet_dave_nonce, qos_source_index,
};
use crate::sfu::media_write_epoch::MediaWriteBarrier;
use crate::sfu::qos::SessionContention;
use crate::sfu::transport_quic::QuicHandle;

pub const EGRESS_STREAMS_MAX: usize = 5;
pub const SESSION_ALIASES_MAX: usize = 1 + VIDEO_LAYERS_MAX * 2 * 2;
pub const SESSION_ROUTING_SSRCS_MAX: usize = SESSION_ALIASES_MAX + 2;

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SessionKey {
    pub user_id: Arc<str>,
    pub session_id: Arc<str>,
}

impl SessionKey {
    pub fn new(user_id: impl Into<Arc<str>>, session_id: impl Into<Arc<str>>) -> Self {
        let user_id = user_id.into();
        let session_id = session_id.into();
        assert!(!user_id.is_empty());
        assert!(!session_id.is_empty());
        Self {
            user_id,
            session_id,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum TrackSource {
    Mic,
    Camera,
    ScreenVideo,
    ScreenAudio,
    Rtx,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct SessionPermissions {
    pub publish_mic: bool,
    pub publish_camera: bool,
    pub publish_screen: bool,
    pub receive: bool,
}

impl SessionPermissions {
    pub fn can_publish(self, source: TrackSource) -> bool {
        match source {
            TrackSource::Mic => self.publish_mic,
            TrackSource::Camera => self.publish_camera,
            TrackSource::ScreenVideo | TrackSource::ScreenAudio => self.publish_screen,
            TrackSource::Rtx => false,
        }
    }
}

const TRACK_SOURCE_WIRE_NAMES: [(TrackSource, &str); 4] = [
    (TrackSource::Mic, "mic"),
    (TrackSource::Camera, "camera"),
    (TrackSource::ScreenVideo, "screen"),
    (TrackSource::ScreenAudio, "screenAudio"),
];

impl TrackSource {
    pub fn from_wire(name: &str) -> Option<Self> {
        TRACK_SOURCE_WIRE_NAMES
            .iter()
            .find(|(_, wire)| *wire == name)
            .map(|(source, _)| *source)
    }

    pub fn is_video(self) -> bool {
        matches!(self, TrackSource::Camera | TrackSource::ScreenVideo)
    }

    pub fn sealed_by_call_group(self) -> bool {
        matches!(self, TrackSource::Mic | TrackSource::Camera)
    }

    pub fn is_audio(self) -> bool {
        matches!(self, TrackSource::Mic | TrackSource::ScreenAudio)
    }

    pub fn wire_name(self) -> Option<&'static str> {
        TRACK_SOURCE_WIRE_NAMES
            .iter()
            .find(|(source, _)| *source == self)
            .map(|(_, wire)| *wire)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MediaCodec {
    Opus,
    Video(VideoRtpCodec),
}

impl MediaCodec {
    pub fn from_name(name: &str) -> Option<Self> {
        if name == "opus" {
            return Some(MediaCodec::Opus);
        }
        VideoRtpCodec::from_protocol_name(name).map(Self::Video)
    }

    pub fn is_video(self) -> bool {
        matches!(self, Self::Video(_))
    }

    pub const fn video_rtp_codec(self) -> Option<VideoRtpCodec> {
        match self {
            Self::Opus => None,
            Self::Video(codec) => Some(codec),
        }
    }
}

pub fn screen_audio_ssrc(base_ssrc: u32) -> u32 {
    assert!(base_ssrc != 0);
    base_ssrc.checked_add(1).unwrap_or(base_ssrc - 1)
}

#[derive(Debug, Clone, Copy, Default)]
pub struct DeclaredSsrcs {
    pub audio: u32,
    pub video: u32,
    pub rtx: u32,
    pub screen_audio: u32,
    pub screen_video: u32,
}

impl DeclaredSsrcs {
    pub fn values(self) -> [u32; 5] {
        [
            self.audio,
            self.video,
            self.rtx,
            self.screen_audio,
            self.screen_video,
        ]
    }
}

pub const VIDEO_LAYERS_MAX: usize = 4;
pub const BACKUP_VIDEO_RTP_CODECS: [VideoRtpCodec; 2] = [VideoRtpCodec::H264, VideoRtpCodec::Vp8];

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LayerView {
    Primary,
    Backup,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoCodecSelection {
    pub camera: Option<VideoRtpCodec>,
    pub screen: Option<VideoRtpCodec>,
    pub backup: Option<VideoRtpCodec>,
}

fn encodable(codecs: &VoiceCodecMappings, codec: VideoRtpCodec) -> bool {
    codecs.video(codec).is_some_and(|mapping| mapping.encode)
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VideoLayerAssignment {
    pub rid: Arc<str>,
    pub ssrc: u32,
    pub rtx_ssrc: u32,
    pub quality: u8,
    pub active: bool,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
}

fn video_credit_index(source: TrackSource) -> usize {
    assert!(source.is_video());
    usize::from(source == TrackSource::ScreenVideo)
}

#[derive(Debug, Clone)]
pub struct VideoLayer {
    pub rid: Arc<str>,
    pub ssrc: u32,
    pub rtx_ssrc: u32,
    pub quality: u8,
    pub active: bool,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
    limit: AssignedStreamLimit,
}

impl VideoLayer {
    pub fn granted_bitrate_bps(&self) -> u32 {
        self.limit.granted().max_bitrate_bps
    }

    pub fn policed(&self) -> bool {
        self.limit.headroom_percent() < crate::sfu::ingress_limit::ASSIGNED_RATE_HEADROOM_PERCENT
    }

    pub fn new(assignment: VideoLayerAssignment, now: std::time::Instant) -> Self {
        let VideoLayerAssignment {
            rid,
            ssrc,
            rtx_ssrc,
            quality,
            active,
            max_bitrate_bps,
            max_framerate,
        } = assignment;
        assert!(!rid.is_empty());
        assert!(rid.len() <= VOICE_RTP_RID_BYTES_MAX);
        assert!(ssrc != 0);
        assert!(rtx_ssrc != ssrc);
        assert!(max_bitrate_bps > 0);
        assert!(max_framerate > 0);
        let limit = AssignedStreamLimit::new(
            AssignedStreamCeiling {
                max_bitrate_bps,
                max_framerate,
            },
            now,
        );
        Self {
            rid,
            ssrc,
            rtx_ssrc,
            quality,
            active,
            max_bitrate_bps,
            max_framerate,
            limit,
        }
    }
}

impl VideoLayer {
    pub fn granted(&self) -> AssignedStreamCeiling {
        self.limit.granted()
    }
}

#[derive(Debug, Clone, Copy)]
pub struct VideoIngressPacket<'a> {
    pub ssrc: u32,
    pub payload_type: u8,
    pub timestamp: u32,
    pub sequence: u16,
    pub marker: bool,
    pub frame_start: bool,
    pub keyframe_start: bool,
    pub keyframe_stream: bool,
    pub relayed: bool,
    pub breach_exempt: bool,
    pub payload: &'a [u8],
    pub bytes: u64,
    pub now: std::time::Instant,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VideoIngressReason {
    Admitted,
    UnknownLayer,
    Shed,
    Policed,
    KeyframeOffStream,
    HiddenFrame,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoIngressVerdict {
    pub decision: IngressDecision,
    pub reason: VideoIngressReason,
    pub gross_overrun: bool,
    pub newer_nonce: bool,
    pub closed_by_marker: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct QosLayerGrant {
    pub ssrc: u32,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
    pub max_pixels: u64,
    pub max_long_edge: u32,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct QosAudioGrant {
    pub mic_bps: u32,
    pub screen_audio_bps: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct QosSourceLevel {
    pub source: TrackSource,
    pub level: Option<u8>,
    pub shed_layers: Option<u8>,
    pub pace_permille: Option<u16>,
    pub thin_framerate: Option<u32>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SessionQosUpdate {
    pub layers: Vec<QosLayerGrant>,
    pub audio: Option<QosAudioGrant>,
    pub levels: Vec<QosSourceLevel>,
    pub grace_until: Option<std::time::Instant>,
    pub deny: Option<u8>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KeyframeStreamVerdict {
    Key,
    NotKey,
    Unknown,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct KeyframeInspection {
    pub verdict: KeyframeStreamVerdict,
    pub conformance: Option<DaveConformance>,
    pub resolution: Option<ResolutionOutcome>,
}

impl KeyframeInspection {
    const UNKNOWN: Self = Self {
        verdict: KeyframeStreamVerdict::Unknown,
        conformance: None,
        resolution: None,
    };
}

#[derive(Debug, Clone, Copy, Default)]
pub struct EgressStreamStats {
    pub packet_count: u32,
    pub octet_count: u32,
    pub last_rtp_timestamp: u32,
    pub last_packet_at: Option<std::time::Instant>,
}

pub struct Session {
    pub key: SessionKey,
    pub generation: u64,
    pub permissions_generation: u64,
    pub permissions: SessionPermissions,
    pub base_ssrc: u32,
    pub quic: Option<QuicHandle>,
    pub quic_bound_at: Option<std::time::Instant>,
    pub ssrcs: DeclaredSsrcs,
    pub video_layers: HashMap<TrackSource, Vec<VideoLayer>>,
    pub sfu_assigned_ssrcs: bool,
    camera_backup: Option<VideoLayer>,
    pub screen_audio_claimed: bool,
    codec_map: Option<VoiceCodecMappings>,
    selected_video_codec: Option<VideoRtpCodec>,
    selected_screen_codec: Option<VideoRtpCodec>,
    backup_video_codec: Option<VideoRtpCodec>,
    pub egress_stats: HashMap<TrackSource, EgressStreamStats>,
    pub ingress_limit: IngressLimiter,
    pub abuse_tracker: AbuseTracker,
    pub qos: SessionIngressQos,
    pub contention: SessionContention,
    camera_bucket_stale: bool,
    camera_bucket_due: Option<std::time::Instant>,
    video_credit: [SourceCreditPool; 2],
    inspect_scratch: Option<Box<InspectScratch>>,
    pub dave_seal: DaveSealClock,
    pub dave_holds: DaveSealHolds,
    pub speaking_active: bool,
    pub(super) speaking_priority: bool,
    pub speaking_grace_until: Option<std::time::Instant>,
}

pub struct SessionAdmission {
    pub key: SessionKey,
    pub generation: u64,
    pub permissions_generation: u64,
    pub permissions: SessionPermissions,
    pub base_ssrc: u32,
}

#[derive(Debug, Clone, Copy)]
pub struct AudioIngressPacket<'a> {
    pub ssrc: u32,
    pub payload_type: u8,
    pub timestamp: u32,
    pub payload: &'a [u8],
}

pub struct SessionPermissionUpdate {
    pub session_generation: u64,
    pub permissions_generation: u64,
    pub permissions: SessionPermissions,
    pub dave_executed_at: Option<std::time::Instant>,
}

impl Session {
    pub fn new(admission: SessionAdmission, ingress_caps: IngressCaps) -> Self {
        Self::new_at(admission, ingress_caps, crate::clock::now())
    }

    pub fn new_at(
        admission: SessionAdmission,
        ingress_caps: IngressCaps,
        now: std::time::Instant,
    ) -> Self {
        let SessionAdmission {
            key,
            generation,
            permissions_generation,
            permissions,
            base_ssrc,
        } = admission;
        assert!(base_ssrc != 0);
        let ssrcs = DeclaredSsrcs {
            audio: base_ssrc,
            ..Default::default()
        };
        Self {
            key,
            generation,
            permissions_generation,
            permissions,
            base_ssrc,
            quic: None,
            quic_bound_at: None,
            ssrcs,
            video_layers: HashMap::new(),
            sfu_assigned_ssrcs: false,
            camera_backup: None,
            screen_audio_claimed: false,
            codec_map: None,
            selected_video_codec: None,
            selected_screen_codec: None,
            backup_video_codec: None,
            egress_stats: HashMap::new(),
            ingress_limit: IngressLimiter::with_caps(ingress_caps, now),
            abuse_tracker: AbuseTracker::new(now),
            qos: SessionIngressQos::default(),
            contention: SessionContention::default(),
            camera_bucket_stale: false,
            camera_bucket_due: None,
            video_credit: [SourceCreditPool::default(); 2],
            inspect_scratch: None,
            dave_seal: DaveSealClock::default(),
            dave_holds: DaveSealHolds::default(),
            speaking_active: false,
            speaking_priority: false,
            speaking_grace_until: None,
        }
    }

    pub(crate) fn attach_quic(&mut self, handle: QuicHandle) -> Option<MediaWriteBarrier> {
        let initial_barrier = handle.set_receive_enabled(self.can_receive());
        assert!(initial_barrier.is_none());
        self.quic
            .replace(handle)
            .and_then(|previous| previous.shutdown())
    }

    pub(crate) fn bind_quic(
        &mut self,
        handle: QuicHandle,
        now: std::time::Instant,
    ) -> Option<MediaWriteBarrier> {
        let barrier = self.attach_quic(handle);
        self.quic_bound_at = Some(now);
        barrier
    }

    pub fn is_connected(&self) -> bool {
        self.quic.is_some()
    }

    pub fn source_for_ssrc(&self, ssrc: u32) -> Option<TrackSource> {
        if ssrc == 0 {
            return None;
        }
        if ssrc == self.ssrcs.screen_audio {
            return Some(TrackSource::ScreenAudio);
        }
        if ssrc == self.ssrcs.audio {
            return Some(TrackSource::Mic);
        }
        if ssrc == self.base_ssrc {
            return Some(TrackSource::Mic);
        }
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            for layer in self.all_video_layers(source) {
                if ssrc == layer.ssrc {
                    return Some(source);
                }
                if ssrc == layer.rtx_ssrc {
                    return Some(TrackSource::Rtx);
                }
            }
        }
        if ssrc == self.ssrcs.video {
            return Some(TrackSource::Camera);
        }
        if ssrc == self.ssrcs.screen_video {
            return Some(TrackSource::ScreenVideo);
        }
        if ssrc == self.ssrcs.rtx {
            return Some(TrackSource::Rtx);
        }
        None
    }

    pub fn can_publish(&self, source: TrackSource) -> bool {
        self.permissions.can_publish(source)
    }

    pub fn can_receive(&self) -> bool {
        self.permissions.receive
    }

    pub fn update_permissions(
        &mut self,
        permissions_generation: u64,
        permissions: SessionPermissions,
    ) -> Result<bool, SessionError> {
        if permissions_generation < self.permissions_generation {
            return Err(SessionError::StalePermissionsGeneration);
        }
        if permissions_generation == self.permissions_generation {
            return if permissions == self.permissions {
                Ok(false)
            } else {
                Err(SessionError::PermissionsGenerationConflict)
            };
        }
        self.permissions_generation = permissions_generation;
        self.permissions = permissions;
        if !permissions.publish_mic {
            self.speaking_active = false;
            self.speaking_priority = false;
            self.speaking_grace_until = None;
            self.egress_stats.remove(&TrackSource::Mic);
        }
        if !permissions.publish_camera {
            self.egress_stats.remove(&TrackSource::Camera);
        }
        if !permissions.publish_screen {
            self.egress_stats.remove(&TrackSource::ScreenVideo);
            self.egress_stats.remove(&TrackSource::ScreenAudio);
        }
        Ok(true)
    }

    pub fn video_layers_for(&self, source: TrackSource) -> &[VideoLayer] {
        self.video_layers
            .get(&source)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    pub fn all_video_layers(&self, source: TrackSource) -> impl Iterator<Item = &VideoLayer> {
        let backup = match source {
            TrackSource::Camera => self.camera_backup.as_ref(),
            _ => None,
        };
        self.video_layers_for(source).iter().chain(backup)
    }

    pub fn camera_backup_layer(&self) -> Option<&VideoLayer> {
        self.camera_backup.as_ref()
    }

    pub fn has_simulcast(&self, source: TrackSource) -> bool {
        self.all_video_layers(source).count() > 1
    }

    pub fn set_video_layers(&mut self, source: TrackSource, mut layers: Vec<VideoLayer>) {
        assert!(source.is_video());
        assert!(layers.len() <= VIDEO_LAYERS_MAX);
        for layer in &layers {
            assert!(!layer.rid.is_empty());
            assert!(layer.rid.len() <= VOICE_RTP_RID_BYTES_MAX);
            assert!(layer.ssrc != 0);
            assert!(layer.rtx_ssrc != layer.ssrc);
            assert!(layer.max_bitrate_bps > 0);
            assert!(layer.max_framerate > 0);
        }
        self.sfu_assigned_ssrcs = true;
        if source == TrackSource::Camera {
            let backup = layers
                .iter()
                .position(|layer| layer.rid.as_ref() == VOICE_CAMERA_BACKUP_RID);
            self.camera_backup = backup.map(|index| layers.remove(index));
            assert!(
                layers
                    .iter()
                    .all(|layer| layer.rid.as_ref() != VOICE_CAMERA_BACKUP_RID)
            );
            assert!(self.camera_backup.is_none() || !layers.is_empty());
        }
        if layers.is_empty() {
            self.video_layers.remove(&source);
        } else {
            self.video_layers.insert(source, layers);
        }
        self.video_credit[video_credit_index(source)] = SourceCreditPool::default();
        if source == TrackSource::Camera {
            self.camera_bucket_stale = true;
        }
        let live: Vec<u32> = [TrackSource::Camera, TrackSource::ScreenVideo]
            .into_iter()
            .flat_map(|source| self.all_video_layers(source).map(|layer| layer.ssrc))
            .collect();
        self.qos.retain_layers(|ssrc| live.contains(&ssrc));
    }

    fn camera_policed_sum(&self, now: std::time::Instant) -> (u64, Option<std::time::Instant>) {
        let mut sum = 0u64;
        let mut due: Option<std::time::Instant> = None;
        for layer in self.all_video_layers(TrackSource::Camera) {
            if self
                .qos
                .layers
                .get(&layer.ssrc)
                .is_some_and(|ingress| ingress.shed)
            {
                continue;
            }
            sum = sum.saturating_add(u64::from(layer.limit.policed_at(now).max_bitrate_bps));
            if let Some(until) = layer.limit.grace_until(now) {
                due = Some(due.map_or(until, |due| due.min(until)));
            }
        }
        (sum, due)
    }

    pub fn settle_camera_bucket(&mut self, now: std::time::Instant) {
        let due = self.camera_bucket_due.is_some_and(|due| now >= due);
        if !self.camera_bucket_stale && !due {
            return;
        }
        let (sum, next_due) = self.camera_policed_sum(now);
        self.ingress_limit.derive_camera_bucket(sum, now);
        self.camera_bucket_stale = false;
        self.camera_bucket_due = next_due;
    }

    fn video_lending_rates(&self, source: TrackSource) -> LendingRates {
        self.all_video_layers(source)
            .filter(|layer| {
                !self
                    .qos
                    .layers
                    .get(&layer.ssrc)
                    .is_some_and(|ingress| ingress.shed)
            })
            .fold(LendingRates::NONE, |rates, layer| {
                rates.plus(layer.limit.lending_rates())
            })
    }

    pub fn video_ingress_shed(&self, ssrc: u32) -> bool {
        let source = [TrackSource::Camera, TrackSource::ScreenVideo]
            .into_iter()
            .find(|source| {
                self.all_video_layers(*source)
                    .any(|layer| layer.ssrc == ssrc)
            });
        source.is_some_and(|source| {
            self.qos.paused(source)
                || self.qos.denies(source)
                || self
                    .qos
                    .layers
                    .get(&ssrc)
                    .is_some_and(|ingress| ingress.shed)
        })
    }

    pub fn primary_layer(&self, source: TrackSource) -> Option<&VideoLayer> {
        let layers = self.video_layers.get(&source)?;
        let active = layers
            .iter()
            .filter(|layer| layer.active)
            .max_by_key(|layer| layer.quality);
        if active.is_some() {
            return active;
        }
        layers.iter().max_by_key(|layer| layer.quality)
    }

    pub fn primary_rid(&self, source: TrackSource) -> Option<Arc<str>> {
        self.primary_layer(source).map(|layer| layer.rid.clone())
    }

    pub fn layer_by_rid(&self, source: TrackSource, rid: &str) -> Option<&VideoLayer> {
        self.all_video_layers(source)
            .find(|layer| layer.rid.as_ref() == rid)
    }

    pub fn layer_egress_ssrc(&self, source: TrackSource, rid: &str) -> Option<u32> {
        self.layer_by_rid(source, rid)
            .map(|layer| layer.ssrc)
            .filter(|ssrc| *ssrc != 0)
    }

    pub fn layer_rid_for_ssrc(&self, ssrc: u32) -> Option<(TrackSource, Arc<str>)> {
        if ssrc == 0 {
            return None;
        }
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            for layer in self.all_video_layers(source) {
                if layer.ssrc == ssrc {
                    return Some((source, layer.rid.clone()));
                }
            }
        }
        None
    }

    pub fn rtx_layer_for_ssrc(&self, rtx_ssrc: u32) -> Option<(TrackSource, Arc<str>, u32)> {
        if rtx_ssrc == 0 {
            return None;
        }
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            for layer in self.all_video_layers(source) {
                if layer.rtx_ssrc == rtx_ssrc {
                    return Some((source, layer.rid.clone(), layer.ssrc));
                }
            }
        }
        None
    }

    pub fn best_active_rid_for_quality(
        &self,
        source: TrackSource,
        desired: &str,
        requested_quality: Option<u8>,
    ) -> Option<Arc<str>> {
        let layers = self.video_layers.get(&source)?;
        if layers.is_empty() {
            return None;
        }
        if requested_quality.is_none() {
            let desired_active = layers
                .iter()
                .filter(|layer| layer.active)
                .find(|layer| layer.rid.as_ref() == desired);
            if let Some(layer) = desired_active {
                return Some(layer.rid.clone());
            }
        }
        let desired_quality = layers
            .iter()
            .find(|layer| layer.rid.as_ref() == desired)
            .map(|layer| layer.quality);
        let desired_quality = requested_quality.or(desired_quality);
        if !layers.iter().any(|layer| layer.active) {
            return layers
                .iter()
                .max_by_key(|layer| layer.quality)
                .map(|layer| layer.rid.clone());
        }
        if let Some(quality) = desired_quality {
            let selected = layers
                .iter()
                .filter(|layer| layer.active)
                .filter(|layer| layer.quality <= quality)
                .max_by_key(|layer| layer.quality);
            if let Some(layer) = selected {
                return Some(layer.rid.clone());
            }
        }
        layers
            .iter()
            .filter(|layer| layer.active)
            .min_by_key(|layer| layer.quality)
            .map(|layer| layer.rid.clone())
    }

    pub fn set_layers_active(&mut self, active_rids: &[String]) -> bool {
        let mut changed = false;
        let layers = self
            .video_layers
            .values_mut()
            .flat_map(|layers| layers.iter_mut())
            .chain(self.camera_backup.as_mut());
        for layer in layers {
            let next = active_rids
                .iter()
                .any(|rid| rid.as_str() == layer.rid.as_ref());
            if layer.active != next {
                layer.active = next;
                changed = true;
            }
        }
        changed
    }

    pub fn ingress_media_ssrcs(&self) -> impl Iterator<Item = u32> + '_ {
        [self.ssrcs.audio, self.ssrcs.screen_audio]
            .into_iter()
            .filter(|ssrc| *ssrc != 0)
            .chain(
                [TrackSource::Camera, TrackSource::ScreenVideo]
                    .into_iter()
                    .flat_map(|source| self.all_video_layers(source))
                    .map(|layer| layer.ssrc),
            )
    }

    fn video_layer_mut(&mut self, ssrc: u32) -> Option<(TrackSource, &mut VideoLayer)> {
        let camera_backup = self
            .camera_backup
            .as_mut()
            .map(|layer| (TrackSource::Camera, layer));
        self.video_layers
            .iter_mut()
            .flat_map(|(source, layers)| layers.iter_mut().map(|layer| (*source, layer)))
            .chain(camera_backup)
            .find(|(_, layer)| layer.ssrc == ssrc)
    }

    pub fn codec_for_payload_type(&self, payload_type: u8) -> Option<VideoRtpCodec> {
        let codec_map = self.codec_map.as_ref()?;
        VideoRtpCodec::ALL.into_iter().find(|codec| {
            codec_map
                .video(*codec)
                .is_some_and(|mapping| mapping.media_payload_type == payload_type)
        })
    }

    fn keyframe_stream_negotiated(&self) -> bool {
        self.quic
            .as_ref()
            .is_some_and(QuicHandle::keyframe_stream_negotiated)
    }

    pub fn charge_video_ingress(&mut self, packet: VideoIngressPacket<'_>) -> VideoIngressVerdict {
        let VideoIngressPacket {
            ssrc,
            payload_type,
            timestamp,
            sequence,
            marker,
            frame_start,
            keyframe_start,
            keyframe_stream,
            relayed,
            breach_exempt,
            payload,
            bytes,
            now,
        } = packet;
        let codec = self.codec_for_payload_type(payload_type);
        let off_stream_checked = !keyframe_stream && !relayed && self.keyframe_stream_negotiated();
        let Some(source) = self.video_layer_mut(ssrc).map(|(source, _)| source) else {
            return VideoIngressVerdict {
                decision: IngressDecision::Drop,
                reason: VideoIngressReason::UnknownLayer,
                gross_overrun: false,
                newer_nonce: false,
                closed_by_marker: false,
            };
        };
        let paused = self.qos.paused(source) || self.qos.denies(source);
        let ingress = self.qos.layer_mut(source, ssrc);
        ingress.frames.add_frame_bytes(frame_start, payload.len());
        let nonce =
            packet_dave_nonce(payload, ingress.frames.frame_bytes()).map(|(nonce, _)| nonce);
        if source.sealed_by_call_group()
            && let Some(nonce) = nonce
        {
            self.dave_seal.observe_packet(
                source,
                DaveSealFrame {
                    ssrc,
                    timestamp,
                    nonce,
                },
                now,
            );
        }
        let ingress = self.qos.layer_mut(source, ssrc);
        let observation = ingress.frames.observe(FramePacket {
            timestamp,
            frame_start,
            marker,
            sequence,
            nonce,
            now,
        });
        let layering = codec
            .filter(|_| frame_start)
            .map(|codec| packet_layering(codec, payload));
        if let Some(layering) = layering {
            ingress.record_layering(layering);
        }
        ingress
            .temporal_bytes
            .observe(frame_start, layering, payload.len(), now);
        let shed = paused || ingress.shed;
        let off_stream = off_stream_checked
            && frame_start
            && codec.is_some_and(|codec| packet_keyframe_kind(codec, payload) == KeyframeKind::Key);
        if off_stream {
            ingress.keyframe_violations = ingress.keyframe_violations.saturating_add(1);
        }
        if !keyframe_stream && let Some(codec) = codec {
            self.observe_parameter_sets(ssrc, source, codec, payload);
        }
        if !breach_exempt {
            self.qos.meter(source, bytes, now);
        }
        let credit_index = video_credit_index(source);
        let mut pool = self.video_credit[credit_index];
        pool.lend(self.video_lending_rates(source), now);
        let (_, layer) = self
            .video_layer_mut(ssrc)
            .expect("video layer resolved above");
        let (decision, reason, gross_overrun) = if shed {
            layer.limit.refuse_frame(timestamp);
            let gross_overrun = layer.limit.observe_overrun(bytes, breach_exempt, now);
            (
                IngressDecision::Shed,
                VideoIngressReason::Shed,
                gross_overrun,
            )
        } else if off_stream {
            layer.limit.refuse_frame(timestamp);
            (
                IngressDecision::Police,
                VideoIngressReason::KeyframeOffStream,
                false,
            )
        } else {
            let verdict = layer.limit.charge(
                AssignedStreamPacket {
                    bytes,
                    timestamp,
                    frame_start,
                    keyframe_start,
                    breach_exempt,
                    now,
                },
                &mut pool,
            );
            if !verdict.decision.admitted() {
                (
                    verdict.decision,
                    VideoIngressReason::Policed,
                    verdict.gross_overrun,
                )
            } else if observation.hidden_frame
                && !layer.limit.charge_hidden_frame(timestamp, now).admitted()
            {
                (
                    IngressDecision::Police,
                    VideoIngressReason::HiddenFrame,
                    verdict.gross_overrun,
                )
            } else {
                (
                    IngressDecision::Allow,
                    VideoIngressReason::Admitted,
                    verdict.gross_overrun,
                )
            }
        };
        self.video_credit[credit_index] = pool;
        if frame_start || observation.hidden_frame {
            self.qos
                .layer_mut(source, ssrc)
                .frames
                .record_frame(decision, now);
        }
        VideoIngressVerdict {
            decision,
            reason,
            gross_overrun,
            newer_nonce: observation.newer_nonce,
            closed_by_marker: observation.closed_by_marker,
        }
    }

    fn observe_parameter_sets(
        &mut self,
        ssrc: u32,
        source: TrackSource,
        codec: VideoRtpCodec,
        payload: &[u8],
    ) {
        if !has_parameter_sets(codec, payload) {
            return;
        }
        let scratch = self
            .inspect_scratch
            .get_or_insert_with(|| Box::new(InspectScratch::new()));
        self.qos
            .layer_mut(source, ssrc)
            .inspector(codec)
            .inspect(scratch, std::iter::once(payload));
    }

    pub fn inspect_keyframe_stream_frame<'a>(
        &mut self,
        ssrc: u32,
        payload_type: u8,
        timestamp: u32,
        payloads: impl IntoIterator<Item = &'a [u8]>,
        frame_bytes: u64,
        now: std::time::Instant,
    ) -> KeyframeInspection {
        let Some(codec) = self.codec_for_payload_type(payload_type) else {
            return KeyframeInspection::UNKNOWN;
        };
        let Some(source) = self.video_layer_mut(ssrc).map(|(source, _)| source) else {
            return KeyframeInspection::UNKNOWN;
        };
        let scratch = self
            .inspect_scratch
            .get_or_insert_with(|| Box::new(InspectScratch::new()));
        let ingress = self.qos.layer_mut(source, ssrc);
        let inspection = ingress.inspector(codec).inspect(scratch, payloads);
        ingress.record_inspection(&inspection);
        if source.sealed_by_call_group()
            && let Some(trailer) = inspection.trailer
        {
            self.dave_seal.observe_stream_frame(
                source,
                DaveSealFrame {
                    ssrc,
                    timestamp,
                    nonce: trailer.nonce,
                },
                now,
            );
        }
        let ingress = self.qos.layer_mut(source, ssrc);
        let resolution = ingress.resolution_outcome(inspection.resolution);
        let verdict = match inspection.keyframe {
            KeyframeKind::Key => KeyframeStreamVerdict::Key,
            KeyframeKind::Delta => KeyframeStreamVerdict::NotKey,
            KeyframeKind::Unknown => KeyframeStreamVerdict::Unknown,
        };
        if verdict == KeyframeStreamVerdict::NotKey {
            ingress.keyframe_violations = ingress.keyframe_violations.saturating_add(1);
            let penalty = frame_bytes.saturating_mul(KEYFRAME_NOT_KEY_CHARGE_FACTOR);
            if let Some((_, layer)) = self.video_layer_mut(ssrc) {
                layer.limit.charge_penalty(penalty, now);
            }
            let rates = self.video_lending_rates(source);
            let pool = &mut self.video_credit[video_credit_index(source)];
            pool.lend(rates, now);
            pool.charge_penalty(penalty);
        }
        KeyframeInspection {
            verdict,
            conformance: Some(inspection.conformance),
            resolution: Some(resolution),
        }
    }

    pub fn charge_audio_ingress(
        &mut self,
        source: TrackSource,
        packet: AudioIngressPacket<'_>,
        now: std::time::Instant,
    ) -> IngressDecision {
        let AudioIngressPacket {
            ssrc,
            payload_type,
            timestamp,
            payload,
        } = packet;
        assert!(source.is_audio());
        if self.qos.denies(source) {
            return IngressDecision::Shed;
        }
        let primary = self.audio_primary(payload_type, payload);
        let trailer = parse_dave_frame_trailer(primary);
        if source.sealed_by_call_group()
            && let Some(trailer) = trailer
        {
            self.dave_seal.observe_packet(
                source,
                DaveSealFrame {
                    ssrc,
                    timestamp,
                    nonce: trailer.nonce,
                },
                now,
            );
        }
        let trailer_bytes = trailer.map_or(0, |trailer| usize::from(trailer.supplemental_bytes));
        let codec_bytes = primary.len().saturating_sub(trailer_bytes);
        self.qos.meter(
            source,
            u64::try_from(payload.len()).expect("audio payload length fits u64"),
            now,
        );
        self.qos
            .audio_mut(source)
            .expect("audio source has an audio policer")
            .police(
                u64::try_from(codec_bytes).expect("audio codec bytes fit u64"),
                now,
            )
    }

    fn audio_primary<'a>(&self, payload_type: u8, payload: &'a [u8]) -> &'a [u8] {
        let Some(opus) = self.opus_payload_type() else {
            return payload;
        };
        if payload_type != RTP_AUDIO_RED_PAYLOAD_TYPE || opus == RTP_AUDIO_RED_PAYLOAD_TYPE {
            return payload;
        }
        fluxer_voice_protocol::rtp::red::audio_red_primary_offset(payload, opus)
            .ok()
            .and_then(|offset| payload.get(offset..))
            .unwrap_or(payload)
    }

    pub fn strip_unmatched_red(
        &mut self,
        source: TrackSource,
        timestamp: u32,
        payload_type: u8,
        payload: &Bytes,
    ) -> Option<Bytes> {
        assert!(source.is_audio());
        let opus = self.opus_payload_type()?;
        if payload_type != RTP_AUDIO_RED_PAYLOAD_TYPE || opus == RTP_AUDIO_RED_PAYLOAD_TYPE {
            return None;
        }
        let parsed = parse_audio_red(payload.clone(), opus).ok()?;
        let audio = self.qos.audio_mut(source)?;
        let Some(redundant) = parsed.redundant.as_ref() else {
            audio.redundancy_matches_primary_only(timestamp, parsed.primary.len());
            return None;
        };
        let keep = audio.redundancy_matches(AudioRedCheck {
            timestamp,
            primary_len: parsed.primary.len(),
            redundant_len: redundant.len(),
        });
        if keep {
            return None;
        }
        build_audio_red(opus, &parsed.primary, None).ok()
    }

    pub fn apply_qos(&mut self, update: SessionQosUpdate, now: std::time::Instant) {
        let SessionQosUpdate {
            layers,
            audio,
            levels,
            grace_until,
            deny,
        } = update;
        if let Some(deny) = deny {
            self.qos.deny = deny;
        }
        for update in levels {
            if let Some(index) = qos_source_index(update.source) {
                let current = self.qos.levels[index];
                self.qos.levels[index] = SourceQosLevel {
                    level: update.level.unwrap_or(current.level),
                    shed_layers: update.shed_layers.unwrap_or(current.shed_layers),
                    pace_permille: update.pace_permille.unwrap_or(current.pace_permille),
                    thin_framerate: update.thin_framerate.unwrap_or(current.thin_framerate),
                };
            }
        }
        for grant in layers {
            let Some((source, layer)) = self.video_layer_mut(grant.ssrc) else {
                continue;
            };
            if grant.max_bitrate_bps > 0 && grant.max_framerate > 0 {
                layer.limit.regrant(
                    AssignedStreamCeiling {
                        max_bitrate_bps: grant.max_bitrate_bps,
                        max_framerate: grant.max_framerate,
                    },
                    grace_until,
                    now,
                );
            }
            let ingress = self.qos.layer_mut(source, grant.ssrc);
            ingress.size = LayerGrantSize {
                max_pixels: grant.max_pixels,
                max_long_edge: grant.max_long_edge,
            };
            ingress.granted_zero = grant.max_bitrate_bps == 0 || grant.max_framerate == 0;
        }
        self.mark_shed_layers();
        if let Some(audio) = audio {
            self.qos.mic.set_cap(audio.mic_bps, grace_until, now);
            self.qos
                .screen_audio
                .set_cap(audio.screen_audio_bps, grace_until, now);
        }
        self.camera_bucket_stale = true;
        self.settle_camera_bucket(now);
        self.qos.applied = true;
    }

    fn mark_shed_layers(&mut self) {
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            let shed_top = usize::from(self.qos.level(source).shed_layers);
            let mut ranked: Vec<(u8, u32)> = self
                .all_video_layers(source)
                .map(|layer| (layer.quality, layer.ssrc))
                .collect();
            ranked.sort_unstable_by(|left, right| right.cmp(left));
            for (index, (_, ssrc)) in ranked.into_iter().enumerate() {
                let ingress = self.qos.layer_mut(source, ssrc);
                ingress.shed = ingress.granted_zero || index < shed_top;
            }
        }
    }

    pub fn set_ingress_headroom(
        &mut self,
        source: TrackSource,
        ssrc: Option<u32>,
        headroom_percent: u64,
        now: std::time::Instant,
    ) -> bool {
        let ssrcs: Vec<u32> = self
            .all_video_layers(source)
            .map(|layer| layer.ssrc)
            .filter(|layer_ssrc| ssrc.is_none_or(|ssrc| ssrc == *layer_ssrc))
            .collect();
        for layer_ssrc in &ssrcs {
            if let Some((_, layer)) = self.video_layer_mut(*layer_ssrc) {
                layer.limit.set_headroom_percent(headroom_percent, now);
            }
        }
        !ssrcs.is_empty()
    }

    pub fn qos_sample(
        &mut self,
        source: TrackSource,
        now: std::time::Instant,
    ) -> crate::qos::SourceSample {
        let ssrcs: Vec<u32> = self
            .all_video_layers(source)
            .map(|layer| layer.ssrc)
            .collect();
        self.qos.sample(source, &ssrcs, now)
    }

    pub fn routing_ssrcs(&self) -> Vec<u32> {
        let mut out = Vec::with_capacity(SESSION_ROUTING_SSRCS_MAX);
        append_routing_ssrc(&mut out, self.base_ssrc);
        if self.screen_audio_claimed {
            append_routing_ssrc(&mut out, screen_audio_ssrc(self.base_ssrc));
        }
        for ssrc in self.ssrcs.values() {
            append_routing_ssrc(&mut out, ssrc);
        }
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            for layer in self.all_video_layers(source) {
                append_routing_ssrc(&mut out, layer.ssrc);
                append_routing_ssrc(&mut out, layer.rtx_ssrc);
            }
        }
        assert!(out.len() <= SESSION_ROUTING_SSRCS_MAX);
        out
    }

    pub fn egress_ssrc_for(&self, source: TrackSource) -> Option<u32> {
        let ssrc = match source {
            TrackSource::Mic => self.ssrcs.audio,
            TrackSource::Camera => self.video_egress_ssrc(TrackSource::Camera, self.ssrcs.video),
            TrackSource::ScreenVideo => {
                let declared_ssrc = if self.ssrcs.screen_video != 0 {
                    self.ssrcs.screen_video
                } else {
                    self.ssrcs.video
                };
                self.video_egress_ssrc(TrackSource::ScreenVideo, declared_ssrc)
            }
            TrackSource::ScreenAudio => self.ssrcs.screen_audio,
            TrackSource::Rtx => self.rtx_egress_ssrc(),
        };
        if ssrc == 0 { None } else { Some(ssrc) }
    }

    pub fn egress_rtx_ssrc_for(&self, source: TrackSource) -> Option<u32> {
        if !source.is_video() || !self.sfu_assigned_ssrcs {
            return None;
        }
        self.primary_layer(source)
            .map(|layer| layer.rtx_ssrc)
            .filter(|ssrc| *ssrc != 0)
    }

    fn video_egress_ssrc(&self, source: TrackSource, declared_ssrc: u32) -> u32 {
        if !self.sfu_assigned_ssrcs {
            return declared_ssrc;
        }
        self.primary_layer(source).map_or(0, |layer| layer.ssrc)
    }

    fn rtx_egress_ssrc(&self) -> u32 {
        if !self.sfu_assigned_ssrcs {
            return self.ssrcs.rtx;
        }
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            match self.primary_layer(source) {
                Some(layer) if layer.rtx_ssrc != 0 => return layer.rtx_ssrc,
                Some(_) | None => {}
            }
        }
        0
    }

    pub fn payload_for(&self, source: TrackSource) -> Option<u8> {
        self.payload_for_rid(source, None)
    }

    pub fn payload_for_rid(&self, source: TrackSource, rid: Option<&str>) -> Option<u8> {
        match source {
            TrackSource::Mic | TrackSource::ScreenAudio => self.opus_payload_type(),
            TrackSource::Camera | TrackSource::ScreenVideo => self
                .video_mapping_for(source, rid)
                .map(|mapping| mapping.media_payload_type),
            TrackSource::Rtx => self
                .video_mapping_for(TrackSource::Camera, None)
                .and_then(|mapping| mapping.rtx_payload_type),
        }
    }

    pub fn opus_payload_type(&self) -> Option<u8> {
        self.codec_map
            .as_ref()
            .map(VoiceCodecMappings::opus_payload_type)
    }

    pub fn rtx_payload_for(&self, source: TrackSource) -> Option<u8> {
        if !source.is_video() {
            return None;
        }
        self.video_mapping_for(source, None)
            .and_then(|mapping| mapping.rtx_payload_type)
    }

    pub fn codec_for(&self, source: TrackSource) -> Option<MediaCodec> {
        self.codec_for_rid(source, None)
    }

    pub fn codec_for_rid(&self, source: TrackSource, rid: Option<&str>) -> Option<MediaCodec> {
        match source {
            TrackSource::Mic | TrackSource::ScreenAudio => {
                self.codec_map.as_ref().map(|_| MediaCodec::Opus)
            }
            TrackSource::Camera | TrackSource::ScreenVideo => {
                self.video_codec_for(source, rid).map(MediaCodec::Video)
            }
            TrackSource::Rtx => self.selected_video_codec.map(MediaCodec::Video),
        }
    }

    fn video_codec_for(&self, source: TrackSource, rid: Option<&str>) -> Option<VideoRtpCodec> {
        match source {
            TrackSource::Camera if rid == Some(VOICE_CAMERA_BACKUP_RID) => self.backup_video_codec,
            TrackSource::Camera => self.selected_video_codec,
            TrackSource::ScreenVideo => self.selected_screen_codec.or(self.selected_video_codec),
            TrackSource::Mic | TrackSource::ScreenAudio | TrackSource::Rtx => None,
        }
    }

    fn video_mapping_for(
        &self,
        source: TrackSource,
        rid: Option<&str>,
    ) -> Option<VideoPayloadMapping> {
        self.codec_map
            .as_ref()?
            .video(self.video_codec_for(source, rid)?)
    }

    pub fn backup_video_codec(&self) -> Option<VideoRtpCodec> {
        self.backup_video_codec
    }

    pub fn replace_codec_map(&mut self, codec_map: VoiceCodecMappings) {
        for selected in [
            &mut self.selected_video_codec,
            &mut self.selected_screen_codec,
            &mut self.backup_video_codec,
        ] {
            if selected.is_some_and(|codec| !encodable(&codec_map, codec)) {
                *selected = None;
            }
        }
        self.codec_map = Some(codec_map);
    }

    pub fn set_video_codecs(&mut self, selection: VideoCodecSelection) -> bool {
        let VideoCodecSelection {
            camera,
            screen,
            backup,
        } = selection;
        let Some(codecs) = self.codec_map.as_ref() else {
            return false;
        };
        let valid = camera.is_none_or(|codec| encodable(codecs, codec))
            && screen.is_none_or(|codec| encodable(codecs, codec))
            && backup.is_none_or(|codec| encodable(codecs, codec) && Some(codec) != camera);
        if !valid {
            return false;
        }
        self.selected_video_codec = camera;
        self.selected_screen_codec = screen.filter(|codec| Some(*codec) != camera);
        self.backup_video_codec = backup;
        true
    }

    pub fn decodes_video(&self, codec: VideoRtpCodec) -> bool {
        self.codec_map
            .as_ref()
            .and_then(|codecs| codecs.video(codec))
            .is_some_and(|mapping| mapping.decode)
    }

    pub fn video_view(&self, source: TrackSource, subscriber: &Session) -> LayerView {
        if source != TrackSource::Camera || self.camera_backup.is_none() {
            return LayerView::Primary;
        }
        let Some(primary) = self.selected_video_codec else {
            return LayerView::Primary;
        };
        if subscriber.decodes_video(primary) {
            return LayerView::Primary;
        }
        match self.backup_video_codec {
            Some(backup) if !subscriber.decodes_video(backup) => LayerView::Primary,
            _ => LayerView::Backup,
        }
    }

    pub fn default_rid(&self, source: TrackSource, view: LayerView) -> Option<Arc<str>> {
        match view {
            LayerView::Primary => self.primary_rid(source),
            LayerView::Backup => self.camera_backup.as_ref().map(|layer| layer.rid.clone()),
        }
    }

    pub fn is_unrequested_backup(&self, ssrc: u32) -> bool {
        self.backup_video_codec.is_none()
            && self
                .camera_backup
                .as_ref()
                .is_some_and(|layer| layer.ssrc == ssrc || layer.rtx_ssrc == ssrc)
    }

    pub fn ingress_payload_type_matches(
        &self,
        source: TrackSource,
        ssrc: u32,
        payload_type: u8,
    ) -> bool {
        match source {
            TrackSource::Mic | TrackSource::ScreenAudio => {
                self.opus_payload_type().is_some_and(|opus_payload_type| {
                    if payload_type == opus_payload_type {
                        return true;
                    }
                    if opus_payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE {
                        return false;
                    }
                    payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE
                })
            }
            TrackSource::Camera | TrackSource::ScreenVideo => {
                let rid = self.layer_rid_for_ssrc(ssrc).map(|(_, rid)| rid);
                self.ingress_mappings(source, rid.as_deref())
                    .any(|mapping| mapping.media_payload_type == payload_type)
            }
            TrackSource::Rtx => match self.rtx_layer_for_ssrc(ssrc) {
                Some((media_source, rid, _)) => self
                    .ingress_mappings(media_source, Some(&rid))
                    .any(|mapping| mapping.rtx_payload_type == Some(payload_type)),
                None => [TrackSource::Camera, TrackSource::ScreenVideo]
                    .into_iter()
                    .filter_map(|media_source| self.video_mapping_for(media_source, None))
                    .any(|mapping| mapping.rtx_payload_type == Some(payload_type)),
            },
        }
    }

    fn ingress_mappings(
        &self,
        source: TrackSource,
        rid: Option<&str>,
    ) -> impl Iterator<Item = VideoPayloadMapping> + '_ {
        let unrequested_backup = source == TrackSource::Camera
            && rid == Some(VOICE_CAMERA_BACKUP_RID)
            && self.backup_video_codec.is_none();
        let selected = (!unrequested_backup)
            .then(|| self.video_mapping_for(source, rid))
            .flatten();
        let backup_candidates = unrequested_backup
            .then_some(BACKUP_VIDEO_RTP_CODECS)
            .into_iter()
            .flatten()
            .filter_map(|codec| self.codec_map.as_ref()?.video(codec))
            .filter(|mapping| mapping.encode);
        selected.into_iter().chain(backup_candidates)
    }

    pub fn subscriber_payload_type(
        &self,
        source: TrackSource,
        publisher_codec: MediaCodec,
    ) -> Option<u8> {
        if source.is_audio() {
            return self.opus_payload_type();
        }
        let codec = publisher_codec.video_rtp_codec()?;
        self.codec_map
            .as_ref()?
            .video(codec)
            .filter(|mapping| mapping.decode)
            .map(|mapping| mapping.media_payload_type)
    }

    pub fn record_egress(
        &mut self,
        source: TrackSource,
        octets: u32,
        rtp_timestamp: u32,
        now: std::time::Instant,
    ) {
        assert!(octets > 0);
        assert!(self.egress_stats.len() <= EGRESS_STREAMS_MAX);
        let stats = self.egress_stats.entry(source).or_default();
        stats.packet_count = stats.packet_count.wrapping_add(1);
        stats.octet_count = stats.octet_count.wrapping_add(octets);
        stats.last_rtp_timestamp = rtp_timestamp;
        stats.last_packet_at = Some(now);
        assert!(stats.last_packet_at.is_some());
    }

    pub fn egress_stream_stats(&self, source: TrackSource) -> Option<EgressStreamStats> {
        self.egress_stats.get(&source).copied()
    }

    pub fn set_speaking(
        &mut self,
        active: bool,
        grace: std::time::Duration,
        now: std::time::Instant,
    ) -> bool {
        if !self.permissions.publish_mic {
            return self.replace_speaking_state(false, None);
        }
        if active {
            return self.replace_speaking_state(true, None);
        }
        if self.speaking_active {
            let grace_until = now
                .checked_add(grace)
                .expect("speaking grace deadline must fit monotonic time");
            return self.replace_speaking_state(false, Some(grace_until));
        }
        self.replace_speaking_state(false, None)
    }

    fn replace_speaking_state(
        &mut self,
        active: bool,
        grace_until: Option<std::time::Instant>,
    ) -> bool {
        let active_changed = self.speaking_active != active;
        let grace_changed = self.speaking_grace_until != grace_until;
        if active_changed {
            self.speaking_active = active;
            self.speaking_grace_until = grace_until;
            return true;
        }
        if grace_changed {
            self.speaking_grace_until = grace_until;
            return true;
        }
        false
    }

    pub fn arm_voice_activity(
        &mut self,
        grace: std::time::Duration,
        now: std::time::Instant,
    ) -> bool {
        if !self.permissions.publish_mic || self.speaking_active {
            return false;
        }
        let until = now
            .checked_add(grace)
            .expect("speaking grace deadline must fit monotonic time");
        if self
            .speaking_grace_until
            .is_some_and(|current| current >= until)
        {
            return false;
        }
        self.speaking_grace_until = Some(until);
        true
    }

    pub fn mic_audio_allowed(&self, now: std::time::Instant) -> bool {
        if !self.permissions.publish_mic {
            return false;
        }
        if self.speaking_active {
            return true;
        }
        match self.speaking_grace_until {
            Some(until) => now < until,
            None => false,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SessionError {
    CapacityExhausted,
    DuplicateSessionKey,
    DuplicateSsrc(u32),
    NoSession(u32),
    AliasesFull,
    StaleGeneration,
    StalePermissionsGeneration,
    PermissionsGenerationConflict,
}

impl core::fmt::Display for SessionError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            SessionError::CapacityExhausted => write!(f, "provisioned session capacity exhausted"),
            SessionError::DuplicateSessionKey => write!(f, "duplicate session key"),
            SessionError::DuplicateSsrc(ssrc) => write!(f, "duplicate ssrc {ssrc}"),
            SessionError::NoSession(ssrc) => write!(f, "no session for ssrc {ssrc}"),
            SessionError::AliasesFull => write!(f, "session alias limit reached"),
            SessionError::StaleGeneration => write!(f, "stale session generation"),
            SessionError::StalePermissionsGeneration => {
                write!(f, "stale session permissions generation")
            }
            SessionError::PermissionsGenerationConflict => {
                write!(f, "session permissions generation conflict")
            }
        }
    }
}

impl std::error::Error for SessionError {}

fn has_parameter_sets(codec: VideoRtpCodec, payload: &[u8]) -> bool {
    use fluxer_voice_protocol::video_inspect::{h264, h265};
    let Some(&header) = payload.first() else {
        return false;
    };
    match codec {
        VideoRtpCodec::H264 => {
            let nal_type = header & 0x1f;
            matches!(nal_type, h264::H264_NAL_SPS | h264::H264_NAL_PPS | 24)
        }
        VideoRtpCodec::H265 => {
            let nal_type = (header >> 1) & 0x3f;
            matches!(
                nal_type,
                h265::H265_NAL_VPS | h265::H265_NAL_SPS | h265::H265_NAL_PPS | 48
            )
        }
        VideoRtpCodec::Vp8 | VideoRtpCodec::Vp9 | VideoRtpCodec::Av1 => false,
    }
}

fn append_routing_ssrc(ssrcs: &mut Vec<u32>, ssrc: u32) {
    if ssrc == 0 {
        return;
    }
    if ssrcs.contains(&ssrc) {
        return;
    }
    ssrcs.push(ssrc);
}
