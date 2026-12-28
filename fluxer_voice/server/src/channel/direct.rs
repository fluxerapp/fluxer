// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::time::Duration;

use fluxer_voice_protocol::direct::{
    DirectAvailability, DirectAvailabilityReason, DirectAvailabilityState, DirectCandidate,
    DirectCandidateKind, DirectConsent, DirectEnd, DirectEndReason, DirectFamily, DirectGrant,
    DirectGrantEntry, DirectIceServer, DirectIceServers, DirectMode, DirectOffer, DirectPath,
    DirectPeer, DirectPeerGrant, DirectPeerVideo, DirectPrepare, DirectRole, DirectRoomMode,
    DirectSource, DirectState, DirectStatus, DirectStatusReason, DirectSwitch,
    VOICE_DIRECT_ATTEMPT_RESET_MS, VOICE_DIRECT_AUDIO_CODEC, VOICE_DIRECT_ENTER_MS,
    VOICE_DIRECT_GRANT_MAX, VOICE_DIRECT_ICE_RENEW_BEFORE_MS, VOICE_DIRECT_ID_BYTES,
    VOICE_DIRECT_LEAVE_MS, VOICE_DIRECT_PEER_VIDEO_MAX, VOICE_DIRECT_PROBE_MS_MAX,
    VOICE_DIRECT_PROBE_MS_MIN, VOICE_DIRECT_REMOTE_CANDIDATES_MAX, VOICE_DIRECT_RETRY_MS,
    VOICE_DIRECT_RING_HOLD_MS_MAX, VOICE_DIRECT_STABLE_MS, VOICE_DIRECT_SWITCH_WINDOW_MS,
    VOICE_DIRECT_SWITCHES_MAX, voice_direct_id_hex,
};
use fluxer_voice_protocol::media_contract::{AUDIO_PAYLOAD_TYPE, VOICE_OPUS_BITRATE_BPS_MAX};
use fluxer_voice_protocol::qos::MaxResolution;
use fluxer_voice_protocol::signalling::{VOICE_CAMERA_BACKUP_RID, VoiceMediaSource, VoiceOpcode};
use fluxer_voice_protocol::stage::MediaProtection;
use sha2::{Digest, Sha256};
use tokio::time::Instant;

use crate::auth::{DirectClaim, turn_rest_credential, unix_now};
use crate::channel::api::RosterKey;
use crate::channel::qos::granted_framerate;
use crate::channel::room::{Room, TimerKind};
use crate::channel::roster::{Peer, TimerId};
use crate::limits::{CAMERA_FRAMERATE_MAX, SCREEN_FRAMERATE_MAX};
use crate::signalling::payload::Codec;

pub const DIRECT_STABLE: Duration = Duration::from_millis(VOICE_DIRECT_STABLE_MS as u64);
const DIRECT_SWITCH_WINDOW: Duration = Duration::from_millis(VOICE_DIRECT_SWITCH_WINDOW_MS as u64);
pub const DIRECT_ENTER: Duration = Duration::from_millis(VOICE_DIRECT_ENTER_MS as u64);
pub const DIRECT_LEAVE: Duration = Duration::from_millis(VOICE_DIRECT_LEAVE_MS as u64);
pub const DIRECT_RENEW_BEFORE: Duration = Duration::from_millis(VOICE_DIRECT_ICE_RENEW_BEFORE_MS);
pub const DIRECT_ATTEMPT_RESET: Duration =
    Duration::from_millis(VOICE_DIRECT_ATTEMPT_RESET_MS as u64);
const VIDEO_RUNGS_PER_SOURCE_MAX: usize = 3;

const _: () = assert!(2 + 2 * VIDEO_RUNGS_PER_SOURCE_MAX <= VOICE_DIRECT_GRANT_MAX);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DirectTimer {
    Deadline,
    Renew,
    Wake,
}

#[derive(Debug)]
pub enum DirectInbound {
    Offer(DirectOffer),
    Candidate(DirectCandidate),
    Status(DirectStatus),
    Consent(DirectConsent),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DirectControl {
    Enabled,
    Consent {
        connection_id: String,
        consent: bool,
        seq: Option<u64>,
    },
    Ring {
        hold_ms: u32,
    },
}

type Digest32 = [u8; 32];

pub(super) fn digest(parts: &[&[u8]]) -> Digest32 {
    let mut hasher = Sha256::new();
    for part in parts {
        hasher.update((part.len() as u64).to_be_bytes());
        hasher.update(part);
    }
    hasher.finalize().into()
}

type StatusRecord = (
    DirectState,
    Option<DirectPath>,
    Option<DirectFamily>,
    Option<DirectStatusReason>,
);

#[derive(Debug, Default)]
pub(super) struct SideSignal {
    ice_generation: u16,
    offer: Option<Digest32>,
    candidates: BTreeSet<Digest32>,
    ended: bool,
    last_status: Option<(u16, StatusRecord)>,
}

impl SideSignal {
    fn advance(&mut self, ice_generation: u16) -> bool {
        if ice_generation < self.ice_generation {
            return false;
        }
        if ice_generation > self.ice_generation {
            self.ice_generation = ice_generation;
            self.offer = None;
            self.candidates.clear();
            self.ended = false;
        }
        true
    }
}

#[derive(Debug, Default)]
pub(super) struct LinkSignal {
    sides: [SideSignal; 2],
}

pub(super) enum Relay {
    Forward,
    Ignore,
    Drop(&'static str),
}

pub(super) enum StatusAdmission {
    Accept,
    Ignore,
    Drop(&'static str),
}

impl LinkSignal {
    pub(super) fn offer(&mut self, side: usize, offer: &DirectOffer) -> Relay {
        let entry = &mut self.sides[side];
        if !entry.advance(offer.ice_generation) {
            return Relay::Drop("stale");
        }
        let hashed = digest(&[
            offer.ufrag.as_bytes(),
            offer.pwd.as_bytes(),
            offer.fingerprint.as_bytes(),
            &[
                u8::from(offer.renomination()),
                u8::from(offer.end_of_candidates),
            ],
        ]);
        match entry.offer {
            Some(known) if known == hashed => Relay::Ignore,
            Some(_) => Relay::Drop("repeat"),
            None => {
                entry.offer = Some(hashed);
                Relay::Forward
            }
        }
    }

    pub(super) fn candidate(
        &mut self,
        side: usize,
        candidate: &DirectCandidate,
        relay_only: bool,
    ) -> Relay {
        let entry = &mut self.sides[side];
        if !entry.advance(candidate.ice_generation) {
            return Relay::Drop("stale");
        }
        let Some(found) = &candidate.candidate else {
            if entry.ended {
                return Relay::Ignore;
            }
            entry.ended = true;
            return Relay::Forward;
        };
        if relay_only && found.kind != DirectCandidateKind::Relay {
            return Relay::Drop("relay_only");
        }
        let hashed = digest(&[
            found.foundation.as_bytes(),
            &found.priority.to_be_bytes(),
            found.ip.to_string().as_bytes(),
            &found.port.to_be_bytes(),
            found.kind.wire_value().as_bytes(),
        ]);
        if entry.candidates.contains(&hashed) {
            return Relay::Ignore;
        }
        if entry.candidates.len() >= VOICE_DIRECT_REMOTE_CANDIDATES_MAX {
            return Relay::Drop("candidates");
        }
        entry.candidates.insert(hashed);
        Relay::Forward
    }

    pub(super) fn status(&mut self, side: usize, status: &DirectStatus) -> StatusAdmission {
        let entry = &mut self.sides[side];
        if !entry.advance(status.ice_generation) {
            return StatusAdmission::Drop("stale");
        }
        let record = (status.state, status.path, status.family, status.reason);
        if entry.last_status == Some((status.ice_generation, record)) {
            return StatusAdmission::Ignore;
        }
        entry.last_status = Some((status.ice_generation, record));
        StatusAdmission::Accept
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct Mark {
    mic: bool,
    camera: bool,
    screen: bool,
    screen_audio: bool,
    receive: bool,
}

impl Mark {
    pub(super) fn of(peer: &Peer) -> Self {
        let grant = peer.entry.grant;
        let permissions = grant.permissions();
        Self {
            mic: permissions.publish_mic,
            camera: permissions.publish_camera,
            screen: permissions.publish_screen,
            screen_audio: grant.soundshare(),
            receive: permissions.receive,
        }
    }

    fn covers(self, floor: Self) -> bool {
        (self.mic || !floor.mic)
            && (self.camera || !floor.camera)
            && (self.screen || !floor.screen)
            && (self.screen_audio || !floor.screen_audio)
            && (self.receive || !floor.receive)
    }

    fn raise(&mut self, now: Self) {
        self.mic |= now.mic;
        self.camera |= now.camera;
        self.screen |= now.screen;
        self.screen_audio |= now.screen_audio;
        self.receive |= now.receive;
    }
}

pub(super) fn under_reduction(peer: &Peer) -> bool {
    let grant = peer.entry.grant;
    grant.mute || grant.deaf || !grant.speak || !grant.subscribe || !grant.deny.is_empty()
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Then {
    Standby,
    Off(DirectEndReason),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Phase {
    Preparing { connected: [bool; 2] },
    Entering { switched: [bool; 2] },
    Direct,
    Leaving { hosted: [bool; 2], then: Then },
    Standby,
}

impl Phase {
    const fn label(self) -> &'static str {
        match self {
            Self::Preparing { .. } => "preparing",
            Self::Entering { .. } => "entering",
            Self::Direct => "direct",
            Self::Leaving { .. } => "leaving",
            Self::Standby => "standby",
        }
    }

    const fn routed(self) -> bool {
        matches!(
            self,
            Self::Entering { .. } | Self::Direct | Self::Leaving { .. }
        )
    }

    const fn switched_direct(self) -> bool {
        matches!(self, Self::Entering { .. } | Self::Direct)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct Member {
    pub(super) key: RosterKey,
    pub(super) generation: u64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct SideGrant {
    pub(super) grant: Vec<DirectGrantEntry>,
    pub(super) peer_video: Vec<DirectPeerVideo>,
    pub(super) peer_grant: Vec<DirectPeerGrant>,
}

#[derive(Debug)]
struct Attempt {
    id: String,
    generation: u32,
    members: [Member; 2],
    signal: LinkSignal,
    phase: Phase,
    deadline: Option<TimerId>,
    renew: Option<TimerId>,
    ice_expires_at: Instant,
    servers_rev: u32,
    grant_rev: u32,
    grants: [SideGrant; 2],
    marks: [Mark; 2],
    since: Option<Instant>,
    lane_up: bool,
    long_direct: bool,
}

impl Attempt {
    fn side_of(&self, key: &RosterKey) -> Option<usize> {
        self.members.iter().position(|member| member.key == *key)
    }
}

#[derive(Debug, Default)]
pub struct DirectPair {
    attempt: Option<Attempt>,
    attempts: u32,
    attempts_for: Option<[u64; 2]>,
    retry_at: Option<Instant>,
    switches: VecDeque<Instant>,
    pub(super) generation: u32,
    stable: Option<([Member; 2], Instant)>,
    wake: Option<(Instant, TimerId)>,
    reduced: BTreeMap<RosterKey, Mark>,
    availability: BTreeMap<RosterKey, DirectAvailability>,
    rounds_held: bool,
    ringing: Option<Instant>,
    pub(super) room_mode: Option<DirectRoomMode>,
    pub(super) mesh: super::mesh::DirectMesh,
}

impl DirectPair {
    pub(super) fn reset(&mut self) {
        *self = Self::default();
    }

    pub(super) fn holds_rounds(&self) -> bool {
        self.rounds_held
    }
}

enum Fit {
    Ready([Member; 2]),
    Wait([Member; 2]),
    Withdrawn,
    Disabled,
    Third,
    Spanned,
    Reduced,
    Unfit,
}

pub(super) fn effective_consent(peer: &Peer) -> bool {
    peer.direct_negotiated && peer.direct.is_some() && peer.direct_consent
}

pub(super) fn effective_relay_only(peer: &Peer) -> bool {
    peer.direct.is_some_and(|claim| claim.relay_only) || peer.direct_relay_only
}

fn video_decoder<'a>(codecs: &'a [Codec], name: &str) -> Option<&'a Codec> {
    codecs
        .iter()
        .find(|codec| codec.media_type == "video" && codec.decode && codec.name == name)
}

fn dynamic_payload_type(value: u32) -> Option<u8> {
    u8::try_from(value)
        .ok()
        .filter(|value| (96..=127).contains(value))
}

fn source_framerate_max(source: VoiceMediaSource) -> u32 {
    match source {
        VoiceMediaSource::Camera => CAMERA_FRAMERATE_MAX,
        VoiceMediaSource::Screen => SCREEN_FRAMERATE_MAX,
    }
}

fn direct_source(source: VoiceMediaSource) -> DirectSource {
    match source {
        VoiceMediaSource::Camera => DirectSource::Camera,
        VoiceMediaSource::Screen => DirectSource::Screen,
    }
}

fn wide_width(height: u32) -> u32 {
    height.saturating_mul(16).div_ceil(9).max(1)
}

fn peer_framerate_ceiling(publisher: &Peer, source: DirectSource) -> Option<u32> {
    let source = match source {
        DirectSource::Camera => VoiceMediaSource::Camera,
        DirectSource::Screen => VoiceMediaSource::Screen,
        DirectSource::Mic | DirectSource::ScreenAudio => return None,
    };
    let ceiling = source_framerate_max(source);
    Some(granted_framerate(publisher, source).map_or(ceiling, |granted| granted.min(ceiling)))
}

fn peer_grant_of(grant: &[DirectGrantEntry], publisher: &Peer) -> Vec<DirectPeerGrant> {
    let mut out: Vec<DirectPeerGrant> = Vec::with_capacity(DirectSource::ALL.len());
    for entry in grant {
        match out.iter_mut().find(|known| known.source == entry.source) {
            Some(known) => {
                known.allowed |= entry.allowed;
                if entry.max_bitrate > known.max_bitrate {
                    known.max_bitrate = entry.max_bitrate;
                    known.max_resolution = entry.max_resolution;
                }
            }
            None => out.push(DirectPeerGrant {
                source: entry.source,
                allowed: entry.allowed,
                max_bitrate: entry.max_bitrate,
                max_framerate: peer_framerate_ceiling(publisher, entry.source),
                max_resolution: entry.max_resolution,
            }),
        }
    }
    out
}

impl Room {
    pub(super) fn direct_claim(&self, key: &RosterKey) -> Option<DirectClaim> {
        self.roster.get(key).and_then(|peer| peer.direct)
    }

    pub(super) fn direct_mesh_room(&self) -> bool {
        self.direct.room_mode == Some(DirectRoomMode::Mesh)
    }

    pub(super) fn direct_room_mode_for(
        &mut self,
        mesh: bool,
        empty: bool,
    ) -> Result<(), crate::channel::api::ChannelError> {
        let wanted = if mesh {
            DirectRoomMode::Mesh
        } else {
            DirectRoomMode::Pair
        };
        if empty {
            self.direct.room_mode = Some(wanted);
            return Ok(());
        }
        match self.direct.room_mode {
            Some(mode) if mode != wanted => Err(crate::channel::api::ChannelError::DirectMode),
            Some(_) => Ok(()),
            None => {
                self.direct.room_mode = Some(wanted);
                Ok(())
            }
        }
    }

    fn direct_claims(&self, members: &[Member; 2]) -> Option<[DirectClaim; 2]> {
        Some([
            self.direct_claim(&members[0].key)?,
            self.direct_claim(&members[1].key)?,
        ])
    }

    fn direct_attempts_max(&self, claims: &[DirectClaim; 2]) -> u32 {
        claims
            .iter()
            .filter_map(|claim| claim.attempts_max)
            .fold(self.deps.direct.attempts_max, u32::min)
            .max(1)
    }

    pub(super) fn direct_probe_ms(&self, claims: &[DirectClaim]) -> u32 {
        claims
            .iter()
            .filter_map(|claim| claim.probe_ms)
            .fold(self.deps.direct.probe_ms, u32::max)
            .clamp(VOICE_DIRECT_PROBE_MS_MIN, VOICE_DIRECT_PROBE_MS_MAX)
    }

    fn direct_dave_settled(&mut self, members: &[Member; 2]) -> bool {
        if self.dave_execute_began.is_some_and(|(_, began)| {
            crate::clock::now().saturating_duration_since(began)
                <= fluxer_voice_dave::server::TRANSITION_READY_TIMEOUT
        }) {
            return false;
        }
        let peers = members
            .clone()
            .map(|member| crate::dave::host::peer_key(&member.key));
        let group = self.dave.room();
        group.group_ready()
            && group.round_idle()
            && group.executing_transition().is_none()
            && peers.iter().all(|peer| {
                group
                    .prepared_transition(peer)
                    .is_none_or(|prepared| group.committed_transition() == Some(prepared))
            })
    }

    fn direct_reduced(&mut self, peer_key: &RosterKey) -> bool {
        let Some(peer) = self.roster.get(peer_key) else {
            return false;
        };
        if under_reduction(peer) {
            return true;
        }
        let now = Mark::of(peer);
        match self.direct.reduced.get(peer_key) {
            Some(floor) if !now.covers(*floor) => true,
            Some(_) => {
                self.direct.reduced.remove(peer_key);
                false
            }
            None => false,
        }
    }

    fn direct_call_room(&self) -> bool {
        self.stopping.is_none()
            && !self.id.is_stream()
            && !self.mode.is_stage()
            && self.mode.protection() == MediaProtection::Dave
            && !self.direct_mesh_room()
    }

    fn direct_fit(&mut self) -> Fit {
        if !self.direct_call_room() {
            return Fit::Unfit;
        }
        if !self.deps.direct.usable() {
            return Fit::Disabled;
        }
        if self.span.is_some()
            || self.replicating.is_some()
            || self.roster.has_remote()
            || !self.moves.is_empty()
            || !self.arriving.is_empty()
        {
            return Fit::Spanned;
        }
        let foreign = |key: &RosterKey| !self.roster.contains(key);
        let ringing = self.direct.attempt.is_none()
            && self
                .direct
                .ringing
                .is_some_and(|until| Instant::now() < until);
        if ringing
            || self.roster.len() > 2
            || self.reservations.keys().any(foreign)
            || self
                .pending
                .as_ref()
                .is_some_and(|pending| foreign(&pending.entry.key))
            || self
                .admissions
                .iter()
                .any(|waiting| foreign(&waiting.request.key))
        {
            return Fit::Third;
        }
        if self.roster.len() != 2 || self.roster.users() != 2 {
            return Fit::Unfit;
        }
        let mut members: Vec<Member> = self
            .roster
            .peers()
            .map(|peer| Member {
                key: peer.entry.key.clone(),
                generation: peer.entry.generation,
            })
            .collect();
        members.sort_by_key(|member| member.generation);
        let members: [Member; 2] = match members.try_into() {
            Ok(members) => members,
            Err(_) => return Fit::Unfit,
        };
        let Some(claims) = self.direct_claims(&members) else {
            return Fit::Unfit;
        };
        let negotiated = members.iter().all(|member| {
            self.roster
                .get(&member.key)
                .is_some_and(|peer| peer.direct_negotiated)
        });
        if !negotiated
            || !claims.iter().all(|claim| claim.pair_capable())
            || !claims.iter().any(|claim| claim.assigned)
        {
            return Fit::Unfit;
        }
        let peers = members
            .clone()
            .map(|member| self.roster.get(&member.key).expect("the member is present"));
        if peers.iter().any(|peer| effective_relay_only(peer)) && !self.deps.direct.relays() {
            return Fit::Unfit;
        }
        if !peers.iter().all(|peer| effective_consent(peer)) {
            return Fit::Withdrawn;
        }
        if self.direct_side_grants(&members).is_none() {
            return Fit::Unfit;
        }
        let transient = peers.iter().any(|peer| {
            peer.roster_pending
                || peer.leaving.is_some()
                || peer.removal_retry.is_some()
                || peer.grace.is_some()
                || peer.session().is_none()
                || !peer.media_connected
        }) || !self.reservations.is_empty()
            || self.pending.is_some()
            || !self.admissions.is_empty();
        if members
            .clone()
            .iter()
            .any(|member| self.direct_reduced(&member.key))
        {
            return Fit::Reduced;
        }
        if transient || !self.direct_dave_settled(&members) {
            return Fit::Wait(members);
        }
        Fit::Ready(members)
    }

    pub(super) fn direct_grant_for(
        &self,
        publisher: &Peer,
        subscriber: &Peer,
    ) -> Option<Vec<DirectGrantEntry>> {
        let publishing = publisher.entry.grant;
        let permissions = publishing.permissions();
        let receives = subscriber.entry.grant.permissions().receive;
        let mut grant = Vec::with_capacity(VOICE_DIRECT_GRANT_MAX);
        if publisher.media.base_ssrc != 0 {
            grant.push(DirectGrantEntry {
                source: DirectSource::Mic,
                rid: None,
                ssrc: publisher.media.base_ssrc,
                rtx_ssrc: None,
                codec: VOICE_DIRECT_AUDIO_CODEC.to_owned(),
                payload_type: AUDIO_PAYLOAD_TYPE,
                max_bitrate: u64::from(VOICE_OPUS_BITRATE_BPS_MAX),
                max_framerate: None,
                max_resolution: None,
                allowed: permissions.publish_mic && receives,
            });
        }
        for source in VoiceMediaSource::ALL.iter().copied() {
            let mut layers: Vec<_> = publisher
                .media
                .layers
                .iter()
                .filter(|layer| layer.source == source && layer.ssrc != 0)
                .collect();
            if layers.is_empty() {
                continue;
            }
            layers.sort_by_key(|layer| std::cmp::Reverse(layer.quality));
            let primary = match source {
                VoiceMediaSource::Camera => publisher.video_codec.as_str(),
                VoiceMediaSource::Screen => publisher.screen_codec.as_str(),
            };
            let backup = |layer: &&&crate::channel::media::AssignedLayer| {
                source == VoiceMediaSource::Camera && layer.rid == VOICE_CAMERA_BACKUP_RID
            };
            let (rungs, codec, decoder): (Vec<_>, &str, &Codec) =
                match video_decoder(&subscriber.codecs, primary) {
                    Some(decoder) => (
                        layers
                            .iter()
                            .filter(|layer| !backup(layer))
                            .take(VIDEO_RUNGS_PER_SOURCE_MAX)
                            .copied()
                            .collect(),
                        primary,
                        decoder,
                    ),
                    None => {
                        let backup_codec = publisher
                            .backup_codec
                            .filter(|_| source == VoiceMediaSource::Camera)?;
                        let decoder = video_decoder(&subscriber.codecs, backup_codec)?;
                        (
                            layers
                                .iter()
                                .filter(|layer| backup(layer))
                                .copied()
                                .collect(),
                            backup_codec,
                            decoder,
                        )
                    }
                };
            let top = rungs.first()?;
            let egress_ssrc = top.ssrc;
            let egress_rtx = Some(top.rtx_ssrc).filter(|rtx| *rtx != 0 && *rtx != egress_ssrc);
            let payload_type = dynamic_payload_type(decoder.payload_type)?;
            let allowed = receives
                && match source {
                    VoiceMediaSource::Camera => permissions.publish_camera,
                    VoiceMediaSource::Screen => permissions.publish_screen,
                };
            let wanted_fps = self
                .sink
                .direct_max_fps(&subscriber.entry.key, &publisher.entry.key, source)
                .map(u32::from);
            let max_framerate = wanted_fps
                .map_or(source_framerate_max(source), |fps| {
                    fps.min(source_framerate_max(source))
                })
                .max(1);
            for rung in rungs {
                let height = rung.max_height.max(1);
                grant.push(DirectGrantEntry {
                    source: direct_source(source),
                    rid: Some(rung.rid.clone()).filter(|rid| !rid.is_empty()),
                    ssrc: egress_ssrc,
                    rtx_ssrc: egress_rtx,
                    codec: codec.to_owned(),
                    payload_type,
                    max_bitrate: rung.max_bitrate.max(1),
                    max_framerate: Some(max_framerate),
                    max_resolution: Some(MaxResolution::Fixed {
                        width: wide_width(height),
                        height,
                    }),
                    allowed,
                });
            }
        }
        if publisher.media.screen_audio_ssrc != 0 {
            grant.push(DirectGrantEntry {
                source: DirectSource::ScreenAudio,
                rid: None,
                ssrc: publisher.media.screen_audio_ssrc,
                rtx_ssrc: None,
                codec: VOICE_DIRECT_AUDIO_CODEC.to_owned(),
                payload_type: AUDIO_PAYLOAD_TYPE,
                max_bitrate: u64::from(VOICE_OPUS_BITRATE_BPS_MAX),
                max_framerate: None,
                max_resolution: None,
                allowed: publishing.soundshare() && receives,
            });
        }
        (grant.len() <= VOICE_DIRECT_GRANT_MAX).then_some(grant)
    }

    pub(super) fn direct_peer_video(
        subscriber: &Peer,
        grant: &[DirectGrantEntry],
    ) -> Vec<DirectPeerVideo> {
        let mut decoders: Vec<&Codec> = subscriber
            .codecs
            .iter()
            .filter(|codec| codec.media_type == "video" && codec.decode)
            .filter(|codec| fluxer_voice_protocol::direct::voice_direct_codec_known(&codec.name))
            .filter(|codec| dynamic_payload_type(codec.payload_type).is_some())
            .collect();
        decoders.sort_by_key(|codec| {
            (
                !grant.iter().any(|entry| entry.codec == codec.name),
                codec.priority,
            )
        });
        let mut out: Vec<DirectPeerVideo> = Vec::new();
        for codec in decoders {
            if out.len() == VOICE_DIRECT_PEER_VIDEO_MAX {
                break;
            }
            let Some(payload_type) = dynamic_payload_type(codec.payload_type) else {
                continue;
            };
            if out
                .iter()
                .any(|known| known.codec == codec.name || known.payload_type == payload_type)
            {
                continue;
            }
            out.push(DirectPeerVideo {
                codec: codec.name.clone(),
                payload_type,
                rtx_payload_type: codec
                    .rtx_payload_type
                    .and_then(dynamic_payload_type)
                    .filter(|rtx| *rtx != payload_type),
            });
        }
        out
    }

    pub(super) fn direct_side_grants(&self, members: &[Member; 2]) -> Option<[SideGrant; 2]> {
        let first = self.roster.get(&members[0].key)?;
        let second = self.roster.get(&members[1].key)?;
        let sends = [
            self.direct_grant_for(first, second)?,
            self.direct_grant_for(second, first)?,
        ];
        let videos = [
            Self::direct_peer_video(second, &sends[0]),
            Self::direct_peer_video(first, &sends[1]),
        ];
        let decodable = |grant: &[DirectGrantEntry], videos: &[DirectPeerVideo]| {
            grant
                .iter()
                .filter(|entry| !entry.source.audio())
                .all(|entry| {
                    videos.iter().any(|video| {
                        video.codec == entry.codec && video.payload_type == entry.payload_type
                    })
                })
        };
        if !decodable(&sends[0], &videos[0]) || !decodable(&sends[1], &videos[1]) {
            return None;
        }
        let [send_first, send_second] = sends;
        let [video_first, video_second] = videos;
        let peer_first = peer_grant_of(&send_second, second);
        let peer_second = peer_grant_of(&send_first, first);
        Some([
            SideGrant {
                grant: send_first,
                peer_video: video_first,
                peer_grant: peer_first,
            },
            SideGrant {
                grant: send_second,
                peer_video: video_second,
                peer_grant: peer_second,
            },
        ])
    }

    pub(super) fn direct_ice_servers(
        &self,
        key: &RosterKey,
        direct_id: &str,
        relay_only: bool,
        expires_unix: u64,
    ) -> Vec<DirectIceServer> {
        let config = &self.deps.direct;
        let mut servers = Vec::new();
        if !relay_only && !config.stun_urls.is_empty() {
            servers.push(DirectIceServer {
                urls: config.stun_urls.clone(),
                username: None,
                credential: None,
            });
        }
        if let Some(secret) = config.turn_secret.as_ref().filter(|_| config.relays()) {
            let minted = turn_rest_credential(
                secret.expose().as_bytes(),
                expires_unix,
                &key.connection_id,
                direct_id,
            );
            servers.push(DirectIceServer {
                urls: config.turn_urls.clone(),
                username: Some(minted.username),
                credential: Some(minted.credential),
            });
        }
        servers
    }

    pub(super) fn direct_exempt(&self, key: &RosterKey) -> bool {
        self.direct
            .attempt
            .as_ref()
            .is_some_and(|attempt| attempt.phase.routed() && attempt.side_of(key).is_some())
            || (self.direct_mesh_room() && self.roster.contains(key))
    }

    pub(super) fn direct_new_id(&mut self) -> Option<(String, u32)> {
        let generation = self.direct.generation.checked_add(1)?;
        let mut id = [0u8; VOICE_DIRECT_ID_BYTES];
        crate::entropy::fill(&mut id).ok()?;
        self.direct.generation = generation;
        Some((voice_direct_id_hex(&id), generation))
    }

    pub(super) fn direct_send(
        &mut self,
        key: &RosterKey,
        op: VoiceOpcode,
        value: serde_json::Value,
    ) {
        if self
            .roster
            .get(key)
            .is_some_and(|peer| !peer.roster_pending)
        {
            self.deliver_to(key, op, value);
        }
    }

    fn direct_switch(&mut self, mode: DirectMode) {
        let Some(attempt) = self.direct.attempt.as_ref() else {
            return;
        };
        let switch = DirectSwitch {
            direct_id: attempt.id.clone(),
            generation: attempt.generation,
            mode,
        };
        let keys = attempt.members.clone().map(|member| member.key);
        for key in &keys {
            self.direct_send(key, VoiceOpcode::DirectSwitch, switch.to_value());
        }
        self.deps.metrics.direct.switch(mode);
    }

    fn direct_arm(&mut self, at: Instant, kind: DirectTimer) -> Option<TimerId> {
        let generation = self.direct.attempt.as_ref()?.generation;
        Some(self.timers.arm(at, TimerKind::Direct { generation, kind }))
    }

    fn direct_rearm_deadline(&mut self, at: Instant) {
        let previous = self
            .direct
            .attempt
            .as_mut()
            .and_then(|attempt| attempt.deadline.take());
        self.timers.cancel(previous);
        let armed = self.direct_arm(at, DirectTimer::Deadline);
        if let Some(attempt) = self.direct.attempt.as_mut() {
            attempt.deadline = armed;
        }
    }

    fn direct_arm_renew(&mut self, now: Instant) {
        let Some(expires) = self.direct.attempt.as_ref().map(|a| a.ice_expires_at) else {
            return;
        };
        let at = expires
            .checked_sub(DIRECT_RENEW_BEFORE)
            .unwrap_or(now)
            .max(now);
        let previous = self
            .direct
            .attempt
            .as_mut()
            .and_then(|attempt| attempt.renew.take());
        self.timers.cancel(previous);
        let armed = self.direct_arm(at, DirectTimer::Renew);
        if let Some(attempt) = self.direct.attempt.as_mut() {
            attempt.renew = armed;
        }
    }

    fn direct_prepare(&mut self, members: [Member; 2], now: Instant) {
        let Some(claims) = self.direct_claims(&members) else {
            return;
        };
        let Some(grants) = self.direct_side_grants(&members) else {
            return;
        };
        let relay_only = members.clone().map(|member| {
            self.roster
                .get(&member.key)
                .is_some_and(effective_relay_only)
        });
        let marks = members.clone().map(|member| {
            self.roster
                .get(&member.key)
                .map(Mark::of)
                .unwrap_or_default()
        });
        let Some((id, generation)) = self.direct_new_id() else {
            return;
        };
        let probe_ms = self.direct_probe_ms(&claims);
        let ttl_s = self.deps.direct.ice_ttl_s;
        let expires_unix = unix_now().saturating_add(u64::from(ttl_s));
        let ice_expires_ms = u64::from(ttl_s) * 1_000;
        let mut prepares = Vec::with_capacity(2);
        for (side, member) in members.iter().enumerate() {
            let other = &members[1 - side];
            let prepare = DirectPrepare {
                direct_id: id.clone(),
                generation,
                mode: DirectRoomMode::Pair,
                peer: DirectPeer {
                    user_id: other.key.user_id.to_string(),
                    connection_id: other.key.connection_id.clone(),
                },
                role: if side == 0 {
                    DirectRole::Controlling
                } else {
                    DirectRole::Controlled
                },
                probe_ms,
                relay_only: relay_only[side],
                ice_servers: self.direct_ice_servers(
                    &member.key,
                    &id,
                    relay_only[side],
                    expires_unix,
                ),
                ice_expires_ms,
                servers_rev: 1,
                peer_video: grants[side].peer_video.clone(),
                grant_rev: 1,
                grant: grants[side].grant.clone(),
                peer_grant: grants[side].peer_grant.clone(),
            };
            if prepare.validate().is_err() {
                self.direct.retry_at =
                    Some(now + Duration::from_millis(u64::from(VOICE_DIRECT_RETRY_MS[0])));
                tracing::warn!(
                    event = "voice_direct_prepare_invalid",
                    room = self.id.0.as_str(),
                    "voice direct prepare did not validate and the pair stays hosted"
                );
                return;
            }
            prepares.push((member.key.clone(), prepare));
        }
        self.direct.attempt = Some(Attempt {
            id,
            generation,
            members,
            signal: LinkSignal::default(),
            phase: Phase::Preparing {
                connected: [false; 2],
            },
            deadline: None,
            renew: None,
            ice_expires_at: now + Duration::from_secs(u64::from(ttl_s)),
            servers_rev: 1,
            grant_rev: 1,
            grants,
            marks,
            since: None,
            lane_up: false,
            long_direct: false,
        });
        self.direct_rearm_deadline(now + Duration::from_millis(u64::from(probe_ms)));
        self.direct_arm_renew(now);
        for (key, prepare) in prepares {
            self.deliver_to(&key, VoiceOpcode::DirectPrepare, prepare.to_value());
        }
        self.deps
            .metrics
            .direct
            .attempt(DirectRoomMode::Pair, relay_only.iter().any(|only| *only));
        tracing::info!(
            event = "voice_direct_prepare",
            room = self.id.0.as_str(),
            generation,
            "voice direct attempt prepared"
        );
    }

    fn direct_send_grants(&mut self, force: bool) {
        let Some(attempt) = self.direct.attempt.as_ref() else {
            return;
        };
        let members = attempt.members.clone();
        let Some(grants) = self.direct_side_grants(&members) else {
            return;
        };
        let attempt = self
            .direct
            .attempt
            .as_mut()
            .expect("the attempt is present");
        if !force && attempt.grants == grants {
            return;
        }
        attempt.grant_rev = attempt.grant_rev.saturating_add(1);
        attempt.grants = grants;
        let messages: Vec<(RosterKey, DirectGrant)> = attempt
            .members
            .iter()
            .zip(&attempt.grants)
            .map(|(member, side)| {
                (
                    member.key.clone(),
                    DirectGrant {
                        direct_id: attempt.id.clone(),
                        generation: attempt.generation,
                        grant_rev: attempt.grant_rev,
                        grant: side.grant.clone(),
                        peer_video: side.peer_video.clone(),
                        peer_grant: side.peer_grant.clone(),
                        frozen: false,
                    },
                )
            })
            .collect();
        for (key, grant) in messages {
            self.direct_send(&key, VoiceOpcode::DirectGrant, grant.to_value());
        }
    }

    fn direct_enter(&mut self, now: Instant) {
        let Some(attempt) = self.direct.attempt.as_mut() else {
            return;
        };
        attempt.phase = Phase::Entering {
            switched: [false; 2],
        };
        self.direct.switches.push_back(now);
        self.direct_rearm_deadline(now + DIRECT_ENTER);
        self.direct_switch(DirectMode::Direct);
    }

    fn direct_leave(&mut self, then: Then, now: Instant) {
        let Some(attempt) = self.direct.attempt.as_mut() else {
            return;
        };
        match attempt.phase {
            Phase::Leaving {
                then: ref mut current,
                ..
            } => {
                if let Then::Off(reason) = then
                    && *current == Then::Standby
                {
                    *current = Then::Off(reason);
                }
                return;
            }
            Phase::Preparing { .. } => {
                let reason = match then {
                    Then::Off(reason) => reason,
                    Then::Standby => DirectEndReason::ThirdMember,
                };
                self.direct_end(reason, now);
                return;
            }
            Phase::Standby => {
                if let Then::Off(reason) = then {
                    self.direct_end(reason, now);
                }
                return;
            }
            Phase::Entering { .. } | Phase::Direct => {}
        }
        attempt.long_direct = attempt
            .since
            .is_some_and(|since| now.saturating_duration_since(since) >= DIRECT_ATTEMPT_RESET);
        attempt.phase = Phase::Leaving {
            hosted: [false; 2],
            then,
        };
        self.direct_rearm_deadline(now + DIRECT_LEAVE);
        self.direct_time_in_direct(now);
        self.direct_switch(DirectMode::Hosted);
    }

    fn direct_left(&mut self, now: Instant) {
        let Some(attempt) = self.direct.attempt.as_mut() else {
            return;
        };
        let Phase::Leaving { then, .. } = attempt.phase else {
            return;
        };
        match then {
            Then::Standby if attempt.lane_up && self.deps.direct.standby_ms > 0 => {
                attempt.phase = Phase::Standby;
                let until = now + Duration::from_millis(u64::from(self.deps.direct.standby_ms));
                self.direct_rearm_deadline(until);
                self.direct_release_rounds();
            }
            Then::Standby => self.direct_end(DirectEndReason::ThirdMember, now),
            Then::Off(reason) => self.direct_end(reason, now),
        }
    }

    fn direct_time_in_direct(&mut self, now: Instant) {
        if let Some(since) = self
            .direct
            .attempt
            .as_mut()
            .and_then(|attempt| attempt.since.take())
        {
            self.deps
                .metrics
                .direct
                .direct_time(now.saturating_duration_since(since));
        }
    }

    fn direct_end(&mut self, reason: DirectEndReason, now: Instant) {
        let Some(phase) = self.direct.attempt.as_ref().map(|attempt| attempt.phase) else {
            return;
        };
        if phase.switched_direct() {
            if let Some(attempt) = self.direct.attempt.as_mut() {
                attempt.long_direct = attempt.since.is_some_and(|since| {
                    now.saturating_duration_since(since) >= DIRECT_ATTEMPT_RESET
                });
            }
            self.direct_time_in_direct(now);
            self.direct_switch(DirectMode::Hosted);
        }
        let long_direct = self
            .direct
            .attempt
            .as_ref()
            .is_some_and(|attempt| attempt.long_direct);
        let mut wire_reason = reason;
        let mut retry_after_ms = None;
        if reason == DirectEndReason::Lost && long_direct {
            self.direct.attempts = 0;
        } else if reason.counts_attempt() {
            self.direct.attempts = self.direct.attempts.saturating_add(1);
            let attempts_max = self
                .direct
                .attempt
                .as_ref()
                .and_then(|attempt| self.direct_claims(&attempt.members))
                .map_or(self.deps.direct.attempts_max, |claims| {
                    self.direct_attempts_max(&claims)
                });
            if self.direct.attempts >= attempts_max {
                wire_reason = DirectEndReason::Attempts;
            } else {
                let index =
                    (self.direct.attempts as usize - 1).min(VOICE_DIRECT_RETRY_MS.len() - 1);
                let retry = VOICE_DIRECT_RETRY_MS[index];
                self.direct.retry_at = Some(now + Duration::from_millis(u64::from(retry)));
                retry_after_ms = Some(retry);
            }
        }
        if reason == DirectEndReason::ThirdMember && self.direct_switches_spent(now) {
            wire_reason = DirectEndReason::Budget;
        }
        let attempt = self
            .direct
            .attempt
            .take()
            .expect("the ended attempt is present");
        self.timers.cancel(attempt.deadline);
        self.timers.cancel(attempt.renew);
        let end = DirectEnd {
            direct_id: attempt.id.clone(),
            generation: attempt.generation,
            reason: wire_reason,
            retry_after_ms,
        };
        for member in &attempt.members {
            self.direct_send(&member.key, VoiceOpcode::DirectEnd, end.to_value());
        }
        self.direct_release_rounds();
        self.deps.metrics.direct.end(wire_reason);
        tracing::info!(
            event = "voice_direct_end",
            room = self.id.0.as_str(),
            generation = attempt.generation,
            phase = phase.label(),
            reason = wire_reason.wire_value(),
            "voice direct attempt ended"
        );
    }

    fn direct_release_rounds(&mut self) {
        if self.direct.rounds_held {
            self.direct.rounds_held = false;
            self.release_rounds();
        }
    }

    pub(super) fn direct_joiner_committed(&mut self, key: &RosterKey) {
        let leaving = self.direct.attempt.as_ref().is_some_and(|attempt| {
            matches!(attempt.phase, Phase::Leaving { .. }) && attempt.side_of(key).is_none()
        });
        if leaving && !self.direct.rounds_held {
            self.direct.rounds_held = true;
            self.step_dave(fluxer_voice_dave::server::DaveInput::HoldRounds);
        }
    }

    pub(super) fn direct_moving(&mut self, key: &RosterKey) {
        self.mesh_moving(key);
        if self
            .direct
            .attempt
            .as_ref()
            .is_some_and(|attempt| attempt.side_of(key).is_some())
        {
            self.direct_end(DirectEndReason::Moving, Instant::now());
        }
    }

    pub(super) fn direct_command(&mut self, key: &RosterKey, message: DirectInbound) {
        let negotiated = self
            .roster
            .get(key)
            .is_some_and(|peer| peer.direct_negotiated);
        if !negotiated {
            return;
        }
        match message {
            DirectInbound::Consent(consent) => self.direct_consent(
                key,
                consent.consent,
                Some(consent.relay_only),
                Some(consent.seq),
            ),
            DirectInbound::Offer(offer) if self.direct_mesh_room() => self.mesh_offer(key, offer),
            DirectInbound::Candidate(candidate) if self.direct_mesh_room() => {
                self.mesh_candidate(key, candidate);
            }
            DirectInbound::Status(status) if self.direct_mesh_room() => {
                self.mesh_status(key, &status);
            }
            DirectInbound::Offer(offer) => self.direct_offer(key, offer),
            DirectInbound::Candidate(candidate) => self.direct_candidate(key, candidate),
            DirectInbound::Status(status) => self.direct_status(key, &status),
        }
    }

    pub(super) fn direct_control(&mut self, control: DirectControl) {
        match control {
            DirectControl::Enabled => {}
            DirectControl::Consent {
                connection_id,
                consent,
                seq,
            } => {
                if let Some(key) = self.local_by_conn(&connection_id) {
                    self.direct_consent(&key, consent, None, seq);
                }
            }
            DirectControl::Ring { hold_ms } => {
                if self.direct_call_room() && !self.direct_mesh_room() {
                    let hold = hold_ms.min(VOICE_DIRECT_RING_HOLD_MS_MAX);
                    let until = Instant::now() + Duration::from_millis(u64::from(hold));
                    self.direct.ringing =
                        Some(self.direct.ringing.map_or(until, |at| at.max(until)));
                }
            }
        }
    }

    fn direct_consent(
        &mut self,
        key: &RosterKey,
        consent: bool,
        relay_only: Option<bool>,
        seq: Option<u64>,
    ) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        match seq {
            Some(seq) if seq <= peer.direct_consent_seq => {
                self.deps.metrics.direct.dropped("consent_seq");
                return;
            }
            Some(seq) => peer.direct_consent_seq = seq,
            None if peer.direct_consent_seq > 0 => {
                self.deps.metrics.direct.dropped("consent_seq");
                return;
            }
            None => {}
        }
        let was = peer.direct_consent;
        let was_relay_only = peer.direct_relay_only;
        peer.direct_consent = consent;
        if let Some(relay_only) = relay_only {
            peer.direct_relay_only = relay_only;
        }
        let tightened = !was_relay_only && peer.direct_relay_only;
        if (was && !consent) || tightened {
            let now = Instant::now();
            if self
                .direct
                .attempt
                .as_ref()
                .is_some_and(|attempt| attempt.side_of(key).is_some())
            {
                self.direct_end(DirectEndReason::Withdrawn, now);
                if consent {
                    let retry = now + Duration::from_millis(u64::from(VOICE_DIRECT_RETRY_MS[0]));
                    self.direct.retry_at =
                        Some(self.direct.retry_at.map_or(retry, |at| at.max(retry)));
                }
            }
            self.mesh_withdrawn(key);
        }
    }

    fn direct_relay_side(
        &self,
        key: &RosterKey,
        direct_id: &str,
        generation: u32,
    ) -> Result<usize, &'static str> {
        let attempt = self.direct.attempt.as_ref().ok_or("stale")?;
        if attempt.id != direct_id || attempt.generation != generation {
            return Err("stale");
        }
        let side = attempt.side_of(key).ok_or("stale")?;
        let consented = attempt.members.iter().all(|member| {
            self.roster.get(&member.key).is_some_and(|peer| {
                peer.entry.generation == member.generation && effective_consent(peer)
            })
        });
        if consented { Ok(side) } else { Err("consent") }
    }

    fn direct_offer(&mut self, key: &RosterKey, offer: DirectOffer) {
        let side = match self.direct_relay_side(key, &offer.direct_id, offer.generation) {
            Ok(side) => side,
            Err(reason) => {
                self.deps.metrics.direct.dropped(reason);
                return;
            }
        };
        let attempt = self
            .direct
            .attempt
            .as_mut()
            .expect("the relay side has an attempt");
        if matches!(attempt.phase, Phase::Leaving { .. }) {
            self.deps.metrics.direct.dropped("phase");
            return;
        }
        let restart = offer.ice_generation > 1;
        match attempt.signal.offer(side, &offer) {
            Relay::Forward => {}
            Relay::Ignore => return,
            Relay::Drop(reason) => {
                self.deps.metrics.direct.dropped(reason);
                return;
            }
        }
        let other = attempt.members[1 - side].key.clone();
        if restart {
            self.deps.metrics.direct.ice_restart();
        }
        self.direct_send(&other, VoiceOpcode::DirectOffer, offer.to_value());
    }

    fn direct_candidate(&mut self, key: &RosterKey, candidate: DirectCandidate) {
        let side = match self.direct_relay_side(key, &candidate.direct_id, candidate.generation) {
            Ok(side) => side,
            Err(reason) => {
                self.deps.metrics.direct.dropped(reason);
                return;
            }
        };
        let relay_only = self.roster.get(key).is_some_and(effective_relay_only);
        let attempt = self
            .direct
            .attempt
            .as_mut()
            .expect("the relay side has an attempt");
        if matches!(attempt.phase, Phase::Leaving { .. }) {
            self.deps.metrics.direct.dropped("phase");
            return;
        }
        match attempt.signal.candidate(side, &candidate, relay_only) {
            Relay::Forward => {}
            Relay::Ignore => return,
            Relay::Drop(reason) => {
                self.deps.metrics.direct.dropped(reason);
                return;
            }
        }
        let other = attempt.members[1 - side].key.clone();
        self.direct_send(&other, VoiceOpcode::DirectCandidate, candidate.to_value());
    }

    fn direct_status(&mut self, key: &RosterKey, status: &DirectStatus) {
        let now = Instant::now();
        let Some(attempt) = self.direct.attempt.as_mut() else {
            self.deps.metrics.direct.dropped("stale");
            return;
        };
        if attempt.id != status.direct_id || attempt.generation != status.generation {
            self.deps.metrics.direct.dropped("stale");
            return;
        }
        let Some(side) = attempt.side_of(key) else {
            return;
        };
        match attempt.signal.status(side, status) {
            StatusAdmission::Accept => {}
            StatusAdmission::Ignore => return,
            StatusAdmission::Drop(reason) => {
                self.deps.metrics.direct.dropped(reason);
                return;
            }
        }
        if let (Some(path), Some(family)) = (status.path, status.family) {
            self.deps.metrics.direct.path(path, family);
        }
        if status.reason == Some(DirectStatusReason::Ingress) {
            self.deps.metrics.direct.ingress_violation();
        }
        let lost_reason = |state: DirectState| match state {
            DirectState::Failed => DirectEndReason::Failed,
            _ => DirectEndReason::Lost,
        };
        match (attempt.phase, status.state) {
            (_, DirectState::Withdrawn) => {
                if matches!(status.reason, None | Some(DirectStatusReason::Consent))
                    && let Some(peer) = self.roster.get_mut(key)
                {
                    peer.direct_consent = false;
                }
                let consent = matches!(status.reason, None | Some(DirectStatusReason::Consent));
                self.direct_end(DirectEndReason::Withdrawn, now);
                if !consent {
                    let retry = now + Duration::from_millis(u64::from(VOICE_DIRECT_RETRY_MS[0]));
                    self.direct.retry_at =
                        Some(self.direct.retry_at.map_or(retry, |at| at.max(retry)));
                }
            }
            (Phase::Preparing { mut connected }, DirectState::Connected) => {
                connected[side] = true;
                if connected.iter().all(|done| *done) {
                    attempt.lane_up = true;
                    self.deps.metrics.direct.connected(DirectRoomMode::Pair);
                }
                attempt.phase = Phase::Preparing { connected };
            }
            (Phase::Preparing { .. }, DirectState::Failed | DirectState::Lost) => {
                self.direct_end(lost_reason(status.state), now);
            }
            (Phase::Entering { mut switched }, DirectState::Switched) => {
                switched[side] = true;
                if switched.iter().all(|done| *done) {
                    attempt.phase = Phase::Direct;
                    attempt.since = Some(now);
                    let previous = attempt.deadline.take();
                    self.timers.cancel(previous);
                } else {
                    attempt.phase = Phase::Entering { switched };
                }
            }
            (
                Phase::Entering { .. } | Phase::Direct,
                DirectState::Lost | DirectState::Failed | DirectState::Hosted,
            ) => {
                attempt.lane_up = false;
                let reason = lost_reason(status.state);
                self.direct_leave(Then::Off(reason), now);
                self.direct_side_hosted(side, now);
            }
            (Phase::Leaving { .. }, DirectState::Lost | DirectState::Failed) => {
                attempt.lane_up = false;
                let reason = lost_reason(status.state);
                self.direct_leave(Then::Off(reason), now);
                self.direct_side_hosted(side, now);
            }
            (Phase::Leaving { .. }, DirectState::Hosted) => self.direct_side_hosted(side, now),
            (Phase::Standby, DirectState::Lost | DirectState::Failed) => {
                attempt.lane_up = false;
                self.direct_end(lost_reason(status.state), now);
            }
            _ => {}
        }
    }

    fn direct_side_hosted(&mut self, side: usize, now: Instant) {
        let Some(attempt) = self.direct.attempt.as_mut() else {
            return;
        };
        let Phase::Leaving { mut hosted, then } = attempt.phase else {
            return;
        };
        hosted[side] = true;
        attempt.phase = Phase::Leaving { hosted, then };
        if hosted.iter().all(|done| *done) {
            self.direct_left(now);
        }
    }

    fn direct_renew(&mut self, now: Instant) {
        let Some(attempt) = self.direct.attempt.as_ref() else {
            return;
        };
        let members = attempt.members.clone();
        let id = attempt.id.clone();
        let generation = attempt.generation;
        let servers_rev = attempt.servers_rev.saturating_add(1);
        let ttl_s = self.deps.direct.ice_ttl_s;
        let expires_unix = unix_now().saturating_add(u64::from(ttl_s));
        let mut messages = Vec::with_capacity(2);
        for member in &members {
            let relay_only = self
                .roster
                .get(&member.key)
                .is_some_and(effective_relay_only);
            let message = DirectIceServers {
                direct_id: id.clone(),
                generation,
                servers_rev,
                ice_servers: self.direct_ice_servers(&member.key, &id, relay_only, expires_unix),
                ice_expires_ms: u64::from(ttl_s) * 1_000,
            };
            if message.validate().is_err() {
                return;
            }
            messages.push((member.key.clone(), message));
        }
        if let Some(attempt) = self.direct.attempt.as_mut() {
            attempt.servers_rev = servers_rev;
            attempt.ice_expires_at = now + Duration::from_secs(u64::from(ttl_s));
        }
        for (key, message) in messages {
            self.direct_send(&key, VoiceOpcode::DirectIceServers, message.to_value());
        }
        self.deps.metrics.direct.renewal();
        self.direct_arm_renew(now);
    }

    pub(super) fn direct_timer(&mut self, timer: TimerId, generation: u32, kind: DirectTimer) {
        let now = Instant::now();
        if kind == DirectTimer::Wake {
            if self.direct.wake.is_some_and(|(_, armed)| armed == timer) {
                self.direct.wake = None;
            }
            return;
        }
        if self.direct_mesh_room() {
            self.mesh_timer(timer, generation, kind, now);
            return;
        }
        let Some(attempt) = self.direct.attempt.as_mut() else {
            return;
        };
        if attempt.generation != generation {
            return;
        }
        match kind {
            DirectTimer::Deadline if attempt.deadline == Some(timer) => {
                attempt.deadline = None;
                match attempt.phase {
                    Phase::Standby => self.direct_end(DirectEndReason::ThirdMember, now),
                    Phase::Leaving { then, .. } => {
                        let reason = match then {
                            Then::Standby => DirectEndReason::ThirdMember,
                            Then::Off(reason) => reason,
                        };
                        self.direct_end(reason, now);
                    }
                    _ => self.direct_end(DirectEndReason::Timeout, now),
                }
            }
            DirectTimer::Renew if attempt.renew == Some(timer) => {
                attempt.renew = None;
                self.direct_renew(now);
            }
            _ => {}
        }
    }

    pub(super) fn settle_direct(&mut self) {
        if self.stopping.is_some() {
            return;
        }
        let now = Instant::now();
        if self.direct_mesh_room() {
            self.settle_mesh(now);
            self.arm_direct_wake(now);
            return;
        }
        let fit = self.direct_fit();
        let members = match &fit {
            Fit::Ready(members) | Fit::Wait(members) => Some(members.clone()),
            _ => None,
        };
        match members {
            Some(members)
                if self
                    .direct
                    .stable
                    .as_ref()
                    .is_some_and(|(stable, _)| *stable == members) => {}
            Some(members) => self.direct.stable = Some((members, now)),
            None => self.direct.stable = None,
        }
        if self.direct.attempt.is_some() {
            self.settle_direct_active(fit, now);
        } else {
            self.settle_direct_off(fit, now);
        }
        self.settle_direct_availability();
        self.arm_direct_wake(now);
    }

    fn direct_switches_spent(&mut self, now: Instant) -> bool {
        while self
            .direct
            .switches
            .front()
            .is_some_and(|at| now.saturating_duration_since(*at) >= DIRECT_SWITCH_WINDOW)
        {
            self.direct.switches.pop_front();
        }
        self.direct.switches.len() >= VOICE_DIRECT_SWITCHES_MAX as usize
    }

    fn direct_switches_free_at(&self) -> Option<Instant> {
        if self.direct.switches.len() < VOICE_DIRECT_SWITCHES_MAX as usize {
            return None;
        }
        self.direct
            .switches
            .front()
            .map(|at| *at + DIRECT_SWITCH_WINDOW)
    }

    fn direct_stable_at(&self) -> Option<Instant> {
        self.direct
            .stable
            .as_ref()
            .map(|(_, since)| *since + DIRECT_STABLE)
    }

    fn settle_direct_off(&mut self, fit: Fit, now: Instant) {
        let Fit::Ready(members) = fit else {
            return;
        };
        let mut users = [members[0].key.user_id, members[1].key.user_id];
        users.sort_unstable();
        if self.direct.attempts_for != Some(users) {
            self.direct.attempts = 0;
            self.direct.retry_at = None;
            self.direct.attempts_for = Some(users);
        }
        if self.direct_stable_at().is_none_or(|at| now < at)
            || self.direct.retry_at.is_some_and(|at| now < at)
            || self.direct_switches_spent(now)
        {
            return;
        }
        let Some(claims) = self.direct_claims(&members) else {
            return;
        };
        if self.direct.attempts >= self.direct_attempts_max(&claims) {
            return;
        }
        self.direct_prepare(members, now);
    }

    fn direct_check_marks(&mut self) -> bool {
        let Some(attempt) = self.direct.attempt.as_ref() else {
            return false;
        };
        let members = attempt.members.clone();
        let mut marks = attempt.marks;
        let mut reduced = false;
        for (side, member) in members.iter().enumerate() {
            let Some(now) = self.roster.get(&member.key).map(Mark::of) else {
                continue;
            };
            if now.covers(marks[side]) {
                marks[side].raise(now);
            } else {
                self.direct.reduced.insert(member.key.clone(), marks[side]);
                reduced = true;
            }
        }
        if let Some(attempt) = self.direct.attempt.as_mut() {
            attempt.marks = marks;
        }
        reduced
    }

    fn settle_direct_active(&mut self, fit: Fit, now: Instant) {
        let reduced = self.direct_check_marks();
        let attempt = self
            .direct
            .attempt
            .as_ref()
            .expect("the pair has an attempt");
        let phase = attempt.phase;
        let present = attempt
            .members
            .iter()
            .all(|member| self.roster.contains(&member.key));
        let replaced = attempt.members.iter().any(|member| {
            self.roster
                .get(&member.key)
                .is_some_and(|peer| peer.entry.generation != member.generation)
        });
        let same = |members: &[Member; 2]| *members == attempt.members;
        let lane_up = attempt.lane_up;
        let cause = if !present {
            Some(DirectEndReason::Left)
        } else if replaced {
            Some(DirectEndReason::Replaced)
        } else if reduced {
            Some(DirectEndReason::Grant)
        } else {
            match &fit {
                Fit::Withdrawn => Some(DirectEndReason::Withdrawn),
                Fit::Disabled | Fit::Unfit => Some(DirectEndReason::Disabled),
                Fit::Reduced => Some(DirectEndReason::Grant),
                Fit::Third => Some(DirectEndReason::ThirdMember),
                Fit::Spanned => Some(DirectEndReason::Moving),
                Fit::Ready(members) | Fit::Wait(members) if !same(members) => {
                    Some(DirectEndReason::Replaced)
                }
                Fit::Ready(_) | Fit::Wait(_) => None,
            }
        };
        let ready = matches!(fit, Fit::Ready(_));
        match cause {
            Some(
                reason @ (DirectEndReason::Left
                | DirectEndReason::Replaced
                | DirectEndReason::Withdrawn),
            ) => self.direct_end(reason, now),
            Some(DirectEndReason::Moving) => self.direct_end(DirectEndReason::Moving, now),
            Some(DirectEndReason::ThirdMember) => match phase {
                Phase::Standby => {}
                _ => self.direct_leave(Then::Standby, now),
            },
            Some(reason) => {
                if reason == DirectEndReason::Grant {
                    self.direct_send_grants(false);
                }
                self.direct_leave(Then::Off(reason), now);
            }
            None => {
                match phase {
                    Phase::Preparing { connected }
                        if ready && connected.iter().all(|done| *done) =>
                    {
                        self.direct_enter(now);
                    }
                    Phase::Standby if ready => {
                        if !lane_up {
                            self.direct_end(DirectEndReason::Lost, now);
                        } else if self.direct_switches_spent(now) {
                            self.direct_end(DirectEndReason::Budget, now);
                        } else if self.direct_stable_at().is_some_and(|at| now >= at) {
                            self.direct_send_grants(true);
                            self.direct_enter(now);
                        }
                    }
                    _ => {}
                }
                self.direct_send_grants(false);
            }
        }
    }

    fn direct_availability_for(
        &self,
        key: &RosterKey,
        other: &RosterKey,
    ) -> Option<DirectAvailability> {
        let peer = self.roster.get(key)?;
        let claim = peer.direct?;
        if !peer.direct_negotiated || !claim.native {
            return None;
        }
        let unavailable = |reason| DirectAvailability {
            state: DirectAvailabilityState::Unavailable,
            reason: Some(reason),
        };
        if !self.deps.direct.usable() || !claim.eligible {
            return Some(unavailable(DirectAvailabilityReason::Disabled));
        }
        let other = self.roster.get(other)?;
        match other.direct {
            Some(claim) if !claim.native => Some(unavailable(DirectAvailabilityReason::PeerWeb)),
            Some(claim) if other.direct_negotiated && claim.eligible => Some(DirectAvailability {
                state: DirectAvailabilityState::Available,
                reason: None,
            }),
            Some(claim) if !claim.eligible => Some(unavailable(DirectAvailabilityReason::Disabled)),
            _ => Some(unavailable(DirectAvailabilityReason::PeerUnsupported)),
        }
    }

    fn settle_direct_availability(&mut self) {
        let keys = self.roster.keys();
        self.direct.availability.retain(|key, _| keys.contains(key));
        self.direct.reduced.retain(|key, _| keys.contains(key));
        if !self.direct_call_room() || keys.len() != 2 || self.roster.users() != 2 {
            return;
        }
        for (index, key) in keys.iter().enumerate() {
            let other = &keys[1 - index];
            if self.roster.get(key).is_none_or(|peer| peer.roster_pending) {
                continue;
            }
            let Some(availability) = self.direct_availability_for(key, other) else {
                continue;
            };
            if self.direct.availability.get(key) == Some(&availability) {
                continue;
            }
            self.direct.availability.insert(key.clone(), availability);
            self.direct_send(
                key,
                VoiceOpcode::DirectAvailability,
                availability.to_value(),
            );
        }
    }

    fn arm_direct_wake(&mut self, now: Instant) {
        let standby = self
            .direct
            .attempt
            .as_ref()
            .is_some_and(|attempt| attempt.phase == Phase::Standby);
        let ringing = self.direct.ringing.filter(|at| *at > now);
        let due = if self.direct_mesh_room() {
            self.mesh_wake_at().filter(|at| *at > now)
        } else if self.direct.attempt.is_none() || standby {
            self.direct_stable_at()
                .map(|at| self.direct.retry_at.map_or(at, |retry| retry.max(at)))
                .map(|at| {
                    self.direct_switches_free_at()
                        .map_or(at, |free| free.max(at))
                })
                .filter(|at| *at > now)
                .into_iter()
                .chain(ringing)
                .min()
        } else {
            None
        };
        if self.direct.wake.map(|(at, _)| at) == due {
            return;
        }
        if let Some((_, timer)) = self.direct.wake.take() {
            self.timers.cancel(Some(timer));
        }
        if let Some(at) = due {
            let timer = self.timers.arm(
                at,
                TimerKind::Direct {
                    generation: self.direct.generation,
                    kind: DirectTimer::Wake,
                },
            );
            self.direct.wake = Some((at, timer));
        }
    }
}
