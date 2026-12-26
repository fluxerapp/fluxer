// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::time::Duration;

use fluxer_voice_protocol::signalling::{
    VOICE_BACKUP_VIDEO_CODEC_STOP_MS, VOICE_BACKUP_VIDEO_CODECS, VOICE_BACKUP_VIDEO_QUALITY_MAX,
    VOICE_CAMERA_BACKUP_RID, VOICE_CAMERA_VIDEO_CODECS, VOICE_SESSION_UPDATE_AUDIO_CODEC_FIELD,
    VOICE_SESSION_UPDATE_BACKUP_VIDEO_CODEC_FIELD, VOICE_SESSION_UPDATE_BACKUP_VIDEO_QUALITY_FIELD,
    VOICE_SESSION_UPDATE_VIDEO_CODEC_FIELD, VoiceMediaSource, VoiceOpcode,
};
use serde_json::{Map, Value};
use tokio::time::Instant;

use crate::channel::api::{MediaPermissions, OwnerToken, RosterKey};
use crate::channel::media::{MediaRefusal, PublishedMedia, SourceState};
use crate::channel::room::{MEDIA_MUTATION_DEADLINE, Room, TimerKind};
use crate::channel::roster::{BackupCheck, CodecHold, Peer, Roster, TimerId};
use crate::sfu::api::Request;
use crate::sfu::control::proto::{self, CodecType, SessionCodecState, SessionRef};
use crate::signalling::payload::Codec;
use crate::signalling::ready::AUDIO_CODEC;

pub const VIDEO_CODEC_DEFAULT: &str = "H264";
pub const CODEC_WINDOW: Duration = Duration::from_millis(500);
pub const CODEC_RECOMPUTE_BATCH_MAX: usize = 256;
pub const BACKUP_STOP_DELAY: Duration =
    Duration::from_millis(VOICE_BACKUP_VIDEO_CODEC_STOP_MS as u64);
pub const BACKUP_START_GRACE: Duration = Duration::from_secs(2);
pub const BACKUP_START_DEADLINE: Duration = CODEC_WINDOW.saturating_add(BACKUP_START_GRACE);
const VIDEO_CODECS: [&str; 5] = ["AV1", "H265", "H264", "VP9", "VP8"];

pub type UniversalDecoders = BTreeMap<&'static str, bool>;

#[derive(Debug, Default)]
pub struct CodecWindow {
    window: Option<Instant>,
    running: bool,
    follow_up: bool,
    capabilities: UniversalDecoders,
}

impl CodecWindow {
    pub fn capabilities_changed(&mut self, capabilities: UniversalDecoders) -> bool {
        if self.capabilities == capabilities {
            return false;
        }
        self.capabilities = capabilities;
        true
    }

    pub fn changed(&mut self, now: Instant) -> Option<Instant> {
        if self.running {
            self.follow_up = true;
            return None;
        }
        if self.window.is_some() {
            return None;
        }
        let at = now + CODEC_WINDOW;
        self.window = Some(at);
        Some(at)
    }

    pub fn fire(&mut self, now: Instant) -> bool {
        match self.window {
            Some(at) if now >= at => {
                self.window = None;
                self.running = true;
                true
            }
            _ => false,
        }
    }

    pub fn finish(&mut self) -> bool {
        assert!(self.running, "only a running recompute finishes");
        self.running = std::mem::take(&mut self.follow_up);
        self.running
    }

    pub fn clear(&mut self) {
        *self = Self::default();
    }
}

#[derive(Debug, Default, PartialEq, Eq)]
pub struct DecoderCounts {
    video_peers: usize,
    decoders: BTreeMap<&'static str, usize>,
}

impl DecoderCounts {
    pub fn of(roster: &Roster) -> Self {
        let mut counts = Self::default();
        for peer in roster.peers() {
            if let Some(decoders) = decoder_set(peer.video, &peer.codecs) {
                counts.video_peers += 1;
                for codec in decoders {
                    *counts.decoders.entry(codec).or_default() += 1;
                }
            }
        }
        counts
    }

    pub fn universal(&self) -> UniversalDecoders {
        if self.video_peers == 0 {
            return UniversalDecoders::new();
        }
        VIDEO_CODECS
            .into_iter()
            .filter_map(|codec| {
                let decoders = self.decoders.get(codec).copied().unwrap_or(0);
                match self.video_peers - decoders {
                    0 => Some((codec, true)),
                    1 => Some((codec, false)),
                    _ => None,
                }
            })
            .collect()
    }
}

fn video_codec_name(name: &str) -> Option<&'static str> {
    VIDEO_CODECS.into_iter().find(|known| *known == name)
}

pub fn decoder_set(video: bool, codecs: &[Codec]) -> Option<BTreeSet<&'static str>> {
    video.then(|| video_decoders(codecs))
}

fn video_decoders(codecs: &[Codec]) -> BTreeSet<&'static str> {
    codecs
        .iter()
        .filter(|codec| codec.media_type == "video" && codec.decode)
        .filter_map(|codec| video_codec_name(&codec.name))
        .collect()
}

fn watcher_decoders(codecs: &[Codec]) -> Option<BTreeSet<&'static str>> {
    Some(video_decoders(codecs)).filter(|decoders| !decoders.is_empty())
}

fn encodes(codecs: &[Codec], name: &str) -> bool {
    codecs
        .iter()
        .any(|codec| codec.media_type == "video" && codec.encode && codec.name == name)
}

pub fn negotiate(
    video: bool,
    codecs: &[Codec],
    counts: &DecoderCounts,
    viewers: &[BTreeSet<&'static str>],
) -> &'static str {
    let mut candidates: Vec<(u32, &'static str)> = codecs
        .iter()
        .filter(|codec| codec.media_type == "video" && codec.encode && codec.priority > 0)
        .filter_map(|codec| Some((codec.priority, video_codec_name(&codec.name)?)))
        .collect();
    candidates.sort_unstable();
    let Some(own_decoders) = decoder_set(video, codecs) else {
        return candidates
            .first()
            .map_or(VIDEO_CODEC_DEFAULT, |(_, codec)| codec);
    };
    let others = counts
        .video_peers
        .checked_sub(1)
        .expect("a video sender counts toward the video peers");
    let decodable = candidates.iter().find(|(_, codec)| {
        let decoders = counts.decoders.get(codec).copied().unwrap_or(0);
        let own = usize::from(own_decoders.contains(codec));
        assert!(decoders >= own, "a sender's own decoder is counted");
        decoders - own == others && viewers.iter().all(|decoders| decoders.contains(codec))
    });
    let watched = || {
        candidates.iter().find(|(_, codec)| {
            !viewers.is_empty() && viewers.iter().all(|decoders| decoders.contains(codec))
        })
    };
    decodable
        .or_else(watched)
        .or(candidates.first())
        .map_or(VIDEO_CODEC_DEFAULT, |(_, codec)| codec)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CameraCodecs {
    pub primary: &'static str,
    pub backup: Option<&'static str>,
}

pub fn camera_codecs(
    video: bool,
    codecs: &[Codec],
    audience: &[BTreeSet<&'static str>],
    offers_backup: bool,
    failed: &[&'static str],
    fallback: &'static str,
) -> CameraCodecs {
    let encodable = camera_encodable(video, codecs, offers_backup);
    let Some(best) = encodable.first().copied() else {
        return CameraCodecs {
            primary: fallback,
            backup: None,
        };
    };
    let primary = encodable
        .iter()
        .copied()
        .find(|name| audience.iter().any(|decoders| decoders.contains(name)))
        .unwrap_or(best);
    let backup = pick_backup(primary, &encodable, audience, failed);
    if backup.is_none()
        && !failed.is_empty()
        && pick_backup(primary, &encodable, audience, &[]).is_some()
    {
        return CameraCodecs {
            primary: single_camera_codec(&encodable, audience),
            backup: None,
        };
    }
    CameraCodecs { primary, backup }
}

fn single_camera_codec(
    encodable: &[&'static str],
    audience: &[BTreeSet<&'static str>],
) -> &'static str {
    let mut best = encodable[0];
    let mut most = 0;
    for name in encodable.iter().copied() {
        let served = audience
            .iter()
            .filter(|decoders| decoders.contains(name))
            .count();
        if served > most {
            best = name;
            most = served;
        }
    }
    best
}

fn camera_encodable(video: bool, codecs: &[Codec], offers_backup: bool) -> Vec<&'static str> {
    VOICE_CAMERA_VIDEO_CODECS
        .into_iter()
        .filter(|name| video && offers_backup && encodes(codecs, name))
        .collect()
}

fn pick_backup(
    primary: &str,
    encodable: &[&'static str],
    audience: &[BTreeSet<&'static str>],
    failed: &[&'static str],
) -> Option<&'static str> {
    let needing: Vec<&BTreeSet<&'static str>> = audience
        .iter()
        .filter(|decoders| !decoders.contains(primary))
        .collect();
    let mut best: Option<(usize, &'static str)> = None;
    for name in VOICE_BACKUP_VIDEO_CODECS {
        if name == primary || !encodable.contains(&name) || failed.contains(&name) {
            continue;
        }
        let served = needing
            .iter()
            .filter(|decoders| decoders.contains(name))
            .count();
        if served > 0 && best.is_none_or(|(most, _)| served > most) {
            best = Some((served, name));
        }
    }
    best.map(|(_, name)| name)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CameraWatch {
    pub decoders: BTreeSet<&'static str>,
    pub quality: u8,
}

pub fn backup_quality(primary: &str, backup: &str, watches: &[CameraWatch]) -> Option<u8> {
    watches
        .iter()
        .filter(|watch| !watch.decoders.contains(primary) && watch.decoders.contains(backup))
        .map(|watch| watch.quality.min(VOICE_BACKUP_VIDEO_QUALITY_MAX))
        .filter(|quality| *quality > 0)
        .max()
}

fn served(camera: CameraCodecs, audience: &[BTreeSet<&'static str>]) -> usize {
    audience
        .iter()
        .filter(|decoders| {
            decoders.contains(camera.primary)
                || camera
                    .backup
                    .is_some_and(|backup| decoders.contains(backup))
        })
        .count()
}

fn camera_rank(name: &str) -> Option<usize> {
    VOICE_CAMERA_VIDEO_CODECS
        .iter()
        .position(|camera| *camera == name)
}

pub fn held_camera(
    current: &str,
    running: Option<&str>,
    wanted: CameraCodecs,
    video: bool,
    codecs: &[Codec],
    audience: &[BTreeSet<&'static str>],
    failed: &[&'static str],
) -> Option<CameraCodecs> {
    let current_rank = camera_rank(current)?;
    let wanted_rank = camera_rank(wanted.primary)?;
    if current_rank == wanted_rank || (!audience.is_empty() && wanted_rank < current_rank) {
        return None;
    }
    let encodable = camera_encodable(video, codecs, true);
    let primary = VOICE_CAMERA_VIDEO_CODECS[current_rank];
    if !encodable.contains(&primary) {
        return None;
    }
    let held = CameraCodecs {
        primary,
        backup: pick_backup(primary, &encodable, audience, failed),
    };
    let starts_nothing = held.backup.is_none() || held.backup == running;
    (starts_nothing && served(held, audience) >= served(wanted, audience)).then_some(held)
}

fn published_camera(published: &PublishedMedia, permissions: MediaPermissions) -> SourceState {
    published
        .declared(VoiceMediaSource::Camera)
        .map(|state| state.gated(VoiceMediaSource::Camera, permissions))
        .unwrap_or_default()
}

pub fn session_update(peer: &Peer) -> Value {
    let mut d = Map::new();
    d.insert(
        VOICE_SESSION_UPDATE_AUDIO_CODEC_FIELD.to_owned(),
        Value::from(AUDIO_CODEC),
    );
    d.insert(
        VOICE_SESSION_UPDATE_VIDEO_CODEC_FIELD.to_owned(),
        Value::from(peer.video_codec.as_str()),
    );
    if let Some(backup) = peer.backup_codec {
        d.insert(
            VOICE_SESSION_UPDATE_BACKUP_VIDEO_CODEC_FIELD.to_owned(),
            Value::from(backup),
        );
        d.insert(
            VOICE_SESSION_UPDATE_BACKUP_VIDEO_QUALITY_FIELD.to_owned(),
            Value::from(peer.backup_quality),
        );
    }
    Value::Object(d)
}

pub fn stream_session_update(peer: &Peer) -> Value {
    let mut d = Map::new();
    d.insert(
        VOICE_SESSION_UPDATE_AUDIO_CODEC_FIELD.to_owned(),
        Value::from(AUDIO_CODEC),
    );
    d.insert(
        VOICE_SESSION_UPDATE_VIDEO_CODEC_FIELD.to_owned(),
        Value::from(peer.screen_codec.as_str()),
    );
    Value::Object(d)
}

fn screen_codec(peer: &Peer) -> Option<&str> {
    (peer.screen_codec != peer.video_codec).then_some(peer.screen_codec.as_str())
}

fn sfu_codec(codec: &Codec) -> proto::Codec {
    proto::Codec {
        name: codec.name.clone(),
        codec_type: if codec.media_type == "audio" {
            CodecType::Audio
        } else {
            CodecType::Video
        },
        payload_type: codec.payload_type,
        priority: codec.priority,
        rtx_payload_type: codec.rtx_payload_type.unwrap_or(0),
        encode: codec.encode,
        decode: codec.decode,
    }
}

fn codec_state(peer: &Peer) -> SessionCodecState {
    SessionCodecState {
        session: SessionRef {
            user_id: peer.entry.key.user_id,
            session_id: peer.entry.key.connection_id.clone(),
            generation: peer.entry.generation,
        },
        codecs: peer.codecs.iter().map(sfu_codec).collect(),
        negotiated_video_codec: peer.video_codec.clone(),
        negotiated_screen_codec: screen_codec(peer).map(str::to_owned),
        backup_video_codec: peer.backup_codec.map(str::to_owned),
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct Renegotiated {
    changed: bool,
    pending: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Lifecycle {
    Settle,
    Held,
    Windowed,
}

#[derive(Debug)]
pub(super) struct CodecRecompute {
    keys: Vec<RosterKey>,
    next: usize,
}

impl Room {
    pub(super) fn codecs_changed(&mut self) {
        let capabilities = DecoderCounts::of(&self.roster).universal();
        if !self.codec_window.capabilities_changed(capabilities) {
            return;
        }
        self.codec_inputs_changed(Instant::now());
    }

    pub(super) fn codec_inputs_changed(&mut self, now: Instant) {
        if let Some(at) = self.codec_window.changed(now) {
            self.timers.arm(at, TimerKind::CodecWindow);
        }
    }

    pub(super) fn codec_window_due(&mut self, now: Instant) {
        if self.codec_window.fire(now) {
            self.start_codec_recompute(now);
        }
    }

    fn start_codec_recompute(&mut self, now: Instant) {
        self.codec_recompute = Some(CodecRecompute {
            keys: self.roster.keys(),
            next: 0,
        });
        self.timers.arm(now, TimerKind::CodecRecompute);
    }

    pub(super) async fn codec_recompute_due(&mut self, now: Instant) {
        let Some(mut task) = self.codec_recompute.take() else {
            return;
        };
        let counts = DecoderCounts::of(&self.roster);
        let end = (task.next + CODEC_RECOMPUTE_BATCH_MAX).min(task.keys.len());
        let mut changed = Vec::new();
        for key in &task.keys[task.next..end] {
            if self
                .renegotiate(key, &counts, Lifecycle::Windowed, now)
                .changed
            {
                changed.push(key.clone());
            }
        }
        task.next = end;
        self.apply_codec_changes(&changed).await;
        if task.next < task.keys.len() {
            self.codec_recompute = Some(task);
            self.timers.arm(now, TimerKind::CodecRecompute);
        } else if self.codec_window.finish() {
            self.start_codec_recompute(now);
        }
    }

    pub(super) fn backup_stop_due(&mut self, key: &RosterKey, timer: TimerId, now: Instant) {
        let Some(stop) = self
            .roster
            .get_mut(key)
            .and_then(|peer| peer.backup_stop.as_mut())
            .filter(|stop| stop.timer == timer)
        else {
            return;
        };
        stop.due = true;
        self.codec_inputs_changed(now);
    }

    pub(super) fn primary_hold_due(&mut self, key: &RosterKey, timer: TimerId, now: Instant) {
        let Some(hold) = self
            .roster
            .get_mut(key)
            .and_then(|peer| peer.primary_hold.as_mut())
            .filter(|hold| hold.timer == timer)
        else {
            return;
        };
        hold.due = true;
        self.codec_inputs_changed(now);
    }

    pub(super) fn backup_check_due(&mut self, key: &RosterKey, timer: TimerId, now: Instant) {
        let Some(check) = self
            .roster
            .get_mut(key)
            .and_then(|peer| peer.backup_check.as_mut())
            .filter(|check| check.timer == Some(timer))
        else {
            return;
        };
        check.timer = None;
        self.camera_backup_reported(key, now);
    }

    pub(super) fn camera_backup_reported(&mut self, key: &RosterKey, now: Instant) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let Some(codec) = peer.backup_codec else {
            return;
        };
        let Some(check) = peer.backup_check.as_mut() else {
            return;
        };
        let camera = published_camera(&peer.published, peer.entry.grant.permissions());
        let live = camera.primary().is_some();
        let started = live && !check.camera_live;
        check.camera_live = live;
        if started {
            self.timers.cancel(check.timer.take());
            check.timer = Some(self.timers.arm(
                now + BACKUP_START_DEADLINE,
                TimerKind::BackupCheck(key.clone()),
            ));
            return;
        }
        let backup_active = camera
            .streams
            .iter()
            .any(|stream| stream.rid == VOICE_CAMERA_BACKUP_RID && stream.active);
        if check.timer.is_some() || !live || backup_active {
            return;
        }
        tracing::debug!(
            event = "voice_channel_camera_backup_failed",
            room = self.id.0.as_str(),
            codec,
            "voice channel camera backup stayed inactive after its start grace"
        );
        if !peer.backup_failed.contains(&codec) {
            peer.backup_failed.push(codec);
        }
        peer.backup_check = None;
        self.codec_inputs_changed(now);
    }

    fn camera_audience(&self, key: &RosterKey) -> Vec<CameraWatch> {
        self.sink
            .camera_wants(key)
            .filter(|(subscriber, _)| *subscriber != key)
            .filter_map(|(subscriber, quality)| {
                let peer = self.roster.get(subscriber)?;
                Some(CameraWatch {
                    decoders: watcher_decoders(&peer.codecs)?,
                    quality,
                })
            })
            .collect()
    }

    fn screen_audience(&self, key: &RosterKey) -> Vec<BTreeSet<&'static str>> {
        self.sink
            .screen_watchers(key)
            .filter(|subscriber| *subscriber != key)
            .filter_map(|subscriber| {
                let peer = self.roster.get(subscriber)?;
                watcher_decoders(&peer.codecs)
            })
            .collect()
    }

    fn renegotiate(
        &mut self,
        key: &RosterKey,
        counts: &DecoderCounts,
        lifecycle: Lifecycle,
        now: Instant,
    ) -> Renegotiated {
        let watches = self.camera_audience(key);
        let audience: Vec<BTreeSet<&'static str>> =
            watches.iter().map(|watch| watch.decoders.clone()).collect();
        let viewers = self.screen_audience(key);
        let Some(peer) = self.roster.get_mut(key) else {
            return Renegotiated::default();
        };
        let screen = negotiate(peer.video, &peer.codecs, counts, &viewers);
        let offers_backup = peer.media.offers_camera_backup();
        let wanted = camera_codecs(
            peer.video,
            &peer.codecs,
            &audience,
            offers_backup,
            &peer.backup_failed,
            screen,
        );
        let held = (offers_backup && lifecycle != Lifecycle::Settle)
            .then(|| {
                held_camera(
                    &peer.video_codec,
                    peer.backup_codec,
                    wanted,
                    peer.video,
                    &peer.codecs,
                    &audience,
                    &peer.backup_failed,
                )
            })
            .flatten();
        let camera = match (lifecycle, held) {
            (_, None) => {
                self.timers
                    .cancel(peer.primary_hold.take().map(|hold| hold.timer));
                wanted
            }
            (_, Some(held)) if audience.is_empty() => {
                self.timers
                    .cancel(peer.primary_hold.take().map(|hold| hold.timer));
                held
            }
            (Lifecycle::Windowed, Some(held)) => match peer.primary_hold {
                Some(CodecHold { due: true, .. }) => {
                    self.timers
                        .cancel(peer.primary_hold.take().map(|hold| hold.timer));
                    wanted
                }
                Some(_) => held,
                None => {
                    let timer = self
                        .timers
                        .arm(now + BACKUP_STOP_DELAY, TimerKind::PrimaryHold(key.clone()));
                    peer.primary_hold = Some(CodecHold { timer, due: false });
                    held
                }
            },
            (Lifecycle::Settle | Lifecycle::Held, Some(held)) => held,
        };
        let current = peer.backup_codec.filter(|codec| {
            *codec != camera.primary
                && encodes(&peer.codecs, codec)
                && !peer.backup_failed.contains(codec)
        });
        let backup = match (lifecycle, camera.backup) {
            (Lifecycle::Settle | Lifecycle::Held, _) => {
                if current.is_none() {
                    self.timers
                        .cancel(peer.backup_stop.take().map(|stop| stop.timer));
                }
                current
            }
            (Lifecycle::Windowed, Some(wanted)) => {
                self.timers
                    .cancel(peer.backup_stop.take().map(|stop| stop.timer));
                Some(wanted)
            }
            (Lifecycle::Windowed, None) => match (current, peer.backup_stop) {
                (None, _) | (Some(_), Some(CodecHold { due: true, .. })) => {
                    self.timers
                        .cancel(peer.backup_stop.take().map(|stop| stop.timer));
                    None
                }
                (Some(_), Some(_)) => current,
                (Some(_), None) => {
                    let timer = self
                        .timers
                        .arm(now + BACKUP_STOP_DELAY, TimerKind::BackupStop(key.clone()));
                    peer.backup_stop = Some(CodecHold { timer, due: false });
                    current
                }
            },
        };
        if backup != peer.backup_codec {
            self.timers
                .cancel(peer.backup_check.take().and_then(|check| check.timer));
            if backup.is_some() {
                let timer = self.timers.arm(
                    now + BACKUP_START_DEADLINE,
                    TimerKind::BackupCheck(key.clone()),
                );
                peer.backup_check = Some(BackupCheck {
                    timer: Some(timer),
                    camera_live: published_camera(&peer.published, peer.entry.grant.permissions())
                        .primary()
                        .is_some(),
                });
            }
        }
        let backup_quality = match (lifecycle, backup) {
            (Lifecycle::Windowed, Some(codec)) => {
                backup_quality(camera.primary, codec, &watches).unwrap_or(peer.backup_quality)
            }
            _ => peer.backup_quality,
        };
        let changed = peer.video_codec != camera.primary
            || peer.screen_codec != screen
            || peer.backup_codec != backup
            || (backup.is_some() && peer.backup_quality != backup_quality);
        camera.primary.clone_into(&mut peer.video_codec);
        screen.clone_into(&mut peer.screen_codec);
        peer.backup_codec = backup;
        peer.backup_quality = backup_quality;
        Renegotiated {
            changed,
            pending: camera.backup != backup || (camera != wanted && !audience.is_empty()),
        }
    }

    async fn apply_codec_changes(&mut self, keys: &[RosterKey]) {
        self.declare_codec_states(keys).await;
        for key in keys {
            let Some(peer) = self.roster.get(key) else {
                continue;
            };
            let d = if self.id.is_stream() {
                stream_session_update(peer)
            } else {
                session_update(peer)
            };
            self.deliver_to(key, VoiceOpcode::SessionUpdate, d);
        }
    }

    pub(super) async fn declare_arrival_codecs(&self, peer: &Peer) -> Result<(), String> {
        let request = Request::SetCodecStates {
            channel_id: self.channel_id,
            states: vec![codec_state(peer)],
        };
        self.media(request, MEDIA_MUTATION_DEADLINE).await
    }

    async fn declare_codec_states(&self, keys: &[RosterKey]) {
        let states: Vec<SessionCodecState> = keys
            .iter()
            .filter_map(|key| self.roster.get(key))
            .filter(|peer| !peer.media_withdrawn)
            .map(codec_state)
            .collect();
        if states.is_empty() {
            return;
        }
        let request = Request::SetCodecStates {
            channel_id: self.channel_id,
            states,
        };
        if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
            tracing::warn!(
                event = "voice_channel_codec_states_media_refused",
                room = self.id.0.as_str(),
                code = code.as_str(),
                "voice channel codec states refused by media"
            );
        }
    }

    pub(super) async fn settle_codec(&mut self, key: &RosterKey) -> (String, Option<String>) {
        let counts = DecoderCounts::of(&self.roster);
        let now = Instant::now();
        if self
            .renegotiate(key, &counts, Lifecycle::Settle, now)
            .pending
        {
            self.codec_inputs_changed(now);
        }
        self.declare_codec_states(std::slice::from_ref(key)).await;
        let peer = self
            .roster
            .get(key)
            .expect("a settled peer is in the roster");
        let video = peer.video;
        let codecs = (
            peer.video_codec.clone(),
            screen_codec(peer).map(str::to_owned),
        );
        if video {
            self.codecs_changed();
        }
        codecs
    }

    pub(super) async fn update_codecs(
        &mut self,
        key: &RosterKey,
        owner: OwnerToken,
        codecs: Vec<Codec>,
    ) -> Result<(), MediaRefusal> {
        if !self.owns(key, owner) {
            return Err(MediaRefusal::NoLongerValid);
        }
        let peer = self.roster.get_mut(key).expect("an owned peer is present");
        let before = decoder_set(peer.video, &peer.codecs);
        let watched_before = watcher_decoders(&peer.codecs);
        peer.codecs = codecs;
        let membership_changed = decoder_set(peer.video, &peer.codecs) != before;
        let watched_changed = watcher_decoders(&peer.codecs) != watched_before;
        let counts = DecoderCounts::of(&self.roster);
        let now = Instant::now();
        let renegotiated = self.renegotiate(key, &counts, Lifecycle::Held, now);
        self.declare_codec_states(std::slice::from_ref(key)).await;
        if renegotiated.changed {
            let peer = self.roster.get(key).expect("the updated peer is present");
            let d = if self.id.is_stream() {
                stream_session_update(peer)
            } else {
                session_update(peer)
            };
            self.deliver_to(key, VoiceOpcode::SessionUpdate, d);
        }
        if membership_changed {
            self.codecs_changed();
        }
        if renegotiated.pending || (watched_changed && self.sink.watches_any_video(key)) {
            self.codec_inputs_changed(now);
        }
        Ok(())
    }
}
