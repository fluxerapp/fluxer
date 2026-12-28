// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Duration;

use fluxer_voice_dave::server::Roster as DaveRoster;
use fluxer_voice_protocol::signalling::{
    VOICE_BACKUP_VIDEO_QUALITY_MAX, VOICE_CLIENT_FLAGS_NONE, VOICE_CLIENT_PLATFORM_DESKTOP,
    VoiceOpcode,
};
use fluxer_voice_protocol::stage::StageRole;
use serde_json::{Value, json};
use tokio::time::Instant;

use crate::channel::api::{AttachMedia, RosterEntry, RosterKey, TokenRef};
use crate::channel::codec::VIDEO_CODEC_DEFAULT;
use crate::channel::fanout::Recipient;
use crate::channel::media::{
    MediaAssignment, PublishedMedia, SpeakingReport, main_screen_frame, silent_microphone,
    speaking_frame, state_frames,
};
use crate::channel::peer::PendingLoss;
use crate::channel::qos::PeerQos;
use crate::channel::room::{Room, TimerKind};
use crate::channel::stage::{StageCensus, StageCounts};
use crate::config::Config;
use crate::control::events::LeaveReason;
use crate::control::pending::ControlVersions;
use crate::dave::host::{peer_key, peer_view};
use crate::signalling::api::SessionHandle;
use crate::signalling::payload::{Codec, FRAME_BYTES_MAX};
use crate::signalling::resume::{Offer, PeerReplay, ServerFrame};

pub const BOOTSTRAP_CONCURRENCY_MAX: usize = 64;
pub const DELIVERY_RETRY: Duration = Duration::from_millis(5);
pub const JOIN_ANNOUNCEMENT_FRAMES: usize = 3;
const DELIVERY_DEADLINE: Duration = Duration::from_secs(30);
const CLIENTS_CONNECT_ENVELOPE_BYTES: usize = 64;
const CLIENTS_CONNECT_ENTRY_SEPARATOR_BYTES: usize = 6;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RoomLimits {
    pub connections_max: Option<u32>,
    pub connections_hard_max: u32,
    pub users_max: Option<u32>,
    pub camera_publishers_max: Option<u32>,
}

impl RoomLimits {
    pub fn from_config(config: &Config) -> Self {
        Self {
            connections_max: config.room_connections_max,
            connections_hard_max: config.budget.room_connections_hard_max,
            users_max: config.room_users_max,
            camera_publishers_max: config.camera_publishers_max,
        }
    }

    pub fn connections_limit(&self) -> usize {
        let limit = self
            .connections_max
            .map_or(self.connections_hard_max, |max| {
                max.min(self.connections_hard_max)
            });
        usize::try_from(limit).expect("room limits fit in usize")
    }

    pub fn hard_limit(&self) -> usize {
        usize::try_from(self.connections_hard_max).expect("room limits fit in usize")
    }

    pub fn users_limit(&self) -> Option<usize> {
        self.users_max
            .map(|max| usize::try_from(max).expect("room limits fit in usize"))
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TimerId(pub u64);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RetryEntry {
    pub generation: u64,
    pub attempts: u32,
    pub deadline: Instant,
    pub timer: TimerId,
}

#[derive(Debug)]
pub struct Bootstrap {
    pub generation: u64,
    pub deadline: Instant,
    pub frames: VecDeque<ServerFrame>,
    pub timer: Option<TimerId>,
}

pub fn clients_connect(keys: &[RosterKey]) -> Value {
    json!({
        "user_ids": keys.iter().map(|key| key.user_id.to_string()).collect::<Vec<_>>(),
        "session_ids": keys.iter().map(|key| key.connection_id.as_str()).collect::<Vec<_>>(),
    })
}

pub fn clients_connect_frames(keys: &[RosterKey], frame_bytes_max: usize) -> Vec<Value> {
    let mut frames = Vec::new();
    let mut start = 0;
    let mut bytes = CLIENTS_CONNECT_ENVELOPE_BYTES;
    for (index, key) in keys.iter().enumerate() {
        let entry = key.user_id.to_string().len()
            + key.connection_id.len()
            + CLIENTS_CONNECT_ENTRY_SEPARATOR_BYTES;
        if index > start && bytes + entry > frame_bytes_max {
            frames.push(clients_connect(&keys[start..index]));
            start = index;
            bytes = CLIENTS_CONNECT_ENVELOPE_BYTES;
        }
        bytes += entry;
    }
    if start < keys.len() || keys.is_empty() {
        frames.push(clients_connect(&keys[start..]));
    }
    frames
}

pub fn client_flags(key: &RosterKey) -> Value {
    json!({
        "user_id": key.user_id.to_string(),
        "session_id": key.connection_id,
        "flags": VOICE_CLIENT_FLAGS_NONE,
    })
}

pub fn client_platform(key: &RosterKey, platform: u64) -> Value {
    json!({
        "user_id": key.user_id.to_string(),
        "session_id": key.connection_id,
        "platform": platform,
    })
}

pub fn client_disconnect(key: &RosterKey) -> Value {
    json!({"user_id": key.user_id.to_string(), "session_id": key.connection_id})
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ControlRecord {
    pub token: TokenRef,
    pub metadata: String,
    pub joined_at_ms: u64,
    pub versions: ControlVersions,
}

#[derive(Debug)]
pub struct Peer {
    pub control: ControlRecord,
    pub entry: RosterEntry,
    pub replay: PeerReplay,
    pub grace: Option<TimerId>,
    pub roster_pending: bool,
    pub bootstrap: Option<Bootstrap>,
    pub removal_retry: Option<RetryEntry>,
    pub media_connected: bool,
    pub media_withdrawn: bool,
    pub dave_keyed: bool,
    pub joined: bool,
    pub leaving: Option<LeaveReason>,
    pub media: MediaAssignment,
    pub published: PublishedMedia,
    pub video: bool,
    pub codecs: Vec<Codec>,
    pub video_codec: String,
    pub screen_codec: String,
    pub backup_codec: Option<&'static str>,
    pub backup_quality: u8,
    pub backup_stop: Option<CodecHold>,
    pub primary_hold: Option<CodecHold>,
    pub backup_check: Option<BackupCheck>,
    pub backup_failed: Vec<&'static str>,
    pub camera_hold: Option<TimerId>,
    pub qos: Option<PeerQos>,
    pub link_frames_dropped: std::sync::atomic::AtomicBool,
    pub audio_dtx: bool,
    pub platform: u64,
    pub direct: Option<crate::auth::DirectClaim>,
    pub direct_negotiated: bool,
    pub screen_main: bool,
    pub video_source: bool,
    pub direct_consent: bool,
    pub direct_consent_seq: u64,
    pub direct_relay_only: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CodecHold {
    pub timer: TimerId,
    pub due: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct BackupCheck {
    pub timer: Option<TimerId>,
    pub camera_live: bool,
}

impl Peer {
    pub fn new(entry: RosterEntry, session: SessionHandle, media: AttachMedia) -> Self {
        Self {
            control: ControlRecord::default(),
            entry,
            replay: PeerReplay::new(session),
            grace: None,
            roster_pending: true,
            bootstrap: None,
            removal_retry: None,
            media_connected: false,
            media_withdrawn: false,
            dave_keyed: false,
            joined: false,
            leaving: None,
            media: media.assignment,
            published: PublishedMedia::default(),
            video: media.video,
            codecs: media.codecs,
            video_codec: VIDEO_CODEC_DEFAULT.to_owned(),
            screen_codec: VIDEO_CODEC_DEFAULT.to_owned(),
            backup_codec: None,
            backup_quality: VOICE_BACKUP_VIDEO_QUALITY_MAX,
            backup_stop: None,
            primary_hold: None,
            backup_check: None,
            backup_failed: Vec::new(),
            camera_hold: None,
            qos: media.qos.map(|qos| PeerQos::new(*qos)),
            link_frames_dropped: std::sync::atomic::AtomicBool::new(false),
            audio_dtx: media.audio_dtx,
            platform: media.platform,
            direct: media.direct,
            direct_negotiated: media.direct_negotiated,
            screen_main: media.screen_main,
            video_source: media.video_source,
            direct_consent: media.direct.is_some_and(|claim| claim.consent),
            direct_consent_seq: 0,
            direct_relay_only: false,
        }
    }

    pub fn session(&self) -> Option<&SessionHandle> {
        self.replay.session()
    }
}

#[derive(Debug, Default)]
pub struct Roster {
    peers: BTreeMap<RosterKey, Peer>,
    users: BTreeMap<u64, usize>,
    fanout_recipients: Option<Arc<[Recipient]>>,
    dave: DaveRoster,
    remote: BTreeSet<RosterKey>,
    members: Arc<AtomicUsize>,
    stage_speakers: BTreeSet<RosterKey>,
    stage_audience: usize,
    census: Arc<StageCensus>,
    removed: Option<(RosterKey, Option<StageRole>)>,
    replaced: Option<(RosterKey, Option<StageRole>)>,
    bootstraps: BTreeSet<RosterKey>,
    without_audio_dtx: usize,
    pub audio_dtx_joined: BTreeSet<RosterKey>,
    pub qos_dirty: BTreeSet<u64>,
}

impl Roster {
    pub fn members(&self) -> Arc<AtomicUsize> {
        Arc::clone(&self.members)
    }

    pub fn census(&self) -> Arc<StageCensus> {
        Arc::clone(&self.census)
    }

    pub fn stage_counts(&self) -> StageCounts {
        StageCounts {
            speakers: self.stage_speakers.len(),
            audience: self.stage_audience,
        }
    }

    pub fn take_replaced(&mut self, key: &RosterKey) -> Option<Option<StageRole>> {
        let (replaced, role) = self.replaced.take()?;
        (replaced == *key).then_some(role)
    }

    pub fn stage_speakers(&self) -> impl Iterator<Item = &RosterKey> {
        self.stage_speakers.iter()
    }

    pub fn restage(&mut self, key: &RosterKey, from: Option<StageRole>, to: Option<StageRole>) {
        if from == to {
            return;
        }
        assert!(self.peers.contains_key(key));
        self.count_stage(key, from, false);
        self.count_stage(key, to, true);
    }

    fn count_stage(&mut self, key: &RosterKey, role: Option<StageRole>, present: bool) {
        match (role, present) {
            (None, _) => return,
            (Some(StageRole::Speaker), true) => {
                assert!(self.stage_speakers.insert(key.clone()));
            }
            (Some(StageRole::Speaker), false) => {
                assert!(self.stage_speakers.remove(key));
            }
            (Some(StageRole::Audience), true) => self.stage_audience += 1,
            (Some(StageRole::Audience), false) => {
                self.stage_audience = self
                    .stage_audience
                    .checked_sub(1)
                    .expect("an audience member leaves only after it was counted");
            }
        }
        assert!(self.stage_speakers.len() + self.stage_audience <= self.peers.len());
        self.census.publish(self.stage_counts());
    }

    fn publish_members(&self) {
        self.members.store(self.peers.len(), Ordering::Relaxed);
    }

    pub fn without_audio_dtx(&self) -> usize {
        self.without_audio_dtx
    }

    pub fn has_remote(&self) -> bool {
        !self.remote.is_empty()
    }

    pub fn len(&self) -> usize {
        self.peers.len()
    }

    pub fn is_empty(&self) -> bool {
        self.peers.is_empty()
    }

    pub fn users(&self) -> usize {
        self.users.len()
    }

    pub fn contains(&self, key: &RosterKey) -> bool {
        self.peers.contains_key(key)
    }

    pub fn get(&self, key: &RosterKey) -> Option<&Peer> {
        self.peers.get(key)
    }

    pub fn get_mut(&mut self, key: &RosterKey) -> Option<&mut Peer> {
        self.peers.get_mut(key)
    }

    pub fn peers(&self) -> impl Iterator<Item = &Peer> {
        self.peers.values()
    }

    pub fn dave(&self) -> &DaveRoster {
        &self.dave
    }

    pub fn activate(&mut self, key: &RosterKey) -> Option<&mut Peer> {
        let peer = self.peers.get_mut(key)?;
        peer.roster_pending = false;
        if let Some(view) = self.dave.get_mut(&peer_key(key)) {
            view.roster_pending = false;
        }
        Some(peer)
    }

    pub fn of_user(&self, user_id: u64) -> impl Iterator<Item = (&RosterKey, &Peer)> {
        let from = RosterKey {
            user_id,
            connection_id: String::new(),
        };
        self.peers
            .range(from..)
            .take_while(move |(key, _)| key.user_id == user_id)
    }

    pub fn keys(&self) -> Vec<RosterKey> {
        self.peers.keys().cloned().collect()
    }

    pub fn user_keys(&self, user_id: u64) -> impl Iterator<Item = &RosterKey> {
        let first = RosterKey {
            user_id,
            connection_id: String::new(),
        };
        self.peers
            .range(first..)
            .map(|(key, _)| key)
            .take_while(move |key| key.user_id == user_id)
    }

    pub fn fanout_recipients(&mut self) -> Arc<[Recipient]> {
        let peers = &self.peers;
        Arc::clone(
            self.fanout_recipients
                .get_or_insert_with(|| peers.keys().cloned().map(Arc::new).collect()),
        )
    }

    pub fn after(&self, cursor: Option<&RosterKey>) -> impl Iterator<Item = (&RosterKey, &Peer)> {
        use std::ops::Bound;
        let lower = match cursor {
            Some(cursor) => Bound::Excluded(cursor.clone()),
            None => Bound::Unbounded,
        };
        self.peers.range((lower, Bound::Unbounded))
    }

    pub fn running_bootstraps(&self) -> usize {
        self.bootstraps
            .iter()
            .filter(|key| self.bootstrap_running(key))
            .count()
    }

    fn bootstrap_running(&self, key: &RosterKey) -> bool {
        self.peers
            .get(key)
            .is_some_and(|peer| peer.bootstrap.is_some())
    }

    pub fn bootstrap_started(&mut self, key: &RosterKey) {
        let mut bootstraps = std::mem::take(&mut self.bootstraps);
        bootstraps.retain(|running| self.bootstrap_running(running));
        bootstraps.insert(key.clone());
        self.bootstraps = bootstraps;
    }

    pub fn admits(&self, key: &RosterKey, limits: &RoomLimits) -> bool {
        self.admits_alongside(key, limits, &[])
    }

    pub fn admits_alongside(
        &self,
        key: &RosterKey,
        limits: &RoomLimits,
        outstanding: &[&RosterKey],
    ) -> bool {
        if self.contains(key) {
            return true;
        }
        let outstanding: BTreeSet<&RosterKey> = outstanding
            .iter()
            .copied()
            .filter(|other| *other != key && !self.contains(other))
            .collect();
        if self.len() + self.remote.len() + outstanding.len() >= limits.connections_limit() {
            return false;
        }
        let Some(users_max) = limits.users_limit() else {
            return true;
        };
        if self.users.contains_key(&key.user_id)
            || outstanding.iter().any(|other| other.user_id == key.user_id)
        {
            return true;
        }
        let outstanding_users: BTreeSet<u64> = outstanding
            .iter()
            .map(|other| other.user_id)
            .filter(|user_id| !self.users.contains_key(user_id))
            .collect();
        self.users() + outstanding_users.len() < users_max
    }

    pub fn bootstrap_slot_available(&self, key: &RosterKey) -> bool {
        self.get(key).is_some_and(|peer| peer.bootstrap.is_some())
            || self.running_bootstraps() < BOOTSTRAP_CONCURRENCY_MAX
    }

    pub fn insert(&mut self, peer: Peer) {
        let key = peer.entry.key.clone();
        assert!(
            !self.peers.contains_key(&key),
            "a roster key is inserted only after the replaced peer left"
        );
        if self.remote.remove(&key) {
            self.release_user(key.user_id);
        }
        *self.users.entry(key.user_id).or_default() += 1;
        self.dave
            .insert(peer_key(&key), peer_view(&key, peer.roster_pending));
        self.qos_dirty.insert(key.user_id);
        let role = peer.entry.grant.stage_role;
        self.replaced = self.removed.take().filter(|(removed, _)| *removed == key);
        if peer.audio_dtx {
            self.audio_dtx_joined.insert(key.clone());
        } else {
            self.without_audio_dtx += 1;
        }
        self.peers.insert(key.clone(), peer);
        self.count_stage(&key, role, true);
        self.fanout_recipients = None;
        self.publish_members();
    }

    pub fn insert_remote(&mut self, key: &RosterKey, view: fluxer_voice_dave::server::PeerView) {
        if self.peers.contains_key(key) || !self.remote.insert(key.clone()) {
            return;
        }
        *self.users.entry(key.user_id).or_default() += 1;
        self.dave.insert(peer_key(key), view);
    }

    pub fn remove_remote(&mut self, key: &RosterKey) -> bool {
        if !self.remote.remove(key) {
            return false;
        }
        self.dave.remove(&peer_key(key));
        self.release_user(key.user_id);
        true
    }

    pub fn activate_remote(&mut self, key: &RosterKey) {
        self.set_remote_pending(key, false);
    }

    pub fn set_remote_pending(&mut self, key: &RosterKey, roster_pending: bool) {
        if self.remote.contains(key)
            && let Some(view) = self.dave.get_mut(&peer_key(key))
        {
            view.roster_pending = roster_pending;
        }
    }

    pub fn remote_keys(&self) -> impl Iterator<Item = &RosterKey> {
        self.remote.iter()
    }

    fn release_user(&mut self, user_id: u64) {
        let count = self
            .users
            .get_mut(&user_id)
            .expect("every roster peer counts toward its user");
        *count -= 1;
        if *count == 0 {
            self.users.remove(&user_id);
        }
    }

    pub fn remove(&mut self, key: &RosterKey) -> Option<Peer> {
        self.removed = None;
        let peer = self.peers.remove(key)?;
        if peer.audio_dtx {
            self.audio_dtx_joined.remove(key);
        } else {
            self.without_audio_dtx -= 1;
        }
        self.count_stage(key, peer.entry.grant.stage_role, false);
        self.removed = Some((key.clone(), peer.entry.grant.stage_role));
        self.fanout_recipients = None;
        self.qos_dirty.insert(key.user_id);
        self.dave.remove(&peer_key(key));
        self.release_user(key.user_id);
        self.publish_members();
        Some(peer)
    }

    pub fn drain(&mut self) -> Vec<Peer> {
        self.qos_dirty.extend(self.users.keys().copied());
        self.users.clear();
        self.remote.clear();
        self.fanout_recipients = None;
        self.dave.clear();
        self.stage_speakers.clear();
        self.stage_audience = 0;
        self.removed = None;
        self.replaced = None;
        self.bootstraps.clear();
        self.without_audio_dtx = 0;
        self.audio_dtx_joined.clear();
        self.census.publish(StageCounts::default());
        let peers = std::mem::take(&mut self.peers).into_values().collect();
        self.publish_members();
        peers
    }
}

impl Room {
    pub(super) fn start_bootstrap(&mut self, key: &RosterKey, participants: Vec<RosterKey>) {
        let now = Instant::now();
        let mut participants = if self.mode().is_stage() {
            self.stage_replaced(key);
            self.stage_listed_except(key)
        } else {
            participants
        };
        participants.extend(self.roster.remote_keys().cloned());
        participants.sort();
        participants.dedup();
        participants.retain(|other| other != key);
        let frames = self.bootstrap_frames(key, &participants);
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        if let Some(previous) = peer.bootstrap.take() {
            self.timers.cancel(previous.timer);
        }
        let timer = self
            .timers
            .arm(now, TimerKind::BootstrapContinue(key.clone()));
        let Some(peer) = self.roster.get_mut(key) else {
            self.timers.cancel(Some(timer));
            return;
        };
        peer.bootstrap = Some(Bootstrap {
            generation: peer.entry.generation,
            deadline: now + DELIVERY_DEADLINE,
            frames,
            timer: Some(timer),
        });
        self.roster.bootstrap_started(key);
    }

    fn bootstrap_frames(
        &self,
        key: &RosterKey,
        participants: &[RosterKey],
    ) -> VecDeque<ServerFrame> {
        let qos_fields = self.qos_negotiation(key).is_negotiated();
        let mut frames: VecDeque<ServerFrame> =
            clients_connect_frames(participants, FRAME_BYTES_MAX)
                .into_iter()
                .map(|d| ServerFrame::text(VoiceOpcode::ClientsConnect, d))
                .collect();
        let described: &[RosterKey] = if self.id.is_stream() {
            &[]
        } else {
            participants
        };
        for other in described {
            frames.push_back(ServerFrame::text(
                VoiceOpcode::ClientFlags,
                client_flags(other),
            ));
            frames.push_back(ServerFrame::text(
                VoiceOpcode::ClientPlatform,
                client_platform(other, self.platform_of(other)),
            ));
        }
        let reads_source = self.reads_video_source(key);
        for op in [VoiceOpcode::Speaking, VoiceOpcode::Video] {
            for other in participants {
                let state = self
                    .roster
                    .get(other)
                    .map(|peer| self.local_state_frames(other, peer, op, qos_fields))
                    .or_else(|| self.stage_remote_state_frames(other, op))
                    .unwrap_or_else(|| self.remote_state_frames(other, op, qos_fields));
                frames.extend(
                    state
                        .into_iter()
                        .filter(|(op, d)| reads_source || !main_screen_frame(*op, d))
                        .map(|(op, d)| ServerFrame::text(op, d)),
                );
            }
        }
        frames
    }

    fn local_state_frames(
        &self,
        key: &RosterKey,
        peer: &Peer,
        op: VoiceOpcode,
        qos_fields: bool,
    ) -> Vec<(VoiceOpcode, Value)> {
        let mut frames = state_frames(key, peer, op, qos_fields);
        if op == VoiceOpcode::Speaking
            && peer.published.microphone.is_none()
            && let Some(report) = self.unspoken_microphone(peer)
        {
            frames.insert(0, (op, speaking_frame(key, report)));
        }
        frames
    }

    pub(super) fn unspoken_microphone(&self, peer: &Peer) -> Option<SpeakingReport> {
        if self.id.is_stream() {
            return None;
        }
        silent_microphone(peer)
    }

    pub(super) fn platform_of(&self, key: &RosterKey) -> u64 {
        self.roster
            .get(key)
            .map(|peer| peer.platform)
            .or_else(|| self.span_remote(key).map(|remote| remote.snapshot.platform))
            .or_else(|| {
                self.mode()
                    .remote_snapshot(key)
                    .map(|remote| remote.platform)
            })
            .unwrap_or(VOICE_CLIENT_PLATFORM_DESKTOP)
    }

    pub(super) fn bootstrap_continue(&mut self, key: &RosterKey, timer: TimerId, now: Instant) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let attached = peer.replay.session().is_some();
        let Some(bootstrap) = peer
            .bootstrap
            .as_mut()
            .filter(|bootstrap| bootstrap.timer == Some(timer))
        else {
            return;
        };
        bootstrap.timer = None;
        if bootstrap.generation != peer.entry.generation || !peer.roster_pending || !attached {
            peer.bootstrap = None;
            return;
        }
        if now >= bootstrap.deadline {
            self.detach_roster_pending(key, PendingLoss::Expired);
            return;
        }
        match self.step_bootstrap(key) {
            Step::Retry => {
                let timer = self.timers.arm(
                    now + DELIVERY_RETRY,
                    TimerKind::BootstrapContinue(key.clone()),
                );
                if let Some(bootstrap) = self
                    .roster
                    .get_mut(key)
                    .and_then(|peer| peer.bootstrap.as_mut())
                {
                    bootstrap.timer = Some(timer);
                }
            }
            Step::Activate => self.activate_peer(key),
            Step::Gone => self.detach_owner(key),
            Step::EncodingFailed => self.detach_roster_pending(key, PendingLoss::EncodingFailed),
        }
    }

    fn step_bootstrap(&mut self, key: &RosterKey) -> Step {
        self.replay_bytes.sessions = self.roster.len();
        let peer = self
            .roster
            .get_mut(key)
            .expect("the bootstrap step runs for a present peer");
        let bootstrap = peer
            .bootstrap
            .as_mut()
            .expect("the bootstrap step runs for a running bootstrap");
        if peer.replay.session().is_none_or(SessionHandle::is_closed) {
            return Step::Gone;
        }
        while let Some(frame) = bootstrap.frames.front().cloned() {
            match peer.replay.offer_bootstrap(frame, &mut self.replay_bytes) {
                Ok(Offer::Sent { .. }) => {
                    bootstrap.frames.pop_front();
                }
                Ok(Offer::Backpressured) => return Step::Retry,
                Ok(Offer::Complete) => unreachable!("a bootstrap offer always has a frame"),
                Err(_) => return Step::EncodingFailed,
            }
        }
        loop {
            match peer.replay.offer_deferred(&mut self.replay_bytes) {
                Ok(Offer::Sent { .. }) => {}
                Ok(Offer::Complete) => return Step::Activate,
                Ok(Offer::Backpressured) => return Step::Retry,
                Err(_) => return Step::EncodingFailed,
            }
        }
    }

    fn activate_peer(&mut self, key: &RosterKey) {
        let Some(peer) = self.roster.activate(key) else {
            return;
        };
        peer.bootstrap = None;
        if self.mode().is_stage() {
            self.stage_activated(key);
        } else {
            self.dave_joined(key);
        }
    }
}

enum Step {
    Retry,
    Activate,
    Gone,
    EncodingFailed,
}
