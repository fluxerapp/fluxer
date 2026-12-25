// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Weak};

use fluxer_voice_protocol::link::room::PeerLeftReason;
use fluxer_voice_protocol::link::snapshot::PeerSnapshot;
use fluxer_voice_protocol::link::stage::{SpeakerChange, StageSpeaker, StageSpeakingEdge};
use fluxer_voice_protocol::migrate::control::SourceKey;
use fluxer_voice_protocol::signalling::{VoiceMediaSource, VoiceOpcode};
use fluxer_voice_protocol::stage::{
    MediaProtection, RoomKind, StageFacts, StageFactsError, StageRole,
};
use serde_json::Value;
use tokio::time::Instant;

use crate::channel::api::{ChannelError, ChannelHandle, RoomId, RosterKey};
use crate::channel::fanout::fanout_key;
use crate::channel::media::{
    PublishedMedia, SourceState, SpeakingReport, StreamState, replay_frames, speaking_frame,
    video_frame,
};
use crate::channel::room::{MEDIA_MUTATION_DEADLINE, Room};
use crate::channel::roster::{Peer, client_disconnect};
use crate::migrate::link_media::layer_quality;
use crate::qos::events::Reason;
use crate::qos::strikes::{StrikeKey, StrikeKind, StrikeSource};
use crate::sfu::api::Request;
use crate::sfu::qos::QosClass;
use crate::sfu::session::TrackSource;
use crate::signalling::payload::{
    SpeakingSource, speaking_flags_valid_for_source, speaking_has_priority,
    speaking_without_priority,
};
use crate::signalling::session::{RoomDirectory, reason};
use crate::stage::uplink::peer_snapshot;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct StageCounts {
    pub speakers: usize,
    pub audience: usize,
}

#[derive(Debug, Default)]
pub struct StageCensus {
    speakers: AtomicUsize,
    audience: AtomicUsize,
}

impl StageCensus {
    pub fn counts(&self) -> StageCounts {
        StageCounts {
            speakers: self.speakers.load(Ordering::Relaxed),
            audience: self.audience.load(Ordering::Relaxed),
        }
    }

    pub(super) fn publish(&self, counts: StageCounts) {
        self.speakers.store(counts.speakers, Ordering::Relaxed);
        self.audience.store(counts.audience, Ordering::Relaxed);
    }
}

pub trait StagePresence: Send + Sync {
    fn node(&self) -> Arc<str>;
    fn speaker(&self, room: &str, change: SpeakerChange) -> bool;
    fn speakers(&self, room: &str) -> Option<Vec<StageSpeaker>>;
    fn local_speaking(&self, room: &str, conn: &str, ssrc: u32, flags: u8);
    fn speaking(&self, room: &str) -> Vec<StageSpeakingEdge>;
    fn media_opened(&self, room: &str);
    fn holders_yielded(&self, room: &str);
}

#[derive(Debug)]
pub enum StageCommand {
    Tree,
    Roster,
    Installed(Vec<String>),
    Speaking,
    Refused(String),
    Yield { room: String, ssrcs: Vec<u32> },
    Renumber { conn: String, ssrc: u32 },
}

#[derive(Debug)]
struct StageRemote {
    speaker: StageSpeaker,
    snapshot: PeerSnapshot,
    speaking: BTreeMap<u32, u64>,
}

#[derive(Debug)]
pub struct RoomMode {
    kind: RoomKind,
    announcements: VecDeque<(RosterKey, bool)>,
    presence: Option<Weak<dyn StagePresence>>,
    remotes: BTreeMap<RosterKey, StageRemote>,
    departed: BTreeSet<RosterKey>,
    reported: BTreeMap<RosterKey, StageSpeaker>,
    reasserted: BTreeSet<RosterKey>,
}

impl RoomMode {
    pub const fn voice() -> Self {
        Self::pinned(RoomKind::Voice)
    }

    pub const fn pinned(kind: RoomKind) -> Self {
        Self {
            kind,
            announcements: VecDeque::new(),
            presence: None,
            remotes: BTreeMap::new(),
            departed: BTreeSet::new(),
            reported: BTreeMap::new(),
            reasserted: BTreeSet::new(),
        }
    }

    pub fn presented(kind: RoomKind, presence: Option<Weak<dyn StagePresence>>) -> Self {
        Self {
            presence: presence.filter(|_| matches!(kind, RoomKind::Stage)),
            ..Self::pinned(kind)
        }
    }

    pub(super) fn remote_snapshots(&self) -> impl Iterator<Item = (&RosterKey, &PeerSnapshot)> {
        self.remotes
            .iter()
            .map(|(key, remote)| (key, &remote.snapshot))
    }

    pub(super) fn remote_snapshot(&self, key: &RosterKey) -> Option<&PeerSnapshot> {
        self.remotes.get(key).map(|remote| &remote.snapshot)
    }

    pub const fn kind(&self) -> RoomKind {
        self.kind
    }

    pub const fn protection(&self) -> MediaProtection {
        self.kind.media_protection()
    }

    pub const fn is_stage(&self) -> bool {
        matches!(self.kind, RoomKind::Stage)
    }
}

pub fn claim_facts(metadata: &str, room: &RoomId) -> Result<StageFacts, ChannelError> {
    match StageFacts::from_metadata(metadata, &room.0) {
        Ok(facts) => Ok(facts),
        Err(StageFactsError::Malformed(_)) => Ok(StageFacts::VOICE),
        Err(error) => {
            tracing::info!(
                event = "voice_stage_facts_refused",
                room = room.0.as_str(),
                reason = error.code(),
                "voice token contains stage facts that do not fit the claim"
            );
            Err(ChannelError::StageFacts)
        }
    }
}

pub fn find_or_start_for<D: RoomDirectory + ?Sized>(
    directory: &D,
    room: &RoomId,
    metadata: &str,
) -> Result<ChannelHandle, ChannelError> {
    let facts = claim_facts(metadata, room)?;
    let handle = directory.find_or_start(room)?;
    handle.admits(facts)?;
    Ok(handle)
}

pub const fn strike_source(source: TrackSource) -> StrikeSource {
    match source {
        TrackSource::Mic => StrikeSource::Mic,
        TrackSource::Camera | TrackSource::Rtx => StrikeSource::Camera,
        TrackSource::ScreenVideo => StrikeSource::Screen,
        TrackSource::ScreenAudio => StrikeSource::ScreenAudio,
    }
}

impl Room {
    pub(super) fn stage_hides(&self, key: &RosterKey) -> bool {
        self.roster
            .get(key)
            .is_some_and(|peer| !peer.entry.grant.listed())
    }

    pub(super) fn stage_unseen(&self, key: &RosterKey) -> bool {
        self.mode().is_stage()
            && (self.stage_hides(key)
                || self
                    .mode
                    .announcements
                    .iter()
                    .any(|(queued, listed)| *listed && queued == key))
    }

    pub(super) fn bootstrap_participants(&self) -> Vec<RosterKey> {
        if self.mode().is_stage() {
            Vec::new()
        } else {
            self.roster.keys()
        }
    }

    pub(super) fn stage_keep(
        &mut self,
        key: &RosterKey,
        source: VoiceMediaSource,
        published: PublishedMedia,
    ) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        peer.published = published;
        let hold = if source == VoiceMediaSource::Camera {
            peer.camera_hold.take()
        } else {
            None
        };
        self.timers.cancel(hold);
    }

    pub(super) fn stage_listed_except(&self, joiner: &RosterKey) -> Vec<RosterKey> {
        assert!(self.mode().is_stage());
        self.roster
            .stage_speakers()
            .filter(|key| *key != joiner)
            .chain(
                self.mode
                    .remotes
                    .keys()
                    .filter(|key| !self.stage_unseen(key)),
            )
            .cloned()
            .collect()
    }

    pub(super) fn stage_replaced(&mut self, key: &RosterKey) {
        let Some(previous) = self.roster.take_replaced(key) else {
            return;
        };
        let was_listed = previous.is_none_or(StageRole::listed);
        let listed = !self.stage_hides(key);
        if was_listed != listed {
            self.stage_announce(key, listed);
        }
    }

    pub(super) fn stage_activated(&mut self, key: &RosterKey) {
        assert!(self.mode().is_stage());
        self.dave_keyed(key, None);
        if self.stage_hides(key) {
            self.qos_send_limits(key, Reason::Entitlement, 0);
        }
    }

    pub(super) fn stage_class(&self, key: &RosterKey, policy: u8) -> u8 {
        if !self.mode().is_stage() {
            return policy;
        }
        match self
            .roster
            .get(key)
            .and_then(|peer| peer.entry.grant.stage_role)
        {
            Some(StageRole::Audience) => QosClass::BACKGROUND.get(),
            Some(StageRole::Speaker) | None => policy.max(QosClass::STANDARD.get()),
        }
    }

    pub(super) async fn stage_mark_audience(&mut self, key: &RosterKey) {
        let Some(peer) = self.roster.get(key) else {
            return;
        };
        let audience = !peer.entry.grant.listed();
        let request = Request::SetSessionAudience {
            channel_id: self.channel_id,
            user_id: key.user_id,
            session_id: key.connection_id.clone(),
            generation: peer.entry.generation,
            audience,
        };
        if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
            tracing::warn!(
                event = "voice_stage_audience_media_refused",
                room = self.id.0.as_str(),
                code = code.as_str(),
                "voice stage audience mark refused by media"
            );
        }
    }

    pub(super) fn stage_restaging(
        &mut self,
        key: &RosterKey,
        previous: Option<StageRole>,
        current: Option<StageRole>,
    ) {
        if (previous, current) == (Some(StageRole::Audience), Some(StageRole::Speaker)) {
            self.stage_queue(key, true);
        }
    }

    pub(super) async fn stage_role_changed(
        &mut self,
        key: &RosterKey,
        previous: Option<StageRole>,
        current: Option<StageRole>,
    ) {
        assert!(self.mode().is_stage());
        match (previous, current) {
            (Some(StageRole::Audience), Some(StageRole::Speaker)) => self.stage_promote(key).await,
            (Some(StageRole::Speaker), Some(StageRole::Audience)) => self.stage_demote(key).await,
            _ => {}
        }
    }

    async fn stage_promote(&mut self, key: &RosterKey) {
        self.stage_mark_audience(key).await;
        for source in VoiceMediaSource::ALL.iter().copied() {
            if self
                .roster
                .get(key)
                .is_some_and(|peer| peer.published.declared(source).is_some())
            {
                self.qos_published(key, source);
            }
        }
        if self.stage_unseen(key) {
            self.stage_flush_announcements();
        } else {
            self.stage_replay(key);
        }
        self.qos_reclass(key);
        self.qos_send_limits(key, Reason::Entitlement, 0);
    }

    async fn stage_demote(&mut self, key: &RosterKey) {
        self.stage_announce(key, false);
        self.stage_mark_audience(key).await;
        self.qos_reclass(key);
        self.qos_send_limits(key, Reason::Entitlement, 0);
    }

    fn stage_announce(&mut self, key: &RosterKey, listed: bool) {
        if self.stage_queue(key, listed) {
            self.stage_flush_announcements();
        }
    }

    fn stage_queue(&mut self, key: &RosterKey, listed: bool) -> bool {
        let queue = &mut self.mode.announcements;
        if let Some(index) = queue.iter().position(|(queued, _)| queued == key) {
            if queue[index].1 != listed {
                queue.remove(index);
            }
            return false;
        }
        queue.push_back((key.clone(), listed));
        true
    }

    fn stage_replay(&mut self, key: &RosterKey) {
        let frames = if let Some(peer) = self.roster.get(key) {
            replay_frames(key, peer)
        } else if let Some(remote) = self.mode.remotes.get(key) {
            remote_frames(key, remote)
        } else {
            return;
        };
        for (op, d) in frames {
            self.broadcast(Some(key), op, d);
        }
    }

    pub(super) fn stage_flush_announcements(&mut self) {
        while let Some(&(_, listed)) = self.mode.announcements.front() {
            let ready = if listed {
                self.fanout_idle()
            } else {
                self.ordered_slots_available(1)
            };
            if !ready {
                return;
            }
            let (key, listed) = self
                .mode
                .announcements
                .pop_front()
                .expect("the queue is not empty");
            let current = match self.roster.get(&key) {
                Some(peer) => peer.entry.grant.listed() == listed,
                None if listed => self.mode.remotes.contains_key(&key),
                None => self.mode.departed.remove(&key),
            };
            if !current {
                continue;
            }
            if listed {
                self.announce_connect(&key);
                self.stage_replay(&key);
            } else {
                self.fanout.forget_publisher(&fanout_key(&key));
                self.broadcast(
                    Some(&key),
                    VoiceOpcode::ClientDisconnect,
                    client_disconnect(&key),
                );
            }
        }
    }

    fn stage_presence(&self) -> Option<Arc<dyn StagePresence>> {
        self.mode.presence.as_ref()?.upgrade()
    }

    pub(super) fn stage_start(&mut self) {
        if self.mode.presence.is_some() {
            self.stage_reconcile();
        }
    }

    pub(super) fn stage_media_opened(&self) {
        if let Some(presence) = self.stage_presence() {
            presence.media_opened(&self.id.0);
        }
    }

    pub(super) async fn stage_command(&mut self, command: StageCommand) {
        match command {
            StageCommand::Yield { room, ssrcs } => {
                self.stage_yield(&room, &ssrcs).await;
                return;
            }
            StageCommand::Renumber { conn, ssrc } => {
                self.stage_renumber(&conn, ssrc).await;
                return;
            }
            _ => {}
        }
        if !self.mode.is_stage() {
            return;
        }
        match command {
            StageCommand::Tree => {
                let reported = std::mem::take(&mut self.mode.reported);
                self.mode.reasserted.extend(reported.into_keys());
                self.stage_reconcile();
            }
            StageCommand::Roster => self.stage_reconcile(),
            StageCommand::Speaking => self.stage_remote_speaking(),
            StageCommand::Installed(conns) => {
                let installed: Vec<RosterKey> = self
                    .mode
                    .remotes
                    .keys()
                    .filter(|key| conns.contains(&key.connection_id))
                    .cloned()
                    .collect();
                for key in &installed {
                    self.sink.refresh(key);
                }
            }
            StageCommand::Refused(conn) => {
                let refused = self
                    .roster
                    .stage_speakers()
                    .find(|key| key.connection_id == conn)
                    .cloned();
                if let Some(key) = refused {
                    tracing::warn!(
                        event = "voice_stage_speaker_refused",
                        room = self.id.0.as_str(),
                        conn = conn.as_str(),
                        "the stage root refused a speaker on an SSRC in use and the speaker rejoins"
                    );
                    self.evict_for(&key, reason::SSRC_CLASH).await;
                }
            }
            StageCommand::Yield { .. } | StageCommand::Renumber { .. } => {}
        }
    }

    async fn stage_yield(&mut self, room: &str, ssrcs: &[u32]) {
        let same_tree = room == self.id.0;
        let holders: Vec<RosterKey> = self
            .roster
            .peers()
            .filter(|peer| !(same_tree && self.mode.reported.contains_key(&peer.entry.key)))
            .filter(|peer| {
                super::migrate::assignment(peer)
                    .is_ok_and(|assignment| assignment.ssrcs().any(|ssrc| ssrcs.contains(&ssrc)))
            })
            .map(|peer| peer.entry.key.clone())
            .collect();
        let yielded = !holders.is_empty();
        for key in holders {
            tracing::warn!(
                event = "voice_stage_ssrc_yielded",
                room = self.id.0.as_str(),
                stage = room,
                conn = key.connection_id.as_str(),
                "a session using a stage speaker's SSRC rejoins with fresh SSRCs"
            );
            self.evict_for(&key, reason::SSRC_CLASH).await;
        }
        if yielded && let Some(presence) = self.stage_presence() {
            presence.holders_yielded(room);
        }
    }

    async fn stage_renumber(&mut self, conn: &str, ssrc: u32) {
        let holder = self
            .roster
            .peers()
            .filter(|peer| peer.entry.key.connection_id == conn)
            .find(|peer| {
                super::migrate::assignment(peer)
                    .is_ok_and(|assignment| assignment.ssrcs().any(|held| held == ssrc))
            })
            .map(|peer| peer.entry.key.clone());
        let Some(key) = holder else {
            return;
        };
        tracing::warn!(
            event = "voice_ssrc_renumbered",
            room = self.id.0.as_str(),
            conn,
            ssrc,
            "a session whose SSRC a stage speaker needs on another node rejoins with fresh SSRCs"
        );
        self.evict_for(&key, reason::SSRC_CLASH).await;
    }

    fn stage_reconcile(&mut self) {
        let presence = self.stage_presence();
        let node = presence.as_ref().map(|presence| presence.node());
        let mut next: BTreeMap<RosterKey, StageSpeaker> = BTreeMap::new();
        for speaker in presence
            .and_then(|presence| presence.speakers(&self.id.0))
            .unwrap_or_default()
        {
            if node.as_deref() == Some(speaker.node.as_str()) {
                continue;
            }
            let Ok(user_id) = speaker.user_id.parse::<u64>() else {
                continue;
            };
            let key = RosterKey {
                user_id,
                connection_id: speaker.conn.clone(),
            };
            if !self.roster.contains(&key) {
                next.insert(key, speaker);
            }
        }
        let gone: Vec<RosterKey> = self
            .mode
            .remotes
            .keys()
            .filter(|key| !next.contains_key(*key))
            .cloned()
            .collect();
        for key in gone {
            self.stage_remote_left(&key);
        }
        for (key, speaker) in next {
            match self.mode.remotes.get(&key) {
                None => self.stage_remote_listed(key, speaker),
                Some(remote) if remote.speaker != speaker => {
                    self.stage_remote_updated(&key, speaker);
                }
                Some(_) => {}
            }
        }
        self.stage_remote_speaking();
    }

    fn stage_remote_speaking(&mut self) {
        let edges = self
            .stage_presence()
            .map(|presence| presence.speaking(&self.id.0))
            .unwrap_or_default();
        let mut by_conn: BTreeMap<&str, Vec<&StageSpeakingEdge>> = BTreeMap::new();
        for edge in &edges {
            by_conn.entry(edge.conn.as_str()).or_default().push(edge);
        }
        let keys: Vec<RosterKey> = self.mode.remotes.keys().cloned().collect();
        for key in keys {
            let Some(remote) = self.mode.remotes.get_mut(&key) else {
                continue;
            };
            let next: BTreeMap<u32, u64> = by_conn
                .get(key.connection_id.as_str())
                .into_iter()
                .flatten()
                .map(|edge| {
                    (
                        edge.ssrc,
                        remote_speaking(&remote.speaker, edge.ssrc, edge.flags),
                    )
                })
                .filter(|(_, flags)| *flags != 0)
                .collect();
            if next == remote.speaking {
                continue;
            }
            let changed: Vec<SpeakingReport> = next
                .keys()
                .chain(remote.speaking.keys())
                .copied()
                .collect::<BTreeSet<u32>>()
                .into_iter()
                .filter(|ssrc| next.get(ssrc) != remote.speaking.get(ssrc))
                .map(|ssrc| SpeakingReport {
                    ssrc,
                    speaking: next.get(&ssrc).copied().unwrap_or(0),
                })
                .collect();
            remote.speaking = next;
            for report in changed {
                self.broadcast(
                    Some(&key),
                    VoiceOpcode::Speaking,
                    speaking_frame(&key, report),
                );
            }
        }
    }

    pub(super) fn stage_speaking(&self, key: &RosterKey, report: SpeakingReport) {
        if !self.mode.is_stage() || self.stage_hides(key) {
            return;
        }
        let (Some(presence), Ok(flags)) = (self.stage_presence(), u8::try_from(report.speaking))
        else {
            return;
        };
        presence.local_speaking(&self.id.0, &key.connection_id, report.ssrc, flags);
    }

    fn stage_remote_listed(&mut self, key: RosterKey, speaker: StageSpeaker) {
        let snapshot = peer_snapshot(&speaker, &speaker.node);
        self.mode.remotes.insert(
            key.clone(),
            StageRemote {
                speaker,
                snapshot,
                speaking: BTreeMap::new(),
            },
        );
        self.mode.departed.remove(&key);
        self.sink.refresh(&key);
        if self.stage_queue(&key, true) {
            self.stage_flush_announcements();
        } else {
            self.stage_replay(&key);
        }
    }

    fn stage_remote_updated(&mut self, key: &RosterKey, speaker: StageSpeaker) {
        let Some(remote) = self.mode.remotes.get_mut(key) else {
            return;
        };
        let before = remote_frames(key, remote);
        let withdrawn = VoiceMediaSource::ALL.iter().any(|&source| {
            remote_video(&remote.speaker, source).is_some()
                && remote_video(&speaker, source).is_none()
        });
        remote.snapshot = peer_snapshot(&speaker, &speaker.node);
        remote.speaker = speaker;
        self.sink.refresh(key);
        let after = self
            .mode
            .remotes
            .get(key)
            .map(|remote| remote_frames(key, remote))
            .unwrap_or_default();
        for (op, d) in after {
            if !before.contains(&(op, d.clone())) {
                self.broadcast(Some(key), op, d);
            }
        }
        if withdrawn {
            let cleared = video_frame(key, &SourceState::default());
            self.broadcast(Some(key), VoiceOpcode::Video, cleared);
        }
    }

    pub(super) fn stage_localized(&mut self, key: &RosterKey) -> bool {
        if self.mode.remotes.remove(key).is_none() {
            return false;
        }
        self.mode.departed.remove(key);
        self.sink.refresh(key);
        if self.stage_hides(key) {
            self.stage_announce(key, false);
        }
        true
    }

    fn stage_remote_left(&mut self, key: &RosterKey) {
        if self.mode.remotes.remove(key).is_none() {
            return;
        }
        debug_assert!(!self.roster.contains(key));
        if self.sink.remove_peer(key) && !self.roster.is_empty() {
            self.codec_inputs_changed(Instant::now());
        }
        if self.stage_queue(key, false) {
            self.mode.departed.insert(key.clone());
            self.stage_flush_announcements();
        }
    }

    pub(super) fn stage_remote_state_frames(
        &self,
        key: &RosterKey,
        op: VoiceOpcode,
    ) -> Option<Vec<(VoiceOpcode, Value)>> {
        let remote = self.mode.remotes.get(key)?;
        let frames = remote_frames(key, remote);
        Some(frames.into_iter().filter(|(sent, _)| *sent == op).collect())
    }

    pub(super) fn stage_remote_publishers(
        &self,
    ) -> impl Iterator<Item = (&RosterKey, Vec<(VoiceOpcode, Value)>)> {
        self.mode
            .remotes
            .iter()
            .filter(|(key, _)| !self.stage_unseen(key))
            .map(|(key, remote)| (key, remote_frames(key, remote)))
    }

    pub(super) fn stage_report(&mut self) {
        if !self.mode.is_stage() {
            return;
        }
        let Some(presence) = self.stage_presence() else {
            return;
        };
        let node = presence.node();
        let current: BTreeMap<RosterKey, StageSpeaker> = self
            .roster
            .stage_speakers()
            .filter_map(|key| {
                let peer = self
                    .roster
                    .get(key)
                    .filter(|peer| peer.leaving.is_none() && peer.removal_retry.is_none())?;
                local_speaker(key, peer, &node).map(|speaker| (key.clone(), speaker))
            })
            .collect();
        let gone: Vec<RosterKey> = self
            .mode
            .reported
            .keys()
            .filter(|key| !current.contains_key(*key))
            .cloned()
            .collect();
        for key in gone {
            self.mode.reported.remove(&key);
            let reason = if self.roster.contains(&key) {
                PeerLeftReason::RoleRelease
            } else {
                PeerLeftReason::Left
            };
            presence.speaker(
                &self.id.0,
                SpeakerChange::Remove {
                    conn: key.connection_id.clone(),
                    reason,
                },
            );
        }
        self.mode.reasserted.retain(|key| current.contains_key(key));
        for (key, speaker) in current {
            let change = match self.mode.reported.get(&key) {
                Some(reported) if *reported == speaker => continue,
                Some(_) => SpeakerChange::Update(Box::new(speaker.clone())),
                None if self.mode.reasserted.contains(&key) => {
                    SpeakerChange::Update(Box::new(speaker.clone()))
                }
                None => SpeakerChange::Add(Box::new(speaker.clone())),
            };
            if presence.speaker(&self.id.0, change) {
                self.stage_report_speaking(presence.as_ref(), &key);
                self.mode.reasserted.remove(&key);
                self.mode.reported.insert(key, speaker);
            }
        }
        if self.stage_unpresented(presence.as_ref(), &node) {
            self.stage_reconcile();
        }
    }

    fn stage_report_speaking(&self, presence: &dyn StagePresence, key: &RosterKey) {
        let Some(peer) = self.roster.get(key) else {
            return;
        };
        for report in [peer.published.microphone, peer.published.soundshare]
            .into_iter()
            .flatten()
        {
            if let Ok(flags) = u8::try_from(report.speaking) {
                presence.local_speaking(&self.id.0, &key.connection_id, report.ssrc, flags);
            }
        }
    }

    fn stage_unpresented(&self, presence: &dyn StagePresence, node: &str) -> bool {
        presence
            .speakers(&self.id.0)
            .unwrap_or_default()
            .iter()
            .filter(|speaker| speaker.node.as_str() != node)
            .filter_map(|speaker| {
                Some(RosterKey {
                    user_id: speaker.user_id.parse().ok()?,
                    connection_id: speaker.conn.clone(),
                })
            })
            .any(|key| !self.roster.contains(&key) && !self.mode.remotes.contains_key(&key))
    }

    pub(super) fn stage_strike(&mut self, key: &RosterKey, source: StrikeSource) {
        let node = &self.deps.qos;
        let now_ms = node.now_ms();
        node.strike(
            StrikeKey {
                user_id: key.user_id,
                room: self.id.0.clone(),
                source,
            },
            StrikeKind::Revoke,
            now_ms,
        );
    }
}

fn local_speaker(key: &RosterKey, peer: &Peer, node: &str) -> Option<StageSpeaker> {
    let permissions = peer.entry.grant.permissions();
    let screen_audio = peer
        .published
        .screen
        .as_ref()
        .is_some_and(|state| state.audio_ssrc != 0);
    let published = [
        (permissions.publish_mic, SourceKey::Microphone),
        (peer.published.camera.is_some(), SourceKey::Camera),
        (peer.published.screen.is_some(), SourceKey::Screen),
        (screen_audio, SourceKey::ScreenAudio),
    ]
    .into_iter()
    .filter_map(|(live, source)| live.then_some(source))
    .collect();
    let speaker = StageSpeaker {
        user_id: key.user_id.to_string(),
        conn: key.connection_id.clone(),
        node: node.to_owned(),
        grants: super::migrate::grants(peer),
        assignment: super::migrate::assignment(peer).ok()?,
        published,
        codecs: super::migrate::codecs(peer),
    };
    speaker.validate().ok()?;
    Some(speaker)
}

fn remote_video(speaker: &StageSpeaker, source: VoiceMediaSource) -> Option<SourceState> {
    if !speaker.published.contains(&SourceKey::for_video(source)) {
        return None;
    }
    let (audio, video) = match source {
        VoiceMediaSource::Camera => (
            speaker
                .grants
                .speak
                .then_some(speaker.assignment.audio_ssrc),
            speaker.grants.video,
        ),
        VoiceMediaSource::Screen => (
            (speaker.grants.stream && speaker.published.contains(&SourceKey::ScreenAudio))
                .then_some(speaker.assignment.screen_audio_ssrc),
            speaker.grants.stream,
        ),
    };
    let layers: Vec<_> = speaker
        .assignment
        .video
        .iter()
        .filter(|layer| layer.source == source)
        .collect();
    let count = layers.len();
    let live = video && layers.iter().any(|layer| layer.active);
    let streams = if live {
        layers
            .iter()
            .enumerate()
            .map(|(index, layer)| StreamState {
                ssrc: layer.ssrc,
                rid: layer.rid.clone(),
                quality: layer_quality(&layer.rid, index, count),
                rtx_ssrc: layer.rtx_ssrc,
                active: layer.active,
                declared: Default::default(),
            })
            .collect()
    } else {
        Vec::new()
    };
    Some(SourceState {
        audio_ssrc: audio.unwrap_or(0),
        streams,
    })
}

fn remote_speaking(speaker: &StageSpeaker, ssrc: u32, flags: u8) -> u64 {
    let flags = u64::from(flags);
    let assignment = &speaker.assignment;
    let source =
        if ssrc == assignment.audio_ssrc && speaker.published.contains(&SourceKey::Microphone) {
            SpeakingSource::Microphone
        } else if ssrc == assignment.screen_audio_ssrc
            && speaker.grants.stream
            && speaker.published.contains(&SourceKey::ScreenAudio)
        {
            SpeakingSource::Soundshare
        } else {
            return 0;
        };
    if !speaking_flags_valid_for_source(flags, source) {
        return 0;
    }
    if speaking_has_priority(flags) && !speaker.grants.priority_speaker {
        speaking_without_priority(flags)
    } else {
        flags
    }
}

fn remote_frames(key: &RosterKey, remote: &StageRemote) -> Vec<(VoiceOpcode, Value)> {
    let speaker = &remote.speaker;
    let assignment = &speaker.assignment;
    let screen_audio = speaker.published.contains(&SourceKey::ScreenAudio);
    [
        (assignment.audio_ssrc, true),
        (assignment.screen_audio_ssrc, screen_audio),
    ]
    .into_iter()
    .filter(|(ssrc, live)| *ssrc != 0 && *live)
    .map(|(ssrc, _)| {
        (
            VoiceOpcode::Speaking,
            speaking_frame(
                key,
                SpeakingReport {
                    ssrc,
                    speaking: remote.speaking.get(&ssrc).copied().unwrap_or(0),
                },
            ),
        )
    })
    .chain(VoiceMediaSource::ALL.iter().filter_map(|&source| {
        let state = remote_video(speaker, source)?;
        Some((VoiceOpcode::Video, video_frame(key, &state)))
    }))
    .collect()
}
