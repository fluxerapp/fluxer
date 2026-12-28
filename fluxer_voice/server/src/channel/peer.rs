// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_protocol::signalling::VoiceCloseCode;
use tokio::time::Instant;

use crate::auth::unix_now;
use crate::channel::api::{
    ChannelError, MediaRemoval, OwnerToken, RemovalCause, RemovalScope, Resumed, RosterEntry,
    RosterKey, TokenRef,
};
use crate::channel::room::{MEDIA_MUTATION_DEADLINE, Room, StopCause, TimerKind};
use crate::channel::roster::{ControlRecord, Peer, RetryEntry, TimerId};
use crate::control::events::{LeaveReason, NodeEvent, Participant};
use crate::control::pending::PENDING_OVERRIDE_TTL_SECS;
use crate::sfu::api::Request;
use crate::signalling::api::{Revocation, SessionHandle, SessionMessage};
use crate::signalling::resume::{ResumeRefused, resume_deadline};
use crate::signalling::session::{SERVER_CRASHED, reason};

pub const REMOVAL_GRACE: Duration = Duration::from_secs(30);
pub const REMOVAL_RETRY_DELAY: Duration = Duration::from_millis(5);
pub const REMOVAL_RETRY_DELAY_CAP: Duration = Duration::from_millis(100);
pub const REMOVAL_RETRY_HORIZON: Duration = Duration::from_millis(5_000);

pub(super) enum PendingLoss {
    Overflow { incoming_frame_wire_bytes: usize },
    Expired,
    EncodingFailed,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Removal {
    Done,
    Backpressured,
}

pub fn generation_current(control_generation: u64, generation: u64) -> bool {
    generation >= control_generation
}

pub fn removal_retry_delay(attempts: u32) -> Duration {
    (REMOVAL_RETRY_DELAY * (1 << attempts.min(5))).min(REMOVAL_RETRY_DELAY_CAP)
}

pub(super) fn participant(key: &RosterKey, control: &ControlRecord) -> Participant {
    Participant {
        identity: key.identity(),
        metadata: control.metadata.clone(),
        joined_at_ms: control.joined_at_ms,
    }
}

pub(super) const fn stop_reason(cause: StopCause) -> LeaveReason {
    match cause {
        StopCause::Terminated => LeaveReason::Removed,
        StopCause::Empty
        | StopCause::Idle
        | StopCause::RemovalRetryExhausted
        | StopCause::DaveFault
        | StopCause::Retired
        | StopCause::Drained => LeaveReason::ServerShutdown,
    }
}

impl Room {
    pub(super) fn owns(&self, key: &RosterKey, owner: OwnerToken) -> bool {
        self.roster
            .get(key)
            .is_some_and(|peer| peer.replay.owner_current(owner))
    }

    pub(super) async fn detach(&mut self, key: &RosterKey, owner: OwnerToken, reason: LeaveReason) {
        if self.release_reservation(key, owner).await
            || self.abandon_pending(key, owner).await
            || self.retire_arriving(key, owner).await
            || !self.owns(key, owner)
        {
            return;
        }
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        peer.replay.release_owner();
        let generation = peer.entry.generation;
        self.leave(key, generation, reason).await;
    }

    pub(super) fn emit(&self, event: NodeEvent) {
        let _ = self.deps.events.send(event);
    }

    pub(super) fn emit_left(&self, participant: Participant, reason: LeaveReason) {
        self.emit(NodeEvent::ParticipantLeft {
            room: self.id.clone(),
            participant,
            reason,
        });
    }

    fn left_report(&self, key: &RosterKey, reason: LeaveReason) -> Option<Participant> {
        let peer = self.roster.get(key)?;
        (peer.removal_retry.is_none() && (peer.joined || reason == LeaveReason::Removed))
            .then(|| participant(key, &peer.control))
    }

    async fn leave(&mut self, key: &RosterKey, generation: u64, reason: LeaveReason) {
        let report = self.left_report(key, reason);
        self.remove_or_retry(key, generation).await;
        if let Some(participant) = report {
            self.emit_left(participant, reason);
        }
    }

    pub(super) fn acknowledge(&mut self, key: &RosterKey, owner: OwnerToken, seq_ack: i32) {
        if let Some(peer) = self.roster.get_mut(key)
            && peer.replay.owner_current(owner)
        {
            peer.replay.acknowledge(seq_ack, &mut self.replay_bytes);
        }
    }

    pub(super) fn media_connected(&mut self, key: &RosterKey, generation: u64) {
        if let Some(reservation) = self
            .reservations
            .get_mut(key)
            .filter(|reservation| reservation.generation == generation)
        {
            reservation.media_connected = true;
            return;
        }
        if let Some(pending) = self
            .pending
            .as_mut()
            .filter(|pending| pending.entry.key == *key && pending.entry.generation == generation)
        {
            pending.media_connected = true;
            return;
        }
        if self.arriving_media_connected(key, generation) {
            return;
        }
        let Some(peer) = self
            .roster
            .get_mut(key)
            .filter(|peer| peer.entry.generation == generation && peer.removal_retry.is_none())
        else {
            return;
        };
        peer.media_connected = true;
        if let Some(session) = peer.session() {
            let _ = session.try_deliver(SessionMessage::MediaConnected { generation });
        }
        if peer.joined {
            return;
        }
        peer.joined = true;
        let participant = participant(key, &peer.control);
        self.emit(NodeEvent::ParticipantJoined {
            room: self.id.clone(),
            participant,
        });
    }

    pub(super) async fn suspend(&mut self, key: &RosterKey, owner: OwnerToken, heard_at: Instant) {
        if self.release_reservation(key, owner).await
            || self.abandon_pending(key, owner).await
            || self.retire_arriving(key, owner).await
        {
            return;
        }
        if self.owns(key, owner) {
            self.release_into_grace(key, Some(heard_at));
        }
    }

    pub(super) fn detach_owner(&mut self, key: &RosterKey) {
        self.release_into_grace(key, None);
    }

    fn release_into_grace(&mut self, key: &RosterKey, heard_at: Option<Instant>) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let Some(session) = peer.replay.release_owner() else {
            return;
        };
        let heard_at = heard_at.unwrap_or_else(|| session.heard_at());
        self.arm_grace(key, resume_deadline(heard_at, Instant::now()));
    }

    pub(super) fn revoke_owner(&mut self, key: &RosterKey, revocation: Revocation) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let Some(session) = peer.replay.release_owner() else {
            return;
        };
        session.revoke(revocation);
        self.arm_grace(key, resume_deadline(session.heard_at(), Instant::now()));
    }

    pub(super) fn detach_roster_pending(&mut self, key: &RosterKey, loss: PendingLoss) {
        let Some(peer) = self
            .roster
            .get(key)
            .filter(|peer| peer.roster_pending && peer.session().is_some())
        else {
            return;
        };
        let (reason, incoming_frame_wire_bytes) = match loss {
            PendingLoss::EncodingFailed => {
                self.encoding_failed(key);
                return;
            }
            PendingLoss::Overflow {
                incoming_frame_wire_bytes,
            } => ("deferred_overflow", incoming_frame_wire_bytes),
            PendingLoss::Expired => ("snapshot_expired", 0),
        };
        let deferred = peer.replay.deferred_snapshot();
        tracing::warn!(
            event = "voice_roster_delivery_detached",
            room = self.id.0.as_str(),
            reason,
            deferred_item_count = deferred.item_count,
            deferred_wire_bytes = deferred.wire_bytes,
            incoming_frame_wire_bytes,
            "voice roster delivery detached pending owner"
        );
        self.revoke_owner(key, Revocation::DeliveryOverloaded);
    }

    pub(super) fn close_into_grace(&mut self, key: &RosterKey, code: VoiceCloseCode, reason: &str) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let Some(heard_at) = peer.session().map(SessionHandle::heard_at) else {
            return;
        };
        Self::close_session(peer, code, reason);
        self.arm_grace(key, resume_deadline(heard_at, Instant::now()));
    }

    fn arm_grace(&mut self, key: &RosterKey, deadline: Instant) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        if let Some(bootstrap) = peer.bootstrap.take() {
            self.timers.cancel(bootstrap.timer);
        }
        peer.replay.start_grace(deadline);
        let grace = self.timers.arm(deadline, TimerKind::Grace(key.clone()));
        let previous = peer.grace.replace(grace);
        self.timers.cancel(previous);
    }

    pub(super) fn resume(
        &mut self,
        key: &RosterKey,
        jti: &str,
        session: SessionHandle,
        seq_ack: i32,
    ) -> Result<Resumed, ChannelError> {
        let Some(peer) = self
            .roster
            .get_mut(key)
            .filter(|peer| peer.removal_retry.is_none() && peer.leaving.is_none())
        else {
            return Err(ChannelError::NotResumable);
        };
        if peer.control.token.jti != jti {
            tracing::info!(
                event = "voice_channel_resume_refused",
                room = self.id.0.as_str(),
                reason = "token_mismatch",
                "voice channel resume refused"
            );
            return Err(ChannelError::NotResumable);
        }
        if peer.roster_pending {
            tracing::info!(
                event = "voice_channel_resume_refused",
                room = self.id.0.as_str(),
                reason = "roster_pending",
                "voice channel resume refused"
            );
            return Err(ChannelError::NotResumable);
        }
        let owner = session.owner();
        let replay = peer
            .replay
            .resume(session, seq_ack, Instant::now(), &mut self.replay_bytes)
            .map_err(|refused| {
                tracing::info!(
                    event = "voice_channel_resume_refused",
                    room = self.id.0.as_str(),
                    reason = match refused {
                        ResumeRefused::GraceExpired => "grace_expired",
                        ResumeRefused::Stale => "stale",
                    },
                    "voice channel resume refused"
                );
                ChannelError::NotResumable
            })?;
        if let Some(previous) = replay.previous {
            let _ = previous.try_deliver(SessionMessage::Close {
                code: VoiceCloseCode::Disconnected.value(),
                reason: String::new(),
            });
        }
        let grace = peer.grace.take();
        peer.entry.owner = owner;
        let entry = peer.entry.clone();
        let media_connected = peer.media_connected;
        let video_codec = peer.video_codec.clone();
        let migrate = peer.control.token.migrate;
        let direct = peer.direct_negotiated;
        let screen_main = peer.screen_main;
        self.timers.cancel(grace);
        Ok(Resumed {
            entry,
            frames: replay.frames,
            video_codec,
            media_connected,
            migrate,
            direct,
            screen_main,
        })
    }

    pub(super) async fn force_remove(
        &mut self,
        key: &RosterKey,
        generation: u64,
    ) -> Result<(), ChannelError> {
        let Some(peer) = self.roster.get_mut(key) else {
            return Ok(());
        };
        if !generation_current(peer.entry.generation, generation) {
            return Ok(());
        }
        let token = peer.control.token.clone();
        self.deny(key, &token);
        let report = self.left_report(key, LeaveReason::Removed);
        if self.remove(key).await == Removal::Done {
            if let Some(participant) = report {
                self.emit_left(participant, LeaveReason::Removed);
            }
            return Ok(());
        }
        if let Some(peer) = self.roster.get_mut(key) {
            peer.leaving = Some(LeaveReason::Removed);
            if peer.session().is_some() {
                Self::close_session(peer, VoiceCloseCode::Disconnected, "");
                self.arm_grace(key, Instant::now() + REMOVAL_GRACE);
            }
        }
        Err(ChannelError::Busy)
    }

    pub(super) async fn remove_participant(
        &mut self,
        key: &RosterKey,
        scope: &RemovalScope,
        cause: RemovalCause,
    ) -> bool {
        let mut removed = false;
        if self
            .reservations
            .get(key)
            .is_some_and(|reservation| scope.covers(&reservation.jti, reservation.authorized_us))
        {
            let reservation = self
                .reservations
                .remove(key)
                .expect("the matched reservation is present");
            self.timers.cancel(Some(reservation.timer));
            self.sink.refresh_watched_by(key);
            if !reservation.media_lost {
                self.withdraw(key, reservation.generation).await;
            }
            removed = true;
        }
        if let Some(pending) = self.pending.take_if(|pending| {
            pending.entry.key == *key
                && scope.covers(
                    &pending.control.token.jti,
                    pending.control.token.authorized_us,
                )
        }) {
            self.timers.cancel(Some(pending.timer));
            self.sink.refresh_watched_by(key);
            self.deny(key, &pending.control.token);
            if !pending.media_lost {
                self.withdraw_media(&pending.entry).await;
            }
            let _ = pending.session.try_deliver(SessionMessage::Close {
                code: cause.close_code().value(),
                reason: cause.close_reason().to_owned(),
            });
            removed = true;
        }
        if !removed && self.span_remove(key, scope) {
            if let Some(jti) = scope.token() {
                self.deny_unused(key, jti);
            }
            return true;
        }
        let Some(peer) = self
            .roster
            .get_mut(key)
            .filter(|peer| scope.covers(&peer.control.token.jti, peer.control.token.authorized_us))
        else {
            if !removed && let Some(jti) = scope.token() {
                self.deny_unused(key, jti);
            }
            return removed;
        };
        let token = peer.control.token.clone();
        let generation = peer.entry.generation;
        let already_leaving = peer.removal_retry.is_some();
        Self::close_session(peer, cause.close_code(), cause.close_reason());
        self.deny(key, &token);
        if already_leaving {
            return true;
        }
        self.mig_removed(key, scope.wire());
        self.leave(key, generation, LeaveReason::Removed).await;
        true
    }

    pub(super) async fn evict(&mut self, key: &RosterKey) -> bool {
        self.evict_for(key, reason::SERVER_DRAINING).await
    }

    pub(super) async fn evict_for(&mut self, key: &RosterKey, why: &str) -> bool {
        let Some(peer) = self.roster.get_mut(key) else {
            return false;
        };
        if peer.removal_retry.is_some() {
            return true;
        }
        let generation = peer.entry.generation;
        self.legacy_moving_out(key);
        let Some(peer) = self.roster.get_mut(key) else {
            return false;
        };
        Self::close_peer(peer, SERVER_CRASHED, why);
        self.mig_moved(key);
        self.leave(key, generation, LeaveReason::ServerShutdown)
            .await;
        true
    }

    pub(super) fn deny_unused(&self, key: &RosterKey, jti: &str) {
        let now = unix_now();
        self.deny(
            key,
            &TokenRef {
                rejoin_size: None,
                jti: jti.to_owned(),
                iat: now,
                authorized_us: crate::control::revocation::token_authorized_us(None, now),
                exp: now + PENDING_OVERRIDE_TTL_SECS,
                move_seed: None,
                migrate: None,
            },
        );
    }

    pub(super) fn deny(&self, key: &RosterKey, token: &TokenRef) {
        if token.jti.is_empty() {
            return;
        }
        if self
            .deps
            .control
            .deny(&key.identity(), &token.jti, token.exp, unix_now())
            .is_err()
        {
            tracing::error!(
                event = "voice_control_denials_full",
                room = self.id.0.as_str(),
                "voice control could not record a removed token"
            );
        }
    }

    pub(super) fn participants(&self) -> Vec<Participant> {
        let mut participants: Vec<Participant> = self
            .roster
            .peers()
            .filter(|peer| peer.removal_retry.is_none())
            .map(|peer| participant(&peer.entry.key, &peer.control))
            .collect();
        participants.extend(self.span_participants());
        participants
    }

    pub(super) fn participant_count(&self) -> usize {
        self.roster
            .peers()
            .filter(|peer| peer.removal_retry.is_none())
            .count()
            + self.remote_keys().len()
    }

    pub(super) async fn media_remove(
        &mut self,
        key: &RosterKey,
        generation: u64,
        cause: MediaRemoval,
    ) {
        if self.media_lost_unattached(key, generation).await {
            return;
        }
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        if !generation_current(peer.entry.generation, generation) {
            return;
        }
        if cause == MediaRemoval::MediaDisconnected
            && (peer.session().is_some() || peer.grace.is_some())
            && peer.leaving.is_none()
            && peer.removal_retry.is_none()
        {
            peer.media_connected = false;
            let current = peer.entry.generation;
            if let Some(session) = peer.session() {
                let _ = session.try_deliver(SessionMessage::MediaLost {
                    generation: current,
                });
            }
            self.sink.refresh_watched_by(key);
            if self.withdraw(key, current).await
                && let Some(peer) = self
                    .roster
                    .get_mut(key)
                    .filter(|peer| peer.entry.generation == current)
            {
                peer.media_withdrawn = true;
            }
            return;
        }
        let (code, close_reason, reason) = match cause {
            MediaRemoval::IngressAbuse => (
                VoiceCloseCode::Disconnected,
                reason::OVER_LIMIT,
                LeaveReason::Removed,
            ),
            MediaRemoval::ListenOnlyPublish(_) => (
                VoiceCloseCode::Disconnected,
                reason::NONE,
                LeaveReason::Removed,
            ),
            MediaRemoval::MediaDisconnected => (
                VoiceCloseCode::SessionNoLongerValid,
                reason::NONE,
                LeaveReason::MediaLost,
            ),
        };
        let current = peer.entry.generation;
        Self::close_session(peer, code, close_reason);
        if let MediaRemoval::ListenOnlyPublish(source) = cause {
            self.stage_strike(key, source);
        }
        self.leave(key, current, reason).await;
    }

    async fn media_lost_unattached(&mut self, key: &RosterKey, generation: u64) -> bool {
        let lost =
            if let Some(reservation) = self
                .reservations
                .get_mut(key)
                .filter(|reservation| reservation.generation == generation)
            {
                !std::mem::replace(&mut reservation.media_lost, true)
            } else if let Some(pending) = self.pending.as_mut().filter(|pending| {
                pending.entry.key == *key && pending.entry.generation == generation
            }) {
                !std::mem::replace(&mut pending.media_lost, true)
            } else {
                return false;
            };
        if lost {
            self.withdraw(key, generation).await;
        }
        true
    }

    pub(super) async fn grace_expired(&mut self, key: &RosterKey, timer: TimerId) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        if peer.grace != Some(timer) || peer.session().is_some() {
            return;
        }
        peer.grace = None;
        let generation = peer.entry.generation;
        let reason = peer
            .leaving
            .unwrap_or(if peer.joined && !peer.media_connected {
                LeaveReason::MediaLost
            } else {
                LeaveReason::Timeout
            });
        self.leave(key, generation, reason).await;
    }

    async fn remove_or_retry(&mut self, key: &RosterKey, generation: u64) {
        if self.remove(key).await == Removal::Backpressured {
            self.schedule_removal_retry(key, generation);
        }
    }

    pub(super) async fn remove(&mut self, key: &RosterKey) -> Removal {
        if !self.roster.contains(key) {
            return Removal::Done;
        }
        if !self.ordered_slots_available(1) {
            return Removal::Backpressured;
        }
        let mut peer = self
            .roster
            .remove(key)
            .expect("the peer was present a moment ago");
        self.moves.forget(key);
        Self::close_session(&mut peer, VoiceCloseCode::Disconnected, "");
        self.release_peer_timers(&mut peer);
        self.release_replay(&mut peer);
        if peer.entry.grant.listed() {
            self.announce_disconnect(key);
        }
        self.dave_left(key, &peer);
        let audience_changed = self.sink.remove_peer(key);
        self.withdraw_media(&peer.entry).await;
        if !self.roster.is_empty() && peer.video {
            self.codecs_changed();
        }
        if !self.roster.is_empty() && audience_changed {
            self.codec_inputs_changed(Instant::now());
        }
        Removal::Done
    }

    pub(super) fn release_peer_timers(&mut self, peer: &mut Peer) {
        self.timers.cancel(peer.grace.take());
        self.timers
            .cancel(peer.backup_stop.take().map(|stop| stop.timer));
        self.timers
            .cancel(peer.primary_hold.take().map(|hold| hold.timer));
        self.timers
            .cancel(peer.backup_check.take().and_then(|check| check.timer));
        self.timers.cancel(peer.camera_hold.take());
        if let Some(bootstrap) = peer.bootstrap.take() {
            self.timers.cancel(bootstrap.timer);
        }
        if let Some(retry) = peer.removal_retry.take() {
            self.timers.cancel(Some(retry.timer));
        }
    }

    pub(super) async fn withdraw_media(&self, entry: &RosterEntry) {
        self.withdraw(&entry.key, entry.generation).await;
    }

    pub(super) async fn withdraw(&self, key: &RosterKey, generation: u64) -> bool {
        let request = Request::RemoveSession {
            channel_id: self.channel_id,
            user_id: key.user_id,
            session_id: key.connection_id.clone(),
            generation,
        };
        let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await else {
            return true;
        };
        tracing::warn!(
            event = "voice_channel_withdraw_media_refused",
            room = self.id.0.as_str(),
            code = code.as_str(),
            "voice channel media withdraw refused"
        );
        false
    }

    pub(super) fn schedule_removal_retry(&mut self, key: &RosterKey, generation: u64) {
        let now = Instant::now();
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        assert!(
            peer.entry.generation >= generation,
            "a removal retry never refers to a generation the room has not issued"
        );
        if peer.entry.generation > generation {
            return;
        }
        if peer
            .removal_retry
            .is_some_and(|retry| retry.generation >= generation)
        {
            return;
        }
        let timer = self.timers.arm(
            now + removal_retry_delay(0),
            TimerKind::RemovalRetry(key.clone()),
        );
        peer.removal_retry = Some(RetryEntry {
            generation,
            attempts: 0,
            deadline: now + REMOVAL_RETRY_HORIZON,
            timer,
        });
    }

    pub(super) async fn removal_retry_due(&mut self, key: &RosterKey, timer: TimerId) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let Some(retry) = peer.removal_retry.take_if(|retry| retry.timer == timer) else {
            return;
        };
        assert_eq!(
            peer.entry.generation, retry.generation,
            "a replace clears the replaced peer's removal retry"
        );
        if self.remove(key).await == Removal::Done {
            return;
        }
        let now = Instant::now();
        if now >= retry.deadline {
            tracing::error!(
                event = "voice_channel_removal_retry_exhausted",
                room = self.id.0.as_str(),
                attempts = retry.attempts,
                "voice channel removal stayed backpressured past its horizon"
            );
            self.stop_all(
                StopCause::RemovalRetryExhausted,
                VoiceCloseCode::VoiceServerCrashed.value(),
                "",
            );
            return;
        }
        let attempts = retry.attempts + 1;
        let timer = self.timers.arm(
            now + removal_retry_delay(attempts),
            TimerKind::RemovalRetry(key.clone()),
        );
        if let Some(peer) = self.roster.get_mut(key) {
            peer.removal_retry = Some(RetryEntry {
                attempts,
                timer,
                ..retry
            });
        }
    }
}
