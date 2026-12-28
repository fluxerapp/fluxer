// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_protocol::signalling::{VOICE_CONNECT_TOKEN_BYTES, VoiceCloseCode, VoiceOpcode};
use tokio::sync::oneshot;
use tokio::time::Instant;

use crate::auth::{unix_now, unix_now_ms};
use crate::channel::api::{
    AttachArrival, AttachMedia, AttachRequest, AttachSettlement, ChannelError, MediaReservation,
    OwnerToken, ReservedMedia, RosterEntry, RosterKey,
};
use crate::channel::codec::VIDEO_CODEC_DEFAULT;
use crate::channel::media::{PublishedMedia, speaking_frame};
use crate::channel::room::{ATTACH_MEDIA_DEADLINE, Room, TimerKind};
use crate::channel::roster::{ControlRecord, JOIN_ANNOUNCEMENT_FRAMES, Peer, TimerId};
use crate::sfu::api::{Outbound, Request};
use crate::sfu::control::proto::QuicTlsAuthentication as SfuTls;
use crate::sfu::session::SessionPermissions;
use crate::signalling::api::{SessionHandle, SessionMessage};
use crate::signalling::ready::QuicTlsAuthentication;

pub const ATTACH_CONFIRMATION_TIMEOUT: Duration = Duration::from_millis(10_000);
pub const RESERVATION_TIMEOUT: Duration = Duration::from_millis(40_000);

#[derive(Debug)]
pub struct Reservation {
    pub generation: u64,
    pub arriving: bool,
    pub owner: OwnerToken,
    pub jti: String,
    pub authorized_us: u64,
    pub timer: TimerId,
    pub media_connected: bool,
    pub media_lost: bool,
}

#[derive(Debug)]
pub struct PendingAttach {
    pub entry: RosterEntry,
    pub session: SessionHandle,
    pub media: AttachMedia,
    pub control: ControlRecord,
    pub timer: TimerId,
    pub media_connected: bool,
    pub media_lost: bool,
    pub arrival: Option<Box<AttachArrival>>,
}

#[derive(Debug)]
pub struct WaitingAdmission {
    pub request: AttachRequest,
    pub reply: oneshot::Sender<Result<RosterEntry, ChannelError>>,
}

#[derive(Debug)]
pub struct Arriving {
    pub peer: Peer,
    pub move_id: std::sync::Arc<str>,
    pub provisional: bool,
}

impl Room {
    pub(super) fn holds_imported(&self, key: &RosterKey) -> bool {
        !self.roster.contains(key)
            && self
                .span
                .as_ref()
                .is_some_and(|span| span.remotes.contains_key(key))
    }

    fn arrival_dave(
        &mut self,
        key: &RosterKey,
    ) -> Option<fluxer_voice_protocol::migrate::wire::ReadyMove> {
        if self.span.as_ref().is_none_or(|span| span.is_satellite()) {
            return None;
        }
        crate::migrate::arrival::ready_move(
            self.dave.room(),
            &key.user_id.to_string(),
            &key.connection_id,
        )
    }

    pub(super) async fn reserve(
        &mut self,
        request: MediaReservation,
    ) -> Result<ReservedMedia, ChannelError> {
        self.admitted_once = true;
        self.cancel_idle_timer();
        let arriving = request.pinned.is_some();
        if arriving {
            if !self.holds_imported(&request.key) || self.arriving.contains_key(&request.key) {
                return Err(ChannelError::StaleOwner);
            }
            self.mesh_arriving(request.direct_mesh.is_some());
        } else {
            let outstanding: Vec<&RosterKey> = self
                .reservations
                .keys()
                .chain(self.pending.as_ref().map(|pending| &pending.entry.key))
                .collect();
            if !self
                .roster
                .admits_alongside(&request.key, &self.deps.limits, &outstanding)
            {
                return Err(ChannelError::RoomFull);
            }
            self.mesh_admits(&request.key, request.direct_mesh, request.direct_relay_only)?;
        }
        if !self.reservations.contains_key(&request.key)
            && self.reservations.len() >= self.deps.limits.hard_limit()
        {
            return Err(ChannelError::Busy);
        }
        if let Err(code) = self.open_media().await {
            tracing::warn!(
                event = "voice_channel_media_open_failed",
                room = self.id.0.as_str(),
                code = code.as_str(),
                "voice channel media open refused"
            );
            return Err(ChannelError::MediaAdmissionFailed);
        }
        let generation = self.next_generation();
        let add = Request::AddSession {
            channel_id: self.channel_id,
            user_id: request.key.user_id,
            session_id: request.key.connection_id.clone(),
            generation,
            permissions_generation: generation,
            permissions: SessionPermissions::default(),
            streams: request.streams,
            pinned: request.pinned,
        };
        let outcome = self
            .deps
            .media
            .call(add, Instant::now() + ATTACH_MEDIA_DEADLINE)
            .await;
        let added = match outcome {
            Ok(Outbound::SessionAdded {
                ssrc,
                connect_token,
                streams,
                quic_tls_authentication,
                ..
            }) => match (
                <[u8; VOICE_CONNECT_TOKEN_BYTES]>::try_from(connect_token.into_wire_bytes()),
                ready_tls(quic_tls_authentication),
            ) {
                (Ok(connect_token), Some(tls)) => Ok(ReservedMedia {
                    generation,
                    ssrc,
                    connect_token,
                    streams,
                    tls,
                    moved: None,
                }),
                (Err(_), _) => Err("invalid_connect_token".to_owned()),
                (_, None) => Err("invalid_quic_tls_authentication".to_owned()),
            },
            Ok(Outbound::Error { code }) => Err(code),
            Ok(_) => Err("unexpected_reply".to_owned()),
            Err(error) => Err(error.to_string()),
        };
        let added = match added {
            Ok(added) => added,
            Err(code) => {
                tracing::warn!(
                    event = "voice_channel_media_admission_failed",
                    room = self.id.0.as_str(),
                    code = code.as_str(),
                    "voice channel media admission refused"
                );
                self.withdraw(&request.key, generation).await;
                return Err(ChannelError::MediaAdmissionFailed);
            }
        };
        if let Some(replaced) = self.reservations.remove(&request.key) {
            self.timers.cancel(Some(replaced.timer));
        }
        let mut added = added;
        if arriving {
            added.moved = self.arrival_dave(&request.key);
        }
        let timer = self.timers.arm(
            Instant::now() + RESERVATION_TIMEOUT,
            TimerKind::Reservation(request.key.clone()),
        );
        self.reservations.insert(
            request.key,
            Reservation {
                generation,
                arriving,
                owner: request.owner,
                jti: request.jti,
                authorized_us: request.authorized_us,
                timer,
                media_connected: false,
                media_lost: false,
            },
        );
        Ok(added)
    }

    pub(super) async fn release_reservation(&mut self, key: &RosterKey, owner: OwnerToken) -> bool {
        if !self
            .reservations
            .get(key)
            .is_some_and(|reservation| reservation.owner == owner)
        {
            return false;
        }
        let reservation = self
            .reservations
            .remove(key)
            .expect("the owned reservation is present");
        self.timers.cancel(Some(reservation.timer));
        self.sink.refresh_watched_by(key);
        if !reservation.media_lost {
            self.withdraw(key, reservation.generation).await;
        }
        true
    }

    pub(super) async fn reservation_expired(&mut self, key: &RosterKey, timer: TimerId) {
        if !self
            .reservations
            .get(key)
            .is_some_and(|reservation| reservation.timer == timer)
        {
            return;
        }
        let reservation = self
            .reservations
            .remove(key)
            .expect("the expired reservation is present");
        self.sink.refresh_watched_by(key);
        if reservation.media_lost {
            return;
        }
        tracing::warn!(
            event = "voice_channel_reservation_expired",
            room = self.id.0.as_str(),
            "voice channel media admission was never attached"
        );
        self.withdraw(key, reservation.generation).await;
    }

    pub(super) fn queue_admission(
        &mut self,
        request: AttachRequest,
        reply: oneshot::Sender<Result<RosterEntry, ChannelError>>,
    ) {
        if self.admissions.len() >= self.deps.limits.hard_limit() {
            let _ = reply.send(Err(ChannelError::Busy));
            return;
        }
        self.admissions
            .push_back(WaitingAdmission { request, reply });
    }

    pub(super) fn admit_waiting(&mut self) {
        while self.pending.is_none() && self.stopping.is_none() {
            let Some(waiting) = self.admissions.pop_front() else {
                return;
            };
            if waiting.reply.is_closed() {
                continue;
            }
            let _ = waiting.reply.send(self.admit(waiting.request));
        }
    }

    pub(super) fn refuse_waiting(&mut self) {
        for waiting in self.admissions.drain(..) {
            let _ = waiting.reply.send(Err(ChannelError::Closed));
        }
    }

    fn admit(&mut self, mut request: AttachRequest) -> Result<RosterEntry, ChannelError> {
        assert!(self.pending.is_none(), "one admission settles at a time");
        if request.session.is_closed() {
            return Err(ChannelError::StaleOwner);
        }
        let arriving = request.arrival.is_some();
        if arriving
            && (!self.holds_imported(&request.key) || self.arriving.contains_key(&request.key))
        {
            return Err(ChannelError::StaleOwner);
        }
        let now = unix_now();
        if self.deps.control.refuses(
            &self.id.0,
            &request.key.identity(),
            &request.token.jti,
            request.token.authorized_us,
            now,
        ) {
            return Err(ChannelError::Removed);
        }
        let owner = request.session.owner();
        if !self
            .reservations
            .get(&request.key)
            .is_some_and(|reservation| {
                reservation.generation == request.generation && reservation.owner == owner
            })
        {
            return Err(ChannelError::StaleOwner);
        }
        if self
            .reservations
            .get(&request.key)
            .is_some_and(|reservation| reservation.media_lost)
        {
            let lost = self
                .reservations
                .remove(&request.key)
                .expect("the checked reservation is present");
            self.timers.cancel(Some(lost.timer));
            self.sink.refresh_watched_by(&request.key);
            return Err(ChannelError::StaleOwner);
        }
        if !arriving {
            self.capacity_for(&request.key)?;
        }
        let reservation = self
            .reservations
            .remove(&request.key)
            .expect("the checked reservation is present");
        self.timers.cancel(Some(reservation.timer));
        let pending_override =
            self.deps
                .control
                .override_for(&self.id, &request.key, request.token.iat, now);
        let restore = if arriving {
            None
        } else {
            self.deps
                .control
                .restore_for(&self.id, &request.key, crate::clock::now())
        };
        let restored = restore.as_ref().map_or(request.grant, |restore| {
            request
                .grant
                .apply(super::migrate::restored_grants(restore))
        });
        if let Some(restore) = &restore
            && let Some(qos) = request.media.qos.as_mut()
            && qos.holds.is_empty()
        {
            qos.holds =
                crate::migrate::arrival::kept_holds(restore.qos.as_ref(), &restore.published);
        }
        let grant = pending_override.map_or(restored, |pending| restored.apply(pending.update));
        let entry = RosterEntry {
            key: request.key,
            owner,
            generation: reservation.generation,
            grant,
            permissions_generation: self.next_generation(),
        };
        let control = ControlRecord {
            token: request.token,
            metadata: request.metadata,
            joined_at_ms: 0,
            versions: pending_override
                .map(|pending| pending.versions)
                .unwrap_or_default(),
        };
        let timer = self.timers.arm(
            Instant::now() + ATTACH_CONFIRMATION_TIMEOUT,
            TimerKind::AttachConfirmation,
        );
        self.pending = Some(PendingAttach {
            entry: entry.clone(),
            session: request.session,
            media: request.media,
            control,
            timer,
            media_connected: reservation.media_connected,
            media_lost: false,
            arrival: request.arrival,
        });
        Ok(entry)
    }

    pub(super) fn capacity_for(&self, key: &RosterKey) -> Result<(), ChannelError> {
        if !self.roster.admits(key, &self.deps.limits) {
            return Err(ChannelError::RoomFull);
        }
        let fanout_slots = if self.roster.contains(key) {
            0
        } else {
            JOIN_ANNOUNCEMENT_FRAMES
        };
        if !self.roster.bootstrap_slot_available(key) || !self.ordered_slots_available(fanout_slots)
        {
            return Err(ChannelError::Busy);
        }
        Ok(())
    }

    pub(super) async fn settle(
        &mut self,
        key: &RosterKey,
        owner: OwnerToken,
    ) -> Result<AttachSettlement, ChannelError> {
        let Some(pending) = self
            .pending
            .take_if(|pending| pending.entry.key == *key && pending.session.owner() == owner)
        else {
            return Err(ChannelError::StaleOwner);
        };
        self.timers.cancel(Some(pending.timer));
        self.sink.refresh_watched_by(key);
        if pending.media_lost {
            return Err(ChannelError::StaleOwner);
        }
        let entry = pending.entry;
        if let Some(arrival) = pending.arrival {
            return self
                .settle_arriving(
                    entry,
                    pending.session,
                    pending.media,
                    pending.control,
                    *arrival,
                    pending.media_connected,
                )
                .await;
        }
        if let Err(error) = self.capacity_for(key) {
            self.withdraw_media(&entry).await;
            return Err(error);
        }
        let permissions = Request::SetSessionPermissions {
            channel_id: self.channel_id,
            user_id: entry.key.user_id,
            session_id: entry.key.connection_id.clone(),
            session_generation: entry.generation,
            permissions_generation: entry.permissions_generation,
            permissions: session_permissions(entry.grant.permissions(), false),
            dave_executed_at: None,
        };
        if let Err(code) = self.media(permissions, ATTACH_MEDIA_DEADLINE).await {
            tracing::warn!(
                event = "voice_channel_attach_media_refused",
                room = self.id.0.as_str(),
                code = code.as_str(),
                "voice channel attach media refused"
            );
            self.withdraw_media(&entry).await;
            return Err(ChannelError::Busy);
        }
        let key = entry.key.clone();
        let control = ControlRecord {
            joined_at_ms: unix_now_ms(),
            ..pending.control
        };
        let generation = entry.generation;
        let restore = self
            .deps
            .control
            .restore_for(&self.id, &key, crate::clock::now());
        let previous = self.commit_attach(entry, pending.session, pending.media, control)?;
        let restored = previous.is_none().then_some(restore).flatten();
        if let Some(previous) = previous {
            self.keep_published(&key, previous).await;
        }
        if let Some(claim) = restored.as_ref().and_then(super::migrate::restored_claim) {
            self.qos_apply_claim(
                &key,
                &claim,
                "control",
                crate::qos::policy::Lowering::Immediate,
            )
            .await;
        }
        if pending.media_connected {
            self.media_connected(&key, generation);
        }
        let (video_codec, screen_video_codec) = self.settle_codec(&key).await;
        Ok(AttachSettlement {
            video_codec,
            screen_video_codec,
        })
    }

    async fn settle_arriving(
        &mut self,
        entry: RosterEntry,
        session: SessionHandle,
        media: AttachMedia,
        control: ControlRecord,
        arrival: AttachArrival,
        media_connected: bool,
    ) -> Result<AttachSettlement, ChannelError> {
        if !self.holds_imported(&entry.key) || self.arriving.contains_key(&entry.key) {
            self.withdraw_media(&entry).await;
            return Err(ChannelError::StaleOwner);
        }
        let permissions = Request::SetSessionPermissions {
            channel_id: self.channel_id,
            user_id: entry.key.user_id,
            session_id: entry.key.connection_id.clone(),
            session_generation: entry.generation,
            permissions_generation: entry.permissions_generation,
            permissions: session_permissions(entry.grant.permissions(), true),
            dave_executed_at: None,
        };
        if let Err(code) = self.media(permissions, ATTACH_MEDIA_DEADLINE).await {
            tracing::warn!(
                event = "voice_channel_arrival_media_refused",
                room = self.id.0.as_str(),
                code = code.as_str(),
                "voice channel arrival media refused"
            );
            self.withdraw_media(&entry).await;
            return Err(ChannelError::Busy);
        }
        let now_ms = unix_now_ms();
        for (source, strikes) in super::migrate::kept_strikes(&arrival.strikes, now_ms) {
            self.deps.qos.merge_strikes(
                crate::qos::strikes::StrikeKey {
                    user_id: entry.key.user_id,
                    room: self.id.0.clone(),
                    source,
                },
                strikes,
                now_ms,
            );
        }
        let settlement = AttachSettlement {
            video_codec: arrival
                .video_codec
                .clone()
                .unwrap_or_else(|| VIDEO_CODEC_DEFAULT.to_owned()),
            screen_video_codec: arrival.screen_video_codec.clone(),
        };
        let mut peer = Peer::new(entry, session, media);
        peer.video_codec.clone_from(&settlement.video_codec);
        peer.screen_codec = settlement
            .screen_video_codec
            .clone()
            .unwrap_or_else(|| settlement.video_codec.clone());
        if let Err(code) = self.declare_arrival_codecs(&peer).await {
            tracing::warn!(
                event = "voice_channel_arrival_media_refused",
                room = self.id.0.as_str(),
                code = code.as_str(),
                "voice channel arrival codecs refused by media"
            );
            self.withdraw_media(&peer.entry).await;
            return Err(ChannelError::Busy);
        }
        if media_connected && let Some(session) = peer.session() {
            let _ = session.try_deliver(SessionMessage::MediaConnected {
                generation: peer.entry.generation,
            });
        }
        let key = peer.entry.key.clone();
        peer.control = ControlRecord {
            joined_at_ms: now_ms,
            ..control
        };
        peer.joined = true;
        peer.roster_pending = false;
        peer.dave_keyed = true;
        peer.media_connected = media_connected;
        self.arriving.insert(
            key,
            Arriving {
                peer,
                move_id: arrival.move_id,
                provisional: arrival.provisional,
            },
        );
        Ok(settlement)
    }

    pub(super) async fn retire_arriving(&mut self, key: &RosterKey, owner: OwnerToken) -> bool {
        if !self
            .arriving
            .get(key)
            .is_some_and(|arriving| arriving.peer.replay.owner_current(owner))
        {
            return false;
        }
        let mut arriving = self
            .arriving
            .remove(key)
            .expect("the owned arrival is present");
        arriving.peer.replay.release_owner();
        tracing::info!(
            event = "voice_channel_arrival_released",
            room = self.id.0.as_str(),
            move_id = arriving.move_id.as_ref(),
            provisional = arriving.provisional,
            "voice channel released an arriving copy before its move took ownership"
        );
        self.withdraw_media(&arriving.peer.entry).await;
        true
    }

    pub(super) fn arriving_media_connected(&mut self, key: &RosterKey, generation: u64) -> bool {
        let Some(arriving) = self
            .arriving
            .get_mut(key)
            .filter(|arriving| arriving.peer.entry.generation == generation)
        else {
            return false;
        };
        arriving.peer.media_connected = true;
        if let Some(session) = arriving.peer.session() {
            let _ = session.try_deliver(SessionMessage::MediaConnected { generation });
        }
        true
    }

    fn commit_attach(
        &mut self,
        entry: RosterEntry,
        session: SessionHandle,
        media: AttachMedia,
        control: ControlRecord,
    ) -> Result<Option<PublishedMedia>, ChannelError> {
        let key = entry.key.clone();
        let mut joined = false;
        let mut previous = None;
        if let Some(mut replaced) = self.roster.remove(&key) {
            joined = replaced.joined && replaced.removal_retry.is_none();
            Self::close_session(&mut replaced, VoiceCloseCode::Disconnected, "");
            self.release_peer_timers(&mut replaced);
            self.release_replay(&mut replaced);
            self.dave_replaced(&key, &replaced);
            self.sink.forget_subscriber(&key);
            if self.sink.has_watchers(&key) {
                self.sink.refresh(&key);
            }
            self.codec_inputs_changed(Instant::now());
            if self.stopping.is_some() {
                return Err(ChannelError::Closed);
            }
            previous = Some(replaced.published);
        }
        if previous.is_none() {
            self.deps
                .control
                .settle_restore(&self.id, &key, crate::clock::now());
        }
        if previous.is_none() {
            self.dave_claim(&key);
            self.dave_take_over(&key);
        }
        let participants = self.bootstrap_participants();
        let mut peer = Peer::new(entry, session, media);
        peer.control = control;
        peer.joined = joined;
        let localized = self.span_localized(&key);
        self.roster.insert(peer);
        let localized = self.stage_localized(&key) || localized;
        if previous.is_none() && !localized {
            self.announce_connect(&key);
            if let Some(report) = self
                .roster
                .get(&key)
                .and_then(|peer| self.unspoken_microphone(peer))
            {
                self.broadcast(
                    Some(&key),
                    VoiceOpcode::Speaking,
                    speaking_frame(&key, report),
                );
            }
        }
        self.start_bootstrap(&key, participants);
        self.direct_joiner_committed(&key);
        self.attached_once = true;
        Ok(previous)
    }

    pub(super) async fn attach_confirmation_expired(&mut self, timer: TimerId) {
        if let Some(pending) = self.pending.take_if(|pending| pending.timer == timer) {
            self.sink.refresh_watched_by(&pending.entry.key);
            tracing::warn!(
                event = "voice_channel_attach_confirmation_expired",
                room = self.id.0.as_str(),
                "voice channel attach was never settled"
            );
            if !pending.media_lost {
                self.withdraw_media(&pending.entry).await;
            }
        }
    }

    pub(super) async fn abandon_pending(&mut self, key: &RosterKey, owner: OwnerToken) -> bool {
        let Some(pending) = self
            .pending
            .take_if(|pending| pending.entry.key == *key && pending.session.owner() == owner)
        else {
            return false;
        };
        self.timers.cancel(Some(pending.timer));
        self.sink.refresh_watched_by(key);
        if !pending.media_lost {
            self.withdraw_media(&pending.entry).await;
        }
        true
    }
}

pub(crate) fn ready_tls(tls: SfuTls) -> Option<QuicTlsAuthentication> {
    match tls {
        SfuTls::WebPki => Some(QuicTlsAuthentication::WebPki),
        SfuTls::CertificateHash {
            leaf_certificate_sha256s,
        } => leaf_certificate_sha256s
            .into_iter()
            .map(|hash| hash.try_into().ok())
            .collect::<Option<Vec<_>>>()
            .filter(|hashes| !hashes.is_empty())
            .map(QuicTlsAuthentication::CertificateHash),
    }
}

pub(super) fn session_permissions(
    permissions: crate::channel::api::MediaPermissions,
    dave_keyed: bool,
) -> SessionPermissions {
    SessionPermissions {
        publish_mic: permissions.publish_mic,
        publish_camera: permissions.publish_camera,
        publish_screen: permissions.publish_screen,
        receive: permissions.receive && dave_keyed,
    }
}
