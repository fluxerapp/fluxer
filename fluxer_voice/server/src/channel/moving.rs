// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use fluxer_voice_protocol::link::room::ForwardedFrame;
use fluxer_voice_protocol::link::snapshot::{ForwardSet, PeerSnapshot};
use fluxer_voice_protocol::signalling::{VoiceCloseCode, VoiceOpcode};
use serde_json::Value;
use tokio::sync::oneshot;
use tokio::time::Instant;

use crate::channel::api::{RosterEntry, RosterKey};
use crate::channel::migrate::SnapshotRequest;
use crate::channel::room::Room;
use crate::channel::roster::Peer;
use crate::channel::span::{RemotePeer, remote_view};
use crate::signalling::api::SessionMessage;
use crate::signalling::client_class::ClientClass;
use crate::signalling::resume::{RESUME_BUFFER_FRAMES_MAX, ServerFrame};

pub const MOVE_HELD_FRAMES_MAX: usize = RESUME_BUFFER_FRAMES_MAX;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Mover {
    pub key: RosterKey,
    pub negotiated: bool,
    pub native_desktop: bool,
}

#[derive(Debug)]
pub struct SwitchedOut {
    pub next_seq: u16,
    pub snapshot: Box<PeerSnapshot>,
    pub admitted_token: bool,
}

#[derive(Debug)]
pub enum MoveCommand {
    Movers {
        conns: Vec<String>,
        reply: oneshot::Sender<Vec<Mover>>,
    },
    Deliver {
        conn: String,
        op: VoiceOpcode,
        d: Value,
    },
    HoldLimits {
        conn: String,
        held: bool,
    },
    SwitchOut {
        conn: String,
        owner: String,
        owner_epoch: u64,
        reply: oneshot::Sender<Option<SwitchedOut>>,
    },
    Release {
        conn: String,
    },
    Close {
        conn: String,
    },
    CloseMovedOut {
        conn: String,
    },
    Invalidate {
        conn: String,
    },
    Adopt {
        conn: String,
    },
    Continue {
        conn: String,
        last_seq: u16,
    },
    Inject {
        conn: String,
        frames: Vec<(u8, ForwardedFrame)>,
    },
    Cut {
        conn: String,
    },
    Confirm {
        conn: String,
    },
    Refuse {
        conn: String,
    },
    Disown {
        conn: String,
        owner: String,
        owner_epoch: u64,
    },
    Redirect {
        conn: String,
        redirect: Value,
    },
}

#[derive(Debug)]
struct MovedOut {
    peer: Peer,
    released: bool,
}

#[derive(Debug, Default)]
struct Holding {
    generation: Option<u64>,
    limits: bool,
    held_limits: Option<ServerFrame>,
    sequence: Option<Vec<ServerFrame>>,
    overflowed: bool,
    continue_after: Option<u16>,
    arrived: Option<Box<PeerSnapshot>>,
}

#[derive(Debug, Default)]
pub struct MoveCopies {
    moved_out: BTreeMap<RosterKey, MovedOut>,
    held: BTreeMap<RosterKey, Holding>,
    withdrawn: Vec<RosterEntry>,
}

pub(super) enum Intercepted {
    Pass(ServerFrame),
    Held,
}

impl MoveCopies {
    pub fn is_empty(&self) -> bool {
        self.moved_out.is_empty()
    }

    pub(super) fn holds(&self, key: &RosterKey) -> bool {
        self.moved_out.contains_key(key) || self.held.contains_key(key)
    }

    pub(super) fn intercept(
        &mut self,
        key: &RosterKey,
        generation: u64,
        frame: ServerFrame,
    ) -> Intercepted {
        if self.held.is_empty() {
            return Intercepted::Pass(frame);
        }
        let Some(holding) = self.held.get_mut(key) else {
            return Intercepted::Pass(frame);
        };
        if holding.generation.is_some_and(|held| held != generation) {
            self.held.remove(key);
            return Intercepted::Pass(frame);
        }
        if let Some(sequence) = holding.sequence.as_mut() {
            if sequence.len() < MOVE_HELD_FRAMES_MAX {
                sequence.push(frame);
            } else {
                holding.overflowed = true;
            }
            return Intercepted::Held;
        }
        if holding.limits && frame.op() == VoiceOpcode::MediaLimits {
            holding.held_limits = Some(frame);
            return Intercepted::Held;
        }
        Intercepted::Pass(frame)
    }

    pub(super) fn forget(&mut self, key: &RosterKey) {
        self.held.remove(key);
    }

    pub(super) fn arrived(&mut self, key: &RosterKey, peer: Box<PeerSnapshot>) {
        if let Some(holding) = self.held.get_mut(key) {
            holding.arrived = Some(peer);
        }
    }

    pub(super) fn left_elsewhere(&mut self, conn: &str, owner: &str) {
        for (_, holding) in self
            .held
            .iter_mut()
            .filter(|(key, _)| key.connection_id == conn)
        {
            if holding
                .arrived
                .as_ref()
                .is_some_and(|arrived| arrived.owner == owner)
            {
                holding.arrived = None;
            }
        }
    }

    fn settle(&mut self, key: &RosterKey) {
        if self
            .held
            .get(key)
            .is_some_and(|holding| !holding.limits && holding.sequence.is_none())
        {
            self.held.remove(key);
        }
    }
}

impl Room {
    pub(super) async fn move_command(&mut self, command: MoveCommand) {
        match command {
            MoveCommand::Movers { conns, reply } => {
                let _ = reply.send(self.movers(&conns));
            }
            MoveCommand::Deliver { conn, op, d } => self.move_deliver(&conn, op, d),
            MoveCommand::HoldLimits { conn, held } => self.move_hold_limits(&conn, held),
            MoveCommand::SwitchOut {
                conn,
                owner,
                owner_epoch,
                reply,
            } => {
                let _ = reply.send(self.switch_out(&conn, owner, owner_epoch));
            }
            MoveCommand::Release { conn } => self.move_release(&conn).await,
            MoveCommand::Close { conn } => self.move_close(&conn).await,
            MoveCommand::CloseMovedOut { conn } => self.close_moved_out(&conn).await,
            MoveCommand::Invalidate { conn } => self.move_invalidate(&conn),
            MoveCommand::Adopt { conn } => self.adopt(&conn).await,
            MoveCommand::Continue { conn, last_seq } => self.move_continue(&conn, last_seq),
            MoveCommand::Inject { conn, frames } => self.inject(&conn, frames),
            MoveCommand::Cut { conn } => self.move_cut(&conn),
            MoveCommand::Confirm { conn } => self.confirm_rescue(&conn).await,
            MoveCommand::Refuse { conn } => self.refuse_rescue(&conn).await,
            MoveCommand::Disown {
                conn,
                owner,
                owner_epoch,
            } => self.disown(&conn, owner, owner_epoch).await,
            MoveCommand::Redirect { conn, redirect } => self.redirect(&conn, redirect).await,
        }
    }

    pub(super) fn local_by_conn(&self, conn: &str) -> Option<RosterKey> {
        self.roster
            .peers()
            .map(|peer| &peer.entry.key)
            .find(|key| key.connection_id == conn)
            .cloned()
    }

    fn movers(&self, conns: &[String]) -> Vec<Mover> {
        let wanted: BTreeSet<&str> = conns.iter().map(String::as_str).collect();
        self.roster
            .peers()
            .filter(|peer| {
                wanted.contains(peer.entry.key.connection_id.as_str())
                    && peer.removal_retry.is_none()
                    && peer.leaving.is_none()
            })
            .map(|peer| Mover {
                key: peer.entry.key.clone(),
                negotiated: peer.control.token.migrate.is_some() && peer.session().is_some(),
                native_desktop: peer
                    .qos
                    .as_ref()
                    .is_some_and(|qos| qos.client_class() == ClientClass::DesktopNative.label()),
            })
            .collect()
    }

    fn move_deliver(&mut self, conn: &str, op: VoiceOpcode, d: Value) {
        if let Some(key) = self.local_by_conn(conn) {
            if op == VoiceOpcode::Move {
                self.direct_moving(&key);
            }
            self.deliver_to(&key, op, d);
            return;
        }
        let Some((key, moved)) = self
            .moves
            .moved_out
            .iter_mut()
            .find(|(key, _)| key.connection_id == conn)
        else {
            return;
        };
        let key = key.clone();
        if let Err(error) = moved
            .peer
            .replay
            .deliver(ServerFrame::text(op, d), &mut self.replay_bytes)
        {
            tracing::warn!(
                event = "voice_channel_move_delivery_failed",
                room = self.id.0.as_str(),
                user_id = key.user_id,
                error = ?error,
                "voice channel could not deliver a move frame on the old path"
            );
        }
    }

    fn move_hold_limits(&mut self, conn: &str, held: bool) {
        let Some(key) = self.local_by_conn(conn) else {
            return;
        };
        let generation = self.roster.get(&key).map(|peer| peer.entry.generation);
        if held {
            let holding = self.moves.held.entry(key).or_default();
            holding.generation = generation;
            holding.limits = true;
            return;
        }
        let released = self.moves.held.get_mut(&key).and_then(|holding| {
            holding.limits = false;
            holding.held_limits.take()
        });
        self.moves.settle(&key);
        if let Some(frame) = released {
            self.deliver_now(&key, frame);
        }
    }

    fn switch_out(&mut self, conn: &str, owner: String, owner_epoch: u64) -> Option<SwitchedOut> {
        let key = self.local_by_conn(conn)?;
        if !self.ensure_home_span() {
            return None;
        }
        let peer = self.roster.get(&key)?;
        if peer.removal_retry.is_some() || peer.leaving.is_some() || peer.session().is_none() {
            return None;
        }
        let admitted_token = self
            .moves
            .held
            .get(&key)
            .is_some_and(|holding| holding.arrived.is_some());
        let (peer, snapshot) = self.hand_out(&key, &owner, owner_epoch)?;
        let next_seq = peer.replay.next_seq();
        tracing::info!(
            event = "voice_channel_move_switched_out",
            room = self.id.0.as_str(),
            owner = owner.as_str(),
            owner_epoch,
            "voice channel transferred a moving participant to its new owner"
        );
        self.drop_moved_out(&key);
        self.moves.moved_out.insert(
            key,
            MovedOut {
                peer,
                released: false,
            },
        );
        Some(SwitchedOut {
            next_seq,
            snapshot: Box::new(snapshot),
            admitted_token,
        })
    }

    fn hand_out(
        &mut self,
        key: &RosterKey,
        owner: &str,
        owner_epoch: u64,
    ) -> Option<(Peer, PeerSnapshot)> {
        let local = self.span.as_ref()?.local.to_string();
        let peer = self.roster.get(key)?;
        let request = SnapshotRequest {
            home: local,
            topology_epoch: 0,
            home_epoch: 0,
            owners: BTreeMap::from([(key.connection_id.clone(), (owner.to_owned(), owner_epoch))]),
            forward_set: ForwardSet::default(),
            seal: None,
            now_ms: crate::auth::unix_now_ms(),
            replicate: None,
            mark: None,
        };
        let mut snapshot = self.peer_snapshot(peer, &request, Instant::now()).ok()?;
        let versions = peer.control.versions;
        let mut peer = self.roster.remove(key)?;
        if let Some(arrived) = self
            .moves
            .held
            .remove(key)
            .and_then(|holding| holding.arrived)
        {
            snapshot.token = arrived.token;
            snapshot.move_proof_seed = arrived.move_proof_seed;
        }
        if let Some(span) = self.span.as_mut() {
            span.remotes.insert(
                key.clone(),
                RemotePeer {
                    snapshot: snapshot.clone(),
                    roster_pending: false,
                    versions,
                },
            );
            span.reported.remove(&key.connection_id);
        }
        self.roster.insert_remote(key, remote_view(key, false));
        self.release_peer_timers(&mut peer);
        self.mig_refresh(&key.connection_id);
        Some((peer, snapshot))
    }

    async fn disown(&mut self, conn: &str, owner: String, owner_epoch: u64) {
        let Some(key) = self.local_by_conn(conn) else {
            return;
        };
        if !self.ensure_home_span() || self.span.as_ref().is_some_and(|span| *span.local == *owner)
        {
            return;
        }
        let Some((mut peer, _)) = self.hand_out(&key, &owner, owner_epoch) else {
            tracing::warn!(
                event = "voice_channel_ghost_kept",
                room = self.id.0.as_str(),
                "voice channel could not hand a ghost session to its owner"
            );
            return;
        };
        let legacy = peer.control.token.migrate.is_none();
        let code = if legacy {
            VoiceCloseCode::Disconnected
        } else {
            VoiceCloseCode::VoiceSessionMoved
        };
        Self::close_session(&mut peer, code, "");
        self.release_replay(&mut peer);
        if let Some(span) = self.span.as_mut() {
            span.moving_out.remove(conn);
        }
        self.sink.forget_subscriber(&key);
        self.sink.refresh(&key);
        self.codec_inputs_changed(Instant::now());
        self.withdraw_media(&peer.entry).await;
        tracing::info!(
            event = "voice_channel_ghost_closed",
            room = self.id.0.as_str(),
            owner = owner.as_str(),
            owner_epoch,
            "voice channel closed a session another node owns"
        );
    }

    async fn redirect(&mut self, conn: &str, redirect: Value) {
        let Some(key) = self.local_by_conn(conn) else {
            return;
        };
        self.moves.held.remove(&key);
        self.direct_moving(&key);
        self.deliver_now(&key, ServerFrame::text(VoiceOpcode::Move, redirect));
        let Some(mut peer) = self.roster.remove(&key) else {
            return;
        };
        self.release_peer_timers(&mut peer);
        Self::close_session(&mut peer, VoiceCloseCode::VoiceSessionMoved, "");
        self.release_replay(&mut peer);
        self.sink.forget_subscriber(&key);
        self.withdraw_media(&peer.entry).await;
        tracing::info!(
            event = "voice_channel_session_redirected",
            room = self.id.0.as_str(),
            "voice channel redirected a session to its standby node"
        );
    }

    fn provisional_by_conn(&self, conn: &str) -> Option<RosterKey> {
        self.arriving
            .iter()
            .find(|(key, arriving)| key.connection_id == conn && arriving.provisional)
            .map(|(key, _)| key.clone())
    }

    async fn confirm_rescue(&mut self, conn: &str) {
        let Some(key) = self.provisional_by_conn(conn) else {
            return;
        };
        let arriving = self
            .arriving
            .remove(&key)
            .expect("the provisional key was found a moment ago");
        self.moves.held.remove(&key);
        let kept = self
            .span_remote(&key)
            .and_then(|remote| remote.snapshot.qos.clone());
        let (grants, mirrored) = self
            .span_remote(&key)
            .map(|remote| (remote.snapshot.grants, remote.snapshot.state.clone()))
            .unzip();
        self.span_localized(&key);
        self.roster.insert(arriving.peer);
        self.stage_localized(&key);
        tracing::info!(
            event = "voice_channel_rescue_confirmed",
            room = self.id.0.as_str(),
            move_id = arriving.move_id.as_ref(),
            "voice channel took ownership of a rescued participant"
        );
        if let Some(grants) = grants {
            self.span_regrant(&key, &grants).await;
        }
        if let Some(mirrored) = mirrored {
            self.adopt_published(&key, &mirrored).await;
        }
        if let Some(kept) = kept {
            self.qos_keep(&key, &kept).await;
        }
    }

    async fn refuse_rescue(&mut self, conn: &str) {
        if let Some(key) = self.provisional_by_conn(conn) {
            self.close_arriving(&key, VoiceCloseCode::SessionNoLongerValid, false)
                .await;
        }
    }

    fn moved_out_key(&self, conn: &str) -> Option<RosterKey> {
        self.moves
            .moved_out
            .keys()
            .find(|key| key.connection_id == conn)
            .cloned()
    }

    async fn move_release(&mut self, conn: &str) {
        let Some(key) = self.moved_out_key(conn) else {
            return;
        };
        let entry = {
            let moved = self
                .moves
                .moved_out
                .get_mut(&key)
                .expect("the moved out key was found a moment ago");
            if moved.released {
                return;
            }
            moved.released = true;
            moved.peer.entry.clone()
        };
        self.sink.forget_subscriber(&key);
        self.withdraw_media(&entry).await;
        if self
            .moves
            .moved_out
            .get(&key)
            .is_some_and(|moved| moved.peer.session().is_none())
        {
            self.drop_moved_out(&key);
        }
        tracing::info!(
            event = "voice_channel_move_released",
            room = self.id.0.as_str(),
            "voice channel released the media of a participant that moved"
        );
    }

    fn drop_moved_out(&mut self, key: &RosterKey) {
        if let Some(mut moved) = self.moves.moved_out.remove(key) {
            Self::close_session(&mut moved.peer, VoiceCloseCode::VoiceSessionMoved, "");
            self.release_replay(&mut moved.peer);
        }
    }

    fn move_invalidate(&mut self, conn: &str) {
        let Some(key) = self.local_by_conn(conn) else {
            return;
        };
        if let Some(peer) = self.roster.get_mut(&key) {
            Self::close_session(peer, VoiceCloseCode::SessionNoLongerValid, "");
        }
    }

    async fn close_moved_out(&mut self, conn: &str) {
        let Some(key) = self.moved_out_key(conn) else {
            return;
        };
        let unreleased = self
            .moves
            .moved_out
            .get(&key)
            .filter(|moved| !moved.released)
            .map(|moved| moved.peer.entry.clone());
        if let Some(entry) = unreleased {
            self.sink.forget_subscriber(&key);
            self.withdraw_media(&entry).await;
        }
        self.drop_moved_out(&key);
    }

    async fn move_close(&mut self, conn: &str) {
        let arriving = self
            .arriving
            .keys()
            .find(|key| key.connection_id == conn)
            .cloned();
        if let Some(key) = arriving {
            self.close_arriving(&key, VoiceCloseCode::VoiceSessionMoved, false)
                .await;
        }
    }

    pub(super) async fn close_arriving(
        &mut self,
        key: &RosterKey,
        code: VoiceCloseCode,
        deny: bool,
    ) {
        let Some(mut arriving) = self.arriving.remove(key) else {
            return;
        };
        Self::close_session(&mut arriving.peer, code, "");
        if deny {
            self.deny(key, &arriving.peer.control.token);
        }
        self.release_replay(&mut arriving.peer);
        self.withdraw_media(&arriving.peer.entry).await;
        tracing::info!(
            event = "voice_channel_arrival_closed",
            room = self.id.0.as_str(),
            move_id = arriving.move_id.as_ref(),
            "voice channel closed the arriving copy of a participant"
        );
    }

    pub(super) fn close_move_copies(&mut self, key: &RosterKey) {
        self.drop_moved_out(key);
        if let Some(mut arriving) = self.arriving.remove(key) {
            Self::close_session(&mut arriving.peer, VoiceCloseCode::VoiceSessionMoved, "");
            self.deny(key, &arriving.peer.control.token);
            self.release_replay(&mut arriving.peer);
            let entry = arriving.peer.entry.clone();
            self.moves.withdrawn.push(entry);
        }
    }

    async fn adopt(&mut self, conn: &str) {
        let Some(key) = self
            .arriving
            .keys()
            .find(|key| key.connection_id == conn)
            .cloned()
        else {
            return;
        };
        let arriving = self
            .arriving
            .remove(&key)
            .expect("the arriving key was found a moment ago");
        let generation = arriving.peer.entry.generation;
        let early = self
            .moves
            .held
            .remove(&key)
            .and_then(|holding| holding.continue_after);
        let kept = self
            .span_remote(&key)
            .and_then(|remote| remote.snapshot.qos.clone());
        let (grants, mirrored) = self
            .span_remote(&key)
            .map(|remote| (remote.snapshot.grants, remote.snapshot.state.clone()))
            .unzip();
        self.span_localized(&key);
        self.roster.insert(arriving.peer);
        self.stage_localized(&key);
        let holding = self.moves.held.entry(key.clone()).or_default();
        holding.generation = Some(generation);
        holding.limits = true;
        holding.sequence = Some(Vec::new());
        tracing::info!(
            event = "voice_channel_move_adopted",
            room = self.id.0.as_str(),
            move_id = arriving.move_id.as_ref(),
            "voice channel took ownership of an arriving participant"
        );
        if let Some(grants) = grants {
            self.span_regrant(&key, &grants).await;
        }
        if let Some(mirrored) = mirrored {
            self.adopt_published(&key, &mirrored).await;
        }
        if let Some(kept) = kept {
            self.qos_keep(&key, &kept).await;
        }
        if let Some(last_seq) = early {
            self.move_continue(conn, last_seq);
        }
    }

    fn move_continue(&mut self, conn: &str, last_seq: u16) {
        let Some(key) = self.local_by_conn(conn) else {
            if let Some(key) = self
                .arriving
                .keys()
                .find(|key| key.connection_id == conn)
                .cloned()
            {
                self.moves.held.entry(key).or_default().continue_after = Some(last_seq);
            }
            return;
        };
        let Some(holding) = self.moves.held.get_mut(&key) else {
            return;
        };
        let Some(frames) = holding.sequence.take() else {
            return;
        };
        let overflowed = std::mem::take(&mut holding.overflowed);
        self.moves.settle(&key);
        let Some(peer) = self.roster.get_mut(&key) else {
            return;
        };
        if !peer.replay.continue_after(last_seq) || overflowed {
            Self::close_session(peer, VoiceCloseCode::SessionNoLongerValid, "");
            return;
        }
        for frame in frames {
            self.deliver_now(&key, frame);
        }
    }

    fn inject(&mut self, conn: &str, frames: Vec<(u8, ForwardedFrame)>) {
        if frames.is_empty() {
            return;
        }
        let session = self
            .roster
            .peers()
            .find(|peer| peer.entry.key.connection_id == conn)
            .and_then(Peer::session)
            .or_else(|| {
                self.arriving
                    .values()
                    .find(|arriving| arriving.peer.entry.key.connection_id == conn)
                    .and_then(|arriving| arriving.peer.session())
            });
        if let Some(session) = session {
            let _ = session.try_deliver(SessionMessage::ClientOps(frames));
        }
    }

    fn move_cut(&mut self, conn: &str) {
        let Some(key) = self.local_by_conn(conn) else {
            return;
        };
        let released = self.moves.held.get_mut(&key).and_then(|holding| {
            holding.limits = false;
            holding.held_limits.take()
        });
        self.moves.settle(&key);
        if let Some(frame) = released {
            self.deliver_now(&key, frame);
        }
    }

    pub(super) async fn flush_move_withdrawals(&mut self) {
        for entry in std::mem::take(&mut self.moves.withdrawn) {
            self.withdraw_media(&entry).await;
        }
    }

    pub(super) fn stop_moves(&mut self) {
        for (_, mut moved) in std::mem::take(&mut self.moves.moved_out) {
            Self::close_session(&mut moved.peer, VoiceCloseCode::VoiceSessionMoved, "");
        }
        self.moves.held.clear();
    }
}
