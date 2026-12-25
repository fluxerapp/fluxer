// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::link::room::ForwardedFrame;
use fluxer_voice_protocol::link::snapshot::PeerSnapshot;
use fluxer_voice_protocol::migrate::control::MigParticipantItem;
use fluxer_voice_protocol::migrate::wire::{
    MoveStatus, MoveStatusState, MoveSwitch, VOICE_MOVE_PARTICIPANT_DEADLINE_MS_DEFAULT,
};
use fluxer_voice_protocol::signalling::VoiceOpcode;

use super::*;
use crate::channel::moving::{MoveCommand, Mover};
use crate::migrate::arrival::ClientRoute;
use crate::migrate::moves::{
    ArrivingMove, HELD_FRAMES_MAX, MoveOutcome, OLD_PATH_LAG, Offer, OfferRefusal,
    PATH_CLOSE_AFTER_CUT, SourceAction, SourceMove, TargetAction,
};
use crate::migrate::span::SwapAnswer;
use crate::sfu::forward::SharedChannelGraph;
use crate::sfu::forward::move_handoff::{TrackHandoff, TrackTakeover};
use crate::sfu::session::SessionKey;
use fluxer_voice_protocol::link::room::{EgressMapping, IngressBoundary};
use fluxer_voice_protocol::migrate::wire::MoveTracks;

#[path = "mig_rescue.rs"]
mod mig_rescue;

use mig_rescue::StandbyHold;

type MoveKey = (String, String);

#[derive(Debug, Default)]
pub(super) struct MoveTable {
    sources: BTreeMap<MoveKey, SourceSlot>,
    arrivals: BTreeMap<MoveKey, ArrivalSlot>,
    answers: BTreeMap<u64, PendingAnswer>,
    next_barrier: u64,
    path_closes: BTreeMap<MoveKey, Instant>,
    adopted: BTreeMap<MoveKey, Instant>,
    landed: BTreeMap<MoveKey, LandedArrival>,
    draining: BTreeMap<MoveKey, Instant>,
    driver: Option<MoveDriver>,
    rescue: mig_rescue::RescueTable,
}

pub(super) const ADOPTION_GHOST_GRACE: Duration =
    Duration::from_millis(VOICE_MOVE_PARTICIPANT_DEADLINE_MS_DEFAULT as u64);

#[derive(Debug)]
struct LandedArrival {
    move_id: Arc<str>,
    source: Arc<str>,
    subscriber: SessionKey,
    until: Instant,
}

impl MoveTable {
    pub(super) fn moving(&self, room: &str, conn: &str) -> bool {
        let slot_key = key(room, conn);
        self.sources.contains_key(&slot_key) || self.arrivals.contains_key(&slot_key)
    }

    pub(super) fn arriving(&self, room: &str, conn: &str) -> bool {
        self.arrivals.contains_key(&key(room, conn))
    }

    fn drain_old_path(&mut self, slot_key: MoveKey, now: Instant) {
        self.draining.retain(|_, until| *until > now);
        self.draining.insert(slot_key, now + OLD_PATH_LAG);
    }

    fn prepare_at(&mut self, slot_key: &MoveKey, now: Instant) -> Instant {
        let drained = self.draining.remove(slot_key).unwrap_or(now);
        let arriving = if self.arrivals.contains_key(slot_key) {
            now + OLD_PATH_LAG
        } else {
            now
        };
        drained.max(arriving)
    }

    fn land(&mut self, slot_key: MoveKey, slot: &ArrivalSlot, now: Instant) {
        self.landed.insert(
            slot_key,
            LandedArrival {
                move_id: Arc::clone(slot.mv.move_id()),
                source: Arc::clone(&slot.source),
                subscriber: slot.subscriber.clone(),
                until: now + PATH_CLOSE_AFTER_CUT,
            },
        );
    }

    fn landed_from(
        &self,
        room: &str,
        conn: &str,
        from: &Arc<str>,
        now: Instant,
    ) -> Option<&SessionKey> {
        self.landed
            .get(&key(room, conn))
            .filter(|landed| landed.source == *from && now < landed.until)
            .map(|landed| &landed.subscriber)
    }

    fn close_landed(
        &mut self,
        room: &str,
        conn: &str,
        from: &Arc<str>,
        move_id: &str,
    ) -> Option<SessionKey> {
        let slot_key = key(room, conn);
        let landed = self.landed.get(&slot_key)?;
        if landed.source != *from || *landed.move_id != *move_id {
            return None;
        }
        self.landed
            .remove(&slot_key)
            .map(|landed| landed.subscriber)
    }

    fn unland(&mut self, room: &str, conn: &str) -> Option<SessionKey> {
        self.landed
            .remove(&key(room, conn))
            .map(|landed| landed.subscriber)
    }

    fn unland_from(&mut self, room: &str, source: &str) -> Vec<SessionKey> {
        let unlinked: Vec<MoveKey> = self
            .landed
            .iter()
            .filter(|((landed_room, _), landed)| landed_room == room && *landed.source == *source)
            .map(|(slot_key, _)| slot_key.clone())
            .collect();
        unlinked
            .iter()
            .filter_map(|slot_key| self.landed.remove(slot_key))
            .map(|landed| landed.subscriber)
            .collect()
    }

    fn expire_landed(&mut self, now: Instant) -> Vec<(String, SessionKey)> {
        let expired: Vec<MoveKey> = self
            .landed
            .iter()
            .filter(|(_, landed)| landed.until <= now)
            .map(|(slot_key, _)| slot_key.clone())
            .collect();
        expired
            .into_iter()
            .filter_map(|slot_key| {
                let landed = self.landed.remove(&slot_key)?;
                Some((slot_key.0, landed.subscriber))
            })
            .collect()
    }
}

#[derive(Debug)]
struct MoveDriver {
    events: mpsc::UnboundedSender<MoveEvent>,
    releases: mpsc::UnboundedSender<u64>,
    wake: Arc<Notify>,
}

#[derive(Debug)]
struct SourceSlot {
    mv: SourceMove,
    target: Arc<str>,
    expected_epoch: u64,
    switching: Option<Vec<(u8, ForwardedFrame)>>,
    fell_back: bool,
    decider: DeciderHandoff,
}

#[derive(Debug, Default)]
enum DeciderHandoff {
    #[default]
    Held,
    Acked,
    SwitchedOut {
        ssrcs: Vec<u32>,
        owner_epoch: u64,
    },
    Deferred,
}

#[derive(Debug)]
struct ArrivalSlot {
    mv: ArrivingMove,
    source: Arc<str>,
    swapped: bool,
    subscriber: SessionKey,
    ssrcs: Vec<u32>,
    asked: BTreeSet<u32>,
    parked: Vec<TrackTakeover>,
    parked_retry: Option<Instant>,
}

const PARKED_TAKEOVER_RETRY: Duration = Duration::from_millis(10);

fn park_takeovers(parked: &mut Vec<TrackTakeover>, taken: &[u32], waiting: Vec<TrackTakeover>) {
    parked.retain(|held| !taken.contains(&held.track));
    for takeover in waiting {
        parked.retain(|held| held.track != takeover.track);
        parked.push(takeover);
    }
}

struct ArrivingHandoff<'a> {
    room: &'a str,
    from: &'a Arc<str>,
    conn: &'a str,
    track: u32,
    boundary: IngressBoundary,
    mapping: EgressMapping,
}

#[derive(Debug)]
struct PendingAnswer {
    room: String,
    to: Arc<str>,
    answer: RoomMessage,
}

#[derive(Debug)]
pub(super) enum MoveEvent {
    Answer {
        room: String,
        answer: RoomMessage,
    },
    Status {
        room: String,
        conn: String,
        status: MoveStatus,
    },
    Ended {
        room: String,
        conn: String,
        resumable: bool,
    },
    TargetLost {
        room: String,
        conn: String,
    },
}

pub(super) const fn is_move_message(message: &RoomMessage) -> bool {
    matches!(
        message,
        RoomMessage::SwapRequest { .. }
            | RoomMessage::SwapAnswer { .. }
            | RoomMessage::MoveSwitched { .. }
            | RoomMessage::MoveClosed { .. }
            | RoomMessage::ForwardedOp { .. }
            | RoomMessage::ForwardEnd { .. }
            | RoomMessage::ContinuityHandoff { .. }
            | RoomMessage::DeciderTransfer { .. }
    )
}

fn moving_ssrcs(peer: &PeerSnapshot) -> Vec<u32> {
    let assignment = &peer.assignment;
    [assignment.audio_ssrc, assignment.screen_audio_ssrc]
        .into_iter()
        .chain(assignment.video.iter().map(|layer| layer.ssrc))
        .filter(|ssrc| *ssrc != 0)
        .collect()
}

fn arrival_peer<'a>(record: &'a DeskRoom, conn: &str) -> Option<&'a PeerSnapshot> {
    record
        .replica
        .as_ref()
        .and_then(|replica| replica.arrivals.peer(conn))
        .or_else(|| record.arrivals.peer(conn))
}

fn key(room: &str, conn: &str) -> MoveKey {
    (room.to_owned(), conn.to_owned())
}

impl MoveTable {
    fn wake(&self) {
        if let Some(driver) = &self.driver {
            driver.wake.notify_one();
        }
    }

    fn send_event(&self, event: MoveEvent) {
        if let Some(driver) = &self.driver {
            let _ = driver.events.send(event);
        }
    }

    pub(super) fn forget_room(&mut self, room: &str) {
        self.sources
            .retain(|(slot_room, _), slot| slot_room != room || !slot.mv.phase().is_terminal());
        self.rescue.forget_room(room);
    }

    pub(super) fn serving(&self) -> bool {
        self.driver.is_some()
    }

    pub(super) fn disowned(&mut self, room: &str, conn: &str) {
        self.rescue.disowned(room, conn);
        self.wake();
    }

    fn deadline(&self) -> Option<Instant> {
        self.sources
            .values()
            .filter_map(|slot| slot.mv.next_deadline())
            .chain(
                self.arrivals
                    .values()
                    .filter_map(|slot| slot.mv.next_deadline()),
            )
            .chain(self.arrivals.values().filter_map(|slot| slot.parked_retry))
            .chain(self.path_closes.values().copied())
            .chain(self.landed.values().map(|landed| landed.until))
            .chain(self.rescue.deadline())
            .min()
    }
}

impl MigDesk {
    pub(super) fn start_moves(&self) {
        let Some(me) = self.me.get().cloned() else {
            return;
        };
        let Ok(runtime) = tokio::runtime::Handle::try_current() else {
            return;
        };
        let (events, events_rx) = mpsc::unbounded_channel();
        let (releases, releases_rx) = mpsc::unbounded_channel();
        let wake = Arc::new(Notify::new());
        {
            let mut state = self.lock();
            if state.movers.driver.is_some() {
                return;
            }
            state.movers.driver = Some(MoveDriver {
                events,
                releases,
                wake: Arc::clone(&wake),
            });
        }
        runtime.spawn(drive(me, events_rx, releases_rx, wake));
    }

    fn moves_deadline(&self) -> Option<Instant> {
        self.lock().movers.deadline()
    }

    fn post_move(&self, room: &str, command: MoveCommand) {
        if let Some(handle) = self.rooms.find(&RoomId(room.to_owned())) {
            handle.post(ChannelCommand::Move(command));
        }
    }

    pub(super) async fn movers_of(&self, room: &RoomId, conns: Vec<String>) -> Vec<Mover> {
        if conns.is_empty() || !self.lock().movers.serving() {
            return Vec::new();
        }
        let Some(handle) = self.rooms.find(room) else {
            return Vec::new();
        };
        handle
            .call(
                |reply| ChannelCommand::Move(MoveCommand::Movers { conns, reply }),
                ROOM_REPLY_TIMEOUT,
            )
            .await
            .unwrap_or_default()
    }

    pub(super) fn offer_move(
        &self,
        state: &mut DeskState,
        body: &MigParticipants,
        item: &MigParticipantItem,
        mover: &Mover,
        now: Instant,
    ) -> Option<ParticipantOutcome> {
        if !mover.negotiated || !state.movers.serving() {
            return None;
        }
        let slot_key = key(&body.room, &item.conn);
        let outcome = self.start_move(state, body, item, mover, now);
        if outcome.is_none() {
            let counted = state
                .movers
                .sources
                .get(&slot_key)
                .is_some_and(|slot| slot.fell_back);
            if !counted {
                self.metrics
                    .participant(MoveMode::Seamless, MoveOutcome::FellBack);
                if let Some(slot) = state.movers.sources.get_mut(&slot_key) {
                    slot.fell_back = true;
                }
            }
        }
        outcome
    }

    fn start_move(
        &self,
        state: &mut DeskState,
        body: &MigParticipants,
        item: &MigParticipantItem,
        mover: &Mover,
        now: Instant,
    ) -> Option<ParticipantOutcome> {
        let token = item.token.clone()?;
        let span = state.rooms.get(&body.room)?.span.as_ref()?;
        let owner = span.topology().owners().get(&item.conn)?;
        if owner.owner != self.server_id
            || owner.user_id != item.user_id
            || !span.topology().contains(&body.target.server_id)
            || body.target.server_id == *self.server_id
        {
            return None;
        }
        let expected_epoch = owner.owner_epoch;
        let target: Arc<str> = Arc::from(body.target.server_id.as_str());
        let offer = Offer {
            move_id: Arc::from(body.move_id.as_str()),
            user_id: item.user_id.clone(),
            conn: item.conn.clone(),
            target: body.target.clone(),
            reason: body.reason,
            token,
            native_desktop: mover.native_desktop,
            standby: item.standby.clone(),
            deadline: Duration::from_millis(u64::from(body.deadline_ms)),
        };
        let slot_key = key(&body.room, &item.conn);
        let started = match state.movers.sources.get_mut(&slot_key) {
            Some(slot) if slot.fell_back => return None,
            Some(slot) if !slot.mv.phase().is_terminal() => {
                return Some(ParticipantOutcome::InFlight);
            }
            Some(slot) if **slot.mv.move_id() == *body.move_id => match slot.mv.retry(offer, now) {
                Ok(actions) => {
                    slot.target = target;
                    slot.expected_epoch = expected_epoch;
                    slot.switching = None;
                    slot.decider = DeciderHandoff::Held;
                    actions
                }
                Err(OfferRefusal::InFlight) => return Some(ParticipantOutcome::InFlight),
                Err(_) => return None,
            },
            Some(_) | None => {
                let prepare_at = state.movers.prepare_at(&slot_key, now);
                let (mv, actions) = SourceMove::offer(offer, now, prepare_at).ok()?;
                if prepare_at > now {
                    state.movers.wake();
                }
                if state.movers.path_closes.remove(&slot_key).is_some() {
                    self.post_move(
                        &body.room,
                        MoveCommand::CloseMovedOut {
                            conn: item.conn.clone(),
                        },
                    );
                }
                state.movers.sources.insert(
                    slot_key,
                    SourceSlot {
                        mv,
                        target,
                        expected_epoch,
                        switching: None,
                        fell_back: false,
                        decider: DeciderHandoff::Held,
                    },
                );
                actions
            }
        };
        if let Some(subscriber) = state.movers.unland(&body.room, &item.conn) {
            self.release_arrival_media(&body.room, &subscriber);
        }
        self.post_move(
            &body.room,
            MoveCommand::HoldLimits {
                conn: item.conn.clone(),
                held: true,
            },
        );
        if let Some(grant) = item.standby.clone() {
            self.hold_standby(
                state,
                StandbyHold {
                    room: &body.room,
                    conn: &item.conn,
                    move_id: Arc::from(body.move_id.as_str()),
                    grant,
                    reason: body.reason,
                    native_desktop: mover.native_desktop,
                    owner_epoch: expected_epoch,
                    held_until: now + Duration::from_millis(u64::from(body.deadline_ms)),
                },
                now,
            );
        }
        self.seed_target(state, &body.room, &item.conn, expected_epoch);
        self.exec_source(state, &body.room, &item.conn, started, now);
        Some(ParticipantOutcome::Started)
    }

    fn seed_target(&self, state: &DeskState, room: &str, conn: &str, owner_epoch: u64) {
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let seeded = {
            let (mut graph, now) = graph.lock_now();
            graph
                .moving_subscriber(&channel, conn)
                .and_then(|subscriber| {
                    let estimate = graph.move_estimate(&channel, &subscriber, now)?;
                    Some((estimate, graph.moving_wants(&channel, &subscriber)))
                })
        };
        let Some((estimate, wants)) = seeded else {
            return;
        };
        self.send_to_target(
            state,
            room,
            conn,
            RoomMessage::MoveSeed {
                conn: conn.to_owned(),
                owner_epoch,
                downlink_bps: u64::from(estimate.downlink_bps),
                uplink_bps: estimate.uplink_bps,
                rtt_ms: estimate.rtt_ms,
                wants,
            },
        );
    }

    pub(super) fn cancel_moves(&self, body: &MigAbort) -> MigResult<bool> {
        let now = crate::clock::now();
        let mut state = self.lock();
        let conns: Vec<String> = state
            .movers
            .sources
            .iter()
            .filter(|((room, _), slot)| {
                *room == body.room
                    && **slot.mv.move_id() == *body.move_id
                    && !slot.mv.phase().is_terminal()
            })
            .map(|((_, conn), _)| conn.clone())
            .collect();
        if conns.is_empty() {
            return Ok(false);
        }
        Self::mode_allows(&state)?;
        let room = state
            .rooms
            .get_mut(&body.room)
            .ok_or(MigRefusal::UnknownRoom)?;
        fenced(room, body.fence)?;
        for conn in &conns {
            let Some(slot) = state.movers.sources.get_mut(&key(&body.room, conn)) else {
                continue;
            };
            let actions = slot.mv.cancel(body.finish_in_flight, now);
            self.exec_source(&mut state, &body.room, conn, actions, now);
        }
        state.movers.wake();
        Ok(true)
    }

    fn exec_source(
        &self,
        state: &mut DeskState,
        room: &str,
        conn: &str,
        actions: Vec<SourceAction>,
        now: Instant,
    ) {
        let closing = actions
            .iter()
            .any(|action| matches!(action, SourceAction::Close4024));
        let slot_key = key(room, conn);
        if let Some(slot) = state.movers.sources.get_mut(&slot_key) {
            for (phase, spent) in slot.mv.take_phase_times() {
                self.metrics.phase(phase.wire_value(), spent.as_secs_f64());
            }
        }
        let mut finished = Vec::new();
        for action in actions {
            match action {
                SourceAction::Send(message) => self.post_move(
                    room,
                    MoveCommand::Deliver {
                        conn: conn.to_owned(),
                        op: VoiceOpcode::Move,
                        d: message.to_value(),
                    },
                ),
                SourceAction::RequestSwap { withdraw } => {
                    self.request_swap(state, room, conn, withdraw, now);
                }
                SourceAction::SendSwitch(switch) => {
                    self.post_move(
                        room,
                        MoveCommand::Deliver {
                            conn: conn.to_owned(),
                            op: VoiceOpcode::MoveSwitch,
                            d: switch.to_value(),
                        },
                    );
                    if let MoveSwitch::Signalling { move_id, last_seq } = switch {
                        self.send_to_target(
                            state,
                            room,
                            conn,
                            RoomMessage::MoveSwitched {
                                move_id,
                                conn: conn.to_owned(),
                                last_seq,
                            },
                        );
                    }
                }
                SourceAction::Link(message) => self.send_to_target(state, room, conn, message),
                SourceAction::Close4024 => {
                    state.movers.path_closes.remove(&slot_key);
                    self.post_move(
                        room,
                        MoveCommand::CloseMovedOut {
                            conn: conn.to_owned(),
                        },
                    );
                }
                SourceAction::ForceTracks => self.force_tracks(state, room, conn),
                SourceAction::CloseTargetPath => {
                    let Some(move_id) = state
                        .movers
                        .sources
                        .get(&slot_key)
                        .map(|slot| slot.mv.move_id().to_string())
                    else {
                        continue;
                    };
                    self.send_to_target(
                        state,
                        room,
                        conn,
                        RoomMessage::MoveClosed {
                            move_id,
                            conn: conn.to_owned(),
                        },
                    );
                }
                SourceAction::Release => {
                    self.bury_moved(state, room, conn, now);
                    self.finish_source_handoff(state, room, conn);
                    self.release_source_media(room, conn);
                    self.post_move(
                        room,
                        MoveCommand::Release {
                            conn: conn.to_owned(),
                        },
                    );
                    if let Some(move_id) = state
                        .movers
                        .sources
                        .get(&slot_key)
                        .map(|slot| slot.mv.move_id().to_string())
                    {
                        self.send_to_target(
                            state,
                            room,
                            conn,
                            RoomMessage::MoveClosed {
                                move_id,
                                conn: conn.to_owned(),
                            },
                        );
                    }
                    if !closing {
                        state
                            .movers
                            .path_closes
                            .insert(slot_key.clone(), now + PATH_CLOSE_AFTER_CUT);
                    }
                }
                SourceAction::Retry => self.post_move(
                    room,
                    MoveCommand::HoldLimits {
                        conn: conn.to_owned(),
                        held: false,
                    },
                ),
                SourceAction::Finished(outcome) => finished.push(outcome),
            }
        }
        for outcome in finished {
            self.move_finished(state, room, conn, outcome, now);
        }
        state.movers.wake();
    }

    fn move_finished(
        &self,
        state: &mut DeskState,
        room: &str,
        conn: &str,
        outcome: MoveOutcome,
        now: Instant,
    ) {
        let slot_key = key(room, conn);
        self.metrics.participant(MoveMode::Seamless, outcome);
        let mut event = self.event(MigEventKind::Outcome, room);
        event.conn = Some(conn.to_owned());
        event.outcome = Some(outcome.label().to_owned());
        if let Some(slot) = state.movers.sources.get(&slot_key) {
            event.move_id = Some(slot.mv.move_id().to_string());
            event.owner_epoch = slot.mv.owner_epoch();
        }
        Self::record(state, (self.clock_ms)(), event);
        if outcome == MoveOutcome::Rescued {
            self.restore_source_media(room, conn);
        } else {
            self.release_source_media(room, conn);
        }
        match outcome {
            MoveOutcome::Committed | MoveOutcome::Left | MoveOutcome::Rescued => {
                state.movers.sources.remove(&slot_key);
                self.post_move(
                    room,
                    MoveCommand::HoldLimits {
                        conn: conn.to_owned(),
                        held: false,
                    },
                );
            }
            MoveOutcome::FellBack => {
                let move_id = state.movers.sources.get_mut(&slot_key).map(|slot| {
                    slot.fell_back = true;
                    slot.switching = None;
                    slot.mv.move_id().to_string()
                });
                self.post_move(
                    room,
                    MoveCommand::HoldLimits {
                        conn: conn.to_owned(),
                        held: false,
                    },
                );
                self.queue_legacy_close(state, room, conn, move_id.as_deref().unwrap_or(room), now);
            }
            MoveOutcome::Cancelled | MoveOutcome::AbortedTarget => {
                if let Some(slot) = state.movers.sources.get_mut(&slot_key) {
                    slot.switching = None;
                }
                self.post_move(
                    room,
                    MoveCommand::HoldLimits {
                        conn: conn.to_owned(),
                        held: false,
                    },
                );
            }
        }
    }

    fn queue_legacy_close(
        &self,
        state: &mut DeskState,
        room: &str,
        conn: &str,
        move_id: &str,
        now: Instant,
    ) {
        if state
            .legacy_closes
            .iter()
            .any(|(queued, held, _)| queued.0 == room && held == conn)
        {
            return;
        }
        let pacer = state
            .pacer
            .get_or_insert_with(|| ClosePacer::new(CLOSES_PER_SECOND_DEFAULT, now));
        pacer.enqueue(conn.to_owned(), jitter_seed(move_id, conn), now);
        state.legacy_closes.push_back((
            RoomId(room.to_owned()),
            conn.to_owned(),
            MoveMode::Seamless,
        ));
    }

    fn send_to_target(&self, state: &DeskState, room: &str, conn: &str, message: RoomMessage) {
        let Some(target) = state
            .movers
            .sources
            .get(&key(room, conn))
            .map(|slot| Arc::clone(&slot.target))
        else {
            return;
        };
        let sent = state
            .rooms
            .get(room)
            .and_then(|record| record.peer_link(&target))
            .is_some_and(|link| link.send(message));
        if !sent {
            self.metrics.lagging();
            tracing::warn!(
                event = "voice_mig_move_link_full",
                room,
                node = target.as_ref(),
                "voice migration could not reach the move target on the room link"
            );
        }
    }

    fn request_swap(
        &self,
        state: &mut DeskState,
        room: &str,
        conn: &str,
        withdraw: bool,
        now: Instant,
    ) {
        let slot_key = key(room, conn);
        let Some(slot) = state.movers.sources.get(&slot_key) else {
            return;
        };
        let Some((record, span)) = state
            .rooms
            .get(room)
            .and_then(|record| record.span.as_ref().map(|span| (record, span)))
        else {
            return;
        };
        let home = match span.topology().role() {
            RoomRole::Home => None,
            RoomRole::Satellite { home } => Some(Arc::clone(home)),
        };
        let unreachable = !withdraw
            && !record
                .peer_link(&slot.target)
                .is_some_and(|link| link.outbound.is_open())
            && span
                .topology()
                .owners()
                .get(conn)
                .is_none_or(|owned| owned.owner != slot.target);
        if unreachable {
            tracing::warn!(
                event = "voice_mig_move_target_unreachable",
                room,
                node = slot.target.as_ref(),
                "voice migration kept a mover whose target the room link no longer connects to"
            );
            let Some(slot) = state.movers.sources.get_mut(&slot_key) else {
                return;
            };
            let actions = if home.is_none() {
                slot.mv.swap_kept(now)
            } else {
                slot.mv.cancel(false, now)
            };
            self.exec_source(state, room, conn, actions, now);
            return;
        }
        let owner = if withdraw {
            self.server_id.to_string()
        } else {
            slot.target.to_string()
        };
        let request = RoomMessage::SwapRequest {
            move_id: slot.mv.move_id().to_string(),
            conn: conn.to_owned(),
            owner,
            owner_epoch: slot.expected_epoch,
        };
        match home {
            None => {
                let local = Arc::clone(&self.server_id);
                self.home_swap(state, room, &local, request, now);
            }
            Some(home) => {
                let sent = state
                    .rooms
                    .get(room)
                    .and_then(|record| record.link_to(&home))
                    .is_some_and(|link| link.send(request));
                if !sent {
                    self.metrics.lagging();
                }
            }
        }
    }

    fn home_swap(
        &self,
        state: &mut DeskState,
        room: &str,
        from: &Arc<str>,
        request: RoomMessage,
        now: Instant,
    ) {
        let RoomMessage::SwapRequest {
            move_id,
            conn,
            owner,
            owner_epoch,
        } = request
        else {
            return;
        };
        let local = Arc::clone(&self.server_id);
        let Some(record) = state.rooms.get_mut(room) else {
            return;
        };
        let Some(span) = record.span.as_mut() else {
            return;
        };
        if !span.topology().role().is_home()
            || !span.topology().contains(from)
            || !span.topology().contains(&owner)
        {
            return;
        }
        let previous = span.topology().owners().get(&conn).cloned();
        let entitled = previous.as_ref().is_some_and(|record| {
            record.owner == *from || record.owner_epoch > owner_epoch || owner == **from
        });
        let Some(user_id) = previous.as_ref().map(|record| record.user_id.clone()) else {
            return;
        };
        if !entitled {
            tracing::warn!(
                event = "voice_mig_swap_refused",
                room,
                node = from.as_ref(),
                "voice migration refused a swap request from a node that does not own the connection"
            );
            return;
        }
        let owner_node: Arc<str> = Arc::from(owner.as_str());
        let answer = |owner: &str, owner_epoch: u64, refused: bool| RoomMessage::SwapAnswer {
            move_id: move_id.clone(),
            conn: conn.clone(),
            owner: owner.to_owned(),
            owner_epoch,
            refused,
        };
        match span.swap_owner(&user_id, &conn, &owner_node, owner_epoch, now) {
            Ok(SwapAnswer::Written {
                message,
                record: written,
            }) => {
                let seq = span.last_seq();
                let mut messages = vec![message];
                let DeskRoom { links, log, .. } = &mut *record;
                self.send_sequenced(links, log, &mut messages);
                record.trim_log();
                let answer = answer(&written.owner, written.owner_epoch, false);
                self.owner_applied(&mut state.movers, record, room, &conn, &written.owner, now);
                let movers = &mut state.movers;
                movers.next_barrier += 1;
                let barrier = movers.next_barrier;
                movers.answers.insert(
                    barrier,
                    PendingAnswer {
                        room: room.to_owned(),
                        to: Arc::clone(from),
                        answer,
                    },
                );
                let Some(releases) = movers.driver.as_ref().map(|driver| driver.releases.clone())
                else {
                    return;
                };
                let release = DeliveryRelease::new(barrier, releases);
                if let Some(span) = record.span.as_mut()
                    && let Ok(Some(release)) = span.deliver(seq, release)
                {
                    drop(release);
                }
            }
            Ok(SwapAnswer::Settled(settled)) => {
                let answer = answer(&settled.owner, settled.owner_epoch, false);
                Self::deliver_answer(&state.movers, record, &local, room, from, answer);
            }
            Ok(SwapAnswer::Refused(refusal)) => {
                tracing::info!(
                    event = "voice_mig_swap_kept",
                    room,
                    refusal = %refusal,
                    "voice migration kept the owner of a moving connection"
                );
                let (kept, epoch) = previous.map_or_else(
                    || (from.to_string(), owner_epoch),
                    |record| (record.owner.to_string(), record.owner_epoch),
                );
                let answer = answer(&kept, epoch, true);
                Self::deliver_answer(&state.movers, record, &local, room, from, answer);
            }
            Err(refusal) => tracing::debug!(
                event = "voice_mig_swap_deferred",
                room,
                refusal = ?refusal,
                "voice migration left a swap request for the resend"
            ),
        }
    }

    fn deliver_answer(
        movers: &MoveTable,
        record: &DeskRoom,
        local: &Arc<str>,
        room: &str,
        to: &Arc<str>,
        answer: RoomMessage,
    ) {
        if to == local {
            movers.send_event(MoveEvent::Answer {
                room: room.to_owned(),
                answer,
            });
        } else if let Some(link) = record.peer_link(to) {
            let _ = link.send(answer);
        }
    }

    fn answer_released(&self, barrier: u64) {
        let mut state = self.lock();
        let Some(pending) = state.movers.answers.remove(&barrier) else {
            return;
        };
        let local = Arc::clone(&self.server_id);
        if let Some(record) = state.rooms.get(&pending.room) {
            Self::deliver_answer(
                &state.movers,
                record,
                &local,
                &pending.room,
                &pending.to,
                pending.answer,
            );
        }
    }

    fn defer_source(
        &self,
        state: &DeskState,
        room: &str,
        conn: &str,
        target: &Arc<str>,
        ssrcs: &[u32],
        owner_epoch: u64,
    ) {
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let windows = graph.lock().span_defer(&channel, ssrcs, target);
        self.send_to_target(
            state,
            room,
            conn,
            RoomMessage::DeciderTransfer {
                conn: conn.to_owned(),
                owner_epoch,
                windows,
                verifier: Vec::new(),
            },
        );
    }

    pub(super) fn owner_applied(
        &self,
        movers: &mut MoveTable,
        record: &mut DeskRoom,
        room: &str,
        conn: &str,
        owner: &str,
        now: Instant,
    ) {
        let slot_key = key(room, conn);
        if owner == self.server_id.as_ref() && movers.rescue.rescuing(room, conn) {
            self.rescue_confirmed(movers, record, room, conn);
        } else if owner == self.server_id.as_ref() {
            if let Some(slot) = movers.arrivals.get_mut(&slot_key) {
                slot.mv.swapped(now);
                slot.swapped = true;
                if let Some((graph, channel)) = self.media_graph(room) {
                    graph.lock().span_decide(&channel, &slot.ssrcs, &[]);
                }
                let owner_epoch = record
                    .span
                    .as_ref()
                    .and_then(|span| span.topology().owners().get(conn))
                    .map_or(0, |owned| owned.owner_epoch);
                if let Some(link) = record.peer_link(&slot.source) {
                    let _ = link.send(RoomMessage::DeciderTransfer {
                        conn: conn.to_owned(),
                        owner_epoch,
                        windows: Vec::new(),
                        verifier: Vec::new(),
                    });
                }
                if let Some(span) = record.span.as_mut() {
                    span.localize(conn);
                }
                self.post_move(
                    room,
                    MoveCommand::Adopt {
                        conn: conn.to_owned(),
                    },
                );
            }
        } else {
            movers.rescue.disowned(room, conn);
            if let Some(slot) = movers.sources.get_mut(&slot_key)
                && *slot.target == *owner
                && slot.mv.swap_requested()
            {
                slot.switching.get_or_insert_with(Vec::new);
            }
        }
        movers.wake();
    }

    pub(super) fn move_link_message(&self, room: &str, from: &Arc<str>, message: RoomMessage) {
        let now = crate::clock::now();
        let mut state = self.lock();
        let Some(record) = state.rooms.get(room) else {
            return;
        };
        let Some(span) = record.span.as_ref() else {
            return;
        };
        if !span.topology().contains(from) || **from == *self.server_id {
            return;
        }
        let from_home =
            matches!(span.topology().role(), RoomRole::Satellite { home } if home == from);
        match message {
            request @ RoomMessage::SwapRequest { .. } => {
                self.home_swap(&mut state, room, from, request, now);
            }
            answer @ RoomMessage::SwapAnswer { .. } => {
                if from_home {
                    state.movers.send_event(MoveEvent::Answer {
                        room: room.to_owned(),
                        answer,
                    });
                }
            }
            RoomMessage::MoveSwitched {
                move_id,
                conn,
                last_seq,
            } => {
                if Self::arrival_from(&state.movers, room, &conn, from, Some(&move_id)) {
                    if let Some(slot) = state.movers.arrivals.get_mut(&key(room, &conn)) {
                        slot.mv.continued();
                    }
                    self.post_move(
                        room,
                        MoveCommand::Continue {
                            conn: conn.clone(),
                            last_seq,
                        },
                    );
                    self.settle_arrival_cut(&mut state, room, &conn, now);
                }
            }
            RoomMessage::ForwardedOp { conn, op, frame } => {
                let slot_key = key(room, &conn);
                if !Self::arrival_from(&state.movers, room, &conn, from, None) {
                    return;
                }
                let Some(slot) = state.movers.arrivals.get_mut(&slot_key) else {
                    return;
                };
                if let TargetAction::Deliver(frames) = slot.mv.forwarded(op, frame, now) {
                    self.post_move(room, MoveCommand::Inject { conn, frames });
                }
            }
            RoomMessage::ForwardEnd { conn } => {
                let slot_key = key(room, &conn);
                if !Self::arrival_from(&state.movers, room, &conn, from, None) {
                    return;
                }
                let Some(slot) = state.movers.arrivals.get_mut(&slot_key) else {
                    return;
                };
                if let TargetAction::Deliver(frames) = slot.mv.forward_end(now) {
                    self.post_move(
                        room,
                        MoveCommand::Inject {
                            conn: conn.clone(),
                            frames,
                        },
                    );
                }
                self.settle_arrival_cut(&mut state, room, &conn, now);
            }
            RoomMessage::DeciderTransfer {
                conn,
                windows,
                owner_epoch,
                ..
            } => {
                if let Some(slot) = state
                    .movers
                    .sources
                    .get_mut(&key(room, &conn))
                    .filter(|slot| {
                        slot.target == *from
                            && (slot.mv.phase().swapped() || slot.mv.swap_requested())
                    })
                {
                    match std::mem::take(&mut slot.decider) {
                        DeciderHandoff::SwitchedOut {
                            ssrcs,
                            owner_epoch: switched_epoch,
                        } => {
                            slot.decider = DeciderHandoff::Deferred;
                            self.defer_source(
                                &state,
                                room,
                                &conn,
                                from,
                                &ssrcs,
                                switched_epoch.max(owner_epoch),
                            );
                        }
                        DeciderHandoff::Held | DeciderHandoff::Acked => {
                            slot.decider = DeciderHandoff::Acked;
                        }
                        DeciderHandoff::Deferred => slot.decider = DeciderHandoff::Deferred,
                    }
                    return;
                }
                let Some(slot) = state.movers.arrivals.get(&key(room, &conn)) else {
                    return;
                };
                if slot.source != *from || !slot.swapped {
                    return;
                }
                if let Some((graph, channel)) = self.media_graph(room) {
                    graph.lock().span_decide(&channel, &slot.ssrcs, &windows);
                }
            }
            RoomMessage::ContinuityHandoff {
                conn,
                ssrc,
                boundary,
                egress,
            } => {
                if egress.is_empty() {
                    self.asked_handoff(&state, room, from, &conn, ssrc);
                } else if let Some(mapping) = egress
                    .into_iter()
                    .find(|mapping| mapping.subscriber == conn)
                {
                    let handoff = ArrivingHandoff {
                        room,
                        from,
                        conn: &conn,
                        track: ssrc,
                        boundary,
                        mapping,
                    };
                    self.take_over(&mut state, handoff);
                }
            }
            RoomMessage::MoveClosed { move_id, conn } => {
                if let Some(subscriber) = state.movers.close_landed(room, &conn, from, &move_id) {
                    self.release_arrival_media(room, &subscriber);
                    return;
                }
                let slot_key = key(room, &conn);
                if !Self::arrival_from(&state.movers, room, &conn, from, Some(&move_id)) {
                    return;
                }
                let removed = state.movers.arrivals.remove(&slot_key);
                if let Some(slot) = &removed {
                    self.keep_parked_takeovers(room, slot);
                    self.end_arrival_media(room, slot);
                }
                let swapped = removed.is_some_and(|slot| slot.swapped);
                if swapped {
                    state
                        .movers
                        .adopted
                        .insert(slot_key, crate::clock::now() + ADOPTION_GHOST_GRACE);
                    self.post_move(room, MoveCommand::Cut { conn });
                } else {
                    self.post_move(room, MoveCommand::Close { conn });
                }
            }
            _ => {}
        }
        state.movers.wake();
    }

    fn arrival_from(
        movers: &MoveTable,
        room: &str,
        conn: &str,
        from: &Arc<str>,
        move_id: Option<&str>,
    ) -> bool {
        movers.arrivals.get(&key(room, conn)).is_some_and(|slot| {
            slot.source == *from && move_id.is_none_or(|move_id| **slot.mv.move_id() == *move_id)
        })
    }

    fn media_graph(&self, room: &str) -> Option<(SharedChannelGraph, Arc<str>)> {
        self.plane.get()?.link_desk().media().room_graph(room)
    }

    fn force_tracks(&self, state: &DeskState, room: &str, conn: &str) {
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let handed = {
            let mut graph = graph.lock();
            let Some(subscriber) = graph.moving_subscriber(&channel, conn) else {
                return;
            };
            let tracks = graph.moving_video_tracks(&channel, &subscriber);
            graph.hand_off_tracks_now(&channel, &subscriber, &tracks)
        };
        for handoff in handed {
            self.send_to_target(state, room, conn, Self::handoff_message(conn, handoff));
        }
    }

    fn finish_source_handoff(&self, state: &DeskState, room: &str, conn: &str) {
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let handed = {
            let (mut graph, now) = graph.lock_now();
            let Some(subscriber) = graph.moving_subscriber(&channel, conn) else {
                return;
            };
            graph.drain_departing_subscriber(&channel, &subscriber);
            graph.take_remaining_handoffs(&channel, &subscriber, now)
        };
        for handoff in handed {
            self.send_to_target(state, room, conn, Self::handoff_message(conn, handoff));
        }
    }

    fn handoff_message(conn: &str, handoff: TrackHandoff) -> RoomMessage {
        crate::migrate::continuity::continuity_handoff(
            conn,
            handoff.track,
            handoff.boundary,
            vec![handoff.mapping],
        )
    }

    fn asked_handoff(&self, state: &DeskState, room: &str, from: &Arc<str>, conn: &str, ssrc: u32) {
        let Some(slot) = state.movers.sources.get(&key(room, conn)) else {
            return;
        };
        if slot.target != *from || !slot.mv.phase().swapped() || slot.mv.phase().is_terminal() {
            return;
        }
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let Some(me) = self.me.get().and_then(Weak::upgrade) else {
            return;
        };
        let (sink, mut handed) = mpsc::unbounded_channel::<TrackHandoff>();
        let asked = {
            let mut graph = graph.lock();
            let Some(subscriber) = graph.moving_subscriber(&channel, conn) else {
                return;
            };
            graph.hand_off_tracks(&channel, &subscriber, &[ssrc], &sink)
        };
        drop(sink);
        if asked.is_empty() {
            return;
        }
        let room = room.to_owned();
        let conn = conn.to_owned();
        tokio::spawn(async move {
            while let Some(handoff) = handed.recv().await {
                let state = me.lock();
                me.send_to_target(&state, &room, &conn, Self::handoff_message(&conn, handoff));
            }
        });
    }

    fn take_over(&self, state: &mut DeskState, handoff: ArrivingHandoff<'_>) {
        let Some(slot) = state.movers.arrivals.get(&key(handoff.room, handoff.conn)) else {
            self.keep_landed_handoff(state, handoff);
            return;
        };
        let ArrivingHandoff {
            room,
            from,
            conn,
            track,
            boundary,
            mapping,
        } = handoff;
        if slot.source != *from || !slot.swapped {
            return;
        }
        let takeover = TrackTakeover {
            track,
            boundary,
            mapping,
            forced: !slot.asked.contains(&track),
        };
        self.apply_takeovers(state, room, conn, vec![takeover], true);
    }

    fn keep_landed_handoff(&self, state: &DeskState, handoff: ArrivingHandoff<'_>) {
        let ArrivingHandoff {
            room,
            from,
            conn,
            track,
            boundary,
            mapping,
        } = handoff;
        let now = crate::clock::now();
        let Some(subscriber) = state.movers.landed_from(room, conn, from, now) else {
            return;
        };
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let takeover = TrackTakeover {
            track,
            boundary,
            mapping,
            forced: true,
        };
        graph
            .lock()
            .keep_landed_takeover(&channel, subscriber, &takeover, now);
    }

    fn apply_takeovers(
        &self,
        state: &mut DeskState,
        room: &str,
        conn: &str,
        takeovers: Vec<TrackTakeover>,
        wait_for_ingress: bool,
    ) {
        let Some(slot) = state.movers.arrivals.get_mut(&key(room, conn)) else {
            return;
        };
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let (taken, parked) = {
            let (mut graph, now) = graph.lock_now();
            if wait_for_ingress
                && let [takeover] = takeovers.as_slice()
                && graph.takeover_awaits_packet(&channel, &slot.subscriber, takeover, now)
            {
                slot.parked_retry.get_or_insert(now + PARKED_TAKEOVER_RETRY);
                park_takeovers(&mut slot.parked, &[], takeovers);
                return;
            }
            let (starting, takeovers): (Vec<TrackTakeover>, Vec<TrackTakeover>) =
                takeovers.into_iter().partition(|takeover| {
                    graph.takeover_awaits_bound_publisher(&channel, &slot.subscriber, takeover, now)
                });
            if !starting.is_empty() {
                slot.parked_retry.get_or_insert(now + PARKED_TAKEOVER_RETRY);
                park_takeovers(&mut slot.parked, &[], starting);
            }
            let taken = graph.take_over_tracks(&channel, &slot.subscriber, &takeovers, now);
            let parked: Vec<TrackTakeover> = takeovers
                .into_iter()
                .filter(|takeover| {
                    taken
                        .switches
                        .iter()
                        .all(|switch| switch.ssrc != takeover.track)
                        && graph.takeover_awaits_sink(&channel, &slot.subscriber, takeover.track)
                })
                .collect();
            (taken, parked)
        };
        let taken_tracks: Vec<u32> = taken.switches.iter().map(|switch| switch.ssrc).collect();
        if !parked.is_empty() {
            slot.parked_retry = Some(crate::clock::now() + PARKED_TAKEOVER_RETRY);
        }
        park_takeovers(&mut slot.parked, &taken_tracks, parked);
        for rtcp in taken.rtcp {
            rtcp.deliver();
        }
        if taken.switches.is_empty() {
            return;
        }
        let switch = MoveSwitch::Tracks {
            move_id: slot.mv.move_id().to_string(),
            tracks: taken.switches,
        };
        self.post_move(
            room,
            MoveCommand::Deliver {
                conn: conn.to_owned(),
                op: VoiceOpcode::MoveSwitch,
                d: switch.to_value(),
            },
        );
    }

    fn keep_parked_takeovers(&self, room: &str, slot: &ArrivalSlot) {
        if slot.parked.is_empty() {
            return;
        }
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let (mut graph, now) = graph.lock_now();
        for takeover in &slot.parked {
            graph.keep_landed_takeover(&channel, &slot.subscriber, takeover, now);
        }
    }

    fn retry_parked_takeovers(&self, state: &mut DeskState, now: Instant) {
        let due: Vec<MoveKey> = state
            .movers
            .arrivals
            .iter()
            .filter(|(_, slot)| slot.parked_retry.is_some_and(|at| at <= now))
            .map(|(slot_key, _)| slot_key.clone())
            .collect();
        for (room, conn) in due {
            let Some(slot) = state.movers.arrivals.get_mut(&key(&room, &conn)) else {
                continue;
            };
            slot.parked_retry = None;
            let parked = std::mem::take(&mut slot.parked);
            self.apply_takeovers(state, &room, &conn, parked, false);
        }
    }

    pub(super) fn move_tracks(&self, room: &str, conn: &str, tracks: &MoveTracks) {
        let mut state = self.lock();
        let slot_key = key(room, conn);
        let Some(slot) = state.movers.arrivals.get_mut(&slot_key) else {
            return;
        };
        if **slot.mv.move_id() != *tracks.move_id || !slot.swapped {
            return;
        }
        let fresh: Vec<u32> = tracks
            .ssrcs
            .iter()
            .copied()
            .filter(|ssrc| slot.asked.insert(*ssrc))
            .collect();
        let source = Arc::clone(&slot.source);
        let Some(link) = state
            .rooms
            .get(room)
            .and_then(|record| record.peer_link(&source))
        else {
            return;
        };
        for ssrc in fresh {
            let _ = link.send(crate::migrate::continuity::continuity_handoff(
                conn,
                ssrc,
                IngressBoundary {
                    ext_seq: 0,
                    rtp_timestamp: 0,
                },
                Vec::new(),
            ));
        }
    }

    fn depart_source_media(&self, room: &str, conn: &str) {
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let mut graph = graph.lock();
        if let Some(subscriber) = graph.moving_subscriber(&channel, conn) {
            graph.depart_moving_subscriber(&channel, &subscriber);
        }
    }

    fn release_source_media(&self, room: &str, conn: &str) {
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let mut graph = graph.lock();
        if let Some(subscriber) = graph.moving_subscriber(&channel, conn) {
            graph.release_moving_subscriber(&channel, &subscriber);
        }
    }

    fn restore_source_media(&self, room: &str, conn: &str) {
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let rtcp = {
            let (mut graph, now) = graph.lock_now();
            let Some(subscriber) = graph.moving_subscriber(&channel, conn) else {
                return;
            };
            graph.restore_moving_subscriber(&channel, &subscriber, now)
        };
        for rtcp in rtcp {
            rtcp.deliver();
        }
    }

    pub(super) fn source_unlinked(&self, state: &mut DeskState, room: &str, source: &str) {
        for subscriber in state.movers.unland_from(room, source) {
            self.release_arrival_media(room, &subscriber);
        }
    }

    fn release_arrival_media(&self, room: &str, subscriber: &SessionKey) {
        if let Some((graph, channel)) = self.media_graph(room) {
            graph.lock().release_moving_subscriber(&channel, subscriber);
        }
    }

    fn end_arrival_media(&self, room: &str, slot: &ArrivalSlot) {
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        let mut graph = graph.lock();
        graph.release_moving_subscriber(&channel, &slot.subscriber);
        if !slot.swapped {
            graph.span_forget(&channel, &slot.ssrcs);
        }
    }

    pub(super) fn routes_client_ops(&self, room: &str, conn: &str) -> bool {
        let state = self.lock();
        let slot_key = key(room, conn);
        state
            .movers
            .sources
            .get(&slot_key)
            .is_some_and(|slot| slot.switching.is_some() || slot.mv.forwarding())
            || state.movers.arrivals.contains_key(&slot_key)
    }

    pub(super) fn route_client_op(
        &self,
        room: &str,
        conn: &str,
        op: u8,
        frame: ForwardedFrame,
    ) -> ClientRoute {
        let now = crate::clock::now();
        let mut state = self.lock();
        let slot_key = key(room, conn);
        if let Some(slot) = state.movers.sources.get_mut(&slot_key) {
            if let Some(queued) = slot.switching.as_mut() {
                if queued.len() < HELD_FRAMES_MAX {
                    queued.push((op, frame));
                } else {
                    self.post_move(
                        room,
                        MoveCommand::Invalidate {
                            conn: conn.to_owned(),
                        },
                    );
                }
                return ClientRoute::Taken;
            }
            let Some(action) = slot.mv.client_frame(op, frame.clone()) else {
                return ClientRoute::Local(frame);
            };
            self.exec_source(&mut state, room, conn, vec![action], now);
            return ClientRoute::Taken;
        }
        if let Some(slot) = state.movers.arrivals.get_mut(&slot_key) {
            if let TargetAction::Deliver(frames) = slot.mv.direct(op, frame, now) {
                self.post_move(
                    room,
                    MoveCommand::Inject {
                        conn: conn.to_owned(),
                        frames,
                    },
                );
            }
            state.movers.wake();
            return ClientRoute::Taken;
        }
        ClientRoute::Local(frame)
    }

    pub(super) fn move_status(&self, room: &str, conn: &str, status: &MoveStatus) {
        let mut state = self.lock();
        let slot_key = key(room, conn);
        if status.state == MoveStatusState::Cut {
            state
                .movers
                .drain_old_path(slot_key.clone(), crate::clock::now());
        }
        if state.movers.sources.contains_key(&slot_key) {
            state.movers.send_event(MoveEvent::Status {
                room: room.to_owned(),
                conn: conn.to_owned(),
                status: status.clone(),
            });
            return;
        }
        let Some(slot) = state.movers.arrivals.get_mut(&slot_key) else {
            return;
        };
        if **slot.mv.move_id() != *status.move_id {
            return;
        }
        slot.mv.status(status);
        match status.state {
            MoveStatusState::Cut => {
                let now = crate::clock::now();
                if slot.mv.cut(now) {
                    self.client_cut(status);
                }
                self.settle_arrival_cut(&mut state, room, conn, now);
            }
            MoveStatusState::Failed if !slot.swapped => {
                if let Some(slot) = state.movers.arrivals.remove(&slot_key) {
                    self.end_arrival_media(room, &slot);
                }
            }
            _ => {}
        }
        state.movers.wake();
    }

    fn client_cut(&self, status: &MoveStatus) {
        if let Some(overlap_ms) = status.overlap_ms {
            self.metrics.overlap(f64::from(overlap_ms) / 1_000.0);
        }
        if let Some(gap_ms) = status.gap_audio_ms {
            self.metrics.client_gap("audio_lost", gap_ms);
        }
        if let Some(gap_ms) = status.gap_video_ms {
            self.metrics.client_gap("video", gap_ms);
        }
    }

    fn settle_arrival_cut(&self, state: &mut DeskState, room: &str, conn: &str, now: Instant) {
        let slot_key = key(room, conn);
        let Some(slot) = state.movers.arrivals.get(&slot_key) else {
            return;
        };
        let lost = slot.mv.switch_lost(now);
        if !lost && !slot.mv.cut_due() {
            return;
        }
        if let Some(slot) = state.movers.arrivals.remove(&slot_key) {
            self.keep_parked_takeovers(room, &slot);
            if slot.swapped {
                state.movers.land(slot_key.clone(), &slot, now);
            } else {
                self.end_arrival_media(room, &slot);
            }
        }
        state
            .movers
            .adopted
            .insert(slot_key, now + ADOPTION_GHOST_GRACE);
        self.post_move(
            room,
            MoveCommand::Cut {
                conn: conn.to_owned(),
            },
        );
        if lost {
            self.post_move(
                room,
                MoveCommand::Invalidate {
                    conn: conn.to_owned(),
                },
            );
        }
    }

    pub(super) fn deliver_move_seed(&self, record: &mut DeskRoom, room: &str, conn: &str) {
        let Some((graph, channel)) = self.media_graph(room) else {
            return;
        };
        record.arrivals_mut().deliver_seed(conn, |peer, estimate| {
            let subscriber = SessionKey::new(peer.user_id.as_str(), conn);
            let downlink_bps = u32::try_from(estimate.downlink_bps).unwrap_or(u32::MAX);
            let (mut graph, now) = graph.lock_now();
            graph.seed_downlink(&channel, &subscriber, downlink_bps, now)
        });
    }

    pub(super) fn arrival_bound(&self, room: &str, conn: &str, move_id: &Arc<str>) {
        let now = crate::clock::now();
        let mut state = self.lock();
        if let Some(record) = state.rooms.get_mut(room) {
            self.deliver_move_seed(record, room, conn);
        }
        let provisional = state
            .rooms
            .get_mut(room)
            .is_some_and(|record| record.arrivals_mut().provisional(conn));
        if provisional {
            self.restore_source_media(room, conn);
            self.rescue_bound(&mut state, room, conn, move_id, now);
            state.movers.wake();
            return;
        }
        state.tombstones.exhume(conn);
        let Some(record) = state.rooms.get(room) else {
            return;
        };
        let Some(source) = record
            .span
            .as_ref()
            .and_then(|span| span.topology().owners().get(conn))
            .map(|owner| Arc::clone(&owner.owner))
            .filter(|owner| *owner != self.server_id)
        else {
            return;
        };
        let (subscriber, ssrcs) = arrival_peer(record, conn).map_or_else(
            || (SessionKey::new("", conn), Vec::new()),
            |peer| {
                (
                    SessionKey::new(peer.user_id.as_str(), conn),
                    moving_ssrcs(peer),
                )
            },
        );
        if let Some((graph, channel)) = self.media_graph(room) {
            let mut graph = graph.lock();
            graph.span_defer(&channel, &ssrcs, &source);
            graph.hold_arriving_video(&channel, &subscriber);
        }
        state.movers.unland(room, conn);
        state.movers.arrivals.insert(
            key(room, conn),
            ArrivalSlot {
                mv: ArrivingMove::bound(Arc::clone(move_id), conn.to_owned(), now),
                source,
                swapped: false,
                subscriber,
                ssrcs,
                asked: BTreeSet::new(),
                parked: Vec::new(),
                parked_retry: None,
            },
        );
        state.movers.wake();
    }

    pub(super) fn session_ended(&self, room: &str, conn: &str, resumable: bool) {
        let mut state = self.lock();
        let slot_key = key(room, conn);
        if !resumable {
            state.movers.rescue.session_ended(room, conn);
        }
        if state.movers.sources.contains_key(&slot_key) {
            state.movers.send_event(MoveEvent::Ended {
                room: room.to_owned(),
                conn: conn.to_owned(),
                resumable,
            });
        }
        if state
            .movers
            .arrivals
            .get(&slot_key)
            .is_some_and(|slot| !slot.swapped || !resumable)
            && let Some(slot) = state.movers.arrivals.remove(&slot_key)
        {
            self.end_arrival_media(room, &slot);
        }
    }

    async fn move_event(&self, event: MoveEvent) {
        match event {
            MoveEvent::Answer { room, answer } => self.answered(room, answer).await,
            MoveEvent::Status { room, conn, status } => {
                let now = crate::clock::now();
                let mut state = self.lock();
                let Some(slot) = state.movers.sources.get_mut(&key(&room, &conn)) else {
                    return;
                };
                let actions = slot.mv.status(&status, now);
                self.exec_source(&mut state, &room, &conn, actions, now);
            }
            MoveEvent::Ended {
                room,
                conn,
                resumable,
            } => {
                let now = crate::clock::now();
                let mut state = self.lock();
                let slot_key = key(&room, &conn);
                state.movers.path_closes.remove(&slot_key);
                let Some(slot) = state.movers.sources.get_mut(&slot_key) else {
                    return;
                };
                if slot.mv.phase().is_terminal() {
                    if !resumable {
                        state.movers.sources.remove(&slot_key);
                    }
                    return;
                }
                if slot.mv.phase().swapped() {
                    if !resumable {
                        self.release_source_media(&room, &conn);
                    }
                    return;
                }
                let actions = if resumable {
                    slot.mv.cancel(false, now)
                } else {
                    slot.mv.left(now)
                };
                self.exec_source(&mut state, &room, &conn, actions, now);
            }
            MoveEvent::TargetLost { room, conn } => {
                let now = crate::clock::now();
                let mut state = self.lock();
                let Some(slot) = state.movers.sources.get_mut(&key(&room, &conn)) else {
                    return;
                };
                let actions = slot.mv.target_lost(now);
                self.exec_source(&mut state, &room, &conn, actions, now);
            }
        }
    }

    async fn answered(&self, room: String, answer: RoomMessage) {
        let RoomMessage::SwapAnswer {
            move_id,
            conn,
            owner,
            owner_epoch,
            refused,
        } = answer
        else {
            return;
        };
        let slot_key = key(&room, &conn);
        let handle = {
            let now = crate::clock::now();
            let mut state = self.lock();
            if self.rescue_answered(&mut state, &room, &conn, &owner, refused) {
                state.movers.wake();
                return;
            }
            let Some(slot) = state.movers.sources.get_mut(&slot_key) else {
                return;
            };
            if **slot.mv.move_id() != *move_id || !slot.mv.swap_requested() {
                return;
            }
            if refused || *slot.target != *owner {
                slot.switching = None;
                let actions = slot.mv.swap_kept(now);
                self.exec_source(&mut state, &room, &conn, actions, now);
                return;
            }
            slot.switching.get_or_insert_with(Vec::new);
            self.depart_source_media(&room, &conn);
            self.rooms.find(&RoomId(room.clone()))
        };
        let switched = match handle {
            Some(handle) => handle
                .call(
                    |reply| {
                        ChannelCommand::Move(MoveCommand::SwitchOut {
                            conn: conn.clone(),
                            owner: owner.clone(),
                            owner_epoch,
                            reply,
                        })
                    },
                    ROOM_REPLY_TIMEOUT,
                )
                .await
                .ok()
                .flatten(),
            None => None,
        };
        let now = crate::clock::now();
        let mut state = self.lock();
        let Some(switched) = switched else {
            let Some(slot) = state.movers.sources.get_mut(&slot_key) else {
                return;
            };
            slot.switching = None;
            let actions = slot.mv.left(now);
            self.exec_source(&mut state, &room, &conn, actions, now);
            return;
        };
        let mut ssrcs = Vec::new();
        if let Some(record) = state.rooms.get_mut(&room) {
            let snapshot: PeerSnapshot = *switched.snapshot;
            ssrcs = moving_ssrcs(&snapshot);
            if let Some(span) = record.span.as_mut() {
                span.delocalize(snapshot.clone());
            }
            if switched.admitted_token {
                record.arrivals_mut().import(snapshot);
            } else {
                record.arrivals_mut().import_keeping_token(snapshot);
            }
        }
        let Some(slot) = state.movers.sources.get_mut(&slot_key) else {
            return;
        };
        let defer_now = match std::mem::take(&mut slot.decider) {
            DeciderHandoff::Acked => true,
            DeciderHandoff::Held | DeciderHandoff::SwitchedOut { .. } => {
                slot.decider = DeciderHandoff::SwitchedOut {
                    ssrcs: ssrcs.clone(),
                    owner_epoch,
                };
                false
            }
            DeciderHandoff::Deferred => {
                slot.decider = DeciderHandoff::Deferred;
                false
            }
        };
        if defer_now {
            slot.decider = DeciderHandoff::Deferred;
            let target = Arc::clone(&slot.target);
            self.defer_source(&state, &room, &conn, &target, &ssrcs, owner_epoch);
        }
        let Some(slot) = state.movers.sources.get_mut(&slot_key) else {
            return;
        };
        let mut actions = slot.mv.swapped(owner_epoch, switched.next_seq, now);
        for (op, frame) in slot.switching.take().unwrap_or_default() {
            actions.extend(slot.mv.client_frame(op, frame));
        }
        self.exec_source(&mut state, &room, &conn, actions, now);
        drop(state);
        self.sync_room_media(&room);
    }

    fn poll_moves(&self, now: Instant) {
        let mut state = self.lock();
        let due: Vec<MoveKey> = state
            .movers
            .sources
            .iter()
            .filter(|(_, slot)| slot.mv.next_deadline().is_some_and(|at| at <= now))
            .map(|(slot_key, _)| slot_key.clone())
            .collect();
        for (room, conn) in due {
            let Some(slot) = state.movers.sources.get_mut(&key(&room, &conn)) else {
                continue;
            };
            let actions = slot.mv.poll(now);
            self.exec_source(&mut state, &room, &conn, actions, now);
        }
        let due: Vec<MoveKey> = state
            .movers
            .arrivals
            .iter()
            .filter(|(_, slot)| slot.mv.next_deadline().is_some_and(|at| at <= now))
            .map(|(slot_key, _)| slot_key.clone())
            .collect();
        for (room, conn) in due {
            let slot_key = key(&room, &conn);
            let Some(slot) = state.movers.arrivals.get_mut(&slot_key) else {
                continue;
            };
            for action in slot.mv.poll(now) {
                match action {
                    TargetAction::StopForwarding => {}
                    TargetAction::ClosePath => {
                        if let Some(slot) = state.movers.arrivals.remove(&slot_key) {
                            self.end_arrival_media(&room, &slot);
                        }
                        self.post_move(&room, MoveCommand::Close { conn: conn.clone() });
                        break;
                    }
                    TargetAction::Deliver(frames) => self.post_move(
                        &room,
                        MoveCommand::Inject {
                            conn: conn.clone(),
                            frames,
                        },
                    ),
                }
            }
            self.settle_arrival_cut(&mut state, &room, &conn, now);
        }
        let closes: Vec<MoveKey> = state
            .movers
            .path_closes
            .iter()
            .filter(|(_, at)| **at <= now)
            .map(|(slot_key, _)| slot_key.clone())
            .collect();
        for (room, conn) in closes {
            state.movers.path_closes.remove(&key(&room, &conn));
            self.post_move(&room, MoveCommand::CloseMovedOut { conn });
        }
        for (room, subscriber) in state.movers.expire_landed(now) {
            self.release_arrival_media(&room, &subscriber);
        }
        self.retry_parked_takeovers(&mut state, now);
        self.poll_rescues(&mut state, now);
    }
}

async fn drive(
    desk: Weak<MigDesk>,
    mut events: mpsc::UnboundedReceiver<MoveEvent>,
    mut releases: mpsc::UnboundedReceiver<u64>,
    wake: Arc<Notify>,
) {
    loop {
        let Some(deadline) = desk.upgrade().map(|desk| desk.moves_deadline()) else {
            return;
        };
        let sleep = async {
            match deadline {
                Some(at) => tokio::time::sleep_until(tokio::time::Instant::from_std(at)).await,
                None => std::future::pending().await,
            }
        };
        tokio::select! {
            event = events.recv() => {
                let (Some(event), Some(desk)) = (event, desk.upgrade()) else {
                    return;
                };
                desk.move_event(event).await;
            }
            barrier = releases.recv() => {
                let (Some(barrier), Some(desk)) = (barrier, desk.upgrade()) else {
                    return;
                };
                desk.answer_released(barrier);
            }
            () = wake.notified() => {}
            () = sleep => {
                let Some(desk) = desk.upgrade() else {
                    return;
                };
                desk.poll_moves(crate::clock::now());
            }
        }
    }
}
