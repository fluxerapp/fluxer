// SPDX-License-Identifier: AGPL-3.0-or-later

use base64::Engine as _;
use fluxer_voice_protocol::migrate::control::{
    MigStandby, MigStandbyItem, MigStandbyResult, StandbyGrant, StandbyOutcome,
};
use fluxer_voice_protocol::migrate::wire::{
    Move, MovePhase, MoveReason, MoveTarget, VOICE_MOVE_DEADLINE_MS_MAX,
};

use super::*;
use crate::channel::moving::Mover;
use crate::migrate::moves::{SWAP_RESEND, ghost_closes};
use crate::migrate::tombstone::LateResume;

pub const STANDBY_REFRESH_LEAD: Duration = Duration::from_secs(5);
pub const STANDBY_TOKEN_MAX: Duration = Duration::from_secs(24 * 60 * 60);
pub const RESCUE_CONFIRM_WINDOW: Duration = SPAN_LAPSE_HOLD;

#[derive(Debug, Default)]
pub(super) struct RescueTable {
    standbys: BTreeMap<MoveKey, Standby>,
    rescues: BTreeMap<MoveKey, RescueSlot>,
    disowned: BTreeSet<MoveKey>,
}

#[derive(Debug)]
struct Standby {
    move_id: Arc<str>,
    grant: StandbyGrant,
    reason: MoveReason,
    native_desktop: bool,
    owner_epoch: u64,
    expires: Instant,
    held_until: Instant,
}

#[derive(Debug)]
struct RescueSlot {
    move_id: Arc<str>,
    until: Instant,
    resend_at: Instant,
}

#[derive(Debug)]
pub(super) struct StandbyHold<'a> {
    pub room: &'a str,
    pub conn: &'a str,
    pub move_id: Arc<str>,
    pub grant: StandbyGrant,
    pub reason: MoveReason,
    pub native_desktop: bool,
    pub owner_epoch: u64,
    pub held_until: Instant,
}

impl RescueTable {
    pub(super) fn forget_room(&mut self, room: &str) {
        self.standbys.retain(|(slot_room, _), _| slot_room != room);
        self.rescues.retain(|(slot_room, _), _| slot_room != room);
        self.disowned.retain(|(slot_room, _)| slot_room != room);
    }

    pub(super) fn deadline(&self) -> Option<Instant> {
        self.rescues
            .values()
            .map(|slot| slot.resend_at.min(slot.until))
            .min()
    }

    pub(super) fn disowned(&mut self, room: &str, conn: &str) {
        self.disowned.insert(key(room, conn));
    }

    pub(super) fn rescuing(&self, room: &str, conn: &str) -> bool {
        self.rescues.contains_key(&key(room, conn))
    }

    pub(super) fn session_ended(&mut self, room: &str, conn: &str) {
        let slot_key = key(room, conn);
        self.rescues.remove(&slot_key);
        self.standbys.remove(&slot_key);
    }
}

fn token_lifetime(token: &str, clock_ms: u64) -> Option<Duration> {
    let payload = token.split('.').nth(1)?;
    let bytes = base64::engine::general_purpose::URL_SAFE_NO_PAD
        .decode(payload.trim_end_matches('='))
        .ok()?;
    let claims: serde_json::Value = serde_json::from_slice(&bytes).ok()?;
    let exp_ms = claims.get("exp")?.as_u64()?.checked_mul(1_000)?;
    Some(Duration::from_millis(exp_ms.saturating_sub(clock_ms)).min(STANDBY_TOKEN_MAX))
}

fn deadline_ms(left: Duration) -> u32 {
    u32::try_from(left.as_millis())
        .unwrap_or(u32::MAX)
        .clamp(1, VOICE_MOVE_DEADLINE_MS_MAX)
}

impl Standby {
    fn message(&self, phase: MovePhase, now: Instant) -> (Move, Duration) {
        let left = self
            .expires
            .saturating_duration_since(now)
            .min(Duration::from_millis(u64::from(VOICE_MOVE_DEADLINE_MS_MAX)));
        let message = Move {
            move_id: self.move_id.to_string(),
            phase,
            target: Some(MoveTarget {
                endpoint: self.grant.node.endpoint.clone(),
                token: self.grant.token.clone(),
                certificate_hashes: self.grant.node.certificate_hashes.clone(),
                region_id: self.grant.node.region_id.clone(),
                server_id: self.grant.node.server_id.clone(),
                native_desktop: self.native_desktop,
            }),
            deadline_ms: Some(deadline_ms(left)),
            reason: self.reason,
        };
        (message, left)
    }

    fn refresh_due(&self, now: Instant) -> bool {
        self.held_until < self.expires && now + STANDBY_REFRESH_LEAD >= self.held_until
    }
}

impl MigDesk {
    pub(super) fn hold_standby(&self, state: &mut DeskState, hold: StandbyHold<'_>, now: Instant) {
        let expires = token_lifetime(&hold.grant.token, (self.clock_ms)())
            .map_or(hold.held_until, |left| now + left);
        state.movers.rescue.standbys.insert(
            key(hold.room, hold.conn),
            Standby {
                move_id: hold.move_id,
                grant: hold.grant,
                reason: hold.reason,
                native_desktop: hold.native_desktop,
                owner_epoch: hold.owner_epoch,
                expires,
                held_until: hold.held_until,
            },
        );
    }

    pub(super) fn bury_moved(&self, state: &mut DeskState, room: &str, conn: &str, now: Instant) {
        let Some(slot) = state.movers.sources.get(&key(room, conn)) else {
            return;
        };
        let move_id = Arc::clone(slot.mv.move_id());
        let reason = slot.mv.reason();
        let target = slot.mv.redirect_target();
        state.tombstones.bury(conn, move_id, reason, target, now);
        state.movers.rescue.standbys.remove(&key(room, conn));
    }

    pub fn late_resume(&self, conn: &str, negotiated: bool, now: Instant) -> Option<LateResume> {
        let mut state = self.lock();
        if !state.movers.serving() {
            return None;
        }
        let late = state.tombstones.resume(conn, negotiated, now)?;
        if let LateResume::Redirect { redirect, .. } = &late {
            self.metrics.tombstone_redirect();
            let rooms: Vec<String> = state
                .movers
                .sources
                .keys()
                .filter(|(_, source)| source == conn)
                .map(|(room, _)| room.clone())
                .collect();
            for room in rooms {
                self.post_move(
                    &room,
                    MoveCommand::Deliver {
                        conn: conn.to_owned(),
                        op: fluxer_voice_protocol::signalling::VoiceOpcode::Move,
                        d: redirect.to_value(),
                    },
                );
            }
        }
        Some(late)
    }

    pub(super) fn rescue_bound(
        &self,
        state: &mut DeskState,
        room: &str,
        conn: &str,
        move_id: &Arc<str>,
        now: Instant,
    ) {
        state.tombstones.exhume(conn);
        state.movers.rescue.rescues.insert(
            key(room, conn),
            RescueSlot {
                move_id: Arc::clone(move_id),
                until: now + RESCUE_CONFIRM_WINDOW,
                resend_at: now,
            },
        );
        tracing::info!(
            event = "voice_mig_rescue_bound",
            room,
            "voice migration admitted a rescue attach and asks the home for ownership"
        );
        self.request_rescue(state, room, conn, now);
    }

    fn request_rescue(&self, state: &mut DeskState, room: &str, conn: &str, now: Instant) {
        let slot_key = key(room, conn);
        let Some(slot) = state.movers.rescue.rescues.get_mut(&slot_key) else {
            return;
        };
        slot.resend_at = now + SWAP_RESEND;
        let move_id = slot.move_id.to_string();
        let Some(record) = state.rooms.get(room) else {
            return;
        };
        let Some(span) = record.span.as_ref() else {
            return;
        };
        let Some(current) = span.topology().owners().get(conn).cloned() else {
            return;
        };
        if current.owner == self.server_id {
            let record = state
                .rooms
                .get_mut(room)
                .expect("the room was found a moment ago");
            self.rescue_confirmed(&mut state.movers, record, room, conn);
            return;
        }
        let request = RoomMessage::SwapRequest {
            move_id,
            conn: conn.to_owned(),
            owner: self.server_id.to_string(),
            owner_epoch: current.owner_epoch,
        };
        match span.topology().role() {
            RoomRole::Home => {
                let local = Arc::clone(&self.server_id);
                self.home_swap(state, room, &local, request, now);
            }
            RoomRole::Satellite { home } => {
                let sent = record.link_to(home).is_some_and(|link| link.send(request));
                if !sent {
                    tracing::debug!(
                        event = "voice_mig_rescue_unsent",
                        room,
                        node = home.as_ref(),
                        "voice migration keeps a rescue request until the home link answers"
                    );
                }
            }
        }
    }

    pub(super) fn rescue_confirmed(
        &self,
        movers: &mut MoveTable,
        record: &mut DeskRoom,
        room: &str,
        conn: &str,
    ) {
        if movers.rescue.rescues.remove(&key(room, conn)).is_none() {
            return;
        }
        record.arrivals_mut().confirm(conn);
        if let Some(span) = record.span.as_mut() {
            span.localize(conn);
        }
        let moved_away = movers
            .sources
            .get(&key(room, conn))
            .is_some_and(|slot| slot.mv.phase().swapped());
        if moved_away {
            movers.send_event(MoveEvent::TargetLost {
                room: room.to_owned(),
                conn: conn.to_owned(),
            });
        } else {
            self.metrics
                .participant(MoveMode::Seamless, MoveOutcome::Rescued);
        }
        self.post_move(
            room,
            MoveCommand::Confirm {
                conn: conn.to_owned(),
            },
        );
        tracing::info!(
            event = "voice_mig_rescue_confirmed",
            room,
            "voice migration confirmed the ownership of a rescued participant"
        );
    }

    fn rescue_refused(&self, state: &mut DeskState, room: &str, conn: &str, why: &'static str) {
        if state
            .movers
            .rescue
            .rescues
            .remove(&key(room, conn))
            .is_none()
        {
            return;
        }
        self.post_move(
            room,
            MoveCommand::Refuse {
                conn: conn.to_owned(),
            },
        );
        tracing::info!(
            event = "voice_mig_rescue_refused",
            room,
            reason = why,
            "voice migration closed a rescue attach the home did not confirm"
        );
    }

    pub(super) fn rescue_answered(
        &self,
        state: &mut DeskState,
        room: &str,
        conn: &str,
        owner: &str,
        refused: bool,
    ) -> bool {
        if !state.movers.rescue.rescuing(room, conn) {
            return false;
        }
        if refused {
            self.rescue_refused(state, room, conn, "refused");
        } else if owner == self.server_id.as_ref() {
            if let Some(record) = state.rooms.get_mut(room) {
                self.rescue_confirmed(&mut state.movers, record, room, conn);
            }
        } else {
            self.rescue_refused(state, room, conn, "superseded");
        }
        true
    }

    pub(super) fn poll_rescues(&self, state: &mut DeskState, now: Instant) {
        let due: Vec<(MoveKey, bool)> = state
            .movers
            .rescue
            .rescues
            .iter()
            .filter(|(_, slot)| slot.resend_at <= now || slot.until <= now)
            .map(|(slot_key, slot)| (slot_key.clone(), slot.until <= now))
            .collect();
        for ((room, conn), expired) in due {
            if expired {
                self.rescue_refused(state, &room, &conn, "unconfirmed");
            } else {
                self.request_rescue(state, &room, &conn, now);
            }
        }
    }

    pub(in crate::control::migrate) fn confirm_rescues(&self, room: &str) {
        let now = crate::clock::now();
        let mut state = self.lock();
        let conns: Vec<String> = state
            .movers
            .rescue
            .rescues
            .keys()
            .filter(|(slot_room, _)| slot_room == room)
            .map(|(_, conn)| conn.clone())
            .collect();
        for conn in conns {
            self.request_rescue(&mut state, room, &conn, now);
        }
        state.movers.wake();
    }

    pub(in crate::control::migrate) fn sweep_ghosts(&self, state: &mut DeskState, now: Instant) {
        if state.movers.rescue.disowned.is_empty() {
            return;
        }
        let candidates = std::mem::take(&mut state.movers.rescue.disowned);
        state.movers.adopted.retain(|_, until| now < *until);
        let local = Arc::clone(&self.server_id);
        let mut kept = BTreeSet::new();
        for (room, conn) in candidates {
            let Some(owner) = state
                .rooms
                .get(&room)
                .and_then(|record| record.span.as_ref())
                .and_then(|span| span.topology().owners().get(&conn))
                .cloned()
            else {
                continue;
            };
            let active = state
                .movers
                .sources
                .get(&key(&room, &conn))
                .filter(|slot| !slot.mv.phase().is_terminal() && now < slot.mv.deadline())
                .map(|slot| slot.mv.move_id().to_string())
                .or_else(|| {
                    state
                        .movers
                        .adopted
                        .contains_key(&key(&room, &conn))
                        .then(|| "adopted".to_owned())
                });
            let ghosts = ghost_closes(
                &local,
                [(conn.as_str(), owner.owner.as_ref(), active.as_deref())],
            );
            if ghosts.is_empty() {
                if owner.owner != local {
                    kept.insert((room, conn));
                }
                continue;
            }
            self.metrics.ghost_closed();
            self.post_move(
                &room,
                MoveCommand::Disown {
                    conn: conn.clone(),
                    owner: owner.owner.to_string(),
                    owner_epoch: owner.owner_epoch,
                },
            );
        }
        state.movers.rescue.disowned.append(&mut kept);
    }

    pub(in crate::control::migrate) fn refresh_standbys(
        &self,
        state: &mut DeskState,
        now: Instant,
    ) {
        if state.movers.rescue.standbys.is_empty() {
            return;
        }
        let local = Arc::clone(&self.server_id);
        let mut dropped = Vec::new();
        let mut due = Vec::new();
        for ((room, conn), standby) in &state.movers.rescue.standbys {
            let Some(span) = state
                .rooms
                .get(room)
                .and_then(|record| record.span.as_ref())
            else {
                dropped.push(key(room, conn));
                continue;
            };
            let owned = span.topology().owners().get(conn).is_some_and(|owner| {
                owner.owner == local && owner.owner_epoch == standby.owner_epoch
            });
            let moving = state
                .movers
                .sources
                .get(&key(room, conn))
                .is_some_and(|slot| !slot.mv.phase().is_terminal());
            let satellite = !span.topology().role().is_home();
            let stray = satellite
                && !moving
                && standby.grant.node.server_id != span.topology().home().as_ref();
            if !owned || !(satellite || moving) || stray || now >= standby.expires {
                dropped.push(key(room, conn));
            } else if standby.refresh_due(now) {
                due.push(key(room, conn));
            }
        }
        for slot_key in dropped {
            state.movers.rescue.standbys.remove(&slot_key);
        }
        for (room, conn) in due {
            self.deliver_standby(state, &room, &conn, now);
        }
    }

    fn deliver_standby(&self, state: &mut DeskState, room: &str, conn: &str, now: Instant) {
        let Some(standby) = state.movers.rescue.standbys.get_mut(&key(room, conn)) else {
            return;
        };
        let (message, left) = standby.message(MovePhase::Standby, now);
        standby.held_until = now + left;
        self.post_move(
            room,
            MoveCommand::Deliver {
                conn: conn.to_owned(),
                op: fluxer_voice_protocol::signalling::VoiceOpcode::Move,
                d: message.to_value(),
            },
        );
    }

    pub fn holds_standbys(&self) -> bool {
        !self.capabilities().is_empty() && self.lock().movers.serving()
    }

    pub async fn standby(&self, body: &MigStandby) -> MigResult<MigResults<MigStandbyResult>> {
        self.touched();
        Self::mode_allows(&self.lock())?;
        let room_id = RoomId(body.room.clone());
        if self.rooms.find(&room_id).is_none() {
            return Err(MigRefusal::UnknownRoom);
        }
        let conns = body.items.iter().map(|item| item.conn.clone()).collect();
        let movers: BTreeMap<String, Mover> = self
            .movers_of(&room_id, conns)
            .await
            .into_iter()
            .map(|mover| (mover.key.connection_id.clone(), mover))
            .collect();
        let now = crate::clock::now();
        let mut state = self.lock();
        let results = body
            .items
            .iter()
            .map(|item| MigStandbyResult {
                conn: item.conn.clone(),
                outcome: self.take_standby(&mut state, body, item, movers.get(&item.conn), now),
            })
            .collect();
        state.movers.wake();
        Ok(MigResults { results })
    }

    fn take_standby(
        &self,
        state: &mut DeskState,
        body: &MigStandby,
        item: &MigStandbyItem,
        mover: Option<&Mover>,
        now: Instant,
    ) -> StandbyOutcome {
        if !state.movers.serving() {
            return StandbyOutcome::Unknown;
        }
        let Some(span) = state
            .rooms
            .get(&body.room)
            .and_then(|record| record.span.as_ref())
        else {
            return StandbyOutcome::Unknown;
        };
        let Some(owner) = span.topology().owners().get(&item.conn) else {
            return StandbyOutcome::Unknown;
        };
        let rescuer = item.standby.node.server_id.as_str();
        if owner.user_id != item.user_id
            || rescuer == self.server_id.as_ref()
            || !span.topology().contains(rescuer)
        {
            return StandbyOutcome::Unknown;
        }
        if owner.owner != self.server_id
            || owner.owner_epoch != item.owner_epoch
            || span.topology().role().is_home()
        {
            return StandbyOutcome::NotOwner;
        }
        if rescuer != span.topology().home().as_ref() {
            return StandbyOutcome::Unknown;
        }
        let Some(mover) = mover else {
            return StandbyOutcome::Unknown;
        };
        if !mover.negotiated {
            return StandbyOutcome::Legacy;
        }
        if token_lifetime(&item.standby.token, (self.clock_ms)()).is_some_and(|left| left.is_zero())
        {
            return StandbyOutcome::Expired;
        }
        self.hold_standby(
            state,
            StandbyHold {
                room: &body.room,
                conn: &item.conn,
                move_id: Arc::from(item.move_id.as_str()),
                grant: item.standby.clone(),
                reason: body.reason,
                native_desktop: mover.native_desktop,
                owner_epoch: item.owner_epoch,
                held_until: now,
            },
            now,
        );
        self.deliver_standby(state, &body.room, &item.conn, now);
        StandbyOutcome::Held
    }

    pub(in crate::control::migrate) fn redirect_standbys(
        &self,
        state: &mut DeskState,
        room: &str,
        now: Instant,
    ) {
        if !state.movers.serving() {
            return;
        }
        let local = Arc::clone(&self.server_id);
        let lost: Vec<Arc<str>> = state
            .rooms
            .get(room)
            .map(|record| record.lapsed.keys().cloned().collect())
            .unwrap_or_default();
        let owners: BTreeMap<String, u64> = state
            .rooms
            .get(room)
            .and_then(|record| record.span.as_ref())
            .map(|span| {
                span.topology()
                    .owners()
                    .iter()
                    .filter(|(_, owner)| owner.owner == local)
                    .map(|(conn, owner)| (conn.to_owned(), owner.owner_epoch))
                    .collect()
            })
            .unwrap_or_default();
        let redirected: Vec<MoveKey> = state
            .movers
            .rescue
            .standbys
            .iter()
            .filter(|((slot_room, conn), standby)| {
                slot_room == room
                    && owners.get(conn) == Some(&standby.owner_epoch)
                    && standby.grant.node.server_id != *local
                    && !lost
                        .iter()
                        .any(|peer| **peer == *standby.grant.node.server_id)
                    && now < standby.expires
            })
            .map(|(slot_key, _)| slot_key.clone())
            .collect();
        for slot_key in redirected {
            let Some(standby) = state.movers.rescue.standbys.remove(&slot_key) else {
                continue;
            };
            let (message, _) = standby.message(MovePhase::Redirect, now);
            self.post_move(
                room,
                MoveCommand::Redirect {
                    conn: slot_key.1,
                    redirect: message.to_value(),
                },
            );
        }
    }

    pub(in crate::control::migrate) fn stale_home(
        &self,
        state: &mut DeskState,
        room: &str,
        home_epoch: u64,
    ) {
        let mut event = self.event(MigEventKind::Handoff, room);
        event.home_epoch = Some(home_epoch);
        event.outcome = Some("deposed".to_owned());
        Self::record(state, (self.clock_ms)(), event);
        tracing::warn!(
            event = "voice_mig_stale_home",
            room,
            home_epoch,
            "voice migration found a newer home and gives up its stale authority"
        );
        self.release_satellite(state, room, "deposed");
    }
}
