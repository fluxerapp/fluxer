// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_protocol::media_contract::MEDIA_DATAGRAM_KIND_LEN;
use fluxer_voice_protocol::migrate::wire::{
    VOICE_MOVE_ALIGN_TIMEOUT_MS, VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS,
};
use fluxer_voice_protocol::quic::framing::{
    ControlMessage, classify_media_datagram, encode_control_framed,
};
use fluxer_voice_protocol::quic::protocol::{MEDIA_CLIENT_LEAVE_CLOSE_CODE, MediaDatagramKind};
use fluxer_voice_protocol::signalling::{
    VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM, VOICE_MEDIA_CAPABILITIES_REQUIRED,
};
use zeroize::Zeroizing;

use super::call_group::CallGroup;
use super::{
    CONTROL_KEYFRAME_REQUEST_WINDOW, CONTROL_KEYFRAME_REQUESTS_PER_WINDOW_MAX, ClientSession,
    KeyframeRequestWindow, Phase, SessionEvent,
};
use crate::clock::{Micros, deadline_after};
use crate::migrate::merge::{MediaClass, ReceiveMerge, Verdict, rtp_key, rtx_key};
use crate::migrate::{
    ClientMoveState, MOVE_AUDIO_FLOWING_WINDOW, MOVE_AUDIO_FRAME, MOVE_AUDIO_MATCH,
    MOVE_OLD_PATH_LAG_MAX, MOVE_TRACK_ACTIVE_WINDOW, MoveError, MoveEvent, MoveFailure, MoveOffer,
    MoveStatus, MoveStatusState, MoveSwitch, PathRole, PathSlot, RESCUE_ATTACH_TIMEOUT, ReadyMove,
};
use crate::recv::RecvOutput;
use crate::transport::control::ControlReader;
use crate::transport::keyframe::{InboundKeyframeStreams, KeyframeChunkOutcome};
use crate::transport::queue::{SendFailure, TransmitQueue};
use crate::transport::{PathInfo, SendError, Transmit, TransportEnd};

pub(super) const CLOSE_REASON_MOVED: &[u8] = b"moved";
const CLOSE_REASON_MOVE_ENDED: &[u8] = b"move ended";
const MOVE_FLOOR_SETTLE: Duration = Duration::from_millis(40);
const MOVE_ALIGN_TIMEOUT: Duration = Duration::from_millis(VOICE_MOVE_ALIGN_TIMEOUT_MS as u64);
const MOVE_ALIGN_SLACK: Duration = Duration::from_millis(250);
const MOVE_CUT_HOLD: Duration = Duration::from_millis(VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS as u64)
    .saturating_sub(Duration::from_millis(500));

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum MovingPhase {
    AwaitingTransport,
    AwaitingServerSetup,
    Connected { capabilities: u64 },
}

pub(super) struct MovingPath {
    pub(super) slot: PathSlot,
    move_id: String,
    generation: u64,
    pub(super) phase: MovingPhase,
    pub(super) control: ControlReader,
    pub(super) keyframe_streams: InboundKeyframeStreams,
    pub(super) keyframe_requests: KeyframeRequestWindow,
    pub(super) transmits: TransmitQueue,
    pub(super) rtt: Option<Duration>,
    limits_revision: u64,
}

impl MovingPath {
    fn new(slot: PathSlot, move_id: String, generation: u64, now: Micros) -> Self {
        Self {
            slot,
            move_id,
            generation,
            phase: MovingPhase::AwaitingTransport,
            control: ControlReader::new(),
            keyframe_streams: InboundKeyframeStreams::new(),
            keyframe_requests: KeyframeRequestWindow {
                started: now,
                count: 0,
            },
            transmits: TransmitQueue::new(),
            rtt: None,
            limits_revision: 0,
        }
    }

    pub(super) fn connected(&self) -> bool {
        matches!(self.phase, MovingPhase::Connected { .. })
    }
}

pub(super) struct Migration {
    move_id: String,
    state: ClientMoveState,
    deadline: Micros,
    ready: Option<ReadyMove>,
    ready_at: Option<Micros>,
    awaiting_dave: Option<(ReadyMove, u64)>,
    bound_at: Option<Micros>,
    switched_at: Option<Micros>,
    pub(super) merge: ReceiveMerge,
}

pub(super) struct Retired {
    pub(super) slot: PathSlot,
    pub(super) transmits: TransmitQueue,
    drain: Option<Drain>,
}

struct Drain {
    merge: ReceiveMerge,
    until: Micros,
}

fn audio_merge<'a>(
    migration: &'a mut Option<Migration>,
    retired: &'a mut Option<Retired>,
) -> Option<&'a mut ReceiveMerge> {
    match migration {
        Some(migration) => Some(&mut migration.merge),
        None => retired
            .as_mut()?
            .drain
            .as_mut()
            .map(|drain| &mut drain.merge),
    }
}

macro_rules! lane_queues {
    ($session:ident) => {
        LaneQueues {
            primary: &mut $session.transmits,
            moving: $session
                .moving
                .as_mut()
                .filter(|moving| moving.connected())
                .map(|moving| &mut moving.transmits),
            links: $session
                .links
                .each_mut()
                .map(|link| link.as_mut().map(|link| &mut link.transmits)),
        }
    };
}
pub(super) use lane_queues;

fn duration_ms(duration: Duration) -> u32 {
    u32::try_from(duration.as_millis()).unwrap_or(u32::MAX)
}

impl ClientSession {
    pub(super) fn role_of(&self, slot: PathSlot) -> Option<PathRole> {
        if slot == self.primary_slot {
            return Some(PathRole::Primary);
        }
        self.moving
            .as_ref()
            .filter(|moving| moving.slot == slot)
            .map(|_| PathRole::Moving)
    }

    pub(super) fn moving_connected(&self) -> bool {
        self.moving.as_ref().is_some_and(MovingPath::connected)
    }

    pub(super) fn source_role(&self, ssrc: u32) -> PathRole {
        let lane = self.link_lane(ssrc);
        if lane
            .link_slot()
            .is_some_and(|slot| self.links[slot].is_some())
        {
            return lane;
        }
        let switched = self
            .migration
            .as_ref()
            .is_some_and(|migration| migration.merge.switched_to_target(ssrc));
        if switched && self.moving_connected() {
            PathRole::Moving
        } else {
            PathRole::Primary
        }
    }

    pub(super) fn queue(&mut self, role: PathRole) -> Option<&mut TransmitQueue> {
        match role {
            PathRole::Primary => Some(&mut self.transmits),
            PathRole::Moving => self
                .moving
                .as_mut()
                .filter(|moving| moving.connected())
                .map(|moving| &mut moving.transmits),
            PathRole::Link(slot) => self.link_queue(usize::from(slot)),
        }
    }

    pub(super) fn push_move_event(&mut self, event: MoveEvent) {
        self.push_event(SessionEvent::Move(event));
    }

    fn push_status(&mut self, state: MoveStatusState, reason: Option<MoveFailure>) {
        let Some(migration) = self.migration.as_ref() else {
            return;
        };
        let overlap = migration
            .bound_at
            .and_then(|bound| self.now.checked_duration_since(bound));
        let rtt = self.moving.as_ref().and_then(|moving| moving.rtt);
        let (gap_audio, gap_video) = match state {
            MoveStatusState::Cut => (
                Some(migration.merge.audio_gap()),
                migration.merge.video_gap(),
            ),
            _ => (None, None),
        };
        let status = MoveStatus {
            move_id: migration.move_id.clone(),
            state,
            reason,
            rtt_ms: rtt.map(duration_ms),
            gap_audio_ms: gap_audio.map(duration_ms),
            gap_video_ms: gap_video.map(duration_ms),
            overlap_ms: overlap
                .filter(|_| state == MoveStatusState::Cut)
                .map(duration_ms),
        }
        .clamped();
        self.move_statuses.push(status);
        self.release_move_statuses();
    }

    pub(super) fn release_move_statuses(&mut self) {
        let mut released = Vec::new();
        self.move_statuses
            .release(self.now, &mut |status| released.push(status));
        for status in released {
            self.push_move_event(MoveEvent::Status(status));
        }
    }

    pub(super) fn move_status_due(&self) -> Option<Micros> {
        self.move_statuses.next_release()
    }

    #[must_use]
    pub fn move_generation(&self) -> u64 {
        self.moves_begun
    }

    pub(super) fn switched_limits_revision(&self) -> Option<u64> {
        if self.migration_state() != Some(ClientMoveState::Switched) {
            return None;
        }
        self.moving.as_ref().map(|moving| moving.limits_revision)
    }

    pub(super) fn take_switched_limits(&mut self, revision: u64) {
        let moving = self
            .moving
            .as_mut()
            .expect("limits after the switch name the moving connection");
        assert!(revision > moving.limits_revision);
        self.limits.adopt_revision(moving.limits_revision);
        moving.limits_revision = revision;
    }

    fn migration_state(&self) -> Option<ClientMoveState> {
        self.migration.as_ref().map(|migration| migration.state)
    }

    fn checked_move(&self, move_id: &str) -> Result<ClientMoveState, MoveError> {
        if self.ended() {
            return Err(MoveError::SessionEnded);
        }
        match &self.migration {
            Some(migration) if migration.move_id == move_id => Ok(migration.state),
            _ => Err(MoveError::UnknownMove),
        }
    }

    pub(super) fn start_move(
        &mut self,
        offer: MoveOffer,
        now: Micros,
    ) -> Result<PathSlot, MoveError> {
        self.advance(now);
        if self.ended() {
            return Err(MoveError::SessionEnded);
        }
        if self.connected_capabilities().is_none() || self.rescuing {
            return Err(MoveError::NotConnected);
        }
        self.drain_timeout();
        self.fail_pair_links(super::LinkFailure::Moving);
        if self
            .retired
            .as_ref()
            .is_some_and(|retired| retired.transmits.closed())
        {
            self.retired = None;
        }
        if self.migration.is_some() || self.moving.is_some() || self.retired.is_some() {
            return Err(MoveError::Busy);
        }
        let slot = self.primary_slot.other();
        self.moves_begun += 1;
        let mut merge = ReceiveMerge::new();
        let mut heard = Vec::new();
        self.recv
            .active_audio_arrivals(self.now, MOVE_AUDIO_FLOWING_WINDOW, &mut heard);
        for (ssrc, sequence, at) in heard {
            merge.heard_before(ssrc, sequence, at);
        }
        self.moving = Some(MovingPath::new(
            slot,
            offer.move_id.clone(),
            self.moves_begun,
            self.now,
        ));
        self.migration = Some(Migration {
            move_id: offer.move_id,
            state: ClientMoveState::Offered,
            deadline: deadline_after(self.now, offer.deadline),
            ready: None,
            ready_at: None,
            awaiting_dave: None,
            bound_at: None,
            switched_at: None,
            merge,
        });
        self.send.open_moving(self.now);
        self.recv.open_moving_path();
        self.push_status(MoveStatusState::Connecting, None);
        Ok(slot)
    }

    pub(super) fn bind(
        &mut self,
        move_id: &str,
        ready: ReadyMove,
        now: Micros,
    ) -> Result<(), MoveError> {
        self.advance(now);
        if self.checked_move(move_id)? != ClientMoveState::Offered {
            return Err(MoveError::OutOfOrder);
        }
        if !ready.bound {
            self.abort_move(MoveFailure::Refused);
            return Ok(());
        }
        let watermark = self.call_group.as_ref().and_then(CallGroup::jobs_watermark);
        if let (Some(watermark), Some(migration)) = (watermark, &mut self.migration) {
            migration.awaiting_dave = Some((ready, watermark));
            return Ok(());
        }
        self.bind_in_step(ready);
        Ok(())
    }

    pub(super) fn resume_dave_bind(&mut self) {
        let Some(watermark) = self
            .migration
            .as_ref()
            .and_then(|migration| migration.awaiting_dave.as_ref())
            .map(|&(_, watermark)| watermark)
        else {
            return;
        };
        if self
            .call_group
            .as_ref()
            .is_some_and(|group| !group.applied_before(watermark))
        {
            return;
        }
        let Some(migration) = &mut self.migration else {
            return;
        };
        let Some((ready, _)) = migration.awaiting_dave.take() else {
            return;
        };
        if migration.state == ClientMoveState::Offered {
            self.bind_in_step(ready);
        }
    }

    fn bind_in_step(&mut self, ready: ReadyMove) {
        let alone_or_unkeyed =
            self.roster.is_empty() || !self.call_group.as_ref().is_some_and(CallGroup::is_keyed);
        let in_step = (ready.ungrouped() && alone_or_unkeyed)
            || self
                .call_group
                .as_ref()
                .is_some_and(|group| group.matches_epoch(ready.epoch, ready.transition_id));
        if !in_step {
            self.abort_move(MoveFailure::DaveBehind);
            return;
        }
        if let Some(migration) = &mut self.migration {
            migration.ready = Some(ready);
            migration.ready_at = Some(self.now);
        }
        self.try_bind();
    }

    fn try_bind(&mut self) {
        let connected = self.moving_connected();
        let Some(migration) = &mut self.migration else {
            return;
        };
        if migration.state != ClientMoveState::Offered || migration.ready.is_none() || !connected {
            return;
        }
        migration.state = ClientMoveState::Bound;
        migration.bound_at = Some(self.now);
        self.send.start_dual_audio();
        self.push_status(MoveStatusState::Bound, None);
        self.check_aligned();
    }

    fn jitter_floor_packets(&self) -> Option<usize> {
        let migration = self.migration.as_ref()?;
        let extra = if migration.state != ClientMoveState::Offered
            && migration.merge.audio_flowing(self.now)
        {
            migration.merge.extra_delay(self.now)?
        } else {
            match (self.primary_rtt, self.moving.as_ref()?.rtt) {
                (Some(primary), Some(moving)) => moving.saturating_sub(primary) / 2,
                _ => Duration::ZERO,
            }
        };
        let packets = usize::try_from(extra.as_micros().div_ceil(MOVE_AUDIO_FRAME.as_micros()))
            .unwrap_or(usize::MAX);
        Some(packets.min(crate::recv::AUDIO_JITTER_FLOOR_PACKETS_MAX))
    }

    fn jitter_floor_covers(&self, packets: usize) -> bool {
        let settled = self
            .recv
            .jitter_floor_stepped()
            .is_none_or(|stepped| self.now >= deadline_after(stepped, MOVE_FLOOR_SETTLE));
        settled && self.recv.jitter_floor() >= packets
    }

    fn align_latest(&self) -> Option<Micros> {
        let migration = self.migration.as_ref()?;
        if migration.state != ClientMoveState::Bound {
            return None;
        }
        let rtt = self
            .moving
            .as_ref()
            .and_then(|moving| moving.rtt)
            .unwrap_or_default();
        let latest = MOVE_ALIGN_TIMEOUT.saturating_sub(rtt + MOVE_ALIGN_SLACK);
        migration
            .ready_at
            .map(|ready| deadline_after(ready, latest))
    }

    fn cut_hold_end(&self) -> Option<Micros> {
        self.migration
            .as_ref()?
            .switched_at
            .map(|switched| deadline_after(switched, MOVE_CUT_HOLD))
    }

    fn check_aligned(&mut self) {
        let Some(state) = self.migration_state() else {
            return;
        };
        let Some(packets) = self.jitter_floor_packets() else {
            return;
        };
        self.recv.set_jitter_floor_target(packets, self.now);
        self.report_jitter_floor();
        if state != ClientMoveState::Bound {
            return;
        }
        let migration = self.migration.as_ref().expect("a bound move exists");
        let matched = !migration.merge.audio_flowing(self.now)
            || migration.merge.audio_matched() >= MOVE_AUDIO_MATCH
            || migration
                .merge
                .matched_pause_at()
                .is_some_and(|at| self.now >= at);
        let budget_spent = self.align_latest().is_some_and(|latest| self.now >= latest);
        if !matched || !(self.jitter_floor_covers(packets) || budget_spent) {
            return;
        }
        self.migration.as_mut().expect("a bound move exists").state = ClientMoveState::Aligned;
        self.push_status(MoveStatusState::Aligned, None);
    }

    pub(super) fn switch(&mut self, switch: &MoveSwitch, now: Micros) -> Result<(), MoveError> {
        self.advance(now);
        let state = self.checked_move(switch.move_id())?;
        match switch {
            MoveSwitch::Signalling { .. } => {
                if !matches!(state, ClientMoveState::Bound | ClientMoveState::Aligned) {
                    return Err(MoveError::OutOfOrder);
                }
                self.enter_switched();
            }
            MoveSwitch::Tracks { tracks, .. } => {
                if state != ClientMoveState::Switched {
                    return Err(MoveError::OutOfOrder);
                }
                let migration = self.migration.as_mut().expect("the move was checked");
                for track in tracks {
                    migration
                        .merge
                        .switch_track(track.ssrc, track.first_seq, track.mode, self.now);
                }
                self.report_switches();
            }
        }
        self.check_cut();
        Ok(())
    }

    fn enter_switched(&mut self) {
        let mut heard = Vec::new();
        self.recv
            .active_video_tracks(self.now, MOVE_TRACK_ACTIVE_WINDOW, &mut heard);
        heard.retain(|(ssrc, _)| !self.paused_videos.contains(ssrc));
        let migration = self.migration.as_mut().expect("a move is running");
        migration.state = ClientMoveState::Switched;
        migration.switched_at = Some(self.now);
        migration.merge.request_heard(&heard);
        let active: Vec<u32> = heard.iter().map(|&(ssrc, _)| ssrc).collect();
        let move_id = migration.move_id.clone();
        self.send.request_uplink_switch();
        self.send.switch_idle_tracks(self.now);
        self.push_status(MoveStatusState::Switched, None);
        if !active.is_empty() {
            self.push_move_event(MoveEvent::RequestTracks {
                move_id,
                ssrcs: active,
            });
        }
        self.report_switches();
    }

    pub(super) fn report_switches(&mut self) {
        let tracks: Vec<_> = self.send.take_uplink_switches().collect();
        for track in tracks {
            self.push_move_event(MoveEvent::UplinkSwitched { track });
        }
        let Some(migration) = &mut self.migration else {
            return;
        };
        let switched: Vec<u32> = migration.merge.take_switched().collect();
        for ssrc in switched {
            self.push_move_event(MoveEvent::SourceSwitched { ssrc });
        }
    }

    fn check_cut(&mut self) {
        if self.migration_state() != Some(ClientMoveState::Switched) {
            return;
        }
        self.send.switch_idle_tracks(self.now);
        let now = self.now;
        if let Some(migration) = self.migration.as_mut() {
            migration.merge.end_stalled(now);
        }
        self.report_switches();
        let delivered = self
            .migration
            .as_ref()
            .is_some_and(|migration| migration.merge.all_requested_delivered());
        if !delivered || !self.send.uplink_switched() {
            return;
        }
        let floor_ready = self
            .jitter_floor_packets()
            .is_none_or(|packets| self.jitter_floor_covers(packets))
            || self.quiet_cut_at().is_some_and(|at| self.now >= at);
        let audio_settled = self.audio_unsettled_until().is_none();
        let hold_over = self.cut_hold_end().is_some_and(|end| self.now >= end);
        if (floor_ready && audio_settled) || hold_over {
            self.cut();
        }
    }

    fn quiet_cut_at(&self) -> Option<Micros> {
        let migration = self.migration.as_ref()?;
        if migration.state != ClientMoveState::Switched
            || self.recv.jitter_floor() != 1
            || !self.jitter_floor_covers(1)
            || self.jitter_floor_packets()? != 2
        {
            return None;
        }
        let extra = self.moving.as_ref()?.rtt?.saturating_sub(self.primary_rtt?);
        if extra > MOVE_AUDIO_FRAME * 2 {
            return None;
        }
        migration.merge.quiet_spurt_at()
    }

    fn audio_unsettled_until(&self) -> Option<Micros> {
        let migration = self.migration.as_ref()?;
        if migration.state != ClientMoveState::Switched {
            return None;
        }
        migration.merge.audio_unsettled_until(self.now)
    }

    fn cut(&mut self) {
        self.release_held_now(false);
        self.push_status(MoveStatusState::Cut, None);
        self.promote_moving();
    }

    fn promote_moving(&mut self) {
        let moving = self
            .moving
            .take()
            .expect("a cut needs the moving connection");
        let MovingPhase::Connected { capabilities } = moving.phase else {
            unreachable!("a cut needs a connected moving connection");
        };
        let old_slot = self.primary_slot;
        let mut old_transmits = std::mem::replace(&mut self.transmits, moving.transmits);
        old_transmits.drop_pending();
        self.control = moving.control;
        let retired_keyframes =
            std::mem::replace(&mut self.keyframe_streams, moving.keyframe_streams);
        self.keyframe_requests = moving.keyframe_requests;
        self.primary_rtt = moving.rtt;
        self.primary_slot = moving.slot;
        self.limits.adopt_revision(moving.limits_revision);
        if let Phase::Connected { next_stats, .. } = self.phase {
            self.phase = Phase::Connected {
                capabilities,
                next_stats,
            };
        }
        self.send.promote_moving();
        self.recv.promote_moving_path();
        self.recv.clear_jitter_floor(self.now);
        self.report_jitter_floor();
        let migration = self.migration.take().expect("a cut ends a running move");
        self.retired = Some(Retired {
            slot: old_slot,
            transmits: old_transmits,
            drain: Some(Drain {
                merge: migration.merge,
                until: deadline_after(self.now, MOVE_OLD_PATH_LAG_MAX),
            }),
        });
        self.retire_keyframe_streams(retired_keyframes);
        self.push_move_event(MoveEvent::Completed {
            primary: self.primary_slot,
            move_id: moving.move_id,
            generation: moving.generation,
        });
    }

    pub(super) fn abort_move(&mut self, reason: MoveFailure) {
        if self.migration.is_none() {
            return;
        }
        self.release_held_now(true);
        if reason != MoveFailure::Cancelled {
            self.push_status(MoveStatusState::Failed, Some(reason));
        }
        self.migration = None;
        self.release_moving(reason);
    }

    fn release_moving(&mut self, reason: MoveFailure) {
        self.send.close_moving();
        self.recv.close_moving_path();
        self.recv.set_jitter_floor_target(0, self.now);
        self.report_jitter_floor();
        let Some(moving) = self.moving.take() else {
            return;
        };
        self.retire_keyframe_streams(moving.keyframe_streams);
        let mut transmits = moving.transmits;
        if moving.phase != MovingPhase::AwaitingTransport {
            transmits.close(MEDIA_CLIENT_LEAVE_CLOSE_CODE, CLOSE_REASON_MOVE_ENDED);
            self.drop_retired();
            self.retired = Some(Retired {
                slot: moving.slot,
                transmits,
                drain: None,
            });
        }
        self.push_move_event(MoveEvent::Aborted {
            slot: moving.slot,
            move_id: moving.move_id,
            generation: moving.generation,
            reason,
        });
    }

    pub(super) fn cancel(&mut self, move_id: &str, now: Micros) -> Result<(), MoveError> {
        self.advance(now);
        if self.checked_move(move_id)? == ClientMoveState::Switched {
            return Err(MoveError::OutOfOrder);
        }
        self.abort_move(MoveFailure::Cancelled);
        Ok(())
    }

    pub(super) fn move_deadline(&self) -> Option<Micros> {
        let Some(migration) = self.migration.as_ref() else {
            return self.drain_deadline();
        };
        let deadline = migration.deadline;
        let settled = self
            .recv
            .jitter_floor_stepped()
            .map(|stepped| deadline_after(stepped, MOVE_FLOOR_SETTLE));
        let stall = (self.migration_state() == Some(ClientMoveState::Switched))
            .then(|| migration.merge.next_stall())
            .flatten();
        let pause = (migration.state == ClientMoveState::Bound)
            .then(|| migration.merge.matched_pause_at())
            .flatten();
        let ahead = [
            self.align_latest(),
            pause,
            self.cut_hold_end(),
            self.audio_unsettled_until(),
            self.quiet_cut_at(),
            migration.merge.held_until(),
            settled,
            stall,
        ]
        .into_iter()
        .flatten()
        .filter(|&at| at > self.now);
        ahead.chain([deadline]).min()
    }

    pub(super) fn move_timeout(&mut self) {
        let Some(migration) = &self.migration else {
            self.drain_timeout();
            return;
        };
        if self.now < migration.deadline {
            self.release_held_now(false);
            self.check_aligned();
            self.check_cut();
            return;
        }
        if migration.state != ClientMoveState::Switched {
            self.abort_move(MoveFailure::Deadline);
            return;
        }
        self.send.force_uplink_switch();
        let now = self.now;
        self.migration
            .as_mut()
            .expect("a move is running")
            .merge
            .force_tracks(now);
        self.report_switches();
        self.cut();
    }

    pub(super) fn path_connected(&mut self, path: PathInfo, now: Micros) {
        self.advance(now);
        let Some(moving) = &mut self.moving else {
            return;
        };
        if moving.phase != MovingPhase::AwaitingTransport {
            self.abort_move(MoveFailure::Refused);
            return;
        }
        if path
            .max_datagram_size
            .is_some_and(|size| size <= MEDIA_DATAGRAM_KIND_LEN)
        {
            self.abort_move(MoveFailure::Transport);
            return;
        }
        moving.phase = MovingPhase::AwaitingServerSetup;
        self.send
            .set_datagram_len_max(PathRole::Moving, path.max_datagram_size);
    }

    fn moving_control(&mut self, message: ControlMessage) -> Result<(), MoveFailure> {
        let primary = self.connected_capabilities();
        let offered = self.config.offered_capabilities;
        let moving = self
            .moving
            .as_mut()
            .expect("control arrives on a moving path");
        match message {
            ControlMessage::ServerSetup { capabilities } => {
                if moving.phase != MovingPhase::AwaitingServerSetup
                    || capabilities & VOICE_MEDIA_CAPABILITIES_REQUIRED
                        != VOICE_MEDIA_CAPABILITIES_REQUIRED
                    || capabilities & offered != capabilities
                    || Some(capabilities) != primary
                {
                    return Err(MoveFailure::Refused);
                }
                moving.phase = MovingPhase::Connected { capabilities };
                self.try_bind();
                Ok(())
            }
            ControlMessage::RequestKeyframe { ssrc } => {
                let MovingPhase::Connected { capabilities } = moving.phase else {
                    return Err(MoveFailure::Refused);
                };
                if capabilities & VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM == 0 {
                    return Err(MoveFailure::Refused);
                }
                let window = &mut moving.keyframe_requests;
                let window_end = deadline_after(window.started, CONTROL_KEYFRAME_REQUEST_WINDOW);
                if window.count == 0 || self.now >= window_end {
                    *window = KeyframeRequestWindow {
                        started: self.now,
                        count: 0,
                    };
                }
                if window.count >= CONTROL_KEYFRAME_REQUESTS_PER_WINDOW_MAX {
                    return Err(MoveFailure::Refused);
                }
                window.count += 1;
                self.stats.keyframe_requests_received += 1;
                self.send.request_keyframe(ssrc, self.now);
                self.report_keyframe_requests();
                Ok(())
            }
            ControlMessage::ClientSetup { .. } | ControlMessage::EarlyClientSetup { .. } => {
                Err(MoveFailure::Refused)
            }
        }
    }

    pub(super) fn moving_control_bytes(&mut self, chunk: &[u8], now: Micros) {
        self.advance(now);
        let Some(moving) = &mut self.moving else {
            return;
        };
        if moving.phase == MovingPhase::AwaitingTransport {
            self.abort_move(MoveFailure::Refused);
            return;
        }
        let mut rest = chunk;
        while !rest.is_empty() {
            let Some(moving) = &mut self.moving else {
                return;
            };
            let Ok(taken) = moving.control.extend(rest) else {
                self.abort_move(MoveFailure::Refused);
                return;
            };
            rest = &rest[taken..];
            loop {
                let Some(moving) = &mut self.moving else {
                    return;
                };
                match moving.control.next_message() {
                    Ok(Some(message)) => {
                        if let Err(reason) = self.moving_control(message) {
                            self.abort_move(reason);
                            return;
                        }
                    }
                    Ok(None) => break,
                    Err(_) => {
                        self.abort_move(MoveFailure::Refused);
                        return;
                    }
                }
            }
        }
    }

    pub(super) fn receive_media(
        &mut self,
        role: PathRole,
        rtx: bool,
        payload: &[u8],
        outputs: &mut Vec<RecvOutput>,
    ) {
        if !self.lane_admits(role, rtx, payload) {
            return;
        }
        let now = self.now;
        let draining = self.migration.is_none();
        let merge_role = if draining { PathRole::Moving } else { role };
        let deliver = match audio_merge(&mut self.migration, &mut self.retired) {
            None => true,
            Some(merge) => {
                let key = if rtx {
                    rtx_key(payload)
                } else {
                    rtp_key(payload)
                };
                let class = key.map(|key| self.recv.media_class(key.ssrc, rtx));
                match key.zip(class) {
                    None => true,
                    Some((_, class)) if draining && class != MediaClass::Audio => true,
                    Some((key, class)) => match merge.decide(merge_role, key, rtx, class, now) {
                        Verdict::Deliver => true,
                        Verdict::Duplicate | Verdict::Withheld => false,
                        Verdict::Held => {
                            merge.keep_held(merge_role, &key, payload);
                            false
                        }
                        Verdict::Mismatch { video_ssrc } => {
                            if let Some(ssrc) = video_ssrc {
                                self.request_target_keyframe(ssrc);
                            }
                            self.push_move_event(MoveEvent::PayloadMismatch {
                                ssrc: key.ssrc,
                                video: video_ssrc.is_some(),
                            });
                            false
                        }
                    },
                }
            }
        };
        let mut sink = |output| outputs.push(output);
        if rtx {
            self.recv.on_rtx_via(role, payload, deliver, now, &mut sink);
        } else {
            self.recv.on_rtp_via(role, payload, deliver, now, &mut sink);
        }
        self.release_held(false, outputs);
    }

    fn release_held(&mut self, all: bool, outputs: &mut Vec<RecvOutput>) {
        let now = self.now;
        let Some(merge) = audio_merge(&mut self.migration, &mut self.retired) else {
            return;
        };
        let mut released = Vec::new();
        merge.take_released(now, all, &mut released);
        for packet in released {
            let key = rtp_key(&packet.bytes).expect("a held packet had a key");
            let verdict = merge.decide(packet.role, key, false, MediaClass::Audio, now);
            if verdict == Verdict::Deliver {
                self.recv
                    .on_released(false, &packet.bytes, now, &mut |output| {
                        outputs.push(output);
                    });
            }
        }
    }

    pub(super) fn retired_datagram(&mut self, bytes: &[u8], now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        self.expire_drain_before_input();
        let Some(drain) = self
            .retired
            .as_mut()
            .and_then(|retired| retired.drain.as_mut())
        else {
            return;
        };
        let Ok((kind, payload)) = classify_media_datagram(bytes) else {
            return;
        };
        let rtx = match kind {
            MediaDatagramKind::Rtp => false,
            MediaDatagramKind::Rtx => true,
            MediaDatagramKind::Rtcp | MediaDatagramKind::Fec => return,
        };
        let key = if rtx {
            rtx_key(payload)
        } else {
            rtp_key(payload)
        };
        let Some(key) = key else {
            return;
        };
        let class = self.recv.media_class(key.ssrc, rtx);
        if class != MediaClass::Audio {
            self.release_held_now(false);
            return;
        }
        let verdict = drain
            .merge
            .decide(PathRole::Primary, key, rtx, class, self.now);
        if verdict == Verdict::Held {
            drain.merge.keep_held(PathRole::Primary, &key, payload);
        }
        if verdict != Verdict::Deliver {
            self.release_held_now(false);
            return;
        }
        let mut outputs = std::mem::take(&mut self.recv_outputs);
        self.recv
            .on_released(rtx, payload, self.now, &mut |output| outputs.push(output));
        self.release_held(false, &mut outputs);
        self.take_recv_outputs(&mut outputs);
        self.recv_outputs = outputs;
    }

    fn drain_deadline(&self) -> Option<Micros> {
        let drain = self.retired.as_ref()?.drain.as_ref()?;
        [drain.merge.held_until(), Some(drain.until)]
            .into_iter()
            .flatten()
            .min()
    }

    pub(super) fn expire_drain_before_input(&mut self) {
        if self.drain_deadline().is_some_and(|at| self.now >= at) {
            self.drain_timeout();
        }
    }

    fn drain_timeout(&mut self) {
        let Some(until) = self
            .retired
            .as_ref()
            .and_then(|retired| retired.drain.as_ref())
            .map(|drain| drain.until)
        else {
            return;
        };
        if self.now < until {
            self.release_held_now(false);
            return;
        }
        self.end_drain();
    }

    fn end_drain(&mut self) {
        if self
            .retired
            .as_ref()
            .is_none_or(|retired| retired.drain.is_none())
        {
            return;
        }
        self.release_held_now(true);
        if let Some(retired) = self.retired.as_mut()
            && retired.drain.take().is_some()
        {
            retired
                .transmits
                .close(MEDIA_CLIENT_LEAVE_CLOSE_CODE, CLOSE_REASON_MOVED);
        }
    }

    pub(super) fn drop_retired(&mut self) {
        self.end_drain();
        self.retired = None;
    }

    fn release_held_now(&mut self, all: bool) {
        let mut outputs = std::mem::take(&mut self.recv_outputs);
        self.release_held(all, &mut outputs);
        self.take_recv_outputs(&mut outputs);
        self.recv_outputs = outputs;
    }

    pub(super) fn receive_fec(
        &mut self,
        role: PathRole,
        payload: &[u8],
        outputs: &mut Vec<RecvOutput>,
    ) {
        let deliver = role == PathRole::Primary && self.migration.is_none();
        let now = self.now;
        self.recv
            .on_fec_via(role, payload, deliver, now, &mut |output| {
                outputs.push(output)
            });
    }

    fn request_target_keyframe(&mut self, ssrc: u32) {
        let mut frame = Zeroizing::new(Vec::new());
        encode_control_framed(&mut *frame, &ControlMessage::RequestKeyframe { ssrc });
        if let Some(queue) = self.queue(PathRole::Moving) {
            queue.push_control(frame);
        }
    }

    pub(super) fn playout_target_reported(&mut self) {
        self.report_jitter_floor();
        if self.migration.is_none() {
            return;
        }
        self.check_aligned();
        self.check_cut();
    }

    pub(super) fn after_media(&mut self) {
        if self.migration.is_none() {
            return;
        }
        self.report_switches();
        self.check_aligned();
        self.check_cut();
    }

    pub(super) fn moving_datagram(&mut self, bytes: &[u8], now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        let Ok((kind, payload)) = classify_media_datagram(bytes) else {
            self.stats.datagrams_dropped_malformed += 1;
            return;
        };
        if !self.moving_connected() {
            self.stats.datagrams_dropped_early += 1;
            return;
        }
        self.stats.datagrams_received += 1;
        let mut outputs = std::mem::take(&mut self.recv_outputs);
        match kind {
            MediaDatagramKind::Rtcp => {
                let now = self.now;
                let migration = self.migration.as_ref();
                let recv = &mut self.recv;
                let parsed = self.send.on_rtcp(
                    PathRole::Moving,
                    payload,
                    now,
                    &mut self.stats,
                    &mut |report| {
                        let from_target = migration.is_some_and(|migration| {
                            migration.merge.switched_to_target(report.ssrc)
                        });
                        if from_target {
                            recv.on_sender_report_input(report, now);
                        }
                    },
                );
                if !parsed {
                    self.recv.on_malformed_rtcp();
                }
                self.observe_feedback_rtt(PathRole::Moving);
                self.report_keyframe_requests();
            }
            MediaDatagramKind::Rtp => {
                self.receive_media(PathRole::Moving, false, payload, &mut outputs)
            }
            MediaDatagramKind::Rtx => {
                self.receive_media(PathRole::Moving, true, payload, &mut outputs)
            }
            MediaDatagramKind::Fec => self.receive_fec(PathRole::Moving, payload, &mut outputs),
        }
        self.take_recv_outputs(&mut outputs);
        self.recv_outputs = outputs;
        self.after_media();
    }

    pub(super) fn moving_keyframe_stream(&mut self, id: u32, chunk: &[u8], fin: bool, now: Micros) {
        self.advance(now);
        if self.ended() {
            return;
        }
        self.expire_keyframe_streams();
        let Some(moving) = &mut self.moving else {
            return;
        };
        let capabilities = match moving.phase {
            MovingPhase::Connected { capabilities } => capabilities,
            MovingPhase::AwaitingServerSetup => {
                if moving.keyframe_streams.refuse(id, fin) {
                    self.stats.keyframe_streams_dropped += 1;
                    if !fin {
                        moving.transmits.push_stop(id);
                    }
                }
                return;
            }
            MovingPhase::AwaitingTransport => {
                self.abort_move(MoveFailure::Refused);
                return;
            }
        };
        if capabilities & VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM == 0 {
            self.abort_move(MoveFailure::Refused);
            return;
        }
        let mut outputs = Vec::new();
        match moving.keyframe_streams.on_chunk(id, chunk, fin, self.now) {
            KeyframeChunkOutcome::Buffered | KeyframeChunkOutcome::Ignored => {}
            KeyframeChunkOutcome::Opened(header) => {
                self.recv.keyframe_stream_opened(header, self.now);
            }
            KeyframeChunkOutcome::Received(header, packets) => {
                self.stats.keyframe_streams_received += 1;
                if let Some(migration) = &mut self.migration {
                    migration.merge.request(&[header.ssrc]);
                }
                let last = self
                    .recv
                    .receive_keyframe(header, &packets, self.now, &mut |output| {
                        outputs.push(output);
                    });
                if let Some(sequence) = last
                    && let Some(migration) = &mut self.migration
                {
                    migration
                        .merge
                        .target_keyframe(header.ssrc, sequence, self.now);
                }
            }
            KeyframeChunkOutcome::Invalid(header) => {
                self.stats.keyframe_streams_dropped += 1;
                self.keyframe_stream_failed(header);
            }
            KeyframeChunkOutcome::Refused(header) => {
                self.stats.keyframe_streams_dropped += 1;
                if !fin {
                    moving.transmits.push_stop(id);
                }
                self.keyframe_stream_failed(header);
            }
        }
        self.take_recv_outputs(&mut outputs);
        self.after_media();
    }

    pub(super) fn moving_closed(&mut self, end: TransportEnd, now: Micros) {
        self.advance(now);
        if let Some(moving) = &mut self.moving {
            moving.transmits.finish();
        }
        let reason = match end {
            TransportEnd::Closed => MoveFailure::Cancelled,
            TransportEnd::MediaUnreachable => MoveFailure::Connect,
            TransportEnd::TimedOut
            | TransportEnd::TransportFailure
            | TransportEnd::ProtocolViolation => MoveFailure::Transport,
        };
        self.moving_failed(reason, end);
    }

    pub(super) fn moving_failed(&mut self, reason: MoveFailure, end: TransportEnd) {
        let swapped = self.migration_state() == Some(ClientMoveState::Switched);
        if self.migration.is_some() {
            self.abort_move(reason);
        } else {
            self.release_moving(reason);
        }
        if swapped && !self.lose_owner(end) {
            self.end_with_close(end, CLOSE_REASON_MOVE_ENDED);
        }
    }

    pub(super) fn primary_lost(&mut self, end: TransportEnd) -> bool {
        let finishes = match self.migration_state() {
            Some(ClientMoveState::Switched) => true,
            Some(ClientMoveState::Bound | ClientMoveState::Aligned) => end != TransportEnd::Closed,
            _ => false,
        };
        if finishes && self.moving_connected() {
            self.transmits.finish();
            self.send.force_uplink_switch();
            let now = self.now;
            if let Some(migration) = &mut self.migration {
                migration.merge.force_tracks(now);
            }
            self.report_switches();
            self.cut();
            self.drop_retired();
            return true;
        }
        self.abort_move(MoveFailure::Transport);
        self.lose_owner(end)
    }

    fn lose_owner(&mut self, end: TransportEnd) -> bool {
        if !self.standby || self.connected_capabilities().is_none() || end == TransportEnd::Closed {
            return false;
        }
        self.detach();
        true
    }

    fn detach(&mut self) {
        self.fail_pair_links(super::LinkFailure::Moving);
        self.transmits.reset_connection();
        self.control.clear();
        for header in self.keyframe_streams.drain() {
            self.stats.keyframe_streams_dropped += 1;
            if let Some(header) = header {
                self.recv.abandon_keyframe_stream(header);
            }
        }
        self.recv.reset_primary_path();
        self.send.reset_primary(self.now);
        self.primary_rtt = None;
        self.limits.adopt_revision(0);
        self.rescuing = true;
        self.phase = Phase::AwaitingTransport {
            deadline: deadline_after(self.now, RESCUE_ATTACH_TIMEOUT),
        };
        self.push_move_event(MoveEvent::Detached {
            slot: self.primary_slot,
        });
    }

    pub(super) fn poll_retired(&mut self, slot: PathSlot) -> Option<Transmit<'_>> {
        if self
            .retired
            .as_ref()
            .is_some_and(|retired| retired.slot == slot && retired.transmits.closed())
        {
            self.drop_retired();
        }
        self.retired
            .as_mut()
            .filter(|retired| retired.slot == slot)
            .and_then(|retired| retired.transmits.poll())
    }

    pub(super) fn poll_moving(&mut self) -> Option<Transmit<'_>> {
        let now = self.now;
        let ended = self.ended();
        let moving = self.moving.as_mut()?;
        if !ended && moving.connected() {
            self.send.release_paced(
                PathRole::Moving,
                now,
                &mut moving.transmits,
                &mut self.stats,
            );
            self.send.release_probes(
                PathRole::Moving,
                now,
                &mut moving.transmits,
                &mut self.stats,
            );
        }
        moving.transmits.poll()
    }

    pub(super) fn report_path_failure(&mut self, slot: PathSlot, error: SendError) {
        let (queue, role) = if let Some(moving) =
            self.moving.as_mut().filter(|moving| moving.slot == slot)
        {
            (&mut moving.transmits, Some(PathRole::Moving))
        } else if let Some(retired) = self.retired.as_mut().filter(|retired| retired.slot == slot) {
            (&mut retired.transmits, None)
        } else {
            return;
        };
        if queue.report_failure(error) == SendFailure::DatagramDropped {
            if let Some(role) = role {
                self.send.on_uplink_blocked(role, self.now);
            }
            self.stats.datagrams_dropped_send_full += 1;
        }
    }

    pub(super) fn observe_feedback_rtt(&mut self, role: PathRole) {
        if self.host_path_rtt {
            return;
        }
        let Some(rtt) = self.send.feedback_rtt(role) else {
            return;
        };
        let slot = match role {
            PathRole::Primary => self.primary_slot,
            PathRole::Moving => match &self.moving {
                Some(moving) => moving.slot,
                None => return,
            },
            PathRole::Link(_) => return,
        };
        self.set_rtt(slot, rtt);
    }

    pub(super) fn set_rtt(&mut self, slot: PathSlot, rtt: Duration) {
        match self.role_of(slot) {
            Some(PathRole::Primary) => self.primary_rtt = Some(rtt),
            Some(PathRole::Moving) => {
                if let Some(moving) = &mut self.moving {
                    moving.rtt = Some(rtt);
                }
            }
            Some(PathRole::Link(_)) | None => {}
        }
        self.check_aligned();
    }

    pub(super) fn reattached(&mut self) -> bool {
        if !std::mem::take(&mut self.rescuing) {
            return false;
        }
        self.push_move_event(MoveEvent::Reattached);
        true
    }

    pub(super) fn forget_move_tracks(&mut self, ssrcs: &[u32]) {
        if let Some(migration) = &mut self.migration {
            for &ssrc in ssrcs {
                migration.merge.forget_track(ssrc);
            }
        }
        self.check_cut();
    }

    pub(super) fn moving_ended_session(&mut self) {
        self.move_statuses.clear();
        self.migration = None;
        self.moving = None;
        self.retired = None;
        self.rescuing = false;
    }
}
