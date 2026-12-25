// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::room::{ForwardedFrame, RoomMessage};
use fluxer_voice_protocol::migrate::control::{MoveMode, MoveTargetNode, StandbyGrant};
use fluxer_voice_protocol::migrate::steps::{ParticipantEvent, ParticipantPhase};
use fluxer_voice_protocol::migrate::wire::{
    Move, MoveFailure, MovePhase, MoveReason, MoveStatus, MoveStatusState, MoveSwitch, MoveTarget,
    VOICE_MOVE_ALIGN_TIMEOUT_MS, VOICE_MOVE_FORWARD_END_CAP_MS, VOICE_MOVE_OLD_PATH_LAG_MS,
    VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS,
};
use sha2::{Digest, Sha256};

use crate::signalling::resume::RESUME_BUFFER_FRAMES_MAX;

pub const ALIGN_TIMEOUT: Duration = Duration::from_millis(VOICE_MOVE_ALIGN_TIMEOUT_MS as u64);
pub const FORWARD_END_CAP: Duration = Duration::from_millis(VOICE_MOVE_FORWARD_END_CAP_MS as u64);
pub const PATH_CLOSE_AFTER_CUT: Duration =
    Duration::from_millis(VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS as u64);
pub const OLD_PATH_LAG: Duration = Duration::from_millis(VOICE_MOVE_OLD_PATH_LAG_MS as u64);
pub const ATTEMPTS_MAX: u8 = 2;
pub const SWAP_RESEND: Duration = Duration::from_millis(500);
pub const HELD_FRAMES_MAX: usize = RESUME_BUFFER_FRAMES_MAX;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum MoveOutcome {
    Committed,
    Cancelled,
    AbortedTarget,
    FellBack,
    Left,
    Rescued,
}

impl MoveOutcome {
    pub const ALL: [Self; 6] = [
        Self::Committed,
        Self::Cancelled,
        Self::AbortedTarget,
        Self::FellBack,
        Self::Left,
        Self::Rescued,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::Committed => "committed",
            Self::Cancelled => "cancelled",
            Self::AbortedTarget => "aborted_target",
            Self::FellBack => "fell_back",
            Self::Left => "left",
            Self::Rescued => "rescued",
        }
    }
}

#[derive(Debug, Eq, PartialEq)]
pub enum SourceAction {
    Send(Move),
    RequestSwap { withdraw: bool },
    SendSwitch(MoveSwitch),
    Link(RoomMessage),
    Close4024,
    ForceTracks,
    CloseTargetPath,
    Release,
    Retry,
    Finished(MoveOutcome),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum OfferRefusal {
    #[error("the connection is already moving")]
    InFlight,
    #[error("the token was already offered for an earlier attempt")]
    TokenReused,
    #[error("the participant ran out of seamless attempts")]
    AttemptsSpent,
    #[error("a seamless move needs a token")]
    NoToken,
}

#[derive(Debug)]
pub struct Offer {
    pub move_id: Arc<str>,
    pub user_id: String,
    pub conn: String,
    pub target: MoveTargetNode,
    pub reason: MoveReason,
    pub token: String,
    pub native_desktop: bool,
    pub standby: Option<StandbyGrant>,
    pub deadline: Duration,
}

#[derive(Debug)]
pub struct SourceMove {
    move_id: Arc<str>,
    user_id: String,
    conn: String,
    target: MoveTargetNode,
    reason: MoveReason,
    token: String,
    native_desktop: bool,
    standby: Option<StandbyGrant>,
    phase: ParticipantPhase,
    phase_at: Instant,
    prepare_at: Option<Instant>,
    started: Instant,
    deadline: Instant,
    attempt: u8,
    spent_tokens: Vec<[u8; 32]>,
    owner_epoch: Option<u64>,
    last_seq: Option<u16>,
    forwarding: bool,
    swap: Option<SwapWait>,
    cancel_after_swap: Option<bool>,
    phase_times: Vec<(ParticipantPhase, Duration)>,
}

#[derive(Clone, Copy, Debug)]
struct SwapWait {
    resend_at: Instant,
    withdraw: bool,
}

fn token_digest(token: &str) -> [u8; 32] {
    Sha256::digest(token.as_bytes()).into()
}

impl SourceMove {
    pub fn offer(
        offer: Offer,
        now: Instant,
        prepare_at: Instant,
    ) -> Result<(Self, Vec<SourceAction>), OfferRefusal> {
        if offer.token.is_empty() {
            return Err(OfferRefusal::NoToken);
        }
        let mut source = Self {
            move_id: offer.move_id,
            user_id: offer.user_id,
            conn: offer.conn,
            target: offer.target,
            reason: offer.reason,
            spent_tokens: vec![token_digest(&offer.token)],
            token: offer.token,
            native_desktop: offer.native_desktop,
            standby: offer.standby,
            phase: ParticipantPhase::Steady,
            phase_at: now,
            prepare_at: (prepare_at > now).then_some(prepare_at),
            started: now,
            deadline: now + offer.deadline,
            attempt: 1,
            owner_epoch: None,
            last_seq: None,
            forwarding: false,
            swap: None,
            cancel_after_swap: None,
            phase_times: Vec::new(),
        };
        source.step(ParticipantEvent::Prepare, now);
        let actions = if source.prepare_at.is_some() {
            Vec::new()
        } else {
            source.prepare_actions(now)
        };
        Ok((source, actions))
    }

    pub fn retry(&mut self, offer: Offer, now: Instant) -> Result<Vec<SourceAction>, OfferRefusal> {
        if !self.phase.is_terminal() {
            return Err(OfferRefusal::InFlight);
        }
        if self.attempt >= ATTEMPTS_MAX {
            return Err(OfferRefusal::AttemptsSpent);
        }
        let digest = token_digest(&offer.token);
        if offer.token.is_empty() {
            return Err(OfferRefusal::NoToken);
        }
        if self.spent_tokens.contains(&digest) {
            return Err(OfferRefusal::TokenReused);
        }
        self.spent_tokens.push(digest);
        self.move_id = offer.move_id;
        self.target = offer.target;
        self.reason = offer.reason;
        self.token = offer.token;
        self.standby = offer.standby;
        self.attempt += 1;
        self.phase = ParticipantPhase::Steady;
        self.started = now;
        self.deadline = now + offer.deadline;
        self.owner_epoch = None;
        self.last_seq = None;
        self.forwarding = false;
        self.swap = None;
        self.cancel_after_swap = None;
        self.prepare_at = None;
        self.step(ParticipantEvent::Prepare, now);
        Ok(self.prepare_actions(now))
    }

    fn prepare_actions(&self, now: Instant) -> Vec<SourceAction> {
        let mut actions = vec![SourceAction::Send(
            self.prepare_message(MovePhase::Prepare, now),
        )];
        if let Some(standby) = &self.standby {
            actions.push(SourceAction::Send(Move {
                move_id: self.move_id.to_string(),
                phase: MovePhase::Standby,
                target: Some(MoveTarget {
                    endpoint: standby.node.endpoint.clone(),
                    token: standby.token.clone(),
                    certificate_hashes: standby.node.certificate_hashes.clone(),
                    region_id: standby.node.region_id.clone(),
                    server_id: standby.node.server_id.clone(),
                    native_desktop: self.native_desktop,
                }),
                deadline_ms: Some(self.deadline_ms_left(now)),
                reason: self.reason,
            }));
        }
        actions
    }

    fn deadline_ms_left(&self, now: Instant) -> u32 {
        let left = self.deadline.saturating_duration_since(now).as_millis();
        u32::try_from(left).unwrap_or(u32::MAX).max(1)
    }

    fn prepare_message(&self, phase: MovePhase, now: Instant) -> Move {
        Move {
            move_id: self.move_id.to_string(),
            phase,
            target: Some(MoveTarget {
                endpoint: self.target.endpoint.clone(),
                token: self.token.clone(),
                certificate_hashes: self.target.certificate_hashes.clone(),
                region_id: self.target.region_id.clone(),
                server_id: self.target.server_id.clone(),
                native_desktop: self.native_desktop,
            }),
            deadline_ms: Some(self.deadline_ms_left(now)),
            reason: self.reason,
        }
    }

    fn cancel_message(&self) -> Move {
        Move {
            move_id: self.move_id.to_string(),
            phase: MovePhase::Cancel,
            target: None,
            deadline_ms: None,
            reason: self.reason,
        }
    }

    fn step(&mut self, event: ParticipantEvent, now: Instant) -> bool {
        match self.phase.next(event) {
            Some(next) => {
                if !self.phase.is_terminal() {
                    self.phase_times
                        .push((self.phase, now.saturating_duration_since(self.phase_at)));
                }
                self.phase = next;
                self.phase_at = now;
                true
            }
            None => false,
        }
    }

    pub fn move_id(&self) -> &Arc<str> {
        &self.move_id
    }

    pub fn conn(&self) -> &str {
        &self.conn
    }

    pub fn user_id(&self) -> &str {
        &self.user_id
    }

    pub const fn phase(&self) -> ParticipantPhase {
        self.phase
    }

    pub fn take_phase_times(&mut self) -> Vec<(ParticipantPhase, Duration)> {
        std::mem::take(&mut self.phase_times)
    }

    pub const fn owner_epoch(&self) -> Option<u64> {
        self.owner_epoch
    }

    pub fn target(&self) -> &MoveTargetNode {
        &self.target
    }

    pub const fn reason(&self) -> MoveReason {
        self.reason
    }

    pub const fn deadline(&self) -> Instant {
        self.deadline
    }

    pub fn redirect_target(&self) -> MoveTarget {
        self.prepare_message(MovePhase::Redirect, self.phase_at)
            .target
            .expect("a prepare message always names its target")
    }

    pub fn elapsed(&self, now: Instant) -> Duration {
        now.saturating_duration_since(self.started)
    }

    pub fn status(&mut self, status: &MoveStatus, now: Instant) -> Vec<SourceAction> {
        if status.move_id != *self.move_id {
            return Vec::new();
        }
        match status.state {
            MoveStatusState::Connecting => Vec::new(),
            MoveStatusState::Bound => {
                self.step(ParticipantEvent::Ready, now);
                Vec::new()
            }
            MoveStatusState::Aligned => {
                if self.phase == ParticipantPhase::Offered {
                    self.step(ParticipantEvent::Ready, now);
                }
                if self.phase == ParticipantPhase::Bound {
                    self.step(ParticipantEvent::Aligned, now);
                }
                if self.phase == ParticipantPhase::Aligned && self.swap.is_none() {
                    self.swap = Some(SwapWait {
                        resend_at: now + SWAP_RESEND,
                        withdraw: false,
                    });
                    vec![SourceAction::RequestSwap { withdraw: false }]
                } else {
                    Vec::new()
                }
            }
            MoveStatusState::Switched => self.switched(now),
            MoveStatusState::Cut => self.cut(now),
            MoveStatusState::Failed => self.failed(status.reason, now),
        }
    }

    pub fn swapped(&mut self, owner_epoch: u64, last_seq: u16, now: Instant) -> Vec<SourceAction> {
        if self.phase == ParticipantPhase::Bound {
            self.step(ParticipantEvent::Aligned, now);
        }
        if !self.step(ParticipantEvent::Swap, now) {
            return Vec::new();
        }
        self.swap = None;
        self.owner_epoch = Some(owner_epoch);
        self.last_seq = Some(last_seq);
        self.forwarding = true;
        let mut actions = vec![SourceAction::SendSwitch(MoveSwitch::Signalling {
            move_id: self.move_id.to_string(),
            last_seq,
        })];
        if self.cancel_after_swap.take() == Some(false) {
            actions.extend(self.force_cut(now));
        }
        actions
    }

    pub const fn swap_requested(&self) -> bool {
        self.swap.is_some() && !self.phase.swapped() && !self.phase.is_terminal()
    }

    pub const fn withdrawing(&self) -> bool {
        self.swap_requested() && matches!(self.swap, Some(SwapWait { withdraw: true, .. }))
    }

    pub fn swap_kept(&mut self, now: Instant) -> Vec<SourceAction> {
        if !self.swap_requested() {
            return Vec::new();
        }
        self.swap = None;
        let cancelled = self.cancel_after_swap.take().is_some();
        if !self.step(ParticipantEvent::Cancel, now) {
            return Vec::new();
        }
        vec![
            SourceAction::Send(self.cancel_message()),
            SourceAction::CloseTargetPath,
            if cancelled {
                SourceAction::Finished(MoveOutcome::Cancelled)
            } else if self.attempt >= ATTEMPTS_MAX {
                SourceAction::Finished(MoveOutcome::FellBack)
            } else {
                SourceAction::Retry
            },
        ]
    }

    fn withdraw(&mut self, now: Instant) -> Vec<SourceAction> {
        match &mut self.swap {
            Some(swap) if !swap.withdraw => {
                swap.withdraw = true;
                swap.resend_at = now + SWAP_RESEND;
                vec![SourceAction::RequestSwap { withdraw: true }]
            }
            _ => Vec::new(),
        }
    }

    fn resend_swap(&mut self, now: Instant) -> Vec<SourceAction> {
        if now >= self.deadline && !self.withdrawing() {
            return self.withdraw(now);
        }
        match &mut self.swap {
            Some(swap) if now >= swap.resend_at => {
                swap.resend_at = now + SWAP_RESEND;
                vec![SourceAction::RequestSwap {
                    withdraw: swap.withdraw,
                }]
            }
            _ => Vec::new(),
        }
    }

    pub fn client_frame(&mut self, op: u8, frame: ForwardedFrame) -> Option<SourceAction> {
        self.forwarding.then(|| {
            SourceAction::Link(RoomMessage::ForwardedOp {
                conn: self.conn.clone(),
                op,
                frame,
            })
        })
    }

    pub const fn forwarding(&self) -> bool {
        self.forwarding
    }

    fn end_forwarding(&mut self) -> Option<SourceAction> {
        std::mem::take(&mut self.forwarding).then(|| {
            SourceAction::Link(RoomMessage::ForwardEnd {
                conn: self.conn.clone(),
            })
        })
    }

    fn switched(&mut self, now: Instant) -> Vec<SourceAction> {
        if !self.step(ParticipantEvent::SignallingSwitched, now) {
            return Vec::new();
        }
        self.end_forwarding().into_iter().collect()
    }

    fn cut(&mut self, now: Instant) -> Vec<SourceAction> {
        if self.phase == ParticipantPhase::Swapped {
            self.step(ParticipantEvent::SignallingSwitched, now);
        }
        let mut actions: Vec<SourceAction> = self.end_forwarding().into_iter().collect();
        if self.step(ParticipantEvent::Cut, now) {
            actions.extend(self.release(now));
        }
        actions
    }

    fn release(&mut self, now: Instant) -> Vec<SourceAction> {
        self.step(ParticipantEvent::PathClosed, now);
        vec![
            SourceAction::Release,
            SourceAction::Finished(MoveOutcome::Committed),
        ]
    }

    fn failed(&mut self, reason: Option<MoveFailure>, now: Instant) -> Vec<SourceAction> {
        if self.phase.swapped() || self.swap_requested() {
            return Vec::new();
        }
        if !self.step(ParticipantEvent::Failed, now) {
            return Vec::new();
        }
        let mut actions = vec![SourceAction::CloseTargetPath];
        if reason == Some(MoveFailure::DaveBehind) || self.attempt >= ATTEMPTS_MAX {
            actions.push(SourceAction::Finished(MoveOutcome::FellBack));
        } else {
            actions.push(SourceAction::Retry);
        }
        actions
    }

    pub fn cancel(&mut self, finish_in_flight: bool, now: Instant) -> Vec<SourceAction> {
        if self.swap_requested() {
            let finish = finish_in_flight && self.cancel_after_swap != Some(false);
            self.cancel_after_swap = Some(finish);
            if finish {
                return Vec::new();
            }
            return self.withdraw(now);
        }
        if self.phase.swapped() && finish_in_flight {
            return Vec::new();
        }
        if self.phase.swapped() {
            return self.force_cut(now);
        }
        if !self.step(ParticipantEvent::Cancel, now) {
            return Vec::new();
        }
        vec![
            SourceAction::Send(self.cancel_message()),
            SourceAction::CloseTargetPath,
            SourceAction::Finished(MoveOutcome::Cancelled),
        ]
    }

    fn force_cut(&mut self, now: Instant) -> Vec<SourceAction> {
        let mut actions: Vec<SourceAction> = self.end_forwarding().into_iter().collect();
        if self.step(ParticipantEvent::Deadline, now) {
            actions.push(SourceAction::ForceTracks);
            actions.push(SourceAction::Close4024);
            actions.extend(self.release(now));
        }
        actions
    }

    pub fn target_lost(&mut self, now: Instant) -> Vec<SourceAction> {
        if !self.step(ParticipantEvent::TargetLost, now) {
            return Vec::new();
        }
        if self.phase == ParticipantPhase::Rescued {
            self.forwarding = false;
            vec![SourceAction::Finished(MoveOutcome::Rescued)]
        } else if self.attempt >= ATTEMPTS_MAX {
            vec![SourceAction::Finished(MoveOutcome::AbortedTarget)]
        } else {
            vec![
                SourceAction::Finished(MoveOutcome::AbortedTarget),
                SourceAction::Retry,
            ]
        }
    }

    pub fn left(&mut self, now: Instant) -> Vec<SourceAction> {
        let mut actions: Vec<SourceAction> = self.end_forwarding().into_iter().collect();
        if self.step(ParticipantEvent::Left, now) {
            actions.push(SourceAction::CloseTargetPath);
            actions.push(SourceAction::Finished(MoveOutcome::Left));
        }
        actions
    }

    pub fn next_deadline(&self) -> Option<Instant> {
        if self.phase.is_terminal() {
            return None;
        }
        if let Some(swap) = self.swap.filter(|_| self.swap_requested()) {
            return Some(if swap.withdraw {
                swap.resend_at
            } else {
                swap.resend_at.min(self.deadline)
            });
        }
        let phase = match self.phase {
            ParticipantPhase::Offered => self.prepare_at,
            ParticipantPhase::Cut => Some(self.phase_at + PATH_CLOSE_AFTER_CUT),
            _ => None,
        };
        Some(phase.map_or(self.deadline, |phase| phase.min(self.deadline)))
    }

    pub fn poll(&mut self, now: Instant) -> Vec<SourceAction> {
        if self.phase == ParticipantPhase::Cut && now >= self.phase_at + PATH_CLOSE_AFTER_CUT {
            let mut actions = vec![SourceAction::Close4024];
            actions.extend(self.release(now));
            return actions;
        }
        if self.phase == ParticipantPhase::Offered && self.prepare_at.is_some_and(|at| now >= at) {
            self.prepare_at = None;
            return self.prepare_actions(now);
        }
        if self.swap_requested() {
            return self.resend_swap(now);
        }
        if now < self.deadline || self.phase.is_terminal() {
            return Vec::new();
        }
        if self.phase.swapped() {
            return self.force_cut(now);
        }
        if !self.step(ParticipantEvent::Deadline, now) {
            return Vec::new();
        }
        vec![
            SourceAction::Send(self.cancel_message()),
            SourceAction::CloseTargetPath,
            if self.attempt >= ATTEMPTS_MAX {
                SourceAction::Finished(MoveOutcome::FellBack)
            } else {
                SourceAction::Retry
            },
        ]
    }

    pub const fn mode(&self) -> MoveMode {
        MoveMode::Seamless
    }
}

#[derive(Debug, Eq, PartialEq)]
pub enum TargetAction {
    StopForwarding,
    ClosePath,
    Deliver(Vec<(u8, ForwardedFrame)>),
}

#[derive(Debug)]
pub struct ArrivingMove {
    move_id: Arc<str>,
    conn: String,
    bound_at: Instant,
    aligned: bool,
    forwarding: bool,
    hold: Option<SignallingHold>,
    continued: bool,
    cut_at: Option<Instant>,
}

impl ArrivingMove {
    pub fn bound(move_id: Arc<str>, conn: String, now: Instant) -> Self {
        Self {
            move_id,
            conn,
            bound_at: now,
            aligned: false,
            forwarding: true,
            hold: None,
            continued: false,
            cut_at: None,
        }
    }

    pub fn move_id(&self) -> &Arc<str> {
        &self.move_id
    }

    pub fn conn(&self) -> &str {
        &self.conn
    }

    pub const fn forwarding(&self) -> bool {
        self.forwarding
    }

    pub fn status(&mut self, status: &MoveStatus) {
        if status.move_id == *self.move_id
            && matches!(
                status.state,
                MoveStatusState::Aligned | MoveStatusState::Switched | MoveStatusState::Cut
            )
        {
            self.aligned = true;
        }
    }

    pub fn continued(&mut self) {
        self.continued = true;
    }

    pub fn cut(&mut self, now: Instant) -> bool {
        let first = self.cut_at.is_none();
        self.cut_at.get_or_insert(now);
        first
    }

    pub fn cut_due(&self) -> bool {
        self.cut_at.is_some()
            && self.continued
            && self.hold.as_ref().is_none_or(SignallingHold::ended)
    }

    pub fn switch_lost(&self, now: Instant) -> bool {
        !self.continued && self.cut_at.is_some_and(|at| now >= at + FORWARD_END_CAP)
    }

    pub fn swapped(&mut self, now: Instant) {
        self.aligned = true;
        if self.hold.is_none() {
            self.hold = Some(SignallingHold::new(now));
        }
    }

    pub fn direct(&mut self, op: u8, frame: ForwardedFrame, now: Instant) -> TargetAction {
        match &mut self.hold {
            Some(hold) => TargetAction::Deliver(hold.direct(op, frame, now)),
            None => TargetAction::Deliver(vec![(op, frame)]),
        }
    }

    pub fn forwarded(&mut self, op: u8, frame: ForwardedFrame, now: Instant) -> TargetAction {
        let hold = self.hold.get_or_insert_with(|| SignallingHold::new(now));
        TargetAction::Deliver(hold.forwarded(op, frame))
    }

    pub fn forward_end(&mut self, now: Instant) -> TargetAction {
        let hold = self.hold.get_or_insert_with(|| SignallingHold::new(now));
        TargetAction::Deliver(hold.end())
    }

    pub fn next_deadline(&self) -> Option<Instant> {
        let align = (!self.aligned && self.forwarding).then_some(self.bound_at + ALIGN_TIMEOUT);
        let hold = self.hold.as_ref().and_then(SignallingHold::next_deadline);
        let switch = self
            .cut_at
            .filter(|_| !self.continued)
            .map(|at| at + FORWARD_END_CAP);
        [align, hold, switch].into_iter().flatten().min()
    }

    pub fn poll(&mut self, now: Instant) -> Vec<TargetAction> {
        let mut actions = Vec::new();
        if !self.aligned && self.forwarding && now >= self.bound_at + ALIGN_TIMEOUT {
            self.forwarding = false;
            actions.push(TargetAction::StopForwarding);
            actions.push(TargetAction::ClosePath);
        }
        if let Some(hold) = &mut self.hold {
            let released = hold.poll(now);
            if !released.is_empty() {
                actions.push(TargetAction::Deliver(released));
            }
        }
        actions
    }
}

#[derive(Debug)]
pub struct SignallingHold {
    opened_at: Instant,
    held: VecDeque<(u8, ForwardedFrame)>,
    ended: bool,
}

impl SignallingHold {
    pub fn new(now: Instant) -> Self {
        Self {
            opened_at: now,
            held: VecDeque::new(),
            ended: false,
        }
    }

    pub const fn ended(&self) -> bool {
        self.ended
    }

    pub fn direct(
        &mut self,
        op: u8,
        frame: ForwardedFrame,
        now: Instant,
    ) -> Vec<(u8, ForwardedFrame)> {
        if self.ended || now >= self.opened_at + FORWARD_END_CAP {
            let mut released = self.end();
            released.push((op, frame));
            return released;
        }
        self.held.push_back((op, frame));
        if self.held.len() >= HELD_FRAMES_MAX {
            return self.end();
        }
        Vec::new()
    }

    pub fn forwarded(&mut self, op: u8, frame: ForwardedFrame) -> Vec<(u8, ForwardedFrame)> {
        vec![(op, frame)]
    }

    pub fn end(&mut self) -> Vec<(u8, ForwardedFrame)> {
        self.ended = true;
        self.held.drain(..).collect()
    }

    pub fn next_deadline(&self) -> Option<Instant> {
        (!self.ended).then_some(self.opened_at + FORWARD_END_CAP)
    }

    pub fn poll(&mut self, now: Instant) -> Vec<(u8, ForwardedFrame)> {
        if !self.ended && now >= self.opened_at + FORWARD_END_CAP {
            self.end()
        } else {
            Vec::new()
        }
    }
}

pub fn ghost_closes<'a>(
    local: &'a str,
    sessions: impl IntoIterator<Item = (&'a str, &'a str, Option<&'a str>)>,
) -> Vec<&'a str> {
    sessions
        .into_iter()
        .filter(|(_, owner, active_move)| *owner != local && active_move.is_none())
        .map(|(conn, _, _)| conn)
        .collect()
}
