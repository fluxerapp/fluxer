// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_client_core::migrate::{
    MoveEvent, MoveOffer, MoveSwitch, MoveSwitchMode, MoveSwitchTrack, PathSlot, ReadyMove,
};
use fluxer_voice_client_core::transport::driver::MoveDial;
use fluxer_voice_client_core::transport::quinn::QuinnTarget;
use fluxer_voice_client_core::{MediaSession, Micros};
use zeroize::Zeroizing;

use super::{NOT_CONNECTED, Pump, convert};
use crate::host::protocol::{
    MoveRequest, MoveTrackSwitch, PumpCommand, PumpEvent, QuicTls, StandbyRequest, WarningOperation,
};

pub(super) const MOVE_TARGET_NOT_NATIVE: &str = "move target is not a native desktop node";
const MOVE_INPUT_INVALID: &str = "invalid move input";

pub(super) struct Standby {
    target: QuinnTarget,
    setup: Zeroizing<Vec<u8>>,
}

fn dial_parts(
    quic_url: &str,
    tls: &QuicTls,
    binding: &str,
    voice_token: &str,
    packet_priority: bool,
) -> Option<(QuinnTarget, Zeroizing<Vec<u8>>)> {
    let target = convert::quinn_target(quic_url, tls, packet_priority).ok()?;
    let setup = convert::early_client_setup(binding, voice_token).ok()?;
    Some((target, setup))
}

fn switch_track(track: &MoveTrackSwitch) -> Option<MoveSwitchTrack> {
    Some(MoveSwitchTrack {
        ssrc: track.ssrc,
        first_seq: u16::try_from(track.first_seq).ok()?,
        mode: if track.keyframe {
            MoveSwitchMode::Keyframe
        } else {
            MoveSwitchMode::Continuous
        },
    })
}

impl Pump {
    pub fn take_move_dial(&mut self) -> Option<MoveDial> {
        self.move_dial.take()
    }

    pub(super) fn refuse_move(&mut self, move_id: String, error: impl Into<String>) {
        self.post(PumpEvent::MoveRefused {
            move_id,
            error: error.into(),
        });
    }

    pub(super) fn reset_moves(&mut self) {
        self.move_dial = None;
        self.standby = None;
        self.rescue_slot = None;
    }

    fn standby_dial(&self, slot: PathSlot) -> Option<MoveDial> {
        self.standby.as_ref().map(|standby| MoveDial {
            slot,
            target: standby.target.clone(),
            setup: standby.setup.clone(),
        })
    }

    pub(super) fn apply_move<S: MediaSession + ?Sized>(
        &mut self,
        command: PumpCommand,
        session: Option<&mut S>,
        now: Micros,
    ) {
        let Some(session) = session else {
            match command {
                PumpCommand::BeginMove { request } => {
                    self.refuse_move(request.move_id, NOT_CONNECTED);
                }
                PumpCommand::BindMove { move_id, .. }
                | PumpCommand::SwitchMoveSignalling { move_id, .. }
                | PumpCommand::SwitchMoveTracks { move_id, .. }
                | PumpCommand::CancelMove { move_id } => self.refuse_move(move_id, NOT_CONNECTED),
                PumpCommand::SetStandby { .. } => self.standby = None,
                other => unreachable!("{} is not a move command", other.kind()),
            }
            return;
        };
        match command {
            PumpCommand::BeginMove { request } => self.begin_move(&request, session, now),
            PumpCommand::BindMove {
                move_id,
                bound,
                leaf_index,
                epoch,
                transition_id,
            } => {
                let Ok(transition_id) = u16::try_from(transition_id) else {
                    self.refuse_move(move_id, MOVE_INPUT_INVALID);
                    return;
                };
                let ready = ReadyMove {
                    bound,
                    leaf_index,
                    epoch: epoch.0,
                    transition_id,
                };
                let outcome = session.bind_move(&move_id, ready, now);
                self.move_outcome(move_id, outcome);
            }
            PumpCommand::SwitchMoveSignalling { move_id, last_seq } => {
                let Ok(last_seq) = u16::try_from(last_seq) else {
                    self.refuse_move(move_id, MOVE_INPUT_INVALID);
                    return;
                };
                let switch = MoveSwitch::Signalling {
                    move_id: move_id.clone(),
                    last_seq,
                };
                let outcome = session.switch_move(&switch, now);
                self.move_outcome(move_id, outcome);
            }
            PumpCommand::SwitchMoveTracks { move_id, tracks } => {
                let Some(tracks) = tracks.iter().map(switch_track).collect::<Option<Vec<_>>>()
                else {
                    self.refuse_move(move_id, MOVE_INPUT_INVALID);
                    return;
                };
                let switch = MoveSwitch::Tracks {
                    move_id: move_id.clone(),
                    tracks,
                };
                let outcome = session.switch_move(&switch, now);
                self.move_outcome(move_id, outcome);
            }
            PumpCommand::CancelMove { move_id } => {
                let outcome = session.cancel_move(&move_id, now);
                self.move_outcome(move_id, outcome);
            }
            PumpCommand::SetStandby { standby } => self.set_standby(standby.as_ref(), session),
            other => unreachable!("{} is not a move command", other.kind()),
        }
    }

    fn move_outcome<E: std::fmt::Display>(&mut self, move_id: String, outcome: Result<(), E>) {
        if let Err(error) = outcome {
            self.refuse_move(move_id, error.to_string());
        }
    }

    fn begin_move<S: MediaSession + ?Sized>(
        &mut self,
        request: &MoveRequest,
        session: &mut S,
        now: Micros,
    ) {
        if !request.native_desktop {
            self.refuse_move(request.move_id.clone(), MOVE_TARGET_NOT_NATIVE);
            return;
        }
        let offer = match MoveOffer::new(
            request.move_id.clone(),
            Duration::from_millis(u64::from(request.deadline_ms)),
        ) {
            Ok(offer) => offer,
            Err(error) => {
                self.refuse_move(request.move_id.clone(), error.to_string());
                return;
            }
        };
        let Some((target, setup)) = dial_parts(
            &request.quic_url,
            &request.quic_tls_authentication,
            &request.binding,
            &request.voice_token,
            self.packet_priority,
        ) else {
            self.refuse_move(request.move_id.clone(), MOVE_INPUT_INVALID);
            return;
        };
        match session.begin_move(offer, now) {
            Ok(slot) => {
                self.move_dial = Some(MoveDial {
                    slot,
                    target,
                    setup,
                });
            }
            Err(error) => self.refuse_move(request.move_id.clone(), error.to_string()),
        }
    }

    fn set_standby<S: MediaSession + ?Sized>(
        &mut self,
        standby: Option<&StandbyRequest>,
        session: &mut S,
    ) {
        let packet_priority = self.packet_priority;
        let dial =
            standby.map(
                |request| match (&request.quic_url, &request.quic_tls_authentication) {
                    (None, None) => Ok(None),
                    (Some(quic_url), Some(tls)) => dial_parts(
                        quic_url,
                        tls,
                        &request.binding,
                        &request.voice_token,
                        packet_priority,
                    )
                    .map(|(target, setup)| Some(Standby { target, setup }))
                    .ok_or(()),
                    _ => Err(()),
                },
            );
        let held = match dial {
            None => false,
            Some(Ok(dial)) => {
                self.standby = dial;
                true
            }
            Some(Err(())) => {
                self.warn(WarningOperation::CoreInput);
                false
            }
        };
        if !held {
            self.standby = None;
        }
        session.set_standby(held);
        if let Some(slot) = self.rescue_slot {
            self.move_dial = self.standby_dial(slot);
        }
    }

    pub(super) fn on_move_event(&mut self, event: MoveEvent) {
        let event = match event {
            MoveEvent::Status(status) => PumpEvent::MoveStatus {
                move_id: status.move_id,
                state: status.state.wire_value().to_owned(),
                reason: status.reason.map(|reason| reason.wire_value().to_owned()),
                rtt_ms: status.rtt_ms,
                gap_audio_ms: status.gap_audio_ms,
                gap_video_ms: status.gap_video_ms,
                overlap_ms: status.overlap_ms,
            },
            MoveEvent::RequestTracks { move_id, ssrcs } => {
                PumpEvent::MoveRequestTracks { move_id, ssrcs }
            }
            MoveEvent::SourceSwitched { ssrc } => PumpEvent::MoveSourceSwitched { ssrc },
            MoveEvent::PayloadMismatch { ssrc, video } => {
                PumpEvent::MovePayloadMismatch { ssrc, video }
            }
            MoveEvent::UplinkSwitched { track } => PumpEvent::MoveUplinkSwitched {
                track: convert::wire_video_track(track),
            },
            MoveEvent::Completed { move_id, .. } => {
                self.move_dial = None;
                PumpEvent::MoveCompleted { move_id }
            }
            MoveEvent::Aborted {
                slot,
                move_id,
                reason,
                ..
            } => {
                if self
                    .move_dial
                    .as_ref()
                    .is_some_and(|dial| dial.slot == slot)
                {
                    self.move_dial = None;
                }
                PumpEvent::MoveAborted {
                    move_id,
                    reason: reason.wire_value().to_owned(),
                }
            }
            MoveEvent::Detached { slot } => {
                self.rescue_slot = Some(slot);
                self.move_dial = self.standby_dial(slot);
                PumpEvent::MoveDetached
            }
            MoveEvent::Reattached => {
                if let Some(slot) = self.rescue_slot.take()
                    && self
                        .move_dial
                        .as_ref()
                        .is_some_and(|dial| dial.slot == slot)
                {
                    self.move_dial = None;
                }
                PumpEvent::MoveReattached
            }
            _ => return,
        };
        self.post(event);
    }
}
