// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::signalling::VoiceCloseCode;

use crate::channel::fanout::RoomFanout;
use crate::channel::peer::{participant, stop_reason};
use crate::channel::room::{MEDIA_MUTATION_DEADLINE, Room, StopCause};
use crate::control::events::{LeaveReason, NodeEvent};
use crate::sfu::api::Request;
use crate::signalling::api::SessionMessage;
use crate::signalling::resume::ReplayAccounting;
use crate::signalling::session::{SERVER_CRASHED, reason};

pub const CALL_TERMINATED: &str = "call_terminated";

impl Room {
    pub(super) fn terminate_call(&mut self) {
        self.stop_all(
            StopCause::Terminated,
            VoiceCloseCode::DisconnectedAll.value(),
            CALL_TERMINATED,
        );
    }

    pub(super) fn shut_down(&mut self) {
        self.stop_all(StopCause::Drained, SERVER_CRASHED, reason::SERVER_DRAINING);
    }

    pub(super) fn stop_all(&mut self, cause: StopCause, code: u16, reason: &str) {
        self.refuse_waiting();
        if let Some(pending) = self.pending.take() {
            let _ = pending.session.try_deliver(SessionMessage::Close {
                code,
                reason: reason.to_owned(),
            });
        }
        for (_, mut arriving) in std::mem::take(&mut self.arriving) {
            Self::close_peer(&mut arriving.peer, code, reason);
        }
        self.stop_moves();
        let stop = stop_reason(cause);
        for mut peer in self.roster.drain() {
            Self::close_peer(&mut peer, code, reason);
            let leave = peer.leaving.unwrap_or(stop);
            if peer.removal_retry.is_none() && (peer.joined || leave == LeaveReason::Removed) {
                self.emit_left(participant(&peer.entry.key, &peer.control), leave);
            }
        }
        self.replay_bytes = ReplayAccounting::new(self.deps.metrics.clone());
        self.timers.clear();
        self.direct.reset();
        self.fanout = RoomFanout::default();
        self.fanout_active = None;
        self.dave.close();
        self.reservations.clear();
        self.sink.clear();
        self.codec_window.clear();
        self.codec_recompute = None;
        self.stopping = Some(cause);
    }

    pub async fn finish(&mut self) {
        let cause = *self.stopping.get_or_insert(StopCause::Retired);
        self.flush_gate_all();
        if !self.roster.is_empty()
            || self.pending.is_some()
            || !self.arriving.is_empty()
            || !self.moves.is_empty()
        {
            self.stop_all(cause, VoiceCloseCode::VoiceServerCrashed.value(), "");
        }
        if self.media_requested {
            let channel_id = self.channel_id;
            if let Err(code) = self
                .media(
                    Request::DestroyChannel { channel_id },
                    MEDIA_MUTATION_DEADLINE,
                )
                .await
            {
                tracing::warn!(
                    event = "voice_channel_media_close_refused",
                    room = self.id.0.as_str(),
                    code = code.as_str(),
                    "voice channel media close refused"
                );
            }
            self.media_open = false;
            self.media_mesh = false;
            self.media_requested = false;
        }
        if self.attached_once {
            self.emit(NodeEvent::RoomFinished {
                room: self.id.clone(),
            });
        }
    }
}
