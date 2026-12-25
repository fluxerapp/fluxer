// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, VecDeque};
use std::sync::Arc;

use fluxer_voice_protocol::signalling::VoiceOpcode;
use serde_json::Value;

use crate::channel::api::RosterKey;
use crate::channel::media::rebuild_frames;
use crate::channel::room::Room;
use crate::channel::roster::Peer;
use crate::signalling::fanout::{
    self, Broadcast, Collapse, Connection, Continuation, Delivery, Dispatch, EXAMINATION_BATCH_MAX,
    Effect, FanoutClass, FanoutQueue, FanoutTask, FrameKey, Outcome, Phase, RebuildCursor,
    RebuildStep, Scope, Selection,
};
use crate::signalling::resume::{ServerFrame, frame_wire_bytes};

pub(super) type Recipient = Arc<RosterKey>;

pub(super) type RoomFanout = FanoutQueue<FrameKey, FanoutTask<FanoutRebuild, Recipient>>;

#[derive(Debug)]
pub(super) struct Backlogged {
    frame: ServerFrame,
    excluded: Option<Recipient>,
    recipients: Arc<[Recipient]>,
}

pub(super) fn fanout_key(key: &RosterKey) -> String {
    Connection {
        user_id: key.user_id.to_string(),
        session_id: key.connection_id.clone(),
    }
    .session_key()
}

#[derive(Debug, Default, PartialEq, Eq)]
pub(super) struct PublisherFrames {
    pub(super) speaking: Vec<ServerFrame>,
    pub(super) video: Vec<ServerFrame>,
}

#[derive(Debug)]
struct RebuildPublisher {
    key: Recipient,
    frames: PublisherFrames,
}

#[derive(Debug)]
pub struct FanoutRebuild {
    cursor: RebuildCursor<RebuildPublisher>,
    recipients: Arc<[Recipient]>,
    pending: VecDeque<Broadcast<Recipient>>,
}

impl FanoutRebuild {
    fn new(scope: Scope, roster: BTreeMap<String, RebuildPublisher>) -> Self {
        let recipients = roster
            .values()
            .map(|publisher| Arc::clone(&publisher.key))
            .collect();
        Self::reaching(scope, roster, recipients)
    }

    fn reaching(
        scope: Scope,
        roster: BTreeMap<String, RebuildPublisher>,
        recipients: Arc<[Recipient]>,
    ) -> Self {
        Self {
            cursor: RebuildCursor::new(Selection::from_scope(scope), roster),
            recipients,
            pending: VecDeque::new(),
        }
    }

    pub(super) fn advance(&mut self, mut budget: usize) -> Continuation<Recipient> {
        let mut deliveries = Vec::new();
        loop {
            if budget == 0 {
                return Continuation::More(deliveries);
            }
            if let Some(broadcast) = self.pending.front_mut() {
                match broadcast.advance(budget) {
                    Continuation::More(delivered) => {
                        deliveries.extend(delivered);
                        return Continuation::More(deliveries);
                    }
                    Continuation::Complete {
                        budget: remaining,
                        deliveries: delivered,
                    } => {
                        deliveries.extend(delivered);
                        budget = remaining;
                        self.pending.pop_front();
                    }
                }
                continue;
            }
            let (publisher, frames) = match self.cursor.next_publisher() {
                RebuildStep::Complete => return Continuation::Complete { budget, deliveries },
                RebuildStep::Phase => continue,
                RebuildStep::Absent => {
                    budget -= 1;
                    continue;
                }
                RebuildStep::Publisher {
                    phase, publisher, ..
                } => (
                    Arc::clone(&publisher.key),
                    match phase {
                        Phase::Speaking => publisher.frames.speaking.clone(),
                        Phase::Video => publisher.frames.video.clone(),
                    },
                ),
            };
            for frame in frames {
                self.pending.push_back(Broadcast::frame(
                    Arc::clone(&self.recipients),
                    Some(Arc::clone(&publisher)),
                    frame,
                ));
            }
        }
    }
}

impl Room {
    pub(super) fn fanout_idle(&self) -> bool {
        self.fanout_active.is_none()
    }

    pub(super) fn ordered_slots_available(&self, required: usize) -> bool {
        (required == 0 || self.fanout_backlog.is_empty())
            && self.fanout.ordered_slots_available(required)
    }

    pub(super) fn broadcast(&mut self, except: Option<&RosterKey>, op: VoiceOpcode, d: Value) {
        if op != VoiceOpcode::ClientDisconnect && except.is_some_and(|key| self.stage_unseen(key)) {
            return;
        }
        let backlogged = Backlogged {
            frame: ServerFrame::text(op, d),
            excluded: except.map(|key| Arc::new(key.clone())),
            recipients: self.roster.fanout_recipients(),
        };
        if self.fanout_backlog.is_empty() && self.admits_broadcast(&backlogged.frame) {
            self.admit_broadcast(backlogged);
        } else {
            self.fanout_backlog.push_back(backlogged);
        }
    }

    fn admits_broadcast(&self, frame: &ServerFrame) -> bool {
        !matches!(fanout::fanout_class(frame), Some(FanoutClass::Ordered))
            || self.fanout.ordered_slots_available(1)
    }

    fn drain_backlog(&mut self) {
        while self
            .fanout_backlog
            .front()
            .is_some_and(|backlogged| self.admits_broadcast(&backlogged.frame))
        {
            let backlogged = self
                .fanout_backlog
                .pop_front()
                .expect("the backlog front was present a moment ago");
            self.admit_broadcast(backlogged);
        }
    }

    fn admit_broadcast(&mut self, backlogged: Backlogged) {
        let Backlogged {
            frame,
            excluded,
            recipients,
        } = backlogged;
        let class = fanout::fanout_class(&frame).expect("room broadcasts name their connection");
        let outcome = match class {
            FanoutClass::Ordered => {
                fanout::admit_ordered(&mut self.fanout, frame, excluded, recipients)
            }
            FanoutClass::Replaceable { key, selection } => match frame_wire_bytes(&frame) {
                Ok(wire_bytes) => fanout::admit_replaceable(
                    &mut self.fanout,
                    (key, selection),
                    wire_bytes,
                    frame,
                    excluded,
                    recipients,
                ),
                Err(reason) => fanout::admit_encoding_failure(
                    &mut self.fanout,
                    reason,
                    frame,
                    excluded,
                    recipients,
                ),
            },
        };
        match outcome {
            Outcome::Backpressured => {
                panic!("an ordered broadcast is admitted only into a free fanout slot")
            }
            Outcome::Admitted(None) => {}
            Outcome::Admitted(Some(Effect::Schedule(id))) => self.fanout_active = Some(id),
            Outcome::Admitted(Some(Effect::Collapsed(collapse))) => self.log_collapse(collapse),
        }
    }

    fn log_collapse(&self, collapse: Collapse) {
        tracing::warn!(
            event = "voice_fanout_replaceable_queue_collapsed",
            room = self.id.0.as_str(),
            reason = ?collapse.reason,
            incoming_frame_wire_bytes = collapse.incoming_wire_bytes,
            queued_item_count = collapse.queued.item_count,
            queued_wire_bytes = collapse.queued.wire_bytes,
            "voice replaceable fanout queue collapsed to canonical rebuild"
        );
    }

    pub fn run_fanout(&mut self) {
        let Some(id) = self.fanout_active else {
            return;
        };
        let continuation = match self
            .fanout
            .running_task_mut(id)
            .expect("the active fanout task is running")
        {
            FanoutTask::Broadcast(broadcast) => broadcast.advance(EXAMINATION_BATCH_MAX),
            FanoutTask::Rebuild(rebuild) => rebuild.advance(EXAMINATION_BATCH_MAX),
        };
        let (complete, deliveries) = match continuation {
            Continuation::More(deliveries) => (false, deliveries),
            Continuation::Complete { deliveries, .. } => (true, deliveries),
        };
        for delivery in deliveries {
            match delivery {
                Delivery::Frame { key, frame } => {
                    self.deliver(&key, ServerFrame::clone(&frame));
                }
                Delivery::EncodingFailed { key, .. } => self.encoding_failed(&key),
            }
        }
        if complete && self.fanout_active == Some(id) {
            let dispatch = self.fanout.task_completed();
            self.start_next(dispatch);
            self.drain_backlog();
            self.stage_flush_announcements();
        }
    }

    fn start_next(&mut self, dispatch: Dispatch) {
        self.fanout_active = match dispatch {
            Dispatch::Idle => None,
            Dispatch::Run(id) => Some(id),
            Dispatch::Rebuild(id, scope) => {
                let rebuild = self.rebuild(scope);
                self.fanout
                    .rebuild_started(id, FanoutTask::Rebuild(rebuild));
                Some(id)
            }
        };
    }

    pub(super) fn rebuild(&self, scope: Scope) -> FanoutRebuild {
        let publisher = |(key, peer): (&RosterKey, &Peer)| {
            (
                fanout_key(key),
                RebuildPublisher {
                    key: Arc::new(key.clone()),
                    frames: rebuild_frames(key, peer),
                },
            )
        };
        if !self.mode().is_stage() {
            return FanoutRebuild::new(scope, self.roster.after(None).map(publisher).collect());
        }
        let remote = |(key, frames): (&RosterKey, Vec<(VoiceOpcode, Value)>)| {
            let (speaking, video) = frames
                .into_iter()
                .map(|(op, d)| (op, ServerFrame::text(op, d)))
                .partition::<Vec<_>, _>(|(op, _)| *op == VoiceOpcode::Speaking);
            (
                fanout_key(key),
                RebuildPublisher {
                    key: Arc::new(key.clone()),
                    frames: PublisherFrames {
                        speaking: speaking.into_iter().map(|(_, frame)| frame).collect(),
                        video: video.into_iter().map(|(_, frame)| frame).collect(),
                    },
                },
            )
        };
        let speakers = self
            .roster
            .stage_speakers()
            .filter(|key| !self.stage_unseen(key))
            .filter_map(|key| self.roster.get(key).map(|peer| (key, peer)))
            .map(publisher)
            .chain(self.stage_remote_publishers().map(remote))
            .collect();
        let recipients: BTreeMap<String, Recipient> = self
            .roster
            .after(None)
            .map(|(key, _)| (fanout_key(key), Arc::new(key.clone())))
            .collect();
        FanoutRebuild::reaching(scope, speakers, recipients.into_values().collect())
    }
}
