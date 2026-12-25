// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use fluxer_voice_protocol::qos::{
    MediaReceiveBudget, MediaSinkState, MediaSinkStateEntry, MediaSinkStateKind,
    VOICE_MEDIA_SINK_STATE_ENTRIES_MAX, receive_budget_negotiated,
};
use fluxer_voice_protocol::signalling::{VoiceMediaSource, VoiceOpcode};

use crate::channel::api::RosterKey;
use crate::channel::room::{MEDIA_MUTATION_DEADLINE, Room};
use crate::qos::events::Reason;
use crate::sfu::api::Request;
use crate::sfu::control::proto::SinkStateWire;
use crate::sfu::session::TrackSource;

#[derive(Debug, Default)]
pub struct RoomReceive {
    budgets: BTreeMap<RosterKey, (u64, MediaReceiveBudget)>,
    sink_revisions: BTreeMap<RosterKey, u64>,
    camera_order: BTreeMap<RosterKey, u64>,
    camera_sequence: u64,
    camera_paused: BTreeMap<RosterKey, u64>,
}

impl RoomReceive {
    pub fn camera_paused(&self, key: &RosterKey, generation: u64) -> bool {
        self.camera_paused.get(key) == Some(&generation)
    }
}

fn video_source(source: TrackSource) -> Option<VoiceMediaSource> {
    match source {
        TrackSource::Camera => Some(VoiceMediaSource::Camera),
        TrackSource::ScreenVideo => Some(VoiceMediaSource::Screen),
        TrackSource::Mic | TrackSource::ScreenAudio | TrackSource::Rtx => None,
    }
}

impl Room {
    pub(super) async fn receive_report(
        &mut self,
        key: &RosterKey,
        budget: Option<MediaReceiveBudget>,
    ) {
        if !receive_budget_negotiated(self.qos_negotiation(key)) {
            return;
        }
        let Some(budget) = budget else {
            return;
        };
        let Some(generation) = self.roster.get(key).map(|peer| peer.entry.generation) else {
            return;
        };
        if self.receive.budgets.get(key) == Some(&(generation, budget)) {
            return;
        }
        let request = Request::SetSessionReceiveBudget {
            channel_id: self.channel_id,
            user_id: key.user_id,
            session_id: key.connection_id.clone(),
            generation,
            budget: Some(budget),
            sink_state: true,
        };
        match self.media(request, MEDIA_MUTATION_DEADLINE).await {
            Ok(()) => {
                self.receive
                    .budgets
                    .insert(key.clone(), (generation, budget));
            }
            Err(code) => tracing::warn!(
                event = "voice_receive_budget_refused",
                room = self.id.0.as_str(),
                code = code.as_str(),
                "voice media plane refused a receive budget"
            ),
        }
    }

    pub(super) fn media_sink_state(
        &mut self,
        key: &RosterKey,
        generation: u64,
        sinks: &[SinkStateWire],
    ) {
        if !self
            .roster
            .get(key)
            .is_some_and(|peer| peer.entry.generation == generation)
        {
            return;
        }
        if !VoiceOpcode::MediaSinkState.allowed_for(self.qos_negotiation(key)) {
            return;
        }
        let mut seen = BTreeSet::new();
        let mut entries = Vec::with_capacity(sinks.len());
        for sink in sinks {
            if entries.len() >= VOICE_MEDIA_SINK_STATE_ENTRIES_MAX {
                break;
            }
            let Some(source) = video_source(sink.source) else {
                continue;
            };
            let publisher = RosterKey {
                user_id: sink.publisher.user_id,
                connection_id: sink.publisher.session_id.clone(),
            };
            let Some(ssrc) = self.wanted_ssrc(key, &publisher, source) else {
                continue;
            };
            if !seen.insert(ssrc) {
                continue;
            }
            let (state, rid) = if sink.forwarded {
                (
                    MediaSinkStateKind::Forwarded,
                    sink.rid.clone().filter(|rid| !rid.is_empty()),
                )
            } else {
                (MediaSinkStateKind::Paused, None)
            };
            entries.push(MediaSinkStateEntry { ssrc, state, rid });
        }
        let revision = self
            .receive
            .sink_revisions
            .entry(key.clone())
            .and_modify(|revision| *revision += 1)
            .or_insert(1);
        let state = MediaSinkState {
            revision: *revision,
            sinks: entries,
        };
        if state.validate().is_err() {
            tracing::error!(
                event = "voice_media_sink_state_invalid",
                room = self.id.0.as_str(),
                "voice media sink state the protocol refuses"
            );
            return;
        }
        self.deliver_to(key, VoiceOpcode::MediaSinkState, state.to_value());
    }

    pub(super) async fn settle_receive(&mut self) {
        let roster = &self.roster;
        self.receive.budgets.retain(|key, (generation, _)| {
            roster
                .get(key)
                .is_some_and(|peer| peer.entry.generation == *generation)
        });
        self.receive
            .sink_revisions
            .retain(|key, _| roster.get(key).is_some());
        self.settle_camera_publishers().await;
    }

    async fn settle_camera_publishers(&mut self) {
        let max = self.deps.limits.camera_publishers_max;
        if max.is_none() && self.receive.camera_paused.is_empty() {
            return;
        }
        let live: BTreeSet<RosterKey> = self
            .roster
            .after(None)
            .filter(|(_, peer)| {
                peer.entry.grant.permissions().publish_camera
                    && peer
                        .published
                        .camera
                        .as_ref()
                        .is_some_and(|state| !state.streams.is_empty())
            })
            .map(|(key, _)| key.clone())
            .collect();
        self.receive
            .camera_order
            .retain(|key, _| live.contains(key));
        for key in &live {
            if !self.receive.camera_order.contains_key(key) {
                self.receive.camera_sequence += 1;
                self.receive
                    .camera_order
                    .insert(key.clone(), self.receive.camera_sequence);
            }
        }
        let mut ordered: Vec<(u64, RosterKey)> = self
            .receive
            .camera_order
            .iter()
            .map(|(key, sequence)| (*sequence, key.clone()))
            .collect();
        ordered.sort();
        let keep = max.map_or(usize::MAX, |max| {
            usize::try_from(max).expect("a camera publisher bound fits usize")
        });
        let paused: BTreeSet<RosterKey> =
            ordered.into_iter().skip(keep).map(|(_, key)| key).collect();
        let roster = &self.roster;
        let mut changes: Vec<(RosterKey, u64, bool)> = paused
            .iter()
            .filter_map(|key| {
                let generation = roster.get(key)?.entry.generation;
                (self.receive.camera_paused.get(key) != Some(&generation))
                    .then(|| (key.clone(), generation, true))
            })
            .collect();
        self.receive
            .camera_paused
            .retain(|key, _| roster.get(key).is_some());
        changes.extend(
            self.receive
                .camera_paused
                .keys()
                .filter(|key| !paused.contains(*key))
                .filter_map(|key| {
                    let generation = roster.get(key)?.entry.generation;
                    Some((key.clone(), generation, false))
                }),
        );
        for (key, generation, pause) in changes {
            self.send_camera_pause(&key, generation, pause).await;
        }
    }

    async fn send_camera_pause(&mut self, key: &RosterKey, generation: u64, paused: bool) {
        let request = Request::SetCameraPaused {
            channel_id: self.channel_id,
            user_id: key.user_id,
            session_id: key.connection_id.clone(),
            generation,
            paused,
        };
        if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
            tracing::warn!(
                event = "voice_camera_pause_refused",
                room = self.id.0.as_str(),
                code = code.as_str(),
                paused,
                "voice media plane refused a camera publisher pause"
            );
            return;
        }
        let reason = if paused {
            self.receive.camera_paused.insert(key.clone(), generation);
            Reason::Channel
        } else {
            self.receive.camera_paused.remove(key);
            Reason::Restored
        };
        self.qos_send_limits(key, reason, 0);
    }
}
