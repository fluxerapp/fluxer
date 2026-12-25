// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cmp::Reverse;

use fluxer_voice_protocol::qos::{
    CpuPressure, MediaReceiveBudget, VOICE_MEDIA_RECEIVE_BUDGET_PIXELS_PER_VIDEO_MIN,
};

use super::*;
use crate::sfu::control::proto::{SessionRef, SinkStateWire};
use crate::sfu::pixel_count::PixelCount;
use crate::sfu::receive_admission::ReceiveAdmission;

pub(super) const RECEIVE_UNSIZED_TILE_PIXELS: u64 = 640 * 360;
pub(super) const RECEIVE_LAYER_FRAMERATE_DEFAULT: u64 = 30;
const FOCUS_QUALITY: u8 = 100;
const CRITICAL_CAMERA_FPS: u16 = 15;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum ReceiveTier {
    Focus,
    Screen,
    Speaker,
    Rest,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct ReceiveRank {
    tier: ReceiveTier,
    speaking: Reverse<u64>,
    pixel_band: Reverse<u32>,
    incumbent: Reverse<Incumbency>,
    pixels: Reverse<u64>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct ReceiveStep {
    quality: u8,
    pixel_rate: u64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct SinkStateReport {
    publisher: SessionKey,
    source: TrackSource,
    forwarded: bool,
    rid: Option<Arc<str>>,
}

#[derive(Default)]
pub(super) struct ChannelReceive {
    budgets: HashMap<SessionKey, MediaReceiveBudget>,
    sink_state: HashMap<SessionKey, Option<Vec<SinkStateReport>>>,
    dirty: BTreeSet<SessionKey>,
    speaking: HashMap<SessionKey, u64>,
    speaking_sequence: u64,
    wanted_pixels: HashMap<(SessionKey, SessionKey, TrackSource), PixelCount>,
    layer_caps: HashMap<(SessionKey, SessionKey, TrackSource), u8>,
    camera_paused: HashSet<SessionKey>,
    camera_fps_limited: HashSet<SessionKey>,
}

pub(super) fn receive_live_videos(budget: MediaReceiveBudget) -> usize {
    usize::try_from(budget.max_live_videos)
        .expect("a live video budget fits usize")
        .min(ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX)
}

fn step_pixel_rate(wanted: u64, quality: u8, reference: u8, framerate: u32) -> u64 {
    let reference = u64::from(reference.max(1));
    let quality = u64::from(quality).min(reference);
    let framerate = match u64::from(framerate) {
        0 => RECEIVE_LAYER_FRAMERATE_DEFAULT,
        framerate => framerate,
    };
    (wanted.saturating_mul(quality * quality) / (reference * reference)).saturating_mul(framerate)
}

fn sent_framerate(session: &Session, layer: &VideoLayer, now: Instant) -> u32 {
    let sent = session
        .qos
        .layer(layer.ssrc)
        .map_or(0, |ingress| ingress.frames.settled_framerate(now));
    match (sent, layer.max_framerate) {
        (0, declared) => declared,
        (sent, 0) => sent,
        (sent, declared) => sent.min(declared),
    }
}

fn pixel_band(pixels: u64) -> u32 {
    u64::BITS - pixels.leading_zeros()
}

impl Channel {
    pub fn set_session_receive_budget(
        &mut self,
        subscriber: &SessionKey,
        budget: Option<MediaReceiveBudget>,
        sink_state: bool,
    ) -> bool {
        if self.sessions.get(subscriber).is_none() {
            return false;
        }
        let changed = match budget {
            Some(budget) => self.receive.budgets.insert(subscriber.clone(), budget) != Some(budget),
            None => self.receive.budgets.remove(subscriber).is_some(),
        };
        if sink_state {
            if !self.receive.sink_state.contains_key(subscriber) {
                self.receive.sink_state.insert(subscriber.clone(), None);
                self.receive.dirty.insert(subscriber.clone());
            }
        } else {
            self.receive.sink_state.remove(subscriber);
            self.receive.dirty.remove(subscriber);
        }
        if changed {
            self.mark_video_admission_structure_changed();
        }
        self.refresh_sink_state(subscriber);
        true
    }

    pub fn set_camera_paused(&mut self, publisher: &SessionKey, paused: bool) -> bool {
        if self.sessions.get(publisher).is_none() {
            return false;
        }
        let changed = if paused {
            self.receive.camera_paused.insert(publisher.clone())
        } else {
            self.receive.camera_paused.remove(publisher)
        };
        if changed {
            self.mark_video_admission_structure_changed();
        }
        true
    }

    pub(super) fn camera_paused(&self, publisher: &SessionKey) -> bool {
        self.receive.camera_paused.contains(publisher)
    }

    pub(super) fn receive_budget(&self, subscriber: &SessionKey) -> Option<MediaReceiveBudget> {
        self.receive.budgets.get(subscriber).copied()
    }

    pub(super) fn receive_camera_fps(
        &self,
        subscriber: &SessionKey,
        requested: Option<u16>,
    ) -> Option<u16> {
        if self.receive.camera_fps_limited.contains(subscriber) {
            Some(
                requested
                    .unwrap_or(CRITICAL_CAMERA_FPS)
                    .min(CRITICAL_CAMERA_FPS),
            )
        } else {
            requested
        }
    }

    pub(super) fn receive_layer_cap(
        &self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> u8 {
        if self.receive.layer_caps.is_empty() {
            return u8::MAX;
        }
        self.receive
            .layer_caps
            .get(&(subscriber.clone(), publisher.clone(), source))
            .copied()
            .unwrap_or(u8::MAX)
    }

    pub(super) fn record_speaking_edge(&mut self, publisher: &SessionKey, active: bool) {
        if !active {
            return;
        }
        self.receive.speaking_sequence = self
            .receive
            .speaking_sequence
            .checked_add(1)
            .expect("speaking edge sequence exhausted");
        self.receive
            .speaking
            .insert(publisher.clone(), self.receive.speaking_sequence);
    }

    pub(super) fn record_wanted_pixels(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
        pixels: PixelCount,
    ) {
        self.receive
            .wanted_pixels
            .insert((subscriber.clone(), publisher.clone(), source), pixels);
    }

    pub(super) fn clear_wanted_pixels(&mut self, publisher: &SessionKey, subscriber: &SessionKey) {
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            self.receive
                .wanted_pixels
                .remove(&(subscriber.clone(), publisher.clone(), source));
        }
    }

    pub(super) fn forget_receive_subscriber(&mut self, key: &SessionKey) {
        self.forget_layer_caps(key);
        self.receive.budgets.remove(key);
        self.receive.sink_state.remove(key);
        self.receive.dirty.remove(key);
        self.receive.camera_paused.remove(key);
        self.receive
            .wanted_pixels
            .retain(|(subscriber, _, _), _| subscriber != key);
    }

    pub(super) fn forget_receive_session(&mut self, key: &SessionKey) {
        self.receive.camera_fps_limited.remove(key);
        self.receive.budgets.remove(key);
        self.receive.sink_state.remove(key);
        self.receive.dirty.remove(key);
        self.receive.speaking.remove(key);
        self.receive.camera_paused.remove(key);
        self.receive
            .wanted_pixels
            .retain(|(subscriber, publisher, _), _| subscriber != key && publisher != key);
        self.receive
            .layer_caps
            .retain(|(subscriber, publisher, _), _| subscriber != key && publisher != key);
    }

    fn forget_layer_caps(&mut self, subscriber: &SessionKey) {
        self.receive.camera_fps_limited.remove(subscriber);
        if self.receive.layer_caps.is_empty() {
            return;
        }
        self.receive
            .layer_caps
            .retain(|(capped, _, _), _| capped != subscriber);
    }

    fn wanted_pixels_of(&self, subscriber: &SessionKey, demand: &VideoDemand) -> u64 {
        self.receive
            .wanted_pixels
            .get(&(subscriber.clone(), demand.publisher.clone(), demand.source))
            .map(|pixels| pixels.value().ceil() as u64)
            .filter(|pixels| *pixels > 0)
            .unwrap_or(RECEIVE_UNSIZED_TILE_PIXELS)
    }

    fn demand_focused(&self, subscriber: &SessionKey, demand: &VideoDemand) -> bool {
        self.current_sink_wants(&demand.publisher, subscriber)
            .and_then(|wants| {
                self.video
                    .layer_ceiling
                    .get(&wants.media_key(demand.source))
                    .copied()
            })
            .is_some_and(|quality| quality >= FOCUS_QUALITY)
    }

    fn receive_steps(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        now: Instant,
    ) -> Vec<ReceiveStep> {
        let wanted = self.wanted_pixels_of(subscriber, demand);
        let lowest = self.lowest_eligible_video_layer(subscriber, demand, now);
        let single = |framerate: u32| {
            vec![ReceiveStep {
                quality: u8::MAX,
                pixel_rate: step_pixel_rate(wanted, u8::MAX, u8::MAX, framerate),
            }]
        };
        let Some(lowest) = lowest else {
            return single(0);
        };
        let Some(session) = self.sessions.get(&demand.publisher) else {
            return single(lowest.max_framerate);
        };
        if !session.has_simulcast(demand.source)
            || self.video_view(session, subscriber, demand.source) == LayerView::Backup
        {
            return single(sent_framerate(session, lowest, now));
        }
        let wants = self.current_sink_wants(&demand.publisher, subscriber);
        let requested = if self.sinks.layers_pending.contains(&demand.publisher) {
            None
        } else {
            wants.and_then(|wants| {
                self.video
                    .layer_ceiling
                    .get(&wants.media_key(demand.source))
                    .copied()
            })
        };
        let layers = session.video_layers_for(demand.source);
        let top = layers
            .iter()
            .filter(|layer| layer.active)
            .map(|layer| layer.quality)
            .max()
            .unwrap_or(lowest.quality);
        let reference = requested.unwrap_or(u8::MAX).min(top);
        let ceiling = requested.unwrap_or(u8::MAX).min(self.shed_quality_ceiling(
            session,
            subscriber,
            demand.source,
        ));
        let mut candidates: Vec<&VideoLayer> = layers
            .iter()
            .filter(|layer| {
                layer.ssrc == lowest.ssrc
                    || (layer.active && layer.quality > lowest.quality && layer.quality <= ceiling)
            })
            .collect();
        candidates.sort_by_key(|layer| layer.quality);
        candidates.dedup_by_key(|layer| layer.quality);
        let mut steps: Vec<ReceiveStep> = candidates
            .into_iter()
            .map(|layer| ReceiveStep {
                quality: layer.quality,
                pixel_rate: step_pixel_rate(
                    wanted,
                    layer.quality,
                    reference,
                    sent_framerate(session, layer, now),
                ),
            })
            .collect();
        steps[0].pixel_rate = steps[0]
            .pixel_rate
            .min(VOICE_MEDIA_RECEIVE_BUDGET_PIXELS_PER_VIDEO_MIN);
        steps
    }

    fn receive_rank(&self, subscriber: &SessionKey, plan: &VideoAllocationPlan) -> ReceiveRank {
        let demand = &plan.demand;
        let speaking = self.receive.speaking.get(&demand.publisher).copied();
        let tier = if self.demand_focused(subscriber, demand) {
            ReceiveTier::Focus
        } else if demand.source == TrackSource::ScreenVideo {
            ReceiveTier::Screen
        } else if speaking.is_some() {
            ReceiveTier::Speaker
        } else {
            ReceiveTier::Rest
        };
        let pixels = self.wanted_pixels_of(subscriber, demand);
        let (speaking, pixel_band) = match tier {
            ReceiveTier::Speaker => (speaking.unwrap_or(0), 0),
            ReceiveTier::Focus | ReceiveTier::Screen | ReceiveTier::Rest => (0, pixel_band(pixels)),
        };
        ReceiveRank {
            tier,
            speaking: Reverse(speaking),
            pixel_band: Reverse(pixel_band),
            incumbent: Reverse(plan.incumbency()),
            pixels: Reverse(pixels),
        }
    }

    pub(super) fn apply_receive_budget(
        &mut self,
        subscriber: &SessionKey,
        plans: &mut Vec<VideoAllocationPlan>,
        now: Instant,
    ) {
        let was_fps_limited = self.receive.camera_fps_limited.contains(subscriber);
        self.forget_layer_caps(subscriber);
        let Some(budget) = self.receive_budget(subscriber) else {
            return;
        };
        let mut ranked: Vec<(ReceiveRank, VideoAllocationPlan)> = plans
            .drain(..)
            .map(|plan| (self.receive_rank(subscriber, &plan), plan))
            .collect();
        ranked.sort_by_key(|(rank, _)| *rank);
        let mut admission = ReceiveAdmission::new(
            receive_live_videos(budget),
            budget.max_decoded_pixels_per_second,
        );
        let mut admitted: Vec<(usize, Vec<ReceiveStep>)> = Vec::new();
        for (index, (_, plan)) in ranked.iter_mut().enumerate() {
            if plan.minimum_bps.is_none() {
                continue;
            }
            if !admission.is_cut() {
                let steps = self.receive_steps(subscriber, &plan.demand, now);
                if admission.offer(steps[0].pixel_rate) {
                    admitted.push((index, steps));
                    continue;
                }
            }
            plan.paused_for_budget = true;
        }
        if (budget.cpu_pressure == CpuPressure::Critical
            || (was_fps_limited && budget.cpu_pressure == CpuPressure::Serious))
            && admitted.len() > 1
            && admission.decoded() > budget.layer_pixels_per_second()
        {
            self.receive.camera_fps_limited.insert(subscriber.clone());
        }
        let mut spare = budget
            .layer_pixels_per_second()
            .saturating_sub(admission.decoded());
        for (index, steps) in admitted {
            let lowest = steps[0].pixel_rate;
            let chosen = steps
                .iter()
                .rposition(|step| step.pixel_rate.saturating_sub(lowest) <= spare)
                .expect("the lowest step always fits");
            spare -= steps[chosen].pixel_rate.saturating_sub(lowest);
            if chosen + 1 == steps.len() {
                continue;
            }
            let demand = &ranked[index].1.demand;
            self.receive.layer_caps.insert(
                (subscriber.clone(), demand.publisher.clone(), demand.source),
                steps[chosen].quality,
            );
        }
        plans.extend(ranked.into_iter().map(|(_, plan)| plan));
    }

    pub(super) fn refresh_sink_state(&mut self, subscriber: &SessionKey) {
        let Some(previous) = self.receive.sink_state.get(subscriber) else {
            return;
        };
        let report = self.sink_state_report(subscriber);
        if previous.as_ref() == Some(&report) {
            return;
        }
        self.receive
            .sink_state
            .insert(subscriber.clone(), Some(report));
        self.receive.dirty.insert(subscriber.clone());
    }

    fn sink_state_report(&self, subscriber: &SessionKey) -> Vec<SinkStateReport> {
        let mut report = Vec::new();
        let Some(publishers) = self.sinks.publishers_by_subscriber.get(subscriber) else {
            return report;
        };
        for publisher in publishers {
            if publisher == subscriber {
                continue;
            }
            let Some(wants) = self.current_sink_wants(publisher, subscriber) else {
                continue;
            };
            for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
                if !wants.wants(source) || !self.video_source_publishing(publisher, source) {
                    continue;
                }
                let admitted = self.video_allocation(subscriber, publisher, source);
                let rid = admitted.and_then(|admission| {
                    admission
                        .required_rid
                        .clone()
                        .or_else(|| self.sink_state_rid(subscriber, publisher, source))
                });
                report.push(SinkStateReport {
                    publisher: publisher.clone(),
                    source,
                    forwarded: admitted.is_some(),
                    rid,
                });
            }
        }
        report
    }

    fn video_source_publishing(&self, publisher: &SessionKey, source: TrackSource) -> bool {
        let Some(session) = self.sessions.get(publisher) else {
            return false;
        };
        if !session.can_publish(source) {
            return false;
        }
        let layers = session.video_layers_for(source);
        if layers.is_empty() {
            return session.egress_ssrc_for(source).is_some();
        }
        layers.iter().any(|layer| layer.active)
    }

    fn sink_state_rid(
        &self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Option<Arc<str>> {
        let session = self.sessions.get(publisher)?;
        if !session.has_simulcast(source) {
            return None;
        }
        let media_key = self
            .current_sink_wants(publisher, subscriber)?
            .media_key(source);
        forwarding_rid_for(ForwardingRidQuery {
            layer_switch: &self.video.layer_switch,
            publisher: session,
            media_key,
            layers_pending: self.sinks.layers_pending.contains(publisher),
            source,
            view: self.video_view(session, subscriber, source),
        })
    }

    pub(super) fn resend_sink_state(&mut self, subscriber: &SessionKey) {
        if self.receive.sink_state.contains_key(subscriber) {
            self.receive.dirty.insert(subscriber.clone());
        }
    }

    pub(super) fn take_sink_states(&mut self) -> Vec<(SessionKey, u64, Vec<SinkStateWire>)> {
        let dirty = std::mem::take(&mut self.receive.dirty);
        let mut states = Vec::with_capacity(dirty.len());
        for subscriber in dirty {
            let Some(generation) = self
                .sessions
                .get(&subscriber)
                .map(|session| session.generation)
            else {
                continue;
            };
            let report = match self.receive.sink_state.get(&subscriber) {
                Some(Some(report)) => report.clone(),
                Some(None) => {
                    let report = self.sink_state_report(&subscriber);
                    self.receive
                        .sink_state
                        .insert(subscriber.clone(), Some(report.clone()));
                    report
                }
                None => continue,
            };
            let sinks = report
                .into_iter()
                .filter_map(|entry| {
                    let session = self.sessions.get(&entry.publisher)?;
                    Some(SinkStateWire {
                        publisher: SessionRef {
                            user_id: entry.publisher.user_id.parse().ok()?,
                            session_id: entry.publisher.session_id.to_string(),
                            generation: session.generation,
                        },
                        source: entry.source,
                        forwarded: entry.forwarded,
                        rid: entry.rid.map(|rid| rid.to_string()),
                    })
                })
                .collect();
            states.push((subscriber, generation, sinks));
        }
        states
    }
}
