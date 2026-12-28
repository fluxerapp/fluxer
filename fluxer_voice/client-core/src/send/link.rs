// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::time::Duration;

use fluxer_voice_protocol::direct::{
    DirectGrantEntry, DirectSource, DirectWants, VOICE_DIRECT_NACK_MAP_MAX,
};
use fluxer_voice_protocol::rtp::RTP_VIDEO_CLOCK_RATE_HZ;

use super::{Lane, ladder};
use crate::clock::{Micros, deadline_after};
use crate::session::{AudioSource, VideoTrack};

pub const LINK_RUNG_HEADROOM_PERMILLE: u64 = 900;
pub const LINK_RUNG_DOWN_PERMILLE: u64 = 850;
pub const LINK_RUNG_UP_PERMILLE: u64 = 1_250;
pub const LINK_RUNG_DOWN_AFTER: Duration = Duration::from_millis(500);
pub const LINK_RUNG_UP_AFTER: Duration = Duration::from_secs(5);
pub const LINK_LAYER_LIVE: Duration = Duration::from_secs(1);
pub const MESH_UPLINK_SEED_BPS: u32 = 1_500_000;
pub const MESH_UPLINK_FLOOR_BPS: u32 = 300_000;
pub const MESH_QUIET_RAISE: Duration = Duration::from_secs(10);
pub const MESH_OVERUSE_WINDOW: Duration = Duration::from_millis(500);
pub const MESH_STEP_SPACING: Duration = Duration::from_secs(1);
pub const MESH_RAISE_PERMILLE: u64 = 1_250;
pub const MESH_SHARED_KEEP_PERMILLE: u64 = 850;
pub const MESH_SHARED_LINKS_MIN: usize = 2;

const LINK_FRAME_INTERVAL_DEFAULT: u32 = RTP_VIDEO_CLOCK_RATE_HZ / 30;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct LinkRung {
    pub(super) layer: u8,
    pub(super) max_bitrate: u32,
    pub(super) height: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct LinkSent {
    pub(super) sequence: u16,
    pub(super) layer: u8,
    pub(super) raw: u16,
    pub(super) timestamp: u32,
}

#[derive(Debug)]
pub(super) struct LinkTrack {
    pub(super) egress_ssrc: u32,
    pub(super) egress_rtx: Option<u32>,
    pub(super) payload_type: u8,
    pub(super) rungs: Vec<LinkRung>,
    pub(super) selected: Option<u8>,
    pub(super) pending: Option<u8>,
    pub(super) next_sequence: u16,
    pub(super) ts_offset: u32,
    pub(super) last_timestamp: Option<u32>,
    pub(super) rtx_sequence: u16,
    pub(super) sent: VecDeque<LinkSent>,
    pub(super) max_height: Option<u32>,
    below_since: Option<Micros>,
    above_since: Option<Micros>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum LinkAdmit {
    Skip,
    Send { switching: bool },
}

impl LinkTrack {
    fn new(egress_ssrc: u32, egress_rtx: Option<u32>, payload_type: u8, seed: u16) -> Self {
        Self {
            egress_ssrc,
            egress_rtx,
            payload_type,
            rungs: Vec::new(),
            selected: None,
            pending: None,
            next_sequence: seed,
            ts_offset: 0,
            last_timestamp: None,
            rtx_sequence: seed.rotate_left(8),
            sent: VecDeque::with_capacity(VOICE_DIRECT_NACK_MAP_MAX),
            max_height: None,
            below_since: None,
            above_since: None,
        }
    }

    fn rung(&self, layer: u8) -> Option<LinkRung> {
        self.rungs.iter().copied().find(|rung| rung.layer == layer)
    }

    pub(super) fn admit(&self, layer: u8, keyframe: bool) -> LinkAdmit {
        if self.pending == Some(layer) && keyframe {
            return LinkAdmit::Send { switching: true };
        }
        if self.selected == Some(layer) {
            return LinkAdmit::Send { switching: false };
        }
        LinkAdmit::Skip
    }

    pub(super) fn begin_frame(
        &mut self,
        raw_timestamp: u32,
        frame_rate: f64,
        switching: bool,
    ) -> u32 {
        if switching && let Some(last) = self.last_timestamp {
            let candidate = raw_timestamp.wrapping_add(self.ts_offset);
            if candidate.wrapping_sub(last) as i32 <= 0 {
                let interval = if frame_rate >= 1.0 {
                    (f64::from(RTP_VIDEO_CLOCK_RATE_HZ) / frame_rate) as u32
                } else {
                    LINK_FRAME_INTERVAL_DEFAULT
                };
                self.ts_offset = last
                    .wrapping_add(interval.max(1))
                    .wrapping_sub(raw_timestamp);
            }
        }
        raw_timestamp.wrapping_add(self.ts_offset)
    }

    pub(super) fn record(&mut self, sent: LinkSent) {
        if self.sent.len() >= VOICE_DIRECT_NACK_MAP_MAX {
            self.sent.pop_front();
        }
        self.sent.push_back(sent);
    }

    pub(super) fn finish_frame(
        &mut self,
        layer: u8,
        packets: u16,
        timestamp: u32,
        switching: bool,
    ) {
        self.next_sequence = self.next_sequence.wrapping_add(packets);
        self.last_timestamp = Some(timestamp);
        if switching {
            self.selected = Some(layer);
            self.pending = None;
            self.below_since = None;
            self.above_since = None;
        }
    }

    pub(super) fn lookup(&self, sequence: u16) -> Option<LinkSent> {
        self.sent
            .iter()
            .rev()
            .find(|sent| sent.sequence == sequence)
            .copied()
    }

    pub(super) fn requested_layer(&self) -> Option<u8> {
        self.pending.or(self.selected)
    }

    fn live_rungs(&self, live: &impl Fn(u8) -> bool) -> Vec<LinkRung> {
        let mut rungs: Vec<LinkRung> = self
            .rungs
            .iter()
            .copied()
            .filter(|rung| live(rung.layer))
            .collect();
        rungs.sort_by_key(|rung| rung.max_bitrate);
        if let Some(max_height) = self.max_height
            && rungs.iter().any(|rung| rung.height <= max_height)
        {
            rungs.retain(|rung| rung.height <= max_height);
        }
        rungs
    }

    pub(super) fn step_down_now(&mut self, live: &impl Fn(u8) -> bool) -> Option<u8> {
        let current = self.requested_layer()?;
        let rungs = self.live_rungs(live);
        let position = rungs.iter().position(|rung| rung.layer == current)?;
        let lower = rungs.get(position.checked_sub(1)?)?.layer;
        self.below_since = None;
        self.above_since = None;
        self.pending = Some(lower).filter(|layer| Some(*layer) != self.selected);
        self.pending
    }

    fn fitting(&self, budget_bps: u32, live: &impl Fn(u8) -> bool) -> Option<u8> {
        let rungs = self.live_rungs(live);
        let headroom = u64::from(budget_bps) * LINK_RUNG_HEADROOM_PERMILLE / 1_000;
        rungs
            .iter()
            .rev()
            .find(|rung| u64::from(rung.max_bitrate) <= headroom)
            .or(rungs.first())
            .map(|rung| rung.layer)
    }

    pub(super) fn restart(&mut self, budget_bps: u32, live: &impl Fn(u8) -> bool) -> Option<u8> {
        self.selected = None;
        self.below_since = None;
        self.above_since = None;
        self.pending = self.fitting(budget_bps, live);
        self.pending
    }

    pub(super) fn step(
        &mut self,
        budget_bps: u32,
        live: &impl Fn(u8) -> bool,
        now: Micros,
    ) -> Option<u8> {
        let Some(current) = self.requested_layer() else {
            return self.restart(budget_bps, live);
        };
        let rungs = self.live_rungs(live);
        let Some(position) = rungs.iter().position(|rung| rung.layer == current) else {
            return self.restart(budget_bps, live);
        };
        let current_bps = u64::from(rungs[position].max_bitrate);
        let budget = u64::from(budget_bps) * 1_000;
        if position > 0 && budget < current_bps * LINK_RUNG_DOWN_PERMILLE {
            self.above_since = None;
            let since = *self.below_since.get_or_insert(now);
            if now >= deadline_after(since, LINK_RUNG_DOWN_AFTER) {
                self.below_since = None;
                let lower = rungs[position - 1].layer;
                self.pending = Some(lower).filter(|layer| Some(*layer) != self.selected);
                return self.pending;
            }
            return None;
        }
        self.below_since = None;
        let Some(next) = rungs.get(position + 1) else {
            self.above_since = None;
            return None;
        };
        if budget >= u64::from(next.max_bitrate) * LINK_RUNG_UP_PERMILLE {
            let since = *self.above_since.get_or_insert(now);
            if now >= deadline_after(since, LINK_RUNG_UP_AFTER) {
                self.above_since = None;
                self.pending = Some(next.layer);
                return self.pending;
            }
            return None;
        }
        self.above_since = None;
        None
    }

    pub(super) fn rung_bps(&self) -> u32 {
        self.requested_layer()
            .and_then(|layer| self.rung(layer))
            .map_or(0, |rung| rung.max_bitrate)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct LinkAudioGrant {
    pub(super) ssrc: u32,
}

pub(super) struct LinkSend {
    pub(super) lane: Lane,
    pub(super) routed: bool,
    pub(super) audio: [Option<LinkAudioGrant>; 2],
    pub(super) tracks: [Option<LinkTrack>; 2],
    pub(super) grant_rev: u32,
    pub(super) wants: [Option<DirectWants>; 4],
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct MeshCeiling {
    pub(super) bps: u32,
    pub(super) changed_at: Option<Micros>,
}

impl MeshCeiling {
    pub(super) const fn new() -> Self {
        Self {
            bps: MESH_UPLINK_SEED_BPS,
            changed_at: None,
        }
    }

    pub(super) fn spaced(&self, now: Micros, spacing: Duration) -> bool {
        self.changed_at
            .is_none_or(|at| now >= deadline_after(at, spacing))
    }

    pub(super) fn lower_to(&mut self, bps: u32, now: Micros) {
        self.bps = bps.max(MESH_UPLINK_FLOOR_BPS);
        self.changed_at = Some(now);
    }

    pub(super) fn raise_to(&mut self, bps: u32, now: Micros) {
        if bps > self.bps {
            self.bps = bps;
        }
        self.changed_at = Some(now);
    }
}

fn source_track(source: DirectSource) -> Option<VideoTrack> {
    match source {
        DirectSource::Camera => Some(VideoTrack::Camera),
        DirectSource::Screen => Some(VideoTrack::Screen),
        DirectSource::Mic | DirectSource::ScreenAudio => None,
    }
}

fn source_audio(source: DirectSource) -> Option<AudioSource> {
    match source {
        DirectSource::Mic => Some(AudioSource::Microphone),
        DirectSource::ScreenAudio => Some(AudioSource::ScreenAudio),
        DirectSource::Camera | DirectSource::Screen => None,
    }
}

pub(super) const fn audio_index(source: AudioSource) -> usize {
    match source {
        AudioSource::Microphone => 0,
        AudioSource::ScreenAudio => 1,
    }
}

pub(super) const fn video_index(track: VideoTrack) -> usize {
    match track {
        VideoTrack::Camera => 0,
        VideoTrack::Screen => 1,
    }
}

impl LinkSend {
    pub(super) fn new(lane: Lane) -> Self {
        Self {
            lane,
            routed: false,
            audio: [None; 2],
            tracks: [None, None],
            grant_rev: 0,
            wants: [None; 4],
        }
    }

    pub(super) fn apply_wants(&mut self, wants: DirectWants) {
        self.wants[usize::from(wants.source.index())] = Some(wants);
        if let Some(track) = source_track(wants.source)
            && let Some(link_track) = self.tracks[video_index(track)].as_mut()
        {
            link_track.max_height = (wants.max_height > 0).then_some(u32::from(wants.max_height));
        }
    }

    fn audio_paused(&self) -> bool {
        self.wants[usize::from(DirectSource::Mic.index())].is_some_and(|wants| wants.audio_paused)
    }

    fn video_paused(&self, track: VideoTrack) -> bool {
        let source = match track {
            VideoTrack::Camera => DirectSource::Camera,
            VideoTrack::Screen => DirectSource::Screen,
        };
        self.wants[usize::from(source.index())].is_some_and(|wants| wants.paused)
    }

    pub(super) fn apply_grant(
        &mut self,
        grant_rev: u32,
        entries: &[DirectGrantEntry],
        local_audio: [Option<u32>; 2],
        seeds: [u16; 2],
    ) -> bool {
        if grant_rev <= self.grant_rev {
            return false;
        }
        self.grant_rev = grant_rev;
        let mut audio = [None; 2];
        for entry in entries.iter().filter(|entry| entry.allowed) {
            let Some(source) = source_audio(entry.source) else {
                continue;
            };
            let index = audio_index(source);
            if local_audio[index] == Some(entry.ssrc) {
                audio[index] = Some(LinkAudioGrant { ssrc: entry.ssrc });
            }
        }
        self.audio = audio;
        for track in [VideoTrack::Camera, VideoTrack::Screen] {
            let index = video_index(track);
            let granted: Vec<&DirectGrantEntry> = entries
                .iter()
                .filter(|entry| entry.allowed && source_track(entry.source) == Some(track))
                .collect();
            let Some(first) = granted.first() else {
                self.tracks[index] = None;
                continue;
            };
            let rungs: Vec<LinkRung> = granted
                .iter()
                .filter_map(|entry| {
                    let layer = match entry.rid.as_deref() {
                        Some(rid) => ladder::layer_for_rid(track, rid)?,
                        None => 0,
                    };
                    Some(LinkRung {
                        layer,
                        max_bitrate: u32::try_from(entry.max_bitrate).unwrap_or(u32::MAX),
                        height: entry
                            .max_resolution
                            .map_or(u32::MAX, |resolution| resolution.height()),
                    })
                })
                .collect();
            let same_egress = self.tracks[index]
                .as_ref()
                .is_some_and(|known| known.egress_ssrc == first.ssrc);
            if !same_egress {
                let mut fresh =
                    LinkTrack::new(first.ssrc, first.rtx_ssrc, first.payload_type, seeds[index]);
                let source = match track {
                    VideoTrack::Camera => DirectSource::Camera,
                    VideoTrack::Screen => DirectSource::Screen,
                };
                fresh.max_height = self.wants[usize::from(source.index())]
                    .filter(|wants| wants.max_height > 0)
                    .map(|wants| u32::from(wants.max_height));
                self.tracks[index] = Some(fresh);
            }
            let link_track = self.tracks[index]
                .as_mut()
                .expect("a granted track was just placed");
            link_track.egress_rtx = first.rtx_ssrc;
            link_track.payload_type = first.payload_type;
            link_track.rungs = rungs;
            if link_track
                .selected
                .is_some_and(|layer| link_track.rung(layer).is_none())
            {
                link_track.selected = None;
            }
            if link_track
                .pending
                .is_some_and(|layer| link_track.rung(layer).is_none())
            {
                link_track.pending = None;
            }
        }
        true
    }

    pub(super) fn routes_audio(&self, source: AudioSource) -> bool {
        self.routed
            && self.audio[audio_index(source)].is_some()
            && !self.audio_paused()
            && !(source == AudioSource::ScreenAudio && self.video_paused(VideoTrack::Screen))
    }

    pub(super) fn routes_video(&self, track: VideoTrack) -> bool {
        self.routed && self.tracks[video_index(track)].is_some() && !self.video_paused(track)
    }

    pub(super) fn track(&self, track: VideoTrack) -> Option<&LinkTrack> {
        self.tracks[video_index(track)].as_ref()
    }

    pub(super) fn track_mut(&mut self, track: VideoTrack) -> Option<&mut LinkTrack> {
        self.tracks[video_index(track)].as_mut()
    }

    pub(super) fn track_by_egress(&self, ssrc: u32) -> Option<(VideoTrack, &LinkTrack)> {
        [VideoTrack::Camera, VideoTrack::Screen]
            .into_iter()
            .find_map(|track| {
                self.track(track)
                    .filter(|link| link.egress_ssrc == ssrc)
                    .map(|link| (track, link))
            })
    }
}
