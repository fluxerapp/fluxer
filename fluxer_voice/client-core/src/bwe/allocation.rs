// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::send::ladder::{CAMERA_BACKUP_LAYER, is_camera_backup_layer, ladder};
use crate::session::{AudioSource, MediaTrack, VIDEO_LAYERS_MAX, VideoTrack};

pub const STREAM_BITRATE_MAX_BPS: u32 = 50_000_000;

pub const AUDIO_TARGET_FLOOR_BPS: u32 = 32_000;

pub const AUDIO_TARGET_MAX_BPS: u32 = 128_000;

pub const VIDEO_LAYER_FLOOR_BPS: u32 = 40_000;

pub const VIDEO_RESUME_HYSTERESIS_BPS: u32 = 20_000;

pub const AUDIO_PACKETS_PER_SECOND: u32 = 50;

pub const VIDEO_FLOOR_PACKETS_PER_SECOND: u32 = 30;

pub const DATAGRAM_OVERHEAD_DEFAULT_BYTES: u32 = 40;

pub const DATAGRAM_OVERHEAD_MAX_BYTES: u32 = 255;

pub const VIDEO_FLOOR_WIRE_MAX_BPS: u32 = 101_200;

const _: () =
    assert!(VIDEO_FLOOR_WIRE_MAX_BPS == video_floor_wire_bps(DATAGRAM_OVERHEAD_MAX_BYTES));

#[must_use]
pub const fn audio_floor_wire_bps(overhead_bytes: u32, red: bool) -> u32 {
    let copies = if red { 2 } else { 1 };
    let overhead = if overhead_bytes < DATAGRAM_OVERHEAD_MAX_BYTES {
        overhead_bytes
    } else {
        DATAGRAM_OVERHEAD_MAX_BYTES
    };
    AUDIO_TARGET_FLOOR_BPS * copies + overhead * 8 * AUDIO_PACKETS_PER_SECOND
}

#[must_use]
pub const fn video_floor_wire_bps(overhead_bytes: u32) -> u32 {
    let overhead = if overhead_bytes < DATAGRAM_OVERHEAD_MAX_BYTES {
        overhead_bytes
    } else {
        DATAGRAM_OVERHEAD_MAX_BYTES
    };
    VIDEO_LAYER_FLOOR_BPS + overhead * 8 * VIDEO_FLOOR_PACKETS_PER_SECOND
}

pub const CAMERA_LAYER_PLANNED_BPS: [u32; 3] = [150_000, 500_000, 2_500_000];

pub const TRACK_TARGETS_MAX: usize = 2 + 2 * VIDEO_LAYERS_MAX as usize;

const AUDIO_SOURCES_MAX: usize = 2;

const VIDEO_TRACKS_BY_PRIORITY: [VideoTrack; 2] = [VideoTrack::Screen, VideoTrack::Camera];

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AudioDemand {
    pub source: AudioSource,
    pub ceiling_bps: u32,
    pub floor_wire_bps: u32,
    pub red: bool,
}

impl AudioDemand {
    #[must_use]
    pub const fn new(source: AudioSource) -> Self {
        Self {
            source,
            ceiling_bps: AUDIO_TARGET_MAX_BPS,
            floor_wire_bps: audio_floor_wire_bps(DATAGRAM_OVERHEAD_DEFAULT_BYTES, true),
            red: true,
        }
    }

    #[must_use]
    pub(super) fn wire_bps(&self, bps: u32) -> u64 {
        assert!(bps >= AUDIO_TARGET_FLOOR_BPS);
        u64::from(self.floor_wire_bps) + u64::from(bps - AUDIO_TARGET_FLOOR_BPS) * self.copies()
    }

    #[must_use]
    fn target_within(&self, wire_bps: u32) -> u32 {
        let above = u64::from(wire_bps.saturating_sub(self.floor_wire_bps)) / self.copies();
        AUDIO_TARGET_FLOOR_BPS.saturating_add(u32::try_from(above).unwrap_or(u32::MAX))
    }

    const fn copies(&self) -> u64 {
        if self.red { 2 } else { 1 }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LayerDemand {
    pub track: VideoTrack,
    pub layer: u8,
    pub ceiling_bps: u32,
    pub advised_bps: u32,
    pub wanted: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TrackTarget {
    pub track: MediaTrack,
    pub bps: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Allocation {
    targets: [TrackTarget; TRACK_TARGETS_MAX],
    len: usize,
    suspended: [bool; VIDEO_TRACKS_BY_PRIORITY.len()],
    between_layers: [bool; VIDEO_TRACKS_BY_PRIORITY.len()],
}

impl Allocation {
    fn new() -> Self {
        Self {
            targets: [TrackTarget {
                track: MediaTrack::Audio(AudioSource::Microphone),
                bps: 0,
            }; TRACK_TARGETS_MAX],
            len: 0,
            suspended: [false; VIDEO_TRACKS_BY_PRIORITY.len()],
            between_layers: [false; VIDEO_TRACKS_BY_PRIORITY.len()],
        }
    }

    #[must_use]
    pub fn suspended(&self, track: VideoTrack) -> bool {
        self.suspended[track_priority(track)]
    }

    pub(super) fn between_layers(&self) -> bool {
        self.between_layers.contains(&true)
    }

    fn push(&mut self, track: MediaTrack, bps: u32) {
        assert!(self.len < TRACK_TARGETS_MAX);
        assert!(self.get(track).is_none());
        self.targets[self.len] = TrackTarget { track, bps };
        self.len += 1;
    }

    pub(super) fn set(&mut self, track: MediaTrack, bps: u32) {
        let slot = self.targets[..self.len]
            .iter_mut()
            .find(|target| target.track == track)
            .expect("an allocation keeps its tracks");
        slot.bps = bps;
    }

    #[must_use]
    pub fn targets(&self) -> &[TrackTarget] {
        &self.targets[..self.len]
    }

    #[must_use]
    pub fn get(&self, track: MediaTrack) -> Option<u32> {
        self.targets()
            .iter()
            .find(|target| target.track == track)
            .map(|target| target.bps)
    }

    #[must_use]
    pub fn total_bps(&self) -> u64 {
        self.targets()
            .iter()
            .map(|target| u64::from(target.bps))
            .sum()
    }
}

#[must_use]
pub fn layer_wanted(track: VideoTrack, layer: u8, quality: u8) -> bool {
    if quality == 0 {
        return false;
    }
    let rungs = ladder(track);
    if usize::from(layer) >= rungs.len() {
        return true;
    }
    layer
        .checked_sub(1)
        .is_none_or(|below| rungs[usize::from(below)].quality < quality)
}

#[must_use]
pub fn demand_bps(audio: &[AudioDemand], layers: &[LayerDemand], sending: &[VideoTrack]) -> u32 {
    assert!(audio.len() <= AUDIO_SOURCES_MAX);
    let mut demand: u64 = audio
        .iter()
        .map(|demand| demand.wire_bps(demand.ceiling_bps.max(AUDIO_TARGET_FLOOR_BPS)))
        .sum();
    for track in VIDEO_TRACKS_BY_PRIORITY {
        let mut wanted = layers
            .iter()
            .filter(|layer| layer.track == track && layer.wanted)
            .peekable();
        if wanted.peek().is_none() {
            continue;
        }
        if !sending.contains(&track) {
            demand += u64::from(VIDEO_LAYER_FLOOR_BPS);
            continue;
        }
        let ceilings: u64 = wanted
            .map(|layer| u64::from(layer.ceiling_bps.min(layer.advised_bps)))
            .sum();
        demand += ceilings.min(u64::from(STREAM_BITRATE_MAX_BPS));
    }
    u32::try_from(demand.min(u64::from(u32::MAX))).expect("clamped demand fits u32")
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoUplink {
    pub floor_wire_bps: u32,
    pub protection_permille: u32,
    pub resume_protection_permille: u32,
}

pub const PROTECTION_PERMILLE_MAX: u32 = 1_000;

#[must_use]
pub fn allocate(
    total_bps: u32,
    audio: &[AudioDemand],
    layers: &[LayerDemand],
    sending: &[VideoTrack],
    camera_backup_rung: u8,
    suspended: &[VideoTrack],
    uplink: VideoUplink,
) -> Allocation {
    assert!(audio.len() <= AUDIO_SOURCES_MAX);
    assert!(layers.len() <= TRACK_TARGETS_MAX - AUDIO_SOURCES_MAX);
    assert!(audio.iter().all(|demand| {
        u64::from(demand.floor_wire_bps) >= u64::from(AUDIO_TARGET_FLOOR_BPS) * demand.copies()
    }));
    assert!(uplink.protection_permille <= PROTECTION_PERMILLE_MAX);
    assert!(uplink.resume_protection_permille <= PROTECTION_PERMILLE_MAX);
    let mut allocation = Allocation::new();
    let audio_count = u32::try_from(audio.len()).expect("at most two audio sources");
    let audio_floors_wire_bps = audio.iter().fold(0u32, |sum, demand| {
        sum.saturating_add(demand.floor_wire_bps)
    });
    let mut video_room_bps = total_bps.saturating_sub(audio_floors_wire_bps);
    let mut floored = [false; VIDEO_TRACKS_BY_PRIORITY.len()];
    let mut starting = [false; VIDEO_TRACKS_BY_PRIORITY.len()];
    for ((holds, starts), track) in floored
        .iter_mut()
        .zip(starting.iter_mut())
        .zip(VIDEO_TRACKS_BY_PRIORITY)
    {
        match decide_floor(
            video_room_bps,
            uplink.floor_wire_bps,
            uplink.resume_protection_permille,
            start_layer(track, layers).is_some(),
            sending.contains(&track),
            suspended.contains(&track),
        ) {
            Floor::Starting => *starts = true,
            Floor::Held(left_bps) => {
                *holds = true;
                video_room_bps = left_bps;
            }
            Floor::Suspended => allocation.suspended[track_priority(track)] = true,
            Floor::Unwanted => {}
        }
    }
    let held = u32::try_from(floored.iter().filter(|holds| **holds).count()).expect("two tracks");
    let video_floors_bps = VIDEO_LAYER_FLOOR_BPS * held;
    let video_wire_bps = uplink.floor_wire_bps * held;
    let audio_budget = total_bps.saturating_sub(video_wire_bps);
    let audio_share = audio_budget.checked_div(audio_count).unwrap_or(0);
    let extra_bps = audio_budget.saturating_sub(audio_floors_wire_bps);
    let mut audio_spent = 0u64;
    for demand in audio {
        let share = audio_share.min(demand.floor_wire_bps.saturating_add(extra_bps));
        let bps = demand
            .target_within(share)
            .min(demand.ceiling_bps)
            .max(AUDIO_TARGET_FLOOR_BPS);
        allocation.push(MediaTrack::Audio(demand.source), bps);
        audio_spent += demand.wire_bps(bps);
    }
    let floor_bound = audio.iter().any(|demand| {
        demand.wire_bps(demand.ceiling_bps.max(AUDIO_TARGET_FLOOR_BPS)) > u64::from(audio_share)
    });
    let reserved = if floor_bound {
        video_wire_bps - video_floors_bps
    } else {
        0
    };
    let video_bps = u64::from(total_bps).saturating_sub(audio_spent + u64::from(reserved));
    let mut remaining = unprotected_video_bps(
        u32::try_from(video_bps).expect("at most the total"),
        video_floors_bps,
        uplink.protection_permille,
    );
    let mut reserved = [0u32; VIDEO_TRACKS_BY_PRIORITY.len()];
    for (reserve, holds) in reserved.iter_mut().zip(floored) {
        (*reserve, remaining) = reserve_floor(remaining, holds);
    }
    let suspended_now = allocation.suspended;
    let live =
        |track: &VideoTrack| sending.contains(track) && !suspended_now[track_priority(*track)];
    let mut video = [[0u32; VIDEO_LAYERS_MAX as usize]; VIDEO_TRACKS_BY_PRIORITY.len()];
    let sending_count = u32::try_from(
        VIDEO_TRACKS_BY_PRIORITY
            .iter()
            .filter(|track| live(track))
            .count(),
    )
    .expect("at most two video tracks");
    let mut spent = [0u32; VIDEO_TRACKS_BY_PRIORITY.len()];
    if let Some(share) = remaining.checked_div(sending_count) {
        let mut unshared = remaining - share * sending_count;
        let mut spare = 0u32;
        for (((slots, reserve), used), track) in video
            .iter_mut()
            .zip(reserved.iter_mut())
            .zip(spent.iter_mut())
            .zip(VIDEO_TRACKS_BY_PRIORITY)
        {
            if !live(&track) {
                continue;
            }
            let budget = *reserve + share + unshared;
            unshared = 0;
            let (left, waiting) =
                allocate_sending(track, layers, budget, slots, camera_backup_rung);
            allocation.between_layers[track_priority(track)] = waiting;
            *used = budget - left;
            spare += left;
            *reserve = 0;
        }
        for ((slots, used), track) in video
            .iter_mut()
            .zip(spent.iter_mut())
            .zip(VIDEO_TRACKS_BY_PRIORITY)
        {
            if spare == 0 || !live(&track) {
                continue;
            }
            let budget = *used + spare;
            (spare, allocation.between_layers[track_priority(track)]) =
                allocate_sending(track, layers, budget, slots, camera_backup_rung);
            *used = budget - spare;
        }
    }
    for (((slots, reserve), starts), track) in video
        .iter_mut()
        .zip(reserved)
        .zip(starting)
        .zip(VIDEO_TRACKS_BY_PRIORITY)
    {
        let bps = if starts {
            VIDEO_LAYER_FLOOR_BPS
        } else {
            reserve
        };
        if bps == 0 {
            continue;
        }
        let start = start_layer(track, layers).expect("a reserved track has a start layer");
        slots[usize::from(start)] = bps;
    }
    for (slots, track) in video.iter().zip(VIDEO_TRACKS_BY_PRIORITY) {
        for layer in 0..VIDEO_LAYERS_MAX {
            if layers
                .iter()
                .any(|demand| demand.track == track && demand.layer == layer)
            {
                allocation.push(
                    MediaTrack::Video { track, layer },
                    slots[usize::from(layer)],
                );
            }
        }
    }
    assert!(allocation.len == audio.len() + layers.len());
    allocation
}

enum Floor {
    Starting,
    Held(u32),
    Suspended,
    Unwanted,
}

fn decide_floor(
    room_bps: u32,
    cost_bps: u32,
    resume_protection_permille: u32,
    wanted: bool,
    sending: bool,
    suspended: bool,
) -> Floor {
    if !sending && !suspended {
        return if wanted {
            Floor::Starting
        } else {
            Floor::Unwanted
        };
    }
    match hold_floor(
        room_bps,
        cost_bps,
        resume_protection_permille,
        wanted,
        suspended,
    ) {
        Some(left_bps) => Floor::Held(left_bps),
        None if wanted => Floor::Suspended,
        None => Floor::Unwanted,
    }
}

fn hold_floor(
    room_bps: u32,
    cost_bps: u32,
    resume_protection_permille: u32,
    wanted: bool,
    suspended: bool,
) -> Option<u32> {
    assert!(cost_bps >= VIDEO_LAYER_FLOOR_BPS);
    assert!(cost_bps <= VIDEO_FLOOR_WIRE_MAX_BPS);
    assert!(resume_protection_permille <= PROTECTION_PERMILLE_MAX);
    if !wanted {
        return None;
    }
    let needed_bps = floor_need_bps(cost_bps, resume_protection_permille, suspended);
    if room_bps < needed_bps {
        return None;
    }
    Some(room_bps - cost_bps)
}

#[must_use]
pub fn floor_need_bps(cost_bps: u32, resume_protection_permille: u32, suspended: bool) -> u32 {
    assert!(cost_bps <= VIDEO_FLOOR_WIRE_MAX_BPS);
    assert!(resume_protection_permille <= PROTECTION_PERMILLE_MAX);
    if suspended {
        protected_bps(
            cost_bps + VIDEO_RESUME_HYSTERESIS_BPS,
            resume_protection_permille,
        )
    } else {
        cost_bps
    }
}

fn protected_bps(bps: u32, protection_permille: u32) -> u32 {
    assert!(bps <= VIDEO_FLOOR_WIRE_MAX_BPS + VIDEO_RESUME_HYSTERESIS_BPS);
    assert!(protection_permille <= PROTECTION_PERMILLE_MAX);
    bps + bps * protection_permille / PROTECTION_PERMILLE_MAX
}

fn unprotected_video_bps(video_bps: u32, held_floors_bps: u32, protection_permille: u32) -> u32 {
    assert!(protection_permille <= PROTECTION_PERMILLE_MAX);
    let kept_permille = PROTECTION_PERMILLE_MAX - protection_permille;
    let kept = video_bps / PROTECTION_PERMILLE_MAX * kept_permille
        + video_bps % PROTECTION_PERMILLE_MAX * kept_permille / PROTECTION_PERMILLE_MAX;
    kept.max(held_floors_bps)
}

fn reserve_floor(remaining_bps: u32, holds: bool) -> (u32, u32) {
    if !holds {
        return (0, remaining_bps);
    }
    assert!(remaining_bps >= VIDEO_LAYER_FLOOR_BPS);
    (VIDEO_LAYER_FLOOR_BPS, remaining_bps - VIDEO_LAYER_FLOOR_BPS)
}

fn track_priority(track: VideoTrack) -> usize {
    VIDEO_TRACKS_BY_PRIORITY
        .iter()
        .position(|candidate| *candidate == track)
        .expect("every video track has a priority")
}

fn start_layer(track: VideoTrack, layers: &[LayerDemand]) -> Option<u8> {
    layers
        .iter()
        .filter(|demand| demand.track == track && demand.wanted)
        .min_by_key(|demand| demand.layer)
        .filter(|start| start.ceiling_bps.min(STREAM_BITRATE_MAX_BPS) >= VIDEO_LAYER_FLOOR_BPS)
        .map(|start| start.layer)
}

fn upper_layer_start_bps(track: VideoTrack, layer: u8, ceiling_bps: u32) -> u32 {
    match track {
        VideoTrack::Camera => CAMERA_LAYER_PLANNED_BPS
            .get(usize::from(layer))
            .map_or(ceiling_bps, |planned| ceiling_bps.min(*planned)),
        VideoTrack::Screen => ceiling_bps,
    }
}

const SCREEN_ALLOCATION_ORDER: [u8; VIDEO_LAYERS_MAX as usize] = [0, 1, 2, 3];

const _: () = assert!(CAMERA_BACKUP_LAYER + 1 == VIDEO_LAYERS_MAX);

#[must_use]
pub fn allocation_order(
    track: VideoTrack,
    camera_backup_rung: u8,
) -> [u8; VIDEO_LAYERS_MAX as usize] {
    if track == VideoTrack::Screen {
        return SCREEN_ALLOCATION_ORDER;
    }
    let copied = camera_backup_rung.min(CAMERA_BACKUP_LAYER - 1);
    let mut order = [0u8; VIDEO_LAYERS_MAX as usize];
    let mut next = 0;
    for rung in 0..CAMERA_BACKUP_LAYER {
        order[next] = rung;
        next += 1;
        if rung == copied {
            order[next] = CAMERA_BACKUP_LAYER;
            next += 1;
        }
    }
    assert!(next == order.len());
    order
}

fn allocate_sending(
    track: VideoTrack,
    layers: &[LayerDemand],
    mut remaining: u32,
    slots: &mut [u32; VIDEO_LAYERS_MAX as usize],
    camera_backup_rung: u8,
) -> (u32, bool) {
    let mut waiting = false;
    let mut stream_left = STREAM_BITRATE_MAX_BPS;
    let mut sending = false;
    for layer in allocation_order(track, camera_backup_rung) {
        let Some(demand) = layers
            .iter()
            .find(|demand| demand.track == track && demand.layer == layer)
        else {
            continue;
        };
        if is_camera_backup_layer(track, layer) {
            let given = demand
                .ceiling_bps
                .min(STREAM_BITRATE_MAX_BPS)
                .min(demand.advised_bps)
                .min(remaining);
            let bps = if demand.wanted && given >= VIDEO_LAYER_FLOOR_BPS {
                given
            } else {
                0
            };
            remaining -= bps;
            slots[usize::from(layer)] = bps;
            continue;
        }
        let ceiling = demand.ceiling_bps.min(stream_left);
        let given = ceiling.min(demand.advised_bps).min(remaining);
        let needed = if sending {
            (upper_layer_start_bps(track, layer, ceiling) / 2).max(VIDEO_LAYER_FLOOR_BPS)
        } else {
            VIDEO_LAYER_FLOOR_BPS
        };
        waiting |=
            sending && demand.wanted && ceiling.min(demand.advised_bps) >= needed && given < needed;
        let bps = if demand.wanted && given >= needed {
            given
        } else {
            0
        };
        sending |= bps > 0;
        remaining -= bps;
        stream_left -= bps;
        slots[usize::from(layer)] = bps;
    }
    (remaining, waiting && remaining > 0)
}
