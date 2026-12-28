// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, HashMap, VecDeque};
use std::time::Duration;

use fluxer_voice_protocol::media_contract::{
    AUDIO_PAYLOAD_TYPE, AUDIO_RED_TIMESTAMP_OFFSET, RTP_AUDIO_RED_PAYLOAD_TYPE,
};
use fluxer_voice_protocol::rtp::{RTX_ORIGINAL_SEQUENCE_LEN, split_audio_red};

use super::{
    MOVE_AUDIO_FLOWING_WINDOW, MOVE_AUDIO_MATCH, MOVE_DEDUPE_ENTRIES_MAX, MOVE_DEDUPE_WINDOW,
    MOVE_TRACK_STALLED_WINDOW, PathRole,
};
use crate::clock::{Micros, deadline_after};
use crate::migrate::MoveSwitchMode;
use crate::recv::AUDIO_JITTER_FLOOR_PACKETS_MAX;
use crate::send::AUDIO_FRAME_TIMESTAMP_STEP;

const RTP_VERSION: u8 = 2;
const RTP_FIXED_HEADER_LEN: usize = 12;
const FNV_OFFSET: u64 = 0xcbf2_9ce4_8422_2325;
const FNV_PRIME: u64 = 0x0000_0100_0000_01b3;
const DELAY_BUCKET: Duration = Duration::from_millis(250);
const DELAY_BUCKETS: usize = 8;
const AUDIO_SEQUENCE_ORIGIN: u64 = 1 << 32;
const AUDIO_LOST_RUNS_MAX: usize = 64;
const AUDIO_RED_DISTANCE: u64 =
    (AUDIO_RED_TIMESTAMP_OFFSET as u32 / AUDIO_FRAME_TIMESTAMP_STEP) as u64;
const AUDIO_PLAYABLE_LATE: Duration =
    super::MOVE_AUDIO_FRAME.saturating_mul(AUDIO_JITTER_FLOOR_PACKETS_MAX as u32);
const AUDIO_HELD_PACKETS_MAX: usize = 32;
const LATE_BATCH_STREAMS_MAX: usize = 32;

const _: () =
    assert!((AUDIO_RED_TIMESTAMP_OFFSET as u32).is_multiple_of(AUDIO_FRAME_TIMESTAMP_STEP));
const _: () = assert!(AUDIO_RED_DISTANCE >= 1);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct PacketKey {
    pub(crate) ssrc: u32,
    pub(crate) sequence: u16,
    pub(crate) hash: u32,
    pub(crate) red_copy: bool,
}

struct RtpParts<'a> {
    ssrc: u32,
    sequence: u16,
    payload_type: u8,
    payload: &'a [u8],
}

fn fnv1a(bytes: &[u8]) -> u32 {
    let mut hash = FNV_OFFSET;
    for &byte in bytes {
        hash ^= u64::from(byte);
        hash = hash.wrapping_mul(FNV_PRIME);
    }
    (hash ^ (hash >> 32)) as u32
}

fn rtp_parts(packet: &[u8]) -> Option<RtpParts<'_>> {
    if packet.len() < RTP_FIXED_HEADER_LEN || packet[0] >> 6 != RTP_VERSION {
        return None;
    }
    let csrc_count = usize::from(packet[0] & 0x0f);
    let mut offset = RTP_FIXED_HEADER_LEN + 4 * csrc_count;
    if packet[0] & 0x10 != 0 {
        let header = packet.get(offset..offset + 4)?;
        let words = usize::from(u16::from_be_bytes([header[2], header[3]]));
        offset += 4 + 4 * words;
    }
    let mut end = packet.len();
    if packet[0] & 0x20 != 0 {
        let padding = usize::from(*packet.last()?);
        end = end.checked_sub(padding)?;
    }
    Some(RtpParts {
        ssrc: u32::from_be_bytes([packet[8], packet[9], packet[10], packet[11]]),
        sequence: u16::from_be_bytes([packet[2], packet[3]]),
        payload_type: packet[1] & 0x7f,
        payload: packet.get(offset..end)?,
    })
}

fn primary_frame(payload_type: u8, payload: &[u8]) -> (&[u8], bool) {
    if payload_type != RTP_AUDIO_RED_PAYLOAD_TYPE {
        return (payload, false);
    }
    split_audio_red(payload, AUDIO_PAYLOAD_TYPE).map_or((payload, false), |(primary, redundant)| {
        (primary, redundant.is_some())
    })
}

pub(crate) fn rtp_key(packet: &[u8]) -> Option<PacketKey> {
    let parts = rtp_parts(packet)?;
    let (primary, red_copy) = primary_frame(parts.payload_type, parts.payload);
    Some(PacketKey {
        ssrc: parts.ssrc,
        sequence: parts.sequence,
        hash: fnv1a(primary),
        red_copy,
    })
}

pub(crate) fn rtx_key(packet: &[u8]) -> Option<PacketKey> {
    let parts = rtp_parts(packet)?;
    let original = parts.payload.get(..RTX_ORIGINAL_SEQUENCE_LEN)?;
    Some(PacketKey {
        ssrc: parts.ssrc,
        sequence: u16::from_be_bytes([original[0], original[1]]),
        hash: fnv1a(&parts.payload[RTX_ORIGINAL_SEQUENCE_LEN..]),
        red_copy: false,
    })
}

fn sequence_at_or_after(sequence: u16, first: u16) -> bool {
    sequence.wrapping_sub(first) < 0x8000
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum MediaClass {
    Audio,
    Video { media_ssrc: u32 },
    Other,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Verdict {
    Deliver,
    Duplicate,
    Mismatch { video_ssrc: Option<u32> },
    Withheld,
    Held,
}

pub(crate) struct HeldPacket {
    pub(crate) role: PathRole,
    pub(crate) bytes: Vec<u8>,
    sequence: u16,
    hash: u32,
}

struct HeldStream {
    first: u16,
    since: Micros,
    caught_up: bool,
    packets: Vec<HeldPacket>,
}

impl HeldStream {
    fn matched_after_pause(&self, run: &AudioRun) -> bool {
        if self.since < deadline_after(run.highest_at, super::MOVE_OLD_PATH_LAG_MAX)
            || run.restart.is_some()
            || !run.lost.is_empty()
            || !run.paths[path_slot(PathRole::Primary)]
                .is_some_and(|mark| !mark.stale && mark.highest == run.highest)
        {
            return false;
        }
        let mut head = self
            .packets
            .iter()
            .filter(|packet| packet.sequence == self.first);
        let Some(first) = head.next() else {
            return false;
        };
        head.any(|packet| packet.role != first.role && packet.hash == first.hash)
    }

    fn due(&self, now: Micros) -> bool {
        self.caught_up
            || self.packets.len() >= AUDIO_HELD_PACKETS_MAX
            || now >= deadline_after(self.since, super::MOVE_OLD_PATH_LAG_MAX)
    }
}

#[derive(Debug, Clone, Copy)]
struct Seen {
    at: Micros,
    hash: u32,
    role: PathRole,
    matched: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct SeenKey {
    ssrc: u32,
    sequence: u16,
    rtx: bool,
}

#[derive(Debug, Clone, Default)]
struct Track {
    requested: bool,
    switch: Option<(u16, MoveSwitchMode)>,
    source_ended: bool,
    delivered: bool,
    target_highest: Option<u16>,
    last_source_at: Option<Micros>,
    first_target_at: Option<Micros>,
}

impl Track {
    fn accepts(&self, role: PathRole) -> bool {
        match role {
            PathRole::Primary => !self.source_ended,
            PathRole::Moving | PathRole::Link(_) => self.requested || self.switch.is_some(),
        }
    }

    fn note_target(&mut self, sequence: u16, now: Micros) -> bool {
        self.target_highest = Some(match self.target_highest {
            Some(highest) if !sequence_at_or_after(sequence, highest) => highest,
            _ => sequence,
        });
        self.check_delivered(now)
    }

    fn check_delivered(&mut self, now: Micros) -> bool {
        if self.delivered {
            return false;
        }
        let past_switch = self.switch.is_some_and(|(first, _)| {
            self.target_highest
                .is_some_and(|highest| sequence_at_or_after(highest, first))
        });
        if !self.source_ended && !past_switch {
            return false;
        }
        self.delivered = true;
        self.first_target_at = Some(now);
        true
    }

    fn gap(&self) -> Option<Duration> {
        let (Some(last), Some(first)) = (self.last_source_at, self.first_target_at) else {
            return None;
        };
        Some(first.checked_duration_since(last).unwrap_or(Duration::ZERO))
    }
}

#[derive(Debug, Clone, Copy, Default)]
struct DelayBucket {
    started: Option<Micros>,
    max_us: u64,
    opening_us: u64,
    batch_us: u64,
}

#[derive(Default)]
struct DelayMatches {
    since: Option<Micros>,
    last: Option<Micros>,
    copies: u32,
    confirmed: bool,
}

impl DelayMatches {
    fn observe(&mut self, now: Micros) {
        if self.confirmed {
            return;
        }
        if self
            .last
            .is_some_and(|last| now >= deadline_after(last, MOVE_AUDIO_MATCH / 2))
        {
            *self = Self::default();
        }
        self.last = Some(now);
        let since = *self.since.get_or_insert(now);
        self.copies = self.copies.saturating_add(1);
        self.confirmed = now >= deadline_after(since, MOVE_AUDIO_MATCH)
            && super::MOVE_AUDIO_FRAME * self.copies >= MOVE_AUDIO_MATCH;
    }
}

struct LateAudioCopy {
    ssrc: u32,
    next: Option<u16>,
    at: Micros,
    matches: DelayMatches,
}

impl LateAudioCopy {
    fn observe(&mut self, key: PacketKey, delay: Duration, now: Micros) {
        if key.ssrc != self.ssrc || self.matches.confirmed || self.next.is_none() {
            return;
        }
        let burst = super::MOVE_AUDIO_FRAME / 4;
        let immediate = deadline_after(self.at, burst);
        let frame_end = deadline_after(self.at, super::MOVE_AUDIO_FRAME);
        let bunched = match self.matches.since {
            None if now <= immediate => delay <= burst,
            None => delay.is_zero() && now <= frame_end,
            Some(first) if self.matches.copies == 1 && first > immediate => {
                delay.is_zero() && now <= frame_end && now <= deadline_after(first, burst)
            }
            Some(_) => true,
        };
        let interrupted = self
            .matches
            .last
            .is_some_and(|last| now >= deadline_after(last, MOVE_AUDIO_MATCH / 2));
        if self.next != Some(key.sequence)
            || !bunched
            || interrupted
            || delay > super::MOVE_AUDIO_FRAME
        {
            self.next = None;
            return;
        }
        self.matches.observe(now);
        self.next = Some(key.sequence.wrapping_add(1));
    }
}

pub(crate) struct ReceiveMerge {
    seen: HashMap<SeenKey, Seen>,
    order: VecDeque<(Micros, SeenKey)>,
    tracks: BTreeMap<u32, Track>,
    switched: Vec<u32>,
    delay: [DelayBucket; DELAY_BUCKETS],
    delay_matches: DelayMatches,
    late_batch: Vec<LateAudioCopy>,
    audio_matched: BTreeMap<u32, u32>,
    matched_span: Option<(Micros, Micros)>,
    last_audio_at: Option<Micros>,
    audio_runs: BTreeMap<u32, AudioRun>,
    audio_lost_settled: u64,
    target_audio_at: Option<Micros>,
    held: BTreeMap<u32, HeldStream>,
    unheld: BTreeSet<u32>,
}

#[derive(Clone, Copy)]
struct LostRun {
    end: u64,
    revealed_at: Micros,
}

impl LostRun {
    fn counted(&self, start: u64, from: Option<Micros>) -> Option<u64> {
        from.is_some_and(|from| self.revealed_at >= from)
            .then_some(self.end - start)
    }
}

#[derive(Clone, Copy)]
struct PathMark {
    highest: u64,
    at: Micros,
    stale: bool,
}

impl PathMark {
    fn jumped(&self, sequence: u16, now: Micros) -> bool {
        let step = sequence.wrapping_sub(self.highest as u16) as i16;
        let distance = u64::from(step.unsigned_abs());
        if step > 0 {
            frames(distance - 1) > lateness(now, self.at, 0) + AUDIO_PLAYABLE_LATE
        } else {
            lateness(now, self.at, distance) > AUDIO_PLAYABLE_LATE
        }
    }
}

struct QuietMicTail {
    last: u64,
    timestamp: u32,
    frames: u8,
}

struct AudioRun {
    quiet_tail: Option<QuietMicTail>,
    highest: u64,
    highest_at: Micros,
    lost: BTreeMap<u64, LostRun>,
    restart: Option<u16>,
    paths: [Option<PathMark>; 2],
    primary_at: Option<Micros>,
    moving_first: Option<u64>,
    moving_at: Option<Micros>,
}

fn path_slot(role: PathRole) -> usize {
    match role {
        PathRole::Primary => 0,
        PathRole::Moving | PathRole::Link(_) => 1,
    }
}

fn frames(count: u64) -> Duration {
    super::MOVE_AUDIO_FRAME.saturating_mul(u32::try_from(count).unwrap_or(u32::MAX))
}

fn lateness(now: Micros, anchor_at: Micros, behind_anchor: u64) -> Duration {
    now.checked_duration_since(anchor_at)
        .unwrap_or(Duration::ZERO)
        .saturating_add(frames(behind_anchor))
}

impl AudioRun {
    fn starting_at(sequence: u16, now: Micros) -> Self {
        Self {
            quiet_tail: None,
            highest: AUDIO_SEQUENCE_ORIGIN + u64::from(sequence),
            highest_at: now,
            lost: BTreeMap::new(),
            restart: None,
            paths: [None; 2],
            primary_at: None,
            moving_first: None,
            moving_at: None,
        }
    }

    fn placed(&mut self, role: PathRole, sequence: u16, now: Micros) -> bool {
        let slot = &mut self.paths[path_slot(role)];
        match *slot {
            Some(mark) if mark.stale => {
                if !mark.jumped(sequence, now) {
                    return false;
                }
                *slot = None;
                true
            }
            Some(_) | None => true,
        }
    }

    fn heard_on(&mut self, role: PathRole, sequence: u16, now: Micros) {
        let at = self.extend(sequence);
        let slot = &mut self.paths[path_slot(role)];
        if slot.is_none_or(|mark| at > mark.highest) {
            *slot = Some(PathMark {
                highest: at,
                at: now,
                stale: false,
            });
        }
        match role {
            PathRole::Primary => self.primary_at = Some(now),
            PathRole::Moving | PathRole::Link(_) => {
                self.moving_first = Some(self.moving_first.map_or(at, |first| first.min(at)));
                self.moving_at.get_or_insert(now);
            }
        }
    }

    fn uncovered_until(&self, matched: bool) -> Option<Micros> {
        let primary_highest = self.paths[path_slot(PathRole::Primary)]
            .filter(|mark| !mark.stale)
            .map(|mark| mark.highest);
        let covered = match (self.moving_first, primary_highest) {
            (Some(first), Some(highest)) => highest + 1 >= first,
            (Some(_) | None, _) => false,
        };
        if covered {
            return None;
        }
        let since = match self.moving_first {
            None => self.primary_at,
            Some(_) => self.primary_at.or(self.moving_at),
        };
        let window = if matched
            && self.moving_first.is_none()
            && self.lost.is_empty()
            && self.restart.is_none()
            && self.quiet_tail.as_ref().is_some_and(|tail| {
                tail.frames >= 3 && Some(tail.last) == primary_highest && tail.last == self.highest
            }) {
            Duration::from_millis(400)
        } else {
            MOVE_AUDIO_FLOWING_WINDOW
        };
        since.map(|at| deadline_after(at, window))
    }

    fn extend(&self, sequence: u16) -> u64 {
        let step = sequence.wrapping_sub(self.highest as u16) as i16;
        self.highest.wrapping_add_signed(i64::from(step))
    }

    fn note(
        &mut self,
        role: PathRole,
        sequence: u16,
        red_copy: bool,
        now: Micros,
        counted_from: Option<Micros>,
    ) -> Option<u64> {
        let own_jumped = self.paths[path_slot(role)].is_some_and(|mark| mark.jumped(sequence, now));
        let at = self.extend(sequence);
        let mut settled = None;
        if at > self.highest {
            self.restart = None;
            let skipped = at - self.highest - 1;
            if own_jumped
                && frames(skipped) > lateness(now, self.highest_at, 0) + AUDIO_PLAYABLE_LATE
            {
                settled = Some(self.restart_at(role, sequence, now, counted_from));
            } else {
                if skipped > 0 {
                    self.lost.insert(
                        self.highest + 1,
                        LostRun {
                            end: at,
                            revealed_at: now,
                        },
                    );
                }
                self.highest = at;
                self.highest_at = now;
            }
        } else if !self.recover(at, now)
            && own_jumped
            && lateness(now, self.highest_at, self.highest - at) > AUDIO_PLAYABLE_LATE
        {
            if self.restart != Some(sequence.wrapping_sub(1)) {
                self.restart = Some(sequence);
                return None;
            }
            settled = Some(self.restart_at(role, sequence, now, counted_from));
        }
        if red_copy {
            let copy = self.extend(sequence).saturating_sub(AUDIO_RED_DISTANCE);
            self.recover(copy, now);
        }
        if self.lost.len() > AUDIO_LOST_RUNS_MAX
            && let Some((start, run)) = self.lost.pop_first()
        {
            settled = settled.max(run.counted(start, counted_from));
        }
        settled
    }

    fn restart_at(
        &mut self,
        role: PathRole,
        sequence: u16,
        now: Micros,
        counted_from: Option<Micros>,
    ) -> u64 {
        let longest = self.longest_lost(counted_from);
        let other = 1 - path_slot(role);
        let kept = self.paths[other].map(|mark| PathMark {
            stale: true,
            ..mark
        });
        let primary_at = self.primary_at;
        *self = Self::starting_at(sequence, now);
        self.paths[other] = kept;
        self.primary_at = primary_at;
        longest
    }

    fn recover(&mut self, at: u64, now: Micros) -> bool {
        let Some((&start, &run)) = self.lost.range(..=at).next_back() else {
            return false;
        };
        if at >= run.end || lateness(now, run.revealed_at, run.end - at) > AUDIO_PLAYABLE_LATE {
            return false;
        }
        self.lost.remove(&start);
        if start < at {
            self.lost.insert(start, LostRun { end: at, ..run });
        }
        if at + 1 < run.end {
            self.lost.insert(at + 1, run);
        }
        true
    }

    fn longest_lost(&self, counted_from: Option<Micros>) -> u64 {
        self.lost
            .iter()
            .filter_map(|(&start, run)| run.counted(start, counted_from))
            .max()
            .unwrap_or(0)
    }
}

impl ReceiveMerge {
    pub(crate) fn new() -> Self {
        Self {
            seen: HashMap::with_capacity(1_024),
            order: VecDeque::with_capacity(1_024),
            tracks: BTreeMap::new(),
            switched: Vec::new(),
            delay: [DelayBucket::default(); DELAY_BUCKETS],
            delay_matches: DelayMatches::default(),
            late_batch: Vec::new(),
            audio_matched: BTreeMap::new(),
            matched_span: None,
            last_audio_at: None,
            audio_runs: BTreeMap::new(),
            audio_lost_settled: 0,
            target_audio_at: None,
            held: BTreeMap::new(),
            unheld: BTreeSet::new(),
        }
    }

    fn expire(&mut self, now: Micros) {
        while let Some(&(at, key)) = self.order.front() {
            let old = deadline_after(at, MOVE_DEDUPE_WINDOW) <= now
                || self.order.len() > MOVE_DEDUPE_ENTRIES_MAX;
            if !old {
                break;
            }
            self.order.pop_front();
            if self.seen.get(&key).is_some_and(|seen| seen.at == at) {
                self.seen.remove(&key);
            }
        }
    }

    pub(crate) fn decide(
        &mut self,
        role: PathRole,
        key: PacketKey,
        rtx: bool,
        class: MediaClass,
        now: Micros,
    ) -> Verdict {
        self.expire(now);
        let video_ssrc = match class {
            MediaClass::Video { media_ssrc } => Some(media_ssrc),
            MediaClass::Audio | MediaClass::Other => None,
        };
        if let Some(media_ssrc) = video_ssrc {
            let track = self.tracks.entry(media_ssrc).or_default();
            if role == PathRole::Moving && !rtx && track.note_target(key.sequence, now) {
                self.switched.push(media_ssrc);
            }
            if !track.accepts(role) {
                return Verdict::Withheld;
            }
        }
        if class == MediaClass::Audio {
            if role == PathRole::Moving {
                self.target_audio_at.get_or_insert(now);
            }
            if !rtx && self.holds(role, key) {
                let held = self.held.entry(key.ssrc).or_insert(HeldStream {
                    first: key.sequence,
                    since: now,
                    caught_up: false,
                    packets: Vec::new(),
                });
                if !sequence_at_or_after(key.sequence, held.first) {
                    held.first = key.sequence;
                }
                return Verdict::Held;
            }
        }
        if class == MediaClass::Audio
            && role == PathRole::Primary
            && !rtx
            && let Some(held) = self.held.get_mut(&key.ssrc)
            && sequence_at_or_after(key.sequence, held.first.wrapping_sub(1))
        {
            held.caught_up = true;
            if sequence_at_or_after(key.sequence, held.first.wrapping_add(1)) {
                return Verdict::Held;
            }
        }
        let seen_key = SeenKey {
            ssrc: key.ssrc,
            sequence: key.sequence,
            rtx,
        };
        if let Some(first) = self.seen.get_mut(&seen_key) {
            if first.role == role {
                return Verdict::Duplicate;
            }
            if first.hash != key.hash {
                if let Some(media_ssrc) = video_ssrc {
                    self.end_source(media_ssrc, now);
                }
                return Verdict::Mismatch { video_ssrc };
            }
            if class == MediaClass::Audio {
                if first.matched {
                    return Verdict::Duplicate;
                }
                first.matched = true;
                if let Some(run) = self.audio_runs.get_mut(&key.ssrc)
                    && run.placed(role, key.sequence, now)
                {
                    run.heard_on(role, key.sequence, now);
                }
                *self.audio_matched.entry(key.ssrc).or_default() += 1;
                self.matched_span = Some(match self.matched_span {
                    Some((first, _)) => (first, now),
                    None => (now, now),
                });
                let late_us = match role {
                    PathRole::Moving | PathRole::Link(_) => now.0.saturating_sub(first.at.0),
                    PathRole::Primary => 0,
                };
                self.note_delay(key, late_us, now);
            }
            return Verdict::Duplicate;
        }
        self.seen.insert(
            seen_key,
            Seen {
                at: now,
                hash: key.hash,
                role,
                matched: false,
            },
        );
        self.order.push_back((now, seen_key));
        match class {
            MediaClass::Audio => self.note_audio(role, &key, now),
            MediaClass::Video { media_ssrc } if role == PathRole::Primary && !rtx => {
                if let Some(track) = self.tracks.get_mut(&media_ssrc) {
                    track.last_source_at = Some(now);
                }
            }
            MediaClass::Video { .. } | MediaClass::Other => {}
        }
        Verdict::Deliver
    }

    fn holds(&self, role: PathRole, key: PacketKey) -> bool {
        if self.unheld.contains(&key.ssrc) {
            return false;
        }
        let run = self.audio_runs.get(&key.ssrc);
        if role == PathRole::Moving && (self.held.contains_key(&key.ssrc) || run.is_none()) {
            return true;
        }
        if !key.red_copy {
            return false;
        }
        let Some(run) = run else {
            return key.sequence != 0;
        };
        let distance = key.sequence.wrapping_sub(run.highest as u16);
        let missing = u64::from(distance).saturating_sub(1);
        missing > AUDIO_RED_DISTANCE && frames(missing) <= super::MOVE_OLD_PATH_LAG_MAX
    }

    pub(crate) fn keep_held(&mut self, role: PathRole, key: &PacketKey, bytes: &[u8]) {
        let held = self
            .held
            .get_mut(&key.ssrc)
            .expect("a held verdict opens its stream");
        held.packets.push(HeldPacket {
            role,
            bytes: bytes.to_vec(),
            sequence: key.sequence,
            hash: key.hash,
        });
        assert!(held.packets.len() <= AUDIO_HELD_PACKETS_MAX);
    }

    pub(crate) fn take_released(&mut self, now: Micros, all: bool, out: &mut Vec<HeldPacket>) {
        let due: Vec<u32> = self
            .held
            .iter()
            .filter(|(_, held)| all || held.due(now))
            .map(|(&ssrc, _)| ssrc)
            .collect();
        for ssrc in due {
            let mut held = self.held.remove(&ssrc).expect("a due stream is held");
            let first = held.first;
            held.packets
                .sort_by_key(|packet| packet.sequence.wrapping_sub(first));
            self.unheld.insert(ssrc);
            out.append(&mut held.packets);
        }
    }

    pub(crate) fn held_until(&self) -> Option<Micros> {
        self.held
            .values()
            .map(|held| deadline_after(held.since, super::MOVE_OLD_PATH_LAG_MAX))
            .min()
    }

    fn note_audio(&mut self, role: PathRole, key: &PacketKey, now: Micros) {
        let run = self
            .audio_runs
            .entry(key.ssrc)
            .or_insert_with(|| AudioRun::starting_at(key.sequence, now));
        self.last_audio_at = Some(now);
        if !run.placed(role, key.sequence, now) {
            return;
        }
        let settled = run.note(role, key.sequence, key.red_copy, now, self.target_audio_at);
        run.heard_on(role, key.sequence, now);
        if let Some(frames) = settled {
            self.audio_lost_settled = self.audio_lost_settled.max(frames);
        }
    }

    fn note_delay(&mut self, key: PacketKey, late_us: u64, now: Micros) {
        let index = (now.0 / DELAY_BUCKET.as_micros() as u64) as usize % DELAY_BUCKETS;
        let bucket = &mut self.delay[index];
        let fresh = bucket.started.is_some_and(|started| {
            now.checked_duration_since(started)
                .is_some_and(|age| age < DELAY_BUCKET)
        });
        if !fresh {
            *bucket = DelayBucket {
                started: Some(now),
                ..DelayBucket::default()
            };
        }
        let opening = self
            .matched_span
            .is_some_and(|(first, _)| now < deadline_after(first, super::MOVE_AUDIO_FRAME));
        if !opening {
            self.delay_matches.observe(now);
        }
        let delay = Duration::from_micros(late_us);
        if let Some(copy) = self
            .late_batch
            .iter_mut()
            .find(|copy| copy.ssrc == key.ssrc)
        {
            copy.observe(key, delay, now);
        }
        if delay > super::MOVE_AUDIO_FRAME && delay <= super::MOVE_AUDIO_FRAME * 2 {
            if opening {
                bucket.opening_us = bucket.opening_us.max(late_us);
                return;
            }
            let bunched = self
                .late_batch
                .first()
                .is_none_or(|first| now <= deadline_after(first.at, super::MOVE_AUDIO_FRAME / 4));
            if bunched
                && self.late_batch.len() < LATE_BATCH_STREAMS_MAX
                && !self.late_batch.iter().any(|copy| copy.ssrc == key.ssrc)
            {
                self.late_batch.push(LateAudioCopy {
                    ssrc: key.ssrc,
                    next: Some(key.sequence.wrapping_add(1)),
                    at: now,
                    matches: DelayMatches::default(),
                });
                bucket.batch_us = bucket.batch_us.max(late_us);
                return;
            }
        }
        bucket.max_us = bucket.max_us.max(late_us);
    }

    fn end_source(&mut self, media_ssrc: u32, now: Micros) {
        let track = self.tracks.entry(media_ssrc).or_default();
        track.source_ended = true;
        track.requested = true;
        if track.check_delivered(now) {
            self.switched.push(media_ssrc);
        }
    }

    pub(crate) fn target_keyframe(&mut self, ssrc: u32, last_sequence: u16, now: Micros) {
        if let Some(track) = self.tracks.get_mut(&ssrc)
            && track.note_target(last_sequence, now)
        {
            self.switched.push(ssrc);
        }
    }

    pub(crate) fn request(&mut self, ssrcs: &[u32]) {
        for &ssrc in ssrcs {
            self.tracks.entry(ssrc).or_default().requested = true;
        }
    }

    pub(crate) fn request_heard(&mut self, heard: &[(u32, Micros)]) {
        for &(ssrc, at) in heard {
            let track = self.tracks.entry(ssrc).or_default();
            track.requested = true;
            track.last_source_at = track.last_source_at.max(Some(at));
        }
    }

    fn stalls_at(track: &Track) -> Option<Micros> {
        let continuous = track
            .switch
            .is_some_and(|(_, mode)| mode == MoveSwitchMode::Continuous);
        if !track.requested || track.delivered || continuous {
            return None;
        }
        track
            .last_source_at
            .map(|at| deadline_after(at, MOVE_TRACK_STALLED_WINDOW))
    }

    pub(crate) fn end_stalled(&mut self, now: Micros) {
        let stalled: Vec<u32> = self
            .tracks
            .iter()
            .filter(|(_, track)| Self::stalls_at(track).is_some_and(|at| now >= at))
            .map(|(&ssrc, _)| ssrc)
            .collect();
        for ssrc in stalled {
            self.end_source(ssrc, now);
        }
    }

    pub(crate) fn next_stall(&self) -> Option<Micros> {
        self.tracks.values().filter_map(Self::stalls_at).min()
    }

    pub(crate) fn switch_track(
        &mut self,
        ssrc: u32,
        first_seq: u16,
        mode: MoveSwitchMode,
        now: Micros,
    ) {
        let track = self.tracks.entry(ssrc).or_default();
        track.requested = true;
        track.switch = Some((first_seq, mode));
        if track.check_delivered(now) {
            self.switched.push(ssrc);
        }
    }

    pub(crate) fn force_tracks(&mut self, now: Micros) {
        let requested: Vec<u32> = self
            .tracks
            .iter()
            .filter(|(_, track)| track.requested && !track.delivered)
            .map(|(&ssrc, _)| ssrc)
            .collect();
        for ssrc in requested {
            self.end_source(ssrc, now);
        }
    }

    pub(crate) fn forget_track(&mut self, ssrc: u32) {
        self.tracks.remove(&ssrc);
        if let Some(run) = self.audio_runs.remove(&ssrc) {
            self.audio_lost_settled = self
                .audio_lost_settled
                .max(run.longest_lost(self.target_audio_at));
        }
        self.audio_matched.remove(&ssrc);
        if let Some(copy) = self.late_batch.iter_mut().find(|copy| copy.ssrc == ssrc) {
            copy.next = None;
        }
    }

    pub(crate) fn take_switched(&mut self) -> std::vec::Drain<'_, u32> {
        self.switched.drain(..)
    }

    pub(crate) fn switched_to_target(&self, media_ssrc: u32) -> bool {
        self.tracks
            .get(&media_ssrc)
            .is_some_and(|track| track.switch.is_some() || track.source_ended)
    }

    pub(crate) fn all_requested_delivered(&self) -> bool {
        self.tracks
            .values()
            .filter(|track| track.requested)
            .all(|track| track.delivered)
    }

    pub(crate) fn extra_delay(&self, now: Micros) -> Option<Duration> {
        let horizon = DELAY_BUCKET * DELAY_BUCKETS as u32;
        let caught_up = self.late_batch.iter().all(|copy| copy.matches.confirmed);
        self.delay
            .iter()
            .filter(|bucket| {
                bucket.started.is_some_and(|started| {
                    now.checked_duration_since(started)
                        .is_some_and(|age| age < horizon)
                })
            })
            .map(|bucket| {
                let mut peak = bucket.max_us;
                if !self.delay_matches.confirmed {
                    peak = peak.max(bucket.opening_us);
                }
                if !caught_up {
                    peak = peak.max(bucket.batch_us);
                }
                peak
            })
            .max()
            .map(Duration::from_micros)
    }

    pub(crate) fn audio_matched(&self) -> Duration {
        let Some((first, last)) = self.matched_span else {
            return Duration::ZERO;
        };
        let copies = self.audio_matched.values().copied().sum::<u32>();
        let span = last.checked_duration_since(first).unwrap_or(Duration::ZERO);
        (super::MOVE_AUDIO_FRAME * copies).min(span + super::MOVE_AUDIO_FRAME)
    }

    pub(crate) fn matched_pause_at(&self) -> Option<Micros> {
        let (first, last) = self.matched_span?;
        if !self.held.is_empty()
            || self.audio_lost_settled != 0
            || self.audio_runs.values().any(|run| {
                run.restart.is_some()
                    || !run.lost.is_empty()
                    || run.paths.iter().any(|path| {
                        path.is_none_or(|mark| mark.stale || mark.highest != run.highest)
                    })
            })
        {
            return None;
        }
        let quiet_at = deadline_after(last.max(self.last_audio_at?), MOVE_AUDIO_MATCH / 2);
        Some(quiet_at.max(deadline_after(first, MOVE_AUDIO_MATCH)))
    }

    pub(crate) fn quiet_spurt_at(&self) -> Option<Micros> {
        let span = self.audio_matched();
        if !(super::MOVE_AUDIO_FRAME * 2..MOVE_AUDIO_MATCH).contains(&span) {
            return None;
        }
        let (_, last) = self.matched_span?;
        let quiet_at = deadline_after(last.max(self.last_audio_at?), MOVE_AUDIO_MATCH);
        Some(quiet_at.max(self.matched_pause_at()?))
    }

    pub(crate) fn audio_flowing(&self, now: Micros) -> bool {
        self.last_audio_at
            .is_some_and(|last| now < deadline_after(last, MOVE_AUDIO_FLOWING_WINDOW))
    }

    pub(crate) fn audio_gap(&self) -> Duration {
        let longest = self
            .audio_runs
            .values()
            .map(|run| run.longest_lost(self.target_audio_at))
            .fold(self.audio_lost_settled, u64::max);
        super::MOVE_AUDIO_FRAME * u32::try_from(longest).unwrap_or(u32::MAX)
    }

    pub(crate) fn heard_before(&mut self, ssrc: u32, sequence: u16, at: Micros) {
        let mut run = AudioRun::starting_at(sequence, at);
        run.heard_on(PathRole::Primary, sequence, at);
        self.audio_runs.insert(ssrc, run);
    }

    pub(crate) fn delivered_mic(&mut self, ssrc: u32, sequence: u16, timestamp: u32, quiet: bool) {
        let Some(run) = self.audio_runs.get_mut(&ssrc) else {
            return;
        };
        let previous = run.quiet_tail.take();
        if !quiet || run.moving_first.is_some() {
            return;
        }
        let last = run.extend(sequence);
        let frames = previous
            .filter(|prior| {
                prior.last + 1 == last
                    && prior.timestamp.wrapping_add(AUDIO_FRAME_TIMESTAMP_STEP) == timestamp
            })
            .map_or(1, |prior| prior.frames.saturating_add(1));
        run.quiet_tail = Some(QuietMicTail {
            last,
            timestamp,
            frames,
        });
    }

    pub(crate) fn audio_unsettled_until(&self, now: Micros) -> Option<Micros> {
        let matched = self.audio_matched() >= MOVE_AUDIO_MATCH;
        let held = self.held.iter().filter_map(|(ssrc, held)| {
            let run = self.audio_runs.get(ssrc);
            if run.is_some_and(|run| held.matched_after_pause(run)) {
                return None;
            }
            let until = deadline_after(held.since, super::MOVE_OLD_PATH_LAG_MAX);
            Some(
                run.and_then(|run| run.uncovered_until(false))
                    .map_or(until, |due| due.max(until)),
            )
        });
        self.audio_runs
            .iter()
            .filter(|(ssrc, _)| !self.held.contains_key(ssrc))
            .filter_map(|(_, run)| run.uncovered_until(matched))
            .chain(held)
            .max()
            .filter(|&until| until > now)
    }

    pub(crate) fn video_gap(&self) -> Option<Duration> {
        self.tracks.values().filter_map(Track::gap).max()
    }
}
