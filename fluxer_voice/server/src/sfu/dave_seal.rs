// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::video_inspect::dave_nonce_serial_newer;

use crate::sfu::session::TrackSource;
use crate::sfu::session_table::SessionHandle;

pub const DAVE_SEAL_REORDER_FRAMES: u32 = 512;
pub const DAVE_SEAL_RESTART_NONCE_MAX: u32 = 32;
pub const DAVE_SEAL_HOLD_MAX: Duration = Duration::from_secs(2);

const DAVE_SEAL_LANES: usize = 2;

fn nonce_distance(a: u32, b: u32) -> u32 {
    a.wrapping_sub(b).min(b.wrapping_sub(a))
}

fn lane_index(source: TrackSource) -> usize {
    match source {
        TrackSource::Mic => 0,
        TrackSource::Camera => 1,
        TrackSource::ScreenVideo | TrackSource::ScreenAudio | TrackSource::Rtx => {
            unreachable!("only call group lanes run on the call seal clock")
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DaveSealFrame {
    pub ssrc: u32,
    pub timestamp: u32,
    pub nonce: u32,
}

impl DaveSealFrame {
    const fn same_frame(self, other: Self) -> bool {
        self.ssrc == other.ssrc && self.timestamp == other.timestamp
    }

    const fn captured_after(self, other: Self) -> bool {
        let distance = self.timestamp.wrapping_sub(other.timestamp);
        self.ssrc == other.ssrc && distance != 0 && distance < 1 << 31
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct DaveSealLane {
    last: Option<DaveSealFrame>,
    generation: u64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct DaveSealClock {
    lanes: [DaveSealLane; DAVE_SEAL_LANES],
    run_last: Option<u32>,
    previous: Option<u32>,
    restarted_at: Option<Instant>,
    began_at: Option<Instant>,
    generation: u64,
    packet_generation: u64,
    restart_unreported: bool,
    stream_frame: Option<(u32, u32, u64)>,
}

impl DaveSealClock {
    pub const fn observed(&self) -> bool {
        self.run_last.is_some()
    }

    pub const fn generation(&self) -> u64 {
        self.generation
    }

    pub const fn packet_generation(&self) -> u64 {
        self.packet_generation
    }

    pub fn lane_generation(&self, source: TrackSource) -> u64 {
        let lane = self.lanes[lane_index(source)];
        if lane.last.is_some() {
            lane.generation
        } else {
            self.generation
        }
    }

    pub fn began_since(&self, at: Instant) -> bool {
        self.began_at.is_some_and(|began| began >= at)
    }

    pub fn begin_packet(
        &mut self,
        source: TrackSource,
        ssrc: u32,
        timestamp: u32,
        keyframe_stream: bool,
    ) {
        self.packet_generation = match self.stream_frame {
            Some((frame_ssrc, frame_timestamp, generation))
                if keyframe_stream && frame_ssrc == ssrc && frame_timestamp == timestamp =>
            {
                generation
            }
            _ if source.sealed_by_call_group() => self.lane_generation(source),
            _ => self.generation,
        };
    }

    pub fn observe_stream_frame(
        &mut self,
        source: TrackSource,
        frame: DaveSealFrame,
        now: Instant,
    ) {
        let generation = self.observe(lane_index(source), frame, now);
        self.stream_frame = Some((frame.ssrc, frame.timestamp, generation));
    }

    pub fn observe_packet(&mut self, source: TrackSource, frame: DaveSealFrame, now: Instant) {
        let generation = self.observe(lane_index(source), frame, now);
        self.packet_generation = generation;
    }

    pub fn take_restart(&mut self) -> bool {
        std::mem::take(&mut self.restart_unreported)
    }

    fn observe(&mut self, index: usize, frame: DaveSealFrame, now: Instant) -> u64 {
        let first = self.run_last.is_none();
        let lane = self.lanes[index];
        assert!(lane.generation <= self.generation);
        let generation = match lane.last {
            None => self.enter_lane(index, frame, now),
            Some(last) if last.nonce == frame.nonce => {
                if last.same_frame(frame) {
                    lane.generation
                } else {
                    self.rewind(index, frame, now)
                }
            }
            Some(last) if dave_nonce_serial_newer(frame.nonce, last.nonce) => {
                self.advance(index, last, frame, now)
            }
            Some(last) => {
                let back = last.nonce.wrapping_sub(frame.nonce);
                let restart_pattern = back > DAVE_SEAL_REORDER_FRAMES
                    || (frame.nonce < DAVE_SEAL_RESTART_NONCE_MAX
                        && (frame.captured_after(last) || !self.young_lane(lane, last.nonce, now)));
                if restart_pattern {
                    self.rewind(index, frame, now)
                } else {
                    lane.generation
                }
            }
        };
        assert!(generation <= self.generation);
        assert!(self.lanes[index].generation <= self.generation);
        if first {
            assert!(self.run_last.is_some());
            self.began_at = Some(now);
        }
        generation
    }

    fn enter_lane(&mut self, index: usize, frame: DaveSealFrame, now: Instant) -> u64 {
        if self.run_last.is_some() && self.belongs_to_previous(frame.nonce, now) {
            assert!(self.generation > 0);
            let generation = self.generation - 1;
            self.lanes[index] = DaveSealLane {
                last: Some(frame),
                generation,
            };
            return generation;
        }
        self.adopt(index, frame)
    }

    fn advance(
        &mut self,
        index: usize,
        last: DaveSealFrame,
        frame: DaveSealFrame,
        now: Instant,
    ) -> u64 {
        let lane = self.lanes[index];
        if lane.generation == self.generation {
            if (frame.nonce.wrapping_sub(last.nonce) > DAVE_SEAL_REORDER_FRAMES
                || last.captured_after(frame))
                && self.belongs_to_previous(frame.nonce, now)
            {
                assert!(self.generation > 0);
                return self.generation - 1;
            }
            return self.adopt(index, frame);
        }
        if self.belongs_to_previous(frame.nonce, now) {
            self.lanes[index].last = Some(frame);
            return lane.generation;
        }
        self.adopt(index, frame)
    }

    fn rewind(&mut self, index: usize, frame: DaveSealFrame, now: Instant) -> u64 {
        let lane = self.lanes[index];
        if lane.generation == self.generation {
            return self.restart(index, frame, now);
        }
        if self.belongs_to_previous(frame.nonce, now) {
            return lane.generation;
        }
        self.adopt(index, frame)
    }

    fn adopt(&mut self, index: usize, frame: DaveSealFrame) -> u64 {
        self.lanes[index] = DaveSealLane {
            last: Some(frame),
            generation: self.generation,
        };
        self.run_last = Some(match self.run_last {
            Some(run_last) if !dave_nonce_serial_newer(frame.nonce, run_last) => run_last,
            _ => frame.nonce,
        });
        self.generation
    }

    fn restart(&mut self, index: usize, frame: DaveSealFrame, now: Instant) -> u64 {
        assert!(self.run_last.is_some());
        self.previous = self.run_last;
        self.run_last = Some(frame.nonce);
        self.restarted_at = Some(now);
        self.began_at = Some(now);
        self.generation = self
            .generation
            .checked_add(1)
            .expect("DAVE seal generation fits u64");
        self.restart_unreported = true;
        self.lanes[index] = DaveSealLane {
            last: Some(frame),
            generation: self.generation,
        };
        self.generation
    }

    fn recent_restart(&self, now: Instant) -> bool {
        self.restarted_at
            .is_some_and(|restarted| now.saturating_duration_since(restarted) < DAVE_SEAL_HOLD_MAX)
    }

    fn young_lane(&self, lane: DaveSealLane, last: u32, now: Instant) -> bool {
        lane.generation == self.generation
            && last < DAVE_SEAL_RESTART_NONCE_MAX
            && self.recent_restart(now)
    }

    fn belongs_to_previous(&self, nonce: u32, now: Instant) -> bool {
        if !self.recent_restart(now) {
            return false;
        }
        let Some(previous) = self.previous else {
            return false;
        };
        let to_previous = nonce_distance(nonce, previous);
        to_previous <= DAVE_SEAL_REORDER_FRAMES
            && self
                .run_last
                .is_none_or(|run_last| to_previous < nonce_distance(nonce, run_last))
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct DaveSealHold {
    required: u64,
    until: Instant,
    released: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DaveSealAdmit {
    pub forward: bool,
    pub sweep: bool,
}

impl DaveSealAdmit {
    pub const PASS: Self = Self {
        forward: true,
        sweep: false,
    };
    pub const HELD: Self = Self {
        forward: false,
        sweep: false,
    };
    pub const RELEASED: Self = Self {
        forward: true,
        sweep: true,
    };
}

#[derive(Debug, Default)]
pub struct DaveSealHolds {
    holds: HashMap<SessionHandle, DaveSealHold>,
    expires_at: Option<Instant>,
}

impl DaveSealHolds {
    pub fn is_empty(&self) -> bool {
        assert_eq!(self.holds.is_empty(), self.expires_at.is_none());
        self.holds.is_empty()
    }

    pub fn len(&self) -> usize {
        self.holds.len()
    }

    pub const fn expires_at(&self) -> Option<Instant> {
        self.expires_at
    }

    pub fn hold(&mut self, publisher: SessionHandle, required: u64, until: Instant) {
        assert!(required > 0);
        self.holds.insert(
            publisher,
            DaveSealHold {
                required,
                until,
                released: false,
            },
        );
        self.expires_at = Some(self.expires_at.map_or(until, |at| at.min(until)));
    }

    pub fn holds_back(&self, publisher: SessionHandle, now: Instant) -> bool {
        self.holds
            .get(&publisher)
            .is_some_and(|hold| !hold.released && now < hold.until)
    }

    pub fn expire(&mut self, now: Instant) -> bool {
        if self.expires_at.is_none_or(|at| now < at) {
            return false;
        }
        let mut unreleased = false;
        self.holds.retain(|_, hold| {
            let live = now < hold.until;
            unreleased |= !live && !hold.released;
            live
        });
        self.expires_at = self.holds.values().map(|hold| hold.until).min();
        assert!(self.expires_at.is_none_or(|at| now < at));
        unreleased
    }

    pub fn release(&mut self, publisher: SessionHandle, generation: u64, now: Instant) -> bool {
        let expired = self.expire(now);
        let released = match self.holds.get_mut(&publisher) {
            Some(hold) if !hold.released && generation >= hold.required => {
                hold.released = true;
                true
            }
            _ => false,
        };
        expired || released
    }

    pub fn admit(
        &mut self,
        publisher: SessionHandle,
        generation: u64,
        now: Instant,
    ) -> DaveSealAdmit {
        if self.holds.is_empty() {
            return DaveSealAdmit::PASS;
        }
        let sweep = self.expire(now);
        let Some(hold) = self.holds.get_mut(&publisher) else {
            return DaveSealAdmit {
                forward: true,
                sweep,
            };
        };
        assert!(now < hold.until);
        if generation < hold.required {
            return DaveSealAdmit {
                forward: false,
                sweep,
            };
        }
        if hold.released {
            return DaveSealAdmit {
                forward: true,
                sweep,
            };
        }
        hold.released = true;
        DaveSealAdmit::RELEASED
    }

    pub fn forget(&mut self, publisher: SessionHandle) {
        if self.holds.remove(&publisher).is_some() {
            self.expires_at = self.holds.values().map(|hold| hold.until).min();
        }
    }
}
