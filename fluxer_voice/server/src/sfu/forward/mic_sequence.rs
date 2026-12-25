// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;

use super::Channel;

const DROP_RUNS_MAX: usize = 32;
const MIC_SEQUENCES_SLACK: usize = 16;
const SERIAL_HALF: u16 = 1 << 15;
const SERIAL_SPAN: u64 = 1 << 16;
const EXTENDED_BASE: u64 = 1 << 32;
const JUMP_MAX: u64 = SERIAL_HALF as u64 - 1;
const HELD_OFFSET_MAX: u64 = 1 << 12;
const OPUS_FRAME_TICKS: u32 = 960;

const _: () = assert!(DROP_RUNS_MAX > 1);
const _: () = assert!(HELD_OFFSET_MAX < JUMP_MAX);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct DropRun {
    start: u64,
    end: u64,
    skipped: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Forwarded {
    egress: u64,
    timestamp: u32,
}

#[derive(Debug, Default)]
pub(super) struct MicSequence {
    newest: Option<u64>,
    floor: u64,
    base_skipped: u64,
    runs: VecDeque<DropRun>,
    last: Option<Forwarded>,
}

fn pause_frames(from: u32, to: u32) -> u64 {
    let elapsed = to.wrapping_sub(from);
    if elapsed >= 1 << 31 {
        return 0;
    }
    u64::from(elapsed / OPUS_FRAME_TICKS)
}

impl MicSequence {
    fn extend(&self, sequence: u16) -> u64 {
        let Some(newest) = self.newest else {
            return EXTENDED_BASE + u64::from(sequence);
        };
        let delta = sequence.wrapping_sub(newest as u16);
        let extended = if delta < SERIAL_HALF {
            newest + u64::from(delta)
        } else {
            newest - u64::from(delta.wrapping_neg())
        };
        assert!(extended >= u64::from(u16::MAX));
        extended
    }

    fn skipped(&self) -> u64 {
        self.runs
            .back()
            .map_or(self.base_skipped, |run| run.skipped)
    }

    pub(super) fn forward(&mut self, sequence: u16, timestamp: u32, marker: bool) -> Option<u16> {
        let extended = self.extend(sequence);
        if extended < self.floor {
            return None;
        }
        let mut skipped = self.base_skipped;
        for run in self.runs.iter().rev() {
            if extended >= run.end {
                skipped = run.skipped;
                break;
            }
            if extended >= run.start {
                return None;
            }
        }
        if self.newest.is_none_or(|newest| extended > newest) {
            self.newest = Some(extended);
            skipped = self.release(extended, skipped, timestamp, marker);
        }
        assert!(extended >= skipped);
        let egress = extended - skipped;
        if self
            .last
            .is_some_and(|last| last.egress > egress + JUMP_MAX)
        {
            return None;
        }
        if self.last.is_none_or(|last| egress > last.egress) {
            self.last = Some(Forwarded { egress, timestamp });
        }
        Some(egress as u16)
    }

    fn release(&mut self, extended: u64, skipped: u64, timestamp: u32, marker: bool) -> u64 {
        let offset = skipped % SERIAL_SPAN;
        if offset == 0 {
            return skipped;
        }
        let released = match self.last {
            None => offset,
            Some(last) => {
                assert!(extended - skipped > last.egress);
                let held_jump = extended - skipped - last.egress;
                let absorbed = if marker {
                    pause_frames(last.timestamp, timestamp)
                        .saturating_sub(held_jump + 1)
                        .min(offset)
                } else {
                    0
                };
                let wanted = if offset - absorbed > HELD_OFFSET_MAX {
                    offset
                } else {
                    absorbed
                };
                wanted.min(JUMP_MAX.saturating_sub(held_jump))
            }
        };
        if released == 0 {
            return skipped;
        }
        let skipped = skipped - released;
        self.push_run(DropRun {
            start: extended,
            end: extended,
            skipped,
        });
        skipped
    }

    pub(super) fn stop(&mut self, sequence: u16) {
        let extended = self.extend(sequence);
        if self.newest.is_some_and(|newest| extended <= newest) {
            return;
        }
        self.newest = Some(extended);
        let skipped = self.skipped() + 1;
        if let Some(run) = self.runs.back_mut()
            && run.end == extended
        {
            run.end = extended + 1;
            run.skipped = skipped;
            return;
        }
        self.push_run(DropRun {
            start: extended,
            end: extended + 1,
            skipped,
        });
    }

    fn push_run(&mut self, run: DropRun) {
        assert!(run.start <= run.end);
        self.runs.push_back(run);
        if self.runs.len() > DROP_RUNS_MAX {
            let oldest = self
                .runs
                .pop_front()
                .expect("a full drop run list has an oldest run");
            self.floor = oldest.end;
            self.base_skipped = oldest.skipped;
        }
        assert!(self.runs.len() <= DROP_RUNS_MAX);
    }
}

impl Channel {
    pub(super) fn mic_sequence(&mut self, ssrc: u32) -> Option<&mut MicSequence> {
        assert!(ssrc != 0);
        let sequences = &mut self.tracking.mic_sequences;
        if self.span.is_some() || self.remote.is_some() {
            assert!(sequences.is_empty());
            return None;
        }
        if !sequences.contains_key(&ssrc)
            && sequences.len() >= self.sessions.session_count() + MIC_SEQUENCES_SLACK
        {
            let sessions = &self.sessions;
            sequences.retain(|ssrc, _| sessions.get_by_ssrc(*ssrc).is_some());
        }
        Some(sequences.entry(ssrc).or_default())
    }

    pub(super) fn forget_departed_mic_sequences(&mut self) {
        let sessions = &self.sessions;
        self.tracking
            .mic_sequences
            .retain(|ssrc, _| sessions.get_by_ssrc(*ssrc).is_some());
    }
}
