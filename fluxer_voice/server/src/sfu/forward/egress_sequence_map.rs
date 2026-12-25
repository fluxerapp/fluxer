// SPDX-License-Identifier: AGPL-3.0-or-later

pub(super) const SEQUENCE_SEGMENTS_MAX: usize = 32;
pub(super) const SERIAL_HALF: u16 = 1 << 15;
pub(super) const SEGMENT_HORIZON: u16 = 1 << 14;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct SequenceSegment {
    pub(super) ingress_from: u16,
    pub(super) offset: u16,
    pub(super) dropped: u16,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Slot {
    Egress(u16),
    Absorbed,
    Unmapped,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct SequenceSegments {
    segments: Vec<SequenceSegment>,
    bounded: bool,
}

pub(super) fn serial_at_or_after(value: u16, reference: u16) -> bool {
    value.wrapping_sub(reference) < SERIAL_HALF
}

pub(super) fn serial_after(value: u16, reference: u16) -> bool {
    value != reference && serial_at_or_after(value, reference)
}

fn run_start(segment: SequenceSegment) -> u16 {
    segment.ingress_from.wrapping_sub(segment.dropped)
}

impl SequenceSegments {
    pub(super) fn new(ingress_from: u16, offset: u16, bounded: bool) -> Self {
        let mut map = Self {
            segments: Vec::new(),
            bounded,
        };
        map.segments.push(SequenceSegment {
            ingress_from,
            offset,
            dropped: 0,
        });
        map
    }

    fn last(&self) -> SequenceSegment {
        let len = self.segments.len();
        assert!(len > 0);
        self.segments[len - 1]
    }

    pub(super) fn slot(&self, sequence: u16) -> Slot {
        let mut index = self.segments.len();
        assert!(index > 0);
        while index > 0 {
            let segment = self.segments[index - 1];
            if serial_at_or_after(sequence, segment.ingress_from) {
                return Slot::Egress(sequence.wrapping_add(segment.offset));
            }
            if serial_at_or_after(sequence, run_start(segment)) {
                return Slot::Absorbed;
            }
            index -= 1;
        }
        if self.bounded {
            return Slot::Unmapped;
        }
        Slot::Egress(sequence.wrapping_add(self.segments[0].offset))
    }

    pub(super) fn run_before(&self, sequence: u16) -> u16 {
        let mut index = self.segments.len();
        while index > 0 {
            let segment = self.segments[index - 1];
            if serial_at_or_after(sequence, segment.ingress_from) {
                return sequence.wrapping_sub(segment.ingress_from);
            }
            if serial_at_or_after(sequence, run_start(segment)) {
                return 0;
            }
            index -= 1;
        }
        0
    }

    pub(super) fn segment_ingress(&self, egress: u16) -> Option<u16> {
        let mut index = self.segments.len();
        while index > 0 {
            let segment = self.segments[index - 1];
            let ingress = egress.wrapping_sub(segment.offset);
            if serial_at_or_after(ingress, segment.ingress_from) {
                return Some(ingress);
            }
            index -= 1;
        }
        None
    }

    pub(super) fn ingress_sequence(&self, egress: u16) -> Option<u16> {
        if let Some(ingress) = self.segment_ingress(egress) {
            return Some(ingress);
        }
        if self.bounded {
            return None;
        }
        Some(egress.wrapping_sub(self.segments[0].offset))
    }

    pub(super) fn restart(&mut self, ingress_from: u16, offset: u16) {
        self.segments.clear();
        self.segments.push(SequenceSegment {
            ingress_from,
            offset,
            dropped: 0,
        });
        self.bounded = true;
    }

    pub(super) fn advance(&mut self, previous: u16, newest: u16) {
        let jump = newest.wrapping_sub(previous);
        assert!(jump > 0);
        assert!(jump < SERIAL_HALF);
        if jump >= SEGMENT_HORIZON {
            let offset = self.last().offset;
            self.restart(newest, offset);
            return;
        }
        self.retire(newest);
    }

    fn retire(&mut self, newest: u16) {
        let lowest = newest.wrapping_sub(SEGMENT_HORIZON - 1);
        while self.segments.len() > 1 && serial_at_or_after(lowest, run_start(self.segments[1])) {
            self.segments.remove(0);
            self.bounded = true;
        }
        let first = self.segments[0];
        if !serial_after(lowest, run_start(first)) {
            return;
        }
        self.segments[0] = if serial_after(first.ingress_from, lowest) {
            SequenceSegment {
                ingress_from: first.ingress_from,
                offset: first.offset,
                dropped: first.ingress_from.wrapping_sub(lowest),
            }
        } else {
            SequenceSegment {
                ingress_from: lowest,
                offset: first.offset,
                dropped: 0,
            }
        };
        self.bounded = true;
    }

    pub(super) fn drop_packet(&mut self, previous: u16, sequence: u16, same_frame: bool) {
        self.advance(previous, sequence);
        let last = self.last();
        if same_frame && last.dropped > 0 && serial_at_or_after(sequence, last.ingress_from) {
            self.absorb_through(sequence);
            return;
        }
        self.push_run(sequence, 1);
    }

    pub(super) fn absorb_through(&mut self, sequence: u16) {
        let index = self.segments.len() - 1;
        let segment = self.segments[index];
        assert!(segment.dropped > 0);
        assert!(serial_at_or_after(sequence, segment.ingress_from));
        let count = sequence.wrapping_sub(segment.ingress_from).wrapping_add(1);
        assert!(count < SERIAL_HALF);
        let dropped = segment.dropped.wrapping_add(count);
        assert!(dropped < SERIAL_HALF);
        self.segments[index] = SequenceSegment {
            ingress_from: sequence.wrapping_add(1),
            offset: segment.offset.wrapping_sub(count),
            dropped,
        };
    }

    fn push_run(&mut self, last_dropped: u16, count: u16) {
        assert!(count > 0);
        assert!(count < SERIAL_HALF);
        let offset = self.last().offset;
        if self.segments.len() >= SEQUENCE_SEGMENTS_MAX {
            self.segments.remove(0);
            self.bounded = true;
        }
        self.segments.push(SequenceSegment {
            ingress_from: last_dropped.wrapping_add(1),
            offset: offset.wrapping_sub(count),
            dropped: count,
        });
        assert!(self.segments.len() <= SEQUENCE_SEGMENTS_MAX);
    }

    pub(super) fn skip(&mut self, first: u16, resume: u16) {
        let count = resume.wrapping_sub(first);
        assert!(count < SERIAL_HALF);
        if count == 0 {
            return;
        }
        let last = self.last();
        assert!(serial_at_or_after(first, last.ingress_from));
        if count >= SEGMENT_HORIZON {
            let next_egress = first.wrapping_add(last.offset);
            self.restart(resume, next_egress.wrapping_sub(resume));
            return;
        }
        let newest = resume.wrapping_sub(1);
        if last.dropped > 0 && last.ingress_from == first {
            self.absorb_through(newest);
        } else {
            self.push_run(newest, count);
        }
        self.retire(newest);
    }
}
