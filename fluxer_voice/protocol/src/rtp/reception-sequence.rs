// SPDX-License-Identifier: AGPL-3.0-or-later

const SEQUENCE_REORDER_WINDOW: u16 = 0x8000;

const SEQUENCE_CYCLE: u64 = 1 << 16;

#[derive(Debug, Clone, Copy)]
pub(crate) struct SequenceLedger {
    base_sequence: u64,
    max_sequence: u16,
    max_timestamp: Option<u32>,
    pause_skipped: u64,
    last_pause_gap: Option<PauseGap>,
    last_jump: Option<SequenceJump>,
    cycles: u64,
    received: u64,
    expected_prior: u64,
    received_prior: u64,
}

#[derive(Debug, Clone, Copy)]
struct PauseGap {
    first: u64,
    end: u64,
}

#[derive(Debug, Clone, Copy)]
struct SequenceJump {
    before: u64,
    before_timestamp: u32,
    end: u64,
    reported: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct SequenceReport {
    pub expected: u64,
    pub received: u64,
    pub expected_interval: u64,
    pub received_interval: u64,
    pub extended_highest: u64,
}

impl SequenceLedger {
    pub(crate) fn new(sequence: u16, timestamp: Option<u32>) -> Self {
        Self {
            base_sequence: u64::from(sequence),
            max_sequence: sequence,
            max_timestamp: timestamp,
            pause_skipped: 0,
            last_pause_gap: None,
            last_jump: None,
            cycles: 0,
            received: 1,
            expected_prior: 0,
            received_prior: 0,
        }
    }

    pub(crate) fn observe(&mut self, sequence: u16, timestamp: u32) {
        self.received = self
            .received
            .checked_add(1)
            .expect("RTP reception packet count fits u64");
        self.update_sequence(sequence, timestamp);
    }

    pub(crate) fn observe_spurt_start(&mut self, sequence: u16, timestamp: u32, frame_ticks: u32) {
        assert!(frame_ticks > 0);
        self.skip_pause_gap(sequence, timestamp, frame_ticks);
        self.observe(sequence, timestamp);
    }

    pub(crate) fn report(&mut self) -> SequenceReport {
        let expected = self.expected();
        let expected_interval = expected
            .checked_sub(self.expected_prior)
            .expect("expected RTP packet count is monotonic");
        let received_interval = self
            .received
            .checked_sub(self.received_prior)
            .expect("received RTP packet count is monotonic");
        self.expected_prior = expected;
        self.received_prior = self.received;
        if let Some(jump) = self.last_jump {
            self.last_jump = Some(SequenceJump {
                reported: true,
                ..jump
            });
        }
        SequenceReport {
            expected,
            received: self.received,
            expected_interval,
            received_interval,
            extended_highest: self.extended_highest_sequence(),
        }
    }

    pub(crate) fn received(&self) -> u64 {
        self.received
    }

    pub(crate) fn expected(&self) -> u64 {
        self.extended_highest_sequence()
            .checked_sub(self.base_sequence)
            .expect("extended RTP sequence precedes base sequence")
            .checked_add(1)
            .expect("expected RTP packet count exhausted")
            .checked_sub(self.pause_skipped)
            .expect("skipped RTP packets lie inside the expected range")
    }

    pub(crate) fn extended_highest_sequence(&self) -> u64 {
        self.cycles
            .checked_add(u64::from(self.max_sequence))
            .expect("extended RTP sequence exhausted")
    }

    fn skip_pause_gap(&mut self, sequence: u16, timestamp: u32, frame_ticks: u32) {
        let Some(max_timestamp) = self.max_timestamp else {
            return;
        };
        let forward = sequence.wrapping_sub(self.max_sequence);
        if forward >= SEQUENCE_REORDER_WINDOW {
            self.skip_reordered_pause_gap(forward.wrapping_neg(), timestamp, frame_ticks);
            return;
        }
        if forward < 2 {
            return;
        }
        let highest = self.extended_highest_sequence();
        self.skip_gap(
            highest,
            max_timestamp,
            highest + u64::from(forward),
            timestamp,
            frame_ticks,
        );
    }

    fn skip_reordered_pause_gap(&mut self, backward: u16, timestamp: u32, frame_ticks: u32) {
        let Some(jump) = self.last_jump else {
            return;
        };
        let Some(extended) = self
            .extended_highest_sequence()
            .checked_sub(u64::from(backward))
        else {
            return;
        };
        if extended <= jump.before + 1 || extended >= jump.end {
            return;
        }
        if let Some(gap) = self.last_pause_gap
            && gap.end == jump.end
        {
            return;
        }
        self.last_jump = None;
        let skipped = self.skip_gap(
            jump.before,
            jump.before_timestamp,
            extended,
            timestamp,
            frame_ticks,
        );
        if jump.reported {
            self.expected_prior = self.expected_prior.saturating_sub(skipped);
        }
    }

    fn skip_gap(
        &mut self,
        before: u64,
        before_timestamp: u32,
        sequence: u64,
        timestamp: u32,
        frame_ticks: u32,
    ) -> u64 {
        assert!(sequence >= before + 2);
        let forward = sequence - before;
        let elapsed = timestamp.wrapping_sub(before_timestamp);
        if elapsed >= 1 << 31 || u64::from(elapsed / frame_ticks) <= forward {
            return 0;
        }
        let first = before + 1;
        let skipped = forward - 1;
        self.pause_skipped = self
            .pause_skipped
            .checked_add(skipped)
            .expect("skipped RTP packet count fits u64");
        self.last_pause_gap = Some(PauseGap {
            first,
            end: first + skipped,
        });
        skipped
    }

    fn update_sequence(&mut self, sequence: u16, timestamp: u32) {
        let forward = sequence.wrapping_sub(self.max_sequence);
        if forward == 0 {
            return;
        }
        if forward >= SEQUENCE_REORDER_WINDOW {
            self.extend_base_sequence(self.max_sequence.wrapping_sub(sequence));
            return;
        }
        let before = self.extended_highest_sequence();
        let before_timestamp = self.max_timestamp;
        if sequence < self.max_sequence {
            self.cycles = self
                .cycles
                .checked_add(SEQUENCE_CYCLE)
                .expect("extended RTP sequence cycle exhausted");
        }
        self.max_sequence = sequence;
        self.max_timestamp = Some(timestamp);
        if forward >= 2
            && let Some(before_timestamp) = before_timestamp
        {
            self.last_jump = Some(SequenceJump {
                before,
                before_timestamp,
                end: self.extended_highest_sequence(),
                reported: false,
            });
        }
    }

    fn extend_base_sequence(&mut self, backward: u16) {
        assert!(backward > 0 && backward <= SEQUENCE_REORDER_WINDOW);
        let backward = u64::from(backward);
        if self.extended_highest_sequence() < backward {
            self.shift_cycle();
        }
        let extended = self
            .extended_highest_sequence()
            .checked_sub(backward)
            .expect("late RTP sequence follows the shifted cycle");
        if extended < self.base_sequence {
            self.base_sequence = extended;
        }
        if self.pause_skipped > 0
            && let Some(gap) = self.last_pause_gap
            && gap.first <= extended
            && extended < gap.end
        {
            self.pause_skipped -= 1;
        }
    }

    fn shift_cycle(&mut self) {
        self.cycles = self
            .cycles
            .checked_add(SEQUENCE_CYCLE)
            .expect("extended RTP sequence cycle exhausted");
        self.base_sequence = self
            .base_sequence
            .checked_add(SEQUENCE_CYCLE)
            .expect("extended RTP base sequence exhausted");
        if let Some(gap) = self.last_pause_gap {
            self.last_pause_gap = Some(PauseGap {
                first: gap.first + SEQUENCE_CYCLE,
                end: gap.end + SEQUENCE_CYCLE,
            });
        }
        if let Some(jump) = self.last_jump {
            self.last_jump = Some(SequenceJump {
                before: jump.before + SEQUENCE_CYCLE,
                end: jump.end + SEQUENCE_CYCLE,
                ..jump
            });
        }
    }
}
