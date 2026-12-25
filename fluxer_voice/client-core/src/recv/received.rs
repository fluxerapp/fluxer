// SPDX-License-Identifier: AGPL-3.0-or-later

const RECEIVED_WINDOW: usize = 1_024;
const RECEIVED_WORDS: usize = RECEIVED_WINDOW / 64;

const _: () = assert!(RECEIVED_WINDOW.is_power_of_two());
const _: () = assert!(RECEIVED_WINDOW < 1 << 15);

#[derive(Debug, Clone)]
pub(crate) struct ReceivedWindow {
    highest: u16,
    bits: [u64; RECEIVED_WORDS],
}

impl ReceivedWindow {
    pub(crate) fn new(sequence: u16) -> Self {
        let mut window = Self {
            highest: sequence,
            bits: [0; RECEIVED_WORDS],
        };
        window.set(sequence);
        window
    }

    pub(crate) fn mark(&mut self, sequence: u16) {
        let ahead = sequence.wrapping_sub(self.highest) as i16;
        if ahead > 0 {
            let ahead = usize::from(ahead.unsigned_abs());
            if ahead >= RECEIVED_WINDOW {
                self.bits = [0; RECEIVED_WORDS];
            } else {
                for step in 1..=ahead {
                    let cleared = self
                        .highest
                        .wrapping_add(u16::try_from(step).expect("bounded step fits u16"));
                    self.clear(cleared);
                }
            }
            self.highest = sequence;
            self.set(sequence);
            return;
        }
        if usize::from(ahead.unsigned_abs()) < RECEIVED_WINDOW {
            self.set(sequence);
        }
    }

    pub(crate) fn contains(&self, sequence: u16) -> bool {
        let ahead = sequence.wrapping_sub(self.highest) as i16;
        if ahead > 0 {
            return false;
        }
        if usize::from(ahead.unsigned_abs()) >= RECEIVED_WINDOW {
            return true;
        }
        let (word, bit) = slot(sequence);
        self.bits[word] & bit != 0
    }

    fn set(&mut self, sequence: u16) {
        let (word, bit) = slot(sequence);
        self.bits[word] |= bit;
    }

    fn clear(&mut self, sequence: u16) {
        let (word, bit) = slot(sequence);
        self.bits[word] &= !bit;
    }
}

fn slot(sequence: u16) -> (usize, u64) {
    let index = usize::from(sequence) % RECEIVED_WINDOW;
    (index / 64, 1u64 << (index % 64))
}
