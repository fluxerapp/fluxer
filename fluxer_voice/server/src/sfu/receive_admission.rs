// SPDX-License-Identifier: AGPL-3.0-or-later

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ReceiveAdmission {
    live_max: usize,
    pixels_max: u64,
    admitted: usize,
    decoded: u64,
    cut: bool,
}

impl ReceiveAdmission {
    pub fn new(live_max: usize, pixels_max: u64) -> Self {
        Self {
            live_max,
            pixels_max,
            admitted: 0,
            decoded: 0,
            cut: false,
        }
    }

    pub fn is_cut(&self) -> bool {
        self.cut
    }

    pub fn decoded(&self) -> u64 {
        self.decoded
    }

    pub fn offer(&mut self, lowest: u64) -> bool {
        assert!(!self.cut);
        assert!(self.admitted <= self.live_max);
        let decoded = self.decoded.saturating_add(lowest);
        if self.admitted < self.live_max && (self.admitted == 0 || decoded <= self.pixels_max) {
            self.decoded = decoded;
            self.admitted += 1;
            return true;
        }
        self.cut = true;
        false
    }
}
