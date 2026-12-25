// SPDX-License-Identifier: AGPL-3.0-or-later

use std::hash::{Hash, Hasher};

#[derive(Debug, Clone, Copy)]
pub struct PixelCount(f64);

impl PixelCount {
    pub const ZERO: Self = Self(0.0);

    pub fn new(value: f64) -> Option<Self> {
        if !value.is_finite() {
            return None;
        }
        if value < 0.0 {
            return None;
        }
        let canonical = if value == 0.0 { 0.0 } else { value };
        assert!(canonical.is_finite());
        assert!(canonical >= 0.0);
        Some(Self(canonical))
    }

    pub fn value(self) -> f64 {
        assert!(self.0.is_finite());
        assert!(self.0 >= 0.0);
        self.0
    }

    pub fn to_be_bytes(self) -> [u8; 8] {
        self.value().to_be_bytes()
    }
}

impl Default for PixelCount {
    fn default() -> Self {
        Self::ZERO
    }
}

impl PartialEq for PixelCount {
    fn eq(&self, other: &Self) -> bool {
        self.0.to_bits() == other.0.to_bits()
    }
}

impl Eq for PixelCount {}

impl Hash for PixelCount {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.to_bits().hash(state);
    }
}
