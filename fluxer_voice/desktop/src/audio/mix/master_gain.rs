// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU32, Ordering};

pub const MASTER_GAIN_UNITY_Q12: u32 = 4_096;

pub const MASTER_GAIN_MAX: f32 = 2.0;

const MASTER_GAIN_Q12_MAX: u32 = MASTER_GAIN_UNITY_Q12 * MASTER_GAIN_MAX as u32;

const _: () = assert!(MASTER_GAIN_UNITY_Q12 == 4_096);

pub struct MasterGain {
    target_q12: AtomicU32,
}

impl MasterGain {
    pub fn unity() -> Arc<Self> {
        Arc::new(Self {
            target_q12: AtomicU32::new(MASTER_GAIN_UNITY_Q12),
        })
    }

    pub fn set_target_q12(&self, target_q12: u32) {
        assert!(target_q12 <= MASTER_GAIN_Q12_MAX);
        self.target_q12.store(target_q12, Ordering::Relaxed);
    }

    pub fn target_q12(&self) -> u32 {
        let value = self.target_q12.load(Ordering::Relaxed);
        assert!(value <= MASTER_GAIN_Q12_MAX);
        value
    }
}
