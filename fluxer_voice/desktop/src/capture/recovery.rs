// SPDX-License-Identifier: AGPL-3.0-or-later

pub const DEVICE_RECOVERY_ATTEMPTS_MAX: u32 = 3;
pub const OUTPUT_REPAIR_ATTEMPTS_MAX: u32 = 1;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DeviceRecoveryDecision {
    Rebuild { attempt: u32, message: String },
    Stop { message: String },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeviceRecoverySnapshot {
    pub consecutive_attempts: u32,
    pub last_failure: String,
}

#[derive(Debug, Default)]
pub struct DeviceRecoveryTracker {
    consecutive_attempts: u32,
    last_failure: Option<String>,
}

impl DeviceRecoveryTracker {
    pub fn observe_failure(&mut self, failure: &str) -> DeviceRecoveryDecision {
        assert!(!failure.is_empty());
        assert!(self.consecutive_attempts <= DEVICE_RECOVERY_ATTEMPTS_MAX);
        self.last_failure = Some(failure.to_owned());
        if self.consecutive_attempts >= DEVICE_RECOVERY_ATTEMPTS_MAX {
            return DeviceRecoveryDecision::Stop {
                message: format!(
                    "device recovery exhausted after {DEVICE_RECOVERY_ATTEMPTS_MAX} in-place rebuild attempts: {failure}"
                ),
            };
        }
        self.consecutive_attempts += 1;
        DeviceRecoveryDecision::Rebuild {
            attempt: self.consecutive_attempts,
            message: format!(
                "device recovery attempt {}/{DEVICE_RECOVERY_ATTEMPTS_MAX} requested: {failure}",
                self.consecutive_attempts
            ),
        }
    }

    pub fn record_success(&mut self) {
        assert!(self.consecutive_attempts > 0);
        self.consecutive_attempts = 0;
    }

    pub fn snapshot(&self) -> DeviceRecoverySnapshot {
        assert!(self.consecutive_attempts <= DEVICE_RECOVERY_ATTEMPTS_MAX);
        if self.consecutive_attempts > 0 {
            assert!(self.last_failure.is_some());
        }
        DeviceRecoverySnapshot {
            consecutive_attempts: self.consecutive_attempts,
            last_failure: self.last_failure.clone().unwrap_or_default(),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OutputRepairDecision {
    Rebuild { attempt: u32 },
    Exhausted,
}

#[derive(Debug, Default)]
pub struct OutputRepairBudget {
    attempts: u32,
}

impl OutputRepairBudget {
    pub fn admit(&mut self) -> OutputRepairDecision {
        assert!(self.attempts <= OUTPUT_REPAIR_ATTEMPTS_MAX);
        if self.attempts == OUTPUT_REPAIR_ATTEMPTS_MAX {
            return OutputRepairDecision::Exhausted;
        }
        self.attempts += 1;
        OutputRepairDecision::Rebuild {
            attempt: self.attempts,
        }
    }
}
