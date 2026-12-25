// SPDX-License-Identifier: AGPL-3.0-or-later

pub(super) const VIDEO_OVER_BUDGET_HOLD_US: u64 = 5_000_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum OverBudget {
    NotReady,
    Within,
    Held,
    Expired,
}

impl OverBudget {
    pub(super) fn ready(self) -> bool {
        matches!(self, Self::Within | Self::Held)
    }

    pub(super) fn held(self) -> bool {
        matches!(self, Self::Held)
    }
}

pub(super) fn over_budget(was_ready: bool, fits: bool, held_for_us: Option<u64>) -> OverBudget {
    if !was_ready {
        return OverBudget::NotReady;
    }
    if fits {
        return OverBudget::Within;
    }
    match held_for_us {
        Some(held_for_us) if held_for_us >= VIDEO_OVER_BUDGET_HOLD_US => OverBudget::Expired,
        _ => OverBudget::Held,
    }
}
