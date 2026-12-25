// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

pub const WINDOW_REACQUIRE_WINDOW: Duration = Duration::from_secs(2);
pub const WINDOW_REACQUIRE_POLL: Duration = Duration::from_millis(100);
pub const WINDOW_REACQUIRE_LIMIT: u32 = 32;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WindowIdentity {
    pub process_id: u32,
    pub class_name: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WindowCandidate {
    pub handle: isize,
    pub process_id: u32,
    pub class_name: String,
    pub visible: bool,
    pub cloaked: bool,
    pub minimized: bool,
}

pub fn pick_replacement(
    identity: &WindowIdentity,
    previous: isize,
    candidates: &[WindowCandidate],
) -> Option<isize> {
    let matching = candidates.iter().filter(|candidate| {
        candidate.handle != previous
            && candidate.process_id == identity.process_id
            && candidate.class_name == identity.class_name
            && candidate.visible
            && !candidate.cloaked
    });
    let mut fallback = None;
    for candidate in matching {
        if !candidate.minimized {
            return Some(candidate.handle);
        }
        fallback.get_or_insert(candidate.handle);
    }
    fallback
}
