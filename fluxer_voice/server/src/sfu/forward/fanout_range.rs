// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::sfu::session::SessionKey;
use crate::sfu::session_table::SessionHandle;

#[derive(Clone)]
pub(super) enum ForwardFanoutRange {
    Broadcast {
        upper_bound: u64,
        wrap_upper_bound: Option<u64>,
        after: Option<u64>,
    },
    Explicit {
        upper_bound: SessionKey,
        wrap_upper_bound: Option<SessionKey>,
        after: Option<SessionKey>,
    },
    Targeted(Vec<SessionHandle>),
}

impl ForwardFanoutRange {
    pub(super) fn is_broadcast(&self) -> bool {
        matches!(self, Self::Broadcast { .. })
    }
}

pub(super) enum ForwardFanoutProgress {
    Broadcast {
        next_after: Option<u64>,
        has_more: bool,
    },
    Explicit {
        next_after: Option<SessionKey>,
        has_more: bool,
    },
    Targeted,
}
