// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

pub(super) fn egress_stream_is_active(stats: &EgressStreamStats, now: Instant) -> bool {
    match stats.last_packet_at {
        Some(at) => {
            let elapsed = now
                .checked_duration_since(at)
                .expect("egress activity time moved backwards");
            elapsed <= EGRESS_STREAM_IDLE_GRACE
        }
        None => false,
    }
}

pub(super) fn evict_stale_u32_tracking_page<V>(
    entries: &mut BTreeMap<u32, V>,
    after: &mut Option<u32>,
    limit: usize,
    is_stale: impl Fn(&V) -> bool,
) -> (usize, bool) {
    assert!(limit > 0);
    let mut examined = Vec::with_capacity(limit);
    let range = match *after {
        Some(after) => {
            entries.range((std::ops::Bound::Excluded(after), std::ops::Bound::Unbounded))
        }
        None => entries.range::<u32, _>(..),
    };
    for (&key, value) in range.take(limit) {
        examined.push((key, is_stale(value)));
    }
    if examined.is_empty() {
        *after = None;
        return (0, true);
    }
    let examined_len = examined.len();
    let complete = examined_len < limit;
    *after = (!complete).then_some(examined.last().expect("nonempty tracking page").0);
    for (key, stale) in examined {
        if stale {
            entries.remove(&key);
        }
    }
    (examined_len, complete)
}

pub(super) fn evict_stale_session_tracking_page<V>(
    entries: &mut BTreeMap<SessionHandle, V>,
    after: &mut Option<SessionHandle>,
    limit: usize,
    is_stale: impl Fn(&V) -> bool,
) -> (usize, bool) {
    assert!(limit > 0);
    let mut examined = Vec::with_capacity(limit);
    let range = match *after {
        Some(after) => {
            entries.range((std::ops::Bound::Excluded(after), std::ops::Bound::Unbounded))
        }
        None => entries.range::<SessionHandle, _>(..),
    };
    for (&key, value) in range.take(limit) {
        examined.push((key, is_stale(value)));
    }
    if examined.is_empty() {
        *after = None;
        return (0, true);
    }
    let examined_len = examined.len();
    let complete = examined_len < limit;
    *after = (!complete).then_some(examined.last().expect("nonempty tracking page").0);
    for (key, stale) in examined {
        if stale {
            entries.remove(&key);
        }
    }
    (examined_len, complete)
}
