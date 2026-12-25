// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicU64, Ordering};

pub(crate) fn saturating_add_single_writer(counter: &AtomicU64, increment: u64) {
    if increment == 0 {
        return;
    }
    let current = counter.load(Ordering::Relaxed);
    let next = current.saturating_add(increment);
    assert!(next >= current);
    let replaced = counter.compare_exchange(current, next, Ordering::Relaxed, Ordering::Relaxed);
    assert_eq!(replaced, Ok(current));
}
