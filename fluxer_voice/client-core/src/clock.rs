// SPDX-License-Identifier: AGPL-3.0-or-later

pub use fluxer_voice_protocol::time::Micros;

use std::time::Duration;

pub(crate) fn deadline_after(now: Micros, duration: Duration) -> Micros {
    now.checked_add(duration).unwrap_or(Micros(u64::MAX))
}
