// SPDX-License-Identifier: AGPL-3.0-or-later

pub fn now() -> std::time::Instant {
    tokio::time::Instant::now().into_std()
}

pub fn since_unix_epoch() -> std::time::Duration {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default()
}
