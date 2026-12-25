// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::sfu::session::SessionKey;

pub(super) fn request_channel_key(channel_id: u64) -> String {
    channel_id.to_string()
}

pub(super) fn request_session_key(user_id: u64, session_id: String) -> SessionKey {
    SessionKey::new(user_id.to_string(), session_id)
}
