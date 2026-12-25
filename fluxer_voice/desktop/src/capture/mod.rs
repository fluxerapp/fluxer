// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod events;
pub mod recovery;
pub mod source_id;
pub mod stall;
pub mod tone_map;
pub mod window_match;

pub mod linux;
#[cfg(target_os = "macos")]
pub mod mac;
#[cfg(target_os = "windows")]
pub mod win;
