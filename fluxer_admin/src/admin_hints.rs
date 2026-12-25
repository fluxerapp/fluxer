// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::templates::components::tooltip::{Hint, HintLink};

pub fn limit_key_hint(key: &str) -> Option<Hint<'static>> {
    match key {
        "feature_guild_create" => Some(Hint {
            name: Some("Community Creation Access"),
            body: "Admins with the wildcard ACL can always create communities.",
            link: Some(HintLink::new(
                "/instance-config#community-creation",
                "Community creation policy",
            )),
        }),
        "max_screen_share_bitrate" => Some(Hint {
            name: Some("Max Screen Share Bitrate"),
            body: "In bits per second, so 9000000 is 9 Mbps. Raising it also raises the automatic bitrate of every screen share quality. Accounts with Higher Video Quality can pick their own bitrate up to this value.",
            link: None,
        }),
        "max_screen_share_resolution" => Some(Hint {
            name: Some("Max Screen Share Resolution"),
            body: "The tallest screen share in pixels: 720, 1080, 1440 or 2160, where 2160 also allows the source resolution. Other values round down to one of these. Accounts with Higher Video Quality can always use up to 2160.",
            link: None,
        }),
        "max_screen_share_frame_rate" => Some(Hint {
            name: Some("Max Screen Share Frame Rate"),
            body: "The highest screen share frame rate: 30, 60 or 120. Other values round down to one of these. Accounts with Higher Video Quality can always use up to 120.",
            link: None,
        }),
        "max_screen_share_audio_bitrate" => Some(Hint {
            name: Some("Max Screen Share Audio Bitrate"),
            body: "In bits per second, so 128000 is 128 kbps. Any value from 8000 to 512000. Higher Video Quality doesn't change it.",
            link: None,
        }),
        "max_camera_resolution" => Some(Hint {
            name: Some("Max Camera Resolution"),
            body: "The tallest camera video in pixels: 720 or 1080. Accounts with Higher Video Quality can always use 1080 at 60 FPS and 8 Mbps.",
            link: None,
        }),
        "max_camera_bitrate" => Some(Hint {
            name: Some("Max Camera Bitrate"),
            body: "In bits per second, so 4000000 is 4 Mbps. Any value from 150000 to 8000000. Accounts with Higher Video Quality always get 8000000, which is 8 Mbps.",
            link: None,
        }),
        "max_camera_frame_rate" => Some(Hint {
            name: Some("Max Camera Frame Rate"),
            body: "The highest camera frame rate, from 15 to 60. Accounts with Higher Video Quality can always use 60.",
            link: None,
        }),
        "voice_qos_class" => Some(Hint {
            name: Some("Voice Quality Class"),
            body: "Priority on shared voice resources. When a voice server runs short of bandwidth or session slots, higher classes keep their quality and their place first. 0 is background, 1 is standard and the default, and 4 is critical. A voice quality profile can also give a trait a class, and the higher of the two applies.",
            link: None,
        }),
        "max_bot_attachment_file_size" => Some(Hint {
            name: Some("Max Bot Attachment File Size"),
            body: "In bytes. Bots get the lower of this and Max Attachment File Size. Bots count as premium, so that is 500 MiB unless you change it. Raise Max Attachment File Size too only if you want bots above it. To raise it for one bot, give the bot a trait and add a rule for that trait, and set Max Attachment File Size in that rule too to go above 500 MiB.",
            link: None,
        }),
        _ => None,
    }
}
