// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::signalling::{
    VOICE_CLIENT_PLATFORM_DESKTOP, VOICE_CLIENT_PLATFORM_MOBILE, VoiceIdentifyEngine,
};
use serde_json::Value;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum ClientClass {
    DesktopNative,
    Desktop,
    WebChromium,
    WebFirefox,
    WebSafari,
    Other,
}

pub fn voice_platform(user_agent: Option<&str>) -> u64 {
    let mobile = user_agent.is_some_and(|user_agent| {
        ["Mobi", "Android", "iPhone", "iPad"]
            .iter()
            .any(|marker| user_agent.contains(marker))
    });
    if mobile {
        VOICE_CLIENT_PLATFORM_MOBILE
    } else {
        VOICE_CLIENT_PLATFORM_DESKTOP
    }
}

impl ClientClass {
    pub const ALL: [Self; 6] = [
        Self::DesktopNative,
        Self::Desktop,
        Self::WebChromium,
        Self::WebFirefox,
        Self::WebSafari,
        Self::Other,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::DesktopNative => "desktop_native",
            Self::Desktop => "desktop",
            Self::WebChromium => "web_chromium",
            Self::WebFirefox => "web_firefox",
            Self::WebSafari => "web_safari",
            Self::Other => "other",
        }
    }

    pub fn from_user_agent(user_agent: Option<&str>) -> Self {
        let Some(user_agent) = user_agent else {
            return Self::Other;
        };
        let chromium = user_agent.contains("Chrome/") || user_agent.contains("Chromium/");
        if user_agent.contains("Electron/") {
            Self::Desktop
        } else if user_agent.contains("Firefox/") {
            Self::WebFirefox
        } else if user_agent.contains("Safari/") && !chromium {
            Self::WebSafari
        } else if chromium {
            Self::WebChromium
        } else {
            Self::Other
        }
    }

    pub fn identified(self, engine: Option<&Value>) -> Self {
        match engine
            .and_then(Value::as_str)
            .and_then(VoiceIdentifyEngine::from_wire_value)
        {
            Some(VoiceIdentifyEngine::Native) => Self::DesktopNative,
            None => self,
        }
    }
}
