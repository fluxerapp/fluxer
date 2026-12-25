// SPDX-License-Identifier: AGPL-3.0-or-later

use cpal::{OutputSessionSetup, OutputSessionStep, OutputStreamIdentity};

use crate::audio::io::capture::CaptureDuckingStep;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum PlayoutBucket {
    Voice,
    Streams,
}

pub const VOICE_CHAT_SESSION_GUID: u128 = 0x328B_B9CE_BCF8_4F39_8A0E_9083_6AFA_EAFE;
pub const STREAMS_SESSION_GUID: u128 = 0x8E62_A666_DF79_49EA_A868_35FD_6881_B669;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RenderIdentity {
    pub session_guid: u128,
    pub display_name: &'static str,
    pub node_name: &'static str,
    pub media_name: &'static str,
    pub node_group: Option<&'static str>,
}

pub const VOICE_CHAT_IDENTITY: RenderIdentity = RenderIdentity {
    session_guid: VOICE_CHAT_SESSION_GUID,
    display_name: "Fluxer voice chat",
    node_name: "fluxer-voice-chat",
    media_name: "Voice chat",
    node_group: None,
};

pub const STREAMS_IDENTITY: RenderIdentity = RenderIdentity {
    session_guid: STREAMS_SESSION_GUID,
    display_name: "Fluxer streams",
    node_name: "fluxer-streams",
    media_name: "Streams",
    node_group: Some("fluxer-streams"),
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RenderSessionSetup {
    pub ducking: CaptureDuckingStep,
    pub naming: CaptureDuckingStep,
}

impl RenderSessionSetup {
    pub const NOT_APPLICABLE: Self = Self {
        ducking: CaptureDuckingStep::NotApplicable,
        naming: CaptureDuckingStep::NotApplicable,
    };
}

impl RenderSessionSetup {
    pub fn from_output(setup: OutputSessionSetup) -> Self {
        Self {
            ducking: session_step(setup.ducking),
            naming: session_step(setup.naming),
        }
    }
}

const E_NOINTERFACE: i32 = 0x8000_4002_u32.cast_signed();

fn session_step(step: OutputSessionStep) -> CaptureDuckingStep {
    match step {
        OutputSessionStep::NotRequested => CaptureDuckingStep::NotApplicable,
        OutputSessionStep::Applied => CaptureDuckingStep::Applied,
        OutputSessionStep::Failed(E_NOINTERFACE) => CaptureDuckingStep::Unsupported,
        OutputSessionStep::Failed(code) => CaptureDuckingStep::Failed(code),
    }
}

const APPLICATION_ICON_NAME: &str = "fluxer";

pub const SPLIT_SUPPORTED: bool = cfg!(any(target_os = "windows", target_os = "linux"));

pub const fn playout_bucket(music: bool, split_active: bool) -> PlayoutBucket {
    if music && split_active {
        PlayoutBucket::Streams
    } else {
        PlayoutBucket::Voice
    }
}

pub const fn render_identity(bucket: PlayoutBucket) -> RenderIdentity {
    match bucket {
        PlayoutBucket::Voice => VOICE_CHAT_IDENTITY,
        PlayoutBucket::Streams => STREAMS_IDENTITY,
    }
}

pub fn pipewire_properties(identity: &RenderIdentity) -> Vec<(String, String)> {
    let mut properties = vec![
        (
            "application.name".to_owned(),
            identity.display_name.to_owned(),
        ),
        (
            "application.icon-name".to_owned(),
            APPLICATION_ICON_NAME.to_owned(),
        ),
        ("node.name".to_owned(), identity.node_name.to_owned()),
        (
            "node.description".to_owned(),
            identity.display_name.to_owned(),
        ),
        ("media.name".to_owned(), identity.media_name.to_owned()),
    ];
    if let Some(group) = identity.node_group {
        properties.push((
            "node.group".to_owned(),
            format!("{group}-{}", std::process::id()),
        ));
    }
    properties
}

pub fn output_stream_identity(identity: &RenderIdentity) -> OutputStreamIdentity {
    OutputStreamIdentity {
        session_guid: Some(identity.session_guid),
        session_display_name: Some(identity.display_name.to_owned()),
        session_icon_path: icon_resource(),
        session_ducking_opt_out: true,
        properties: pipewire_properties(identity),
    }
}

fn icon_resource() -> Option<String> {
    if !cfg!(target_os = "windows") {
        return None;
    }
    let exe = std::env::current_exe().ok()?;
    Some(format!("{},0", exe.display()))
}
