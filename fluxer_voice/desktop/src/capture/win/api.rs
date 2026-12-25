// SPDX-License-Identifier: AGPL-3.0-or-later

use windows::Foundation::Metadata::ApiInformation;
use windows::Graphics::Capture::{GraphicsCaptureAccess, GraphicsCaptureAccessKind};
use windows::Security::Authorization::AppCapabilityAccess::AppCapabilityAccessStatus;
use windows::core::{HSTRING, h};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BorderlessConsent {
    NotRequested,
    ApiMissing,
    Allowed,
    DeniedBySystem,
    NotDeclaredByApp,
    DeniedByUser,
    UserPromptRequired,
    Failed,
}

impl BorderlessConsent {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::NotRequested => "not-requested",
            Self::ApiMissing => "api-missing",
            Self::Allowed => "allowed",
            Self::DeniedBySystem => "denied-by-system",
            Self::NotDeclaredByApp => "not-declared-by-app",
            Self::DeniedByUser => "denied-by-user",
            Self::UserPromptRequired => "user-prompt-required",
            Self::Failed => "failed",
        }
    }

    fn from_status(status: AppCapabilityAccessStatus) -> Self {
        match status {
            AppCapabilityAccessStatus::Allowed => Self::Allowed,
            AppCapabilityAccessStatus::DeniedBySystem => Self::DeniedBySystem,
            AppCapabilityAccessStatus::NotDeclaredByApp => Self::NotDeclaredByApp,
            AppCapabilityAccessStatus::DeniedByUser => Self::DeniedByUser,
            AppCapabilityAccessStatus::UserPromptRequired => Self::UserPromptRequired,
            _ => Self::Failed,
        }
    }
}

fn session_property_present(property: &HSTRING) -> bool {
    ApiInformation::IsPropertyPresent(
        h!("Windows.Graphics.Capture.GraphicsCaptureSession"),
        property,
    )
    .unwrap_or(false)
}

pub(super) fn min_update_interval_present() -> bool {
    session_property_present(h!("MinUpdateInterval"))
}

pub(super) fn cursor_capture_present() -> bool {
    session_property_present(h!("IsCursorCaptureEnabled"))
}

pub(super) fn border_control_present() -> bool {
    session_property_present(h!("IsBorderRequired"))
}

pub(super) fn secondary_windows_present() -> bool {
    session_property_present(h!("IncludeSecondaryWindows"))
}

pub(super) fn borderless_access_api_present() -> bool {
    ApiInformation::IsMethodPresent(
        h!("Windows.Graphics.Capture.GraphicsCaptureAccess"),
        h!("RequestAccessAsync"),
    )
    .unwrap_or(false)
}

pub(super) fn request_borderless_access() -> Result<BorderlessConsent, String> {
    if !borderless_access_api_present() {
        return Ok(BorderlessConsent::ApiMissing);
    }
    let operation =
        GraphicsCaptureAccess::RequestAccessAsync(GraphicsCaptureAccessKind::Borderless)
            .map_err(|error| format!("GraphicsCaptureAccess.RequestAccessAsync failed: {error}"))?;
    let status = operation.join().map_err(|error| {
        format!("GraphicsCaptureAccess.RequestAccessAsync did not complete: {error}")
    })?;
    Ok(BorderlessConsent::from_status(status))
}
