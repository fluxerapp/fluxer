// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::audio::io::capture::{CaptureDuckingStep, CaptureProcessingMode};

pub const DUCKING_CONTROL_MIN_WINDOWS_BUILD: u32 = 20_348;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CaptureStreamCategory {
    Communications,
    Other,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CapturePathRequest {
    pub os_effects: bool,
    pub raw_supported: bool,
    pub ducking_control_supported: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WindowsCapturePath {
    RawCommunications,
    RawOther,
    ProcessedCommunications,
    ProcessedDefault,
}

impl WindowsCapturePath {
    pub fn select(request: CapturePathRequest) -> Self {
        match (
            request.os_effects,
            request.raw_supported,
            request.ducking_control_supported,
        ) {
            (true, _, true) => Self::ProcessedCommunications,
            (true, _, false) | (false, false, _) => Self::ProcessedDefault,
            (false, true, true) => Self::RawCommunications,
            (false, true, false) => Self::RawOther,
        }
    }

    pub fn category(self) -> CaptureStreamCategory {
        match self {
            Self::RawCommunications | Self::ProcessedCommunications => {
                CaptureStreamCategory::Communications
            }
            Self::RawOther | Self::ProcessedDefault => CaptureStreamCategory::Other,
        }
    }

    pub fn raw(self) -> bool {
        matches!(self, Self::RawCommunications | Self::RawOther)
    }

    pub fn without_ducking_control(self, request: CapturePathRequest) -> Option<Self> {
        if self.category() != CaptureStreamCategory::Communications {
            return None;
        }
        Some(Self::select(CapturePathRequest {
            ducking_control_supported: false,
            ..request
        }))
    }

    pub fn processing_mode(self) -> CaptureProcessingMode {
        match self {
            Self::RawCommunications => CaptureProcessingMode::WindowsRawCommunications,
            Self::RawOther => CaptureProcessingMode::WindowsRawOther,
            Self::ProcessedCommunications => CaptureProcessingMode::WindowsProcessedCommunications,
            Self::ProcessedDefault => CaptureProcessingMode::WindowsProcessedDefault,
        }
    }
}

pub fn ducking_control_supported(windows_build: u32) -> bool {
    windows_build >= DUCKING_CONTROL_MIN_WINDOWS_BUILD
}

#[derive(Debug)]
pub struct OpenedCapturePath<C> {
    pub client: C,
    pub path: WindowsCapturePath,
    pub other_streams: CaptureDuckingStep,
}

pub fn open_capture_path<C, E>(
    request: CapturePathRequest,
    mut open: impl FnMut(WindowsCapturePath) -> Result<C, E>,
    mut opt_out_of_ducking_other_streams: impl FnMut(&C) -> CaptureDuckingStep,
) -> Result<OpenedCapturePath<C>, E> {
    let path = WindowsCapturePath::select(request);
    let client = open(path)?;
    let other_streams = opt_out_of_ducking_other_streams(&client);
    let fallback = match other_streams {
        CaptureDuckingStep::Unsupported => path.without_ducking_control(request),
        CaptureDuckingStep::NotApplicable
        | CaptureDuckingStep::Applied
        | CaptureDuckingStep::Failed(_) => None,
    };
    let Some(fallback) = fallback else {
        return Ok(OpenedCapturePath {
            client,
            path,
            other_streams,
        });
    };
    drop(client);
    match open(fallback) {
        Ok(client) => {
            let other_streams = opt_out_of_ducking_other_streams(&client);
            Ok(OpenedCapturePath {
                client,
                path: fallback,
                other_streams,
            })
        }
        Err(error) => match open(path) {
            Ok(client) => Ok(OpenedCapturePath {
                client,
                path,
                other_streams,
            }),
            Err(_) => Err(error),
        },
    }
}
