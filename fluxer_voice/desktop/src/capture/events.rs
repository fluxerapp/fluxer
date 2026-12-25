// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::{Arc, Mutex};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CaptureEventKind {
    Diagnostic,
    Error,
    Closed,
    ClosedClean,
    FullscreenExclusiveStall,
    WindowMinimized,
    FramesResumed,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CaptureCondition {
    FullscreenExclusiveStall,
    WindowMinimized,
}

impl CaptureCondition {
    pub const fn event_kind(self) -> CaptureEventKind {
        match self {
            Self::FullscreenExclusiveStall => CaptureEventKind::FullscreenExclusiveStall,
            Self::WindowMinimized => CaptureEventKind::WindowMinimized,
        }
    }
}

impl CaptureEventKind {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Diagnostic => "diagnostic",
            Self::Error => "error",
            Self::Closed => "closed",
            Self::ClosedClean => "closed-clean",
            Self::FullscreenExclusiveStall => "fullscreen-exclusive-stall",
            Self::WindowMinimized => "window-minimized",
            Self::FramesResumed => "frames-resumed",
        }
    }

    pub const fn condition(self) -> Option<Option<CaptureCondition>> {
        match self {
            Self::FullscreenExclusiveStall => {
                Some(Some(CaptureCondition::FullscreenExclusiveStall))
            }
            Self::WindowMinimized => Some(Some(CaptureCondition::WindowMinimized)),
            Self::FramesResumed => Some(None),
            Self::Diagnostic | Self::Error | Self::Closed | Self::ClosedClean => None,
        }
    }

    pub const fn is_terminal(self) -> bool {
        matches!(self, Self::Closed | Self::ClosedClean)
    }
}

pub trait CaptureEvents: Send + Sync {
    fn on_capture_event(&self, kind: CaptureEventKind, message: &str);
}

pub struct EventGate {
    events: Arc<dyn CaptureEvents>,
    open: Mutex<bool>,
}

impl EventGate {
    pub fn new(events: Arc<dyn CaptureEvents>) -> Self {
        Self {
            events,
            open: Mutex::new(true),
        }
    }

    pub fn emit(&self, kind: CaptureEventKind, message: &str) -> bool {
        let mut open = self
            .open
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        if !*open {
            return false;
        }
        self.events.on_capture_event(kind, message);
        if kind.is_terminal() {
            *open = false;
        }
        true
    }

    pub fn close(&self) {
        *self
            .open
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner()) = false;
    }
}
