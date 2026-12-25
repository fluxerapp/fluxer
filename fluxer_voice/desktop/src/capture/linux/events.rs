// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LinuxCaptureEvent {
    Diagnostic,
    Error,
    Closed,
    ClosedClean,
}

impl LinuxCaptureEvent {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Diagnostic => "diagnostic",
            Self::Error => "error",
            Self::Closed => "closed",
            Self::ClosedClean => "closed-clean",
        }
    }

    pub const fn is_terminal(self) -> bool {
        matches!(self, Self::Closed | Self::ClosedClean)
    }
}

pub trait LinuxCaptureEvents: Send + Sync {
    fn on_capture_event(&self, kind: LinuxCaptureEvent, message: &str);
}

#[derive(Clone)]
pub struct EventGate {
    events: Arc<dyn LinuxCaptureEvents>,
    closed: Arc<AtomicBool>,
}

impl EventGate {
    pub fn new(events: Arc<dyn LinuxCaptureEvents>) -> Self {
        Self {
            events,
            closed: Arc::new(AtomicBool::new(false)),
        }
    }

    pub fn emit(&self, kind: LinuxCaptureEvent, message: &str) {
        if kind.is_terminal() {
            if self.closed.swap(true, Ordering::AcqRel) {
                return;
            }
        } else if self.closed.load(Ordering::Acquire) {
            return;
        }
        self.events.on_capture_event(kind, message);
    }

    pub fn fail(&self, message: &str) {
        self.emit(LinuxCaptureEvent::Error, message);
        self.emit(LinuxCaptureEvent::Closed, message);
    }

    pub fn close(&self) {
        self.closed.store(true, Ordering::Release);
    }

    pub fn is_closed(&self) -> bool {
        self.closed.load(Ordering::Acquire)
    }
}
