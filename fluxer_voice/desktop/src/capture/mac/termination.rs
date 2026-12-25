// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::c_void;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Weak};

use dispatch2::{DispatchObject, DispatchQueue, DispatchRetained, DispatchSource};
use objc2::rc::autoreleasepool;

use super::stream::CaptureShared;

const LIFECYCLE_MESSAGE_BYTES_MAX: usize = 1_024;

pub(super) enum CaptureTerminationEvent {
    ClosedClean(String),
    StreamError(String),
    CallbackPanicked,
}

impl CaptureTerminationEvent {
    pub(super) fn into_message(self) -> String {
        match self {
            Self::ClosedClean(message) | Self::StreamError(message) => message,
            Self::CallbackPanicked => "a ScreenCaptureKit callback panicked".to_owned(),
        }
    }
}

pub(super) struct CaptureTerminationRequest {
    requested: AtomicBool,
    event: parking_lot::Mutex<Option<CaptureTerminationEvent>>,
}

impl CaptureTerminationRequest {
    pub(super) fn new() -> Self {
        Self {
            requested: AtomicBool::new(false),
            event: parking_lot::Mutex::new(None),
        }
    }

    pub(super) fn is_requested(&self) -> bool {
        self.requested.load(Ordering::Acquire)
    }

    pub(super) fn request(&self, event: CaptureTerminationEvent) -> bool {
        if self.requested.swap(true, Ordering::AcqRel) {
            return false;
        }
        let mut pending = self
            .event
            .try_lock()
            .expect("first capture termination publication owns the event slot");
        assert!(pending.is_none(), "capture termination event stored once");
        *pending = Some(event);
        true
    }

    fn take(&self) -> Option<CaptureTerminationEvent> {
        self.event.lock().take()
    }
}

struct CaptureTerminationContext {
    shared: Weak<CaptureShared>,
    request: Arc<CaptureTerminationRequest>,
}

pub(super) struct CaptureTerminationSignal {
    source: DispatchRetained<DispatchSource>,
    cancelled: AtomicBool,
}

unsafe impl Send for CaptureTerminationSignal {}
unsafe impl Sync for CaptureTerminationSignal {}

extern "C" fn handle_capture_termination(context: *mut c_void) {
    assert!(!context.is_null());
    let context = unsafe { &*context.cast::<CaptureTerminationContext>() };
    let Some(event) = context.request.take() else {
        return;
    };
    let result = catch_unwind(AssertUnwindSafe(|| {
        autoreleasepool(|_| {
            let Some(shared) = context.shared.upgrade() else {
                return;
            };
            shared.terminate(event);
        });
    }));
    if result.is_err() {
        eprintln!("fluxer-voice: the ScreenCaptureKit termination handler panicked");
    }
}

extern "C" fn drop_capture_termination_context(context: *mut c_void) {
    assert!(!context.is_null());
    drop(unsafe { Box::from_raw(context.cast::<CaptureTerminationContext>()) });
}

impl CaptureTerminationSignal {
    pub(super) fn new(
        shared: Weak<CaptureShared>,
        request: Arc<CaptureTerminationRequest>,
        queue: &DispatchQueue,
    ) -> Self {
        let source_type = std::ptr::addr_of!(dispatch2::_dispatch_source_type_data_or).cast_mut();
        let source = unsafe { DispatchSource::new(source_type, 0, 0, Some(queue)) };
        let context =
            Box::into_raw(Box::new(CaptureTerminationContext { shared, request })).cast::<c_void>();
        unsafe {
            source.set_context(context);
        }
        source.set_event_handler_f(handle_capture_termination);
        source.set_cancel_handler_f(drop_capture_termination_context);
        source.activate();
        Self {
            source,
            cancelled: AtomicBool::new(false),
        }
    }

    pub(super) fn request(&self) {
        if self.cancelled.load(Ordering::Acquire) {
            return;
        }
        self.source.merge_data(1);
    }

    pub(super) fn cancel(&self) {
        if self.cancelled.swap(true, Ordering::AcqRel) {
            return;
        }
        self.source.cancel();
    }
}

impl Drop for CaptureTerminationSignal {
    fn drop(&mut self) {
        self.cancel();
    }
}

pub(super) fn bounded_lifecycle_message(mut message: String) -> String {
    if message.len() <= LIFECYCLE_MESSAGE_BYTES_MAX {
        return message;
    }
    let mut end = LIFECYCLE_MESSAGE_BYTES_MAX;
    while !message.is_char_boundary(end) {
        end -= 1;
    }
    message.truncate(end);
    message
}
