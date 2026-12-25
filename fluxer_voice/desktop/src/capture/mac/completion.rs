// SPDX-License-Identifier: AGPL-3.0-or-later

use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::{Arc, Condvar, Mutex, MutexGuard};
use std::time::Duration;

use block2::RcBlock;
use objc2::rc::Retained;
use objc2_foundation::NSError;
use objc2_screen_capture_kit::{
    SCShareableContent, SCStream, SCStreamErrorCode, SCStreamErrorDomain,
};

#[derive(Clone, Debug, Eq, PartialEq)]
pub(super) enum AsyncError {
    Timeout,
    SckErr(String),
    CallbackPanicked,
}

impl std::fmt::Display for AsyncError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Timeout => formatter.write_str("timed out"),
            Self::SckErr(message) if message.is_empty() => formatter.write_str("failed"),
            Self::SckErr(message) => formatter.write_str(message),
            Self::CallbackPanicked => formatter.write_str("completion handler panicked"),
        }
    }
}

pub(super) fn ns_error_message(err: &NSError) -> String {
    err.localizedDescription().to_string()
}

fn sck_error(err: Option<&Retained<NSError>>) -> AsyncError {
    AsyncError::SckErr(err.map(|err| ns_error_message(err)).unwrap_or_default())
}

struct WakerInner {
    state: Mutex<WakerState>,
    cv: Condvar,
}

struct WakerState {
    done: bool,
    failure: Option<AsyncError>,
    err: Option<Retained<NSError>>,
    content: Option<Retained<SCShareableContent>>,
}

unsafe impl Send for WakerInner {}
unsafe impl Sync for WakerInner {}

fn new_waker() -> Arc<WakerInner> {
    Arc::new(WakerInner {
        state: Mutex::new(WakerState {
            done: false,
            failure: None,
            err: None,
            content: None,
        }),
        cv: Condvar::new(),
    })
}

fn lock_waker_state(w: &WakerInner) -> MutexGuard<'_, WakerState> {
    w.state
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

fn wait_deadline(w: &Arc<WakerInner>, timeout: Duration) -> bool {
    let s = lock_waker_state(w);
    if s.done {
        return true;
    }
    match w.cv.wait_timeout_while(s, timeout, |state| !state.done) {
        Ok((state, _)) => state.done,
        Err(poisoned) => poisoned.into_inner().0.done,
    }
}

fn retain_error(err: *mut NSError) -> Result<Option<Retained<NSError>>, AsyncError> {
    if err.is_null() {
        Ok(None)
    } else {
        unsafe { Retained::retain(err) }
            .map(Some)
            .ok_or(AsyncError::SckErr(String::new()))
    }
}

fn retain_content(
    content: *mut SCShareableContent,
) -> Result<Option<Retained<SCShareableContent>>, AsyncError> {
    if content.is_null() {
        Ok(None)
    } else {
        unsafe { Retained::retain(content) }
            .map(Some)
            .ok_or(AsyncError::SckErr(String::new()))
    }
}

fn complete_waker(
    waker: &WakerInner,
    err: Option<Retained<NSError>>,
    content: Option<Retained<SCShareableContent>>,
    failure: Option<AsyncError>,
) {
    let mut s = lock_waker_state(waker);
    s.err = err;
    s.content = content;
    s.failure = failure;
    s.done = true;
    waker.cv.notify_all();
}

fn run_waker_callback(waker: &WakerInner, callback: impl FnOnce()) {
    if catch_unwind(AssertUnwindSafe(callback)).is_ok() {
        return;
    }
    let _ = catch_unwind(AssertUnwindSafe(|| {
        complete_waker(waker, None, None, Some(AsyncError::CallbackPanicked));
    }));
}

fn error_block(waker: &Arc<WakerInner>) -> RcBlock<dyn Fn(*mut NSError)> {
    let waker_cb = Arc::clone(waker);
    RcBlock::new(move |err: *mut NSError| {
        run_waker_callback(&waker_cb, || {
            let (err_opt, failure) = match retain_error(err) {
                Ok(opt) => (opt, None),
                Err(error) => (None, Some(error)),
            };
            complete_waker(&waker_cb, err_opt, None, failure);
        });
    })
}

pub(super) fn await_start(stream: &SCStream, timeout: Duration) -> Result<(), AsyncError> {
    let waker = new_waker();
    let blk = error_block(&waker);
    unsafe {
        stream.startCaptureWithCompletionHandler(Some(&blk));
    }
    if !wait_deadline(&waker, timeout) {
        return Err(AsyncError::Timeout);
    }
    let s = lock_waker_state(&waker);
    if let Some(failure) = s.failure.clone() {
        return Err(failure);
    }
    if s.err.is_some() {
        return Err(sck_error(s.err.as_ref()));
    }
    Ok(())
}

pub(super) fn await_stop(stream: &SCStream, timeout: Duration) -> Result<(), AsyncError> {
    let waker = new_waker();
    let blk = error_block(&waker);
    unsafe {
        stream.stopCaptureWithCompletionHandler(Some(&blk));
    }
    if !wait_deadline(&waker, timeout) {
        return Err(AsyncError::Timeout);
    }
    let s = lock_waker_state(&waker);
    if let Some(failure) = s.failure.clone() {
        return Err(failure);
    }
    let Some(error) = s.err.as_ref() else {
        return Ok(());
    };
    if is_sck_already_stopped(error) {
        return Ok(());
    }
    Err(sck_error(Some(error)))
}

pub(super) fn get_shareable_content(
    timeout: Duration,
) -> Result<Retained<SCShareableContent>, AsyncError> {
    let waker = new_waker();
    let waker_cb = Arc::clone(&waker);
    let blk = RcBlock::new(move |content: *mut SCShareableContent, err: *mut NSError| {
        run_waker_callback(&waker_cb, || {
            let (err_opt, err_failure) = match retain_error(err) {
                Ok(opt) => (opt, None),
                Err(error) => (None, Some(error)),
            };
            let (content_opt, content_failure) = match retain_content(content) {
                Ok(opt) => (opt, None),
                Err(error) => (None, Some(error)),
            };
            let failure = match err_failure {
                Some(error) => Some(error),
                None => content_failure,
            };
            complete_waker(&waker_cb, err_opt, content_opt, failure);
        });
    });
    unsafe {
        SCShareableContent::getShareableContentExcludingDesktopWindows_onScreenWindowsOnly_completionHandler(
            false, false, &blk,
        );
    }
    if !wait_deadline(&waker, timeout) {
        return Err(AsyncError::Timeout);
    }
    let mut s = lock_waker_state(&waker);
    if let Some(failure) = s.failure.clone() {
        return Err(failure);
    }
    if s.err.is_some() {
        return Err(sck_error(s.err.as_ref()));
    }
    s.content
        .take()
        .ok_or_else(|| AsyncError::SckErr("no shareable content".to_owned()))
}

pub(super) fn is_sck_user_stop(err: &NSError) -> bool {
    if err.code() != SCStreamErrorCode::UserStopped.0 {
        return false;
    }
    err.domain().isEqualToString(unsafe { SCStreamErrorDomain })
}

fn is_sck_already_stopped(err: &NSError) -> bool {
    if err.code() != SCStreamErrorCode::AttemptToStopStreamState.0 {
        return false;
    }
    err.domain().isEqualToString(unsafe { SCStreamErrorDomain })
}
