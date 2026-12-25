// SPDX-License-Identifier: AGPL-3.0-or-later

#[cfg(target_arch = "wasm32")]
use std::alloc::{GlobalAlloc, Layout};
use std::cell::RefCell;
use std::panic::PanicHookInfo;
use std::sync::Once;
use std::sync::atomic::{AtomicUsize, Ordering};

use wasm_bindgen::prelude::*;

const PANIC_WITHOUT_MESSAGE: &str = "panic without a message";

static HOOK: Once = Once::new();

static FAILED_ALLOCATION_BYTES: AtomicUsize = AtomicUsize::new(0);

#[cfg(target_arch = "wasm32")]
pub(crate) struct ReportingAllocator<A>(pub(crate) A);

#[cfg(target_arch = "wasm32")]
impl<A> ReportingAllocator<A> {
    fn checked(pointer: *mut u8, bytes: usize) -> *mut u8 {
        if pointer.is_null() {
            FAILED_ALLOCATION_BYTES.fetch_max(bytes.max(1), Ordering::Relaxed);
        }
        pointer
    }
}

#[cfg(target_arch = "wasm32")]
unsafe impl<A: GlobalAlloc> GlobalAlloc for ReportingAllocator<A> {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        Self::checked(unsafe { self.0.alloc(layout) }, layout.size())
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        Self::checked(unsafe { self.0.alloc_zeroed(layout) }, layout.size())
    }

    unsafe fn dealloc(&self, pointer: *mut u8, layout: Layout) {
        unsafe { self.0.dealloc(pointer, layout) }
    }

    unsafe fn realloc(&self, pointer: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        Self::checked(
            unsafe { self.0.realloc(pointer, layout, new_size) },
            new_size,
        )
    }
}

#[cfg(target_arch = "wasm32")]
#[global_allocator]
static ALLOCATOR: ReportingAllocator<std::alloc::System> = ReportingAllocator(std::alloc::System);

thread_local! {
    static REPORTER: RefCell<Option<js_sys::Function>> = const { RefCell::new(None) };
}

pub(crate) fn panic_report(info: &PanicHookInfo<'_>) -> String {
    let message = info.payload_as_str().unwrap_or(PANIC_WITHOUT_MESSAGE);
    match info.location() {
        Some(location) => format!(
            "{message} at {}:{}:{}",
            location.file(),
            location.line(),
            location.column()
        ),
        None => message.to_owned(),
    }
}

fn report(info: &PanicHookInfo<'_>) {
    let reporter = REPORTER
        .try_with(|reporter| reporter.try_borrow().ok().and_then(|held| held.clone()))
        .ok()
        .flatten();
    if let Some(reporter) = reporter {
        let _ = reporter.call1(&JsValue::NULL, &JsValue::from_str(&panic_report(info)));
    }
}

#[wasm_bindgen]
pub fn set_panic_reporter(reporter: js_sys::Function) {
    REPORTER.with(|held| *held.borrow_mut() = Some(reporter));
    HOOK.call_once(|| std::panic::set_hook(Box::new(report)));
}

#[wasm_bindgen]
pub fn take_failed_allocation_bytes() -> f64 {
    FAILED_ALLOCATION_BYTES.swap(0, Ordering::Relaxed) as f64
}

#[wasm_bindgen]
pub fn wasm_memory_bytes() -> f64 {
    #[cfg(target_arch = "wasm32")]
    let pages = core::arch::wasm32::memory_size(0) as f64;
    #[cfg(not(target_arch = "wasm32"))]
    let pages = 0.0;
    pages * 65_536.0
}
