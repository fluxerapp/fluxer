// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, Ordering};
use std::sync::{Arc, Condvar, Mutex, MutexGuard};
use std::time::Duration;

use crate::preview::surface::SurfaceIdentity;

pub const FRAME_LEASE_CONSUMER_MAX: u32 = 3;

const PUBLICATION_POISONED: u32 = 1 << 31;
const PUBLICATION_CONSUMER_MASK: u32 = PUBLICATION_POISONED - 1;
const FRAME_DIMENSION_MAX: u32 = 8192;

const _: () = assert!(FRAME_LEASE_CONSUMER_MAX <= PUBLICATION_CONSUMER_MASK);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorPrimaries {
    Bt709,
    Bt601,
    Bt2020,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorTransfer {
    Bt709,
    Srgb,
    Pq,
    Hlg,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorMatrix {
    Bt709,
    Bt601,
    Bt2020Ncl,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorRange {
    Limited,
    Full,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ColorMetadata {
    pub primaries: ColorPrimaries,
    pub transfer: ColorTransfer,
    pub matrix: ColorMatrix,
    pub range: ColorRange,
}

impl ColorMetadata {
    pub const HD_OUTPUT_HEIGHT_MIN: u32 = 720;

    pub const fn bt601_limited() -> Self {
        Self {
            primaries: ColorPrimaries::Bt601,
            transfer: ColorTransfer::Bt709,
            matrix: ColorMatrix::Bt601,
            range: ColorRange::Limited,
        }
    }

    pub const fn bt709_limited() -> Self {
        Self {
            primaries: ColorPrimaries::Bt709,
            transfer: ColorTransfer::Bt709,
            matrix: ColorMatrix::Bt709,
            range: ColorRange::Limited,
        }
    }

    pub const fn sdr_for_output_height(height: u32) -> Self {
        if height >= Self::HD_OUTPUT_HEIGHT_MIN {
            return Self::bt709_limited();
        }
        Self::bt601_limited()
    }

    pub const fn is_hdr(self) -> bool {
        matches!(self.transfer, ColorTransfer::Pq | ColorTransfer::Hlg)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PixelFormat {
    Nv12,
    Bgra,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoPreparation {
    pub width: u32,
    pub height: u32,
    pub format: PixelFormat,
    pub adapter_luid: u64,
    pub color: ColorMetadata,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FrameMetadata {
    pub adapter_luid: u64,
    pub width: u32,
    pub height: u32,
    pub format: PixelFormat,
    pub timestamp_us: i64,
    pub color: ColorMetadata,
}

impl FrameMetadata {
    pub fn is_valid(&self) -> bool {
        if self.width < 2 || self.height < 2 {
            return false;
        }
        if self.width > FRAME_DIMENSION_MAX || self.height > FRAME_DIMENSION_MAX {
            return false;
        }
        if !self.width.is_multiple_of(2) || !self.height.is_multiple_of(2) {
            return false;
        }
        self.timestamp_us > 0
    }

    pub fn matches(&self, preparation: &VideoPreparation) -> bool {
        self.width == preparation.width
            && self.height == preparation.height
            && self.format == preparation.format
            && self.adapter_luid == preparation.adapter_luid
            && self.color == preparation.color
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InvalidFrameMetadata {
    Geometry,
    Timestamp,
}

struct SlotState<T> {
    resource: T,
    release: Option<fn(&T)>,
    reserved: AtomicBool,
    publication: AtomicU32,
}

impl<T> SlotState<T> {
    fn is_poisoned(&self) -> bool {
        self.publication.load(Ordering::Acquire) & PUBLICATION_POISONED != 0
    }

    fn publish(&self) {
        assert!(self.reserved.load(Ordering::Acquire));
        let published =
            self.publication
                .compare_exchange(0, 1, Ordering::AcqRel, Ordering::Acquire);
        assert!(
            published.is_ok(),
            "a published slot starts with one consumer"
        );
    }

    fn release_resource(&self) {
        if let Some(release) = self.release {
            release(&self.resource);
        }
    }

    fn cancel_reservation(&self) {
        assert_eq!(self.publication.load(Ordering::Acquire), 0);
        self.release_resource();
        let was_reserved = self.reserved.swap(false, Ordering::AcqRel);
        assert!(was_reserved, "a cancelled reservation was held");
    }

    fn try_retain_consumer(&self) -> bool {
        self.publication
            .try_update(Ordering::AcqRel, Ordering::Acquire, |publication| {
                if publication & PUBLICATION_POISONED != 0 {
                    return None;
                }
                let consumers = publication & PUBLICATION_CONSUMER_MASK;
                if consumers == 0 || consumers >= FRAME_LEASE_CONSUMER_MAX {
                    return None;
                }
                Some(publication + 1)
            })
            .is_ok()
    }

    fn release_consumer(&self) {
        let previous = self
            .publication
            .try_update(Ordering::AcqRel, Ordering::Acquire, |publication| {
                if publication & PUBLICATION_CONSUMER_MASK == 0 {
                    return None;
                }
                Some(publication - 1)
            })
            .expect("a released lease still owns its publication");
        if previous & PUBLICATION_CONSUMER_MASK != 1 {
            return;
        }
        self.release_resource();
        if previous & PUBLICATION_POISONED != 0 {
            return;
        }
        let was_reserved = self.reserved.swap(false, Ordering::AcqRel);
        assert!(was_reserved, "the last consumer releases a reserved slot");
    }

    fn poison(&self) {
        self.publication
            .try_update(Ordering::AcqRel, Ordering::Acquire, |publication| {
                if publication & PUBLICATION_CONSUMER_MASK == 0 {
                    return None;
                }
                Some(publication | PUBLICATION_POISONED)
            })
            .expect("a poisoned lease still owns its publication");
    }
}

pub struct LeaseSlot<T> {
    state: Arc<SlotState<T>>,
}

impl<T> LeaseSlot<T> {
    pub fn new(resource: T) -> Self {
        Self::build(resource, None)
    }

    pub fn with_release(resource: T, release: fn(&T)) -> Self {
        Self::build(resource, Some(release))
    }

    fn build(resource: T, release: Option<fn(&T)>) -> Self {
        Self {
            state: Arc::new(SlotState {
                resource,
                release,
                reserved: AtomicBool::new(false),
                publication: AtomicU32::new(0),
            }),
        }
    }

    pub fn resource(&self) -> &T {
        &self.state.resource
    }

    pub fn is_poisoned(&self) -> bool {
        self.state.is_poisoned()
    }

    pub fn is_reserved(&self) -> bool {
        self.state.reserved.load(Ordering::Acquire)
    }

    pub fn try_reserve(&self) -> Option<SlotReservation<T>> {
        if self.state.is_poisoned() {
            return None;
        }
        self.state
            .reserved
            .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
            .ok()?;
        assert_eq!(self.state.publication.load(Ordering::Acquire), 0);
        Some(SlotReservation {
            state: Some(Arc::clone(&self.state)),
        })
    }
}

pub struct SlotReservation<T> {
    state: Option<Arc<SlotState<T>>>,
}

impl<T> SlotReservation<T> {
    pub fn resource(&self) -> &T {
        &self
            .state
            .as_ref()
            .expect("a live reservation holds its slot")
            .resource
    }

    pub fn publish(
        mut self,
        metadata: FrameMetadata,
    ) -> Result<FrameLease<T>, InvalidFrameMetadata> {
        if metadata.timestamp_us <= 0 {
            return Err(InvalidFrameMetadata::Timestamp);
        }
        if !metadata.is_valid() {
            return Err(InvalidFrameMetadata::Geometry);
        }
        let state = self
            .state
            .take()
            .expect("a live reservation holds its slot");
        state.publish();
        Ok(FrameLease { state, metadata })
    }
}

impl<T> Drop for SlotReservation<T> {
    fn drop(&mut self) {
        if let Some(state) = self.state.take() {
            state.cancel_reservation();
        }
    }
}

pub struct FrameLease<T> {
    state: Arc<SlotState<T>>,
    metadata: FrameMetadata,
}

impl<T> FrameLease<T> {
    pub fn resource(&self) -> &T {
        &self.state.resource
    }

    pub fn metadata(&self) -> &FrameMetadata {
        &self.metadata
    }

    pub fn identity(&self) -> SurfaceIdentity
    where
        T: Send + Sync + 'static,
    {
        SurfaceIdentity::pooled(&self.state)
    }

    pub fn try_retain(&self) -> Option<Self> {
        if !self.state.try_retain_consumer() {
            return None;
        }
        Some(Self {
            state: Arc::clone(&self.state),
            metadata: self.metadata,
        })
    }

    pub fn poison(self) {
        self.state.poison();
    }

    pub fn is_poisoned(&self) -> bool {
        self.state.is_poisoned()
    }
}

impl<T> Drop for FrameLease<T> {
    fn drop(&mut self) {
        self.state.release_consumer();
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SinkOutcome {
    Accepted,
    Coalesced,
    Rejected,
}

impl SinkOutcome {
    pub const fn delivered(self) -> bool {
        matches!(self, Self::Accepted | Self::Coalesced)
    }
}

pub trait FrameSink<T>: Send + Sync {
    fn prepare_video(&self, preparation: &VideoPreparation) -> Result<(), String>;
    fn offer(&self, frame: FrameLease<T>) -> SinkOutcome;
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct SinkCounters {
    pub accepted: u64,
    pub coalesced: u64,
    pub rejected: u64,
}

struct MailboxState<T> {
    preparation: Option<VideoPreparation>,
    newest: Option<FrameLease<T>>,
    closed: bool,
}

pub struct FrameMailbox<T> {
    state: Mutex<MailboxState<T>>,
    ready: Condvar,
    accepted: AtomicU64,
    coalesced: AtomicU64,
    rejected: AtomicU64,
}

impl<T> Default for FrameMailbox<T> {
    fn default() -> Self {
        Self {
            state: Mutex::new(MailboxState {
                preparation: None,
                newest: None,
                closed: false,
            }),
            ready: Condvar::new(),
            accepted: AtomicU64::new(0),
            coalesced: AtomicU64::new(0),
            rejected: AtomicU64::new(0),
        }
    }
}

impl<T> FrameMailbox<T> {
    fn lock(&self) -> MutexGuard<'_, MailboxState<T>> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    pub fn preparation(&self) -> Option<VideoPreparation> {
        self.lock().preparation
    }

    pub fn take_newest(&self, timeout: Duration) -> Option<FrameLease<T>> {
        let state = self.lock();
        let (mut state, _) = self
            .ready
            .wait_timeout_while(state, timeout, |state| {
                state.newest.is_none() && !state.closed
            })
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        state.newest.take()
    }

    pub fn close(&self) {
        let released = {
            let mut state = self.lock();
            state.closed = true;
            state.newest.take()
        };
        drop(released);
        self.ready.notify_all();
    }

    pub fn counters(&self) -> SinkCounters {
        SinkCounters {
            accepted: self.accepted.load(Ordering::Acquire),
            coalesced: self.coalesced.load(Ordering::Acquire),
            rejected: self.rejected.load(Ordering::Acquire),
        }
    }

    fn count(&self, outcome: SinkOutcome) -> SinkOutcome {
        let counter = match outcome {
            SinkOutcome::Accepted => &self.accepted,
            SinkOutcome::Coalesced => &self.coalesced,
            SinkOutcome::Rejected => &self.rejected,
        };
        counter.fetch_add(1, Ordering::AcqRel);
        outcome
    }
}

impl<T: Send + Sync> FrameSink<T> for FrameMailbox<T> {
    fn prepare_video(&self, preparation: &VideoPreparation) -> Result<(), String> {
        let replaced = {
            let mut state = self.lock();
            if state.closed {
                return Err("the frame mailbox is closed".to_owned());
            }
            state.preparation = Some(*preparation);
            state.newest.take()
        };
        drop(replaced);
        Ok(())
    }

    fn offer(&self, frame: FrameLease<T>) -> SinkOutcome {
        let (outcome, replaced) = {
            let mut state = self.lock();
            let prepared = state
                .preparation
                .as_ref()
                .is_some_and(|preparation| frame.metadata().matches(preparation));
            if state.closed || !prepared {
                (SinkOutcome::Rejected, Some(frame))
            } else {
                let replaced = state.newest.replace(frame);
                let outcome = if replaced.is_some() {
                    SinkOutcome::Coalesced
                } else {
                    SinkOutcome::Accepted
                };
                (outcome, replaced)
            }
        };
        drop(replaced);
        if outcome.delivered() {
            self.ready.notify_one();
        }
        self.count(outcome)
    }
}

#[cfg(target_os = "windows")]
pub use self::windows_texture::D3d11Nv12Texture;

#[cfg(target_os = "windows")]
mod windows_texture {
    use std::os::windows::io::{AsRawHandle, OwnedHandle};
    use windows::Win32::Graphics::Direct3D11::ID3D11Texture2D;
    use windows::Win32::Graphics::Dxgi::IDXGIKeyedMutex;

    pub struct D3d11Nv12Texture {
        texture: ID3D11Texture2D,
        keyed_mutex: IDXGIKeyedMutex,
        shared_handle: OwnedHandle,
    }

    unsafe impl Send for D3d11Nv12Texture {}
    unsafe impl Sync for D3d11Nv12Texture {}

    impl D3d11Nv12Texture {
        pub fn new(
            texture: ID3D11Texture2D,
            keyed_mutex: IDXGIKeyedMutex,
            shared_handle: OwnedHandle,
        ) -> Self {
            assert!(!shared_handle.as_raw_handle().is_null());
            Self {
                texture,
                keyed_mutex,
                shared_handle,
            }
        }

        pub fn texture(&self) -> &ID3D11Texture2D {
            &self.texture
        }

        pub fn keyed_mutex(&self) -> &IDXGIKeyedMutex {
            &self.keyed_mutex
        }

        pub fn shared_handle(&self) -> &OwnedHandle {
            &self.shared_handle
        }
    }
}

#[cfg(target_os = "macos")]
pub use self::mac_pixel_buffer::{CvPixelBufferSlot, RetainedCvPixelBuffer};

#[cfg(target_os = "macos")]
mod mac_pixel_buffer {
    use super::LeaseSlot;
    use objc2_core_foundation::{CFRetained, Type};
    use objc2_core_video::CVPixelBuffer;
    use parking_lot::Mutex;

    #[derive(Clone)]
    pub struct RetainedCvPixelBuffer(CFRetained<CVPixelBuffer>);

    unsafe impl Send for RetainedCvPixelBuffer {}
    unsafe impl Sync for RetainedCvPixelBuffer {}

    impl RetainedCvPixelBuffer {
        pub fn retain(pixel_buffer: &CVPixelBuffer) -> Self {
            Self(pixel_buffer.retain())
        }

        pub fn pixel_buffer(&self) -> &CVPixelBuffer {
            &self.0
        }
    }

    #[derive(Default)]
    pub struct CvPixelBufferSlot {
        buffer: Mutex<Option<RetainedCvPixelBuffer>>,
    }

    impl CvPixelBufferSlot {
        pub fn lease_slot() -> LeaseSlot<Self> {
            LeaseSlot::with_release(Self::default(), Self::release)
        }

        pub fn fill(&self, pixel_buffer: RetainedCvPixelBuffer) {
            let mut buffer = self.buffer.lock();
            assert!(buffer.is_none(), "a reserved slot holds no pixel buffer");
            *buffer = Some(pixel_buffer);
        }

        pub fn pixel_buffer(&self) -> Option<RetainedCvPixelBuffer> {
            self.buffer.lock().clone()
        }

        pub fn is_empty(&self) -> bool {
            self.buffer.lock().is_none()
        }

        fn release(&self) {
            let released = self.buffer.lock().take();
            drop(released);
        }
    }
}
