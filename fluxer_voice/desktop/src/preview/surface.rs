// SPDX-License-Identifier: AGPL-3.0-or-later

use std::any::Any;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError, Weak};

use crate::video::format::VideoRect;
use crate::video::lease::ColorMetadata;

pub const PREVIEW_SURFACE_SLOTS_MAX: usize = 12;
pub const PREVIEW_ACK_TIMEOUT_US: u64 = 250_000;
pub const PREVIEW_REFUSED_QUEUED_MAX: usize = PREVIEW_SURFACE_SLOTS_MAX;
pub const PREVIEW_PLANES_MAX: usize = 4;
pub const PREVIEW_MESSAGE_MAGIC: u32 = 0x4656_5053;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SurfacePixelFormat {
    Nv12,
    Bgra,
    Rgba,
}

impl SurfacePixelFormat {
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Nv12 => "nv12",
            Self::Bgra => "bgra",
            Self::Rgba => "rgba",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SurfaceLayout {
    pub width: u32,
    pub height: u32,
    pub format: SurfacePixelFormat,
    pub visible: VideoRect,
}

impl SurfaceLayout {
    #[must_use]
    pub const fn whole(width: u32, height: u32, format: SurfacePixelFormat) -> Self {
        Self {
            width,
            height,
            format,
            visible: VideoRect::full(width, height),
        }
    }

    #[must_use]
    pub const fn cropped(
        width: u32,
        height: u32,
        format: SurfacePixelFormat,
        visible: VideoRect,
    ) -> Option<Self> {
        if visible.left < visible.right
            && visible.top < visible.bottom
            && visible.right <= width
            && visible.bottom <= height
        {
            Some(Self {
                width,
                height,
                format,
                visible,
            })
        } else {
            None
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SurfacePlane {
    pub fd_index: u32,
    pub offset: u32,
    pub stride: u32,
    pub size: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SurfaceExport {
    pub slot: u32,
    pub layout: SurfaceLayout,
    pub color: ColorMetadata,
    pub nt_handle: Option<i64>,
    pub modifier: Option<u64>,
    pub planes: Vec<SurfacePlane>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SurfaceFrame {
    pub slot: u32,
    pub seq: u32,
    pub timestamp_us: u64,
    pub width: u32,
    pub height: u32,
}

pub struct PreviewHold {
    _hold: Box<dyn Any + Send>,
}

impl PreviewHold {
    pub fn new<T: Send + 'static>(hold: T) -> Self {
        Self {
            _hold: Box::new(hold),
        }
    }
}

enum Life {
    Pooled(Weak<dyn Any + Send + Sync>),
    Retained { _keep: PreviewHold },
}

pub struct SurfaceIdentity {
    key: u64,
    life: Life,
}

impl SurfaceIdentity {
    pub fn pooled<T: Send + Sync + 'static>(object: &Arc<T>) -> Self {
        let weak: Weak<T> = Arc::downgrade(object);
        Self {
            key: Arc::as_ptr(object) as usize as u64,
            life: Life::Pooled(weak),
        }
    }

    pub fn retained<T: Send + 'static>(id: u64, keep: T) -> Self {
        Self {
            key: id,
            life: Life::Retained {
                _keep: PreviewHold::new(keep),
            },
        }
    }

    #[must_use]
    pub fn is_alive(&self) -> bool {
        match &self.life {
            Life::Pooled(weak) => weak.strong_count() > 0,
            Life::Retained { .. } => true,
        }
    }

    fn same(&self, other: &Self) -> bool {
        self.key == other.key
            && matches!(
                (&self.life, &other.life),
                (Life::Pooled(_), Life::Pooled(_)) | (Life::Retained { .. }, Life::Retained { .. })
            )
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Registration {
    Known(u32),
    Fresh(u32),
    Refused,
}

struct RegistryEntry {
    identity: SurfaceIdentity,
    slot: u32,
    layout: SurfaceLayout,
    used: u64,
    refused: bool,
}

#[derive(Default)]
pub struct SurfaceRegistry {
    entries: Vec<RegistryEntry>,
    next_slot: u32,
    tick: u64,
}

impl SurfaceRegistry {
    pub fn register(
        &mut self,
        identity: SurfaceIdentity,
        layout: SurfaceLayout,
        retired: &mut Vec<u32>,
    ) -> Registration {
        self.tick += 1;
        let tick = self.tick;
        self.entries.retain(|entry| {
            let keep = entry.layout == layout && entry.identity.is_alive();
            if !keep && !entry.refused {
                retired.push(entry.slot);
            }
            keep
        });
        if let Some(entry) = self
            .entries
            .iter_mut()
            .find(|entry| entry.identity.same(&identity))
        {
            entry.used = tick;
            return if entry.refused {
                Registration::Refused
            } else {
                Registration::Known(entry.slot)
            };
        }
        if self.entries.len() == PREVIEW_SURFACE_SLOTS_MAX
            && let Some(oldest) = self
                .entries
                .iter()
                .enumerate()
                .min_by_key(|(_, entry)| entry.used)
                .map(|(index, _)| index)
        {
            let evicted = self.entries.swap_remove(oldest);
            if !evicted.refused {
                retired.push(evicted.slot);
            }
        }
        self.next_slot = self.next_slot.checked_add(1).unwrap_or(1);
        let slot = self.next_slot;
        self.entries.push(RegistryEntry {
            identity,
            slot,
            layout,
            used: tick,
            refused: false,
        });
        assert!(self.entries.len() <= PREVIEW_SURFACE_SLOTS_MAX);
        Registration::Fresh(slot)
    }

    pub fn refuse(&mut self, slot: u32) -> bool {
        match self.entries.iter_mut().find(|entry| entry.slot == slot) {
            Some(entry) if !entry.refused => {
                entry.refused = true;
                true
            }
            _ => false,
        }
    }

    pub fn forget(&mut self, slot: u32) {
        self.entries.retain(|entry| entry.slot != slot);
    }

    pub fn clear(&mut self, retired: &mut Vec<u32>) {
        retired.extend(
            self.entries
                .iter()
                .filter(|entry| !entry.refused)
                .map(|entry| entry.slot),
        );
        self.entries.clear();
    }

    #[must_use]
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }
}

struct Lent {
    seq: u32,
    lent_us: u64,
    _hold: PreviewHold,
}

#[derive(Default)]
pub struct PreviewLease {
    inflight: Option<Lent>,
    shown: Option<Lent>,
    next_seq: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LeaseState {
    Free,
    Busy,
    TimedOut,
}

impl PreviewLease {
    pub fn acknowledge(&mut self, acked_seq: u32) -> bool {
        if self
            .inflight
            .as_ref()
            .is_some_and(|inflight| inflight.seq == acked_seq)
        {
            self.shown = self.inflight.take();
            return true;
        }
        false
    }

    pub fn state(&mut self, now_us: u64) -> LeaseState {
        let Some(inflight) = &self.inflight else {
            return LeaseState::Free;
        };
        if now_us.saturating_sub(inflight.lent_us) < PREVIEW_ACK_TIMEOUT_US {
            return LeaseState::Busy;
        }
        self.inflight = None;
        LeaseState::TimedOut
    }

    pub fn lend(&mut self, hold: PreviewHold, now_us: u64) -> u32 {
        assert!(
            self.inflight.is_none(),
            "one preview frame is in flight at most"
        );
        self.next_seq = self.next_seq.checked_add(1).unwrap_or(1);
        self.inflight = Some(Lent {
            seq: self.next_seq,
            lent_us: now_us,
            _hold: hold,
        });
        self.next_seq
    }

    pub fn release(&mut self) {
        self.inflight = None;
        self.shown = None;
    }

    #[must_use]
    pub fn held(&self) -> usize {
        usize::from(self.inflight.is_some()) + usize::from(self.shown.is_some())
    }

    #[must_use]
    pub fn inflight_seq(&self) -> Option<u32> {
        self.inflight.as_ref().map(|inflight| inflight.seq)
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PreviewCountersSnapshot {
    pub announced: u64,
    pub acked: u64,
    pub skipped_busy: u64,
    pub ack_timeouts: u64,
    pub exported: u64,
    pub export_failures: u64,
    pub retired: u64,
    pub refused: u64,
    pub discarded: u64,
}

#[derive(Debug, Default)]
pub struct PreviewCounters {
    announced: AtomicU64,
    acked: AtomicU64,
    skipped_busy: AtomicU64,
    ack_timeouts: AtomicU64,
    exported: AtomicU64,
    export_failures: AtomicU64,
    retired: AtomicU64,
    refused: AtomicU64,
    discarded: AtomicU64,
}

fn bump(counter: &AtomicU64, by: u64) {
    counter.fetch_add(by, Ordering::Relaxed);
}

impl PreviewCounters {
    pub fn announced(&self) {
        bump(&self.announced, 1);
    }

    pub fn acked(&self) {
        bump(&self.acked, 1);
    }

    pub fn skipped_busy(&self) {
        bump(&self.skipped_busy, 1);
    }

    pub fn ack_timeout(&self) {
        bump(&self.ack_timeouts, 1);
    }

    pub fn exported(&self) {
        bump(&self.exported, 1);
    }

    pub fn export_failed(&self) {
        bump(&self.export_failures, 1);
    }

    pub fn retired(&self, count: usize) {
        bump(&self.retired, count as u64);
    }

    pub fn refused(&self) {
        bump(&self.refused, 1);
    }

    pub fn discarded(&self) {
        bump(&self.discarded, 1);
    }

    #[must_use]
    pub fn snapshot(&self) -> PreviewCountersSnapshot {
        PreviewCountersSnapshot {
            announced: self.announced.load(Ordering::Relaxed),
            acked: self.acked.load(Ordering::Relaxed),
            skipped_busy: self.skipped_busy.load(Ordering::Relaxed),
            ack_timeouts: self.ack_timeouts.load(Ordering::Relaxed),
            exported: self.exported.load(Ordering::Relaxed),
            export_failures: self.export_failures.load(Ordering::Relaxed),
            retired: self.retired.load(Ordering::Relaxed),
            refused: self.refused.load(Ordering::Relaxed),
            discarded: self.discarded.load(Ordering::Relaxed),
        }
    }
}

#[derive(Default)]
pub struct PreviewSurfaces {
    enabled: AtomicBool,
    acked_seq: AtomicU32,
    endpoint_version: AtomicU32,
    endpoint: Mutex<Option<String>>,
    refused: Mutex<Vec<u32>>,
    frame: Mutex<Option<SurfaceFrame>>,
    pub counters: PreviewCounters,
}

impl PreviewSurfaces {
    pub fn set_enabled(&self, enabled: bool) {
        self.enabled.store(enabled, Ordering::Release);
        if !enabled {
            *self.frame.lock().unwrap_or_else(PoisonError::into_inner) = None;
        }
    }

    #[must_use]
    pub fn enabled(&self) -> bool {
        self.enabled.load(Ordering::Acquire)
    }

    pub fn acknowledge(&self, seq: u32) {
        self.acked_seq.store(seq, Ordering::Release);
    }

    #[must_use]
    pub fn acked_seq(&self) -> u32 {
        self.acked_seq.load(Ordering::Acquire)
    }

    pub fn set_endpoint(&self, endpoint: Option<String>) {
        *self.endpoint.lock().unwrap_or_else(PoisonError::into_inner) = endpoint;
        self.endpoint_version.fetch_add(1, Ordering::AcqRel);
    }

    #[must_use]
    pub fn endpoint_version(&self) -> u32 {
        self.endpoint_version.load(Ordering::Acquire)
    }

    #[must_use]
    pub fn endpoint(&self) -> Option<String> {
        self.endpoint
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clone()
    }

    pub fn refuse(&self, slot: u32) {
        let mut refused = self.refused.lock().unwrap_or_else(PoisonError::into_inner);
        if refused.len() < PREVIEW_REFUSED_QUEUED_MAX && !refused.contains(&slot) {
            refused.push(slot);
        }
    }

    pub fn take_refused(&self, into: &mut Vec<u32>) {
        let mut refused = self.refused.lock().unwrap_or_else(PoisonError::into_inner);
        into.append(&mut refused);
    }

    pub fn publish_frame(&self, frame: SurfaceFrame) {
        *self.frame.lock().unwrap_or_else(PoisonError::into_inner) = Some(frame);
    }

    #[must_use]
    pub fn take_frame(&self) -> Option<SurfaceFrame> {
        self.frame
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take()
    }
}

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum SurfaceError {
    #[error("the preview surface endpoint is not valid: {0}")]
    Endpoint(String),
    #[error("the preview surface channel failed: {0}")]
    Channel(String),
    #[error("the preview surface could not be exported: {0}")]
    Export(String),
    #[error("the preview surface channel is full")]
    WouldBlock,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct WireMessage {
    pub slot: u32,
    pub fd_count: u32,
}

pub const WIRE_MESSAGE_LEN: usize = 12;

impl WireMessage {
    #[must_use]
    pub fn encode(self) -> [u8; WIRE_MESSAGE_LEN] {
        let mut bytes = [0u8; WIRE_MESSAGE_LEN];
        bytes[0..4].copy_from_slice(&PREVIEW_MESSAGE_MAGIC.to_le_bytes());
        bytes[4..8].copy_from_slice(&self.slot.to_le_bytes());
        bytes[8..12].copy_from_slice(&self.fd_count.to_le_bytes());
        bytes
    }

    #[must_use]
    pub fn decode(bytes: &[u8]) -> Option<Self> {
        if bytes.len() != WIRE_MESSAGE_LEN {
            return None;
        }
        let word = |at: usize| {
            u32::from_le_bytes([bytes[at], bytes[at + 1], bytes[at + 2], bytes[at + 3]])
        };
        if word(0) != PREVIEW_MESSAGE_MAGIC {
            return None;
        }
        let message = Self {
            slot: word(4),
            fd_count: word(8),
        };
        (message.slot != 0 && message.fd_count as usize <= PREVIEW_PLANES_MAX).then_some(message)
    }
}
