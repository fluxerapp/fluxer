// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Condvar, Mutex, MutexGuard};
use std::time::Duration;

use super::formats::{BufferTransport, CaptureFormat, FrameColor};
use super::geometry::{CaptureGeometry, FrameSize};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LinuxVideoPreparation {
    pub transport: BufferTransport,
    pub format: CaptureFormat,
    pub size: FrameSize,
    pub output: FrameSize,
    pub frame_rate: u32,
    pub modifier: Option<u64>,
    pub color: FrameColor,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoStream {
    pub transport: BufferTransport,
    pub format: CaptureFormat,
    pub frame_rate: u32,
    pub modifier: Option<u64>,
    pub color: FrameColor,
}

impl VideoStream {
    pub fn preparation(
        self,
        visible: FrameSize,
        geometry: &CaptureGeometry,
    ) -> LinuxVideoPreparation {
        assert!(visible.is_capturable());
        let output = geometry.delivered(visible);
        match self.transport {
            BufferTransport::Dmabuf => {
                assert!(self.modifier.is_some());
                LinuxVideoPreparation {
                    transport: self.transport,
                    format: self.format,
                    size: visible,
                    output,
                    frame_rate: self.frame_rate,
                    modifier: self.modifier,
                    color: self.color,
                }
            }
            BufferTransport::MappedMemory => LinuxVideoPreparation {
                transport: self.transport,
                format: CaptureFormat::Nv12,
                size: output,
                output,
                frame_rate: self.frame_rate,
                modifier: None,
                color: match self.format {
                    CaptureFormat::Nv12 => self.color,
                    _ => FrameColor::bt709_limited(),
                },
            },
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LinuxFrameMetadata {
    pub transport: BufferTransport,
    pub format: CaptureFormat,
    pub size: FrameSize,
    pub timestamp_us: i64,
    pub color: FrameColor,
}

impl LinuxFrameMetadata {
    pub fn matches(&self, preparation: &LinuxVideoPreparation) -> bool {
        self.transport == preparation.transport
            && self.format == preparation.format
            && self.size == preparation.size
            && self.color == preparation.color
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

pub trait MailboxFrame: Send {
    fn metadata(&self) -> &LinuxFrameMetadata;
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct MailboxCounters {
    pub accepted: u64,
    pub coalesced: u64,
    pub rejected: u64,
}

struct MailboxState<T> {
    preparation: Option<LinuxVideoPreparation>,
    newest: Option<T>,
    closed: bool,
}

pub struct NewestFrameMailbox<T> {
    state: Mutex<MailboxState<T>>,
    ready: Condvar,
    accepted: AtomicU64,
    coalesced: AtomicU64,
    rejected: AtomicU64,
}

impl<T> Default for NewestFrameMailbox<T> {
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

impl<T: MailboxFrame> NewestFrameMailbox<T> {
    fn lock(&self) -> MutexGuard<'_, MailboxState<T>> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    pub fn prepare(&self, preparation: &LinuxVideoPreparation) -> Result<(), String> {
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

    pub fn preparation(&self) -> Option<LinuxVideoPreparation> {
        self.lock().preparation
    }

    pub fn offer(&self, frame: T) -> SinkOutcome {
        let (outcome, released) = {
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
        drop(released);
        if outcome.delivered() {
            self.ready.notify_one();
        }
        let counter = match outcome {
            SinkOutcome::Accepted => &self.accepted,
            SinkOutcome::Coalesced => &self.coalesced,
            SinkOutcome::Rejected => &self.rejected,
        };
        counter.fetch_add(1, Ordering::Relaxed);
        outcome
    }

    pub fn take_newest(&self, timeout: Duration) -> Option<T> {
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

    pub fn counters(&self) -> MailboxCounters {
        MailboxCounters {
            accepted: self.accepted.load(Ordering::Relaxed),
            coalesced: self.coalesced.load(Ordering::Relaxed),
            rejected: self.rejected.load(Ordering::Relaxed),
        }
    }
}
