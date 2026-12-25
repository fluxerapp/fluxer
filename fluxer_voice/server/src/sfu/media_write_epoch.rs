// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

use tokio::sync::Notify;

struct MediaWriteEpochState {
    generation: u64,
    current: AtomicBool,
    active_writers: AtomicUsize,
    idle: Notify,
}

impl MediaWriteEpochState {
    fn new(generation: u64) -> Self {
        assert!(generation > 0);
        Self {
            generation,
            current: AtomicBool::new(true),
            active_writers: AtomicUsize::new(0),
            idle: Notify::new(),
        }
    }

    fn is_current(&self) -> bool {
        self.current.load(Ordering::Acquire)
    }

    fn try_enter(self: &Arc<Self>) -> Option<MediaWritePermit> {
        if !self.is_current() {
            return None;
        }
        self.active_writers
            .try_update(Ordering::AcqRel, Ordering::Acquire, |writers| {
                writers.checked_add(1)
            })
            .expect("media write permit count exhausted");
        if self.is_current() {
            return Some(MediaWritePermit {
                state: Some(Arc::clone(self)),
            });
        }
        release_media_write_permit(self);
        None
    }

    fn invalidate(self: &Arc<Self>) -> Option<MediaWriteBarrier> {
        assert!(self.current.swap(false, Ordering::AcqRel));
        (self.active_writers.load(Ordering::Acquire) > 0).then(|| MediaWriteBarrier {
            state: Arc::clone(self),
        })
    }
}

fn release_media_write_permit(state: &MediaWriteEpochState) {
    let previous = state
        .active_writers
        .try_update(Ordering::AcqRel, Ordering::Acquire, |writers| {
            writers.checked_sub(1)
        })
        .expect("media write permit count must remain positive");
    if previous == 1 {
        state.idle.notify_waiters();
    }
}

pub(crate) struct MediaWritePermit {
    state: Option<Arc<MediaWriteEpochState>>,
}

impl MediaWritePermit {
    pub(crate) fn unfenced() -> Self {
        Self { state: None }
    }
}

impl Drop for MediaWritePermit {
    fn drop(&mut self) {
        if let Some(state) = self.state.take() {
            release_media_write_permit(&state);
        }
    }
}

pub(crate) struct MediaWriteBarrier {
    state: Arc<MediaWriteEpochState>,
}

impl MediaWriteBarrier {
    pub(crate) async fn wait(self) {
        loop {
            let idle = self.state.idle.notified();
            tokio::pin!(idle);
            idle.as_mut().enable();
            if self.state.active_writers.load(Ordering::Acquire) == 0 {
                return;
            }
            idle.as_mut().await;
        }
    }
}

struct MediaWriteEpochSource {
    current: std::sync::Mutex<Arc<MediaWriteEpochState>>,
}

impl MediaWriteEpochSource {
    fn new() -> Self {
        Self {
            current: std::sync::Mutex::new(Arc::new(MediaWriteEpochState::new(1))),
        }
    }

    fn snapshot(&self) -> Arc<MediaWriteEpochState> {
        Arc::clone(
            &self
                .current
                .lock()
                .expect("media write epoch lock poisoned"),
        )
    }

    fn advance(&self) -> Option<MediaWriteBarrier> {
        let mut current = self
            .current
            .lock()
            .expect("media write epoch lock poisoned");
        let next_generation = current
            .generation
            .checked_add(1)
            .expect("media write epoch exhausted");
        let barrier = current.invalidate();
        *current = Arc::new(MediaWriteEpochState::new(next_generation));
        barrier
    }
}

#[derive(Clone)]
pub struct PublisherSinkEpoch {
    state: Arc<MediaWriteEpochState>,
}

impl PublisherSinkEpoch {
    pub fn is_current(&self) -> bool {
        self.state.is_current()
    }

    pub(crate) fn try_enter_write(&self) -> Option<MediaWritePermit> {
        self.state.try_enter()
    }
}

impl std::fmt::Debug for PublisherSinkEpoch {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("PublisherSinkEpoch")
            .field("generation", &self.state.generation)
            .field("current", &self.state.is_current())
            .finish()
    }
}

impl PartialEq for PublisherSinkEpoch {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.state, &other.state)
    }
}

impl Eq for PublisherSinkEpoch {}

#[derive(Clone)]
pub struct SinkMediaEpoch {
    state: Option<Arc<MediaWriteEpochState>>,
}

impl SinkMediaEpoch {
    pub fn unfenced() -> Self {
        Self { state: None }
    }

    pub fn is_current(&self) -> bool {
        match &self.state {
            Some(state) => state.is_current(),
            None => true,
        }
    }

    pub(crate) fn try_enter_write(&self) -> Option<MediaWritePermit> {
        match &self.state {
            Some(state) => state.try_enter(),
            None => Some(MediaWritePermit::unfenced()),
        }
    }
}

impl std::fmt::Debug for SinkMediaEpoch {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("SinkMediaEpoch")
            .field(
                "generation",
                &self.state.as_ref().map(|state| state.generation),
            )
            .field(
                "current",
                &self.state.as_ref().map(|state| state.is_current()),
            )
            .finish()
    }
}

impl PartialEq for SinkMediaEpoch {
    fn eq(&self, other: &Self) -> bool {
        match (&self.state, &other.state) {
            (Some(left), Some(right)) => Arc::ptr_eq(left, right),
            (None, None) => true,
            _ => false,
        }
    }
}

impl Eq for SinkMediaEpoch {}

#[derive(Clone)]
pub struct SinkMediaEpochSource {
    source: Arc<MediaWriteEpochSource>,
}

impl std::fmt::Debug for SinkMediaEpochSource {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let state = self.source.snapshot();
        formatter
            .debug_struct("SinkMediaEpochSource")
            .field("generation", &state.generation)
            .field("current", &state.is_current())
            .finish()
    }
}

impl SinkMediaEpochSource {
    pub fn new() -> Self {
        Self {
            source: Arc::new(MediaWriteEpochSource::new()),
        }
    }

    pub fn snapshot(&self) -> SinkMediaEpoch {
        SinkMediaEpoch {
            state: Some(self.source.snapshot()),
        }
    }

    pub(crate) fn advance(&self) -> Option<MediaWriteBarrier> {
        self.source.advance()
    }
}

impl Default for SinkMediaEpochSource {
    fn default() -> Self {
        Self::new()
    }
}

pub struct PublisherSinkEpochSource {
    source: MediaWriteEpochSource,
}

impl std::fmt::Debug for PublisherSinkEpochSource {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let state = self.source.snapshot();
        formatter
            .debug_struct("PublisherSinkEpochSource")
            .field("generation", &state.generation)
            .field("current", &state.is_current())
            .finish()
    }
}

impl PublisherSinkEpochSource {
    pub fn new() -> Self {
        Self {
            source: MediaWriteEpochSource::new(),
        }
    }

    pub fn snapshot(&self) -> PublisherSinkEpoch {
        PublisherSinkEpoch {
            state: self.source.snapshot(),
        }
    }

    pub(crate) fn advance(&self) -> Option<MediaWriteBarrier> {
        self.source.advance()
    }
}

impl Default for PublisherSinkEpochSource {
    fn default() -> Self {
        Self::new()
    }
}
