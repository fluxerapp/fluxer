// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;

use objc2_core_video::CVPixelBuffer;
use objc2_io_surface::IOSurfaceRef;

use super::iosurface::{IOSURFACE_SLOT_CAPACITY, IoSurfaceError, IoSurfaceSlots};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SlotState {
    Free,
    Filling,
    Submitted,
    Dispatched,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RingError {
    FullDropped {
        dropped_so_far: u64,
    },
    SurfaceAllocationFailed {
        source: IoSurfaceError,
    },
    NotInitialised,
    AlreadyInitialised,
    SlotOutOfRange {
        slot_index: u32,
    },
    UnexpectedSlotState {
        slot_index: u32,
        observed: SlotState,
    },
    UnexpectedSequence {
        slot_index: u32,
        expected: u64,
        observed: u64,
    },
    UnexpectedRingIncarnation,
}

impl core::fmt::Display for RingError {
    fn fmt(&self, formatter: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            Self::FullDropped { dropped_so_far } => {
                write!(formatter, "ring full; total dropped={dropped_so_far}")
            }
            Self::SurfaceAllocationFailed { source } => {
                write!(formatter, "encoder surface allocation failed: {source}")
            }
            Self::NotInitialised => write!(formatter, "ring not initialised"),
            Self::AlreadyInitialised => write!(formatter, "ring already initialised"),
            Self::SlotOutOfRange { slot_index } => {
                write!(
                    formatter,
                    "encoder surface slot {slot_index} is out of range"
                )
            }
            Self::UnexpectedSlotState {
                slot_index,
                observed,
            } => {
                write!(
                    formatter,
                    "slot {slot_index} in unexpected state {observed:?}"
                )
            }
            Self::UnexpectedSequence {
                slot_index,
                expected,
                observed,
            } => write!(
                formatter,
                "slot {slot_index} sequence mismatch: expected={expected} observed={observed}"
            ),
            Self::UnexpectedRingIncarnation => {
                write!(
                    formatter,
                    "ready token belongs to a different ring incarnation"
                )
            }
        }
    }
}

impl std::error::Error for RingError {}

pub struct EncoderReady {
    sequence: u64,
    slot_index: u32,
    ring_incarnation: Arc<RingIncarnation>,
}

impl EncoderReady {
    pub const fn sequence(&self) -> u64 {
        self.sequence
    }

    pub const fn slot_index(&self) -> u32 {
        self.slot_index
    }
}

struct RingIncarnation;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FillSlotError<E> {
    FillFailed { source: E },
    RingFailed { source: RingError },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct FillToken {
    slot_index: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct SlotMeta {
    state: SlotState,
    sequence: u64,
}

impl SlotMeta {
    const fn fresh() -> Self {
        Self {
            state: SlotState::Free,
            sequence: 0,
        }
    }
}

pub struct EncoderInputRing {
    incarnation: Arc<RingIncarnation>,
    surfaces: Option<IoSurfaceSlots>,
    meta: Vec<SlotMeta>,
    submitted_count: u64,
    dropped_count: u64,
}

impl EncoderInputRing {
    pub fn new() -> Self {
        let ring = Self {
            incarnation: Arc::new(RingIncarnation),
            surfaces: None,
            meta: Vec::with_capacity(IOSURFACE_SLOT_CAPACITY),
            submitted_count: 0,
            dropped_count: 0,
        };
        assert!(ring.surfaces.is_none(), "fresh ring has no surfaces");
        assert!(ring.meta.is_empty(), "fresh ring has no slot state");
        ring
    }

    pub fn initialise(&mut self, width: u32, height: u32) -> Result<(), RingError> {
        if self.surfaces.is_some() {
            return Err(RingError::AlreadyInitialised);
        }
        assert!(self.meta.is_empty(), "uninitialised ring has no slot state");
        let surfaces = IoSurfaceSlots::create_nv12(width, height)
            .map_err(|source| RingError::SurfaceAllocationFailed { source })?;
        assert_eq!(surfaces.capacity(), IOSURFACE_SLOT_CAPACITY);
        self.meta.resize(IOSURFACE_SLOT_CAPACITY, SlotMeta::fresh());
        self.surfaces = Some(surfaces);
        assert_eq!(self.meta.len(), IOSURFACE_SLOT_CAPACITY);
        assert!(self.surfaces.is_some(), "initialised ring owns surfaces");
        Ok(())
    }

    pub fn fill_skip_oldest<F, E>(&mut self, fill: F) -> Result<u64, FillSlotError<E>>
    where
        F: FnOnce(u32) -> Result<(), E>,
    {
        self.require_initialised()
            .map_err(|source| FillSlotError::RingFailed { source })?;
        if self.find_free_slot().is_none() {
            self.evict_oldest_submitted();
        }
        let token = self
            .acquire_free_slot()
            .map_err(|source| FillSlotError::RingFailed { source })?;
        self.fill_and_settle(token, fill)
    }

    fn fill_and_settle<F, E>(&mut self, token: FillToken, fill: F) -> Result<u64, FillSlotError<E>>
    where
        F: FnOnce(u32) -> Result<(), E>,
    {
        let index = token.slot_index as usize;
        assert!(index < self.meta.len(), "fill token slot in range");
        assert_eq!(self.meta[index].state, SlotState::Filling);
        let outcome =
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| fill(token.slot_index)));
        match outcome {
            Ok(Ok(())) => Ok(self.commit_token(token)),
            Ok(Err(source)) => {
                self.cancel_token(token);
                Err(FillSlotError::FillFailed { source })
            }
            Err(payload) => {
                self.cancel_token(token);
                std::panic::resume_unwind(payload);
            }
        }
    }

    fn require_initialised(&self) -> Result<(), RingError> {
        if self.surfaces.is_none() {
            return Err(RingError::NotInitialised);
        }
        assert_eq!(self.meta.len(), IOSURFACE_SLOT_CAPACITY);
        Ok(())
    }

    fn acquire_free_slot(&mut self) -> Result<FillToken, RingError> {
        assert!(self.surfaces.is_some(), "acquire requires surfaces");
        assert_eq!(self.meta.len(), IOSURFACE_SLOT_CAPACITY);
        for index in 0..self.meta.len() {
            if self.meta[index].state != SlotState::Free {
                continue;
            }
            self.meta[index].state = SlotState::Filling;
            return Ok(FillToken {
                slot_index: index as u32,
            });
        }
        self.dropped_count = self
            .dropped_count
            .checked_add(1)
            .expect("encoder ring dropped count must not overflow");
        Err(RingError::FullDropped {
            dropped_so_far: self.dropped_count,
        })
    }

    fn commit_token(&mut self, token: FillToken) -> u64 {
        let index = token.slot_index as usize;
        assert!(index < self.meta.len(), "commit token slot in range");
        assert_eq!(self.meta[index].state, SlotState::Filling);
        let sequence = self
            .submitted_count
            .checked_add(1)
            .expect("encoder ring submitted count must not overflow");
        self.meta[index].state = SlotState::Submitted;
        self.meta[index].sequence = sequence;
        self.submitted_count = sequence;
        assert_eq!(self.meta[index].state, SlotState::Submitted);
        assert_eq!(self.meta[index].sequence, sequence);
        sequence
    }

    fn cancel_token(&mut self, token: FillToken) {
        let index = token.slot_index as usize;
        assert!(index < self.meta.len(), "cancel token slot in range");
        assert_eq!(self.meta[index].state, SlotState::Filling);
        self.meta[index].state = SlotState::Free;
        assert_eq!(self.meta[index].state, SlotState::Free);
    }

    fn evict_oldest_submitted(&mut self) {
        let mut chosen: Option<usize> = None;
        let mut chosen_sequence = u64::MAX;
        for (index, meta) in self.meta.iter().enumerate() {
            if meta.state != SlotState::Submitted {
                continue;
            }
            if meta.sequence < chosen_sequence {
                chosen_sequence = meta.sequence;
                chosen = Some(index);
            }
        }
        let Some(index) = chosen else {
            return;
        };
        assert_eq!(self.meta[index].state, SlotState::Submitted);
        assert_ne!(chosen_sequence, u64::MAX);
        self.meta[index].state = SlotState::Free;
        self.dropped_count = self
            .dropped_count
            .checked_add(1)
            .expect("encoder ring dropped count must not overflow");
    }

    pub fn poll_next_ready(&mut self) -> Result<Option<EncoderReady>, RingError> {
        self.require_initialised()?;
        let mut chosen: Option<usize> = None;
        let mut chosen_sequence = u64::MAX;
        for (index, meta) in self.meta.iter().enumerate() {
            if meta.state != SlotState::Submitted {
                continue;
            }
            if meta.sequence < chosen_sequence {
                chosen_sequence = meta.sequence;
                chosen = Some(index);
            }
        }
        let Some(index) = chosen else {
            return Ok(None);
        };
        assert_eq!(self.meta[index].state, SlotState::Submitted);
        assert_ne!(chosen_sequence, u64::MAX);
        self.meta[index].state = SlotState::Dispatched;
        Ok(Some(EncoderReady {
            sequence: self.meta[index].sequence,
            slot_index: index as u32,
            ring_incarnation: Arc::clone(&self.incarnation),
        }))
    }

    pub fn release_completed(&mut self, ready: EncoderReady) -> Result<(), RingError> {
        self.require_initialised()?;
        if !Arc::ptr_eq(&ready.ring_incarnation, &self.incarnation) {
            return Err(RingError::UnexpectedRingIncarnation);
        }
        let index = ready.slot_index as usize;
        if index >= self.meta.len() {
            return Err(RingError::SlotOutOfRange {
                slot_index: ready.slot_index,
            });
        }
        let observed = self.meta[index].state;
        if observed != SlotState::Dispatched {
            return Err(RingError::UnexpectedSlotState {
                slot_index: ready.slot_index,
                observed,
            });
        }
        let expected = self.meta[index].sequence;
        if ready.sequence != expected {
            return Err(RingError::UnexpectedSequence {
                slot_index: ready.slot_index,
                expected,
                observed: ready.sequence,
            });
        }
        self.meta[index].state = SlotState::Free;
        assert_eq!(self.meta[index].state, SlotState::Free);
        Ok(())
    }

    pub fn capacity(&self) -> usize {
        self.require_initialised()
            .expect("encoder ring capacity requires initialisation");
        assert_eq!(self.meta.len(), IOSURFACE_SLOT_CAPACITY);
        IOSURFACE_SLOT_CAPACITY
    }

    pub fn submitted_count(&self) -> u64 {
        self.submitted_count
    }

    pub fn slot_iosurface(&self, slot_index: u32) -> Result<&IOSurfaceRef, RingError> {
        self.require_initialised()?;
        let surfaces = self
            .surfaces
            .as_ref()
            .expect("initialised ring owns IOSurfaces");
        surfaces
            .surface(slot_index)
            .ok_or(RingError::SlotOutOfRange { slot_index })
    }

    pub fn slot_pixel_buffer(&self, slot_index: u32) -> Result<&CVPixelBuffer, RingError> {
        self.require_initialised()?;
        let surfaces = self
            .surfaces
            .as_ref()
            .expect("initialised ring owns IOSurfaces");
        surfaces
            .pixel_buffer(slot_index)
            .ok_or(RingError::SlotOutOfRange { slot_index })
    }

    fn find_free_slot(&self) -> Option<usize> {
        for (index, meta) in self.meta.iter().enumerate() {
            if meta.state == SlotState::Free {
                return Some(index);
            }
        }
        None
    }
}

impl Default for EncoderInputRing {
    fn default() -> Self {
        Self::new()
    }
}
