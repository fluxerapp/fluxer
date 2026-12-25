// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::UnsafeCell;
use std::fmt;
use std::ops::Deref;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU32, AtomicUsize, Ordering};

use crate::media_contract::VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX;
use bytes::Bytes;
use crossbeam_queue::ArrayQueue;

pub const DEPACKETIZER_PRIVATE_SLOTS_PER_LANE: usize = 2;
pub const DEPACKETIZER_PRIVATE_BYTES_MAX: usize = 128 * 1024;
pub const DEPACKETIZER_SHARED_MEDIUM_BYTES_MAX: usize = 512 * 1024;
pub const DEPACKETIZER_SHARED_LARGE_BYTES_MAX: usize = 1024 * 1024;
pub const DEPACKETIZER_SHARED_MEDIUM_SLOT_COUNT: usize = 16;
pub const DEPACKETIZER_SHARED_LARGE_SLOT_COUNT: usize = 8;
pub const DEPACKETIZER_SHARED_JUMBO_SLOT_COUNT: usize = 4;

const SLOT_OWNER_NONE: usize = usize::MAX;
const SLOT_STATE_FREE: u8 = 0;
const SLOT_STATE_FILLING: u8 = 1;
const SLOT_STATE_READY: u8 = 2;

const _: () = {
    assert!(DEPACKETIZER_PRIVATE_SLOTS_PER_LANE == 2);
    assert!(DEPACKETIZER_PRIVATE_BYTES_MAX > 0);
    assert!(DEPACKETIZER_PRIVATE_BYTES_MAX < DEPACKETIZER_SHARED_MEDIUM_BYTES_MAX);
    assert!(DEPACKETIZER_SHARED_MEDIUM_BYTES_MAX < DEPACKETIZER_SHARED_LARGE_BYTES_MAX);
    assert!(DEPACKETIZER_SHARED_LARGE_BYTES_MAX < VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX);
    assert!(DEPACKETIZER_SHARED_MEDIUM_SLOT_COUNT > 0);
    assert!(DEPACKETIZER_SHARED_LARGE_SLOT_COUNT > 0);
    assert!(DEPACKETIZER_SHARED_JUMBO_SLOT_COUNT > 0);
};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct DepacketizerPayloadArenaConfig {
    lane_count: usize,
    shared_medium_slot_count: usize,
    shared_large_slot_count: usize,
    shared_jumbo_slot_count: usize,
}

impl DepacketizerPayloadArenaConfig {
    pub const fn native(lane_count: usize) -> Self {
        assert!(lane_count > 0);
        Self {
            lane_count,
            shared_medium_slot_count: DEPACKETIZER_SHARED_MEDIUM_SLOT_COUNT,
            shared_large_slot_count: DEPACKETIZER_SHARED_LARGE_SLOT_COUNT,
            shared_jumbo_slot_count: DEPACKETIZER_SHARED_JUMBO_SLOT_COUNT,
        }
    }

    pub const fn standalone() -> Self {
        Self {
            lane_count: 1,
            shared_medium_slot_count: 1,
            shared_large_slot_count: 1,
            shared_jumbo_slot_count: 1,
        }
    }

    pub const fn lane_count(self) -> usize {
        self.lane_count
    }
}

pub const fn depacketizer_payload_arena_bytes(config: DepacketizerPayloadArenaConfig) -> usize {
    assert!(config.lane_count > 0);
    assert!(config.shared_medium_slot_count > 0);
    assert!(config.shared_large_slot_count > 0);
    assert!(config.shared_jumbo_slot_count > 0);
    let private_slot_count = config
        .lane_count
        .checked_mul(DEPACKETIZER_PRIVATE_SLOTS_PER_LANE)
        .expect("depacketizer private slot count fits usize");
    let private_bytes = private_slot_count
        .checked_mul(DEPACKETIZER_PRIVATE_BYTES_MAX)
        .expect("depacketizer private payload bytes fit usize");
    let medium_bytes = config
        .shared_medium_slot_count
        .checked_mul(DEPACKETIZER_SHARED_MEDIUM_BYTES_MAX)
        .expect("depacketizer medium payload bytes fit usize");
    let large_bytes = config
        .shared_large_slot_count
        .checked_mul(DEPACKETIZER_SHARED_LARGE_BYTES_MAX)
        .expect("depacketizer large payload bytes fit usize");
    let jumbo_bytes = config
        .shared_jumbo_slot_count
        .checked_mul(VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX)
        .expect("depacketizer jumbo payload bytes fit usize");
    private_bytes
        .checked_add(medium_bytes)
        .expect("depacketizer fixed payload bytes fit usize")
        .checked_add(large_bytes)
        .expect("depacketizer large total bytes fit usize")
        .checked_add(jumbo_bytes)
        .expect("depacketizer arena payload bytes fit usize")
}

const _: () = assert!(
    depacketizer_payload_arena_bytes(DepacketizerPayloadArenaConfig::standalone()) == 6_029_395
);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DepacketizerPayloadClass {
    SharedMedium,
    SharedLarge,
    SharedJumbo,
}

impl DepacketizerPayloadClass {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::SharedMedium => "shared-medium",
            Self::SharedLarge => "shared-large",
            Self::SharedJumbo => "shared-jumbo",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DepacketizerPayloadAdmissionError {
    SharedPermitBusy,
    SharedClassExhausted { class: DepacketizerPayloadClass },
}

impl DepacketizerPayloadAdmissionError {
    pub const fn reason(self) -> &'static str {
        match self {
            Self::SharedPermitBusy => "depacketizer-shared-permit-busy",
            Self::SharedClassExhausted {
                class: DepacketizerPayloadClass::SharedMedium,
            } => "depacketizer-shared-medium-exhausted",
            Self::SharedClassExhausted {
                class: DepacketizerPayloadClass::SharedLarge,
            } => "depacketizer-shared-large-exhausted",
            Self::SharedClassExhausted {
                class: DepacketizerPayloadClass::SharedJumbo,
            } => "depacketizer-shared-jumbo-exhausted",
        }
    }
}

impl fmt::Display for DepacketizerPayloadAdmissionError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::SharedPermitBusy => {
                formatter.write_str("depacketizer lane already retains a shared payload")
            }
            Self::SharedClassExhausted { class } => {
                write!(
                    formatter,
                    "depacketizer {} payload class is exhausted",
                    class.as_str()
                )
            }
        }
    }
}

impl std::error::Error for DepacketizerPayloadAdmissionError {}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DepacketizerPayloadFinalizeError {
    EmptyPayload,
    PayloadTooLarge { offered: usize, limit: usize },
}

impl DepacketizerPayloadFinalizeError {
    pub const fn reason(self) -> &'static str {
        match self {
            Self::EmptyPayload => "depacketizer-empty-payload",
            Self::PayloadTooLarge { .. } => "depacketizer-payload-too-large",
        }
    }
}

impl fmt::Display for DepacketizerPayloadFinalizeError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::EmptyPayload => formatter.write_str("depacketized payload must be non-empty"),
            Self::PayloadTooLarge { offered, limit } => write!(
                formatter,
                "depacketized payload length {offered} exceeds {limit}"
            ),
        }
    }
}

impl std::error::Error for DepacketizerPayloadFinalizeError {}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DepacketizerPayloadLaneRegistrationError {
    Capacity,
    DuplicateSsrc,
}

impl fmt::Display for DepacketizerPayloadLaneRegistrationError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Capacity => formatter.write_str("depacketizer payload lane capacity exhausted"),
            Self::DuplicateSsrc => {
                formatter.write_str("depacketizer payload lane SSRC already registered")
            }
        }
    }
}

impl std::error::Error for DepacketizerPayloadLaneRegistrationError {}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum DepacketizerPayloadWriteError {
    Admission(DepacketizerPayloadAdmissionError),
    Finalize(DepacketizerPayloadFinalizeError),
}

#[derive(Clone)]
pub struct DepacketizerPayloadArena {
    inner: Arc<DepacketizerPayloadArenaInner>,
}

#[derive(Clone)]
pub struct DepacketizerPayloadLane {
    registration: Arc<DepacketizerPayloadLaneRegistration>,
}

pub(crate) struct DepacketizerPayloadWriteLease {
    registration: Option<Arc<DepacketizerPayloadLaneRegistration>>,
    slot_id: DepacketizerPayloadSlotId,
    len: usize,
}

pub struct DepacketizedVideoPayload {
    registration: Option<Arc<DepacketizerPayloadLaneRegistration>>,
    slot_id: DepacketizerPayloadSlotId,
    len: usize,
}

struct DepacketizerPayloadArenaInner {
    lanes: Box<[DepacketizerPayloadLaneState]>,
    free_lanes: ArrayQueue<usize>,
    private_slots: Box<[DepacketizerPayloadSlot]>,
    shared_medium: DepacketizerPayloadSharedClass,
    shared_large: DepacketizerPayloadSharedClass,
    shared_jumbo: DepacketizerPayloadSharedClass,
}

struct DepacketizerPayloadLaneRegistration {
    arena: Arc<DepacketizerPayloadArenaInner>,
    lane_index: usize,
    ssrc: u32,
}

struct DepacketizerPayloadLaneState {
    owner_ssrc: AtomicU32,
    shared_in_flight: AtomicBool,
    private_cursor: AtomicUsize,
}

struct DepacketizerPayloadSharedClass {
    class: DepacketizerPayloadClass,
    slots: Box<[DepacketizerPayloadSlot]>,
    free: ArrayQueue<usize>,
}

struct DepacketizerPayloadSlot {
    storage: UnsafeCell<Box<[u8]>>,
    state: AtomicU8,
    owner_lane: AtomicUsize,
    location: DepacketizerPayloadSlotId,
}

unsafe impl Send for DepacketizerPayloadSlot {}
unsafe impl Sync for DepacketizerPayloadSlot {}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum DepacketizerPayloadSlotId {
    Private {
        lane_index: usize,
        reservation_index: usize,
    },
    Shared {
        class: DepacketizerPayloadClass,
        slot_index: usize,
    },
}

impl DepacketizerPayloadArena {
    pub fn new(config: DepacketizerPayloadArenaConfig) -> Self {
        let lane_count = config.lane_count;
        assert!(lane_count > 0);
        assert!(config.shared_medium_slot_count > 0);
        assert!(config.shared_large_slot_count > 0);
        assert!(config.shared_jumbo_slot_count > 0);
        let lanes = new_lane_states(lane_count);
        let free_lanes = new_index_queue(lane_count);
        let private_slots = new_private_slots(lane_count);
        let shared_medium = DepacketizerPayloadSharedClass::new(
            DepacketizerPayloadClass::SharedMedium,
            config.shared_medium_slot_count,
            DEPACKETIZER_SHARED_MEDIUM_BYTES_MAX,
        );
        let shared_large = DepacketizerPayloadSharedClass::new(
            DepacketizerPayloadClass::SharedLarge,
            config.shared_large_slot_count,
            DEPACKETIZER_SHARED_LARGE_BYTES_MAX,
        );
        let shared_jumbo = DepacketizerPayloadSharedClass::new(
            DepacketizerPayloadClass::SharedJumbo,
            config.shared_jumbo_slot_count,
            VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX,
        );
        let inner = Arc::new(DepacketizerPayloadArenaInner {
            lanes,
            free_lanes,
            private_slots,
            shared_medium,
            shared_large,
            shared_jumbo,
        });
        assert_eq!(inner.free_lanes.len(), lane_count);
        assert_eq!(
            inner.payload_bytes(),
            depacketizer_payload_arena_bytes(config)
        );
        Self { inner }
    }

    pub fn register_lane(
        &self,
        ssrc: u32,
    ) -> Result<DepacketizerPayloadLane, DepacketizerPayloadLaneRegistrationError> {
        assert!(ssrc != 0);
        if self.inner.lane_for_ssrc(ssrc).is_some() {
            return Err(DepacketizerPayloadLaneRegistrationError::DuplicateSsrc);
        }
        let Some(lane_index) = self.inner.free_lanes.pop() else {
            return Err(DepacketizerPayloadLaneRegistrationError::Capacity);
        };
        let lane = &self.inner.lanes[lane_index];
        let claimed =
            lane.owner_ssrc
                .compare_exchange(0, ssrc, Ordering::AcqRel, Ordering::Acquire);
        assert!(claimed.is_ok());
        if self.inner.duplicate_lane_exists(lane_index, ssrc) {
            lane.owner_ssrc.store(0, Ordering::Release);
            assert!(self.inner.free_lanes.push(lane_index).is_ok());
            return Err(DepacketizerPayloadLaneRegistrationError::DuplicateSsrc);
        }
        assert!(!lane.shared_in_flight.load(Ordering::Acquire));
        let registration = Arc::new(DepacketizerPayloadLaneRegistration {
            arena: Arc::clone(&self.inner),
            lane_index,
            ssrc,
        });
        Ok(DepacketizerPayloadLane { registration })
    }
}

impl DepacketizerPayloadLane {
    pub fn standalone() -> Self {
        let arena = DepacketizerPayloadArena::new(DepacketizerPayloadArenaConfig::standalone());
        arena
            .register_lane(1)
            .expect("single-lane standalone depacketizer arena has capacity")
    }

    pub fn ssrc(&self) -> u32 {
        self.registration.assert_registered();
        self.registration.ssrc
    }

    pub(crate) fn try_acquire(
        &self,
    ) -> Result<DepacketizerPayloadWriteLease, DepacketizerPayloadAdmissionError> {
        self.registration.assert_registered();
        if let Some(slot_id) = self.registration.try_acquire_private() {
            return Ok(DepacketizerPayloadWriteLease {
                registration: Some(Arc::clone(&self.registration)),
                slot_id,
                len: 0,
            });
        }
        self.registration.try_acquire_initial_shared()
    }
}

impl DepacketizerPayloadWriteLease {
    pub(crate) fn len(&self) -> usize {
        self.assert_filling();
        self.len
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub(crate) fn append(&mut self, bytes: &[u8]) -> Result<(), DepacketizerPayloadWriteError> {
        self.assert_filling();
        let required =
            self.len
                .checked_add(bytes.len())
                .ok_or(DepacketizerPayloadWriteError::Finalize(
                    DepacketizerPayloadFinalizeError::PayloadTooLarge {
                        offered: usize::MAX,
                        limit: VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX,
                    },
                ))?;
        self.ensure_capacity(required)?;
        let previous_len = self.len;
        let capacity = self.slot().capacity();
        self.storage_mut()[previous_len..required].copy_from_slice(bytes);
        self.len = required;
        assert!(self.len <= capacity);
        Ok(())
    }

    pub(crate) fn resize(&mut self, new_len: usize) -> Result<(), DepacketizerPayloadWriteError> {
        self.assert_filling();
        if new_len > VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX {
            return Err(DepacketizerPayloadWriteError::Finalize(
                DepacketizerPayloadFinalizeError::PayloadTooLarge {
                    offered: new_len,
                    limit: VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX,
                },
            ));
        }
        if new_len > self.len {
            self.ensure_capacity(new_len)?;
            let previous_len = self.len;
            self.storage_mut()[previous_len..new_len].fill(0);
        }
        self.len = new_len;
        assert!(self.len <= self.slot().capacity());
        Ok(())
    }

    pub(crate) fn truncate(&mut self, new_len: usize) {
        self.assert_filling();
        assert!(new_len <= self.len);
        self.len = new_len;
    }

    pub(crate) fn bytes(&self) -> &[u8] {
        self.assert_filling();
        &self.slot().storage()[..self.len]
    }

    pub(crate) fn copy_within(&mut self, source: std::ops::Range<usize>, destination: usize) {
        self.assert_filling();
        assert!(source.start <= source.end);
        assert!(source.end <= self.len);
        let copied_len = source.end - source.start;
        assert!(destination + copied_len <= self.len);
        self.storage_mut().copy_within(source, destination);
    }

    pub(crate) fn write_at(&mut self, offset: usize, bytes: &[u8]) {
        self.assert_filling();
        let end = offset
            .checked_add(bytes.len())
            .expect("bounded depacketizer write end fits usize");
        assert!(end <= self.len);
        self.storage_mut()[offset..end].copy_from_slice(bytes);
    }

    pub(crate) fn finish(
        mut self,
    ) -> Result<DepacketizedVideoPayload, DepacketizerPayloadFinalizeError> {
        if self.len == 0 {
            return Err(DepacketizerPayloadFinalizeError::EmptyPayload);
        }
        assert!(self.len <= VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX);
        let registration = self
            .registration
            .as_ref()
            .expect("depacketizer write lease owns its lane registration");
        let slot = registration.arena.slot(self.slot_id);
        let transitioned = slot.state.compare_exchange(
            SLOT_STATE_FILLING,
            SLOT_STATE_READY,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        assert!(transitioned.is_ok());
        let registration = self
            .registration
            .take()
            .expect("finished depacketizer write lease owns its lane registration");
        Ok(DepacketizedVideoPayload {
            registration: Some(registration),
            slot_id: self.slot_id,
            len: self.len,
        })
    }

    fn ensure_capacity(&mut self, required: usize) -> Result<(), DepacketizerPayloadWriteError> {
        if required > VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX {
            return Err(DepacketizerPayloadWriteError::Finalize(
                DepacketizerPayloadFinalizeError::PayloadTooLarge {
                    offered: required,
                    limit: VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX,
                },
            ));
        }
        if required <= self.slot().capacity() {
            return Ok(());
        }
        let class = class_for_len(required);
        self.upgrade_to_shared(class)
            .map_err(DepacketizerPayloadWriteError::Admission)
    }

    fn upgrade_to_shared(
        &mut self,
        class: DepacketizerPayloadClass,
    ) -> Result<(), DepacketizerPayloadAdmissionError> {
        let registration = self
            .registration
            .as_ref()
            .expect("depacketizer write lease owns its lane registration");
        let permit_acquired = registration.acquire_upgrade_permit(self.slot_id)?;
        let target = match registration.try_acquire_shared_slot(class) {
            Ok(target) => target,
            Err(error) => {
                registration.release_failed_upgrade_permit(permit_acquired);
                return Err(error);
            }
        };
        let source = registration.arena.slot(self.slot_id);
        let destination = registration.arena.slot(target);
        unsafe {
            std::ptr::copy_nonoverlapping(source.data_ptr(), destination.data_mut_ptr(), self.len);
        }
        registration
            .arena
            .release_slot(self.slot_id, registration.lane_index, true);
        self.slot_id = target;
        assert!(self.len <= self.slot().capacity());
        Ok(())
    }

    fn slot(&self) -> &DepacketizerPayloadSlot {
        let registration = self
            .registration
            .as_ref()
            .expect("depacketizer write lease owns its lane registration");
        registration.arena.slot(self.slot_id)
    }

    fn assert_filling(&self) {
        let registration = self
            .registration
            .as_ref()
            .expect("depacketizer write lease owns its lane registration");
        registration.assert_registered();
        let slot = registration.arena.slot(self.slot_id);
        assert_eq!(slot.state.load(Ordering::Acquire), SLOT_STATE_FILLING);
        assert_eq!(
            slot.owner_lane.load(Ordering::Acquire),
            registration.lane_index
        );
    }

    fn storage_mut(&mut self) -> &mut [u8] {
        self.assert_filling();
        let slot = self.slot();
        let capacity = slot.capacity();
        unsafe { std::slice::from_raw_parts_mut(slot.data_mut_ptr(), capacity) }
    }
}

impl Drop for DepacketizerPayloadWriteLease {
    fn drop(&mut self) {
        let Some(registration) = self.registration.take() else {
            return;
        };
        registration
            .arena
            .release_slot(self.slot_id, registration.lane_index, false);
    }
}

impl DepacketizedVideoPayload {
    pub fn len(&self) -> usize {
        self.assert_ready();
        self.len
    }

    pub fn is_empty(&self) -> bool {
        false
    }

    pub fn copy_to_bytes(&self) -> Bytes {
        Bytes::copy_from_slice(self.as_ref())
    }

    fn assert_ready(&self) {
        assert!(self.len > 0);
        assert!(self.len <= VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX);
        let registration = self
            .registration
            .as_ref()
            .expect("completed depacketizer payload owns its lane registration");
        registration.assert_registered();
        let slot = registration.arena.slot(self.slot_id);
        assert_eq!(slot.state.load(Ordering::Acquire), SLOT_STATE_READY);
        assert_eq!(
            slot.owner_lane.load(Ordering::Acquire),
            registration.lane_index
        );
    }
}

impl AsRef<[u8]> for DepacketizedVideoPayload {
    fn as_ref(&self) -> &[u8] {
        self.assert_ready();
        let registration = self
            .registration
            .as_ref()
            .expect("completed depacketizer payload owns its lane registration");
        &registration.arena.slot(self.slot_id).storage()[..self.len]
    }
}

impl Deref for DepacketizedVideoPayload {
    type Target = [u8];

    fn deref(&self) -> &Self::Target {
        self.as_ref()
    }
}

impl fmt::Debug for DepacketizedVideoPayload {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("DepacketizedVideoPayload")
            .field("len", &self.len)
            .finish()
    }
}

impl PartialEq for DepacketizedVideoPayload {
    fn eq(&self, other: &Self) -> bool {
        self.as_ref() == other.as_ref()
    }
}

impl Eq for DepacketizedVideoPayload {}

impl Drop for DepacketizedVideoPayload {
    fn drop(&mut self) {
        let Some(registration) = self.registration.take() else {
            return;
        };
        registration
            .arena
            .release_slot(self.slot_id, registration.lane_index, false);
    }
}

impl DepacketizerPayloadLaneRegistration {
    fn assert_registered(&self) {
        assert!(self.lane_index < self.arena.lanes.len());
        assert!(self.ssrc != 0);
        let owner = self.arena.lanes[self.lane_index]
            .owner_ssrc
            .load(Ordering::Acquire);
        assert_eq!(owner, self.ssrc);
    }

    fn try_acquire_private(&self) -> Option<DepacketizerPayloadSlotId> {
        let lane = &self.arena.lanes[self.lane_index];
        let first = lane.private_cursor.fetch_add(1, Ordering::Relaxed)
            % DEPACKETIZER_PRIVATE_SLOTS_PER_LANE;
        for offset in 0..DEPACKETIZER_PRIVATE_SLOTS_PER_LANE {
            let reservation_index = (first + offset) % DEPACKETIZER_PRIVATE_SLOTS_PER_LANE;
            let slot_id = DepacketizerPayloadSlotId::Private {
                lane_index: self.lane_index,
                reservation_index,
            };
            if self.arena.slot(slot_id).try_begin_fill(self.lane_index) {
                return Some(slot_id);
            }
        }
        None
    }

    fn try_acquire_initial_shared(
        self: &Arc<Self>,
    ) -> Result<DepacketizerPayloadWriteLease, DepacketizerPayloadAdmissionError> {
        let lane = &self.arena.lanes[self.lane_index];
        if lane
            .shared_in_flight
            .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
            .is_err()
        {
            return Err(DepacketizerPayloadAdmissionError::SharedPermitBusy);
        }
        let slot_id = match self.try_acquire_shared_slot(DepacketizerPayloadClass::SharedMedium) {
            Ok(slot_id) => slot_id,
            Err(error) => {
                lane.shared_in_flight.store(false, Ordering::Release);
                return Err(error);
            }
        };
        Ok(DepacketizerPayloadWriteLease {
            registration: Some(Arc::clone(self)),
            slot_id,
            len: 0,
        })
    }

    fn acquire_upgrade_permit(
        &self,
        source: DepacketizerPayloadSlotId,
    ) -> Result<bool, DepacketizerPayloadAdmissionError> {
        let lane = &self.arena.lanes[self.lane_index];
        if matches!(source, DepacketizerPayloadSlotId::Shared { .. }) {
            assert!(lane.shared_in_flight.load(Ordering::Acquire));
            return Ok(false);
        }
        if lane
            .shared_in_flight
            .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
            .is_err()
        {
            return Err(DepacketizerPayloadAdmissionError::SharedPermitBusy);
        }
        Ok(true)
    }

    fn release_failed_upgrade_permit(&self, permit_acquired: bool) {
        if !permit_acquired {
            return;
        }
        let released = self.arena.lanes[self.lane_index]
            .shared_in_flight
            .compare_exchange(true, false, Ordering::AcqRel, Ordering::Acquire);
        assert!(released.is_ok());
    }

    fn try_acquire_shared_slot(
        &self,
        class: DepacketizerPayloadClass,
    ) -> Result<DepacketizerPayloadSlotId, DepacketizerPayloadAdmissionError> {
        let shared = self.arena.shared_class(class);
        let Some(slot_index) = shared.free.pop() else {
            return Err(DepacketizerPayloadAdmissionError::SharedClassExhausted { class });
        };
        let slot_id = DepacketizerPayloadSlotId::Shared { class, slot_index };
        let acquired = self.arena.slot(slot_id).try_begin_fill(self.lane_index);
        assert!(acquired);
        Ok(slot_id)
    }
}

impl Drop for DepacketizerPayloadLaneRegistration {
    fn drop(&mut self) {
        self.assert_registered();
        self.arena.unregister_lane(self.lane_index, self.ssrc);
    }
}

impl DepacketizerPayloadArenaInner {
    fn payload_bytes(&self) -> usize {
        let private = slots_payload_bytes(&self.private_slots);
        let medium = slots_payload_bytes(&self.shared_medium.slots);
        let large = slots_payload_bytes(&self.shared_large.slots);
        let jumbo = slots_payload_bytes(&self.shared_jumbo.slots);
        private
            .checked_add(medium)
            .and_then(|bytes| bytes.checked_add(large))
            .and_then(|bytes| bytes.checked_add(jumbo))
            .expect("depacketizer arena allocated payload bytes fit usize")
    }

    fn lane_for_ssrc(&self, ssrc: u32) -> Option<usize> {
        self.lanes
            .iter()
            .position(|lane| lane.owner_ssrc.load(Ordering::Acquire) == ssrc)
    }

    fn duplicate_lane_exists(&self, claimed_lane_index: usize, ssrc: u32) -> bool {
        self.lanes.iter().enumerate().any(|(lane_index, lane)| {
            lane_index != claimed_lane_index && lane.owner_ssrc.load(Ordering::Acquire) == ssrc
        })
    }

    fn slot(&self, slot_id: DepacketizerPayloadSlotId) -> &DepacketizerPayloadSlot {
        let slot = match slot_id {
            DepacketizerPayloadSlotId::Private {
                lane_index,
                reservation_index,
            } => {
                assert!(lane_index < self.lanes.len());
                assert!(reservation_index < DEPACKETIZER_PRIVATE_SLOTS_PER_LANE);
                let index = lane_index * DEPACKETIZER_PRIVATE_SLOTS_PER_LANE + reservation_index;
                &self.private_slots[index]
            }
            DepacketizerPayloadSlotId::Shared { class, slot_index } => {
                let shared = self.shared_class(class);
                assert!(slot_index < shared.slots.len());
                &shared.slots[slot_index]
            }
        };
        assert_eq!(slot.location, slot_id);
        slot
    }

    fn shared_class(&self, class: DepacketizerPayloadClass) -> &DepacketizerPayloadSharedClass {
        let shared = match class {
            DepacketizerPayloadClass::SharedMedium => &self.shared_medium,
            DepacketizerPayloadClass::SharedLarge => &self.shared_large,
            DepacketizerPayloadClass::SharedJumbo => &self.shared_jumbo,
        };
        assert_eq!(shared.class, class);
        shared
    }

    fn release_slot(
        &self,
        slot_id: DepacketizerPayloadSlotId,
        lane_index: usize,
        preserve_shared_permit: bool,
    ) {
        assert!(lane_index < self.lanes.len());
        let slot = self.slot(slot_id);
        let state = slot.state.load(Ordering::Acquire);
        assert!(state == SLOT_STATE_FILLING || state == SLOT_STATE_READY);
        let previous_owner = slot.owner_lane.swap(SLOT_OWNER_NONE, Ordering::AcqRel);
        assert_eq!(previous_owner, lane_index);
        let released = slot.state.compare_exchange(
            state,
            SLOT_STATE_FREE,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        assert!(released.is_ok());
        if matches!(slot_id, DepacketizerPayloadSlotId::Shared { .. }) && !preserve_shared_permit {
            let permit_released = self.lanes[lane_index].shared_in_flight.compare_exchange(
                true,
                false,
                Ordering::AcqRel,
                Ordering::Acquire,
            );
            assert!(permit_released.is_ok());
        }
        self.return_shared_slot(slot_id);
    }

    fn return_shared_slot(&self, slot_id: DepacketizerPayloadSlotId) {
        let DepacketizerPayloadSlotId::Shared { class, slot_index } = slot_id else {
            return;
        };
        assert!(self.shared_class(class).free.push(slot_index).is_ok());
    }

    fn unregister_lane(&self, lane_index: usize, ssrc: u32) {
        assert!(lane_index < self.lanes.len());
        assert!(ssrc != 0);
        let lane = &self.lanes[lane_index];
        assert_eq!(lane.owner_ssrc.load(Ordering::Acquire), ssrc);
        assert!(!lane.shared_in_flight.load(Ordering::Acquire));
        self.assert_private_slots_free(lane_index);
        self.assert_no_shared_slot_owner(lane_index);
        lane.owner_ssrc.store(0, Ordering::Release);
        assert!(self.free_lanes.push(lane_index).is_ok());
    }

    fn assert_private_slots_free(&self, lane_index: usize) {
        for reservation_index in 0..DEPACKETIZER_PRIVATE_SLOTS_PER_LANE {
            let slot = self.slot(DepacketizerPayloadSlotId::Private {
                lane_index,
                reservation_index,
            });
            assert_eq!(slot.state.load(Ordering::Acquire), SLOT_STATE_FREE);
            assert_eq!(slot.owner_lane.load(Ordering::Acquire), SLOT_OWNER_NONE);
        }
    }

    fn assert_no_shared_slot_owner(&self, lane_index: usize) {
        for class in [&self.shared_medium, &self.shared_large, &self.shared_jumbo] {
            for slot in &class.slots {
                assert_ne!(slot.owner_lane.load(Ordering::Acquire), lane_index);
            }
        }
    }
}

impl DepacketizerPayloadSharedClass {
    fn new(class: DepacketizerPayloadClass, slot_count: usize, capacity: usize) -> Self {
        assert!(slot_count > 0);
        assert!(capacity > 0);
        let free = new_index_queue(slot_count);
        let mut slots = Vec::with_capacity(slot_count);
        for slot_index in 0..slot_count {
            slots.push(DepacketizerPayloadSlot::new(
                capacity,
                DepacketizerPayloadSlotId::Shared { class, slot_index },
            ));
        }
        assert_eq!(slots.len(), slot_count);
        Self {
            class,
            slots: slots.into_boxed_slice(),
            free,
        }
    }
}

impl DepacketizerPayloadSlot {
    fn new(capacity: usize, location: DepacketizerPayloadSlotId) -> Self {
        assert!(capacity > 0);
        assert!(capacity <= VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX);
        let storage = vec![0; capacity].into_boxed_slice();
        assert_eq!(storage.len(), capacity);
        Self {
            storage: UnsafeCell::new(storage),
            state: AtomicU8::new(SLOT_STATE_FREE),
            owner_lane: AtomicUsize::new(SLOT_OWNER_NONE),
            location,
        }
    }

    fn try_begin_fill(&self, lane_index: usize) -> bool {
        assert!(lane_index != SLOT_OWNER_NONE);
        if self
            .state
            .compare_exchange(
                SLOT_STATE_FREE,
                SLOT_STATE_FILLING,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_err()
        {
            return false;
        }
        let previous_owner = self.owner_lane.swap(lane_index, Ordering::AcqRel);
        assert_eq!(previous_owner, SLOT_OWNER_NONE);
        true
    }

    fn capacity(&self) -> usize {
        let storage = unsafe { &*self.storage.get() };
        assert!(!storage.is_empty());
        storage.len()
    }

    fn storage(&self) -> &[u8] {
        let storage = unsafe { &*self.storage.get() };
        assert_eq!(storage.len(), self.capacity());
        storage
    }

    fn data_ptr(&self) -> *const u8 {
        self.storage().as_ptr()
    }

    fn data_mut_ptr(&self) -> *mut u8 {
        self.data_ptr().cast_mut()
    }
}

fn class_for_len(len: usize) -> DepacketizerPayloadClass {
    assert!(len > DEPACKETIZER_PRIVATE_BYTES_MAX);
    assert!(len <= VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX);
    if len <= DEPACKETIZER_SHARED_MEDIUM_BYTES_MAX {
        return DepacketizerPayloadClass::SharedMedium;
    }
    if len <= DEPACKETIZER_SHARED_LARGE_BYTES_MAX {
        return DepacketizerPayloadClass::SharedLarge;
    }
    DepacketizerPayloadClass::SharedJumbo
}

fn new_lane_states(lane_count: usize) -> Box<[DepacketizerPayloadLaneState]> {
    assert!(lane_count > 0);
    let mut lanes = Vec::with_capacity(lane_count);
    for _ in 0..lane_count {
        lanes.push(DepacketizerPayloadLaneState {
            owner_ssrc: AtomicU32::new(0),
            shared_in_flight: AtomicBool::new(false),
            private_cursor: AtomicUsize::new(0),
        });
    }
    assert_eq!(lanes.len(), lane_count);
    lanes.into_boxed_slice()
}

fn new_private_slots(lane_count: usize) -> Box<[DepacketizerPayloadSlot]> {
    let slot_count = lane_count
        .checked_mul(DEPACKETIZER_PRIVATE_SLOTS_PER_LANE)
        .expect("depacketizer private slot count fits usize");
    let mut slots = Vec::with_capacity(slot_count);
    for lane_index in 0..lane_count {
        for reservation_index in 0..DEPACKETIZER_PRIVATE_SLOTS_PER_LANE {
            slots.push(DepacketizerPayloadSlot::new(
                DEPACKETIZER_PRIVATE_BYTES_MAX,
                DepacketizerPayloadSlotId::Private {
                    lane_index,
                    reservation_index,
                },
            ));
        }
    }
    assert_eq!(slots.len(), slot_count);
    slots.into_boxed_slice()
}

fn new_index_queue(capacity: usize) -> ArrayQueue<usize> {
    assert!(capacity > 0);
    let queue = ArrayQueue::new(capacity);
    for index in 0..capacity {
        assert!(queue.push(index).is_ok());
    }
    assert_eq!(queue.len(), capacity);
    queue
}

fn slots_payload_bytes(slots: &[DepacketizerPayloadSlot]) -> usize {
    let mut bytes = 0usize;
    for slot in slots {
        bytes = bytes
            .checked_add(slot.capacity())
            .expect("depacketizer slot payload bytes fit usize");
    }
    bytes
}
