// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::{cmp::Ordering, collections::BinaryHeap};

use crate::sfu::caps::SfuResourcePolicy;
use bytes::Bytes;
use fluxer_voice_protocol::media_contract::KEYFRAME_STREAM_LEN_MAX;
use tokio::sync::{OwnedSemaphorePermit, Semaphore, TryAcquireError};

const KEYFRAME_BUFFER_CAPACITY_INITIAL: usize = 16 * 1024;

const _: () = assert!(KEYFRAME_BUFFER_CAPACITY_INITIAL > 0);
const _: () = assert!(KEYFRAME_BUFFER_CAPACITY_INITIAL <= KEYFRAME_STREAM_LEN_MAX);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum KeyframeBufferExtendError {
    StreamTooLong,
    ProcessCapacity,
    Allocation,
}

struct AccountedKeyframeBuffer {
    data: Vec<u8>,
    capacity: OwnedSemaphorePermit,
}

struct PooledKeyframeBuffer(AccountedKeyframeBuffer);

impl PartialEq for PooledKeyframeBuffer {
    fn eq(&self, other: &Self) -> bool {
        self.0.data.capacity() == other.0.data.capacity()
    }
}

impl Eq for PooledKeyframeBuffer {}

impl PartialOrd for PooledKeyframeBuffer {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for PooledKeyframeBuffer {
    fn cmp(&self, other: &Self) -> Ordering {
        other.0.data.capacity().cmp(&self.0.data.capacity())
    }
}

struct KeyframeBufferPool {
    stream_permits: Arc<Semaphore>,
    byte_permits: Arc<Semaphore>,
    free: std::sync::Mutex<Option<BinaryHeap<PooledKeyframeBuffer>>>,
}

struct KeyframeBufferLease {
    pool: Arc<KeyframeBufferPool>,
    buffer: Option<AccountedKeyframeBuffer>,
    _stream_permit: OwnedSemaphorePermit,
}

impl KeyframeBufferPool {
    fn new(streams_max: usize, bytes_max: usize) -> Arc<Self> {
        assert!(streams_max > 0);
        assert!(bytes_max >= KEYFRAME_STREAM_LEN_MAX);
        Arc::new(Self {
            stream_permits: Arc::new(Semaphore::new(streams_max)),
            byte_permits: Arc::new(Semaphore::new(bytes_max)),
            free: std::sync::Mutex::new(Some(BinaryHeap::with_capacity(streams_max))),
        })
    }

    fn try_take(self: &Arc<Self>) -> Option<KeyframeBufferLease> {
        let stream_permit = match Arc::clone(&self.stream_permits).try_acquire_owned() {
            Ok(permit) => permit,
            Err(TryAcquireError::NoPermits) => return None,
            Err(TryAcquireError::Closed) => {
                unreachable!("reliable keyframe stream admission is never closed")
            }
        };
        let buffer = {
            let mut free = self
                .free
                .lock()
                .expect("reliable keyframe buffer pool lock poisoned");
            free.as_mut()
                .and_then(BinaryHeap::pop)
                .map(|buffer| buffer.0)
        };
        let buffer = match buffer {
            Some(buffer) => buffer,
            None => self.try_allocate_buffer(KEYFRAME_BUFFER_CAPACITY_INITIAL)?,
        };
        assert!(buffer.data.is_empty());
        assert_eq!(buffer.data.capacity(), buffer.capacity.num_permits());
        Some(KeyframeBufferLease {
            pool: Arc::clone(self),
            buffer: Some(buffer),
            _stream_permit: stream_permit,
        })
    }

    fn try_allocate_buffer(&self, capacity: usize) -> Option<AccountedKeyframeBuffer> {
        assert!(capacity > 0);
        assert!(capacity <= KEYFRAME_STREAM_LEN_MAX);
        let mut capacity_permit = self.try_acquire_bytes(capacity)?;
        let mut data = Vec::new();
        if data.try_reserve_exact(capacity).is_err() {
            return None;
        }
        let allocated = data.capacity();
        assert!(allocated >= capacity);
        if allocated > capacity {
            let extra = self.try_acquire_bytes(allocated - capacity)?;
            capacity_permit.merge(extra);
        }
        assert_eq!(allocated, capacity_permit.num_permits());
        Some(AccountedKeyframeBuffer {
            data,
            capacity: capacity_permit,
        })
    }

    fn try_acquire_bytes(&self, bytes: usize) -> Option<OwnedSemaphorePermit> {
        assert!(bytes > 0);
        let bytes = u32::try_from(bytes).expect("keyframe buffer byte admission fits u32");
        match Arc::clone(&self.byte_permits).try_acquire_many_owned(bytes) {
            Ok(permit) => Some(permit),
            Err(TryAcquireError::NoPermits) => None,
            Err(TryAcquireError::Closed) => {
                unreachable!("reliable keyframe byte admission is never closed")
            }
        }
    }

    fn try_acquire_bytes_reclaiming(&self, bytes: usize) -> Option<OwnedSemaphorePermit> {
        if let Some(permit) = self.try_acquire_bytes(bytes) {
            return Some(permit);
        }
        let cached = {
            let mut free = self
                .free
                .lock()
                .expect("reliable keyframe buffer pool lock poisoned");
            free.take()
        }?;
        let mut cached = cached;
        cached.clear();
        let mut free = self
            .free
            .lock()
            .expect("reliable keyframe buffer pool lock poisoned");
        assert!(free.replace(cached).is_none());
        drop(free);
        self.try_acquire_bytes(bytes)
    }

    fn return_buffer(&self, mut buffer: AccountedKeyframeBuffer) {
        buffer.data.clear();
        assert_eq!(buffer.data.capacity(), buffer.capacity.num_permits());
        let mut free = self
            .free
            .lock()
            .expect("reliable keyframe buffer pool lock poisoned");
        let Some(free) = free.as_mut() else {
            drop(free);
            drop(buffer);
            return;
        };
        assert!(free.len() < free.capacity());
        free.push(PooledKeyframeBuffer(buffer));
    }
}

impl KeyframeBufferLease {
    fn data(&self) -> &[u8] {
        &self
            .buffer
            .as_ref()
            .expect("keyframe buffer lease retains its buffer")
            .data
    }

    fn data_mut(&mut self) -> &mut Vec<u8> {
        &mut self
            .buffer
            .as_mut()
            .expect("keyframe buffer lease retains its buffer")
            .data
    }

    fn try_reserve(&mut self, additional: usize) -> Result<(), KeyframeBufferExtendError> {
        let required = self
            .data()
            .len()
            .checked_add(additional)
            .ok_or(KeyframeBufferExtendError::StreamTooLong)?;
        if required > KEYFRAME_STREAM_LEN_MAX {
            return Err(KeyframeBufferExtendError::StreamTooLong);
        }
        let current_capacity = self
            .buffer
            .as_ref()
            .expect("keyframe buffer lease retains its buffer")
            .data
            .capacity();
        if required <= current_capacity {
            return Ok(());
        }
        let doubled = current_capacity
            .checked_mul(2)
            .expect("bounded keyframe buffer capacity doubling fits usize")
            .min(KEYFRAME_STREAM_LEN_MAX);
        let target_capacity = required.max(doubled);
        let additional_capacity = target_capacity
            .checked_sub(current_capacity)
            .expect("keyframe buffer growth increases capacity");
        let mut capacity_permit = self
            .pool
            .try_acquire_bytes_reclaiming(additional_capacity)
            .ok_or(KeyframeBufferExtendError::ProcessCapacity)?;
        let buffer = self
            .buffer
            .as_mut()
            .expect("keyframe buffer lease retains its buffer");
        let reserve = target_capacity
            .checked_sub(buffer.data.len())
            .expect("target keyframe capacity contains current data");
        if buffer.data.try_reserve_exact(reserve).is_err() {
            return Err(KeyframeBufferExtendError::Allocation);
        }
        let allocated = buffer.data.capacity();
        assert!(allocated >= target_capacity);
        if allocated > target_capacity {
            let Some(extra) = self
                .pool
                .try_acquire_bytes_reclaiming(allocated - target_capacity)
            else {
                let removed = self
                    .buffer
                    .take()
                    .expect("over-allocated keyframe buffer remains present");
                drop(removed);
                return Err(KeyframeBufferExtendError::ProcessCapacity);
            };
            capacity_permit.merge(extra);
        }
        buffer.capacity.merge(capacity_permit);
        assert_eq!(buffer.data.capacity(), buffer.capacity.num_permits());
        Ok(())
    }

    fn try_extend_from_slice(&mut self, data: &[u8]) -> Result<(), KeyframeBufferExtendError> {
        assert!(!data.is_empty());
        self.try_reserve(data.len())?;
        self.data_mut().extend_from_slice(data);
        assert!(self.data().len() <= KEYFRAME_STREAM_LEN_MAX);
        Ok(())
    }
}

impl Drop for KeyframeBufferLease {
    fn drop(&mut self) {
        let Some(buffer) = self.buffer.take() else {
            return;
        };
        self.pool.return_buffer(buffer);
    }
}

pub(super) struct KeyframeReadBuffer {
    buffer: KeyframeBufferLease,
    _session_permit: OwnedSemaphorePermit,
}

pub(super) enum KeyframeReadAdmissionError {
    SessionCapacity,
    ProcessCapacity,
}

impl KeyframeReadBuffer {
    pub(super) fn len(&self) -> usize {
        self.buffer.data().len()
    }

    pub(super) fn try_extend_from_slice(
        &mut self,
        data: &[u8],
    ) -> Result<(), KeyframeBufferExtendError> {
        self.buffer.try_extend_from_slice(data)
    }

    pub(super) fn into_read(self) -> Result<KeyframeRead, Self> {
        let len = self.buffer.data().len();
        assert!(len > 0);
        assert!(len <= KEYFRAME_STREAM_LEN_MAX);
        let mut data = Vec::new();
        if data.try_reserve_exact(len).is_err() {
            return Err(self);
        }
        data.extend_from_slice(self.buffer.data());
        assert_eq!(data.len(), len);
        let Self {
            buffer,
            _session_permit,
        } = self;
        drop(buffer);
        Ok(KeyframeRead {
            data: Bytes::from(data),
            _session_permit,
        })
    }
}

pub(super) struct KeyframeRead {
    data: Bytes,
    _session_permit: OwnedSemaphorePermit,
}

impl KeyframeRead {
    pub(super) fn into_data(self) -> Bytes {
        self.data
    }
}

pub(super) struct KeyframeEgressBuffer {
    encoded: KeyframeBufferLease,
}

impl KeyframeEgressBuffer {
    pub(super) fn encoded_len(&self) -> usize {
        self.encoded.data().len()
    }

    pub(super) fn try_reserve(
        &mut self,
        additional: usize,
    ) -> Result<(), KeyframeBufferExtendError> {
        self.encoded.try_reserve(additional)
    }

    pub(super) fn encoded_mut(&mut self) -> &mut Vec<u8> {
        self.encoded.data_mut()
    }

    pub(super) fn into_encoded(self) -> KeyframeEncodedBuffer {
        KeyframeEncodedBuffer {
            encoded: self.encoded,
        }
    }
}

pub(super) struct KeyframeEncodedBuffer {
    encoded: KeyframeBufferLease,
}

impl KeyframeEncodedBuffer {
    pub(super) fn as_slice(&self) -> &[u8] {
        self.encoded.data()
    }
}

pub(crate) struct ReliableKeyframeCapacity {
    ingress: Arc<KeyframeBufferPool>,
    egress: Arc<KeyframeBufferPool>,
    write_tasks: Arc<Semaphore>,
}

impl ReliableKeyframeCapacity {
    pub(crate) fn new(
        resources: SfuResourcePolicy,
        ingress_buffer_bytes_max: usize,
        egress_buffer_bytes_max: usize,
    ) -> Self {
        let egress_streams = resources.reliable_keyframe_egress_streams_process_max;
        let write_tasks = resources.reliable_keyframe_write_tasks_process_max;
        assert!(ingress_buffer_bytes_max <= u32::MAX as usize);
        assert!(egress_buffer_bytes_max <= u32::MAX as usize);
        assert!(egress_streams > 0);
        assert!(resources.reliable_keyframe_ingress_streams_process_max > 0);
        assert!(write_tasks > 0);
        assert!(write_tasks <= egress_streams);
        Self {
            ingress: KeyframeBufferPool::new(
                resources.reliable_keyframe_ingress_streams_process_max,
                ingress_buffer_bytes_max,
            ),
            egress: KeyframeBufferPool::new(egress_streams, egress_buffer_bytes_max),
            write_tasks: Arc::new(Semaphore::new(write_tasks)),
        }
    }

    pub(super) fn try_acquire_read(
        &self,
        session_permits: Arc<Semaphore>,
    ) -> Result<KeyframeReadBuffer, KeyframeReadAdmissionError> {
        let session_permit = match session_permits.try_acquire_owned() {
            Ok(permit) => permit,
            Err(TryAcquireError::NoPermits) => {
                return Err(KeyframeReadAdmissionError::SessionCapacity);
            }
            Err(TryAcquireError::Closed) => {
                unreachable!("session keyframe read admission is never closed")
            }
        };
        let buffer = self
            .ingress
            .try_take()
            .ok_or(KeyframeReadAdmissionError::ProcessCapacity)?;
        Ok(KeyframeReadBuffer {
            buffer,
            _session_permit: session_permit,
        })
    }

    pub(super) fn try_acquire_egress(&self) -> Option<KeyframeEgressBuffer> {
        Some(KeyframeEgressBuffer {
            encoded: self.egress.try_take()?,
        })
    }

    pub(super) fn try_acquire_write(&self) -> Option<OwnedSemaphorePermit> {
        match Arc::clone(&self.write_tasks).try_acquire_owned() {
            Ok(permit) => Some(permit),
            Err(TryAcquireError::NoPermits) => None,
            Err(TryAcquireError::Closed) => {
                unreachable!("process keyframe write admission is never closed")
            }
        }
    }
}
