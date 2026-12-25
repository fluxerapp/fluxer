// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard};

pub const FRAME_POOL_SLOTS_MAX: usize = 8;
pub const FRAME_POOL_SLOTS_MIN: usize = 2;
pub const FRAME_POOL_BYTES_MAX: usize = 128 * 1024 * 1024;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FramePoolError {
    ZeroBytes,
    OverBudget,
}

impl std::fmt::Display for FramePoolError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::ZeroBytes => formatter.write_str("a frame buffer needs at least one byte"),
            Self::OverBudget => formatter.write_str(
                "two frame buffers and the staging slot exceed the screen capture pool budget",
            ),
        }
    }
}

impl std::error::Error for FramePoolError {}

pub struct FramePool {
    free: Mutex<Vec<Box<[u8]>>>,
    capacity: usize,
    bytes_per_buffer: usize,
    exhausted: AtomicU64,
}

impl FramePool {
    pub fn new(
        bytes_per_buffer: usize,
        reserved_bytes: usize,
    ) -> Result<Arc<Self>, FramePoolError> {
        if bytes_per_buffer == 0 {
            return Err(FramePoolError::ZeroBytes);
        }
        let Some(budget) = FRAME_POOL_BYTES_MAX.checked_sub(reserved_bytes) else {
            return Err(FramePoolError::OverBudget);
        };
        let by_budget = budget / bytes_per_buffer;
        if by_budget < FRAME_POOL_SLOTS_MIN {
            return Err(FramePoolError::OverBudget);
        }
        let capacity = by_budget.min(FRAME_POOL_SLOTS_MAX);
        let mut free = Vec::with_capacity(capacity);
        for _ in 0..capacity {
            free.push(vec![0_u8; bytes_per_buffer].into_boxed_slice());
        }
        Ok(Arc::new(Self {
            free: Mutex::new(free),
            capacity,
            bytes_per_buffer,
            exhausted: AtomicU64::new(0),
        }))
    }

    fn lock(&self) -> MutexGuard<'_, Vec<Box<[u8]>>> {
        self.free
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    pub fn capacity(&self) -> usize {
        self.capacity
    }

    pub fn bytes_per_buffer(&self) -> usize {
        self.bytes_per_buffer
    }

    pub fn available(&self) -> usize {
        self.lock().len()
    }

    pub fn exhausted(&self) -> u64 {
        self.exhausted.load(Ordering::Relaxed)
    }

    pub fn try_acquire(self: &Arc<Self>) -> Option<PooledBuffer> {
        let bytes = self.lock().pop();
        let Some(bytes) = bytes else {
            self.exhausted.fetch_add(1, Ordering::Relaxed);
            return None;
        };
        assert_eq!(bytes.len(), self.bytes_per_buffer);
        Some(PooledBuffer {
            bytes: Some(bytes),
            len: 0,
            pool: Arc::clone(self),
        })
    }

    fn give_back(&self, bytes: Box<[u8]>) {
        let mut free = self.lock();
        assert!(free.len() < self.capacity, "a pool buffer returned twice");
        free.push(bytes);
    }
}

pub struct PooledBuffer {
    bytes: Option<Box<[u8]>>,
    len: usize,
    pool: Arc<FramePool>,
}

impl PooledBuffer {
    fn bytes(&self) -> &[u8] {
        self.bytes
            .as_deref()
            .expect("a live pooled buffer owns its bytes")
    }

    pub fn buffer_mut(&mut self) -> &mut [u8] {
        self.bytes
            .as_deref_mut()
            .expect("a live pooled buffer owns its bytes")
    }

    pub fn set_len(&mut self, len: usize) {
        assert!(len <= self.bytes().len());
        self.len = len;
    }

    pub fn as_slice(&self) -> &[u8] {
        &self.bytes()[..self.len]
    }
}

impl Drop for PooledBuffer {
    fn drop(&mut self) {
        if let Some(bytes) = self.bytes.take() {
            self.pool.give_back(bytes);
        }
    }
}
