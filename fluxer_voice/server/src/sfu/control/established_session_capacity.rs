// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

use tokio::sync::{OwnedSemaphorePermit, Semaphore, TryAcquireError};

pub(super) struct EstablishedSessionCapacity {
    capacity: usize,
    state: EstablishedSessionCapacityState,
}

impl Drop for EstablishedSessionCapacity {
    fn drop(&mut self) {
        assert_eq!(self.in_flight(), 0);
        assert_eq!(self.state.permits.available_permits(), self.capacity);
    }
}

struct EstablishedSessionCapacityState {
    permits: Arc<Semaphore>,
    overloads: AtomicU64,
}

pub(crate) struct EstablishedSessionPermit {
    _permit: OwnedSemaphorePermit,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct EstablishedSessionCapacitySnapshot {
    pub(super) capacity: u64,
    pub(super) in_flight: u64,
    pub(super) overloads: u64,
}

impl EstablishedSessionCapacity {
    pub(super) fn new(capacity: usize) -> Self {
        assert!(capacity > 0);
        Self {
            capacity,
            state: EstablishedSessionCapacityState {
                permits: Arc::new(Semaphore::new(capacity)),
                overloads: AtomicU64::new(0),
            },
        }
    }

    pub(super) fn try_acquire(&self) -> Option<EstablishedSessionPermit> {
        let permits = Arc::clone(&self.state.permits);
        match permits.try_acquire_owned() {
            Ok(permit) => {
                assert!(self.in_flight() <= self.capacity);
                Some(EstablishedSessionPermit { _permit: permit })
            }
            Err(TryAcquireError::NoPermits) => {
                self.state
                    .overloads
                    .try_update(Ordering::Relaxed, Ordering::Relaxed, |value| {
                        value.checked_add(1)
                    })
                    .expect("established voice session overload counter fits u64");
                None
            }
            Err(TryAcquireError::Closed) => {
                unreachable!("established voice session capacity is never closed")
            }
        }
    }

    pub(super) fn snapshot(&self) -> EstablishedSessionCapacitySnapshot {
        let capacity = self.capacity;
        let in_flight = self.in_flight();
        assert!(in_flight <= capacity);
        EstablishedSessionCapacitySnapshot {
            capacity: u64::try_from(capacity).expect("established voice session capacity fits u64"),
            in_flight: u64::try_from(in_flight)
                .expect("established voice session occupancy fits u64"),
            overloads: self.state.overloads.load(Ordering::Relaxed),
        }
    }

    fn in_flight(&self) -> usize {
        let available = self.state.permits.available_permits();
        assert!(available <= self.capacity);
        self.capacity - available
    }
}
