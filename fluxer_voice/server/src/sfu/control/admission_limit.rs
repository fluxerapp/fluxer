// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;

use tokio::sync::{OwnedSemaphorePermit, Semaphore, TryAcquireError};

#[derive(Clone)]
pub(super) struct ControlAdmission {
    permits: Arc<Semaphore>,
    limit: usize,
}

impl ControlAdmission {
    pub(super) fn new(limit: usize) -> Self {
        assert!(limit > 0);
        Self {
            permits: Arc::new(Semaphore::new(limit)),
            limit,
        }
    }

    pub(super) fn try_acquire(&self) -> Option<OwnedSemaphorePermit> {
        assert!(self.limit > 0);
        match Arc::clone(&self.permits).try_acquire_owned() {
            Ok(permit) => {
                assert!(self.active_connections() <= self.limit);
                Some(permit)
            }
            Err(TryAcquireError::NoPermits) => None,
            Err(TryAcquireError::Closed) => {
                unreachable!("control admission semaphore is never closed")
            }
        }
    }

    pub(super) fn active_connections(&self) -> usize {
        let available = self.permits.available_permits();
        assert!(available <= self.limit);
        self.limit - available
    }
}
