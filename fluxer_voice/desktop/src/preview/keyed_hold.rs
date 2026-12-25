// SPDX-License-Identifier: AGPL-3.0-or-later

use super::snapshot::SnapshotError;

pub const KEYED_MUTEX_KEY: u64 = 0;
pub const KEYED_MUTEX_ACQUIRE_TIMEOUT_MS: u32 = 16;
const KEYED_MUTEX_WAIT_TIMEOUT: i32 = 0x102;
const KEYED_MUTEX_WAIT_ABANDONED: i32 = 0x80;

pub trait KeyedSync {
    fn acquire_sync(&self, key: u64, timeout_ms: u32) -> i32;
    fn release_sync(&self, key: u64) -> i32;
}

pub struct KeyedMutexHold<'a, S: KeyedSync> {
    sync: &'a S,
    released: bool,
}

impl<'a, S: KeyedSync> KeyedMutexHold<'a, S> {
    pub fn acquire(sync: &'a S) -> Result<Self, SnapshotError> {
        let status = sync.acquire_sync(KEYED_MUTEX_KEY, KEYED_MUTEX_ACQUIRE_TIMEOUT_MS);
        if status == KEYED_MUTEX_WAIT_TIMEOUT {
            return Err(SnapshotError::Readback(status));
        }
        if status == KEYED_MUTEX_WAIT_ABANDONED {
            return Err(SnapshotError::Readback(status));
        }
        if status < 0 {
            return Err(SnapshotError::Readback(status));
        }
        Ok(Self {
            sync,
            released: false,
        })
    }

    pub fn release(mut self) -> Result<(), SnapshotError> {
        assert!(!self.released);
        self.released = true;
        let status = self.sync.release_sync(KEYED_MUTEX_KEY);
        if status < 0 {
            return Err(SnapshotError::Readback(status));
        }
        Ok(())
    }
}

impl<S: KeyedSync> Drop for KeyedMutexHold<'_, S> {
    fn drop(&mut self) {
        if !self.released {
            self.released = true;
            let _ = self.sync.release_sync(KEYED_MUTEX_KEY);
        }
    }
}
