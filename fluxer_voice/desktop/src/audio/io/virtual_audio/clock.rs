// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, OnceLock};
use std::time::{Duration, Instant};

use parking_lot::{Condvar, Mutex};

pub trait VirtualClock: Send + Sync + 'static {
    fn now(&self) -> Duration;

    fn wait_until(&self, deadline: Duration, stop: &AtomicBool);

    fn wake(&self);

    fn attach(&self) {}

    fn detach(&self) {}
}

pub struct MonotonicVirtualClock {
    origin: Instant,
    lock: Mutex<()>,
    signal: Condvar,
}

impl MonotonicVirtualClock {
    pub fn shared() -> Arc<dyn VirtualClock> {
        static SHARED: OnceLock<Arc<MonotonicVirtualClock>> = OnceLock::new();
        let clock = SHARED.get_or_init(|| {
            Arc::new(Self {
                origin: Instant::now(),
                lock: Mutex::new(()),
                signal: Condvar::new(),
            })
        });
        Arc::clone(clock) as Arc<dyn VirtualClock>
    }
}

impl VirtualClock for MonotonicVirtualClock {
    fn now(&self) -> Duration {
        self.origin.elapsed()
    }

    fn wait_until(&self, deadline: Duration, stop: &AtomicBool) {
        let mut guard = self.lock.lock();
        loop {
            if stop.load(Ordering::Acquire) {
                return;
            }
            let now = self.now();
            let Some(remaining) = deadline.checked_sub(now).filter(|left| !left.is_zero()) else {
                return;
            };
            let _ = self.signal.wait_for(&mut guard, remaining);
        }
    }

    fn wake(&self) {
        let _guard = self.lock.lock();
        self.signal.notify_all();
    }
}
