// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

use tokio::sync::mpsc::{Sender, UnboundedSender};

use crate::sfu::control::proto::Outbound;
use crate::sfu::metrics::add_atomic_counter;

pub const CONTROL_EVENT_DEPTH_MAX: usize = 256;

#[derive(Debug, Default, Clone)]
pub struct WorkerEvents {
    inner: Arc<WorkerEventsInner>,
}

#[derive(Debug, Default)]
struct WorkerEventsInner {
    tx: std::sync::RwLock<Option<Sender<Outbound>>>,
    lifecycle_tx: std::sync::RwLock<Option<UnboundedSender<Outbound>>>,
    dropped: AtomicU64,
}

impl WorkerEvents {
    pub fn set_sender(&self, tx: Sender<Outbound>) {
        *self
            .inner
            .tx
            .write()
            .expect("worker event sender lock poisoned") = Some(tx);
    }

    pub fn set_lifecycle_sender(&self, tx: UnboundedSender<Outbound>) {
        *self
            .inner
            .lifecycle_tx
            .write()
            .expect("worker lifecycle event sender lock poisoned") = Some(tx);
    }

    pub fn emit(&self, event: Outbound) -> bool {
        let tx = self
            .inner
            .tx
            .read()
            .expect("worker event sender lock poisoned")
            .clone();
        let Some(tx) = tx else {
            return false;
        };
        match tx.try_send(event) {
            Ok(()) => true,
            Err(_) => {
                self.record_drop();
                false
            }
        }
    }

    pub fn emit_lifecycle(&self, event: Outbound) -> bool {
        let tx = self
            .inner
            .lifecycle_tx
            .read()
            .expect("worker lifecycle event sender lock poisoned")
            .clone();
        let Some(tx) = tx else {
            return false;
        };
        tx.send(event).is_ok()
    }

    pub fn record_drop(&self) {
        add_atomic_counter(&self.inner.dropped, 1);
    }

    pub fn dropped(&self) -> u64 {
        self.inner.dropped.load(Ordering::Relaxed)
    }
}
