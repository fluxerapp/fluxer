// SPDX-License-Identifier: AGPL-3.0-or-later

use std::thread::JoinHandle;

pub struct QuarantinedWorkers {
    workers: Vec<JoinHandle<()>>,
    capacity_max: usize,
    panicked: bool,
}

impl QuarantinedWorkers {
    pub const fn new(capacity_max: usize) -> Self {
        assert!(
            capacity_max > 0,
            "worker quarantine capacity must be positive"
        );
        Self {
            workers: Vec::new(),
            capacity_max,
            panicked: false,
        }
    }

    pub fn panicked(&self) -> bool {
        self.panicked
    }

    pub fn record_panic(&mut self) {
        self.panicked = true;
    }

    pub fn is_empty(&self) -> bool {
        self.workers.is_empty()
    }

    pub fn reap(&mut self) {
        assert!(
            self.workers.len() <= self.capacity_max,
            "worker quarantine must remain bounded"
        );
        let mut index = 0;
        while index < self.workers.len() {
            if !self.workers[index].is_finished() {
                index += 1;
                continue;
            }
            let worker = self.workers.swap_remove(index);
            if worker.join().is_err() {
                self.panicked = true;
            }
        }
        assert!(
            self.workers.len() <= self.capacity_max,
            "worker quarantine must remain bounded"
        );
    }

    pub fn admit(&mut self, worker: JoinHandle<()>) {
        self.reap();
        if worker.is_finished() {
            if worker.join().is_err() {
                self.panicked = true;
            }
            return;
        }
        assert!(
            self.workers.len() < self.capacity_max,
            "worker quarantine must remain bounded"
        );
        self.workers.push(worker);
    }
}
