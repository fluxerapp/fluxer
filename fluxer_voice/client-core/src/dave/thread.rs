// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{self, Receiver, Sender, TryRecvError};
use std::thread::{self, JoinHandle};

use super::{DaveEffects, DaveGroupHost, DaveJob};

#[derive(Debug)]
pub enum HostPoll {
    Effects(DaveEffects),
    Idle,
    Lost,
}

struct WakeOnExit(Box<dyn Fn() + Send>);

impl Drop for WakeOnExit {
    fn drop(&mut self) {
        (self.0)();
    }
}

pub struct DaveHostThread {
    stop: Arc<AtomicBool>,
    jobs: Option<Sender<DaveJob>>,
    effects: Option<Receiver<DaveEffects>>,
    join: Option<JoinHandle<()>>,
}

impl DaveHostThread {
    pub fn spawn<B>(build: B, wake: Box<dyn Fn() + Send>) -> Self
    where
        B: FnOnce() -> Option<DaveGroupHost> + Send + 'static,
    {
        let (jobs, job_queue) = mpsc::channel::<DaveJob>();
        let (effects_out, effects) = mpsc::channel();
        let stop = Arc::new(AtomicBool::new(false));
        let stopped = Arc::clone(&stop);
        let join = thread::Builder::new()
            .name("fluxer-voice-dave".to_owned())
            .spawn(move || {
                let wake = WakeOnExit(wake);
                let effects_out = effects_out;
                let job_queue = job_queue;
                let Some(mut host) = build() else {
                    return;
                };
                while let Ok(job) = job_queue.recv() {
                    if stopped.load(Ordering::Acquire) {
                        return;
                    }
                    if effects_out.send(host.run(&job)).is_err() {
                        return;
                    }
                    (wake.0)();
                }
            })
            .ok();
        Self {
            stop,
            jobs: join.is_some().then_some(jobs),
            effects: Some(effects),
            join,
        }
    }

    pub fn send(&self, job: DaveJob) {
        if let Some(jobs) = &self.jobs {
            let _lost_host_reports_on_poll = jobs.send(job);
        }
    }

    pub fn poll(&self) -> HostPoll {
        let Some(effects) = &self.effects else {
            return HostPoll::Lost;
        };
        match effects.try_recv() {
            Ok(effects) => HostPoll::Effects(effects),
            Err(TryRecvError::Empty) => HostPoll::Idle,
            Err(TryRecvError::Disconnected) => HostPoll::Lost,
        }
    }
}

impl Drop for DaveHostThread {
    fn drop(&mut self) {
        self.stop.store(true, Ordering::Release);
        self.jobs = None;
        self.effects = None;
        if let Some(join) = self.join.take() {
            let _host_panic_was_reported_as_lost = join.join();
        }
    }
}
