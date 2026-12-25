// SPDX-License-Identifier: AGPL-3.0-or-later

use std::future::Future;
use std::time::Duration;

use tokio::task::{JoinError, JoinHandle, JoinSet};

pub(crate) const TASK_SHUTDOWN_TIMEOUT: Duration = Duration::from_secs(2);

pub(crate) struct TaskOwner {
    tasks: JoinSet<()>,
    limit: usize,
}

impl TaskOwner {
    pub(crate) fn bounded(limit: usize) -> Self {
        assert!(limit > 0);
        Self {
            tasks: JoinSet::new(),
            limit,
        }
    }

    pub(crate) fn spawn<F>(&mut self, task: F)
    where
        F: Future<Output = ()> + Send + 'static,
    {
        if self.try_spawn(task).is_err() {
            panic!("static task owner capacity exhausted");
        }
    }

    pub(crate) fn try_spawn<F>(&mut self, task: F) -> Result<(), F>
    where
        F: Future<Output = ()> + Send + 'static,
    {
        self.reap_finished();
        if self.tasks.len() >= self.limit {
            return Err(task);
        }
        self.tasks.spawn(task);
        assert!(self.tasks.len() <= self.limit);
        Ok(())
    }

    pub(crate) fn reap_finished(&mut self) {
        let mut panics = Vec::new();
        while let Some(result) = self.tasks.try_join_next() {
            collect_task_panic(&mut panics, result);
        }
        assert!(panics.is_empty(), "owned tasks panicked: {panics:?}");
    }

    pub(crate) async fn shutdown(&mut self) {
        self.tasks.abort_all();
        let mut panics = Vec::new();
        let drain = async {
            while let Some(result) = self.tasks.join_next().await {
                collect_task_panic(&mut panics, result);
            }
        };
        let result = tokio::time::timeout(TASK_SHUTDOWN_TIMEOUT, drain).await;
        let completed = result.is_ok();
        assert!(
            completed,
            "owned task shutdown exceeded its deadline: panics={panics:?}"
        );
        assert!(panics.is_empty(), "owned tasks panicked: {panics:?}");
        assert!(self.tasks.is_empty());
    }
}

impl Drop for TaskOwner {
    fn drop(&mut self) {
        self.tasks.abort_all();
    }
}

pub(crate) async fn abort_and_drain_handles(handles: &mut Vec<JoinHandle<()>>) {
    for handle in handles.iter() {
        handle.abort();
    }
    let mut panics = Vec::new();
    let drain = async {
        while let Some(handle) = handles.pop() {
            collect_task_panic(&mut panics, handle.await);
        }
    };
    let result = tokio::time::timeout(TASK_SHUTDOWN_TIMEOUT, drain).await;
    let completed = result.is_ok();
    assert!(
        completed,
        "owned task handle shutdown exceeded its deadline: panics={panics:?}"
    );
    assert!(panics.is_empty(), "owned task handles panicked: {panics:?}");
    assert!(handles.is_empty());
}

fn collect_task_panic(panics: &mut Vec<JoinError>, result: Result<(), JoinError>) {
    if let Err(error) = result
        && error.is_panic()
    {
        panics.push(error);
    }
}
