// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Weak;

use futures::FutureExt;

use crate::sfu::metrics::QuicMediaDropReason;
use crate::sfu::session::{SessionKey, TrackSource};

use super::KEYFRAME_STREAM_WRITES_MAX;
use super::transport_quic_egress::lock_keyframe_writes;
use super::transport_quic_egress_fencing::sink_matches_release;
use super::transport_quic_keyframe_assembly::KeyframePackets;
use super::transport_quic_keyframe_write::KeyframeWriteSettlement;

pub(super) struct KeyframeWriteTask {
    pub(super) publisher: SessionKey,
    pub(super) source: TrackSource,
    pub(super) packets: KeyframePackets,
    pub(super) settlement: Weak<KeyframeWriteSettlement>,
    pub(super) task: tokio::task::JoinHandle<()>,
}

impl KeyframeWriteTask {
    fn abort_and_record_drop(&self, reason: QuicMediaDropReason) {
        if let Some(settlement) = self.settlement.upgrade() {
            settlement.record_drop(reason);
        }
        self.task.abort();
    }
}

pub(super) struct KeyframeWriteTasks {
    tasks: Vec<KeyframeWriteTask>,
}

impl KeyframeWriteTasks {
    fn drain_finished(&mut self) {
        let mut index = 0usize;
        while index < self.tasks.len() {
            if !self.tasks[index].task.is_finished() {
                index = index
                    .checked_add(1)
                    .expect("bounded keyframe task index fits usize");
                continue;
            }
            let entry = self.tasks.swap_remove(index);
            let result = entry
                .task
                .now_or_never()
                .expect("finished keyframe write task resolves without waiting");
            if let Err(error) = result {
                assert!(
                    error.is_cancelled(),
                    "keyframe write task panicked: {error}"
                );
            }
        }
    }

    pub(super) fn insert(&mut self, registration: KeyframeWriteTask) {
        self.drain_finished();
        assert!(self.tasks.len() < KEYFRAME_STREAM_WRITES_MAX);
        self.tasks.push(registration);
        assert!(self.tasks.len() <= KEYFRAME_STREAM_WRITES_MAX);
    }

    pub(super) fn abort_sink(&mut self, publisher: &SessionKey, source: TrackSource) {
        self.drain_finished();
        self.tasks.retain(|entry| {
            if !sink_matches_release(&entry.publisher, entry.source, publisher, source) {
                return true;
            }
            entry.abort_and_record_drop(QuicMediaDropReason::SinkReleased);
            true
        });
    }

    pub(super) fn abort_all(&mut self) {
        self.drain_finished();
        for entry in &self.tasks {
            entry.abort_and_record_drop(QuicMediaDropReason::SessionRevoked);
        }
    }

    pub(super) fn abort_and_drain_into(&mut self, handles: &mut Vec<tokio::task::JoinHandle<()>>) {
        let required = handles
            .len()
            .checked_add(self.tasks.len())
            .expect("bounded keyframe shutdown task count fits usize");
        assert!(required <= handles.capacity());
        for entry in self.tasks.drain(..) {
            entry.abort_and_record_drop(QuicMediaDropReason::SessionRevoked);
            handles.push(entry.task);
        }
    }
}

impl Default for KeyframeWriteTasks {
    fn default() -> Self {
        Self {
            tasks: Vec::with_capacity(KEYFRAME_STREAM_WRITES_MAX),
        }
    }
}

impl super::QuicHandle {
    pub(crate) fn writing_keyframe_packet(
        &self,
        publisher: &SessionKey,
        ssrc: u32,
        timestamp: u32,
        sequence: u16,
    ) -> bool {
        lock_keyframe_writes(&self.media.keyframe_writes)
            .tasks
            .iter()
            .any(|write| {
                &write.publisher == publisher
                    && write.packets.contains(ssrc, timestamp, sequence)
                    && !write.task.is_finished()
            })
    }
}
