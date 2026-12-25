// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use tokio::sync::mpsc::Sender;
use tokio::sync::mpsc::error::TrySendError;

use crate::sfu::media_write_epoch::SinkMediaEpochSource;
use crate::sfu::metrics::{KeyframeOverloadReason, QuicMediaDropReason, QuicMetrics};

use super::transport_quic_egress::{
    EgressItem, EgressPushRejection, EgressRing, egress_item_keyframe_rejection, lock_egress_ring,
    lock_keyframe_assembly,
};
use super::transport_quic_keyframe_assembly::{KeyframeAssembly, KeyframeGroupRejection};
use super::transport_quic_keyframe_tasks::KeyframeWriteTasks;
use crate::sfu::forward::DeferredEgressCompletion;

#[derive(Clone)]
pub(super) struct QuicEgressSink {
    pub(super) ring: Arc<std::sync::Mutex<EgressRing>>,
    pub(super) keyframe_assembly: Arc<std::sync::Mutex<KeyframeAssembly>>,
    pub(super) keyframe_writes: Arc<std::sync::Mutex<KeyframeWriteTasks>>,
    pub(super) receive_epoch: SinkMediaEpochSource,
    pub(super) rtcp_epoch: SinkMediaEpochSource,
    pub(super) signal: Sender<()>,
    pub(super) keyframe_admission_tx: Sender<DeferredEgressCompletion>,
    pub(super) metrics: Arc<QuicMetrics>,
    pub(super) fatal_keyframe_overload: Arc<AtomicBool>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum QuicEgressPushOutcome {
    Accepted,
    Contended,
    Rejected,
    Closed,
}

impl QuicEgressSink {
    pub(super) fn push(&self, item: EgressItem) -> QuicEgressPushOutcome {
        let item_bytes = item.byte_len();
        if !item.rtcp_datagram_is_framable() {
            self.metrics.record_rtcp_oversize();
            self.metrics
                .record_media_drop(QuicMediaDropReason::RtcpOversize, item_bytes);
            return QuicEgressPushOutcome::Rejected;
        }
        if self.signal.is_closed() {
            self.metrics
                .record_media_drop(QuicMediaDropReason::SinkClosed, item_bytes);
            return QuicEgressPushOutcome::Closed;
        }
        let mut ring = match self.ring.try_lock() {
            Ok(ring) => ring,
            Err(std::sync::TryLockError::WouldBlock) => {
                item.record_downlink_loss(crate::clock::now());
                self.reject_keyframe_group(egress_item_keyframe_rejection(&item));
                self.metrics
                    .record_media_drop(QuicMediaDropReason::EgressContended, item_bytes);
                return QuicEgressPushOutcome::Contended;
            }
            Err(std::sync::TryLockError::Poisoned(_)) => {
                panic!("QUIC egress ring lock poisoned during producer admission")
            }
        };
        let dropped = match ring.push(item, crate::clock::now()) {
            Ok(dropped) => dropped,
            Err(EgressPushRejection::Stale) => {
                self.metrics
                    .record_media_drop(QuicMediaDropReason::EgressStale, item_bytes);
                return QuicEgressPushOutcome::Rejected;
            }
            Err(EgressPushRejection::Overloaded(rejection)) => {
                drop(ring);
                self.reject_keyframe_group(rejection);
                self.metrics
                    .record_media_drop(QuicMediaDropReason::EgressQueueFull, item_bytes);
                return QuicEgressPushOutcome::Rejected;
            }
        };
        drop(ring);
        if let Some(dropped) = dropped {
            self.metrics
                .record_media_drop(QuicMediaDropReason::EgressEvicted, dropped.byte_len());
        }
        match self.signal.try_send(()) {
            Ok(()) | Err(TrySendError::Full(())) => QuicEgressPushOutcome::Accepted,
            Err(TrySendError::Closed(())) => {
                self.metrics
                    .record_media_drop(QuicMediaDropReason::SinkClosed, item_bytes);
                QuicEgressPushOutcome::Closed
            }
        }
    }

    pub(super) fn reject_deferred_egress(
        &self,
        keyframe: Option<KeyframeGroupRejection>,
        bytes: usize,
    ) {
        self.track_rejected_keyframe_group(keyframe);
        self.metrics
            .record_media_drop(QuicMediaDropReason::DeferredRejected, bytes);
    }

    pub(super) fn depth(&self) -> usize {
        lock_egress_ring(&self.ring).depth()
    }

    fn reject_keyframe_group(&self, rejection: Option<KeyframeGroupRejection>) {
        if rejection.is_none() {
            return;
        }
        self.metrics
            .record_keyframe_overload(KeyframeOverloadReason::EgressRejected);
        self.track_rejected_keyframe_group(rejection);
    }

    fn track_rejected_keyframe_group(&self, rejection: Option<KeyframeGroupRejection>) {
        let Some(rejection) = rejection else {
            return;
        };
        let tracked =
            lock_keyframe_assembly(&self.keyframe_assembly).reject_unqueued_group(rejection);
        if tracked {
            return;
        }
        self.fatal_keyframe_overload.store(true, Ordering::Release);
        match self.signal.try_send(()) {
            Ok(()) | Err(TrySendError::Full(())) | Err(TrySendError::Closed(())) => {}
        }
    }
}
