// SPDX-License-Identifier: AGPL-3.0-or-later

use tokio::sync::mpsc::{OwnedPermit, error::TrySendError};

use crate::sfu::forward::DeferredEgressCompletion;
use crate::sfu::metrics::KeyframeOverloadReason;

use super::transport_quic_egress_admission::QuicEgressSink;
use super::transport_quic_session::QuicSession;
use super::{Arc, KEYFRAME_ADMISSION_COMPLETIONS_DRAIN_MAX, KEYFRAME_ADMISSION_SETTLEMENTS_MAX};

pub(super) struct KeyframeAdmissionSettlement {
    permit: Option<OwnedPermit<DeferredEgressCompletion>>,
    completion: Option<DeferredEgressCompletion>,
}

pub(super) struct KeyframeAdmissionPermit {
    permit: OwnedPermit<DeferredEgressCompletion>,
}

impl KeyframeAdmissionPermit {
    pub(super) fn bind(self, completion: DeferredEgressCompletion) -> KeyframeAdmissionSettlement {
        KeyframeAdmissionSettlement::new(self.permit, completion)
    }
}

impl KeyframeAdmissionSettlement {
    fn new(
        permit: OwnedPermit<DeferredEgressCompletion>,
        completion: DeferredEgressCompletion,
    ) -> Self {
        assert!(completion.activates_admission);
        assert!(!completion.delivered);
        Self {
            permit: Some(permit),
            completion: Some(completion),
        }
    }

    fn settle(&mut self, delivered: bool) {
        let mut completion = self
            .completion
            .take()
            .expect("keyframe admission settlement completes exactly once");
        completion.delivered = delivered;
        let permit = self
            .permit
            .take()
            .expect("keyframe admission settlement retains its channel permit");
        drop(permit.send(completion));
    }

    pub(super) fn record_sent(&mut self) {
        self.settle(true);
    }
}

impl Drop for KeyframeAdmissionSettlement {
    fn drop(&mut self) {
        assert_eq!(self.permit.is_some(), self.completion.is_some());
        if self.completion.is_some() {
            self.settle(false);
        }
    }
}

impl QuicEgressSink {
    pub(super) fn try_reserve_keyframe_admission(&self) -> Option<KeyframeAdmissionPermit> {
        let permit = match self.keyframe_admission_tx.clone().try_reserve_owned() {
            Ok(permit) => permit,
            Err(TrySendError::Full(_)) => {
                self.metrics
                    .record_keyframe_overload(KeyframeOverloadReason::AdmissionQueue);
                return None;
            }
            Err(TrySendError::Closed(_)) => return None,
        };
        Some(KeyframeAdmissionPermit { permit })
    }
}

impl QuicSession {
    pub(super) async fn handle_keyframe_admission_completion(
        &mut self,
        first: DeferredEgressCompletion,
        batch_limit: usize,
    ) -> usize {
        assert!(batch_limit > 0);
        assert!(batch_limit <= KEYFRAME_ADMISSION_COMPLETIONS_DRAIN_MAX);
        self.keyframe_admission_completion_scratch.clear();
        self.keyframe_admission_completion_scratch.push(first);
        while self.keyframe_admission_completion_scratch.len() < batch_limit {
            let Ok(completion) = self.keyframe_admission_completion_rx.try_recv() else {
                break;
            };
            self.keyframe_admission_completion_scratch.push(completion);
        }
        self.apply_keyframe_admission_completions().await;
        let processed = self.keyframe_admission_completion_scratch.len();
        self.keyframe_admission_completion_scratch.clear();
        processed
    }

    async fn apply_keyframe_admission_completions(&mut self) {
        let first = self
            .keyframe_admission_completion_scratch
            .first()
            .expect("keyframe admission completion batch is not empty");
        let channel = Arc::clone(&first.channel);
        let bound = self
            .bound
            .as_ref()
            .expect("keyframe admission completions require a bound session");
        assert_eq!(bound.channel.as_ref(), channel.as_ref());
        for completion in &self.keyframe_admission_completion_scratch {
            assert_eq!(completion.channel.as_ref(), channel.as_ref());
            assert_eq!(completion.subscriber_quic_id, self.id);
        }
        let graph = Arc::clone(&self.graph);
        graph.lock().complete_forward_fanout(
            channel.as_ref(),
            &self.keyframe_admission_completion_scratch,
            crate::clock::now(),
        );
    }

    pub(super) async fn drain_keyframe_admission_completions(&mut self) {
        let mut drained = 0usize;
        while drained < KEYFRAME_ADMISSION_SETTLEMENTS_MAX {
            let Ok(first) = self.keyframe_admission_completion_rx.try_recv() else {
                break;
            };
            let remaining = KEYFRAME_ADMISSION_SETTLEMENTS_MAX
                .checked_sub(drained)
                .expect("bounded keyframe admission completion drain cannot underflow");
            let batch_limit = remaining.min(KEYFRAME_ADMISSION_COMPLETIONS_DRAIN_MAX);
            let processed = self
                .handle_keyframe_admission_completion(first, batch_limit)
                .await;
            drained = drained
                .checked_add(processed)
                .expect("bounded keyframe admission completion drain fits usize");
        }
    }
}
