// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;

use crate::sfu::metrics::IngressDropReason;

use super::{
    Arc, DeferredEgress, DeferredEgressCompletion, FORWARD_FANOUT_PAGE_MAX,
    ForwardFanoutContinuation, ForwardFanoutPage, ForwardFanoutScratch, ForwardFanoutStart,
    QUIC_FANOUT_SOURCES_MAX, QuicEgress, QuicEgressPushOutcome, SessionHandle, SharedChannelGraph,
    TrackSource, VOICE_KEYFRAME_STREAM_PACKETS_MAX,
};

pub(super) const QUIC_FANOUT_LANE_ITEMS_MAX: usize = 2 * VOICE_KEYFRAME_STREAM_PACKETS_MAX;

const QUIC_FANOUT_LANE_RETAINED_MAX: usize = FORWARD_FANOUT_PAGE_MAX;

const QUIC_FANOUT_BUFFER_LEASES_MAX: usize = QUIC_FANOUT_SOURCES_MAX + 1;

const _: () = assert!(QUIC_FANOUT_LANE_ITEMS_MAX >= VOICE_KEYFRAME_STREAM_PACKETS_MAX);
const _: () = assert!(QUIC_FANOUT_LANE_RETAINED_MAX <= QUIC_FANOUT_LANE_ITEMS_MAX);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ForwardFanoutLaneAdmission {
    Idle,
    Queue,
    Full,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ForwardFanoutLaneQueue {
    Queued,
    Idle,
    Full,
    Allocation,
}

struct ForwardFanoutLaneState<T> {
    running: bool,
    pending: VecDeque<T>,
}

pub(super) struct ForwardFanoutLane<T> {
    state: std::sync::Mutex<ForwardFanoutLaneState<T>>,
}

impl<T> ForwardFanoutLane<T> {
    pub(super) fn new() -> Self {
        Self {
            state: std::sync::Mutex::new(ForwardFanoutLaneState {
                running: false,
                pending: VecDeque::new(),
            }),
        }
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, ForwardFanoutLaneState<T>> {
        self.state
            .lock()
            .expect("forward fanout lane lock poisoned")
    }

    pub(super) fn admission(&self, items: usize) -> ForwardFanoutLaneAdmission {
        assert!(items > 0);
        assert!(items <= VOICE_KEYFRAME_STREAM_PACKETS_MAX);
        let state = self.lock();
        if !state.running {
            assert!(state.pending.is_empty());
            return ForwardFanoutLaneAdmission::Idle;
        }
        let queued = state
            .pending
            .len()
            .checked_add(items)
            .expect("bounded fanout lane length fits usize");
        if queued <= QUIC_FANOUT_LANE_ITEMS_MAX {
            ForwardFanoutLaneAdmission::Queue
        } else {
            ForwardFanoutLaneAdmission::Full
        }
    }

    pub(super) fn claim(&self) {
        let mut state = self.lock();
        assert!(!state.running);
        assert!(state.pending.is_empty());
        state.running = true;
    }

    pub(super) fn try_queue(
        &self,
        items: usize,
        mut next: impl FnMut() -> Option<T>,
    ) -> ForwardFanoutLaneQueue {
        assert!(items > 0);
        let mut state = self.lock();
        if !state.running {
            assert!(state.pending.is_empty());
            return ForwardFanoutLaneQueue::Idle;
        }
        if !state
            .pending
            .len()
            .checked_add(items)
            .is_some_and(|queued| queued <= QUIC_FANOUT_LANE_ITEMS_MAX)
        {
            return ForwardFanoutLaneQueue::Full;
        }
        if state.pending.try_reserve(items).is_err() {
            return ForwardFanoutLaneQueue::Allocation;
        }
        for _ in 0..items {
            let item = next().expect("queued fanout batch yields its counted items");
            state.pending.push_back(item);
        }
        ForwardFanoutLaneQueue::Queued
    }

    pub(super) fn next_or_idle(&self) -> Option<T> {
        let mut state = self.lock();
        assert!(state.running);
        let next = state.pending.pop_front();
        if next.is_none() {
            state.running = false;
            state.pending.shrink_to(QUIC_FANOUT_LANE_RETAINED_MAX);
        }
        next
    }
}

pub(super) fn fanout_source_index(source: TrackSource) -> usize {
    match source {
        TrackSource::Mic => 0,
        TrackSource::Camera => 1,
        TrackSource::ScreenVideo => 2,
        TrackSource::ScreenAudio => 3,
        TrackSource::Rtx => 4,
    }
}

struct ForwardFanoutBuffers {
    completions: Vec<DeferredEgressCompletion>,
    egress: Vec<DeferredEgress>,
    keyframe_starts: Vec<ForwardFanoutStart>,
    subscribers: Vec<SessionHandle>,
}

impl ForwardFanoutBuffers {
    fn new() -> Self {
        Self {
            completions: Vec::with_capacity(FORWARD_FANOUT_PAGE_MAX),
            egress: Vec::with_capacity(FORWARD_FANOUT_PAGE_MAX),
            keyframe_starts: Vec::new(),
            subscribers: Vec::with_capacity(FORWARD_FANOUT_PAGE_MAX),
        }
    }
}

struct ForwardFanoutBufferOwner {
    available: Arc<std::sync::Mutex<Option<ForwardFanoutBuffers>>>,
}

impl ForwardFanoutBufferOwner {
    fn new() -> Self {
        Self {
            available: Arc::new(std::sync::Mutex::new(Some(ForwardFanoutBuffers::new()))),
        }
    }

    fn try_take(&self) -> Option<ForwardFanoutBufferLease> {
        let buffers = lock_fanout_buffers(&self.available).take()?;
        Some(ForwardFanoutBufferLease {
            available: Arc::clone(&self.available),
            buffers: Some(buffers),
        })
    }
}

pub(super) struct ForwardFanoutBufferPool {
    owners: Vec<ForwardFanoutBufferOwner>,
}

impl ForwardFanoutBufferPool {
    pub(super) fn new() -> Self {
        let mut owners = Vec::with_capacity(QUIC_FANOUT_BUFFER_LEASES_MAX);
        owners.push(ForwardFanoutBufferOwner::new());
        Self { owners }
    }

    pub(super) fn take(&mut self) -> ForwardFanoutBufferLease {
        for owner in &self.owners {
            if let Some(lease) = owner.try_take() {
                return lease;
            }
        }
        assert!(self.owners.len() < QUIC_FANOUT_BUFFER_LEASES_MAX);
        let owner = ForwardFanoutBufferOwner::new();
        let lease = owner
            .try_take()
            .expect("new fanout buffer owner provides its initial lease");
        self.owners.push(owner);
        lease
    }
}

pub(super) struct ForwardFanoutBufferLease {
    available: Arc<std::sync::Mutex<Option<ForwardFanoutBuffers>>>,
    buffers: Option<ForwardFanoutBuffers>,
}

impl ForwardFanoutBufferLease {
    pub(super) fn graph_scratch(&mut self) -> ForwardFanoutScratch<'_> {
        let buffers = self
            .buffers
            .as_mut()
            .expect("active fanout buffer lease retains its buffers");
        ForwardFanoutScratch {
            egress: std::mem::take(&mut buffers.egress),
            subscribers: &mut buffers.subscribers,
        }
    }

    fn buffers_mut(&mut self) -> &mut ForwardFanoutBuffers {
        self.buffers
            .as_mut()
            .expect("active fanout buffer lease retains its buffers")
    }

    pub(super) fn try_reserve_keyframe_starts(&mut self, count: usize) -> bool {
        assert!(count > 0);
        assert!(count <= VOICE_KEYFRAME_STREAM_PACKETS_MAX);
        let buffers = self.buffers_mut();
        assert!(buffers.keyframe_starts.is_empty());
        buffers.keyframe_starts.try_reserve_exact(count).is_ok()
    }

    pub(super) fn push_keyframe_start(&mut self, start: ForwardFanoutStart) {
        let starts = &mut self.buffers_mut().keyframe_starts;
        assert!(starts.len() < starts.capacity());
        assert!(starts.len() < VOICE_KEYFRAME_STREAM_PACKETS_MAX);
        starts.push(start);
    }

    pub(super) fn keyframe_start_count(&self) -> usize {
        self.buffers
            .as_ref()
            .expect("active fanout buffer lease retains its buffers")
            .keyframe_starts
            .len()
    }

    pub(super) fn reject_keyframe_start_range(
        &mut self,
        graph: &mut super::ChannelGraph,
        start: usize,
        end: usize,
    ) {
        let starts = &mut self.buffers_mut().keyframe_starts;
        assert!(start < end);
        assert!(end <= starts.len());
        for prepared in &mut starts[start..end] {
            graph.reject_prepared_forward_payload_fanout(
                prepared,
                IngressDropReason::KeyframeStreamRejected,
            );
        }
    }

    pub(super) fn reverse_keyframe_starts(&mut self) {
        let starts = &mut self.buffers_mut().keyframe_starts;
        assert!(!starts.is_empty());
        starts.reverse();
    }

    pub(super) fn pop_keyframe_start(&mut self) -> Option<ForwardFanoutStart> {
        self.buffers_mut().keyframe_starts.pop()
    }
}

impl Drop for ForwardFanoutBufferLease {
    fn drop(&mut self) {
        let mut buffers = self
            .buffers
            .take()
            .expect("active fanout buffer lease returns its buffers once");
        buffers.keyframe_starts.clear();
        assert!(
            lock_fanout_buffers(&self.available)
                .replace(buffers)
                .is_none()
        );
    }
}

fn lock_fanout_buffers(
    buffers: &std::sync::Mutex<Option<ForwardFanoutBuffers>>,
) -> std::sync::MutexGuard<'_, Option<ForwardFanoutBuffers>> {
    buffers.lock().expect("fanout buffer owner lock poisoned")
}

pub(super) struct ForwardFanoutStream {
    pub(super) graph: SharedChannelGraph,
    pub(super) channel: Arc<str>,
    pub(super) buffers: ForwardFanoutBufferLease,
}

pub(super) struct DispatchedForwardFanout {
    pub(super) channel: Arc<str>,
    pub(super) source: TrackSource,
    pub(super) page: ForwardFanoutPage,
    pub(super) buffers: ForwardFanoutBufferLease,
}

pub(super) async fn run_forward_fanout_lane(
    mut stream: ForwardFanoutStream,
    continuation: Option<ForwardFanoutContinuation>,
    lane: Arc<ForwardFanoutLane<ForwardFanoutStart>>,
) {
    if let Some(continuation) = continuation {
        complete_forward_fanout_continuation(&mut stream, continuation).await;
    }
    while let Some(start) = stream.buffers.pop_keyframe_start() {
        start_forward_fanout_to_completion(&mut stream, start).await;
        tokio::task::yield_now().await;
    }
    loop {
        tokio::task::yield_now().await;
        let Some(start) = lane.next_or_idle() else {
            return;
        };
        start_forward_fanout_to_completion(&mut stream, start).await;
    }
}

async fn start_forward_fanout_to_completion(
    stream: &mut ForwardFanoutStream,
    start: ForwardFanoutStart,
) {
    let page = {
        let (mut graph, now) = stream.graph.lock_now();
        let scratch = stream.buffers.graph_scratch();
        graph.start_prepared_forward_payload_fanout(start, scratch, now)
    };
    deliver_forward_fanout_to_completion(stream, page).await;
}

async fn complete_forward_fanout_continuation(
    stream: &mut ForwardFanoutStream,
    mut continuation: ForwardFanoutContinuation,
) {
    loop {
        let page = {
            let (mut guard, now) = stream.graph.lock_now();
            let scratch = stream.buffers.graph_scratch();
            guard.continue_forward_payload_fanout(continuation, scratch, now)
        };
        let Some(next) = deliver_forward_fanout_page(stream, page).await else {
            return;
        };
        continuation = next;
        tokio::task::yield_now().await;
    }
}

pub(super) async fn deliver_forward_fanout_to_completion(
    stream: &mut ForwardFanoutStream,
    page: ForwardFanoutPage,
) {
    let Some(continuation) = deliver_forward_fanout_page(stream, page).await else {
        return;
    };
    complete_forward_fanout_continuation(stream, continuation).await;
}

pub(super) async fn deliver_forward_fanout_page(
    stream: &mut ForwardFanoutStream,
    page: ForwardFanoutPage,
) -> Option<ForwardFanoutContinuation> {
    let ForwardFanoutPage {
        mut egress,
        publisher_rtcp,
        continuation,
    } = page;
    if let Some(rtcp) = publisher_rtcp {
        rtcp.deliver();
    }
    let buffers = stream.buffers.buffers_mut();
    buffers.completions.clear();
    for deferred in egress.drain(..) {
        let completion = queue_deferred_egress(&stream.channel, deferred);
        if let Some(completion) = completion {
            assert!(buffers.completions.len() < FORWARD_FANOUT_PAGE_MAX);
            buffers.completions.push(completion);
        }
    }
    let ForwardFanoutStream {
        graph,
        channel,
        buffers,
        ..
    } = stream;
    let buffers = buffers.buffers_mut();
    buffers.egress = egress;
    if !buffers.completions.is_empty() {
        graph
            .lock()
            .complete_forward_fanout(channel, &buffers.completions, crate::clock::now());
    }
    continuation
}

pub(crate) fn queue_deferred_egress(
    channel: &Arc<str>,
    mut deferred: DeferredEgress,
) -> Option<DeferredEgressCompletion> {
    let mut immediate_completion = deferred.take_admission_completion(channel);
    let subscriber_quic = deferred.subscriber_quic().clone();
    let keyframe_admission = if immediate_completion
        .as_ref()
        .is_some_and(|completion| completion.activates_admission)
    {
        let completion = immediate_completion
            .take()
            .expect("admission-activating egress retains its completion");
        let Some(permit) = subscriber_quic.try_reserve_keyframe_admission() else {
            return Some(completion);
        };
        Some(permit.bind(completion))
    } else {
        None
    };
    let packet = deferred.take_packet();
    let delivered = matches!(
        subscriber_quic.deliver_egress(QuicEgress {
            publisher: packet.publisher,
            publisher_epoch: packet.publisher_epoch,
            sink_media_epoch: packet.sink_media_epoch,
            source: packet.source,
            egress_ssrc: packet.egress_ssrc,
            rtx_ssrc: packet.rtx_ssrc,
            payload_type: packet.payload_type,
            sequence: packet.sequence,
            timestamp: packet.timestamp,
            marker: packet.marker,
            csrcs: packet.csrcs,
            keyframe: packet.keyframe,
            keyframe_start: packet.keyframe_start,
            recovery_only: packet.recovery_only,
            pacing_bps: packet.pacing_bps,
            window_bps: packet.window_bps,
            keyframe_bps: packet.keyframe_bps,
            header_extension: packet.header_extension,
            transport_cc: packet.transport_cc,
            payload: packet.payload,
            keyframe_admission,
        }),
        QuicEgressPushOutcome::Accepted
    );
    immediate_completion.map(|mut completion| {
        completion.delivered = delivered;
        completion
    })
}
