// SPDX-License-Identifier: AGPL-3.0-or-later

use super::transport_quic_datagram_pool::DatagramBufferPool;
use super::transport_quic_egress::{EgressRing, lock_keyframe_writes};
use super::transport_quic_egress_admission::QuicEgressSink;
use super::transport_quic_fanout::{
    DispatchedForwardFanout, ForwardFanoutBufferLease, ForwardFanoutBufferPool, ForwardFanoutLane,
    ForwardFanoutLaneAdmission, ForwardFanoutLaneQueue, ForwardFanoutStream,
    deliver_forward_fanout_page, fanout_source_index, run_forward_fanout_lane,
};
use super::transport_quic_fec::NodeFec;
use super::transport_quic_framing::{
    ParsedIngressRtp, downlink_probes_negotiated, reliable_keyframe_stream_negotiated,
};
use super::transport_quic_ingress::PendingMicStart;
use super::transport_quic_keyframe_assembly::KeyframeAssembly;
use super::transport_quic_keyframe_capacity::{
    KeyframeRead, KeyframeReadBuffer, ReliableKeyframeCapacity,
};
use super::transport_quic_keyframe_tasks::KeyframeWriteTasks;
use super::transport_quic_pacing::{EgressPacer, wait_for_media_due};
use super::{
    Arc, Bytes, BytesMut, CONTROL_FRAME_LEN_MAX, ControlMessage, ControlReadOutcome,
    IncomingSession, Instant, KEYFRAME_REQUEST_WINDOW, KEYFRAME_REQUESTS_PER_WINDOW_MAX,
    KEYFRAME_STREAM_READS_MAX, KEYFRAME_STREAM_WRITES_MAX, MediaConnection, MediaRecvStream,
    MediaSendStream, MediaTransportError, QUIC_CONNECTION_STATS_INTERVAL, QUIC_CONTROL_DEPTH_MAX,
    QUIC_EGRESS_SIGNAL_DEPTH, QUIC_FANOUT_SOURCES_MAX, QuicConnectionStatsTracker, QuicHandle,
    QuicMetrics, Receiver, RefCell, RtcpFeedbackScratch, Semaphore, Sender, SessionKey,
    SharedChannelGraph, SinkMediaEpochSource, TaskOwner, TrackSource,
    UNTRUSTED_INGRESS_BYTES_PER_WINDOW_MAX, UNTRUSTED_INGRESS_ITEMS_PER_WINDOW_MAX,
    UNTRUSTED_INGRESS_WINDOW, VOICE_KEYFRAME_STREAM_PACKETS_MAX, abort_and_drain_handles,
    encode_control_framed, mpsc_channel, next_quic_session_id, read_control_message,
};
use crate::sfu::control::established_session_capacity::EstablishedSessionPermit;
use crate::sfu::forward::{
    ClaimedConnectToken, DeferredEgressCompletion, DownlinkTransportCcSender,
    ForwardFanoutContinuation, ForwardFanoutStart,
};
use crate::sfu::metrics::IngressDropReason;
use fluxer_voice_protocol::migrate::wire::VOICE_MOVE_OLD_PATH_LAG_MS;
use fluxer_voice_protocol::quic::media_window::{MediaWindowLink, MediaWindowSignals};
use fluxer_voice_protocol::quic::protocol::{
    MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE, MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
    MEDIA_SHUTDOWN_CLOSE_CODE, MEDIA_SHUTDOWN_REASON,
};
use futures::FutureExt;
use tokio::sync::watch;

pub(super) struct BoundSession {
    pub(super) channel: Arc<str>,
    pub(super) key: SessionKey,
    pub(super) mesh: Option<Arc<std::sync::atomic::AtomicBool>>,
}

pub(super) struct SpawnedQuicSession {
    pub(super) handle: QuicHandle,
    pub(super) session: QuicSession,
    pub(super) session_id: u64,
}

struct QuicSessionInit {
    id: u64,
    incoming: IncomingSession,
    metrics: Arc<QuicMetrics>,
    shutdown: watch::Receiver<super::SessionClose>,
    media_ring: Arc<std::sync::Mutex<EgressRing>>,
    media_signal: Receiver<()>,
    keyframe_admission_completion_rx: Receiver<DeferredEgressCompletion>,
    keyframe_assembly: Arc<std::sync::Mutex<KeyframeAssembly>>,
    keyframe_writes: Arc<std::sync::Mutex<KeyframeWriteTasks>>,
    receive_epoch: SinkMediaEpochSource,
    rtcp_epoch: SinkMediaEpochSource,
    keyframe_read_outcome_tx: Sender<KeyframeReadOutcome>,
    keyframe_read_outcome_rx: Receiver<KeyframeReadOutcome>,
    connection_stats: QuicConnectionStatsTracker,
    reliable_keyframe_capacity: Arc<ReliableKeyframeCapacity>,
    fatal_keyframe_overload: Arc<std::sync::atomic::AtomicBool>,
}

impl SpawnedQuicSession {
    pub(super) fn new(
        incoming: IncomingSession,
        metrics: Arc<QuicMetrics>,
        reliable_keyframe_capacity: Arc<ReliableKeyframeCapacity>,
    ) -> Self {
        let (shutdown_tx, shutdown_rx) = watch::channel(super::SessionClose::Immediate);
        let (signal_tx, signal_rx) = mpsc_channel(QUIC_EGRESS_SIGNAL_DEPTH);
        let (keyframe_admission_tx, keyframe_admission_rx) =
            mpsc_channel(super::KEYFRAME_ADMISSION_SETTLEMENTS_MAX);
        let (keyframe_read_outcome_tx, keyframe_read_outcome_rx) =
            mpsc_channel(KEYFRAME_STREAM_READS_MAX);
        let media_ring = Arc::new(std::sync::Mutex::new(EgressRing::new(false)));
        let keyframe_assembly = Arc::new(std::sync::Mutex::new(KeyframeAssembly::new(Arc::clone(
            &reliable_keyframe_capacity,
        ))));
        let keyframe_writes = Arc::new(std::sync::Mutex::new(KeyframeWriteTasks::default()));
        let receive_epoch = SinkMediaEpochSource::new();
        let rtcp_epoch = SinkMediaEpochSource::new();
        let fatal_keyframe_overload = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let session_id = next_quic_session_id();
        let mut connection_stats = QuicConnectionStatsTracker::default();
        metrics.record_connection_stats(&mut connection_stats, incoming.connection.stats());
        let handle = QuicHandle {
            id: session_id,
            keyframe_stream: reliable_keyframe_stream_negotiated(incoming.media_capabilities),
            downlink_probes: downlink_probes_negotiated(incoming.media_capabilities),
            shutdown: shutdown_tx,
            close: super::SessionClose::Immediate,
            media: QuicEgressSink {
                ring: Arc::clone(&media_ring),
                keyframe_assembly: Arc::clone(&keyframe_assembly),
                keyframe_writes: Arc::clone(&keyframe_writes),
                receive_epoch: receive_epoch.clone(),
                rtcp_epoch: rtcp_epoch.clone(),
                signal: signal_tx,
                keyframe_admission_tx,
                metrics: Arc::clone(&metrics),
                fatal_keyframe_overload: Arc::clone(&fatal_keyframe_overload),
            },
        };
        let session = QuicSession::new(QuicSessionInit {
            id: session_id,
            incoming,
            metrics,
            shutdown: shutdown_rx,
            media_ring,
            media_signal: signal_rx,
            keyframe_admission_completion_rx: keyframe_admission_rx,
            keyframe_assembly,
            keyframe_writes,
            receive_epoch,
            rtcp_epoch,
            keyframe_read_outcome_tx,
            keyframe_read_outcome_rx,
            connection_stats,
            reliable_keyframe_capacity,
            fatal_keyframe_overload,
        });
        Self {
            handle,
            session,
            session_id,
        }
    }
}

pub(super) enum KeyframeReadOutcome {
    Ready(KeyframeRead),
    Malformed(KeyframeReadBuffer),
}

pub(super) struct UntrustedIngressBudget {
    window_start: Instant,
    items: u32,
    bytes: usize,
}

impl UntrustedIngressBudget {
    pub(super) fn new(now: Instant) -> Self {
        Self {
            window_start: now,
            items: 0,
            bytes: 0,
        }
    }

    pub(super) fn charge(&mut self, bytes: usize, now: Instant) -> bool {
        if now.duration_since(self.window_start) >= UNTRUSTED_INGRESS_WINDOW {
            self.window_start = now;
            self.items = 0;
            self.bytes = 0;
        }
        self.items = self
            .items
            .checked_add(1)
            .expect("untrusted ingress item budget exhausted");
        self.bytes = self
            .bytes
            .checked_add(bytes)
            .expect("untrusted ingress byte budget exhausted");
        let items_allowed = self.items <= UNTRUSTED_INGRESS_ITEMS_PER_WINDOW_MAX;
        let bytes_allowed = self.bytes <= UNTRUSTED_INGRESS_BYTES_PER_WINDOW_MAX;
        if !items_allowed {
            return false;
        }
        bytes_allowed
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum KeyframeRequestVerdict {
    Forward,
    Drop,
}

pub(super) struct KeyframeRequestBudget {
    window_start: Instant,
    requests: u32,
}

impl KeyframeRequestBudget {
    pub(super) fn new(now: Instant) -> Self {
        Self {
            window_start: now,
            requests: 0,
        }
    }

    pub(super) fn charge(&mut self, now: Instant) -> KeyframeRequestVerdict {
        if now.duration_since(self.window_start) >= KEYFRAME_REQUEST_WINDOW {
            self.window_start = now;
            self.requests = 0;
        }
        if self.requests >= KEYFRAME_REQUESTS_PER_WINDOW_MAX {
            return KeyframeRequestVerdict::Drop;
        }
        self.requests += 1;
        KeyframeRequestVerdict::Forward
    }
}

pub(super) struct QuicSession {
    pub(super) id: u64,
    pub(super) connection: MediaConnection,
    pub(super) graph: SharedChannelGraph,
    pub(super) metrics: Arc<QuicMetrics>,
    pub(super) shutdown: watch::Receiver<super::SessionClose>,
    pub(super) media_ring: Arc<std::sync::Mutex<EgressRing>>,
    pub(super) media_signal: Receiver<()>,
    pub(super) keyframe_admission_completion_rx: Receiver<DeferredEgressCompletion>,
    pub(super) keyframe_admission_completion_scratch: Vec<DeferredEgressCompletion>,
    pub(super) audio_batch: super::transport_quic_egress_drain::AudioBatchPath,
    pub(super) media_due_at: Option<Instant>,
    pub(super) downlink_probes: Vec<DownlinkTransportCcSender>,
    pub(super) probe_due_at: Option<Instant>,
    pub(super) datagram_buffers: RefCell<DatagramBufferPool>,
    pub(super) egress_pacer: Arc<std::sync::Mutex<EgressPacer>>,
    pub(super) keyframe_assembly: Arc<std::sync::Mutex<KeyframeAssembly>>,
    pub(super) keyframe_read_permits: Arc<Semaphore>,
    pub(super) keyframe_write_permits: Arc<Semaphore>,
    pub(super) keyframe_writes: Arc<std::sync::Mutex<KeyframeWriteTasks>>,
    pub(super) receive_epoch: SinkMediaEpochSource,
    pub(super) rtcp_epoch: SinkMediaEpochSource,
    pub(super) keyframe_read_outcome_tx: Sender<KeyframeReadOutcome>,
    pub(super) keyframe_read_outcome_rx: Receiver<KeyframeReadOutcome>,
    pub(super) keyframe_packet_scratch: Vec<Bytes>,
    pub(super) keyframe_parsed_scratch: Vec<ParsedIngressRtp>,
    pub(super) untrusted_ingress_budget: UntrustedIngressBudget,
    pub(super) keyframe_request_budget: KeyframeRequestBudget,
    pub(super) reliable_keyframe_capacity: Arc<ReliableKeyframeCapacity>,
    pub(super) fatal_keyframe_overload: Arc<std::sync::atomic::AtomicBool>,
    pub(super) rtcp_feedback_scratch: RtcpFeedbackScratch,
    pub(super) connection_stats: QuicConnectionStatsTracker,
    pub(super) pending_mic: Option<PendingMicStart>,
    pub(super) last_mic_wait: Option<Instant>,
    pub(super) rejecting_untrusted_ingress: bool,
    pub(super) datagram_heard: bool,
    pub(super) bound: Option<BoundSession>,
    pub(super) connect_claim: Option<ClaimedConnectToken>,
    pub(super) media_capabilities: u64,
    pub(super) control_send: Option<MediaSendStream>,
    pub(super) control_recv: Option<MediaRecvStream>,
    pub(super) control_receive_buffer: Option<BytesMut>,
    pub(super) fanout_tasks: [Option<tokio::task::JoinHandle<()>>; QUIC_FANOUT_SOURCES_MAX],
    pub(super) fanout_lanes: [Arc<ForwardFanoutLane<ForwardFanoutStart>>; QUIC_FANOUT_SOURCES_MAX],
    pub(super) fanout_buffers: ForwardFanoutBufferPool,
    pub(super) child_tasks: TaskOwner,
    pub(super) capacity_permit: Option<EstablishedSessionPermit>,
    pub(super) media_window: Option<Arc<MediaWindowLink>>,
    pub(super) media_window_seen: MediaWindowSignals,
    pub(super) fec: NodeFec,
}

impl QuicSession {
    fn new(init: QuicSessionInit) -> Self {
        let QuicSessionInit {
            id,
            incoming,
            metrics,
            shutdown,
            media_ring,
            media_signal,
            keyframe_admission_completion_rx,
            keyframe_assembly,
            keyframe_writes,
            receive_epoch,
            rtcp_epoch,
            keyframe_read_outcome_tx,
            keyframe_read_outcome_rx,
            connection_stats,
            reliable_keyframe_capacity,
            fatal_keyframe_overload,
        } = init;
        let IncomingSession {
            connection,
            control_send,
            control_recv,
            control_receive_buffer,
            media_capabilities,
            graph,
            connect_claim,
            capacity_permit,
        } = incoming;
        let media_window = connection.media_window();
        Self {
            media_window,
            media_window_seen: MediaWindowSignals::default(),
            id,
            connection,
            graph,
            metrics,
            shutdown,
            media_ring,
            media_signal,
            keyframe_admission_completion_rx,
            audio_batch: Default::default(),
            media_due_at: None,
            downlink_probes: Vec::new(),
            probe_due_at: None,
            keyframe_admission_completion_scratch: Vec::with_capacity(
                super::KEYFRAME_ADMISSION_COMPLETIONS_DRAIN_MAX,
            ),
            datagram_buffers: RefCell::new(DatagramBufferPool::new()),
            egress_pacer: Arc::new(std::sync::Mutex::new(EgressPacer::default())),
            keyframe_assembly,
            keyframe_read_permits: Arc::new(Semaphore::new(KEYFRAME_STREAM_READS_MAX)),
            keyframe_write_permits: Arc::new(Semaphore::new(KEYFRAME_STREAM_WRITES_MAX)),
            keyframe_writes,
            receive_epoch,
            rtcp_epoch,
            keyframe_read_outcome_tx,
            keyframe_read_outcome_rx,
            keyframe_packet_scratch: Vec::with_capacity(VOICE_KEYFRAME_STREAM_PACKETS_MAX),
            keyframe_parsed_scratch: Vec::with_capacity(VOICE_KEYFRAME_STREAM_PACKETS_MAX),
            untrusted_ingress_budget: UntrustedIngressBudget::new(crate::clock::now()),
            keyframe_request_budget: KeyframeRequestBudget::new(crate::clock::now()),
            reliable_keyframe_capacity,
            fatal_keyframe_overload,
            rtcp_feedback_scratch: RtcpFeedbackScratch::default(),
            connection_stats,
            pending_mic: None,
            last_mic_wait: None,
            rejecting_untrusted_ingress: false,
            datagram_heard: false,
            bound: None,
            connect_claim: Some(connect_claim),
            media_capabilities,
            control_send: Some(control_send),
            control_recv: Some(control_recv),
            control_receive_buffer: Some(control_receive_buffer),
            fanout_tasks: std::array::from_fn(|index| {
                assert!(index < QUIC_FANOUT_SOURCES_MAX);
                None
            }),
            fanout_lanes: std::array::from_fn(|index| {
                assert!(index < QUIC_FANOUT_SOURCES_MAX);
                Arc::new(ForwardFanoutLane::new())
            }),
            fanout_buffers: ForwardFanoutBufferPool::new(),
            child_tasks: TaskOwner::bounded(KEYFRAME_STREAM_READS_MAX + 1),
            capacity_permit: Some(capacity_permit),
            fec: NodeFec::new(crate::clock::now()),
        }
    }
}

impl Drop for QuicSession {
    fn drop(&mut self) {
        for task in self.fanout_tasks.iter().flatten() {
            task.abort();
        }
        lock_keyframe_writes(&self.keyframe_writes).abort_all();
        let capacity_permit = self
            .capacity_permit
            .take()
            .expect("QUIC session retains its established-session permit until drop");
        drop(capacity_permit);
    }
}

impl QuicSession {
    pub(super) fn downlink_probes_negotiated(&self) -> bool {
        downlink_probes_negotiated(self.media_capabilities)
    }

    pub(super) fn reliable_keyframe_stream_negotiated(&self) -> bool {
        reliable_keyframe_stream_negotiated(self.media_capabilities)
    }

    pub(super) fn forward_fanout_lane_admission(
        &mut self,
        source: TrackSource,
        items: usize,
    ) -> ForwardFanoutLaneAdmission {
        let source_index = fanout_source_index(source);
        if self.fanout_tasks[source_index]
            .as_ref()
            .is_some_and(tokio::task::JoinHandle::is_finished)
        {
            let task = self.fanout_tasks[source_index]
                .take()
                .expect("finished forward fanout task stays owned until reaped");
            match task
                .now_or_never()
                .expect("finished forward fanout task resolves without waiting")
            {
                Ok(()) => {}
                Err(error) => panic!("forward fanout task failed: {error}"),
            }
        }
        self.fanout_lanes[source_index].admission(items)
    }

    fn observe_round_trip_time(&self, rtt: std::time::Duration) {
        let Some(bound) = self.bound.as_ref() else {
            return;
        };
        self.graph
            .lock()
            .observe_session_rtt(&bound.channel, &bound.key, rtt);
    }

    pub(super) fn forward_fanout_lane(
        &self,
        source: TrackSource,
    ) -> Arc<ForwardFanoutLane<ForwardFanoutStart>> {
        Arc::clone(&self.fanout_lanes[fanout_source_index(source)])
    }

    pub(super) fn take_fanout_buffers(&mut self) -> ForwardFanoutBufferLease {
        self.fanout_buffers.take()
    }

    pub(super) async fn spawn_forward_fanout_lane(
        &mut self,
        source: TrackSource,
        stream: ForwardFanoutStream,
        continuation: Option<ForwardFanoutContinuation>,
    ) {
        let source_index = fanout_source_index(source);
        if let Some(previous) = self.fanout_tasks[source_index].take() {
            match previous.await {
                Ok(()) => {}
                Err(error) => panic!("forward fanout task failed: {error}"),
            }
        }
        let lane = Arc::clone(&self.fanout_lanes[source_index]);
        lane.claim();
        let task = tokio::spawn(run_forward_fanout_lane(stream, continuation, lane));
        assert!(self.fanout_tasks[source_index].replace(task).is_none());
    }

    pub(super) async fn dispatch_forward_fanout_page(&mut self, fanout: DispatchedForwardFanout) {
        let DispatchedForwardFanout {
            channel,
            source,
            page,
            buffers,
        } = fanout;
        let mut stream = ForwardFanoutStream {
            graph: Arc::clone(&self.graph),
            channel,
            buffers,
        };
        let Some(continuation) = deliver_forward_fanout_page(&mut stream, page).await else {
            return;
        };
        self.spawn_forward_fanout_lane(source, stream, Some(continuation))
            .await;
    }

    pub(super) async fn queue_forward_fanout_start(
        &mut self,
        channel: Arc<str>,
        source: TrackSource,
        start: ForwardFanoutStart,
    ) -> ForwardFanoutLaneQueue {
        let lane = self.forward_fanout_lane(source);
        let mut pending = Some(start);
        let queued = lane.try_queue(1, || pending.take());
        match queued {
            ForwardFanoutLaneQueue::Queued => {}
            ForwardFanoutLaneQueue::Idle => {
                let start = pending
                    .take()
                    .expect("idle fanout lane leaves the start with its producer");
                let mut buffers = self.take_fanout_buffers();
                let page = {
                    let (mut graph, now) = self.graph.lock_now();
                    graph.start_prepared_forward_payload_fanout(start, buffers.graph_scratch(), now)
                };
                self.dispatch_forward_fanout_page(DispatchedForwardFanout {
                    channel,
                    source,
                    page,
                    buffers,
                })
                .await;
            }
            ForwardFanoutLaneQueue::Full | ForwardFanoutLaneQueue::Allocation => {
                let mut start = pending
                    .take()
                    .expect("unqueued fanout start stays with its producer");
                self.graph.lock().reject_prepared_forward_payload_fanout(
                    &mut start,
                    IngressDropReason::FanoutOverload,
                );
            }
        }
        queued
    }

    pub(super) async fn run(&mut self, handle: QuicHandle) -> Result<(), MediaTransportError> {
        let control_stream = self
            .control_recv
            .take()
            .expect("incoming session has its control recv stream");
        let control_receive_buffer = self
            .control_receive_buffer
            .take()
            .expect("incoming session has its control receive buffer");
        self.bind(&handle).await?;
        let mut control_msg_rx = self.start_control_reader(control_stream, control_receive_buffer);
        let mut stats_timer = tokio::time::interval(QUIC_CONNECTION_STATS_INTERVAL);
        stats_timer.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
        loop {
            tokio::select! {
                _ = stats_timer.tick() => {
                    self.expire_keyframe_assembly(crate::clock::now());
                    let stats = self.connection.stats();
                    let rtt = stats.path.rtt;
                    self.metrics.record_connection_stats(&mut self.connection_stats, stats);
                    self.observe_round_trip_time(rtt);
                }
                changed = self.shutdown.changed() => {
                    let moved = changed.is_ok()
                        && *self.shutdown.borrow_and_update() == super::SessionClose::AfterMove;
                    if moved {
                        let grace = std::time::Duration::from_millis(u64::from(VOICE_MOVE_OLD_PATH_LAG_MS));
                        if tokio::time::timeout(grace, self.connection.closed()).await.is_ok() {
                            return Ok(());
                        }
                    }
                    self.connection.close(MEDIA_SHUTDOWN_CLOSE_CODE, MEDIA_SHUTDOWN_REASON);
                    return Ok(());
                }
                signal = self.media_signal.recv() => {
                    match signal {
                        Some(()) => self.drain_media(),
                        None => return Ok(()),
                    }
                }
                completion = self.keyframe_admission_completion_rx.recv() => {
                    let first = completion.expect(
                        "keyframe admission completion channel remains open while its session handle is live",
                    );
                    self.handle_keyframe_admission_completion(
                        first,
                        super::KEYFRAME_ADMISSION_COMPLETIONS_DRAIN_MAX,
                    ).await;
                }
                _ = PendingMicStart::wait(&mut self.pending_mic), if self.pending_mic.is_some() => {
                    self.drain_mic_start().await;
                }
                _ = wait_for_media_due(self.media_due_at), if self.media_due_at.is_some() => {
                    self.drain_media();
                }
                _ = wait_for_media_due(self.probe_due_at), if self.probe_due_at.is_some() => {
                    self.drive_downlink_probes(crate::clock::now());
                }
                datagram = self.connection.read_datagram() => {
                    let datagram = datagram?;
                    self.handle_datagram(datagram).await;
                }
                uni = self.connection.accept_uni() => {
                    let recv = uni?;
                    if !self.handle_uni_stream(recv) {
                        return Ok(());
                    }
                }
                keyframe = self.keyframe_read_outcome_rx.recv() => {
                    if let Some(outcome) = keyframe {
                        match outcome {
                            KeyframeReadOutcome::Ready(read) => {
                                self.handle_keyframe_stream(read.into_data()).await;
                            }
                            KeyframeReadOutcome::Malformed(buffer) => {
                                self.handle_malformed_keyframe_read(buffer).await;
                            }
                        }
                    }
                }
                message = control_msg_rx.recv() => {
                    if !self.handle_control_message(message).await {
                        return Ok(());
                    }
                }
            }
        }
    }

    fn start_control_reader(
        &mut self,
        mut control_stream: MediaRecvStream,
        mut receive_buffer: BytesMut,
    ) -> Receiver<ControlReadOutcome> {
        assert!(receive_buffer.len() <= CONTROL_FRAME_LEN_MAX);
        let (control_msg_tx, control_msg_rx) =
            mpsc_channel::<ControlReadOutcome>(QUIC_CONTROL_DEPTH_MAX);
        self.child_tasks.spawn(async move {
            loop {
                let outcome = read_control_message(&mut control_stream, &mut receive_buffer).await;
                let terminal = match &outcome {
                    ControlReadOutcome::Message(_) => false,
                    ControlReadOutcome::Closed
                    | ControlReadOutcome::TimedOut
                    | ControlReadOutcome::TransportFailure
                    | ControlReadOutcome::MalformedProtocol => true,
                };
                if control_msg_tx.send(outcome).await.is_err() {
                    return;
                }
                if terminal {
                    return;
                }
            }
        });
        control_msg_rx
    }

    fn handle_uni_stream(&mut self, recv: MediaRecvStream) -> bool {
        if !self.reliable_keyframe_stream_negotiated() {
            self.connection.close(
                MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
                b"unnegotiated keyframe stream",
            );
            return false;
        }
        self.start_keyframe_read(recv)
    }

    async fn handle_control_message(&mut self, message: Option<ControlReadOutcome>) -> bool {
        match message {
            Some(ControlReadOutcome::Message(ControlMessage::RequestKeyframe { ssrc })) => {
                if !self.reliable_keyframe_stream_negotiated() {
                    self.connection.close(
                        MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
                        b"unnegotiated keyframe request",
                    );
                    return false;
                }
                self.handle_request_keyframe(ssrc).await
            }
            Some(ControlReadOutcome::Message(_)) => {
                self.connection.close(
                    MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
                    b"unexpected control message",
                );
                false
            }
            Some(ControlReadOutcome::Closed) => {
                self.connection.close(
                    MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
                    b"control stream closed",
                );
                false
            }
            Some(ControlReadOutcome::TimedOut) => {
                self.connection.close(
                    MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
                    b"control stream timed out",
                );
                false
            }
            Some(ControlReadOutcome::TransportFailure) => {
                self.connection.close(
                    MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
                    b"control transport failed",
                );
                false
            }
            Some(ControlReadOutcome::MalformedProtocol) => {
                self.connection.close(
                    MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
                    b"malformed control message",
                );
                false
            }
            None => panic!("control reader ended without a terminal outcome"),
        }
    }

    pub(super) async fn bind(&mut self, handle: &QuicHandle) -> Result<(), MediaTransportError> {
        let connect_claim = self
            .connect_claim
            .take()
            .expect("QUIC session connect claim is consumed exactly once");
        let bound = connect_claim.attach(handle.clone());
        let Some((channel, key, barrier)) = bound else {
            self.connection.close(
                MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
                b"unknown connect token",
            );
            return Err(MediaTransportError::Closed);
        };
        if let Some(barrier) = barrier {
            barrier.wait().await;
        }
        let mesh = self.graph.lock().channel_mesh(&channel);
        self.bound = Some(BoundSession {
            channel: Arc::clone(&channel),
            key,
            mesh,
        });
        let send = self
            .control_send
            .as_mut()
            .expect("bound QUIC session retains its control send stream");
        let mut framed = BytesMut::new();
        encode_control_framed(
            &mut framed,
            &ControlMessage::ServerSetup {
                capabilities: self.media_capabilities,
            },
        );
        send.write_all(&framed).await?;
        Ok(())
    }

    pub(super) async fn teardown_in_graph(&mut self) {
        let Some(bound) = self.bound.as_ref() else {
            return;
        };
        let mut guard = self.graph.lock();
        guard.remove_quic_session_if_current(&bound.channel, &bound.key, self.id);
    }

    pub(super) async fn shutdown_tasks(&mut self) {
        self.child_tasks.shutdown().await;
        let mut handles = Vec::with_capacity(QUIC_FANOUT_SOURCES_MAX + KEYFRAME_STREAM_WRITES_MAX);
        for task in &mut self.fanout_tasks {
            if let Some(task) = task.take() {
                handles.push(task);
            }
        }
        lock_keyframe_writes(&self.keyframe_writes).abort_and_drain_into(&mut handles);
        abort_and_drain_handles(&mut handles).await;
        self.drain_keyframe_admission_completions().await;
    }
}
