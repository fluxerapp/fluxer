// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::RefCell;
use std::sync::Arc;
use std::time::{Duration, Instant};

use bytes::{BufMut, Bytes, BytesMut};
use fluxer_voice_protocol::media_contract::{
    DATAGRAM_MEDIA, DATAGRAM_RTCP, DATAGRAM_RTX, KEYFRAME_STREAM_LEN_MAX,
    KEYFRAME_STREAM_PACKET_LEN_MAX, MEDIA_DATAGRAM_KIND_LEN, MEDIA_DATAGRAM_LEN_MAX,
    RTP_AUDIO_RED_PAYLOAD_TYPE, RTP_PROBE_PAYLOAD_TYPE, RTP_TRANSPORT_CC_EXTENSION_ID,
    VOICE_KEYFRAME_STREAM_PACKETS_MAX,
};
use fluxer_voice_protocol::quic::framing::{
    CONTROL_FRAME_LEN_MAX, ControlMessage, FramingError, MediaDatagram, decode_media_datagram,
    encode_control_framed, parse_keyframe_stream_into, try_decode_control_framed,
};
use fluxer_voice_protocol::rtp::packet::{
    RtpCsrcs, RtpHeaderView, RtpOneByteHeaderExtension, rtp_media_payload_len,
};
use fluxer_voice_protocol::rtp::red::audio_red_primary_offset;
use fluxer_voice_protocol::rtp::rtcp::RTCP_PACKET_LEN_MIN;
use fluxer_voice_protocol::rtp::rtcp_feedback::RtcpFeedbackScratch;
use fluxer_voice_protocol::rtp::rtp_header_extension::transport_cc_sequence;
use fluxer_voice_protocol::rtp::rtp_header_parse::parse_header_view;
use fluxer_voice_protocol::signalling::VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM;
use tokio::sync::mpsc::{Receiver, Sender, channel as mpsc_channel};
use tokio::sync::{Semaphore, watch};
use zeroize::Zeroizing;

use crate::sfu::control::established_session_capacity::EstablishedSessionPermit;
use crate::sfu::forward::egress::{EgressPacket, EgressPayload};
use crate::sfu::forward::graph_rtcp_relay::PublisherSenderReportObservation;
use crate::sfu::forward::rtp_header::{
    EgressRtpIdentity, RTP_HEADER_LEN_MAX, build_egress_rtp_header,
};
use crate::sfu::forward::{
    ChannelGraph, ClaimedConnectToken, DeferredEgress, DeferredEgressCompletion,
    DownlinkTransportCcSender, FORWARD_FANOUT_PAGE_MAX, ForwardFanoutContinuation,
    ForwardFanoutPage, ForwardFanoutScratch, ForwardFanoutStart, ForwardPayloadRequest, IngestMeta,
    IngressCharge, KeyframeRelayDecision, KeyframeStreamFrame, SharedChannelGraph,
};
use crate::sfu::media_transport::{
    MediaConnection, MediaRecvStream, MediaSendStream, MediaTransportError,
};
use crate::sfu::media_write_epoch::{
    MediaWriteBarrier, PublisherSinkEpoch, SinkMediaEpoch, SinkMediaEpochSource,
};
use crate::sfu::metrics::{QuicConnectionStatsTracker, QuicMetrics};
use crate::sfu::rtcp::RtcpRelayRef;
use crate::sfu::session::{SessionKey, TrackSource};
use crate::sfu::session_table::SessionHandle;
use crate::sfu::task_ownership::{TaskOwner, abort_and_drain_handles};

pub const QUIC_EGRESS_QUEUE_DEPTH_MAX: usize = 1024;

const QUIC_EGRESS_REALTIME_DEPTH_MAX: usize = 256;

const QUIC_EGRESS_RECOVERY_DEPTH_MAX: usize = 512;

const QUIC_EGRESS_MEDIA_DEPTH_MAX: usize = 256;

const QUIC_EGRESS_DRAIN_PACKETS_MAX: usize = 64;

const QUIC_EGRESS_DRAIN_BYTES_MAX: usize = MEDIA_DATAGRAM_LEN_MAX * QUIC_EGRESS_DRAIN_PACKETS_MAX;

const QUIC_EGRESS_REALTIME_MAX_AGE: Duration = Duration::from_millis(200);

const QUIC_EGRESS_RECOVERY_MAX_AGE: Duration = Duration::from_secs(1);

const QUIC_EGRESS_MEDIA_MAX_AGE: Duration = Duration::from_millis(250);

pub const QUIC_CONTROL_DEPTH_MAX: usize = 256;

pub const QUIC_EGRESS_SIGNAL_DEPTH: usize = 1;

const KEYFRAME_EGRESS_BYTES_MAX: usize =
    KEYFRAME_STREAM_PACKET_LEN_MAX * VOICE_KEYFRAME_STREAM_PACKETS_MAX;

const KEYFRAME_EGRESS_TOTAL_BYTES_MAX: usize = KEYFRAME_EGRESS_BYTES_MAX * 4;

const KEYFRAME_EGRESS_STREAMS_MAX: usize = 64;

const KEYFRAME_EGRESS_ASSEMBLY_MAX_AGE: Duration = Duration::from_secs(2);

const KEYFRAME_STREAM_READS_MAX: usize = 4;

const KEYFRAME_STREAM_WRITES_MAX: usize = 4;

const QUIC_EGRESS_DRAIN_IN_FLIGHT_MAX: usize = 1;

const QUIC_SINK_GENERATIONS_MAX: usize = QUIC_EGRESS_QUEUE_DEPTH_MAX
    + KEYFRAME_EGRESS_STREAMS_MAX
    + KEYFRAME_STREAM_WRITES_MAX
    + QUIC_EGRESS_DRAIN_IN_FLIGHT_MAX;

const KEYFRAME_ADMISSION_SETTLEMENTS_MAX: usize = QUIC_SINK_GENERATIONS_MAX;

const KEYFRAME_ADMISSION_COMPLETIONS_DRAIN_MAX: usize = QUIC_EGRESS_DRAIN_PACKETS_MAX;

const KEYFRAME_STREAM_WRITE_CHUNK_MAX: usize = 4096;

const KEYFRAME_STREAM_WRITE_CHUNK_MIN: usize = MEDIA_DATAGRAM_LEN_MAX;

const KEYFRAME_STREAM_WRITE_CHUNKS_MAX: usize =
    KEYFRAME_STREAM_LEN_MAX.div_ceil(KEYFRAME_STREAM_WRITE_CHUNK_MIN);

const KEYFRAME_STREAM_READ_TIMEOUT: Duration = Duration::from_secs(5);

const KEYFRAME_STREAM_WRITE_TIMEOUT: Duration = Duration::from_secs(5);

const KEYFRAME_STREAM_PRIORITY: i32 = 10;

const UNTRUSTED_INGRESS_WINDOW: Duration = Duration::from_secs(1);

const UNTRUSTED_INGRESS_ITEMS_PER_WINDOW_MAX: u32 = 256;

const UNTRUSTED_INGRESS_BYTES_PER_WINDOW_MAX: usize = 512 * 1024;

const KEYFRAME_REQUEST_WINDOW: Duration = Duration::from_secs(1);

const KEYFRAME_REQUESTS_PER_WINDOW_MAX: u32 = 60;

const QUIC_CONNECTION_STATS_INTERVAL: Duration = Duration::from_secs(1);

const QUIC_FANOUT_SOURCES_MAX: usize = 5;

const RTCP_DATAGRAM_PAYLOAD_LEN_MAX: usize = MEDIA_DATAGRAM_LEN_MAX - MEDIA_DATAGRAM_KIND_LEN;

const _: () = assert!(
    QUIC_EGRESS_REALTIME_DEPTH_MAX + QUIC_EGRESS_RECOVERY_DEPTH_MAX + QUIC_EGRESS_MEDIA_DEPTH_MAX
        == QUIC_EGRESS_QUEUE_DEPTH_MAX
);

const _: () = assert!(
    QUIC_EGRESS_MEDIA_MAX_AGE.as_nanos()
        == transport_quic_pacing_budget::PACING_DEBT_MAX_NANOS as u128
);
const _: () = assert!(
    (KEYFRAME_STREAM_WRITES_MAX * KEYFRAME_STREAM_LEN_MAX) as u64
        <= transport_quic_pacing_budget::KEYFRAME_QUEUE_BYTES_MAX
);
const _: () = assert!(KEYFRAME_STREAM_PRIORITY > 0);
const _: () = assert!(KEYFRAME_EGRESS_BYTES_MAX < KEYFRAME_STREAM_LEN_MAX);
const _: () = assert!(KEYFRAME_EGRESS_TOTAL_BYTES_MAX >= KEYFRAME_EGRESS_BYTES_MAX);
const _: () =
    assert!(KEYFRAME_EGRESS_ASSEMBLY_MAX_AGE.as_secs() > QUIC_EGRESS_RECOVERY_MAX_AGE.as_secs());
const _: () = assert!(QUIC_EGRESS_DRAIN_PACKETS_MAX > 0);
const _: () = assert!(QUIC_EGRESS_DRAIN_BYTES_MAX >= MEDIA_DATAGRAM_LEN_MAX);
const _: () = assert!(KEYFRAME_STREAM_WRITE_CHUNK_MAX >= KEYFRAME_STREAM_WRITE_CHUNK_MIN);
const _: () = assert!(KEYFRAME_STREAM_WRITE_CHUNK_MIN > 0);
const _: () = assert!(KEYFRAME_STREAM_WRITE_CHUNKS_MAX > 0);
const _: () = assert!(QUIC_SINK_GENERATIONS_MAX > QUIC_EGRESS_QUEUE_DEPTH_MAX);
const _: () = assert!(KEYFRAME_ADMISSION_SETTLEMENTS_MAX >= QUIC_SINK_GENERATIONS_MAX);
const _: () = assert!(KEYFRAME_ADMISSION_COMPLETIONS_DRAIN_MAX > 0);
const _: () =
    assert!(KEYFRAME_ADMISSION_COMPLETIONS_DRAIN_MAX <= KEYFRAME_ADMISSION_SETTLEMENTS_MAX);

static QUIC_SESSION_SEQUENCE: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);

fn next_quic_session_id() -> u64 {
    let id = QUIC_SESSION_SEQUENCE
        .try_update(
            std::sync::atomic::Ordering::Relaxed,
            std::sync::atomic::Ordering::Relaxed,
            |value| value.checked_add(1),
        )
        .expect("QUIC session identifier exhausted");
    assert!(id != 0);
    id
}

pub(crate) struct QuicEgress {
    pub(crate) publisher: SessionKey,
    pub(crate) publisher_epoch: PublisherSinkEpoch,
    pub(crate) sink_media_epoch: SinkMediaEpoch,
    pub(crate) source: TrackSource,
    pub(crate) egress_ssrc: u32,
    pub(crate) rtx_ssrc: u32,
    pub(crate) payload_type: u8,
    pub(crate) sequence: u16,
    pub(crate) timestamp: u32,
    pub(crate) marker: bool,
    pub(crate) csrcs: RtpCsrcs,
    pub(crate) keyframe: bool,
    pub(crate) keyframe_start: bool,
    pub(crate) recovery_only: bool,
    pub(crate) pacing_bps: u32,
    pub(crate) window_bps: u32,
    pub(crate) keyframe_bps: u32,
    pub(crate) header_extension: Option<RtpOneByteHeaderExtension>,
    pub(crate) transport_cc: Option<DownlinkTransportCcSender>,
    pub(crate) payload: EgressPayload,
    keyframe_admission: Option<KeyframeAdmissionSettlement>,
}

impl QuicEgress {
    fn payload_len(&self) -> usize {
        self.payload.len()
    }

    fn pacing_rates(&self) -> transport_quic_pacing::PacingRates {
        transport_quic_pacing::PacingRates {
            pacing_bps: self.pacing_bps,
            keyframe_bps: self.keyframe_bps,
        }
    }

    fn paced_wire_len(&self) -> usize {
        self.payload_len()
            .checked_add(RTP_HEADER_LEN_MAX)
            .and_then(|wire_len| wire_len.checked_add(1))
            .expect("bounded QUIC egress wire length fits usize")
            .min(MEDIA_DATAGRAM_LEN_MAX)
    }

    fn record_downlink_loss(&self, now: Instant) {
        if let Some(transport_cc) = self.transport_cc.as_ref() {
            transport_cc.record_dropped(now, self.paced_wire_len());
        }
    }
}

#[path = "transport_quic_datagram_pool.rs"]
mod transport_quic_datagram_pool;
#[path = "transport_quic_egress.rs"]
mod transport_quic_egress;
#[path = "transport_quic_egress_admission.rs"]
mod transport_quic_egress_admission;
#[path = "transport_quic_egress_drain.rs"]
mod transport_quic_egress_drain;
#[path = "transport_quic_egress_fencing.rs"]
mod transport_quic_egress_fencing;
#[path = "transport_quic_egress_generation.rs"]
mod transport_quic_egress_generation;
#[path = "transport_quic_egress_shutdown.rs"]
mod transport_quic_egress_shutdown;
#[path = "transport_quic_fanout.rs"]
mod transport_quic_fanout;
#[path = "transport_quic_fec.rs"]
mod transport_quic_fec;
#[path = "transport_quic_framing.rs"]
mod transport_quic_framing;
#[path = "transport_quic_ingress.rs"]
mod transport_quic_ingress;
#[path = "transport_quic_keyframe.rs"]
mod transport_quic_keyframe;
#[path = "transport_quic_keyframe_admission.rs"]
mod transport_quic_keyframe_admission;
#[path = "transport_quic_keyframe_assembly.rs"]
mod transport_quic_keyframe_assembly;
#[path = "transport_quic_keyframe_capacity.rs"]
mod transport_quic_keyframe_capacity;
#[path = "transport_quic_keyframe_tasks.rs"]
mod transport_quic_keyframe_tasks;
#[path = "transport_quic_keyframe_write.rs"]
mod transport_quic_keyframe_write;
#[path = "transport_quic_link.rs"]
mod transport_quic_link;
#[path = "transport_quic_pacing.rs"]
mod transport_quic_pacing;
#[path = "transport_quic_pacing_budget.rs"]
mod transport_quic_pacing_budget;
#[path = "transport_quic_session.rs"]
mod transport_quic_session;

use transport_quic_egress::{EgressItem, SinkRtcpEgress};
use transport_quic_egress_admission::{QuicEgressPushOutcome, QuicEgressSink};
use transport_quic_keyframe_admission::{KeyframeAdmissionPermit, KeyframeAdmissionSettlement};
use transport_quic_keyframe_assembly::KeyframeGroupRejection;
pub(crate) use transport_quic_keyframe_capacity::ReliableKeyframeCapacity;
use transport_quic_session::SpawnedQuicSession;

pub(crate) use transport_quic_framing::{ControlReadOutcome, read_control_message};
pub(crate) use transport_quic_link::{LinkFeedback, LinkFeedbackDrain, LinkIngress};

#[derive(Clone, Copy, PartialEq, Eq)]
enum SessionClose {
    Immediate,
    AfterMove,
}

#[derive(Clone)]
pub struct QuicHandle {
    id: u64,
    keyframe_stream: bool,
    downlink_probes: bool,
    shutdown: watch::Sender<SessionClose>,
    close: SessionClose,
    media: QuicEgressSink,
}

impl QuicHandle {
    pub fn id(&self) -> u64 {
        self.id
    }

    pub fn keyframe_stream_negotiated(&self) -> bool {
        self.keyframe_stream
    }

    pub fn downlink_probes_negotiated(&self) -> bool {
        self.downlink_probes
    }

    pub(crate) fn deliver_egress(&self, egress: QuicEgress) -> QuicEgressPushOutcome {
        assert_eq!(egress.keyframe, egress.transport_cc.is_none());
        if egress.keyframe_admission.is_some() {
            assert!(egress.keyframe);
            assert!(egress.marker);
        }
        let item = if egress.keyframe {
            EgressItem::Keyframe(egress)
        } else {
            EgressItem::Media(egress)
        };
        self.media.push(item)
    }

    fn try_reserve_keyframe_admission(&self) -> Option<KeyframeAdmissionPermit> {
        self.media.try_reserve_keyframe_admission()
    }

    pub fn deliver_rtcp(&self, datagram: Bytes) {
        assert!(!datagram.is_empty());
        let _ = self.media.push(EgressItem::Rtcp(datagram));
    }

    pub fn deliver_sink_rtcp(
        &self,
        publisher: SessionKey,
        publisher_epoch: PublisherSinkEpoch,
        source: TrackSource,
        datagram: Bytes,
    ) {
        assert!(!datagram.is_empty());
        let _ = self.media.push(EgressItem::SinkRtcp(SinkRtcpEgress {
            publisher,
            publisher_epoch,
            source,
            datagram,
        }));
    }

    pub fn media_queue_depth(&self) -> usize {
        self.media.depth()
    }

    pub(crate) fn reject_deferred_egress(&self, packet: &EgressPacket) {
        let keyframe = packet.keyframe.then(|| KeyframeGroupRejection {
            publisher: packet.publisher.clone(),
            source: packet.source,
            ssrc: packet.egress_ssrc,
            group_id: packet.timestamp,
        });
        self.media
            .reject_deferred_egress(keyframe, packet.payload.len());
    }

    pub fn release_sink(&self, publisher: SessionKey, source: TrackSource) {
        self.media.release_sink(&publisher, source);
    }

    pub(crate) fn revoke_rtcp_egress(&self) -> Option<MediaWriteBarrier> {
        self.media.revoke_rtcp()
    }

    pub(crate) fn set_receive_enabled(&self, enabled: bool) -> Option<MediaWriteBarrier> {
        if enabled {
            self.media.enable_receive();
            None
        } else {
            self.media.revoke_receive()
        }
    }

    pub(crate) fn drain_after_move(&mut self) {
        self.close = SessionClose::AfterMove;
    }

    pub(crate) fn shutdown(&self) -> Option<MediaWriteBarrier> {
        let barrier = self.media.close();
        self.shutdown.send_replace(self.close);
        barrier
    }
}

impl std::fmt::Debug for QuicHandle {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("QuicHandle").field("id", &self.id).finish()
    }
}

pub struct PendingIncomingSession {
    pub connection: MediaConnection,
    pub control_send: MediaSendStream,
    pub control_recv: MediaRecvStream,
    pub control_receive_buffer: BytesMut,
    pub connect_token: Zeroizing<Vec<u8>>,
    pub media_capabilities: u64,
}

impl PendingIncomingSession {
    pub(crate) fn admit(
        mut self,
        capacity_permit: EstablishedSessionPermit,
        connect_claim: ClaimedConnectToken,
    ) -> IncomingSession {
        self.clear_connect_token();
        IncomingSession {
            connection: self.connection,
            control_send: self.control_send,
            control_recv: self.control_recv,
            control_receive_buffer: self.control_receive_buffer,
            media_capabilities: self.media_capabilities,
            graph: connect_claim.graph(),
            connect_claim,
            capacity_permit,
        }
    }

    pub(crate) fn clear_connect_token(&mut self) {
        self.connect_token.fill(0);
        self.connect_token.clear();
    }
}

pub struct IncomingSession {
    pub connection: MediaConnection,
    pub control_send: MediaSendStream,
    pub control_recv: MediaRecvStream,
    pub control_receive_buffer: BytesMut,
    pub media_capabilities: u64,
    graph: SharedChannelGraph,
    connect_claim: ClaimedConnectToken,
    capacity_permit: EstablishedSessionPermit,
}

pub(crate) fn spawn_quic_session(
    tasks: &mut TaskOwner,
    incoming: IncomingSession,
    metrics: Arc<QuicMetrics>,
    reliable_keyframe_capacity: Arc<ReliableKeyframeCapacity>,
) -> QuicHandle {
    let SpawnedQuicSession {
        handle,
        session,
        session_id,
    } = SpawnedQuicSession::new(incoming, metrics, reliable_keyframe_capacity);
    let handle_for_actor = handle.clone();
    tasks.spawn(async move {
        let mut session = session;
        if let Err(err) = session.run(handle_for_actor).await {
            tracing::debug!(?err, quic_session_id = session_id, "quic session stopped");
        }
        session
            .metrics
            .record_connection_stats(&mut session.connection_stats, session.connection.stats());
        session
            .metrics
            .release_connection_stats(&mut session.connection_stats);
        session.shutdown_tasks().await;
        session.teardown_in_graph().await;
    });
    handle
}
