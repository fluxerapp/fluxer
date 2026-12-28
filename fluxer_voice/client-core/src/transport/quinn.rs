// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::future::Future;
use std::net::{IpAddr, Ipv4Addr, Ipv6Addr, SocketAddr};
use std::pin::Pin;
use std::sync::{Arc, Mutex, PoisonError};
use std::task::{Context, Poll};
use std::time::{Duration, Instant};

use ::quinn::crypto::rustls::HandshakeData;
use ::quinn::{
    Connection, ConnectionError, Endpoint, EndpointConfig, RecvStream, SendDatagramError,
    SendStream, TokioRuntime, VarInt,
};
use bytes::Bytes;
#[cfg(feature = "direct")]
use bytes::BytesMut;
#[cfg(feature = "direct")]
use fluxer_voice_protocol::direct::{
    DirectControlMessage, DirectHello, encode_direct_control_framed,
    try_decode_direct_control_framed,
};
#[cfg(feature = "direct")]
use fluxer_voice_protocol::quic::endpoint::{
    ALPN_DIRECT, DIRECT_SERVER_NAME, SelfSignedCert, direct_client_config, direct_endpoint_config,
};
use fluxer_voice_protocol::quic::endpoint::{
    ALPN_NATIVE, EndpointError, QuicConnectionEnd, QuicTlsAuthentication,
    classify_quic_connection_end, client_config_pinned, client_config_web_pki,
};
#[cfg(feature = "direct")]
use fluxer_voice_protocol::quic::framing::negotiate_media_capabilities;
use fluxer_voice_protocol::quic::media_window::{
    MediaWindowLink, MediaWindowSignals, connection_lane_datagram_room, connection_media_window,
};
use fluxer_voice_protocol::quic::protocol::MEDIA_DATAGRAM_TRANSPORT_LEN_MIN;
#[cfg(feature = "direct")]
use fluxer_voice_protocol::signalling::VOICE_CERTIFICATE_SHA256_BYTES;
use tokio::task::JoinSet;
use zeroize::{Zeroize, Zeroizing};

#[cfg(feature = "direct")]
use super::ice_socket::{IceSocket, VIRTUAL_PEER};
use super::priority::{ClassTracker, ConnectionSocket, DatagramMedia, PacketClass, datagram_media};
use super::{
    EcnCounts, KEYFRAME_STREAMS_CONCURRENT_MAX, MediaTransport, PathInfo, SendError, TransportEnd,
    TransportKind,
};

pub const CONTROL_SEND_BUFFER_BYTES: usize = 64 * 1024;

pub const KEYFRAME_SEND_BUFFER_BYTES: usize = 256 * 1024;

pub const KEYFRAME_STREAMS_OUTGOING_MAX: usize = KEYFRAME_STREAMS_CONCURRENT_MAX;

pub const RECEIVE_CHUNK_BYTES: usize = 16 * 1024;

pub const RESOLVE_TIMEOUT: Duration = Duration::from_secs(3);

pub const HAPPY_EYEBALLS_DELAY: Duration = Duration::from_millis(250);

pub const RESOLVED_ADDRESSES_SCAN_MAX: usize = 32;

pub const DIAL_ADDRESSES_MAX: usize = 4;

const _: () = assert!(DIAL_ADDRESSES_MAX <= RESOLVED_ADDRESSES_SCAN_MAX);

pub const ANSWERED_REMOTES_MAX: usize = 16;

#[derive(Debug, Clone, PartialEq, Eq)]
struct AnsweredRemote {
    hostname: String,
    port: u16,
    remote: SocketAddr,
}

#[derive(Debug, Default)]
pub struct AnsweredRemotes {
    entries: VecDeque<AnsweredRemote>,
}

impl AnsweredRemotes {
    #[must_use]
    pub const fn new() -> Self {
        Self {
            entries: VecDeque::new(),
        }
    }

    #[must_use]
    pub fn get(&self, hostname: &str, port: u16) -> Option<SocketAddr> {
        self.entries
            .iter()
            .find(|entry| entry.port == port && entry.hostname == hostname)
            .map(|entry| entry.remote)
    }

    pub fn remember(&mut self, hostname: &str, port: u16, remote: SocketAddr) {
        self.entries
            .retain(|entry| !(entry.port == port && entry.hostname == hostname));
        self.entries.push_front(AnsweredRemote {
            hostname: hostname.to_owned(),
            port,
            remote,
        });
        self.entries.truncate(ANSWERED_REMOTES_MAX);
        assert!(self.entries.len() <= ANSWERED_REMOTES_MAX);
    }
}

static ANSWERED_REMOTES: Mutex<AnsweredRemotes> = Mutex::new(AnsweredRemotes::new());

fn answered_remote(hostname: &str, port: u16) -> Option<SocketAddr> {
    ANSWERED_REMOTES
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .get(hostname, port)
}

fn remember_answered_remote(hostname: &str, port: u16, remote: SocketAddr) {
    ANSWERED_REMOTES
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .remember(hostname, port, remote);
}

const STREAM_STOP_CODE: u32 = 0;

type OpenUni = Pin<Box<dyn Future<Output = Result<SendStream, ConnectionError>> + Send>>;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct QuinnTarget {
    pub hostname: String,
    pub port: u16,
    pub tls: QuicTlsAuthentication,
    pub packet_priority: bool,
}

impl QuinnTarget {
    #[must_use]
    pub fn same_node(&self, other: &Self) -> bool {
        self.port == other.port
            && dns_name(&self.hostname).eq_ignore_ascii_case(dns_name(&other.hostname))
    }
}

fn dns_name(hostname: &str) -> &str {
    hostname.strip_suffix('.').unwrap_or(hostname)
}

#[derive(Clone)]
pub struct Route {
    pub remote: SocketAddr,
    pub socket: Arc<dyn ::quinn::AsyncUdpSocket>,
    pub rng_seed: Option<[u8; 32]>,
}

impl std::fmt::Debug for Route {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("Route")
            .field("remote", &self.remote)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, thiserror::Error)]
#[non_exhaustive]
pub enum ConnectError {
    #[error("quic client config: {0}")]
    Config(#[from] EndpointError),
    #[error("dns lookup failed: {0}")]
    Dns(std::io::Error),
    #[error("dns lookup timed out")]
    DnsTimeout,
    #[error("dns lookup returned no address")]
    NoAddress,
    #[error("quic endpoint: {0}")]
    Endpoint(std::io::Error),
    #[error("quic connect: {0}")]
    Connect(#[from] ::quinn::ConnectError),
    #[error("quic handshake: {0}")]
    Handshake(#[from] ConnectionError),
    #[error("server did not negotiate the flx-voice-1 alpn")]
    Alpn,
    #[error("datagram capacity {capacity:?} is below the media minimum")]
    DatagramCapacity { capacity: Option<usize> },
    #[error("early client setup write failed")]
    EarlySetup,
    #[error("direct link hello failed")]
    DirectHello,
    #[error("direct link peer did not connect")]
    DirectIncoming,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StreamInput {
    Control(usize),
    Keyframe { id: u32, len: usize, fin: bool },
    Flushed,
    ControlEnded,
}

struct SendBuffer {
    bytes: Zeroizing<Vec<u8>>,
    written: usize,
    capacity: usize,
}

impl SendBuffer {
    fn new(capacity: usize) -> Self {
        Self {
            bytes: Zeroizing::new(Vec::with_capacity(capacity)),
            written: 0,
            capacity,
        }
    }

    fn pending(&self) -> &[u8] {
        &self.bytes[self.written..]
    }

    fn is_empty(&self) -> bool {
        self.pending().is_empty()
    }

    fn push(&mut self, bytes: &[u8]) -> Result<(), SendError> {
        let pending = self.pending().len();
        if pending > 0 && pending + bytes.len() > self.capacity {
            return Err(SendError::Full);
        }
        self.make_room(bytes.len());
        self.bytes.extend_from_slice(bytes);
        assert!(self.bytes.len() <= self.bytes.capacity());
        Ok(())
    }

    fn make_room(&mut self, extra: usize) {
        let len = self.bytes.len();
        if len + extra <= self.bytes.capacity() {
            return;
        }
        let pending = len - self.written;
        if pending + extra <= self.bytes.capacity() {
            self.bytes.copy_within(self.written.., 0);
            self.bytes[pending..].zeroize();
            self.bytes.truncate(pending);
        } else {
            let mut grown = Zeroizing::new(Vec::with_capacity(pending + extra));
            grown.extend_from_slice(self.pending());
            self.bytes = grown;
        }
        self.written = 0;
    }

    fn consume(&mut self, len: usize) {
        self.written += len;
        assert!(self.written <= self.bytes.len());
        if self.written == self.bytes.len() {
            self.bytes.zeroize();
            self.written = 0;
        }
    }

    fn poll_write(&mut self, stream: &mut SendStream, cx: &mut Context<'_>) -> Poll<WriteOutcome> {
        let mut progressed = false;
        while !self.is_empty() {
            match Pin::new(&mut *stream).poll_write(cx, self.pending()) {
                Poll::Ready(Ok(len)) => {
                    self.consume(len);
                    progressed = true;
                }
                Poll::Ready(Err(_)) => return Poll::Ready(WriteOutcome::Failed),
                Poll::Pending if progressed => return Poll::Ready(WriteOutcome::Progressed),
                Poll::Pending => return Poll::Pending,
            }
        }
        if progressed {
            Poll::Ready(WriteOutcome::Progressed)
        } else {
            Poll::Pending
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
enum WriteOutcome {
    Progressed,
    Failed,
}

enum OutgoingState {
    Opening(OpenUni),
    Open(SendStream),
}

struct OutgoingKeyframe {
    id: u32,
    priority: i32,
    state: OutgoingState,
    buffer: SendBuffer,
    fin: bool,
}

struct IncomingKeyframe {
    id: u32,
    stream: RecvStream,
}

pub struct QuinnTransport {
    endpoint: Endpoint,
    connection: Connection,
    marking: Option<Marking>,
    rebindable: bool,
    control_send: Option<SendStream>,
    control_buffer: SendBuffer,
    control_recv: Option<RecvStream>,
    outgoing: Vec<OutgoingKeyframe>,
    failed_outgoing: Vec<u32>,
    incoming: Vec<IncomingKeyframe>,
    next_incoming_id: u32,
    received: Box<[u8]>,
    received_len: usize,
    media_window: Option<Arc<MediaWindowLink>>,
    ecn_seen: MediaWindowSignals,
}

impl QuinnTransport {
    pub async fn connect(target: &QuinnTarget) -> Result<Self, ConnectError> {
        let config = client_config(&target.tls)?;
        let answered = answered_remote(&target.hostname, target.port);
        let remotes = resolve_remotes(&target.hostname, target.port, answered).await?;
        let dialled =
            dial_remotes(&remotes, &config, &target.hostname, target.packet_priority).await?;
        remember_answered_remote(
            &target.hostname,
            target.port,
            dialled.connection.remote_address(),
        );
        Ok(Self::dialled(dialled))
    }

    pub async fn connect_routed(target: &QuinnTarget, route: Route) -> Result<Self, ConnectError> {
        let config = client_config(&target.tls)?;
        let mut endpoint_config = EndpointConfig::default();
        endpoint_config.rng_seed(route.rng_seed);
        let endpoint = Endpoint::new_with_abstract_socket(
            endpoint_config,
            None,
            route.socket,
            Arc::new(TokioRuntime),
        )
        .map_err(ConnectError::Endpoint)?;
        match open(&endpoint, config, route.remote, &target.hostname).await {
            Ok((connection, control_send, control_recv)) => Ok(Self::dialled(Dialled {
                endpoint,
                connection,
                marked: None,
                rebindable: false,
                control_send,
                control_recv,
            })),
            Err(error) => {
                endpoint.close(VarInt::from_u32(0), b"");
                Err(error)
            }
        }
    }

    pub async fn connect_early_via(
        target: &QuinnTarget,
        route: Option<Route>,
        setup: &[u8],
    ) -> Result<Self, ConnectError> {
        let Some(route) = route else {
            return Self::connect_early(target, setup).await;
        };
        assert!(!setup.is_empty());
        let mut transport = Self::connect_routed(target, route).await?;
        transport
            .control_send
            .as_mut()
            .expect("a new transport owns its control stream")
            .write_all(setup)
            .await
            .map_err(|_| ConnectError::EarlySetup)?;
        Ok(transport)
    }

    fn dialled(dialled: Dialled) -> Self {
        let media_window = connection_media_window(&dialled.connection);
        Self {
            media_window,
            ecn_seen: MediaWindowSignals::default(),
            endpoint: dialled.endpoint,
            connection: dialled.connection,
            rebindable: dialled.rebindable,
            marking: dialled.marked.map(|socket| Marking {
                socket,
                tracker: ClassTracker::new(),
            }),
            control_send: Some(dialled.control_send),
            control_buffer: SendBuffer::new(CONTROL_SEND_BUFFER_BYTES),
            control_recv: Some(dialled.control_recv),
            outgoing: Vec::with_capacity(KEYFRAME_STREAMS_OUTGOING_MAX),
            failed_outgoing: Vec::with_capacity(KEYFRAME_STREAMS_OUTGOING_MAX),
            incoming: Vec::with_capacity(KEYFRAME_STREAMS_CONCURRENT_MAX),
            next_incoming_id: 0,
            received: vec![0; RECEIVE_CHUNK_BYTES].into_boxed_slice(),
            received_len: 0,
        }
    }

    pub async fn connect_early(target: &QuinnTarget, setup: &[u8]) -> Result<Self, ConnectError> {
        assert!(!setup.is_empty());
        let mut transport = Self::connect(target).await?;
        let send = transport
            .control_send
            .as_mut()
            .expect("a new transport owns its control stream");
        send.write_all(setup)
            .await
            .map_err(|_| ConnectError::EarlySetup)?;
        Ok(transport)
    }

    pub fn rebind_hosted(&mut self) -> std::io::Result<bool> {
        if !self.rebindable {
            return Ok(false);
        }
        let remote = self.connection.remote_address();
        let class = self.marking.as_ref().map(|_| PacketClass::Voice);
        let socket = Arc::new(ConnectionSocket::bind(
            unspecified_for(remote),
            remote,
            class,
        )?);
        self.endpoint
            .rebind_abstract(Arc::clone(&socket) as Arc<dyn ::quinn::AsyncUdpSocket>)?;
        if let Some(marking) = self.marking.as_mut() {
            marking.socket = socket;
            marking.tracker = ClassTracker::new();
        }
        Ok(true)
    }

    #[must_use]
    pub fn datagrams_received(&self) -> u64 {
        self.connection.stats().udp_rx.datagrams
    }

    #[must_use]
    pub fn dscp(&self) -> Option<u8> {
        self.marking.as_ref().map(|marking| marking.socket.dscp())
    }

    fn note_media(&mut self, media: DatagramMedia, len: usize) {
        let Some(marking) = self.marking.as_mut() else {
            return;
        };
        if let Some(class) = marking.tracker.on_media(media, len, Instant::now()) {
            marking.socket.mark(class);
        }
    }

    #[must_use]
    pub fn path_info(&self) -> PathInfo {
        PathInfo {
            max_datagram_size: self.connection.max_datagram_size(),
            kind: TransportKind::NativeQuic,
        }
    }

    #[must_use]
    pub fn connection(&self) -> &Connection {
        &self.connection
    }

    #[must_use]
    pub fn end(&self) -> Option<TransportEnd> {
        self.connection.close_reason().map(transport_end)
    }

    pub fn accept_keyframe_stream(&mut self, mut stream: RecvStream) {
        if self.incoming.len() >= KEYFRAME_STREAMS_CONCURRENT_MAX {
            let _ = stream.stop(VarInt::from_u32(STREAM_STOP_CODE));
            return;
        }
        let id = self.next_incoming_id;
        self.next_incoming_id = self.next_incoming_id.wrapping_add(1);
        self.incoming.push(IncomingKeyframe { id, stream });
        assert!(self.incoming.len() <= KEYFRAME_STREAMS_CONCURRENT_MAX);
    }

    #[must_use]
    pub fn received(&self) -> &[u8] {
        &self.received[..self.received_len]
    }

    pub fn poll_streams(&mut self, cx: &mut Context<'_>) -> Poll<StreamInput> {
        if let Poll::Ready(input) = self.poll_flush(cx) {
            return Poll::Ready(input);
        }
        if let Poll::Ready(input) = self.poll_control_read(cx) {
            return Poll::Ready(input);
        }
        self.poll_keyframe_reads(cx)
    }

    pub async fn shut_down(self, code: u32, reason: &[u8], drain: std::time::Duration) {
        self.connection.close(VarInt::from_u32(code), reason);
        let _ = tokio::time::timeout(drain, self.endpoint.wait_idle()).await;
    }

    fn poll_control_read(&mut self, cx: &mut Context<'_>) -> Poll<StreamInput> {
        let Some(stream) = self.control_recv.as_mut() else {
            return Poll::Pending;
        };
        self.received_len = 0;
        match stream.poll_read(cx, &mut self.received) {
            Poll::Ready(Ok(len)) if len > 0 => {
                self.received_len = len;
                Poll::Ready(StreamInput::Control(len))
            }
            Poll::Ready(_) => {
                self.control_recv = None;
                Poll::Ready(StreamInput::ControlEnded)
            }
            Poll::Pending => Poll::Pending,
        }
    }

    fn poll_keyframe_reads(&mut self, cx: &mut Context<'_>) -> Poll<StreamInput> {
        self.received_len = 0;
        for index in 0..self.incoming.len() {
            let entry = &mut self.incoming[index];
            let id = entry.id;
            match entry.stream.poll_read(cx, &mut self.received) {
                Poll::Pending => continue,
                Poll::Ready(Ok(len)) if len > 0 => {
                    self.received_len = len;
                    return Poll::Ready(StreamInput::Keyframe {
                        id,
                        len,
                        fin: false,
                    });
                }
                Poll::Ready(_) => {
                    self.incoming.swap_remove(index);
                    return Poll::Ready(StreamInput::Keyframe {
                        id,
                        len: 0,
                        fin: true,
                    });
                }
            }
        }
        Poll::Pending
    }

    fn poll_flush(&mut self, cx: &mut Context<'_>) -> Poll<StreamInput> {
        let mut flushed = false;
        if let Some(stream) = self.control_send.as_mut() {
            match self.control_buffer.poll_write(stream, cx) {
                Poll::Ready(WriteOutcome::Progressed) => flushed = true,
                Poll::Ready(WriteOutcome::Failed) => {
                    self.control_send = None;
                    self.control_buffer
                        .consume(self.control_buffer.pending().len());
                    flushed = true;
                }
                Poll::Pending => {}
            }
        }
        let mut index = 0;
        while index < self.outgoing.len() {
            match poll_outgoing(&mut self.outgoing[index], cx) {
                OutgoingPoll::Idle => index += 1,
                OutgoingPoll::Progressed => {
                    flushed = true;
                    index += 1;
                }
                OutgoingPoll::Finished => {
                    self.outgoing.swap_remove(index);
                    flushed = true;
                }
                OutgoingPoll::Failed => {
                    let entry = self.outgoing.swap_remove(index);
                    if !entry.fin {
                        self.remember_failed(entry.id);
                    }
                    flushed = true;
                }
            }
        }
        if flushed {
            Poll::Ready(StreamInput::Flushed)
        } else {
            Poll::Pending
        }
    }

    fn remember_failed(&mut self, id: u32) {
        assert!(!self.failed_outgoing.contains(&id));
        assert!(self.failed_outgoing.len() + self.outgoing.len() < KEYFRAME_STREAMS_OUTGOING_MAX);
        self.failed_outgoing.push(id);
    }
}

enum OutgoingPoll {
    Idle,
    Progressed,
    Finished,
    Failed,
}

fn poll_outgoing(entry: &mut OutgoingKeyframe, cx: &mut Context<'_>) -> OutgoingPoll {
    let mut progressed = false;
    if let OutgoingState::Opening(open) = &mut entry.state {
        match open.as_mut().poll(cx) {
            Poll::Pending => return OutgoingPoll::Idle,
            Poll::Ready(Err(_)) => return OutgoingPoll::Failed,
            Poll::Ready(Ok(stream)) => {
                let _ = stream.set_priority(entry.priority);
                entry.state = OutgoingState::Open(stream);
                progressed = true;
            }
        }
    }
    let OutgoingState::Open(stream) = &mut entry.state else {
        return OutgoingPoll::Idle;
    };
    match entry.buffer.poll_write(stream, cx) {
        Poll::Ready(WriteOutcome::Failed) => return OutgoingPoll::Failed,
        Poll::Ready(WriteOutcome::Progressed) => progressed = true,
        Poll::Pending => {}
    }
    if entry.fin && entry.buffer.is_empty() {
        let _ = stream.finish();
        return OutgoingPoll::Finished;
    }
    if progressed {
        OutgoingPoll::Progressed
    } else {
        OutgoingPoll::Idle
    }
}

impl MediaTransport for QuinnTransport {
    fn max_datagram_size(&self) -> Option<usize> {
        self.connection.max_datagram_size()
    }

    fn datagram_room(&self) -> Option<usize> {
        Some(connection_lane_datagram_room(
            &self.connection,
            self.media_window.as_deref(),
            tokio::time::Instant::now().into_std(),
        ))
    }

    fn set_pacing_bps(&mut self, pacing_bps: u32) {
        if let Some(window) = &self.media_window {
            window.slave(pacing_bps);
        }
    }

    fn take_ecn(&mut self) -> Option<EcnCounts> {
        let window = self.media_window.as_ref()?;
        let signals = window.signals();
        let since = signals.since(self.ecn_seen);
        self.ecn_seen = signals;
        if since.acked_packets == 0 && since.ce_marks == 0 {
            return None;
        }
        Some(EcnCounts {
            ce_marks: since.ce_marks,
            acked_packets: since.acked_packets,
        })
    }

    fn send_datagram(&mut self, payload: &[u8]) -> Result<(), SendError> {
        if self.connection.close_reason().is_some() {
            return Err(SendError::Closed);
        }
        let fits = self
            .connection
            .max_datagram_size()
            .is_some_and(|max| payload.len() <= max);
        if !fits || self.connection.datagram_send_buffer_space() < payload.len() {
            return Err(SendError::Full);
        }
        self.note_media(datagram_media(payload), payload.len());
        match self
            .connection
            .send_datagram(Bytes::copy_from_slice(payload))
        {
            Ok(()) => Ok(()),
            Err(SendDatagramError::TooLarge) => Err(SendError::Full),
            Err(
                SendDatagramError::ConnectionLost(_)
                | SendDatagramError::UnsupportedByPeer
                | SendDatagramError::Disabled,
            ) => Err(SendError::Closed),
        }
    }

    fn write_control(&mut self, bytes: &[u8]) -> Result<(), SendError> {
        if self.control_send.is_none() {
            return Err(SendError::Closed);
        }
        self.control_buffer.push(bytes)
    }

    fn open_keyframe_stream(&mut self, id: u32, send_order: i64) -> Result<(), SendError> {
        if self.connection.close_reason().is_some() {
            return Err(SendError::Closed);
        }
        self.failed_outgoing.retain(|&failed| failed != id);
        if self.outgoing.len() + self.failed_outgoing.len() >= KEYFRAME_STREAMS_OUTGOING_MAX {
            return Err(SendError::Full);
        }
        self.note_media(DatagramMedia::Video, 0);
        let connection = self.connection.clone();
        let open: OpenUni = Box::pin(async move { connection.open_uni().await });
        self.outgoing.push(OutgoingKeyframe {
            id,
            priority: stream_priority(send_order),
            state: OutgoingState::Opening(open),
            buffer: SendBuffer::new(KEYFRAME_SEND_BUFFER_BYTES),
            fin: false,
        });
        assert!(self.outgoing.len() + self.failed_outgoing.len() <= KEYFRAME_STREAMS_OUTGOING_MAX);
        Ok(())
    }

    fn write_keyframe(&mut self, id: u32, bytes: &[u8], fin: bool) -> Result<(), SendError> {
        if self.connection.close_reason().is_some() {
            return Err(SendError::Closed);
        }
        if let Some(index) = self.failed_outgoing.iter().position(|&failed| failed == id) {
            if fin {
                self.failed_outgoing.remove(index);
            }
            return Ok(());
        }
        self.note_media(DatagramMedia::Video, bytes.len());
        let Some(entry) = self
            .outgoing
            .iter_mut()
            .find(|entry| entry.id == id && !entry.fin)
        else {
            return Err(SendError::Closed);
        };
        entry.buffer.push(bytes)?;
        entry.fin = fin;
        Ok(())
    }

    fn stop_keyframe_stream(&mut self, id: u32) {
        if let Some(index) = self.incoming.iter().position(|entry| entry.id == id) {
            let mut entry = self.incoming.swap_remove(index);
            let _ = entry.stream.stop(VarInt::from_u32(STREAM_STOP_CODE));
        }
    }

    fn close(&mut self, code: u32, reason: &[u8]) {
        self.connection.close(VarInt::from_u32(code), reason);
    }
}

#[must_use]
pub fn transport_end(error: ConnectionError) -> TransportEnd {
    match classify_quic_connection_end(error) {
        QuicConnectionEnd::Closed => TransportEnd::Closed,
        QuicConnectionEnd::TimedOut => TransportEnd::TimedOut,
        QuicConnectionEnd::TransportFailure => TransportEnd::TransportFailure,
    }
}

fn stream_priority(send_order: i64) -> i32 {
    i32::try_from(send_order).unwrap_or(if send_order < 0 { i32::MIN } else { i32::MAX })
}

fn client_config(tls: &QuicTlsAuthentication) -> Result<::quinn::ClientConfig, EndpointError> {
    let alpn = vec![ALPN_NATIVE.to_vec()];
    match tls {
        QuicTlsAuthentication::CertificateHash {
            leaf_certificate_sha256s,
        } => client_config_pinned(leaf_certificate_sha256s.clone(), alpn),
        QuicTlsAuthentication::WebPki => client_config_web_pki(alpn),
    }
}

fn unspecified_for(remote: SocketAddr) -> SocketAddr {
    match remote {
        SocketAddr::V4(_) => SocketAddr::new(IpAddr::V4(Ipv4Addr::UNSPECIFIED), 0),
        SocketAddr::V6(_) => SocketAddr::new(IpAddr::V6(Ipv6Addr::UNSPECIFIED), 0),
    }
}

async fn resolve_remotes(
    host: &str,
    port: u16,
    answered: Option<SocketAddr>,
) -> Result<Vec<SocketAddr>, ConnectError> {
    let resolved = tokio::time::timeout(RESOLVE_TIMEOUT, tokio::net::lookup_host((host, port)))
        .await
        .map_err(|_| ConnectError::DnsTimeout)?
        .map_err(ConnectError::Dns)?;
    remotes_to_dial(resolved, answered)
}

fn remotes_to_dial(
    resolved: impl Iterator<Item = SocketAddr>,
    answered: Option<SocketAddr>,
) -> Result<Vec<SocketAddr>, ConnectError> {
    let mut unique = Vec::with_capacity(RESOLVED_ADDRESSES_SCAN_MAX);
    for remote in resolved.take(RESOLVED_ADDRESSES_SCAN_MAX) {
        if !unique.contains(&remote) {
            unique.push(remote);
        }
    }
    if let Some(index) = answered.and_then(|answered| unique.iter().position(|r| *r == answered)) {
        let remote = unique.remove(index);
        unique.insert(0, remote);
    }
    let Some(first) = unique.first() else {
        return Err(ConnectError::NoAddress);
    };
    let mut prefer_ipv4 = first.is_ipv4();
    let mut ipv4 = unique.iter().copied().filter(SocketAddr::is_ipv4);
    let mut ipv6 = unique.iter().copied().filter(SocketAddr::is_ipv6);
    let mut remotes = Vec::with_capacity(DIAL_ADDRESSES_MAX);
    while remotes.len() < unique.len().min(DIAL_ADDRESSES_MAX) {
        let next = if prefer_ipv4 {
            ipv4.next().or_else(|| ipv6.next())
        } else {
            ipv6.next().or_else(|| ipv4.next())
        };
        remotes.push(next.expect("an address remains while fewer than all are taken"));
        prefer_ipv4 = !prefer_ipv4;
    }
    assert!(!remotes.is_empty() && remotes.len() <= DIAL_ADDRESSES_MAX);
    Ok(remotes)
}

struct Marking {
    socket: Arc<ConnectionSocket>,
    tracker: ClassTracker,
}

struct Dialled {
    endpoint: Endpoint,
    connection: Connection,
    marked: Option<Arc<ConnectionSocket>>,
    rebindable: bool,
    control_send: SendStream,
    control_recv: RecvStream,
}

async fn dial_remotes(
    remotes: &[SocketAddr],
    config: &::quinn::ClientConfig,
    server_name: &str,
    packet_priority: bool,
) -> Result<Dialled, ConnectError> {
    assert!(!remotes.is_empty() && remotes.len() <= DIAL_ADDRESSES_MAX);
    let mut attempts = JoinSet::new();
    let mut next = 0;
    let mut failure: Option<ConnectError> = None;
    let stagger = tokio::time::sleep(Duration::ZERO);
    tokio::pin!(stagger);
    loop {
        tokio::select! {
            biased;
            joined = attempts.join_next(), if !attempts.is_empty() => {
                match joined.expect("a non-empty dial set yields a task") {
                    Ok(Ok(dialled)) => {
                        attempts.abort_all();
                        return Ok(dialled);
                    }
                    Ok(Err(error)) => failure = Some(preferred_error(failure, error)),
                    Err(join) => panic!("quic dial task: {join}"),
                }
                if attempts.is_empty() && next >= remotes.len() {
                    return Err(failure.expect("every finished dial failed"));
                }
                if attempts.is_empty() {
                    stagger.as_mut().reset(tokio::time::Instant::now());
                }
            }
            () = &mut stagger, if next < remotes.len() => {
                attempts.spawn(dial(
                    remotes[next],
                    config.clone(),
                    server_name.to_owned(),
                    packet_priority,
                ));
                next += 1;
                stagger.as_mut().reset(tokio::time::Instant::now() + HAPPY_EYEBALLS_DELAY);
            }
        }
    }
}

fn preferred_error(current: Option<ConnectError>, error: ConnectError) -> ConnectError {
    match current {
        Some(current) if dial_error_rank(&current) >= dial_error_rank(&error) => current,
        _ => error,
    }
}

fn dial_error_rank(error: &ConnectError) -> u8 {
    match error {
        ConnectError::Alpn | ConnectError::DatagramCapacity { .. } => 3,
        ConnectError::Handshake(_) => 2,
        ConnectError::Connect(_) => 1,
        _ => 0,
    }
}

async fn dial(
    remote: SocketAddr,
    config: ::quinn::ClientConfig,
    server_name: String,
    packet_priority: bool,
) -> Result<Dialled, ConnectError> {
    let socket = Arc::new(
        ConnectionSocket::bind(
            unspecified_for(remote),
            remote,
            packet_priority.then_some(PacketClass::Voice),
        )
        .map_err(ConnectError::Endpoint)?,
    );
    let endpoint = Endpoint::new_with_abstract_socket(
        EndpointConfig::default(),
        None,
        Arc::clone(&socket) as Arc<dyn ::quinn::AsyncUdpSocket>,
        Arc::new(TokioRuntime),
    )
    .map_err(ConnectError::Endpoint)?;
    let marked = packet_priority.then_some(socket);
    match open(&endpoint, config, remote, &server_name).await {
        Ok((connection, control_send, control_recv)) => Ok(Dialled {
            endpoint,
            connection,
            marked,
            rebindable: true,
            control_send,
            control_recv,
        }),
        Err(error) => {
            endpoint.close(VarInt::from_u32(0), b"");
            Err(error)
        }
    }
}

async fn open(
    endpoint: &Endpoint,
    config: ::quinn::ClientConfig,
    remote: SocketAddr,
    server_name: &str,
) -> Result<(Connection, SendStream, RecvStream), ConnectError> {
    let connection = endpoint.connect_with(config, remote, server_name)?.await?;
    let negotiated = connection
        .handshake_data()
        .and_then(|data| data.downcast::<HandshakeData>().ok())
        .and_then(|data| data.protocol);
    if negotiated.as_deref() != Some(ALPN_NATIVE) {
        connection.close(VarInt::from_u32(0), b"");
        return Err(ConnectError::Alpn);
    }
    let capacity = connection.max_datagram_size();
    if capacity.is_none_or(|size| size < MEDIA_DATAGRAM_TRANSPORT_LEN_MIN) {
        connection.close(VarInt::from_u32(0), b"");
        return Err(ConnectError::DatagramCapacity { capacity });
    }
    let (send, recv) = connection.open_bi().await?;
    Ok((connection, send, recv))
}

#[cfg(feature = "direct")]
impl QuinnTransport {
    pub fn direct_endpoint(
        socket: Arc<IceSocket>,
        server: Option<::quinn::ServerConfig>,
    ) -> Result<Endpoint, ConnectError> {
        Endpoint::new_with_abstract_socket(
            direct_endpoint_config(),
            server,
            socket,
            Arc::new(TokioRuntime),
        )
        .map_err(ConnectError::Endpoint)
    }

    pub async fn connect_direct(
        endpoint: Endpoint,
        peer_sha256: [u8; VOICE_CERTIFICATE_SHA256_BYTES],
        own: &SelfSignedCert,
        hello: DirectHello,
    ) -> Result<Self, ConnectError> {
        let config = direct_client_config(peer_sha256, own)?;
        let opened = async {
            let connection = endpoint
                .connect_with(config, VIRTUAL_PEER, DIRECT_SERVER_NAME)?
                .await?;
            direct_checks(&connection)?;
            let (mut send, mut recv) = connection.open_bi().await?;
            write_direct(&mut send, &DirectControlMessage::Hello(hello)).await?;
            match read_direct(&mut recv).await? {
                DirectControlMessage::HelloAck(ack) if hello_matches(&ack, &hello) => {}
                _ => {
                    connection.close(VarInt::from_u32(DIRECT_HELLO_CLOSE_CODE), b"hello");
                    return Err(ConnectError::DirectHello);
                }
            }
            Ok((connection, send, recv))
        };
        match opened.await {
            Ok((connection, control_send, control_recv)) => Ok(Self::dialled(Dialled {
                endpoint,
                connection,
                marked: None,
                rebindable: false,
                control_send,
                control_recv,
            })),
            Err(error) => {
                endpoint.close(VarInt::from_u32(DIRECT_HELLO_CLOSE_CODE), b"");
                Err(error)
            }
        }
    }

    pub async fn accept_direct(
        endpoint: Endpoint,
        hello: DirectHello,
    ) -> Result<Self, ConnectError> {
        let accepted = async {
            let incoming = endpoint
                .accept()
                .await
                .ok_or(ConnectError::DirectIncoming)?;
            if incoming.remote_address() != VIRTUAL_PEER {
                incoming.refuse();
                return Err(ConnectError::DirectIncoming);
            }
            endpoint.set_server_config(None);
            let connection = incoming.accept()?.await?;
            direct_checks(&connection)?;
            let (mut send, mut recv) = connection.accept_bi().await?;
            match read_direct(&mut recv).await? {
                DirectControlMessage::Hello(offered) if hello_matches(&offered, &hello) => {}
                _ => {
                    connection.close(VarInt::from_u32(DIRECT_HELLO_CLOSE_CODE), b"hello");
                    return Err(ConnectError::DirectHello);
                }
            }
            write_direct(&mut send, &DirectControlMessage::HelloAck(hello)).await?;
            Ok((connection, send, recv))
        };
        match accepted.await {
            Ok((connection, control_send, control_recv)) => Ok(Self::dialled(Dialled {
                endpoint,
                connection,
                marked: None,
                rebindable: false,
                control_send,
                control_recv,
            })),
            Err(error) => {
                endpoint.close(VarInt::from_u32(DIRECT_HELLO_CLOSE_CODE), b"");
                Err(error)
            }
        }
    }
}
#[cfg(feature = "direct")]
pub const DIRECT_HELLO_CLOSE_CODE: u32 = 1;
pub const DIRECT_HELLO_BYTES_MAX: usize = 256;

#[cfg(feature = "direct")]
fn hello_matches(received: &DirectHello, expected: &DirectHello) -> bool {
    received.direct_id == expected.direct_id
        && received.generation == expected.generation
        && negotiate_media_capabilities(received.capabilities).is_some()
}

#[cfg(feature = "direct")]
fn direct_checks(connection: &Connection) -> Result<(), ConnectError> {
    let negotiated = connection
        .handshake_data()
        .and_then(|data| data.downcast::<HandshakeData>().ok())
        .and_then(|data| data.protocol);
    if negotiated.as_deref() != Some(ALPN_DIRECT) {
        connection.close(VarInt::from_u32(DIRECT_HELLO_CLOSE_CODE), b"");
        return Err(ConnectError::Alpn);
    }
    let capacity = connection.max_datagram_size();
    if capacity.is_none_or(|size| size < MEDIA_DATAGRAM_TRANSPORT_LEN_MIN) {
        connection.close(VarInt::from_u32(DIRECT_HELLO_CLOSE_CODE), b"");
        return Err(ConnectError::DatagramCapacity { capacity });
    }
    Ok(())
}

#[cfg(feature = "direct")]
async fn write_direct(
    send: &mut SendStream,
    message: &DirectControlMessage,
) -> Result<(), ConnectError> {
    let mut frame = BytesMut::new();
    encode_direct_control_framed(&mut frame, message);
    send.write_all(&frame)
        .await
        .map_err(|_| ConnectError::DirectHello)
}

#[cfg(feature = "direct")]
async fn read_direct(recv: &mut RecvStream) -> Result<DirectControlMessage, ConnectError> {
    let mut buffer = BytesMut::with_capacity(DIRECT_HELLO_BYTES_MAX);
    let mut chunk = [0u8; DIRECT_HELLO_BYTES_MAX];
    loop {
        if let Some(message) =
            try_decode_direct_control_framed(&mut buffer).map_err(|_| ConnectError::DirectHello)?
        {
            return Ok(message);
        }
        if buffer.len() >= DIRECT_HELLO_BYTES_MAX {
            return Err(ConnectError::DirectHello);
        }
        let room = DIRECT_HELLO_BYTES_MAX - buffer.len();
        match recv.read(&mut chunk[..room.min(1)]).await {
            Ok(Some(read)) => buffer.extend_from_slice(&chunk[..read]),
            Ok(None) | Err(_) => return Err(ConnectError::DirectHello),
        }
    }
}
