// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::net::{IpAddr, SocketAddr};
use std::sync::Arc;
use std::time::{Duration, Instant};

use bytes::Bytes;
use fluxer_voice_protocol::link::datagram::{LinkDatagramHeader, LinkDatagramKind};
use fluxer_voice_protocol::link::frame::{
    LINK_KEYFRAME_HEADER_BYTES, LINK_SNAPSHOT_BYTES_MAX, LINK_SNAPSHOT_HEADER_BYTES,
    LINK_STREAM_KEYFRAME, LINK_STREAM_SNAPSHOT, LinkFrameDecoder, LinkKeyframeHeader,
    LinkSnapshotHeader, link_frame,
};
use fluxer_voice_protocol::link::room::{RoomMessage, RoomOrderedFrame};
use fluxer_voice_protocol::link::snapshot::{
    LINK_FEATURE_PEER_FRAMES_WITH_LIMITS, LINK_SNAPSHOT_SCHEMA,
};
use fluxer_voice_protocol::link::{
    ALPN_LINK, LINK_EXPORTER_BYTES, LINK_EXPORTER_LABEL, LINK_FEATURE_PRE_BOUNDARY_RUN,
    LINK_FEATURE_ROSTER_STREAM, LINK_FEATURES, LINK_HEARTBEAT_MS, LINK_LEASE_MS,
    LINK_RELINK_ATTEMPTS, LINK_RELINK_WINDOW_MS, LINK_SECRET_BYTES, LinkAgreement, LinkControl,
    LinkHello, LinkProofInput, LinkProto, LinkRefusal, LinkRole, LinkWireError, link_agree,
    link_proof, link_proof_verify,
};
use fluxer_voice_protocol::migrate::control::{LinkGrant, MIG_LEASE_ROOMS_MAX, MIG_LINK_TTL_S_MAX};
use fluxer_voice_protocol::quic::endpoint::link_client_config_pinned;
use fluxer_voice_protocol::quic::protocol::{
    MEDIA_OVERLOAD_CLOSE_CODE, MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE, MEDIA_SHUTDOWN_CLOSE_CODE,
};
use fluxer_voice_protocol::signalling::VOICE_CERTIFICATE_SHA256_BYTES;
use quinn::{Connection, RecvStream, SendStream, VarInt};
use tokio::sync::Mutex;
use zeroize::Zeroizing;

pub const LINK_HEARTBEAT: Duration = Duration::from_millis(LINK_HEARTBEAT_MS as u64);
pub const LINK_LEASE: Duration = Duration::from_millis(LINK_LEASE_MS as u64);
pub const LINK_RELINK_WINDOW: Duration = Duration::from_millis(LINK_RELINK_WINDOW_MS as u64);
pub const LINK_HANDSHAKE_TIMEOUT: Duration = Duration::from_secs(5);
pub const LINK_DIAL_STAGGER: Duration = Duration::from_millis(250);
pub const LINK_REDIAL_STAGGER: Duration = Duration::from_millis(100);
pub const LINK_ROOM_STREAMS_MAX: u32 = 2 * MIG_LEASE_ROOMS_MAX as u32 + 1;
const ROSTER_STREAM_PRIORITY: i32 = 1;
pub const LINK_UNI_STREAMS_MAX: u32 = 256;
pub const LINK_RECEIVE_WINDOW_BYTES: u32 = 16 * 1024 * 1024;
const READ_CHUNK_BYTES: usize = 64 * 1024;
const HEARD_PINS_LIFETIME: Duration = Duration::from_secs(
    crate::sfu::control::tls::SELF_SIGNED_CERT_ROTATION_INTERVAL.as_secs()
        + crate::sfu::control::tls::CERTIFICATE_PIN_OVERLAP.as_secs(),
);

#[derive(Debug, thiserror::Error)]
pub enum LinkError {
    #[error("the peer is not announced for a link")]
    NotAnnounced,
    #[error("the link grant is invalid: {0}")]
    Grant(&'static str),
    #[error("the link handshake failed: {0}")]
    Handshake(String),
    #[error("the link proof did not verify")]
    Proof,
    #[error("the link hello was refused: {0}")]
    Refused(#[from] LinkRefusal),
    #[error("link wire error: {0}")]
    Wire(#[from] LinkWireError),
    #[error("the link transport failed: {0}")]
    Transport(String),
    #[error("the link handshake timed out")]
    TimedOut,
    #[error("the link does not have this room")]
    RoomNotLinked,
}

impl LinkError {
    fn transport(error: impl std::fmt::Display) -> Self {
        Self::Transport(error.to_string())
    }
}

#[derive(Clone)]
pub struct LinkAuthority {
    pub peer: Arc<str>,
    pub generation: u64,
    pub address: String,
    pub addresses: Vec<IpAddr>,
    pub pins: Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
    pub expires_at: Instant,
    secret: Zeroizing<[u8; LINK_SECRET_BYTES]>,
}

impl std::fmt::Debug for LinkAuthority {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkAuthority")
            .field("peer", &self.peer)
            .field("generation", &self.generation)
            .field("addresses", &self.addresses)
            .finish_non_exhaustive()
    }
}

pub fn decode_pins(
    hashes: &[String],
) -> Result<Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>, LinkError> {
    hashes
        .iter()
        .map(|hash| {
            let mut out = [0u8; VOICE_CERTIFICATE_SHA256_BYTES];
            hex::decode_to_slice(hash, &mut out)
                .map_err(|_| LinkError::Grant("certificate_hashes"))?;
            Ok(out)
        })
        .collect()
}

impl LinkAuthority {
    pub fn from_grant(
        grant: &LinkGrant,
        addresses: Vec<IpAddr>,
        now: Instant,
    ) -> Result<Self, LinkError> {
        if addresses.is_empty() {
            return Err(LinkError::Grant("address"));
        }
        if grant.generation == 0 {
            return Err(LinkError::Grant("generation"));
        }
        if grant.ttl_s == 0 || grant.ttl_s > MIG_LINK_TTL_S_MAX {
            return Err(LinkError::Grant("ttl_s"));
        }
        let pins = decode_pins(&grant.peer.certificate_hashes)?;
        if pins.is_empty() {
            return Err(LinkError::Grant("certificate_hashes"));
        }
        Ok(Self {
            peer: Arc::from(grant.peer.server_id.as_str()),
            generation: grant.generation,
            address: grant.peer.address.clone(),
            addresses: addresses
                .into_iter()
                .map(|address| address.to_canonical())
                .collect(),
            pins,
            expires_at: now + Duration::from_secs(u64::from(grant.ttl_s)),
            secret: Zeroizing::new(grant.secret),
        })
    }

    fn proof(
        &self,
        role: LinkRole,
        local: &str,
        exporter: &[u8; LINK_EXPORTER_BYTES],
    ) -> Result<[u8; 32], LinkError> {
        let (dialler, acceptor) = match role {
            LinkRole::Dialler => (local, self.peer.as_ref()),
            LinkRole::Acceptor => (self.peer.as_ref(), local),
        };
        let input = LinkProofInput::new(role, self.generation, dialler, acceptor, exporter)?;
        Ok(link_proof(&self.secret, &input))
    }

    fn verify(
        &self,
        role: LinkRole,
        local: &str,
        exporter: &[u8; LINK_EXPORTER_BYTES],
        proof: &[u8; 32],
    ) -> Result<(), LinkError> {
        let (dialler, acceptor) = match role {
            LinkRole::Dialler => (self.peer.as_ref(), local),
            LinkRole::Acceptor => (local, self.peer.as_ref()),
        };
        let input = LinkProofInput::new(role, self.generation, dialler, acceptor, exporter)?;
        if link_proof_verify(&self.secret, &input, proof) {
            Ok(())
        } else {
            Err(LinkError::Proof)
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum IncomingLink {
    Retry,
    Proceed,
}

#[derive(Debug, Default)]
pub struct PendingLinks {
    grants: HashMap<Arc<str>, LinkAuthority>,
    heard: HashMap<Arc<str>, HeardPins>,
}

#[derive(Debug)]
struct HeardPins {
    pins: Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
    at: Instant,
}

impl PendingLinks {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn announce(&mut self, authority: LinkAuthority) {
        match self.grants.get(&authority.peer) {
            Some(current) if current.generation > authority.generation => {}
            _ => {
                self.grants.insert(Arc::clone(&authority.peer), authority);
            }
        }
    }

    pub fn revoke(&mut self, peer: &str) {
        self.grants.remove(peer);
        self.heard.remove(peer);
    }

    pub fn purge(&mut self, now: Instant) {
        self.grants
            .retain(|_, authority| now < authority.expires_at);
        let grants = &self.grants;
        self.heard.retain(|peer, heard| {
            grants.contains_key(peer)
                || now.saturating_duration_since(heard.at) < HEARD_PINS_LIFETIME
        });
    }

    pub fn get(&self, peer: &str, now: Instant) -> Option<&LinkAuthority> {
        self.grants
            .get(peer)
            .filter(|authority| now < authority.expires_at)
    }

    pub fn hear_pins(
        &mut self,
        peer: &Arc<str>,
        pins: Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
        now: Instant,
    ) {
        if pins.is_empty() {
            return;
        }
        self.update_pins(peer, pins.clone());
        self.heard
            .insert(Arc::clone(peer), HeardPins { pins, at: now });
    }

    pub fn heard_pins(&self, peer: &str) -> Option<&[[u8; VOICE_CERTIFICATE_SHA256_BYTES]]> {
        self.heard.get(peer).map(|heard| heard.pins.as_slice())
    }

    pub fn update_pins(
        &mut self,
        peer: &str,
        pins: Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
    ) -> bool {
        let Some(authority) = self.grants.get_mut(peer) else {
            return false;
        };
        if pins.is_empty() {
            return false;
        }
        authority.pins = pins;
        true
    }

    pub fn announced(&self, ip: IpAddr, now: Instant) -> bool {
        let ip = ip.to_canonical();
        self.grants
            .values()
            .any(|authority| now < authority.expires_at && authority.addresses.contains(&ip))
    }

    pub fn incoming(&self, ip: IpAddr, address_validated: bool, now: Instant) -> IncomingLink {
        if self.announced(ip, now) && !address_validated {
            IncomingLink::Retry
        } else {
            IncomingLink::Proceed
        }
    }

    pub fn is_empty(&self) -> bool {
        self.grants.is_empty()
    }
}

#[derive(Clone, Debug)]
pub struct LinkIdentity {
    pub node: Arc<str>,
    pub boot_id: String,
    pub dave_versions: Vec<u16>,
    pub proto: LinkProto,
}

impl LinkIdentity {
    fn hello(&self, generation: u64, proof: [u8; 32]) -> LinkHello {
        LinkHello {
            proto: self.proto,
            node: self.node.to_string(),
            boot_id: self.boot_id.clone(),
            generation,
            features: LINK_FEATURES
                .iter()
                .map(|feature| (*feature).to_owned())
                .collect(),
            dave_versions: self.dave_versions.clone(),
            snapshot_schema: LINK_SNAPSHOT_SCHEMA,
            proof,
        }
    }
}

pub fn link_exporter(connection: &Connection) -> Result<[u8; LINK_EXPORTER_BYTES], LinkError> {
    let mut out = [0u8; LINK_EXPORTER_BYTES];
    connection
        .export_keying_material(&mut out, LINK_EXPORTER_LABEL, b"")
        .map_err(|_| LinkError::Handshake("tls exporter unavailable".to_owned()))?;
    Ok(out)
}

pub fn negotiated_alpn(connection: &Connection) -> Option<Vec<u8>> {
    connection
        .handshake_data()?
        .downcast::<quinn::crypto::rustls::HandshakeData>()
        .ok()?
        .protocol
}

struct FrameReader {
    recv: RecvStream,
    decoder: LinkFrameDecoder,
}

impl FrameReader {
    fn new(recv: RecvStream) -> Self {
        Self {
            recv,
            decoder: LinkFrameDecoder::new(),
        }
    }

    async fn next<T: serde::de::DeserializeOwned>(&mut self) -> Result<Option<T>, LinkError> {
        loop {
            if let Some(frame) = self.decoder.next_frame()? {
                return Ok(Some(frame));
            }
            match self
                .recv
                .read_chunk(READ_CHUNK_BYTES, true)
                .await
                .map_err(LinkError::transport)?
            {
                Some(chunk) => self.decoder.extend_from_slice(&chunk.bytes)?,
                None if self.decoder.buffered_len() == 0 => return Ok(None),
                None => return Err(LinkError::Transport("stream ended mid frame".to_owned())),
            }
        }
    }
}

async fn write_frame<T: serde::Serialize>(
    send: &mut SendStream,
    message: &T,
) -> Result<(), LinkError> {
    let frame = link_frame(message)?;
    send.write_all(&frame).await.map_err(LinkError::transport)
}

pub struct LinkConnection {
    connection: Connection,
    peer: Arc<str>,
    role: LinkRole,
    agreement: LinkAgreement,
    node_send: Mutex<SendStream>,
    node_recv: Mutex<FrameReader>,
    room_opens: Mutex<()>,
}

impl std::fmt::Debug for LinkConnection {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkConnection")
            .field("peer", &self.peer)
            .field("role", &self.role)
            .finish_non_exhaustive()
    }
}

fn widen(connection: &Connection) {
    connection.set_max_concurrent_bi_streams(VarInt::from_u32(LINK_ROOM_STREAMS_MAX));
    connection.set_max_concurrent_uni_streams(VarInt::from_u32(LINK_UNI_STREAMS_MAX));
    connection.set_receive_window(VarInt::from_u32(LINK_RECEIVE_WINDOW_BYTES));
}

async fn read_hello(reader: &mut FrameReader) -> Result<LinkHello, LinkError> {
    match reader.next::<LinkControl>().await? {
        Some(LinkControl::Hello(hello)) => {
            hello.validate()?;
            Ok(hello)
        }
        Some(_) => Err(LinkError::Handshake(
            "the first frame is not a hello".to_owned(),
        )),
        None => Err(LinkError::Handshake(
            "the stream ended before a hello".to_owned(),
        )),
    }
}

pub fn link_client_config(
    authority: &LinkAuthority,
    alpn: &[u8],
) -> Result<quinn::ClientConfig, LinkError> {
    link_client_config_pinned(authority.pins.clone(), vec![alpn.to_vec()])
        .map_err(|error| LinkError::Handshake(error.to_string()))
}

pub async fn dial_over(
    endpoint: &quinn::Endpoint,
    identity: &LinkIdentity,
    authority: &LinkAuthority,
    remote: SocketAddr,
    server_name: &str,
    alpn: &[u8],
) -> Result<LinkConnection, LinkError> {
    let config = link_client_config(authority, alpn)?;
    let handshake = async {
        let connection = quic_handshake(endpoint, config, remote, server_name, alpn).await?;
        hello_over(connection, identity, authority).await
    };
    tokio::time::timeout(LINK_HANDSHAKE_TIMEOUT, handshake)
        .await
        .map_err(|_| LinkError::TimedOut)?
}

async fn quic_handshake(
    endpoint: &quinn::Endpoint,
    config: quinn::ClientConfig,
    remote: SocketAddr,
    server_name: &str,
    alpn: &[u8],
) -> Result<Connection, LinkError> {
    let connection = endpoint
        .connect_with(config, remote, server_name)
        .map_err(|error| LinkError::Handshake(error.to_string()))?
        .await
        .map_err(|error| LinkError::Handshake(error.to_string()))?;
    if negotiated_alpn(&connection).as_deref() != Some(alpn) {
        connection.close(
            MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE.into(),
            b"link alpn refused",
        );
        return Err(LinkError::Handshake(
            "the peer did not take the link alpn".to_owned(),
        ));
    }
    Ok(connection)
}

async fn hello_over(
    connection: Connection,
    identity: &LinkIdentity,
    authority: &LinkAuthority,
) -> Result<LinkConnection, LinkError> {
    let exporter = link_exporter(&connection)?;
    let (mut send, recv) = connection.open_bi().await.map_err(LinkError::transport)?;
    let local = identity.node.as_ref();
    let hello = identity.hello(
        authority.generation,
        authority.proof(LinkRole::Dialler, local, &exporter)?,
    );
    write_frame(&mut send, &LinkControl::Hello(hello.clone())).await?;
    let mut reader = FrameReader::new(recv);
    let answer = read_hello(&mut reader).await?;
    if answer.generation != authority.generation {
        return Err(LinkError::Proof);
    }
    authority.verify(LinkRole::Acceptor, local, &exporter, &answer.proof)?;
    let agreement = link_agree(&hello, &answer, &authority.peer)?;
    widen(&connection);
    Ok(LinkConnection {
        connection,
        peer: Arc::clone(&authority.peer),
        role: LinkRole::Dialler,
        agreement,
        node_send: Mutex::new(send),
        node_recv: Mutex::new(reader),
        room_opens: Mutex::new(()),
    })
}

pub async fn redial(
    endpoint: &quinn::Endpoint,
    identity: &LinkIdentity,
    authority: &LinkAuthority,
    until: tokio::time::Instant,
) -> Result<LinkConnection, LinkError> {
    let local = endpoint.local_addr().map_err(LinkError::transport)?;
    let resolved = tokio::net::lookup_host(authority.address.as_str())
        .await
        .map_err(LinkError::transport)?;
    let candidates = dial_candidates(local, authority, resolved);
    if candidates.is_empty() {
        return Err(LinkError::NotAnnounced);
    }
    let config = link_client_config(authority, ALPN_LINK)?;
    let server_name = host_of(&authority.address);
    let mut turns = candidates.iter().copied().cycle();
    let mut handshakes = futures::stream::FuturesUnordered::new();
    let mut next = tokio::time::Instant::now();
    let connection = loop {
        tokio::select! {
            () = tokio::time::sleep_until(until) => return Err(LinkError::TimedOut),
            () = tokio::time::sleep_until(next) => {
                let remote = turns.next().ok_or(LinkError::NotAnnounced)?;
                handshakes.push(quic_handshake(endpoint, config.clone(), remote, server_name, ALPN_LINK));
                next += LINK_REDIAL_STAGGER;
            }
            Some(done) = futures::StreamExt::next(&mut handshakes), if !handshakes.is_empty() => {
                match done {
                    Ok(connection) => break connection,
                    Err(error) if handshakes.is_empty() => return Err(error),
                    Err(_) => {}
                }
            }
        }
    };
    drop(handshakes);
    tokio::time::timeout(
        LINK_HANDSHAKE_TIMEOUT,
        hello_over(connection, identity, authority),
    )
    .await
    .map_err(|_| LinkError::TimedOut)?
}

pub async fn accept(
    connection: Connection,
    identity: &LinkIdentity,
    pending: &parking_lot::Mutex<PendingLinks>,
) -> Result<LinkConnection, LinkError> {
    let remote = connection.remote_address().ip().to_canonical();
    if !pending.lock().announced(remote, crate::clock::now()) {
        connection.close(
            MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE.into(),
            b"link not announced",
        );
        return Err(LinkError::NotAnnounced);
    }
    let handshake = async {
        let exporter = link_exporter(&connection)?;
        let (mut send, recv) = connection.accept_bi().await.map_err(LinkError::transport)?;
        let mut reader = FrameReader::new(recv);
        let hello = read_hello(&mut reader).await?;
        let authority = pending
            .lock()
            .get(&hello.node, crate::clock::now())
            .cloned()
            .ok_or(LinkError::NotAnnounced)?;
        if !authority.addresses.contains(&remote) {
            return Err(LinkError::NotAnnounced);
        }
        if hello.generation != authority.generation {
            return Err(LinkError::Proof);
        }
        let local = identity.node.as_ref();
        authority.verify(LinkRole::Dialler, local, &exporter, &hello.proof)?;
        let answer = identity.hello(
            authority.generation,
            authority.proof(LinkRole::Acceptor, local, &exporter)?,
        );
        let agreement = link_agree(&answer, &hello, &authority.peer)?;
        write_frame(&mut send, &LinkControl::Hello(answer)).await?;
        widen(&connection);
        Ok(LinkConnection {
            connection: connection.clone(),
            peer: Arc::clone(&authority.peer),
            role: LinkRole::Acceptor,
            agreement,
            node_send: Mutex::new(send),
            node_recv: Mutex::new(reader),
            room_opens: Mutex::new(()),
        })
    };
    match tokio::time::timeout(LINK_HANDSHAKE_TIMEOUT, handshake).await {
        Ok(Ok(link)) => Ok(link),
        Ok(Err(error)) => {
            connection.close(MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE.into(), b"link refused");
            Err(error)
        }
        Err(_) => {
            connection.close(
                MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE.into(),
                b"link handshake timed out",
            );
            Err(LinkError::TimedOut)
        }
    }
}

pub struct RoomStream {
    pub room_tag: u32,
    send: SendStream,
    recv: FrameReader,
    reads: PeerReads,
    roster: Option<(SendStream, FrameReader)>,
}

#[derive(Clone, Copy, Debug)]
struct PeerReads {
    peer_frames_with_limits: bool,
    pre_boundary_runs: bool,
}

async fn write_room_message(
    send: &mut SendStream,
    message: &RoomMessage,
    reads: PeerReads,
    after_roster: Option<u64>,
) -> Result<(), LinkError> {
    message.validate()?;
    let legacy_frames = !reads.peer_frames_with_limits && message.has_peer_frames();
    let legacy_runs = !reads.pre_boundary_runs && message.has_pre_boundary_runs();
    let mut legacy = None;
    if legacy_frames || legacy_runs {
        let mut downgraded = message.clone();
        if legacy_frames {
            downgraded.downgrade_for_legacy_link();
        }
        if legacy_runs {
            downgraded.drop_pre_boundary_runs();
        }
        legacy = Some(downgraded);
    }
    let message = legacy.unwrap_or_else(|| message.clone());
    match after_roster {
        Some(after_roster) => {
            write_frame(
                send,
                &RoomOrderedFrame {
                    after_roster,
                    message,
                },
            )
            .await
        }
        None => write_frame(send, &message).await,
    }
}

async fn read_room_message(
    recv: &mut FrameReader,
    ordered: bool,
) -> Result<Option<(u64, RoomMessage)>, LinkError> {
    if !ordered {
        let Some(message) = recv.next::<RoomMessage>().await? else {
            return Ok(None);
        };
        message.validate()?;
        return Ok(Some((0, message)));
    }
    let Some(frame) = recv.next::<RoomOrderedFrame>().await? else {
        return Ok(None);
    };
    frame.validate()?;
    Ok(Some((frame.after_roster, frame.message)))
}

impl RoomStream {
    pub async fn send(&mut self, message: &RoomMessage) -> Result<(), LinkError> {
        let ordered = self.roster.is_some().then_some(0);
        write_room_message(&mut self.send, message, self.reads, ordered).await
    }

    pub async fn recv(&mut self) -> Result<Option<RoomMessage>, LinkError> {
        let ordered = self.roster.is_some();
        Ok(read_room_message(&mut self.recv, ordered)
            .await?
            .map(|(_, message)| message))
    }

    pub fn finish(&mut self) {
        let _ = self.send.finish();
        if let Some((roster, _)) = &mut self.roster {
            let _ = roster.finish();
        }
    }

    pub fn split(self) -> (RoomSender, RoomReceiver) {
        let ordered = self.roster.is_some();
        let (roster_send, roster_recv) = self.roster.unzip();
        (
            RoomSender {
                room_tag: self.room_tag,
                send: self.send,
                reads: self.reads,
                ordered,
                roster: roster_send.map(|send| RoomRosterSender { send }),
            },
            RoomReceiver {
                room_tag: self.room_tag,
                recv: self.recv,
                ordered,
                roster: roster_recv.map(|recv| RoomRosterReceiver { recv }),
            },
        )
    }
}

#[derive(Debug)]
struct RoomProgress {
    pending: std::sync::atomic::AtomicUsize,
    moved: parking_lot::Mutex<Instant>,
    reported: std::sync::atomic::AtomicBool,
}

#[derive(Clone, Debug)]
pub struct RoomOutbound {
    sender: tokio::sync::mpsc::UnboundedSender<RoomMessage>,
    progress: Arc<RoomProgress>,
}

#[derive(Debug)]
pub struct RoomQueue {
    receiver: tokio::sync::mpsc::UnboundedReceiver<RoomMessage>,
    progress: Arc<RoomProgress>,
}

pub fn room_outbound() -> (RoomOutbound, RoomQueue) {
    let (sender, receiver) = tokio::sync::mpsc::unbounded_channel();
    let progress = Arc::new(RoomProgress {
        pending: std::sync::atomic::AtomicUsize::new(0),
        moved: parking_lot::Mutex::new(crate::clock::now()),
        reported: std::sync::atomic::AtomicBool::new(false),
    });
    (
        RoomOutbound {
            sender,
            progress: Arc::clone(&progress),
        },
        RoomQueue { receiver, progress },
    )
}

impl RoomOutbound {
    pub fn send(&self, message: RoomMessage) -> bool {
        let mut moved = self.progress.moved.lock();
        if self.sender.send(message).is_err() {
            return false;
        }
        if self
            .progress
            .pending
            .fetch_add(1, std::sync::atomic::Ordering::AcqRel)
            == 0
        {
            *moved = crate::clock::now();
        }
        true
    }

    pub fn is_open(&self) -> bool {
        !self.sender.is_closed()
    }

    pub fn pending(&self) -> usize {
        self.progress
            .pending
            .load(std::sync::atomic::Ordering::Acquire)
    }

    pub fn stalled(&self, now: Instant, after: Duration) -> bool {
        let moved = *self.progress.moved.lock();
        self.pending() > 0 && now.saturating_duration_since(moved) >= after
    }

    pub fn newly_stalled(&self, now: Instant, after: Duration) -> bool {
        self.stalled(now, after)
            && !self
                .progress
                .reported
                .swap(true, std::sync::atomic::Ordering::AcqRel)
    }
}

impl RoomQueue {
    pub async fn recv(&mut self) -> Option<RoomMessage> {
        self.receiver.recv().await
    }

    pub fn written(&self) {
        self.progress.written();
    }

    pub fn written_by(&self) -> RoomWritten {
        RoomWritten {
            progress: Arc::clone(&self.progress),
        }
    }
}

impl RoomProgress {
    fn written(&self) {
        let mut moved = self.moved.lock();
        self.pending
            .fetch_sub(1, std::sync::atomic::Ordering::AcqRel);
        *moved = crate::clock::now();
        self.reported
            .store(false, std::sync::atomic::Ordering::Release);
    }
}

pub struct RoomWritten {
    progress: Arc<RoomProgress>,
}

impl RoomWritten {
    pub fn written(&self) {
        self.progress.written();
    }
}

pub struct RoomSender {
    pub room_tag: u32,
    send: SendStream,
    reads: PeerReads,
    ordered: bool,
    roster: Option<RoomRosterSender>,
}

impl RoomSender {
    pub async fn send(&mut self, message: &RoomMessage) -> Result<(), LinkError> {
        self.send_after(0, message).await
    }

    pub async fn send_after(
        &mut self,
        after_roster: u64,
        message: &RoomMessage,
    ) -> Result<(), LinkError> {
        let ordered = self.ordered.then_some(after_roster);
        write_room_message(&mut self.send, message, self.reads, ordered).await
    }

    pub fn take_roster(&mut self) -> Option<RoomRosterSender> {
        self.roster.take()
    }

    pub fn finish(&mut self) {
        let _ = self.send.finish();
    }
}

pub struct RoomRosterSender {
    send: SendStream,
}

impl RoomRosterSender {
    pub async fn send(&mut self, message: &RoomMessage) -> Result<(), LinkError> {
        message.validate()?;
        if !message.is_membership() {
            return Err(LinkError::Transport(
                "the roster stream contains membership changes only".to_owned(),
            ));
        }
        write_frame(&mut self.send, message).await
    }

    pub fn finish(&mut self) {
        let _ = self.send.finish();
    }
}

pub struct RoomReceiver {
    pub room_tag: u32,
    recv: FrameReader,
    ordered: bool,
    roster: Option<RoomRosterReceiver>,
}

impl RoomReceiver {
    pub async fn recv(&mut self) -> Result<Option<RoomMessage>, LinkError> {
        Ok(self.recv_ordered().await?.map(|(_, message)| message))
    }

    pub async fn recv_ordered(&mut self) -> Result<Option<(u64, RoomMessage)>, LinkError> {
        read_room_message(&mut self.recv, self.ordered).await
    }

    pub fn take_roster(&mut self) -> Option<RoomRosterReceiver> {
        self.roster.take()
    }
}

pub struct RoomRosterReceiver {
    recv: FrameReader,
}

impl RoomRosterReceiver {
    pub async fn recv(&mut self) -> Result<Option<RoomMessage>, LinkError> {
        let Some(message) = self.recv.next::<RoomMessage>().await? else {
            return Ok(None);
        };
        message.validate()?;
        if !message.is_membership() {
            return Err(LinkError::Transport(
                "the roster stream contains membership changes only".to_owned(),
            ));
        }
        Ok(Some(message))
    }
}

#[derive(Debug)]
pub struct OpenedRoom {
    pub room: String,
    pub room_tag: u32,
    pub topology_epoch: u64,
    pub move_id: Option<String>,
    pub cross: bool,
}

pub enum LinkUni {
    Snapshot {
        header: LinkSnapshotHeader,
        bytes: Vec<u8>,
    },
    Keyframe {
        header: LinkKeyframeHeader,
        bytes: Vec<u8>,
    },
}

impl LinkConnection {
    pub fn peer(&self) -> &Arc<str> {
        &self.peer
    }

    pub const fn role(&self) -> LinkRole {
        self.role
    }

    pub fn agreement(&self) -> &LinkAgreement {
        &self.agreement
    }

    pub fn peer_frames_with_limits(&self) -> bool {
        self.agreement.has(LINK_FEATURE_PEER_FRAMES_WITH_LIMITS)
    }

    fn reads(&self) -> PeerReads {
        PeerReads {
            peer_frames_with_limits: self.peer_frames_with_limits(),
            pre_boundary_runs: self.agreement.has(LINK_FEATURE_PRE_BOUNDARY_RUN),
        }
    }

    pub fn connection(&self) -> &Connection {
        &self.connection
    }

    pub fn close(&self) {
        self.connection
            .close(MEDIA_SHUTDOWN_CLOSE_CODE.into(), b"link closed");
    }

    fn refuse_overloaded(&self) {
        self.connection
            .close(MEDIA_OVERLOAD_CLOSE_CODE.into(), b"link queue full");
    }

    pub async fn send_control(&self, control: &LinkControl) -> Result<(), LinkError> {
        control.validate()?;
        let mut send = self.node_send.lock().await;
        write_frame(&mut send, control).await
    }

    pub async fn recv_control(&self) -> Result<Option<LinkControl>, LinkError> {
        let mut reader = self.node_recv.lock().await;
        let Some(control) = reader.next::<LinkControl>().await? else {
            return Ok(None);
        };
        control.validate()?;
        Ok(Some(control))
    }

    pub async fn open_room(
        &self,
        room: &str,
        room_tag: u32,
        topology_epoch: u64,
        move_id: Option<String>,
        cross: bool,
    ) -> Result<RoomStream, LinkError> {
        if !self.agreement.has_room(room) {
            return Err(LinkError::RoomNotLinked);
        }
        let open = LinkControl::RoomOpen {
            room: room.to_owned(),
            room_tag,
            topology_epoch,
            move_id,
            cross,
        };
        open.validate()?;
        let opening = self.room_opens.lock().await;
        let (mut send, recv) = self
            .connection
            .open_bi()
            .await
            .map_err(LinkError::transport)?;
        write_frame(&mut send, &open).await?;
        let roster = if self.agreement.has(LINK_FEATURE_ROSTER_STREAM) {
            let (mut roster_send, roster_recv) = self
                .connection
                .open_bi()
                .await
                .map_err(LinkError::transport)?;
            let _ = roster_send.set_priority(ROSTER_STREAM_PRIORITY);
            write_frame(&mut roster_send, &open).await?;
            Some((roster_send, FrameReader::new(roster_recv)))
        } else {
            None
        };
        drop(opening);
        Ok(RoomStream {
            room_tag,
            send,
            recv: FrameReader::new(recv),
            reads: self.reads(),
            roster,
        })
    }

    pub async fn accept_room(&self) -> Result<(OpenedRoom, RoomStream), LinkError> {
        let (send, recv) = self
            .connection
            .accept_bi()
            .await
            .map_err(LinkError::transport)?;
        let mut reader = FrameReader::new(recv);
        let Some(control) = reader.next::<LinkControl>().await? else {
            return Err(LinkError::Transport(
                "room stream ended before it opened".to_owned(),
            ));
        };
        control.validate()?;
        let LinkControl::RoomOpen {
            room,
            room_tag,
            topology_epoch,
            move_id,
            cross,
        } = control
        else {
            return Err(LinkError::Transport(
                "a room stream must open with room_open".to_owned(),
            ));
        };
        if !self.agreement.has_room(&room) {
            return Err(LinkError::RoomNotLinked);
        }
        let roster = if self.agreement.has(LINK_FEATURE_ROSTER_STREAM) {
            Some(self.accept_room_roster(room_tag).await?)
        } else {
            None
        };
        Ok((
            OpenedRoom {
                room,
                room_tag,
                topology_epoch,
                move_id,
                cross,
            },
            RoomStream {
                room_tag,
                send,
                recv: reader,
                reads: self.reads(),
                roster,
            },
        ))
    }

    async fn accept_room_roster(
        &self,
        room_tag: u32,
    ) -> Result<(SendStream, FrameReader), LinkError> {
        let (send, recv) = self
            .connection
            .accept_bi()
            .await
            .map_err(LinkError::transport)?;
        let mut reader = FrameReader::new(recv);
        let Some(control) = reader.next::<LinkControl>().await? else {
            return Err(LinkError::Transport(
                "roster stream ended before it opened".to_owned(),
            ));
        };
        control.validate()?;
        let LinkControl::RoomOpen {
            room_tag: roster_tag,
            ..
        } = control
        else {
            return Err(LinkError::Transport(
                "a roster stream must open with room_open".to_owned(),
            ));
        };
        if roster_tag != room_tag {
            return Err(LinkError::Transport(
                "a roster stream must follow its room stream".to_owned(),
            ));
        }
        let _ = send.set_priority(ROSTER_STREAM_PRIORITY);
        Ok((send, reader))
    }

    pub fn send_media(
        &self,
        room_tag: u32,
        kind: LinkDatagramKind,
        alternate: bool,
        payload: &[u8],
    ) -> Result<(), LinkError> {
        let datagram = LinkDatagramHeader {
            kind,
            alternate,
            room_tag,
        }
        .encode(payload)?;
        self.connection
            .send_datagram(Bytes::from(datagram))
            .map_err(LinkError::transport)
    }

    pub async fn recv_media(&self) -> Result<(LinkDatagramHeader, Bytes), LinkError> {
        let datagram = self
            .connection
            .read_datagram()
            .await
            .map_err(LinkError::transport)?;
        let (header, payload) = LinkDatagramHeader::decode(&datagram)?;
        let offset = datagram.len() - payload.len();
        Ok((header, datagram.slice(offset..)))
    }

    pub async fn send_snapshot(
        &self,
        room_tag: u32,
        schema: u16,
        bytes: &[u8],
    ) -> Result<(), LinkError> {
        let header = LinkSnapshotHeader {
            room_tag,
            schema,
            len: bytes.len() as u64,
        };
        let encoded = header.encode();
        LinkSnapshotHeader::decode(&encoded)?;
        let mut send = self
            .connection
            .open_uni()
            .await
            .map_err(LinkError::transport)?;
        send.write_all(&encoded)
            .await
            .map_err(LinkError::transport)?;
        send.write_all(bytes).await.map_err(LinkError::transport)?;
        send.finish().map_err(LinkError::transport)
    }

    pub async fn send_keyframe(
        &self,
        header: LinkKeyframeHeader,
        bytes: &[u8],
    ) -> Result<(), LinkError> {
        self.write_keyframe(header, bytes).await.map(drop)
    }

    pub async fn deliver_keyframe(
        &self,
        header: LinkKeyframeHeader,
        bytes: &[u8],
    ) -> Result<(), LinkError> {
        let send = self.write_keyframe(header, bytes).await?;
        match send.stopped().await.map_err(LinkError::transport)? {
            None => Ok(()),
            Some(code) => Err(LinkError::Transport(format!(
                "the peer stopped the keyframe stream with code {code}"
            ))),
        }
    }

    async fn write_keyframe(
        &self,
        header: LinkKeyframeHeader,
        bytes: &[u8],
    ) -> Result<quinn::SendStream, LinkError> {
        let encoded = header.encode();
        LinkKeyframeHeader::decode(&encoded)?;
        let mut send = self
            .connection
            .open_uni()
            .await
            .map_err(LinkError::transport)?;
        send.write_all(&encoded)
            .await
            .map_err(LinkError::transport)?;
        send.write_all(bytes).await.map_err(LinkError::transport)?;
        send.finish().map_err(LinkError::transport)?;
        Ok(send)
    }

    pub async fn accept_uni(&self) -> Result<LinkUni, LinkError> {
        read_uni(self.accept_uni_stream().await?).await
    }

    pub async fn accept_uni_stream(&self) -> Result<quinn::RecvStream, LinkError> {
        self.connection
            .accept_uni()
            .await
            .map_err(LinkError::transport)
    }
}

async fn read_rest(recv: &mut quinn::RecvStream, limit: usize) -> Result<Vec<u8>, LinkError> {
    let mut bytes = Vec::new();
    while let Some(chunk) = recv
        .read_chunk(READ_CHUNK_BYTES, true)
        .await
        .map_err(LinkError::transport)?
    {
        if bytes.len() + chunk.bytes.len() > limit {
            return Err(LinkError::Transport("link stream too long".to_owned()));
        }
        bytes.extend_from_slice(&chunk.bytes);
    }
    Ok(bytes)
}

pub async fn read_uni(mut recv: quinn::RecvStream) -> Result<LinkUni, LinkError> {
    let mut kind = [0u8; 1];
    recv.read_exact(&mut kind)
        .await
        .map_err(LinkError::transport)?;
    match kind[0] {
        LINK_STREAM_SNAPSHOT => {
            let mut header = [0u8; LINK_SNAPSHOT_HEADER_BYTES];
            header[0] = kind[0];
            recv.read_exact(&mut header[1..])
                .await
                .map_err(LinkError::transport)?;
            let header = LinkSnapshotHeader::decode(&header)?;
            let limit = usize::try_from(header.len.min(LINK_SNAPSHOT_BYTES_MAX))
                .expect("the snapshot bound fits usize");
            let bytes = read_rest(&mut recv, limit).await?;
            if bytes.len() as u64 != header.len {
                return Err(LinkError::Transport("snapshot length mismatch".to_owned()));
            }
            Ok(LinkUni::Snapshot { header, bytes })
        }
        LINK_STREAM_KEYFRAME => {
            let mut header = [0u8; LINK_KEYFRAME_HEADER_BYTES];
            header[0] = kind[0];
            recv.read_exact(&mut header[1..])
                .await
                .map_err(LinkError::transport)?;
            let header = LinkKeyframeHeader::decode(&header)?;
            let bytes = read_rest(
                &mut recv,
                fluxer_voice_protocol::media_contract::KEYFRAME_STREAM_LEN_MAX,
            )
            .await?;
            Ok(LinkUni::Keyframe { header, bytes })
        }
        _ => Err(LinkError::Transport("unknown link stream kind".to_owned())),
    }
}

pub trait LocalPins: Send + Sync {
    fn link_pins(&self) -> Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>;
}

pub struct LinkDesk {
    identity: LinkIdentity,
    pending: parking_lot::Mutex<PendingLinks>,
    established: tokio::sync::mpsc::Sender<LinkConnection>,
    media: Arc<super::link_media::LinkMedia>,
    local_pins: std::sync::OnceLock<std::sync::Weak<dyn LocalPins>>,
}

impl std::fmt::Debug for LinkDesk {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkDesk")
            .field("node", &self.identity.node)
            .finish_non_exhaustive()
    }
}

pub const LINK_ESTABLISHED_QUEUE: usize = 64;

impl LinkDesk {
    pub fn new(identity: LinkIdentity) -> (Arc<Self>, tokio::sync::mpsc::Receiver<LinkConnection>) {
        let (established, receiver) = tokio::sync::mpsc::channel(LINK_ESTABLISHED_QUEUE);
        (
            Arc::new(Self {
                identity,
                pending: parking_lot::Mutex::new(PendingLinks::new()),
                established,
                media: Arc::new(super::link_media::LinkMedia::new()),
                local_pins: std::sync::OnceLock::new(),
            }),
            receiver,
        )
    }

    pub fn attach_local_pins(&self, pins: std::sync::Weak<dyn LocalPins>) {
        let _ = self.local_pins.set(pins);
    }

    pub fn local_pins(&self) -> Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]> {
        self.local_pins
            .get()
            .and_then(std::sync::Weak::upgrade)
            .map(|pins| pins.link_pins())
            .unwrap_or_default()
    }

    pub fn identity(&self) -> &LinkIdentity {
        &self.identity
    }

    pub fn media(&self) -> &Arc<super::link_media::LinkMedia> {
        &self.media
    }

    pub fn pending(&self) -> &parking_lot::Mutex<PendingLinks> {
        &self.pending
    }

    pub fn announce(&self, authority: LinkAuthority) {
        self.pending.lock().announce(authority);
    }

    pub fn revoke(&self, peer: &str) {
        self.pending.lock().revoke(peer);
    }

    pub fn announced(&self, ip: IpAddr) -> bool {
        let now = crate::clock::now();
        let mut pending = self.pending.lock();
        pending.purge(now);
        pending.announced(ip, now)
    }

    pub fn incoming(&self, ip: IpAddr, address_validated: bool) -> IncomingLink {
        let now = crate::clock::now();
        let mut pending = self.pending.lock();
        pending.purge(now);
        pending.incoming(ip, address_validated, now)
    }

    pub async fn accept(&self, connection: Connection) -> bool {
        match accept(connection, &self.identity, &self.pending).await {
            Ok(link) => {
                let peer = Arc::clone(link.peer());
                match self.established.try_send(link) {
                    Ok(()) => true,
                    Err(error) => {
                        tracing::warn!(%peer, "link established but no room for it");
                        error.into_inner().refuse_overloaded();
                        false
                    }
                }
            }
            Err(error) => {
                tracing::debug!(%error, "link refused");
                false
            }
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum KeepaliveAction {
    Idle,
    SendHeartbeat(u64),
    Lapsed,
}

#[derive(Debug)]
pub struct Keepalive {
    last_heard: Instant,
    next_heartbeat: Instant,
    seq: u64,
    in_flight: Option<(u64, Instant)>,
}

impl Keepalive {
    pub fn new(now: Instant) -> Self {
        Self {
            last_heard: now,
            next_heartbeat: now,
            seq: 0,
            in_flight: None,
        }
    }

    pub fn sent(&mut self, seq: u64, now: Instant) {
        if seq == self.seq {
            self.in_flight = Some((seq, now));
        }
    }

    pub fn acknowledged(&mut self, seq: u64, now: Instant) -> Option<Duration> {
        let (sent_seq, sent_at) = self.in_flight?;
        if sent_seq != seq {
            return None;
        }
        self.in_flight = None;
        now.checked_duration_since(sent_at)
    }

    pub fn heard(&mut self, now: Instant) {
        self.last_heard = self.last_heard.max(now);
    }

    pub fn poll(&mut self, now: Instant) -> KeepaliveAction {
        if now.saturating_duration_since(self.last_heard) >= LINK_LEASE {
            return KeepaliveAction::Lapsed;
        }
        if now < self.next_heartbeat {
            return KeepaliveAction::Idle;
        }
        self.seq += 1;
        self.next_heartbeat = now + LINK_HEARTBEAT;
        KeepaliveAction::SendHeartbeat(self.seq)
    }

    pub fn silent_for(&self, now: Instant) -> Duration {
        now.saturating_duration_since(self.last_heard)
    }

    pub fn deadline(&self) -> Instant {
        self.next_heartbeat.min(self.last_heard + LINK_LEASE)
    }
}

pub const LINK_METER_WINDOW: Duration = Duration::from_secs(1);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct LinkCount {
    pub tx_bytes: u64,
    pub rx_bytes: u64,
    pub sent_packets: u64,
    pub lost_packets: u64,
}

impl LinkCount {
    pub fn of(stats: &quinn::ConnectionStats) -> Self {
        Self {
            tx_bytes: stats.udp_tx.bytes,
            rx_bytes: stats.udp_rx.bytes,
            sent_packets: stats.path.sent_packets,
            lost_packets: stats.path.lost_packets,
        }
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct LinkRates {
    pub send_bps: u64,
    pub receive_bps: u64,
    pub loss_permille: u16,
}

#[derive(Debug, Default)]
pub struct LinkMeter {
    last: Option<(Instant, LinkCount)>,
    rates: LinkRates,
}

impl LinkMeter {
    pub fn sample(&mut self, now: Instant, count: LinkCount) -> LinkRates {
        let Some((at, last)) = self.last else {
            self.last = Some((now, count));
            return self.rates;
        };
        let elapsed = now.saturating_duration_since(at);
        if elapsed < LINK_METER_WINDOW {
            return self.rates;
        }
        let elapsed_ms = u64::try_from(elapsed.as_millis()).unwrap_or(u64::MAX);
        let bps = |now: u64, then: u64| now.saturating_sub(then).saturating_mul(8_000) / elapsed_ms;
        let sent = count.sent_packets.saturating_sub(last.sent_packets);
        let lost = count.lost_packets.saturating_sub(last.lost_packets);
        self.rates = LinkRates {
            send_bps: bps(count.tx_bytes, last.tx_bytes),
            receive_bps: bps(count.rx_bytes, last.rx_bytes),
            loss_permille: lost
                .saturating_mul(1_000)
                .checked_div(sent)
                .map_or(0, |permille| {
                    u16::try_from(permille.min(1_000)).unwrap_or(1_000)
                }),
        };
        self.last = Some((now, count));
        self.rates
    }
}

pub const LINK_RELINK_SPACING: Duration =
    Duration::from_millis(LINK_RELINK_WINDOW_MS as u64 / LINK_RELINK_ATTEMPTS as u64);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct RelinkAttempt {
    pub at: Instant,
    pub deadline: Instant,
}

#[derive(Debug, Default)]
pub struct RelinkBudget {
    started: Option<Instant>,
    attempts: u8,
}

impl RelinkBudget {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn next_attempt(&mut self, now: Instant) -> Option<RelinkAttempt> {
        let started = *self.started.get_or_insert(now);
        if self.attempts >= LINK_RELINK_ATTEMPTS {
            return None;
        }
        let slot = started + LINK_RELINK_SPACING * u32::from(self.attempts);
        let deadline = slot + LINK_RELINK_SPACING;
        let at = slot.max(now);
        if at >= started + LINK_RELINK_WINDOW {
            return None;
        }
        self.attempts += 1;
        Some(RelinkAttempt { at, deadline })
    }
}

pub fn host_of(address: &str) -> &str {
    let host = address.rsplit_once(':').map_or(address, |(host, _)| host);
    host.strip_prefix('[')
        .and_then(|inner| inner.strip_suffix(']'))
        .unwrap_or(host)
}

pub async fn dial_resolved(
    endpoint: &quinn::Endpoint,
    identity: &LinkIdentity,
    authority: &LinkAuthority,
    alpn: &[u8],
) -> Result<LinkConnection, LinkError> {
    let local = endpoint.local_addr().map_err(LinkError::transport)?;
    let resolved = tokio::net::lookup_host(authority.address.as_str())
        .await
        .map_err(LinkError::transport)?;
    dial_first(
        endpoint,
        identity,
        authority,
        dial_candidates(local, authority, resolved),
        alpn,
    )
    .await
}

async fn dial_first(
    endpoint: &quinn::Endpoint,
    identity: &LinkIdentity,
    authority: &LinkAuthority,
    candidates: Vec<SocketAddr>,
    alpn: &[u8],
) -> Result<LinkConnection, LinkError> {
    let server_name = host_of(&authority.address);
    let mut attempts: futures::stream::FuturesUnordered<_> = candidates
        .into_iter()
        .zip(0u32..)
        .map(|(remote, turn)| async move {
            tokio::time::sleep(LINK_DIAL_STAGGER * turn).await;
            dial_over(endpoint, identity, authority, remote, server_name, alpn).await
        })
        .collect();
    let mut last = LinkError::NotAnnounced;
    while let Some(attempt) = futures::StreamExt::next(&mut attempts).await {
        match attempt {
            Ok(link) => return Ok(link),
            Err(error) => last = error,
        }
    }
    Err(last)
}

fn dial_candidates(
    local: SocketAddr,
    authority: &LinkAuthority,
    resolved: impl IntoIterator<Item = SocketAddr>,
) -> Vec<SocketAddr> {
    let reachable = |remote: &SocketAddr| match local.ip() {
        IpAddr::V4(_) => remote.ip().to_canonical().is_ipv4(),
        IpAddr::V6(ip) if ip.is_unspecified() => true,
        IpAddr::V6(_) => remote.is_ipv6() && remote.ip().to_canonical().is_ipv6(),
    };
    let mut first = Vec::new();
    let mut second = Vec::new();
    let mut lead = None;
    for remote in resolved {
        if !authority.addresses.contains(&remote.ip().to_canonical()) || !reachable(&remote) {
            continue;
        }
        if first.contains(&remote) || second.contains(&remote) {
            continue;
        }
        let family = remote.ip().to_canonical().is_ipv4();
        if *lead.get_or_insert(family) == family {
            first.push(remote);
        } else {
            second.push(remote);
        }
    }
    let mut ordered = Vec::with_capacity(first.len() + second.len());
    let mut first = first.into_iter();
    let mut second = second.into_iter();
    loop {
        match (first.next(), second.next()) {
            (None, None) => return ordered,
            (one, other) => ordered.extend(one.into_iter().chain(other)),
        }
    }
}

pub async fn resolve_grant_addresses(address: &str) -> Result<Vec<IpAddr>, LinkError> {
    let resolved = tokio::net::lookup_host(address)
        .await
        .map_err(LinkError::transport)?;
    let mut addresses: Vec<IpAddr> = resolved
        .map(|address| address.ip().to_canonical())
        .collect();
    addresses.sort();
    addresses.dedup();
    if addresses.is_empty() {
        return Err(LinkError::Grant("address"));
    }
    Ok(addresses)
}
