// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::net::{IpAddr, SocketAddr};
use std::time::{Duration, Instant};

use fluxer_voice_protocol::direct::{
    VOICE_DIRECT_PAIRS_MAX, VOICE_DIRECT_TURN_CHANNEL_DATA_HEADER_LEN,
    VOICE_DIRECT_TURN_CHANNEL_REFRESH_S, VOICE_DIRECT_TURN_CLOSE_MS, VOICE_DIRECT_TURN_LIFETIME_S,
    VOICE_DIRECT_TURN_PERMISSION_REFRESH_S, VOICE_DIRECT_TURN_REFRESH_BEFORE_S,
};
use zeroize::Zeroizing;

use super::stun::{
    ATTR_ALTERNATE_SERVER, ATTR_DATA, ATTR_LIFETIME, ATTR_NONCE, ATTR_REALM, ATTR_USERNAME,
    ATTR_XOR_MAPPED_ADDRESS, ATTR_XOR_PEER_ADDRESS, ATTR_XOR_RELAYED_ADDRESS, Class,
    ERROR_ADDRESS_FAMILY_NOT_SUPPORTED, ERROR_ALLOCATION_MISMATCH, ERROR_ALLOCATION_QUOTA,
    ERROR_INSUFFICIENT_CAPACITY, ERROR_STALE_NONCE, ERROR_TRY_ALTERNATE, ERROR_UNAUTHORIZED,
    METHOD_ALLOCATE, METHOD_CHANNEL_BIND, METHOD_CREATE_PERMISSION, METHOD_DATA, METHOD_REFRESH,
    METHOD_SEND, Message, MessageBuilder, NONCE_BYTES_MAX, REALM_BYTES_MAX, Retransmit,
    TransactionTimer, Transactions, long_term_key, new_transaction_id,
};

pub const CHANNEL_MIN: u16 = 0x4000;
pub const CHANNEL_MAX: u16 = 0x4FFF;
pub const CHANNELS_MAX: usize = VOICE_DIRECT_PAIRS_MAX;
pub const PERMISSIONS_MAX: usize = VOICE_DIRECT_PAIRS_MAX;
pub const LIFETIME_MIN_S: u32 = 2;
pub const LIFETIME_MAX_S: u32 = 3_600;
pub const TRANSACTIONS_MAX: usize = PERMISSIONS_MAX + CHANNELS_MAX + 2;
pub const RELAYED_ADDRESSES_MAX: usize = 2;

const _: () = assert!(TRANSACTIONS_MAX <= super::stun::TRANSACTIONS_MAX);

const LIFETIME: u32 = VOICE_DIRECT_TURN_LIFETIME_S;
const REFRESH_BEFORE: Duration = Duration::from_secs(VOICE_DIRECT_TURN_REFRESH_BEFORE_S as u64);
const PERMISSION_REFRESH: Duration =
    Duration::from_secs(VOICE_DIRECT_TURN_PERMISSION_REFRESH_S as u64);
const CHANNEL_REFRESH: Duration = Duration::from_secs(VOICE_DIRECT_TURN_CHANNEL_REFRESH_S as u64);
const CLOSE_BOUND: Duration = Duration::from_millis(VOICE_DIRECT_TURN_CLOSE_MS as u64);
const HEADER: usize = VOICE_DIRECT_TURN_CHANNEL_DATA_HEADER_LEN;

fn refresh_after(granted: Option<u32>) -> Duration {
    let lifetime = Duration::from_secs(u64::from(
        granted
            .unwrap_or(LIFETIME)
            .clamp(LIFETIME_MIN_S, LIFETIME_MAX_S),
    ));
    lifetime - REFRESH_BEFORE.min(lifetime / 2)
}

pub struct TurnCredentials {
    pub username: String,
    pub password: Zeroizing<String>,
}

impl std::fmt::Debug for TurnCredentials {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("TurnCredentials(..)")
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TurnUnavailable {
    Quota,
    Capacity,
    Unauthorized,
    Refused,
    Timeout,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TurnEvent {
    AllocationReady {
        relayed: Vec<SocketAddr>,
        mapped: Option<SocketAddr>,
    },
    AllocationLost,
    AllocationMismatch,
    PermissionFailed {
        ip: IpAddr,
    },
    Unavailable(TurnUnavailable),
    Released,
}

pub enum TurnInput<'a> {
    Handled,
    Peer { peer: SocketAddr, payload: &'a [u8] },
    Ignored,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Request {
    Allocate { additional_family: bool },
    Refresh { lifetime: u32 },
    Permission { ip: IpAddr },
    Bind { peer: SocketAddr, channel: u16 },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Tag {
    request: Request,
    authenticated: bool,
    stale_retried: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum State {
    Idle,
    Allocating,
    Ready { refresh_at: Instant },
    Closing { deadline: Instant },
    Released,
    Failed,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Install {
    Pending,
    Installed { refresh_at: Instant },
}

struct Permission {
    ip: IpAddr,
    install: Install,
}

struct Channel {
    peer: SocketAddr,
    number: u16,
    install: Install,
}

struct Auth {
    realm: String,
    nonce: String,
    key: Zeroizing<[u8; 16]>,
}

pub struct TurnClient {
    origin: SocketAddr,
    server: SocketAddr,
    credentials: TurnCredentials,
    auth: Option<Auth>,
    state: State,
    transactions: Transactions<Tag>,
    permissions: Vec<Permission>,
    channels: Vec<Channel>,
    next_channel: u16,
    relayed: Vec<SocketAddr>,
    mapped: Option<SocketAddr>,
    outbox: VecDeque<Vec<u8>>,
    events: VecDeque<TurnEvent>,
    alternate_used: bool,
}

impl std::fmt::Debug for TurnClient {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("TurnClient")
            .field("state", &self.state)
            .field("permissions", &self.permissions.len())
            .field("channels", &self.channels.len())
            .finish_non_exhaustive()
    }
}

impl TurnClient {
    #[must_use]
    pub fn new(server: SocketAddr, credentials: TurnCredentials) -> Self {
        Self {
            origin: server,
            server,
            credentials,
            auth: None,
            state: State::Idle,
            transactions: Transactions::new(TRANSACTIONS_MAX),
            permissions: Vec::with_capacity(PERMISSIONS_MAX),
            channels: Vec::with_capacity(CHANNELS_MAX),
            next_channel: CHANNEL_MIN,
            relayed: Vec::with_capacity(RELAYED_ADDRESSES_MAX),
            mapped: None,
            outbox: VecDeque::new(),
            events: VecDeque::new(),
            alternate_used: false,
        }
    }

    #[must_use]
    pub fn server(&self) -> SocketAddr {
        self.server
    }

    #[must_use]
    pub fn origin(&self) -> SocketAddr {
        self.origin
    }

    #[must_use]
    pub fn relayed(&self) -> &[SocketAddr] {
        &self.relayed
    }

    #[must_use]
    pub fn relayed_for(&self, peer: SocketAddr) -> Option<SocketAddr> {
        self.relayed
            .iter()
            .copied()
            .find(|relayed| relayed.is_ipv4() == peer.is_ipv4())
    }

    #[must_use]
    pub fn mapped(&self) -> Option<SocketAddr> {
        self.mapped
    }

    #[must_use]
    pub fn ready(&self) -> bool {
        matches!(self.state, State::Ready { .. })
    }

    #[must_use]
    pub fn finished(&self) -> bool {
        matches!(self.state, State::Released | State::Failed)
    }

    #[must_use]
    pub fn pending(&self) -> bool {
        matches!(self.state, State::Idle | State::Allocating)
    }

    pub fn allocate(&mut self, now: Instant) {
        if self.state != State::Idle {
            return;
        }
        self.state = State::Allocating;
        self.send_request(
            now,
            Request::Allocate {
                additional_family: true,
            },
            false,
        );
    }

    pub fn ensure_permission(&mut self, now: Instant, ip: IpAddr) -> bool {
        if !self.ready() {
            return false;
        }
        if self
            .permissions
            .iter()
            .any(|permission| permission.ip == ip)
        {
            return true;
        }
        if self.permissions.len() >= PERMISSIONS_MAX {
            return false;
        }
        self.permissions.push(Permission {
            ip,
            install: Install::Pending,
        });
        self.send_request(now, Request::Permission { ip }, false);
        true
    }

    pub fn bind_channel(&mut self, now: Instant, peer: SocketAddr) -> bool {
        if !self.ready() || self.relayed_for(peer).is_none() {
            return false;
        }
        if self.channels.iter().any(|channel| channel.peer == peer) {
            return true;
        }
        if self.channels.len() >= CHANNELS_MAX || self.next_channel > CHANNEL_MAX {
            return false;
        }
        let number = self.next_channel;
        self.next_channel += 1;
        self.channels.push(Channel {
            peer,
            number,
            install: Install::Pending,
        });
        self.send_request(
            now,
            Request::Bind {
                peer,
                channel: number,
            },
            false,
        );
        true
    }

    #[must_use]
    pub fn bound_channel(&self, peer: SocketAddr) -> Option<u16> {
        self.channels
            .iter()
            .find(|channel| {
                channel.peer == peer && matches!(channel.install, Install::Installed { .. })
            })
            .map(|channel| channel.number)
    }

    pub fn channels(&self, mut visit: impl FnMut(u16, SocketAddr)) {
        for channel in &self.channels {
            visit(channel.number, channel.peer);
        }
    }

    #[must_use]
    pub fn send_indication(&self, peer: SocketAddr, payload: &[u8]) -> Option<Vec<u8>> {
        if !self.ready()
            || !self.permissions.iter().any(|permission| {
                permission.ip == peer.ip()
                    && matches!(permission.install, Install::Installed { .. })
            })
        {
            return None;
        }
        let mut builder = MessageBuilder::new(Class::Indication, METHOD_SEND, new_transaction_id());
        builder
            .xor_address(ATTR_XOR_PEER_ADDRESS, peer)
            .attr(ATTR_DATA, payload);
        Some(builder.finish())
    }

    #[must_use]
    pub fn permission_installed(&self, ip: IpAddr) -> bool {
        self.permissions.iter().any(|permission| {
            permission.ip == ip && matches!(permission.install, Install::Installed { .. })
        })
    }

    pub fn close(&mut self, now: Instant) {
        match self.state {
            State::Ready { .. } => {
                self.transactions.clear();
                self.permissions.clear();
                self.channels.clear();
                self.state = State::Closing {
                    deadline: now + CLOSE_BOUND,
                };
                self.send_request(now, Request::Refresh { lifetime: 0 }, false);
            }
            State::Idle | State::Allocating => {
                self.transactions.clear();
                self.release();
            }
            State::Closing { .. } | State::Released | State::Failed => {}
        }
    }

    fn release(&mut self) {
        self.state = State::Released;
        self.permissions.clear();
        self.channels.clear();
        self.relayed.clear();
        self.transactions.clear();
        self.events.push_back(TurnEvent::Released);
    }

    fn fail(&mut self, event: TurnEvent) {
        self.state = State::Failed;
        self.transactions.clear();
        self.permissions.clear();
        self.channels.clear();
        self.relayed.clear();
        self.events.push_back(event);
    }

    #[must_use]
    pub fn poll_transmit(&mut self) -> Option<Vec<u8>> {
        self.outbox.pop_front()
    }

    #[must_use]
    pub fn poll_event(&mut self) -> Option<TurnEvent> {
        self.events.pop_front()
    }

    #[must_use]
    pub fn poll_timeout(&self) -> Option<Instant> {
        let mut next = self.transactions.next_deadline();
        let mut consider = |at: Instant| {
            next = Some(next.map_or(at, |current: Instant| current.min(at)));
        };
        match self.state {
            State::Ready { refresh_at } => consider(refresh_at),
            State::Closing { deadline } => consider(deadline),
            _ => {}
        }
        if self.ready() {
            for permission in &self.permissions {
                if let Install::Installed { refresh_at } = permission.install {
                    consider(refresh_at);
                }
            }
            for channel in &self.channels {
                if let Install::Installed { refresh_at } = channel.install {
                    consider(refresh_at);
                }
            }
        }
        next
    }

    pub fn handle_timeout(&mut self, now: Instant) {
        if let State::Closing { deadline } = self.state
            && now >= deadline
        {
            self.release();
            return;
        }
        while let Some(timer) = self.transactions.poll(now) {
            match timer {
                TransactionTimer::Retransmit { bytes, .. } => self.outbox.push_back(bytes),
                TransactionTimer::Expired { tag } => self.on_expired(tag),
            }
            if self.finished() {
                return;
            }
        }
        let State::Ready { refresh_at } = self.state else {
            return;
        };
        if now >= refresh_at && !self.refresh_pending() {
            self.state = State::Ready {
                refresh_at: now + REFRESH_BEFORE,
            };
            self.send_request(now, Request::Refresh { lifetime: LIFETIME }, false);
        }
        let due: Vec<IpAddr> = self
            .permissions
            .iter_mut()
            .filter_map(|permission| match permission.install {
                Install::Installed { refresh_at } if now >= refresh_at => {
                    permission.install = Install::Installed {
                        refresh_at: now + PERMISSION_REFRESH,
                    };
                    Some(permission.ip)
                }
                _ => None,
            })
            .collect();
        for ip in due {
            self.send_request(now, Request::Permission { ip }, false);
        }
        let due: Vec<(SocketAddr, u16)> = self
            .channels
            .iter_mut()
            .filter_map(|channel| match channel.install {
                Install::Installed { refresh_at } if now >= refresh_at => {
                    channel.install = Install::Installed {
                        refresh_at: now + CHANNEL_REFRESH,
                    };
                    Some((channel.peer, channel.number))
                }
                _ => None,
            })
            .collect();
        for (peer, channel) in due {
            self.send_request(now, Request::Bind { peer, channel }, false);
        }
    }

    fn refresh_pending(&self) -> bool {
        self.transactions
            .iter()
            .any(|transaction| matches!(transaction.tag.request, Request::Refresh { .. }))
    }

    fn on_expired(&mut self, tag: Tag) {
        match tag.request {
            Request::Allocate { .. } => self.fail(TurnEvent::Unavailable(TurnUnavailable::Timeout)),
            Request::Refresh { lifetime: 0 } => self.release(),
            Request::Refresh { .. } => self.fail(TurnEvent::AllocationLost),
            Request::Permission { ip } => self.permission_failed(ip),
            Request::Bind { peer, .. } => {
                self.channels.retain(|channel| channel.peer != peer);
                self.permission_failed(peer.ip());
            }
        }
    }

    fn permission_failed(&mut self, ip: IpAddr) {
        self.permissions.retain(|permission| permission.ip != ip);
        self.channels.retain(|channel| channel.peer.ip() != ip);
        self.events.push_back(TurnEvent::PermissionFailed { ip });
    }

    fn send_request(&mut self, now: Instant, request: Request, stale_retried: bool) {
        let (method, authenticated) = match request {
            Request::Allocate { .. } => (METHOD_ALLOCATE, self.auth.is_some()),
            Request::Refresh { .. } => (METHOD_REFRESH, true),
            Request::Permission { .. } => (METHOD_CREATE_PERMISSION, true),
            Request::Bind { .. } => (METHOD_CHANNEL_BIND, true),
        };
        let id = new_transaction_id();
        let mut builder = MessageBuilder::new(Class::Request, method, id);
        match request {
            Request::Allocate { additional_family } => {
                builder
                    .requested_transport_udp()
                    .u32_attr(ATTR_LIFETIME, LIFETIME);
                if additional_family {
                    builder.additional_family_ipv6();
                }
            }
            Request::Refresh { lifetime } => {
                builder.u32_attr(ATTR_LIFETIME, lifetime);
            }
            Request::Permission { ip } => {
                builder.xor_address(ATTR_XOR_PEER_ADDRESS, SocketAddr::new(ip, 0));
            }
            Request::Bind { peer, channel } => {
                builder
                    .channel_number(channel)
                    .xor_address(ATTR_XOR_PEER_ADDRESS, peer);
            }
        }
        if authenticated {
            let Some(auth) = self.auth.as_ref() else {
                return;
            };
            builder
                .attr(ATTR_USERNAME, self.credentials.username.as_bytes())
                .attr(ATTR_REALM, auth.realm.as_bytes())
                .attr(ATTR_NONCE, auth.nonce.as_bytes())
                .integrity(&auth.key[..]);
        }
        let bytes = builder.finish();
        let tag = Tag {
            request,
            authenticated,
            stale_retried,
        };
        if self
            .transactions
            .start(now, id, self.server, bytes.clone(), Retransmit::TURN, tag)
        {
            self.outbox.push_back(bytes);
        } else {
            self.on_expired(tag);
        }
    }

    pub fn handle_input<'a>(
        &mut self,
        now: Instant,
        from: SocketAddr,
        bytes: &'a [u8],
    ) -> TurnInput<'a> {
        if from != self.server || self.finished() {
            return TurnInput::Ignored;
        }
        if let Some(first) = bytes.first()
            && (0x40..=0x4F).contains(first)
        {
            return self.channel_data(bytes);
        }
        let Ok(message) = Message::parse(bytes) else {
            return TurnInput::Ignored;
        };
        match message.class {
            Class::Indication if message.method == METHOD_DATA => {
                let (Some(peer), Some(payload)) = (
                    message.xor_address(ATTR_XOR_PEER_ADDRESS),
                    message.get(ATTR_DATA),
                ) else {
                    return TurnInput::Handled;
                };
                if !self.permission_installed(peer.ip()) {
                    return TurnInput::Handled;
                }
                TurnInput::Peer { peer, payload }
            }
            Class::Success | Class::Error => {
                let Some(tag) = self
                    .transactions
                    .get(&message.transaction_id)
                    .map(|transaction| transaction.tag)
                else {
                    return TurnInput::Ignored;
                };
                if tag.authenticated && message.class == Class::Success {
                    let verified = self
                        .auth
                        .as_ref()
                        .is_some_and(|auth| message.verify_integrity(&auth.key[..]));
                    if !verified {
                        return TurnInput::Handled;
                    }
                }
                self.transactions.take(&message.transaction_id);
                if message.class == Class::Success {
                    self.on_success(now, tag, &message);
                } else {
                    self.on_error(now, tag, &message);
                }
                TurnInput::Handled
            }
            _ => TurnInput::Handled,
        }
    }

    fn channel_data<'a>(&self, bytes: &'a [u8]) -> TurnInput<'a> {
        if bytes.len() < HEADER {
            return TurnInput::Ignored;
        }
        let number = u16::from_be_bytes([bytes[0], bytes[1]]);
        let len = usize::from(u16::from_be_bytes([bytes[2], bytes[3]]));
        if HEADER + len > bytes.len() {
            return TurnInput::Ignored;
        }
        let Some(channel) = self
            .channels
            .iter()
            .find(|channel| channel.number == number)
        else {
            return TurnInput::Ignored;
        };
        TurnInput::Peer {
            peer: channel.peer,
            payload: &bytes[HEADER..HEADER + len],
        }
    }

    fn on_success(&mut self, now: Instant, tag: Tag, message: &Message<'_>) {
        match tag.request {
            Request::Allocate { .. } => {
                if self.state != State::Allocating {
                    return;
                }
                let relayed = message.xor_addresses(ATTR_XOR_RELAYED_ADDRESS);
                if relayed.is_empty() {
                    self.fail(TurnEvent::Unavailable(TurnUnavailable::Refused));
                    return;
                }
                let refresh_at = now + refresh_after(message.u32_attr(ATTR_LIFETIME));
                self.relayed = relayed;
                self.mapped = message.xor_address(ATTR_XOR_MAPPED_ADDRESS);
                self.state = State::Ready { refresh_at };
                self.events.push_back(TurnEvent::AllocationReady {
                    relayed: self.relayed.clone(),
                    mapped: self.mapped,
                });
            }
            Request::Refresh { lifetime: 0 } => self.release(),
            Request::Refresh { .. } => {
                let refresh_at = now + refresh_after(message.u32_attr(ATTR_LIFETIME));
                if let State::Ready { .. } = self.state {
                    self.state = State::Ready { refresh_at };
                }
            }
            Request::Permission { ip } => {
                if let Some(permission) = self.permissions.iter_mut().find(|p| p.ip == ip) {
                    permission.install = Install::Installed {
                        refresh_at: now + PERMISSION_REFRESH,
                    };
                }
            }
            Request::Bind { peer, channel } => {
                if let Some(bound) = self
                    .channels
                    .iter_mut()
                    .find(|bound| bound.peer == peer && bound.number == channel)
                {
                    bound.install = Install::Installed {
                        refresh_at: now + CHANNEL_REFRESH,
                    };
                }
                if let Some(permission) = self.permissions.iter_mut().find(|p| p.ip == peer.ip()) {
                    permission.install = Install::Installed {
                        refresh_at: now + PERMISSION_REFRESH,
                    };
                }
            }
        }
    }

    fn on_error(&mut self, now: Instant, tag: Tag, message: &Message<'_>) {
        let code = message.error_code().unwrap_or(0);
        match (tag.request, code) {
            (Request::Allocate { .. }, ERROR_UNAUTHORIZED) if !tag.authenticated => {
                if self.adopt_auth(message) {
                    self.send_request(now, tag.request, false);
                } else {
                    self.fail(TurnEvent::Unavailable(TurnUnavailable::Unauthorized));
                }
            }
            (_, ERROR_STALE_NONCE) if tag.authenticated && !tag.stale_retried => {
                if self.adopt_nonce(message) {
                    self.send_request(now, tag.request, true);
                } else {
                    self.on_expired(tag);
                }
            }
            (
                Request::Allocate {
                    additional_family: true,
                },
                ERROR_ADDRESS_FAMILY_NOT_SUPPORTED,
            ) => {
                self.send_request(
                    now,
                    Request::Allocate {
                        additional_family: false,
                    },
                    tag.stale_retried,
                );
            }
            (Request::Allocate { .. }, ERROR_TRY_ALTERNATE) if !self.alternate_used => {
                match message.plain_address(ATTR_ALTERNATE_SERVER) {
                    Some(alternate)
                        if alternate.is_ipv4() == self.server.is_ipv4()
                            && alternate.port() != 0 =>
                    {
                        self.alternate_used = true;
                        self.server = alternate;
                        self.auth = None;
                        self.transactions.clear();
                        self.send_request(
                            now,
                            Request::Allocate {
                                additional_family: true,
                            },
                            false,
                        );
                    }
                    _ => self.fail(TurnEvent::Unavailable(TurnUnavailable::Refused)),
                }
            }
            (Request::Allocate { .. }, ERROR_ALLOCATION_MISMATCH) => {
                self.fail(TurnEvent::AllocationMismatch);
            }
            (Request::Allocate { .. }, ERROR_ALLOCATION_QUOTA) => {
                self.fail(TurnEvent::Unavailable(TurnUnavailable::Quota));
            }
            (Request::Allocate { .. }, ERROR_INSUFFICIENT_CAPACITY) => {
                self.fail(TurnEvent::Unavailable(TurnUnavailable::Capacity));
            }
            (Request::Allocate { .. }, ERROR_UNAUTHORIZED) => {
                self.fail(TurnEvent::Unavailable(TurnUnavailable::Unauthorized));
            }
            (Request::Allocate { .. }, _) => {
                self.fail(TurnEvent::Unavailable(TurnUnavailable::Refused));
            }
            (Request::Refresh { lifetime: 0 }, _) => self.release(),
            (Request::Refresh { .. }, _) => self.fail(TurnEvent::AllocationLost),
            (Request::Permission { ip }, _) => self.permission_failed(ip),
            (Request::Bind { peer, .. }, _) => {
                self.channels.retain(|channel| channel.peer != peer);
                self.permission_failed(peer.ip());
            }
        }
    }

    fn adopt_auth(&mut self, message: &Message<'_>) -> bool {
        let (Some(realm), Some(nonce)) = (message.get(ATTR_REALM), message.get(ATTR_NONCE)) else {
            return false;
        };
        if realm.len() > REALM_BYTES_MAX || nonce.len() > NONCE_BYTES_MAX {
            return false;
        }
        let (Ok(realm), Ok(nonce)) = (std::str::from_utf8(realm), std::str::from_utf8(nonce))
        else {
            return false;
        };
        let key = long_term_key(
            &self.credentials.username,
            realm,
            &self.credentials.password,
        );
        self.auth = Some(Auth {
            realm: realm.to_owned(),
            nonce: nonce.to_owned(),
            key,
        });
        true
    }

    fn adopt_nonce(&mut self, message: &Message<'_>) -> bool {
        let Some(nonce) = message.get(ATTR_NONCE) else {
            return false;
        };
        if nonce.len() > NONCE_BYTES_MAX {
            return false;
        }
        let Ok(nonce) = std::str::from_utf8(nonce) else {
            return false;
        };
        if let Some(realm) = message
            .get(ATTR_REALM)
            .and_then(|realm| std::str::from_utf8(realm).ok())
            && let Some(auth) = self.auth.as_ref()
            && auth.realm != realm
        {
            return false;
        }
        let Some(auth) = self.auth.as_mut() else {
            return false;
        };
        nonce.clone_into(&mut auth.nonce);
        true
    }
}
