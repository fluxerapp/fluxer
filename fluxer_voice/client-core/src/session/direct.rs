// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use fluxer_voice_protocol::direct::{
    DirectCandidate, DirectEnd, DirectEndReason, DirectFamily, DirectGrant, DirectGrantEntry,
    DirectIceOption, DirectIceServers, DirectMode, DirectOffer, DirectPath, DirectPeer,
    DirectPeerGrant, DirectPrepare, DirectRoomMode, DirectSource, DirectState, DirectStatus,
    DirectStatusReason, DirectSwitch, VOICE_DIRECT_LINKS_MAX, VOICE_DIRECT_SILENCE_MS,
    VOICE_DIRECT_STATUS_PER_SECOND_MAX, VOICE_DIRECT_SWITCHES_MAX, voice_direct_id_bytes,
    voice_direct_id_hex,
};
use fluxer_voice_protocol::signalling::{
    VOICE_CERTIFICATE_SHA256_BYTES, VOICE_MEDIA_CAPABILITIES_SUPPORTED,
};
use serde_json::Value;
use tokio::sync::mpsc;
use tokio::time::Instant;
use zeroize::Zeroizing;

use super::{
    ClientSession, ConnectionId, LINK_WANT_LAYERS_MAX, LinkFailure, LinkOpen, LinkWantLayer,
    PeerConnection,
};
use crate::clock::Micros;
use crate::direct::ice::{CheckPacer, IceCredentials};
use crate::direct::link::{
    LINK_EVENTS_MAX, LinkCommand, LinkEvent, LinkHandle, LinkKey, LinkSpec, RemoteOffer, spawn,
};
use crate::transport::driver::CLOSE_DRAIN_TIMEOUT;
use crate::transport::quinn::QuinnTransport;

use crate::send::MESH_UPLINK_SEED_BPS;

pub const DIRECT_OUTPUTS_MAX: usize = 256;
const STATUS_WINDOW: Duration = Duration::from_secs(1);
const REBIND_HOLD: Duration = Duration::from_millis(VOICE_DIRECT_SILENCE_MS as u64 * 2);
const HELD_OUTPUTS_MAX: usize = VOICE_DIRECT_LINKS_MAX * 4;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DirectInput {
    Prepare(String),
    RemoteOffer(String),
    RemoteCandidate(String),
    IceServers(String),
    Grant(String),
    Switch(String),
    End(String),
    Consent { consent: bool, relay_only: bool },
    Close { direct_id: String, generation: u32 },
    Wants(String),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DirectOutput {
    Offer(String),
    Candidate(String),
    Status(String),
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct DirectCounters {
    pub stale: u64,
    pub malformed: u64,
    pub status_dropped: u64,
    pub refused: u64,
    pub switches_refused: u64,
}

pub struct LinkTransport {
    pub token: u64,
    pub transport: Box<QuinnTransport>,
}

impl std::fmt::Debug for LinkTransport {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkTransport")
            .field("token", &self.token)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct StatusKey {
    ice_generation: u16,
    state: DirectState,
    path: Option<DirectPath>,
    family: Option<DirectFamily>,
    reason: Option<DirectStatusReason>,
}

struct StatusBudget {
    window: VecDeque<Instant>,
}

impl StatusBudget {
    fn new() -> Self {
        Self {
            window: VecDeque::with_capacity(VOICE_DIRECT_STATUS_PER_SECOND_MAX as usize),
        }
    }

    fn admit(&mut self, now: Instant) -> bool {
        while self
            .window
            .front()
            .is_some_and(|at| now.saturating_duration_since(*at) >= STATUS_WINDOW)
        {
            self.window.pop_front();
        }
        if self.window.len() >= VOICE_DIRECT_STATUS_PER_SECOND_MAX as usize {
            return false;
        }
        self.window.push_back(now);
        true
    }
}

struct Attempt {
    direct_id: String,
    generation: u32,
    slot: u8,
    mode: DirectRoomMode,
    relay_only: bool,
    peer: Option<PeerConnection>,
    link: Option<LinkHandle>,
    token: Option<u64>,
    servers_rev: u32,
    grant_rev: u32,
    grant: Vec<DirectGrantEntry>,
    peer_grant: Vec<DirectPeerGrant>,
    ice_generation: u16,
    connected: Option<(DirectPath, DirectFamily)>,
    last_status: Option<StatusKey>,
    budget: StatusBudget,
    switches: u32,
}

struct UnreachablePeer {
    direct_id: String,
    generation: u32,
    ice_generation: u16,
    peer: Option<PeerConnection>,
    signalled: bool,
}

#[derive(Debug, Clone, Copy)]
struct HostedRebind {
    received: u64,
    deadline: Instant,
}

fn grant_ceiling_bps(grant: &[DirectGrantEntry]) -> u32 {
    let mut total: u64 = 0;
    for source in DirectSource::ALL {
        let top = grant
            .iter()
            .filter(|entry| entry.allowed && entry.source == *source)
            .map(|entry| entry.max_bitrate)
            .max()
            .unwrap_or(0);
        total = total.saturating_add(top);
    }
    if total == 0 {
        return u32::MAX;
    }
    u32::try_from(total).unwrap_or(u32::MAX)
}

pub struct DirectController {
    consent: bool,
    relay_only: bool,
    engaged: bool,
    attempts: Vec<Attempt>,
    unreachable: Vec<UnreachablePeer>,
    rebind: Option<HostedRebind>,
    held: Vec<DirectOutput>,
    next_token: u64,
    handoff: Vec<LinkTransport>,
    released: Vec<u64>,
    pacer: Arc<Mutex<CheckPacer>>,
    events_tx: mpsc::Sender<(LinkKey, LinkEvent)>,
    events_rx: mpsc::Receiver<(LinkKey, LinkEvent)>,
    outputs: VecDeque<DirectOutput>,
    counters: DirectCounters,
}

impl std::fmt::Debug for DirectController {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("DirectController")
            .field("consent", &self.consent)
            .field("relay_only", &self.relay_only)
            .field("attempts", &self.attempts.len())
            .field("counters", &self.counters)
            .finish_non_exhaustive()
    }
}

impl Default for DirectController {
    fn default() -> Self {
        Self::new()
    }
}

fn parse(payload: &str) -> Option<Value> {
    serde_json::from_str(payload).ok()
}

fn fingerprint_bytes(hex: &str) -> Option<[u8; VOICE_CERTIFICATE_SHA256_BYTES]> {
    if hex.len() != VOICE_CERTIFICATE_SHA256_BYTES * 2 {
        return None;
    }
    let mut out = [0u8; VOICE_CERTIFICATE_SHA256_BYTES];
    for (index, byte) in out.iter_mut().enumerate() {
        *byte = u8::from_str_radix(hex.get(index * 2..index * 2 + 2)?, 16).ok()?;
    }
    Some(out)
}

fn peer_connection(peer: &DirectPeer) -> Option<PeerConnection> {
    Some(PeerConnection {
        user_id: peer.user_id.parse().ok()?,
        session_id: ConnectionId::new(&peer.connection_id)?,
    })
}

fn fingerprint_hex(bytes: &[u8; VOICE_CERTIFICATE_SHA256_BYTES]) -> String {
    bytes.iter().map(|byte| format!("{byte:02x}")).collect()
}

fn retire(transport: Box<QuinnTransport>) {
    drop(tokio::spawn(transport.shut_down(
        0,
        b"",
        CLOSE_DRAIN_TIMEOUT,
    )));
}

impl DirectController {
    #[must_use]
    pub fn new() -> Self {
        let (events_tx, events_rx) = mpsc::channel(LINK_EVENTS_MAX);
        Self {
            consent: false,
            relay_only: false,
            engaged: false,
            attempts: Vec::with_capacity(VOICE_DIRECT_LINKS_MAX),
            unreachable: Vec::with_capacity(VOICE_DIRECT_LINKS_MAX),
            rebind: None,
            held: Vec::with_capacity(HELD_OUTPUTS_MAX),
            next_token: 0,
            handoff: Vec::with_capacity(VOICE_DIRECT_LINKS_MAX),
            released: Vec::with_capacity(VOICE_DIRECT_LINKS_MAX),
            pacer: Arc::new(Mutex::new(CheckPacer::new())),
            events_tx,
            events_rx,
            outputs: VecDeque::new(),
            counters: DirectCounters::default(),
        }
    }

    #[must_use]
    pub fn counters(&self) -> DirectCounters {
        self.counters
    }

    #[must_use]
    pub fn idle(&self) -> bool {
        self.attempts.is_empty()
    }

    #[must_use]
    pub fn engaged(&self) -> bool {
        self.engaged
    }

    pub fn on_network_change(&mut self) {
        for index in 0..self.unreachable.len() {
            let record = &mut self.unreachable[index];
            if record.signalled {
                continue;
            }
            record.signalled = true;
            let status = DirectStatus {
                direct_id: record.direct_id.clone(),
                generation: record.generation,
                ice_generation: record.ice_generation,
                state: DirectState::Checking,
                path: None,
                family: None,
                reason: Some(DirectStatusReason::Network),
            };
            self.push_output(DirectOutput::Status(status.to_value().to_string()));
        }
    }

    pub fn hosted_rebinding(&mut self, received: u64) {
        self.rebind = Some(HostedRebind {
            received,
            deadline: Instant::now() + REBIND_HOLD,
        });
    }

    #[must_use]
    pub fn rebind_deadline(&self) -> Option<Instant> {
        self.rebind.map(|rebind| rebind.deadline)
    }

    pub fn check_rebound(&mut self, received: u64) {
        let Some(rebind) = self.rebind else {
            return;
        };
        if received <= rebind.received && Instant::now() < rebind.deadline {
            return;
        }
        self.rebind = None;
        self.release_held();
    }

    fn release_held(&mut self) {
        for output in std::mem::take(&mut self.held) {
            self.push_output(output);
        }
    }

    fn forget_unreachable(&mut self, peer: PeerConnection) {
        self.unreachable.retain(|record| record.peer != Some(peer));
    }

    pub fn poll_output(&mut self) -> Option<DirectOutput> {
        self.outputs.pop_front()
    }

    pub fn take_handoff(&mut self) -> Option<LinkTransport> {
        self.handoff.pop()
    }

    pub fn take_released(&mut self) -> Option<u64> {
        self.released.pop()
    }

    fn push_output(&mut self, output: DirectOutput) {
        if self.outputs.len() < DIRECT_OUTPUTS_MAX {
            self.outputs.push_back(output);
        }
    }

    fn find(&self, direct_id: &str, generation: u32) -> Option<usize> {
        self.attempts
            .iter()
            .position(|attempt| attempt.direct_id == direct_id && attempt.generation == generation)
    }

    fn live(&mut self, direct_id: &str, generation: u32) -> Option<usize> {
        let found = self.find(direct_id, generation);
        if found.is_none() {
            self.counters.stale += 1;
        }
        found
    }

    pub fn apply(&mut self, input: DirectInput, session: &mut ClientSession, now: Micros) {
        match input {
            DirectInput::Prepare(payload) => self.prepare(&payload, session, now),
            DirectInput::RemoteOffer(payload) => self.remote_offer(&payload),
            DirectInput::RemoteCandidate(payload) => self.remote_candidate(&payload),
            DirectInput::IceServers(payload) => self.ice_servers(&payload),
            DirectInput::Grant(payload) => self.grant(&payload, session, now),
            DirectInput::Switch(payload) => self.switch(&payload, session, now),
            DirectInput::End(payload) => self.end(&payload, session, now),
            DirectInput::Consent {
                consent,
                relay_only,
            } => self.set_consent(consent, relay_only, session, now),
            DirectInput::Close {
                direct_id,
                generation,
            } => {
                if let Some(index) = self.live(&direct_id, generation) {
                    self.release(index, session, now);
                }
            }
            DirectInput::Wants(payload) => self.wants(&payload, session, now),
        }
    }

    fn wants(&mut self, payload: &str, session: &mut ClientSession, now: Micros) {
        let Some(value) = parse(payload) else {
            self.counters.malformed += 1;
            return;
        };
        let audio_paused = value
            .get("audio_paused")
            .and_then(Value::as_bool)
            .unwrap_or(false);
        let Some(entries) = value
            .get("layers")
            .and_then(Value::as_array)
            .filter(|entries| entries.len() <= LINK_WANT_LAYERS_MAX)
        else {
            self.counters.malformed += 1;
            return;
        };
        let mut layers = Vec::with_capacity(entries.len());
        for entry in entries {
            let ssrc = entry
                .get("ssrc")
                .and_then(Value::as_u64)
                .and_then(|ssrc| u32::try_from(ssrc).ok())
                .filter(|ssrc| *ssrc != 0);
            let quality = entry
                .get("quality")
                .and_then(Value::as_u64)
                .and_then(|quality| u8::try_from(quality).ok())
                .filter(|quality| *quality <= 100);
            let (Some(ssrc), Some(quality)) = (ssrc, quality) else {
                self.counters.malformed += 1;
                return;
            };
            layers.push(LinkWantLayer {
                ssrc,
                quality,
                pixel_count: entry.get("pixel_count").and_then(Value::as_u64),
                max_fps: entry
                    .get("max_fps")
                    .and_then(Value::as_u64)
                    .and_then(|fps| u16::try_from(fps).ok()),
            });
        }
        session.set_link_receive_wants(&layers, audio_paused, now);
    }

    fn prepare(&mut self, payload: &str, session: &mut ClientSession, now: Micros) {
        let Some(prepare) = parse(payload).and_then(|value| DirectPrepare::from_value(&value).ok())
        else {
            self.counters.malformed += 1;
            return;
        };
        if !self.consent {
            self.counters.refused += 1;
            return;
        }
        if prepare.mode == DirectRoomMode::Mesh {
            session.set_direct_mesh(true);
        }
        if self.attempts.iter().any(|attempt| {
            attempt.direct_id == prepare.direct_id && attempt.generation >= prepare.generation
        }) {
            self.counters.stale += 1;
            return;
        }
        if let Some(older) = self
            .attempts
            .iter()
            .position(|attempt| attempt.direct_id == prepare.direct_id)
        {
            self.release(older, session, now);
        }
        let peer = peer_connection(&prepare.peer);
        if let Some(peer) = peer {
            self.forget_unreachable(peer);
        }
        while let Some(replaced) = self.attempts.iter().position(|attempt| {
            attempt.mode == DirectRoomMode::Pair
                || prepare.mode == DirectRoomMode::Pair
                || (peer.is_some() && attempt.peer == peer)
        }) {
            self.release(replaced, session, now);
        }
        if self.attempts.len() >= VOICE_DIRECT_LINKS_MAX {
            self.counters.refused += 1;
            return;
        }
        let Some(direct_id) = voice_direct_id_bytes(&prepare.direct_id) else {
            self.counters.malformed += 1;
            return;
        };
        let slot = (0..u8::try_from(VOICE_DIRECT_LINKS_MAX).unwrap_or(u8::MAX))
            .find(|slot| !self.attempts.iter().any(|attempt| attempt.slot == *slot))
            .unwrap_or(0);
        let key = LinkKey {
            direct_id,
            generation: prepare.generation,
            slot,
        };
        let spec = LinkSpec {
            key,
            mode: prepare.mode,
            role: prepare.role,
            relay_only: prepare.relay_only || self.relay_only,
            probe: Duration::from_millis(u64::from(prepare.probe_ms)),
            servers_rev: prepare.servers_rev,
            servers: prepare.ice_servers.clone(),
            capabilities: VOICE_MEDIA_CAPABILITIES_SUPPORTED,
        };
        let relay_only = spec.relay_only;
        let link = spawn(spec, Arc::clone(&self.pacer), self.events_tx.clone());
        self.attempts.push(Attempt {
            direct_id: prepare.direct_id,
            generation: prepare.generation,
            slot,
            mode: prepare.mode,
            relay_only,
            peer,
            link: Some(link),
            token: None,
            servers_rev: prepare.servers_rev,
            grant_rev: prepare.grant_rev,
            grant: prepare.grant,
            peer_grant: prepare.peer_grant,
            ice_generation: 1,
            connected: None,
            last_status: None,
            budget: StatusBudget::new(),
            switches: 0,
        });
    }

    fn remote_offer(&mut self, payload: &str) {
        let Some(offer) = parse(payload).and_then(|value| DirectOffer::from_value(&value).ok())
        else {
            self.counters.malformed += 1;
            return;
        };
        let Some(index) = self.live(&offer.direct_id, offer.generation) else {
            return;
        };
        let Some(fingerprint) = fingerprint_bytes(&offer.fingerprint) else {
            self.counters.malformed += 1;
            return;
        };
        let renomination = offer.renomination();
        if let Some(link) = &self.attempts[index].link {
            link.send(LinkCommand::RemoteOffer(RemoteOffer {
                ice_generation: offer.ice_generation,
                credentials: IceCredentials {
                    ufrag: offer.ufrag,
                    pwd: Zeroizing::new(offer.pwd),
                },
                fingerprint,
                renomination,
            }));
        }
    }

    fn remote_candidate(&mut self, payload: &str) {
        let Some(candidate) =
            parse(payload).and_then(|value| DirectCandidate::from_value(&value).ok())
        else {
            self.counters.malformed += 1;
            return;
        };
        let Some(index) = self.live(&candidate.direct_id, candidate.generation) else {
            return;
        };
        if let Some(link) = &self.attempts[index].link {
            link.send(LinkCommand::RemoteCandidate {
                ice_generation: candidate.ice_generation,
                candidate: candidate.candidate,
            });
        }
    }

    fn ice_servers(&mut self, payload: &str) {
        let Some(servers) =
            parse(payload).and_then(|value| DirectIceServers::from_value(&value).ok())
        else {
            self.counters.malformed += 1;
            return;
        };
        let Some(index) = self.live(&servers.direct_id, servers.generation) else {
            return;
        };
        let attempt = &mut self.attempts[index];
        if servers.servers_rev <= attempt.servers_rev {
            self.counters.stale += 1;
            return;
        }
        attempt.servers_rev = servers.servers_rev;
        if let Some(link) = &attempt.link {
            link.send(LinkCommand::IceServers {
                servers_rev: servers.servers_rev,
                servers: servers.ice_servers,
            });
        }
    }

    fn grant(&mut self, payload: &str, session: &mut ClientSession, now: Micros) {
        let Some(grant) = parse(payload).and_then(|value| DirectGrant::from_value(&value).ok())
        else {
            self.counters.malformed += 1;
            return;
        };
        let Some(index) = self.live(&grant.direct_id, grant.generation) else {
            return;
        };
        let attempt = &mut self.attempts[index];
        if grant.grant_rev <= attempt.grant_rev {
            self.counters.stale += 1;
            return;
        }
        attempt.grant_rev = grant.grant_rev;
        attempt.grant = grant.grant;
        attempt.peer_grant = grant.peer_grant;
        if let Some(link) = &attempt.link {
            link.send(LinkCommand::Frozen(grant.frozen));
        }
        if let Some(token) = attempt.token {
            session.apply_link_grant(
                token,
                attempt.grant_rev,
                &attempt.grant,
                &attempt.peer_grant,
                now,
            );
        }
    }

    fn switch(&mut self, payload: &str, session: &mut ClientSession, now: Micros) {
        let Some(switch) = parse(payload).and_then(|value| DirectSwitch::from_value(&value).ok())
        else {
            self.counters.malformed += 1;
            return;
        };
        let Some(index) = self.live(&switch.direct_id, switch.generation) else {
            return;
        };
        let attempt = &mut self.attempts[index];
        if attempt.mode == DirectRoomMode::Mesh {
            self.counters.stale += 1;
            return;
        }
        let token = attempt.token;
        match switch.mode {
            DirectMode::Hosted => {
                if let Some(token) = token {
                    let _ = session.set_direct_mode(token, false, now);
                }
                self.status(index, DirectState::Hosted, None, None);
            }
            DirectMode::Direct => {
                let connected = attempt.connected;
                let routed = token.is_some_and(|token| session.link_routed(token));
                let within_budget = routed || attempt.switches < VOICE_DIRECT_SWITCHES_MAX;
                let entered = match (token, connected) {
                    (Some(token), Some(_)) if within_budget => {
                        session.set_direct_mode(token, true, now).is_ok()
                    }
                    _ => false,
                };
                if !within_budget {
                    self.counters.switches_refused += 1;
                }
                if entered {
                    let attempt = &mut self.attempts[index];
                    if !routed {
                        attempt.switches += 1;
                    }
                    self.status(index, DirectState::Switched, connected, None);
                } else {
                    self.status(index, DirectState::Lost, None, None);
                }
            }
        }
    }

    fn end(&mut self, payload: &str, session: &mut ClientSession, now: Micros) {
        let Some(end) = parse(payload).and_then(|value| DirectEnd::from_value(&value).ok()) else {
            self.counters.malformed += 1;
            return;
        };
        if let Some(index) = self.live(&end.direct_id, end.generation) {
            let attempt = &self.attempts[index];
            if end.reason == DirectEndReason::Unreachable && attempt.mode == DirectRoomMode::Mesh {
                let record = UnreachablePeer {
                    direct_id: attempt.direct_id.clone(),
                    generation: attempt.generation,
                    ice_generation: attempt.ice_generation,
                    peer: attempt.peer,
                    signalled: false,
                };
                if let Some(peer) = record.peer {
                    self.forget_unreachable(peer);
                }
                if self.unreachable.len() >= VOICE_DIRECT_LINKS_MAX {
                    self.unreachable.remove(0);
                }
                self.unreachable.push(record);
            }
            self.release(index, session, now);
        }
    }

    fn set_consent(
        &mut self,
        consent: bool,
        relay_only: bool,
        session: &mut ClientSession,
        now: Micros,
    ) {
        let tightened = relay_only && !self.relay_only;
        self.relay_only = relay_only;
        self.engaged = true;
        if tightened {
            while let Some(index) = self.attempts.iter().position(|attempt| !attempt.relay_only) {
                self.release(index, session, now);
            }
        }
        if self.consent == consent {
            return;
        }
        self.consent = consent;
        if consent {
            return;
        }
        self.unreachable.clear();
        while !self.attempts.is_empty() {
            let last = self.attempts.len() - 1;
            self.status(
                last,
                DirectState::Withdrawn,
                None,
                Some(DirectStatusReason::Consent),
            );
            self.release(last, session, now);
        }
    }

    fn release(&mut self, index: usize, session: &mut ClientSession, now: Micros) {
        let mut attempt = self.attempts.swap_remove(index);
        if let Some(token) = attempt.token.take() {
            session.close_link(token, now);
            if let Some(position) = self
                .handoff
                .iter()
                .position(|handoff| handoff.token == token)
            {
                retire(self.handoff.swap_remove(position).transport);
            } else {
                self.released.push(token);
            }
        }
        if let Some(link) = attempt.link.take() {
            link.close();
        }
    }

    pub fn on_link_failure(
        &mut self,
        token: u64,
        failure: LinkFailure,
        session: &mut ClientSession,
        now: Micros,
    ) {
        let Some(index) = self
            .attempts
            .iter()
            .position(|attempt| attempt.token == Some(token))
        else {
            self.counters.stale += 1;
            return;
        };
        let (state, reason) = match failure {
            LinkFailure::Transport => (DirectState::Lost, DirectStatusReason::Quic),
            LinkFailure::Protocol => (DirectState::Failed, DirectStatusReason::Quic),
            LinkFailure::Moving => (DirectState::Withdrawn, DirectStatusReason::Moving),
            LinkFailure::Ingress => (DirectState::Failed, DirectStatusReason::Ingress),
        };
        self.status(index, state, None, Some(reason));
        self.release(index, session, now);
    }

    fn status(
        &mut self,
        index: usize,
        state: DirectState,
        connected: Option<(DirectPath, DirectFamily)>,
        reason: Option<DirectStatusReason>,
    ) {
        let now = Instant::now();
        let attempt = &mut self.attempts[index];
        let (path, family) = match connected {
            Some((path, family)) => (Some(path), Some(family)),
            None => (None, None),
        };
        let key = StatusKey {
            ice_generation: attempt.ice_generation,
            state,
            path,
            family,
            reason,
        };
        if attempt.last_status == Some(key) {
            return;
        }
        if !state.terminal() && !attempt.budget.admit(now) {
            self.counters.status_dropped += 1;
            return;
        }
        attempt.last_status = Some(key);
        let status = DirectStatus {
            direct_id: attempt.direct_id.clone(),
            generation: attempt.generation,
            ice_generation: attempt.ice_generation,
            state,
            path,
            family,
            reason,
        };
        let text = status.to_value().to_string();
        let held = self.rebind.is_some()
            && state == DirectState::Lost
            && self.attempts[index].mode == DirectRoomMode::Pair;
        if !held {
            self.push_output(DirectOutput::Status(text));
        } else if self.held.len() < HELD_OUTPUTS_MAX {
            self.held.push(DirectOutput::Status(text));
        } else {
            self.counters.status_dropped += 1;
        }
    }

    pub async fn next_event(&mut self) -> Option<(LinkKey, LinkEvent)> {
        self.events_rx.recv().await
    }

    pub fn on_event(
        &mut self,
        key: LinkKey,
        event: LinkEvent,
        session: &mut ClientSession,
        now: Micros,
    ) {
        let hex = voice_direct_id_hex(&key.direct_id);
        let Some(index) = self
            .find(&hex, key.generation)
            .filter(|index| self.attempts[*index].slot == key.slot)
        else {
            if matches!(event, LinkEvent::Released) {
                return;
            }
            self.counters.stale += 1;
            if let LinkEvent::Connected { transport, .. } = event {
                retire(transport);
            }
            return;
        };
        match event {
            LinkEvent::LocalOffer(offer) => {
                let attempt = &mut self.attempts[index];
                attempt.ice_generation = offer.ice_generation;
                let wire = DirectOffer {
                    direct_id: attempt.direct_id.clone(),
                    generation: attempt.generation,
                    ice_generation: offer.ice_generation,
                    ufrag: offer.ufrag,
                    pwd: offer.pwd.to_string(),
                    fingerprint: fingerprint_hex(&offer.fingerprint),
                    ice_options: if offer.renomination {
                        vec![DirectIceOption::Renomination]
                    } else {
                        Vec::new()
                    },
                    end_of_candidates: false,
                };
                let text = Zeroizing::new(wire.to_value().to_string());
                self.push_output(DirectOutput::Offer(text.to_string()));
            }
            LinkEvent::LocalCandidate {
                ice_generation,
                candidate,
            } => {
                let attempt = &self.attempts[index];
                if ice_generation != attempt.ice_generation {
                    self.counters.stale += 1;
                    return;
                }
                let wire = DirectCandidate {
                    direct_id: attempt.direct_id.clone(),
                    generation: attempt.generation,
                    ice_generation,
                    candidate,
                };
                self.push_output(DirectOutput::Candidate(wire.to_value().to_string()));
            }
            LinkEvent::Checking { ice_generation } => {
                self.attempts[index].ice_generation = ice_generation;
                self.status(index, DirectState::Checking, None, None);
            }
            LinkEvent::Connected {
                path,
                family,
                transport,
                ..
            } => {
                if let Some(previous) = self.attempts[index].token.take() {
                    session.close_link(previous, now);
                    self.released.push(previous);
                }
                self.next_token = self.next_token.wrapping_add(1);
                let token = self.next_token;
                let relay = path == DirectPath::Relay;
                let mesh = self.attempts[index].mode == DirectRoomMode::Mesh;
                let ceiling = if mesh {
                    grant_ceiling_bps(&self.attempts[index].grant).min(MESH_UPLINK_SEED_BPS)
                } else {
                    grant_ceiling_bps(&self.attempts[index].grant)
                };
                let open = LinkOpen {
                    token,
                    slot: self.attempts[index].slot,
                    peer: self.attempts[index].peer,
                    relay,
                    mesh,
                    ceiling_bps: ceiling,
                };
                if !session.open_link(open, transport.path_info(), now) {
                    retire(transport);
                    let (state, reason) = if session.migrating() {
                        (DirectState::Withdrawn, DirectStatusReason::Moving)
                    } else {
                        (DirectState::Failed, DirectStatusReason::Quic)
                    };
                    self.status(index, state, None, Some(reason));
                    self.release(index, session, now);
                    return;
                }
                let attempt = &mut self.attempts[index];
                attempt.token = Some(token);
                attempt.connected = Some((path, family));
                session.apply_link_grant(
                    token,
                    attempt.grant_rev,
                    &attempt.grant,
                    &attempt.peer_grant,
                    now,
                );
                self.handoff.push(LinkTransport { token, transport });
                if mesh && session.set_direct_mode(token, true, now).is_err() {
                    self.status(
                        index,
                        DirectState::Failed,
                        None,
                        Some(DirectStatusReason::Quic),
                    );
                    self.release(index, session, now);
                    return;
                }
                self.status(index, DirectState::Connected, Some((path, family)), None);
            }
            LinkEvent::PathChanged { path, family, .. } => {
                let attempt = &mut self.attempts[index];
                attempt.connected = Some((path, family));
                if let Some(token) = attempt.token {
                    session.link_path_changed(token, path == DirectPath::Relay, now);
                }
                self.status(index, DirectState::Path, Some((path, family)), None);
            }
            LinkEvent::Silent { .. } if self.attempts[index].mode == DirectRoomMode::Mesh => {}
            LinkEvent::Silent { .. } => {
                if let Some(token) = self.attempts[index].token {
                    let _ = session.set_direct_mode(token, false, now);
                }
                self.status(
                    index,
                    DirectState::Lost,
                    None,
                    Some(DirectStatusReason::Silence),
                );
            }
            LinkEvent::Resumed { .. } => {
                let connected = self.attempts[index].connected;
                if let Some(connected) = connected {
                    self.status(index, DirectState::Up, Some(connected), None);
                }
            }
            LinkEvent::Closed { reason, .. } => {
                let state = match reason {
                    DirectStatusReason::ConsentExpired | DirectStatusReason::Silence => {
                        DirectState::Lost
                    }
                    DirectStatusReason::Closed | DirectStatusReason::Consent => {
                        DirectState::Withdrawn
                    }
                    _ => DirectState::Failed,
                };
                if reason != DirectStatusReason::Closed {
                    self.status(index, state, None, Some(reason));
                }
                self.release(index, session, now);
            }
            LinkEvent::Released => {
                self.attempts[index].link = None;
            }
        }
    }

    pub fn on_link_transport_closed(
        &mut self,
        token: u64,
        session: &mut ClientSession,
        now: Micros,
    ) {
        self.on_link_failure(token, LinkFailure::Transport, session, now);
    }

    pub fn shutdown(&mut self, session: &mut ClientSession, now: Micros) {
        self.rebind = None;
        self.release_held();
        self.unreachable.clear();
        while !self.attempts.is_empty() {
            let last = self.attempts.len() - 1;
            self.release(last, session, now);
        }
        for handoff in self.handoff.drain(..) {
            retire(handoff.transport);
        }
    }
}

impl Drop for DirectController {
    fn drop(&mut self) {
        for mut attempt in self.attempts.drain(..) {
            if let Some(link) = attempt.link.take() {
                link.close();
            }
        }
        for handoff in self.handoff.drain(..) {
            retire(handoff.transport);
        }
    }
}
