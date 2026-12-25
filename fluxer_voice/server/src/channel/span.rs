// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::sync::Arc;

use fluxer_voice_dave::server::{
    DaveFrame, DaveInput, DaveRoom, DaveTimer, Payload, PeerKey, PeerView, Roster as DaveRoster,
};
use fluxer_voice_protocol::link::room::{
    PeerLeftReason, PeerRemoval, RelayDirection, RoomDelta, RoomMessage, RosterChange,
};
use fluxer_voice_protocol::link::snapshot::{ForwardSet, PeerFrame, PeerGrants, PeerSnapshot};
use fluxer_voice_protocol::signalling::{VOICE_DAVE_PROTOCOL_VERSION, VoiceCloseCode, VoiceOpcode};
use serde_json::Value;
use tokio::sync::{mpsc, oneshot};
use tokio::time::Instant;

use super::api::{ChannelHandle, RemovalCause, RemovalScope, RoomId, RosterKey};
use super::migrate::{SnapshotRequest, Tapped};
use super::permissions::GrantUpdate;
use super::room::Room;
use crate::control::events::Participant;
use crate::control::pending::ControlVersions;
use crate::control::revocation::token_authorized_us;
use crate::dave::host::{peer_key, peer_key_of, peer_view, roster_key};
use crate::dave::session::DaveControl;
use crate::migrate::dave_relay::{
    DAVE_RELAY_EARLY_KEY_PACKAGE_OP, DAVE_RELAY_WELCOME_OP, RelayedFanout, RelayedInput,
    merge_welcomes,
};
use crate::migrate::legacy::Restore;
use crate::qos::policy::{Digest, Lowering};
use fluxer_voice_protocol::qos::QosClaim;

pub const SPAN_HELD_INPUTS_MAX: usize = 16_384;

pub trait SpanBinder: Send + Sync {
    fn bind(&self, room: &RoomId, handle: &ChannelHandle);
}

#[derive(Debug)]
pub struct SatelliteSeed {
    pub local: Arc<str>,
    pub uplink: mpsc::UnboundedSender<RoomMessage>,
    pub peers: Vec<PeerSnapshot>,
    pub continuity: oneshot::Sender<GroupContinuity>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum GroupContinuity {
    Kept,
    FreshGroup,
}

impl GroupContinuity {
    pub const fn label(self) -> &'static str {
        match self {
            Self::Kept => "kept",
            Self::FreshGroup => "fresh_group",
        }
    }
}

#[derive(Debug)]
pub struct SatelliteReseed {
    pub peers: Vec<PeerSnapshot>,
    pub removed: Vec<String>,
}

pub struct Demoted {
    pub peers: Vec<PeerSnapshot>,
    pub roster: Option<DaveRoster>,
    pub dave: DaveRoom,
}

impl std::fmt::Debug for Demoted {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("Demoted")
            .field("peers", &self.peers.len())
            .field("dave_step_seq", &self.dave.step_seq())
            .finish_non_exhaustive()
    }
}

pub struct Promotion {
    pub local: Arc<str>,
    pub dave: DaveRoom,
    pub peers: Vec<PeerSnapshot>,
    pub roster: Option<DaveRoster>,
    pub replicate: mpsc::UnboundedSender<Tapped>,
    pub now_ms: u64,
    pub continuity: oneshot::Sender<GroupContinuity>,
}

impl std::fmt::Debug for Promotion {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("Promotion")
            .field("local", &self.local)
            .field("peers", &self.peers.len())
            .field("dave_step_seq", &self.dave.step_seq())
            .finish_non_exhaustive()
    }
}

#[derive(Debug)]
pub enum SpanCommand {
    Seed(Box<SatelliteSeed>),
    Reseed(Box<SatelliteReseed>),
    Rereport {
        owned: Vec<String>,
    },
    Delta(RoomDelta),
    Deliver(RelayedInput),
    DeliverFanout(RelayedFanout),
    Relayed(RelayedInput),
    Remote {
        from: Arc<str>,
        owner_epoch: u64,
        change: RosterChange,
    },
    LegacyArrival {
        from: Arc<str>,
        owner_epoch: u64,
        peer: Box<PeerSnapshot>,
    },
    Hold,
    Resume,
    Demote {
        local: Arc<str>,
        uplink: mpsc::UnboundedSender<RoomMessage>,
        reply: oneshot::Sender<Demoted>,
    },
    Promote(Box<Promotion>),
    Lapsed(Arc<str>),
    Release {
        rejoin: bool,
    },
    RemoteInstalled(Vec<String>),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RemotePeer {
    pub snapshot: PeerSnapshot,
    pub roster_pending: bool,
    pub versions: ControlVersions,
}

#[derive(Debug)]
pub(super) enum Side {
    Home,
    Satellite {
        uplink: mpsc::UnboundedSender<RoomMessage>,
    },
}

#[derive(Debug)]
pub(super) enum Held {
    Control {
        key: PeerKey,
        control: DaveControl,
    },
    Joined {
        key: PeerKey,
    },
    Left {
        key: PeerKey,
        view: PeerView,
        replaced: bool,
    },
    Drive {
        key: PeerKey,
    },
    Reset {
        key: PeerKey,
    },
    Timer {
        timer: DaveTimer,
        generation: u64,
    },
    Rounds {
        held: bool,
    },
}

impl Held {
    fn of(input: &DaveInput<'_>) -> Self {
        let key = |key: &str| key.to_owned();
        match *input {
            DaveInput::MemberJoined { key: peer } => Self::Joined { key: key(peer) },
            DaveInput::MemberLeft {
                key: peer,
                peer: view,
            } => Self::Left {
                key: key(peer),
                view: view.clone(),
                replaced: false,
            },
            DaveInput::MemberReplaced {
                key: peer,
                peer: view,
            } => Self::Left {
                key: key(peer),
                view: view.clone(),
                replaced: true,
            },
            DaveInput::Drive { key: peer } => Self::Drive { key: key(peer) },
            DaveInput::AnnounceReset { key: peer } => Self::Reset { key: key(peer) },
            DaveInput::TimerExpired { timer, generation } => Self::Timer { timer, generation },
            DaveInput::KeyPackage {
                key: peer,
                key_package,
            } => Self::Control {
                key: key(peer),
                control: DaveControl::KeyPackage(key_package.to_vec()),
            },
            DaveInput::EarlyKeyPackage {
                key: peer,
                key_package,
            } => Self::Control {
                key: key(peer),
                control: DaveControl::EarlyKeyPackage(key_package.to_vec()),
            },
            DaveInput::CommitWelcome { key: peer, payload } => Self::Control {
                key: key(peer),
                control: DaveControl::CommitWelcome(payload.to_vec()),
            },
            DaveInput::TransitionReady {
                key: peer,
                transition_id,
            } => Self::Control {
                key: key(peer),
                control: DaveControl::TransitionReady(transition_id),
            },
            DaveInput::InvalidCommitWelcome {
                key: peer,
                transition_id,
            } => Self::Control {
                key: key(peer),
                control: DaveControl::InvalidCommitWelcome(transition_id),
            },
            DaveInput::HoldRounds => Self::Rounds { held: true },
            DaveInput::ReleaseRounds => Self::Rounds { held: false },
        }
    }
}

#[derive(Debug)]
pub struct SpanRoom {
    pub(super) local: Arc<str>,
    pub(super) side: Side,
    pub(super) remotes: BTreeMap<RosterKey, RemotePeer>,
    pub(super) reported: BTreeMap<String, bool>,
    pub(super) held: Option<VecDeque<Held>>,
    pub(super) moving_out: BTreeMap<String, PeerSnapshot>,
    pub(super) offered: BTreeMap<String, (u8, Vec<u8>)>,
}

impl SpanRoom {
    pub(super) fn home(local: Arc<str>) -> Self {
        Self {
            local,
            side: Side::Home,
            remotes: BTreeMap::new(),
            reported: BTreeMap::new(),
            held: None,
            moving_out: BTreeMap::new(),
            offered: BTreeMap::new(),
        }
    }

    pub(super) const fn is_satellite(&self) -> bool {
        matches!(self.side, Side::Satellite { .. })
    }

    pub(super) fn remote_by_conn(&self, conn: &str) -> Option<&RosterKey> {
        self.remotes.keys().find(|key| key.connection_id == conn)
    }

    fn uplink(&self, message: RoomMessage) -> bool {
        match &self.side {
            Side::Satellite { uplink, .. } => uplink.send(message).is_ok(),
            Side::Home => false,
        }
    }
}

fn decoded_frame(frame: &PeerFrame) -> Option<(VoiceOpcode, Value)> {
    let op = VoiceOpcode::from_value(u32::from(frame.op))?;
    let d = serde_json::from_str::<Value>(&frame.d).ok()?;
    Some((op, d))
}

fn slot_of(op: u8, d: &Value) -> Option<(u8, Value)> {
    if op == VoiceOpcode::Speaking.value() {
        return Some((op, d.get("ssrc")?.clone()));
    }
    Some((op, Value::Null))
}

fn frame_slot(frame: &PeerFrame) -> Option<(u8, Value)> {
    let (_, d) = decoded_frame(frame)?;
    slot_of(frame.op, &d)
}

fn silent_value(op: u8, d: &Value) -> bool {
    op == VoiceOpcode::Speaking.value() && d.get("speaking").and_then(Value::as_u64) == Some(0)
}

fn reports_ssrc(d: &Value, ssrc: Option<u32>) -> bool {
    ssrc.is_some_and(|ssrc| d.get("ssrc").and_then(Value::as_u64) == Some(u64::from(ssrc)))
}

pub fn remote_key(snapshot: &PeerSnapshot) -> Option<RosterKey> {
    Some(RosterKey {
        user_id: snapshot.user_id.parse().ok()?,
        connection_id: snapshot.conn.clone(),
    })
}

pub fn remote_view(key: &RosterKey, roster_pending: bool) -> PeerView {
    PeerView {
        user_id: key.user_id.to_string(),
        session_id: key.connection_id.clone(),
        roster_pending,
        dave_protocol_version: VOICE_DAVE_PROTOCOL_VERSION,
    }
}

pub fn control_relay(input: &DaveInput<'_>) -> Option<(String, u8, Vec<u8>)> {
    let (key, op, payload) = match *input {
        DaveInput::KeyPackage { key, key_package } => (
            key,
            VoiceOpcode::MlsKeyPackage.value(),
            key_package.to_vec(),
        ),
        DaveInput::EarlyKeyPackage { key, key_package } => {
            (key, DAVE_RELAY_EARLY_KEY_PACKAGE_OP, key_package.to_vec())
        }
        DaveInput::CommitWelcome { key, payload } => {
            (key, VoiceOpcode::MlsCommitWelcome.value(), payload.to_vec())
        }
        DaveInput::TransitionReady { key, transition_id } => (
            key,
            VoiceOpcode::DaveTransitionReady.value(),
            transition_id.to_be_bytes().to_vec(),
        ),
        DaveInput::InvalidCommitWelcome { key, transition_id } => (
            key,
            VoiceOpcode::MlsInvalidCommitWelcome.value(),
            transition_id.to_be_bytes().to_vec(),
        ),
        _ => return None,
    };
    Some((key.to_owned(), op, payload))
}

fn transition_id(payload: &[u8]) -> Option<u16> {
    let bytes: [u8; 2] = payload.try_into().ok()?;
    Some(u16::from_be_bytes(bytes))
}

fn offers_key_package(op: u8) -> bool {
    op == DAVE_RELAY_EARLY_KEY_PACKAGE_OP || op == VoiceOpcode::MlsKeyPackage.value()
}

pub fn relayed_control(op: u8, payload: &[u8]) -> Option<DaveControl> {
    if op == DAVE_RELAY_EARLY_KEY_PACKAGE_OP {
        return Some(DaveControl::EarlyKeyPackage(payload.to_vec()));
    }
    let op = VoiceOpcode::from_value(u32::from(op))?;
    Some(match op {
        VoiceOpcode::MlsKeyPackage => DaveControl::KeyPackage(payload.to_vec()),
        VoiceOpcode::MlsCommitWelcome => DaveControl::CommitWelcome(payload.to_vec()),
        VoiceOpcode::DaveTransitionReady => DaveControl::TransitionReady(transition_id(payload)?),
        VoiceOpcode::MlsInvalidCommitWelcome => {
            DaveControl::InvalidCommitWelcome(transition_id(payload)?)
        }
        _ => return None,
    })
}

pub fn frame_relay(frame: &DaveFrame) -> (u8, Vec<u8>) {
    let payload = match frame {
        DaveFrame::ExecuteTransition { transition_id } => transition_id.to_be_bytes().to_vec(),
        DaveFrame::PrepareEpoch {
            transition_id,
            epoch,
            protocol_version,
        } => {
            let mut payload = Vec::with_capacity(13);
            payload.extend_from_slice(&transition_id.to_be_bytes());
            payload.extend_from_slice(&epoch.to_be_bytes());
            payload.extend_from_slice(&protocol_version.to_be_bytes());
            payload.push(1);
            payload
        }
        DaveFrame::ExternalSenderPackage(payload)
        | DaveFrame::Proposals(payload)
        | DaveFrame::AnnounceCommit(payload)
        | DaveFrame::Welcome(payload) => payload.to_vec(),
    };
    (frame.opcode().value(), payload)
}

pub fn relayed_frame(op: u8, payload: &[u8]) -> Option<DaveFrame> {
    let op = VoiceOpcode::from_value(u32::from(op))?;
    Some(match op {
        VoiceOpcode::DaveExecuteTransition => DaveFrame::ExecuteTransition {
            transition_id: transition_id(payload)?,
        },
        VoiceOpcode::DavePrepareEpoch => {
            let bytes: &[u8; 13] = payload.try_into().ok()?;
            if bytes[12] > 1 {
                return None;
            }
            DaveFrame::PrepareEpoch {
                transition_id: u16::from_be_bytes([bytes[0], bytes[1]]),
                epoch: u64::from_be_bytes(bytes[2..10].try_into().ok()?),
                protocol_version: u16::from_be_bytes([bytes[10], bytes[11]]),
            }
        }
        VoiceOpcode::MlsExternalSenderPackage => DaveFrame::ExternalSenderPackage(payload.into()),
        VoiceOpcode::MlsProposals => DaveFrame::Proposals(payload.into()),
        VoiceOpcode::MlsAnnounceCommit => DaveFrame::AnnounceCommit(payload.into()),
        VoiceOpcode::MlsWelcome => DaveFrame::Welcome(payload.into()),
        _ => return None,
    })
}

fn grant_update(grants: &PeerGrants) -> GrantUpdate {
    GrantUpdate {
        speak: Some(grants.speak),
        video: Some(grants.video),
        stream: Some(grants.stream),
        subscribe: Some(grants.subscribe),
        mute: Some(grants.server_mute),
        deaf: Some(grants.server_deaf),
        priority_speaker: Some(grants.priority_speaker),
        stage_role: None,
    }
}

fn regranted(grants: PeerGrants, update: &GrantUpdate) -> PeerGrants {
    PeerGrants {
        speak: update.speak.unwrap_or(grants.speak),
        stream: update.stream.unwrap_or(grants.stream),
        subscribe: update.subscribe.unwrap_or(grants.subscribe),
        video: update.video.unwrap_or(grants.video),
        priority_speaker: update.priority_speaker.unwrap_or(grants.priority_speaker),
        server_mute: update.mute.unwrap_or(grants.server_mute),
        server_deaf: update.deaf.unwrap_or(grants.server_deaf),
    }
}

impl Room {
    pub(super) fn span_satellite(&self) -> bool {
        self.span.as_ref().is_some_and(SpanRoom::is_satellite)
    }

    pub(super) fn span_remote(&self, key: &RosterKey) -> Option<&RemotePeer> {
        self.span.as_ref()?.remotes.get(key)
    }

    pub(super) fn remote_keys(&self) -> Vec<RosterKey> {
        self.span
            .as_ref()
            .map(|span| span.remotes.keys().cloned().collect())
            .unwrap_or_default()
    }

    pub(super) fn holds_remotes(&self) -> bool {
        self.span
            .as_ref()
            .is_some_and(|span| !span.is_satellite() && !span.remotes.is_empty())
    }

    pub(super) fn span_intercept(&mut self, input: &DaveInput<'_>) -> bool {
        let Some(span) = self.span.as_mut() else {
            return false;
        };
        if let Some(held) = span.held.as_mut() {
            if held.len() < SPAN_HELD_INPUTS_MAX {
                held.push_back(Held::of(input));
            } else {
                tracing::warn!(
                    event = "voice_channel_span_hold_full",
                    room = self.id.0.as_str(),
                    "voice channel hand home hold is full and drops a DAVE input"
                );
            }
            return true;
        }
        if !span.is_satellite() {
            return false;
        }
        if let Some((peer, op, payload)) = control_relay(input)
            && let Some(key) = roster_key(&peer)
        {
            if offers_key_package(op) {
                let roster = &self.roster;
                span.offered.retain(|offered, _| {
                    roster_key(offered).is_some_and(|key| roster.contains(&key))
                });
                span.offered.insert(peer, (op, payload.clone()));
            }
            span.uplink(RoomMessage::DaveRelay {
                conn: key.connection_id,
                direction: RelayDirection::ToHome,
                op,
                payload,
            });
        }
        true
    }

    pub(super) fn span_relay_out(&mut self, keys: &[RosterKey], frame: &DaveFrame) {
        let mut by_owner: BTreeMap<String, Vec<String>> = BTreeMap::new();
        for key in keys {
            if let Some(remote) = self.span_remote(key) {
                by_owner
                    .entry(remote.snapshot.owner.clone())
                    .or_default()
                    .push(key.connection_id.clone());
            }
        }
        if by_owner.is_empty() {
            return;
        }
        let (op, payload) = frame_relay(frame);
        for (_, mut conns) in by_owner {
            let message = if conns.len() == 1 {
                RoomMessage::DaveRelay {
                    conn: conns[0].clone(),
                    direction: RelayDirection::ToClient,
                    op,
                    payload: payload.clone(),
                }
            } else {
                RoomMessage::DaveFanout {
                    conns: conns.clone(),
                    op,
                    payload: payload.clone(),
                }
            };
            let route = conns.swap_remove(0);
            self.mig_relay(&route, message);
        }
    }

    pub(super) fn span_relay_welcomes(&mut self, welcomes: &[(RosterKey, Payload)]) {
        let mut by_owner: BTreeMap<String, Vec<(String, &Payload)>> = BTreeMap::new();
        for (key, payload) in welcomes {
            if let Some(remote) = self.span_remote(key) {
                by_owner
                    .entry(remote.snapshot.owner.clone())
                    .or_default()
                    .push((key.connection_id.clone(), payload));
            }
        }
        for (_, members) in by_owner {
            let payloads: Vec<&[u8]> = members.iter().map(|(_, payload)| &payload[..]).collect();
            if members.len() > 1
                && let Some(payload) = merge_welcomes(&payloads)
            {
                let conns: Vec<String> = members.into_iter().map(|(conn, _)| conn).collect();
                let route = conns[0].clone();
                self.mig_relay(&route, RoomMessage::DaveWelcomes { conns, payload });
                continue;
            }
            for (conn, payload) in members {
                self.mig_relay(
                    &conn,
                    RoomMessage::DaveRelay {
                        conn: conn.clone(),
                        direction: RelayDirection::ToClient,
                        op: DAVE_RELAY_WELCOME_OP,
                        payload: payload.to_vec(),
                    },
                );
            }
        }
    }

    pub(super) fn span_participants(&self) -> Vec<Participant> {
        self.span
            .as_ref()
            .map(|span| {
                span.remotes
                    .keys()
                    .map(|key| Participant {
                        identity: key.identity(),
                        metadata: String::new(),
                        joined_at_ms: 0,
                    })
                    .collect()
            })
            .unwrap_or_default()
    }

    pub(super) fn span_update(
        &mut self,
        matches: impl Fn(&RosterKey) -> bool,
        update: GrantUpdate,
        versions: ControlVersions,
    ) -> usize {
        let Some(span) = self.span.as_mut().filter(|span| !span.is_satellite()) else {
            return 0;
        };
        let mut matched = 0;
        for (key, remote) in &mut span.remotes {
            if matches(key) {
                matched += 1;
                if let Some(admitted) = remote.versions.admit(update, versions) {
                    remote.snapshot.grants = regranted(remote.snapshot.grants, &admitted);
                    self.sink.refresh(key);
                }
            }
        }
        matched
    }

    pub(super) fn span_qos(
        &mut self,
        user_id: u64,
        connection_id: Option<&str>,
        claim: &QosClaim,
    ) -> Vec<Digest> {
        let conns: Vec<String> = self
            .span
            .as_ref()
            .filter(|span| !span.is_satellite())
            .map(|span| {
                span.remotes
                    .keys()
                    .filter(|key| {
                        key.user_id == user_id
                            && connection_id.is_none_or(|conn| conn == key.connection_id)
                    })
                    .map(|key| key.connection_id.clone())
                    .collect()
            })
            .unwrap_or_default();
        let encoded = claim.to_value().to_string();
        if let Some(span) = self.span.as_mut() {
            for remote in span
                .remotes
                .values_mut()
                .filter(|remote| conns.contains(&remote.snapshot.conn))
            {
                crate::migrate::arrival::requalify_peer(&mut remote.snapshot, &encoded);
            }
        }
        conns
            .into_iter()
            .map(|conn| {
                self.mig_qos_peer(&conn, encoded.clone());
                Digest(claim.dg.0)
            })
            .collect()
    }

    pub(super) fn span_remove(&mut self, key: &RosterKey, scope: &RemovalScope) -> bool {
        let bound = self.span_remote(key).is_some_and(|remote| {
            let token = &remote.snapshot.token;
            scope.covers_any(
                &token.jtis,
                token_authorized_us(token.authorized_us, token.issued_at),
            )
        });
        if self.span_satellite() || !bound {
            return false;
        }
        let jtis = self
            .span_remote(key)
            .map(|remote| remote.snapshot.token.jtis.clone())
            .unwrap_or_default();
        self.mig_removed(key, scope.wire());
        self.remove_remote(key, true);
        for held in &jtis {
            self.deny_unused(key, held);
        }
        true
    }

    pub(super) fn span_localized(&mut self, key: &RosterKey) -> bool {
        let Some(span) = self.span.as_mut() else {
            return false;
        };
        let localized = span.remotes.remove(key).is_some();
        if localized {
            self.sink.refresh(key);
            self.mig_refresh(&key.connection_id);
        }
        localized
    }

    fn insert_remote(&mut self, snapshot: PeerSnapshot, roster_pending: bool) -> bool {
        let Some(key) = remote_key(&snapshot) else {
            return false;
        };
        if self.roster.contains(&key) {
            return false;
        }
        let Some(span) = self.span.as_mut() else {
            return false;
        };
        let frames = snapshot.state.clone();
        let previous = span
            .remotes
            .insert(
                key.clone(),
                RemotePeer {
                    snapshot,
                    roster_pending,
                    versions: ControlVersions::default(),
                },
            )
            .map(|remote| remote.snapshot.state);
        let fresh = previous.is_none();
        if fresh {
            self.dave_claim(&key);
            self.roster
                .insert_remote(&key, remote_view(&key, roster_pending));
            self.announce_connect(&key);
        }
        self.broadcast_remote_frames(&key, &previous.unwrap_or_default(), &frames);
        fresh
    }

    pub(super) fn span_published(&mut self, key: &RosterKey) {
        if self.span.is_none() && self.replicating.is_none() {
            return;
        }
        let Some(peer) = self.roster.get(key) else {
            return;
        };
        let frames = super::media::peer_frames(key, peer);
        if let Some(span) = self.span.as_ref().filter(|span| span.is_satellite()) {
            if span.reported.contains_key(&key.connection_id) {
                span.uplink(RoomMessage::Roster(RosterChange::State {
                    conn: key.connection_id.clone(),
                    frames,
                }));
            }
            return;
        }
        self.mig_peer_state(&key.connection_id, frames);
    }

    fn span_restate(&mut self) {
        let locals: Vec<RosterKey> = self
            .roster
            .peers()
            .map(|peer| peer.entry.key.clone())
            .collect();
        for key in &locals {
            self.span_published(key);
        }
        let remotes: Vec<(String, Vec<PeerFrame>)> = self
            .span
            .iter()
            .flat_map(|span| span.remotes.values())
            .map(|remote| (remote.snapshot.conn.clone(), remote.snapshot.state.clone()))
            .collect();
        for (conn, frames) in remotes {
            self.mig_peer_state(&conn, frames);
        }
    }

    fn apply_remote_state(&mut self, key: &RosterKey, frames: Vec<PeerFrame>) {
        let Some(remote) = self
            .span
            .as_mut()
            .and_then(|span| span.remotes.get_mut(key))
        else {
            return;
        };
        let previous = remote.snapshot.state.clone();
        crate::migrate::topology::restate_peer(&mut remote.snapshot, &frames);
        self.broadcast_remote_frames(key, &previous, &frames);
    }

    fn broadcast_remote_frames(
        &mut self,
        key: &RosterKey,
        previous: &[PeerFrame],
        frames: &[PeerFrame],
    ) {
        let microphone = self.remote_microphone(key);
        let mut earlier: Option<Vec<(u8, Value)>> = None;
        for frame in frames {
            if previous.contains(frame) {
                continue;
            }
            let Some((op, d)) = decoded_frame(frame) else {
                continue;
            };
            if silent_value(frame.op, &d) && !reports_ssrc(&d, microphone) {
                let slots =
                    earlier.get_or_insert_with(|| previous.iter().filter_map(frame_slot).collect());
                if !slot_of(frame.op, &d).is_some_and(|slot| slots.contains(&slot)) {
                    continue;
                }
            }
            self.broadcast(Some(key), op, d);
        }
    }

    fn remote_microphone(&self, key: &RosterKey) -> Option<u32> {
        if self.id.is_stream() {
            return None;
        }
        let snapshot = &self.span_remote(key)?.snapshot;
        let grants = snapshot.grants;
        let ssrc = snapshot.assignment.audio_ssrc;
        (ssrc != 0 && grants.speak && !grants.server_mute && !grants.server_deaf).then_some(ssrc)
    }

    pub(super) fn remote_state_frames(
        &self,
        key: &RosterKey,
        op: VoiceOpcode,
        qos_fields: bool,
    ) -> Vec<(VoiceOpcode, Value)> {
        let Some(remote) = self.span_remote(key) else {
            return Vec::new();
        };
        let microphone = self.remote_microphone(key);
        remote
            .snapshot
            .state
            .iter()
            .filter(|frame| frame.op == op.value())
            .filter_map(decoded_frame)
            .filter(|(op, d)| !silent_value(op.value(), d) || reports_ssrc(d, microphone))
            .map(|(op, mut d)| {
                if !qos_fields {
                    super::media::strip_qos_fields(&mut d);
                }
                (op, d)
            })
            .collect()
    }

    fn remove_remote(&mut self, key: &RosterKey, step_dave: bool) -> Option<RemotePeer> {
        let span = self.span.as_mut()?;
        let remote = span.remotes.remove(key)?;
        self.roster.remove_remote(key);
        self.close_move_copies(key);
        self.announce_disconnect(key);
        if self.sink.remove_peer(key) && !self.roster.is_empty() {
            self.codec_inputs_changed(Instant::now());
        }
        if step_dave {
            self.dave_depart(key, remote_view(key, remote.roster_pending));
        }
        Some(remote)
    }

    pub(super) fn span_report(&mut self) {
        let Some(span) = self.span.as_ref().filter(|span| span.is_satellite()) else {
            return;
        };
        let local = Arc::clone(&span.local);
        let current: BTreeMap<String, bool> = self
            .roster
            .peers()
            .filter(|peer| peer.removal_retry.is_none() && peer.leaving.is_none())
            .map(|peer| (peer.entry.key.connection_id.clone(), !peer.roster_pending))
            .collect();
        let mut messages = Vec::new();
        for conn in span.reported.keys() {
            if !current.contains_key(conn) {
                let reason = match span.moving_out.get(conn) {
                    Some(snapshot) => {
                        messages.push(RosterChange::Joined(Box::new(snapshot.clone())));
                        PeerLeftReason::Moved
                    }
                    None => PeerLeftReason::Left,
                };
                messages.push(RosterChange::Left {
                    conn: conn.clone(),
                    reason,
                });
            }
        }
        let request = SnapshotRequest {
            home: local.to_string(),
            topology_epoch: 0,
            home_epoch: 0,
            owners: BTreeMap::new(),
            forward_set: ForwardSet::default(),
            seal: None,
            now_ms: crate::auth::unix_now_ms(),
            replicate: None,
            mark: None,
        };
        let now = Instant::now();
        for (conn, activated) in &current {
            let known = span.reported.get(conn);
            if known.is_none() {
                let Some(peer) = self
                    .roster
                    .peers()
                    .find(|peer| peer.entry.key.connection_id == *conn)
                else {
                    continue;
                };
                let Ok(snapshot) = self.peer_snapshot(peer, &request, now) else {
                    continue;
                };
                messages.push(RosterChange::Joined(Box::new(snapshot)));
            }
            if *activated && known != Some(&true) {
                messages.push(RosterChange::Activated { conn: conn.clone() });
            }
        }
        let Some(span) = self.span.as_mut() else {
            return;
        };
        for change in messages {
            if !span.uplink(RoomMessage::Roster(change)) {
                break;
            }
        }
        span.moving_out.retain(|conn, _| current.contains_key(conn));
        span.reported = current;
    }

    pub(super) fn legacy_moving_out(&mut self, key: &RosterKey) {
        if !self.span_satellite() {
            self.pacing.mark(key.user_id, &key.connection_id);
            self.mig_refresh(&key.connection_id);
            self.mig_replicate();
            return;
        }
        let Some(local) = self.span.as_ref().map(|span| Arc::clone(&span.local)) else {
            return;
        };
        let request = SnapshotRequest {
            home: local.to_string(),
            topology_epoch: 0,
            home_epoch: 0,
            owners: BTreeMap::new(),
            forward_set: ForwardSet::default(),
            seal: None,
            now_ms: crate::auth::unix_now_ms(),
            replicate: None,
            mark: None,
        };
        let Some(snapshot) = self
            .roster
            .get(key)
            .and_then(|peer| self.peer_snapshot(peer, &request, Instant::now()).ok())
        else {
            return;
        };
        if let Some(span) = self.span.as_mut() {
            span.moving_out.insert(key.connection_id.clone(), snapshot);
        }
    }

    fn hold_remote_restore(&self, remote: &RemotePeer) {
        let snapshot = &remote.snapshot;
        let restore = Restore {
            user_id: snapshot.user_id.clone(),
            conn: snapshot.conn.clone(),
            grants: snapshot.grants,
            qos: snapshot.qos.clone(),
            published: snapshot.published.clone(),
            ladder: snapshot.ladder.clone(),
            strikes: snapshot.strikes.clone(),
        };
        if let Ok(user_id) = snapshot.user_id.parse::<u64>() {
            let now_ms = crate::auth::unix_now_ms();
            for (source, strikes) in super::migrate::kept_strikes(&restore.strikes, now_ms) {
                self.deps.qos.merge_strikes(
                    crate::qos::strikes::StrikeKey {
                        user_id,
                        room: self.id.0.clone(),
                        source,
                    },
                    strikes,
                    now_ms,
                );
            }
        }
        self.deps
            .control
            .hold_restore(&self.id, restore, crate::clock::now());
    }

    pub(super) async fn span_command(&mut self, command: SpanCommand) {
        match command {
            SpanCommand::Seed(seed) => self.span_seed(*seed).await,
            SpanCommand::Reseed(reseed) => self.span_reseed(*reseed).await,
            SpanCommand::Rereport { owned } => self.span_rereport(owned),
            SpanCommand::Delta(delta) => self.span_delta(delta).await,
            SpanCommand::Deliver(input) => self.span_deliver(&input),
            SpanCommand::DeliverFanout(fanout) => self.span_deliver_fanout(&fanout),
            SpanCommand::Relayed(input) => self.span_relayed(&input),
            SpanCommand::Remote {
                from,
                owner_epoch,
                change,
            } => {
                self.span_remote_change(&from, owner_epoch, change, false)
                    .await
            }
            SpanCommand::LegacyArrival {
                from,
                owner_epoch,
                peer,
            } => {
                self.span_remote_change(&from, owner_epoch, RosterChange::Joined(peer), true)
                    .await;
            }
            SpanCommand::Hold => self.span_hold(),
            SpanCommand::Resume => self.span_resume(),
            SpanCommand::Demote {
                local,
                uplink,
                reply,
            } => {
                let demoted = self.span_demote(local, uplink);
                let _ = reply.send(demoted);
            }
            SpanCommand::Promote(promotion) => self.span_promote(*promotion),
            SpanCommand::Lapsed(node) => self.span_lapsed(&node),
            SpanCommand::Release { rejoin } => self.span_release(rejoin),
            SpanCommand::RemoteInstalled(conns) => self.span_remote_installed(&conns),
        }
    }

    fn span_remote_installed(&mut self, conns: &[String]) {
        let Some(span) = self.span.as_ref() else {
            return;
        };
        let installed: Vec<RosterKey> = conns
            .iter()
            .filter_map(|conn| span.remote_by_conn(conn).cloned())
            .collect();
        for key in &installed {
            self.sink.refresh(key);
        }
    }

    async fn span_seed(&mut self, seed: SatelliteSeed) {
        if self.span.as_ref().is_some_and(|span| !span.is_satellite()) {
            return;
        }
        let ran_alone: Vec<RosterKey> = if self.span.is_none() {
            self.roster
                .peers()
                .map(|peer| peer.entry.key.clone())
                .collect()
        } else {
            Vec::new()
        };
        let local = Arc::clone(&seed.local);
        let mut span = SpanRoom::home(Arc::clone(&local));
        span.side = Side::Satellite {
            uplink: seed.uplink,
        };
        self.span = Some(span);
        for key in &ran_alone {
            self.evict(key).await;
        }
        if !ran_alone.is_empty() {
            let alone = self.dave.replace_room(self.fresh_dave_room());
            if alone.group().epoch() > 0 {
                let _ = seed.continuity.send(GroupContinuity::FreshGroup);
            }
        }
        for peer in seed.peers {
            if peer.owner != *local {
                self.insert_remote(peer, false);
            }
        }
    }

    async fn span_reseed(&mut self, reseed: SatelliteReseed) {
        let Some(local) = self
            .span
            .as_ref()
            .filter(|span| span.is_satellite())
            .map(|span| Arc::clone(&span.local))
        else {
            return;
        };
        let SatelliteReseed { peers, removed } = reseed;
        let mut fresh = BTreeMap::new();
        let mut owned = Vec::new();
        for peer in peers {
            if peer.owner == *local {
                owned.push(peer);
            } else if let Some(key) = remote_key(&peer) {
                fresh.insert(key, peer);
            }
        }
        for key in self.remote_keys() {
            if !fresh.contains_key(&key) {
                self.remove_remote(&key, false);
            }
        }
        for (key, peer) in fresh {
            if let Some(remote) = self
                .span
                .as_mut()
                .and_then(|span| span.remotes.get_mut(&key))
            {
                let previous = std::mem::take(&mut remote.snapshot.state);
                remote.snapshot = peer;
                let frames = remote.snapshot.state.clone();
                self.broadcast_remote_frames(&key, &previous, &frames);
            } else {
                self.insert_remote(peer, false);
            }
        }
        for peer in &owned {
            if let Some(key) = self.local_key(&peer.conn) {
                self.span_regrant(&key, &peer.grants).await;
            }
        }
        for conn in &removed {
            if let Some(key) = self.local_key(conn) {
                self.remove_participant(&key, &RemovalScope::every(), RemovalCause::Removed)
                    .await;
            }
        }
    }

    fn span_rereport(&mut self, owned: Vec<String>) {
        let Some(span) = self.span.as_mut().filter(|span| span.is_satellite()) else {
            return;
        };
        span.reported = owned.iter().map(|conn| (conn.clone(), false)).collect();
        self.span_report();
        let kept: Vec<RosterKey> = owned
            .iter()
            .filter_map(|conn| self.local_key(conn))
            .collect();
        for key in &kept {
            self.span_published(key);
        }
        let roster = &self.roster;
        let Some(span) = self.span.as_mut() else {
            return;
        };
        span.offered
            .retain(|offered, _| roster_key(offered).is_some_and(|key| roster.contains(&key)));
        for (peer, (op, payload)) in &span.offered {
            let Some(key) = roster_key(peer) else {
                continue;
            };
            span.uplink(RoomMessage::DaveRelay {
                conn: key.connection_id,
                direction: RelayDirection::ToHome,
                op: *op,
                payload: payload.clone(),
            });
        }
    }

    fn local_key(&self, conn: &str) -> Option<RosterKey> {
        self.roster
            .peers()
            .map(|peer| &peer.entry.key)
            .find(|key| key.connection_id == conn)
            .cloned()
    }

    fn span_lapsed(&mut self, node: &str) {
        let lapsed: Vec<RosterKey> = self
            .span
            .as_ref()
            .filter(|span| !span.is_satellite())
            .map(|span| {
                span.remotes
                    .iter()
                    .filter(|(_, remote)| remote.snapshot.owner == node)
                    .map(|(key, _)| key.clone())
                    .collect()
            })
            .unwrap_or_default();
        for key in lapsed {
            self.drop_remote_for_owner(&key);
        }
    }

    fn drop_remote_for_owner(&mut self, key: &RosterKey) {
        if self.remove_remote(key, true).is_some() {
            self.emit_left(
                Participant {
                    identity: key.identity(),
                    metadata: String::new(),
                    joined_at_ms: 0,
                },
                crate::control::events::LeaveReason::ServerShutdown,
            );
        }
    }

    fn span_release(&mut self, rejoin: bool) {
        let remotes = self.remote_keys();
        if rejoin || self.span_satellite() {
            for key in &remotes {
                self.remove_remote(key, false);
            }
            self.span = None;
            self.stop_replicating();
            self.stop_all(
                super::room::StopCause::Retired,
                crate::signalling::session::SERVER_CRASHED,
                crate::signalling::session::reason::SERVER_UNAVAILABLE,
            );
            return;
        }
        self.stop_replicating();
        self.flush_gate_all();
        self.span_resume();
        for key in &remotes {
            self.drop_remote_for_owner(key);
        }
        self.span = None;
    }

    async fn span_delta(&mut self, delta: RoomDelta) {
        if !self.span_satellite() {
            return;
        }
        match delta {
            RoomDelta::PeerJoined(peer) => {
                let local = self
                    .span
                    .as_ref()
                    .map(|span| Arc::clone(&span.local))
                    .unwrap_or_else(|| Arc::from(""));
                if peer.owner != *local {
                    if let Some(key) = remote_key(&peer)
                        && let Some(remote) = self
                            .span
                            .as_mut()
                            .and_then(|span| span.remotes.get_mut(&key))
                    {
                        remote.snapshot = *peer;
                        self.sink.refresh(&key);
                        return;
                    }
                    self.insert_remote(*peer, false);
                }
            }
            RoomDelta::PeerLeft {
                conn,
                reason,
                removal,
            } => {
                let remote = self
                    .span
                    .as_ref()
                    .and_then(|span| span.remote_by_conn(&conn))
                    .cloned();
                if let Some(key) = remote {
                    self.remove_remote(&key, false);
                    return;
                }
                let local = self
                    .roster
                    .peers()
                    .map(|peer| peer.entry.key.clone())
                    .find(|key| key.connection_id == conn);
                if let Some(key) = local
                    && reason == PeerLeftReason::Removed
                    && !self
                        .remove_participant(
                            &key,
                            &RemovalScope::kept(removal),
                            RemovalCause::Removed,
                        )
                        .await
                {
                    self.span_reannounce(&key.connection_id);
                }
            }
            RoomDelta::PeerGrants { conn, grants } => {
                let local = self
                    .roster
                    .peers()
                    .map(|peer| peer.entry.key.clone())
                    .find(|key| key.connection_id == conn);
                if let Some(key) = local {
                    self.span_regrant(&key, &grants).await;
                    return;
                }
                let Some(span) = self.span.as_mut() else {
                    return;
                };
                if let Some(key) = span.remote_by_conn(&conn).cloned()
                    && let Some(remote) = span.remotes.get_mut(&key)
                {
                    remote.snapshot.grants = grants;
                    self.sink.refresh(&key);
                }
            }
            RoomDelta::PeerState { conn, frames } => {
                let remote = self
                    .span
                    .as_ref()
                    .and_then(|span| span.remote_by_conn(&conn).cloned());
                if let Some(key) = remote {
                    self.apply_remote_state(&key, frames);
                }
            }
            RoomDelta::QosPeer { conn, claim } => {
                let local = self
                    .roster
                    .peers()
                    .map(|peer| peer.entry.key.clone())
                    .find(|key| key.connection_id == conn);
                let encoded = claim;
                let claim = serde_json::from_str(&encoded)
                    .ok()
                    .and_then(|value| QosClaim::from_value(&value).ok());
                match (local, claim) {
                    (Some(key), Some(claim)) => {
                        self.qos_apply_claim(&key, &claim, "control", Lowering::Immediate)
                            .await;
                    }
                    (None, Some(_)) => {
                        if let Some(remote) = self.span.as_mut().and_then(|span| {
                            span.remotes
                                .values_mut()
                                .find(|remote| remote.snapshot.conn == conn)
                        }) {
                            crate::migrate::arrival::requalify_peer(&mut remote.snapshot, &encoded);
                        }
                    }
                    _ => {}
                }
            }
            RoomDelta::DaveRoster { members } => {
                for member in members {
                    let Ok(user_id) = member.user_id.parse() else {
                        continue;
                    };
                    let key = RosterKey {
                        user_id,
                        connection_id: member.conn,
                    };
                    if let Some(remote) = self
                        .span
                        .as_mut()
                        .and_then(|span| span.remotes.get_mut(&key))
                    {
                        remote.roster_pending = member.roster_pending;
                        self.roster.set_remote_pending(&key, member.roster_pending);
                    }
                }
            }
            RoomDelta::Dave { .. } | RoomDelta::SinkWants { .. } | RoomDelta::QosRoom(_) => {}
        }
    }

    fn span_reannounce(&mut self, conn: &str) {
        let Some(span) = self.span.as_mut().filter(|span| span.is_satellite()) else {
            return;
        };
        span.reported.remove(conn);
        self.span_report();
    }

    pub(super) async fn span_regrant(&mut self, key: &RosterKey, grants: &PeerGrants) {
        let unchanged = self.roster.get(key).is_none_or(|peer| {
            let grant = peer.entry.grant;
            grant.speak == grants.speak
                && grant.video == grants.video
                && grant.stream == grants.stream
                && grant.subscribe == grants.subscribe
                && grant.mute == grants.server_mute
                && grant.deaf == grants.server_deaf
                && grant.priority_speaker == grants.priority_speaker
        });
        if !unchanged {
            self.set_permissions(key, grant_update(grants)).await;
        }
    }

    fn span_deliver(&mut self, input: &RelayedInput) {
        if !self.span_satellite() {
            return;
        }
        let Some(frame) = relayed_frame(input.op, &input.payload) else {
            return;
        };
        self.deliver_dave(&input.peer, frame);
    }

    fn span_deliver_fanout(&mut self, fanout: &RelayedFanout) {
        if !self.span_satellite() {
            return;
        }
        let Some(frame) = relayed_frame(fanout.op, &fanout.payload) else {
            return;
        };
        for peer in &fanout.peers {
            self.deliver_dave(peer, frame.clone());
        }
    }

    fn span_relayed(&mut self, input: &RelayedInput) {
        if self.span.as_ref().is_none_or(SpanRoom::is_satellite) {
            return;
        }
        let Some(key) = roster_key(&input.peer).filter(|key| self.span_remote(key).is_some())
        else {
            return;
        };
        let Some(control) = relayed_control(input.op, &input.payload) else {
            return;
        };
        let peer = peer_key(&key);
        if matches!(
            control,
            DaveControl::KeyPackage(_) | DaveControl::EarlyKeyPackage(_)
        ) {
            self.dave.metrics_mut().key_package(&peer, Instant::now());
        }
        self.step_dave(control.input(&peer));
    }

    async fn span_remote_change(
        &mut self,
        from: &Arc<str>,
        owner_epoch: u64,
        change: RosterChange,
        legacy: bool,
    ) {
        if self.span.as_ref().is_some_and(SpanRoom::is_satellite) || !self.ensure_home_span() {
            return;
        }
        match change {
            RosterChange::Joined(mut peer) => {
                peer.owner = from.to_string();
                peer.owner_epoch = owner_epoch.max(1);
                if legacy && self.span_legacy_arrival(peer.as_ref()).await {
                    return;
                }
                if let Some(key) = remote_key(&peer)
                    && self.roster.contains(&key)
                    && self.moves.holds(&key)
                {
                    self.moves.arrived(&key, peer);
                    return;
                }
                if let Some(key) = remote_key(&peer)
                    && let Some(remote) = self
                        .span
                        .as_mut()
                        .and_then(|span| span.remotes.get_mut(&key))
                {
                    let grants = remote.snapshot.grants;
                    let previous = std::mem::take(&mut remote.snapshot.state);
                    remote.snapshot = *peer;
                    remote.snapshot.grants = grants;
                    let frames = remote.snapshot.state.clone();
                    self.broadcast_remote_frames(&key, &previous, &frames);
                    self.mig_refresh(&key.connection_id);
                    return;
                }
                let conn = peer.conn.clone();
                self.insert_remote(*peer, true);
                self.mig_refresh(&conn);
            }
            RosterChange::State { conn, frames } => {
                let Some(key) = self.owned_remote(from, &conn) else {
                    return;
                };
                self.apply_remote_state(&key, frames.clone());
                self.mig_peer_state(&conn, frames);
            }
            RosterChange::Activated { conn } => {
                let Some(span) = self.span.as_mut() else {
                    return;
                };
                let Some(key) = span.remote_by_conn(&conn).cloned() else {
                    return;
                };
                let Some(remote) = span
                    .remotes
                    .get_mut(&key)
                    .filter(|remote| remote.snapshot.owner == **from)
                else {
                    return;
                };
                if !std::mem::replace(&mut remote.roster_pending, false) {
                    return;
                }
                self.roster.activate_remote(&key);
                self.dave_joined(&key);
            }
            RosterChange::Left { conn, reason } => {
                self.moves.left_elsewhere(&conn, from);
                let Some(key) = self.span.as_ref().and_then(|span| {
                    span.remote_by_conn(&conn)
                        .filter(|key| {
                            span.remotes
                                .get(key)
                                .is_some_and(|remote| remote.snapshot.owner == **from)
                        })
                        .cloned()
                }) else {
                    return;
                };
                match reason {
                    PeerLeftReason::Moved => {
                        self.mig_moved(&key);
                        self.pacing.mark(key.user_id, &key.connection_id);
                        if let Some(remote) = self.span_remote(&key).cloned() {
                            self.hold_remote_restore(&remote);
                        }
                    }
                    PeerLeftReason::Removed => {
                        if let Some(remote) = self.span_remote(&key) {
                            let token = &remote.snapshot.token;
                            let removal = PeerRemoval::AuthorizedThrough(token_authorized_us(
                                token.authorized_us,
                                token.issued_at,
                            ));
                            self.mig_removed(&key, removal);
                        }
                    }
                    _ => {}
                }
                self.remove_remote(&key, true);
            }
        }
    }

    async fn span_legacy_arrival(&mut self, snapshot: &PeerSnapshot) -> bool {
        let Some(key) = remote_key(snapshot) else {
            return false;
        };
        if self.roster.contains(&key) {
            if self.moves.holds(&key) || self.arriving.contains_key(&key) {
                return false;
            }
            let Some(mut peer) = self.roster.remove(&key) else {
                return false;
            };
            Self::close_session(&mut peer, VoiceCloseCode::Disconnected, "");
            self.release_peer_timers(&mut peer);
            self.release_replay(&mut peer);
            self.dave_replaced(&key, &peer);
            self.sink.forget_subscriber(&key);
            let versions = peer.control.versions;
            if let Some(span) = self.span.as_mut() {
                span.remotes.insert(
                    key.clone(),
                    RemotePeer {
                        snapshot: snapshot.clone(),
                        roster_pending: true,
                        versions,
                    },
                );
            }
            self.roster.insert_remote(&key, remote_view(&key, true));
            self.mig_refresh(&key.connection_id);
            self.sink.refresh(&key);
            self.codec_inputs_changed(Instant::now());
            self.withdraw_media(&peer.entry).await;
            tracing::info!(
                event = "voice_channel_legacy_arrival",
                room = self.id.0.as_str(),
                owner = snapshot.owner.as_str(),
                "voice channel transferred a legacy participant to the node it reconnected to"
            );
            return true;
        }
        let Some(remote) = self
            .span
            .as_ref()
            .and_then(|span| span.remotes.get(&key))
            .filter(|remote| remote.snapshot.owner != snapshot.owner)
            .cloned()
        else {
            return false;
        };
        self.roster.remove_remote(&key);
        let peer = peer_key(&key);
        self.dave.metrics_mut().left(&peer);
        self.step_dave(DaveInput::MemberReplaced {
            key: &peer,
            peer: &remote_view(&key, remote.roster_pending),
        });
        if let Some(span) = self.span.as_mut() {
            span.remotes.insert(
                key.clone(),
                RemotePeer {
                    snapshot: snapshot.clone(),
                    roster_pending: true,
                    versions: remote.versions,
                },
            );
        }
        self.roster.insert_remote(&key, remote_view(&key, true));
        self.mig_refresh(&key.connection_id);
        self.sink.refresh(&key);
        true
    }

    pub(super) fn dave_take_over(&mut self, key: &RosterKey) {
        if self.span_satellite() {
            return;
        }
        let Some(remote) = self.span_remote(key).cloned() else {
            return;
        };
        self.roster.remove_remote(key);
        let peer = peer_key(key);
        self.dave.metrics_mut().left(&peer);
        self.step_dave(DaveInput::MemberReplaced {
            key: &peer,
            peer: &remote_view(key, remote.roster_pending),
        });
        self.mig_refresh(&key.connection_id);
    }

    fn dave_rebind(&mut self, key: &RosterKey, adopted: bool) {
        if adopted && let Some(attached) = self.roster.remove(key) {
            let peer = peer_key(key);
            self.dave.metrics_mut().left(&peer);
            self.step_dave(DaveInput::MemberReplaced {
                key: &peer,
                peer: &peer_view(key, false),
            });
            self.roster.insert(attached);
        }
        if self
            .roster
            .get(key)
            .is_some_and(|peer| !peer.roster_pending && peer.leaving.is_none())
        {
            self.dave_joined(key);
        }
    }

    pub(super) fn ensure_home_span(&mut self) -> bool {
        if self.span.is_none() {
            let Some(local) = self.replicating_home() else {
                return false;
            };
            self.span = Some(SpanRoom::home(local));
        }
        true
    }

    fn span_hold(&mut self) {
        if !self.ensure_home_span() {
            return;
        }
        let Some(span) = self.span.as_mut().filter(|span| !span.is_satellite()) else {
            return;
        };
        if span.held.is_none() {
            span.held = Some(VecDeque::new());
            self.mig_sync_rosters();
        }
    }

    fn span_resume(&mut self) {
        let Some(held) = self.span.as_mut().and_then(|span| span.held.take()) else {
            return;
        };
        for item in held {
            self.replay_held(item);
        }
    }

    fn replay_held(&mut self, item: Held) {
        let step = |room: &mut Self, input: DaveInput<'_>| room.step_dave(input);
        match item {
            Held::Control { key, control, .. } => step(self, control.input(&key)),
            Held::Joined { key, .. } => step(self, DaveInput::MemberJoined { key: &key }),
            Held::Left {
                key,
                view,
                replaced,
                ..
            } => {
                if replaced {
                    step(
                        self,
                        DaveInput::MemberReplaced {
                            key: &key,
                            peer: &view,
                        },
                    );
                } else {
                    step(
                        self,
                        DaveInput::MemberLeft {
                            key: &key,
                            peer: &view,
                        },
                    );
                }
            }
            Held::Drive { key, .. } => step(self, DaveInput::Drive { key: &key }),
            Held::Reset { key, .. } => step(self, DaveInput::AnnounceReset { key: &key }),
            Held::Timer {
                timer, generation, ..
            } => step(self, DaveInput::TimerExpired { timer, generation }),
            Held::Rounds { held: true, .. } => step(self, DaveInput::HoldRounds),
            Held::Rounds { held: false, .. } => step(self, DaveInput::ReleaseRounds),
        }
    }

    fn span_demote(
        &mut self,
        local: Arc<str>,
        uplink: mpsc::UnboundedSender<RoomMessage>,
    ) -> Demoted {
        self.flush_pacing();
        self.mig_replicate();
        let roster = self.mig_sent_roster();
        let held = self
            .span
            .as_mut()
            .and_then(|span| span.held.take())
            .unwrap_or_default();
        let demotion = self.dave.demote();
        for cancel in demotion.cancels {
            self.apply_dave(vec![cancel]);
        }
        let request = SnapshotRequest {
            home: local.to_string(),
            topology_epoch: 0,
            home_epoch: 0,
            owners: BTreeMap::new(),
            forward_set: ForwardSet::default(),
            seal: None,
            now_ms: crate::auth::unix_now_ms(),
            replicate: None,
            mark: None,
        };
        let now = Instant::now();
        let mut peers: Vec<PeerSnapshot> = self
            .roster
            .peers()
            .filter(|peer| peer.removal_retry.is_none() && peer.leaving.is_none())
            .filter_map(|peer| self.peer_snapshot(peer, &request, now).ok())
            .collect();
        let remotes: Vec<PeerSnapshot> = self
            .span
            .as_ref()
            .map(|span| {
                span.remotes
                    .values()
                    .map(|remote| remote.snapshot.clone())
                    .collect()
            })
            .unwrap_or_default();
        peers.extend(remotes);
        self.stop_replicating_for_demote();
        let dave = self.dave.replace_room(self.fresh_dave_room());
        let span = self
            .span
            .get_or_insert_with(|| SpanRoom::home(Arc::clone(&local)));
        span.local = local;
        span.side = Side::Satellite { uplink };
        span.reported = BTreeMap::new();
        self.span_report();
        for item in held {
            let Held::Control { key, control } = item else {
                continue;
            };
            let input = control.input(&key);
            if let Some((key, op, payload)) = control_relay(&input)
                && let Some(key) = roster_key(&key)
                && let Some(span) = self.span.as_ref()
            {
                span.uplink(RoomMessage::DaveRelay {
                    conn: key.connection_id,
                    direction: RelayDirection::ToHome,
                    op,
                    payload,
                });
            }
        }
        Demoted {
            peers,
            roster,
            dave,
        }
    }

    fn span_promote(&mut self, promotion: Promotion) {
        let Promotion {
            local,
            dave,
            peers,
            roster,
            replicate,
            now_ms,
            continuity,
        } = promotion;
        let baseline = roster.clone();
        let sequenced: BTreeMap<String, PeerGrants> = peers
            .iter()
            .map(|peer| (peer.conn.clone(), peer.grants))
            .collect();
        let mut span = self
            .span
            .take()
            .unwrap_or_else(|| SpanRoom::home(Arc::clone(&local)));
        span.side = Side::Home;
        span.local = Arc::clone(&local);
        span.held = None;
        span.reported.clear();
        let offered = std::mem::take(&mut span.offered);
        let mut known: BTreeSet<RosterKey> = span.remotes.keys().cloned().collect();
        self.span = Some(span);
        let mut rebound = Vec::new();
        for peer in &peers {
            let Some(key) = remote_key(peer) else {
                continue;
            };
            if peer.owner == *local {
                continue;
            }
            if let Some(attached) = self.roster.get(&key) {
                if !attached.dave_keyed {
                    rebound.push(key);
                }
                continue;
            }
            known.remove(&key);
            let pending = baseline.as_ref().is_some_and(|baseline| {
                baseline
                    .get(&peer_key(&key))
                    .is_none_or(|view| view.roster_pending)
            });
            if !self.insert_remote(peer.clone(), pending)
                && let Some(remote) = self
                    .span
                    .as_mut()
                    .and_then(|span| span.remotes.get_mut(&key))
            {
                remote.snapshot = peer.clone();
                remote.roster_pending = pending;
                self.roster.set_remote_pending(&key, pending);
            }
        }
        for stale in known {
            self.remove_remote(&stale, false);
        }
        self.pacing.close_wave();
        let previous = self.dave.replace_room(dave);
        drop(previous);
        let keyed = self.roster.peers().any(|peer| peer.dave_keyed)
            || baseline
                .iter()
                .flatten()
                .any(|(_, view)| !view.roster_pending);
        if self.dave.epoch() > 0 {
            let _ = continuity.send(GroupContinuity::Kept);
        } else if keyed {
            let _ = continuity.send(GroupContinuity::FreshGroup);
        }
        self.mig_arm(replicate, &local, now_ms, roster.as_ref());
        self.mig_sequence_unknown(&sequenced);
        self.span_restate();
        self.dave.replicate(true);
        for output in self.dave.promote() {
            self.apply_dave(vec![output]);
        }
        self.step_dave(DaveInput::HoldRounds);
        let current = self.roster.dave().clone();
        let mut departed: BTreeMap<PeerKey, PeerView> = baseline
            .iter()
            .flatten()
            .filter(|(key, _)| !current.contains_key(*key))
            .map(|(key, view)| (key.clone(), view.clone()))
            .collect();
        let adopted: BTreeSet<PeerKey> = self
            .dave
            .group()
            .map(|group| group.known_peers().cloned().collect())
            .unwrap_or_default();
        for key in &adopted {
            if current.contains_key(key) || departed.contains_key(key) {
                continue;
            }
            if let Some(roster_key) = roster_key(key) {
                departed.insert(key.clone(), peer_view(&roster_key, false));
            }
        }
        for (key, view) in &departed {
            self.step_dave(DaveInput::MemberLeft { key, peer: view });
        }
        let unannounced: Vec<RosterKey> = self
            .roster
            .peers()
            .filter(|peer| !peer.roster_pending && peer.leaving.is_none())
            .map(|peer| peer.entry.key.clone())
            .filter(|key| {
                !adopted.contains(&peer_key(key))
                    && baseline
                        .as_ref()
                        .and_then(|baseline| baseline.get(&peer_key(key)))
                        .is_none_or(|view| view.roster_pending)
            })
            .collect();
        for key in &unannounced {
            if !self.dave.room().holds_key_package(&peer_key(key)) {
                self.dave_joined(key);
            }
        }
        for key in &rebound {
            self.dave_rebind(key, adopted.contains(&peer_key(key)));
        }
        self.offer_again(offered);
        if self.dave.room().rounds_held() {
            self.release_rounds();
        }
    }

    fn offer_again(&mut self, offered: BTreeMap<String, (u8, Vec<u8>)>) {
        for (peer, (op, payload)) in offered {
            let local = roster_key(&peer).is_some_and(|key| self.roster.contains(&key));
            let held = self
                .dave
                .group()
                .is_none_or(|state| state.holds_key_package(&peer));
            if !local || held {
                continue;
            }
            let Some(control) = relayed_control(op, &payload) else {
                continue;
            };
            self.step_dave(control.input(&peer));
        }
    }

    fn owned_remote(&self, from: &str, conn: &str) -> Option<RosterKey> {
        let span = self.span.as_ref()?;
        let key = span.remote_by_conn(conn)?;
        span.remotes
            .get(key)
            .is_some_and(|remote| remote.snapshot.owner == from)
            .then(|| key.clone())
    }

    fn fresh_dave_room(&self) -> DaveRoom {
        DaveRoom::new(&self.channel_id.to_string(), VOICE_DAVE_PROTOCOL_VERSION)
            .expect("a placeholder DAVE room starts like the room's own")
    }
}

pub fn dave_roster_of(
    members: &[fluxer_voice_protocol::link::room::DaveRosterMember],
) -> DaveRoster {
    members
        .iter()
        .map(|member| {
            (
                peer_key_of(&member.user_id, &member.conn),
                PeerView {
                    user_id: member.user_id.clone(),
                    session_id: member.conn.clone(),
                    roster_pending: member.roster_pending,
                    dave_protocol_version: member.dave_protocol_version,
                },
            )
        })
        .collect()
}
