// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::time::Duration;

use fluxer_voice_protocol::direct::{
    DirectCandidate, DirectEnd, DirectEndReason, DirectGrant, DirectIceServers, DirectOffer,
    DirectPeer, DirectPrepare, DirectRole, DirectRoomMode, DirectState, DirectStatus,
    DirectStatusReason, VOICE_DIRECT_LINKS_MAX, VOICE_DIRECT_MESH_MEMBERS_MAX,
    VOICE_DIRECT_MESH_RETRY_MS, VOICE_DIRECT_UNREACHABLE_RETRIES_PER_HOUR,
    VOICE_DIRECT_UNREACHABLE_RETRY_MS,
};
use fluxer_voice_protocol::signalling::{VoiceCloseCode, VoiceOpcode};
use tokio::time::Instant;

use crate::auth::unix_now;
use crate::channel::api::RosterKey;
use crate::channel::direct::{
    DIRECT_RENEW_BEFORE, DirectTimer, LinkSignal, Member, Relay, SideGrant, StatusAdmission,
    effective_consent, effective_relay_only,
};
use crate::channel::room::{Room, TimerKind};
use crate::channel::roster::TimerId;

pub const MESH_UNAVAILABLE_REASON: &str = crate::signalling::session::reason::DIRECT_UNAVAILABLE;
const UNREACHABLE_RETRY: Duration = Duration::from_millis(VOICE_DIRECT_UNREACHABLE_RETRY_MS as u64);
const UNREACHABLE_WINDOW: Duration = Duration::from_secs(60 * 60);
const ADOPT_WINDOW: Duration = Duration::from_secs(30);
const ADOPTING_MAX: usize = VOICE_DIRECT_MESH_MEMBERS_MAX * (VOICE_DIRECT_MESH_MEMBERS_MAX - 1) / 2;

type LinkKey = (RosterKey, RosterKey);

#[derive(Clone, Debug, PartialEq, Eq)]
enum LinkState {
    Preparing { connected: [bool; 2] },
    Up,
    Retrying { retry_at: Instant },
    Unreachable { next_at: Instant },
}

#[derive(Debug)]
struct Link {
    id: String,
    generation: u32,
    members: [Member; 2],
    signal: LinkSignal,
    state: LinkState,
    deadline: Option<TimerId>,
    renew: Option<TimerId>,
    ice_expires_at: Instant,
    servers_rev: u32,
    grant_rev: u32,
    grants: Option<[SideGrant; 2]>,
    frozen: bool,
    failures: u32,
    retries: VecDeque<Instant>,
}

impl Link {
    fn side_of(&self, key: &RosterKey) -> Option<usize> {
        self.members.iter().position(|member| member.key == *key)
    }

    fn live(&self) -> bool {
        matches!(self.state, LinkState::Preparing { .. } | LinkState::Up)
    }
}

#[derive(Debug, Default)]
pub struct DirectMesh {
    links: BTreeMap<LinkKey, Link>,
    disabled: bool,
    moving: BTreeSet<RosterKey>,
    adopting: BTreeMap<String, (u32, RosterKey)>,
    adopt_until: Option<Instant>,
}

fn adopted_rev(previous: u32) -> u32 {
    u32::try_from(unix_now())
        .unwrap_or(u32::MAX)
        .max(previous.saturating_add(1))
}

fn link_key(first: &RosterKey, second: &RosterKey) -> LinkKey {
    if first <= second {
        (first.clone(), second.clone())
    } else {
        (second.clone(), first.clone())
    }
}

impl Room {
    pub(super) fn mesh_members_max(&self) -> usize {
        self.roster
            .peers()
            .filter_map(|peer| peer.direct.and_then(|claim| claim.mesh_max))
            .map(|max| usize::try_from(max).unwrap_or(usize::MAX))
            .min()
            .unwrap_or(VOICE_DIRECT_MESH_MEMBERS_MAX)
            .min(VOICE_DIRECT_MESH_MEMBERS_MAX)
    }

    pub(super) fn mesh_admits(
        &mut self,
        key: &RosterKey,
        mesh: Option<u32>,
        relay_only: bool,
    ) -> Result<(), crate::channel::api::ChannelError> {
        let empty = self.roster.is_empty()
            && self.reservations.keys().all(|reserved| reserved == key)
            && self.pending.is_none()
            && self.admissions.is_empty();
        self.direct_room_mode_for(mesh.is_some(), empty)?;
        if !self.direct_mesh_room() {
            return Ok(());
        }
        if !self.deps.direct.usable() || (relay_only && !self.deps.direct.relays()) {
            return Err(crate::channel::api::ChannelError::DirectUnavailable);
        }
        if self.roster.contains(key) {
            return Ok(());
        }
        let max = mesh
            .map(|max| usize::try_from(max).unwrap_or(usize::MAX))
            .unwrap_or(VOICE_DIRECT_MESH_MEMBERS_MAX)
            .min(self.mesh_members_max());
        let others: BTreeSet<&RosterKey> = self
            .roster
            .peers()
            .filter(|peer| {
                peer.leaving.is_none()
                    && (peer.session().is_some()
                        || (peer.grace.is_some() && peer.entry.key.user_id != key.user_id))
            })
            .map(|peer| &peer.entry.key)
            .chain(self.reservations.keys())
            .chain(self.pending.as_ref().map(|pending| &pending.entry.key))
            .chain(self.admissions.iter().map(|waiting| &waiting.request.key))
            .filter(|other| *other != key)
            .collect();
        if others.len() + 1 > max {
            return Err(crate::channel::api::ChannelError::RoomFull);
        }
        Ok(())
    }

    pub(super) fn mesh_arriving(&mut self, mesh: bool) {
        if mesh && self.direct.room_mode.is_none() {
            self.direct.room_mode = Some(DirectRoomMode::Mesh);
        }
        if self.direct_mesh_room() {
            self.direct.mesh.adopt_until = Some(Instant::now() + ADOPT_WINDOW);
        }
    }

    pub(super) fn mesh_moving(&mut self, key: &RosterKey) {
        if self.direct_mesh_room() {
            self.direct.mesh.moving.insert(key.clone());
        }
    }

    fn mesh_adopting(&self, now: Instant) -> bool {
        self.direct
            .mesh
            .adopt_until
            .is_some_and(|until| now < until)
    }

    fn mesh_forget(&mut self, key: &LinkKey) {
        if let Some(link) = self.direct.mesh.links.remove(key) {
            self.timers.cancel(link.deadline);
            self.timers.cancel(link.renew);
        }
    }

    fn mesh_frozen(&self) -> bool {
        self.span.is_some()
            || self.replicating.is_some()
            || self.roster.has_remote()
            || !self.moves.is_empty()
            || !self.arriving.is_empty()
    }

    fn mesh_members(&self) -> Vec<Member> {
        let mut members: Vec<Member> = self
            .roster
            .peers()
            .filter(|peer| {
                peer.direct_negotiated
                    && peer.direct.is_some_and(|claim| claim.mesh_capable())
                    && peer.session().is_some()
                    && !peer.roster_pending
                    && peer.leaving.is_none()
            })
            .map(|peer| Member {
                key: peer.entry.key.clone(),
                generation: peer.entry.generation,
            })
            .collect();
        members.sort_by_key(|member| member.generation);
        members
    }

    fn mesh_end(&mut self, key: &LinkKey, reason: DirectEndReason, retry_after_ms: Option<u32>) {
        let Some(link) = self.direct.mesh.links.get_mut(key) else {
            return;
        };
        let deadline = link.deadline.take();
        let renew = link.renew.take();
        let end = DirectEnd {
            direct_id: link.id.clone(),
            generation: link.generation,
            reason,
            retry_after_ms,
        };
        let members = link.members.clone();
        self.timers.cancel(deadline);
        self.timers.cancel(renew);
        for member in &members {
            self.direct_send(&member.key, VoiceOpcode::DirectEnd, end.to_value());
        }
        self.deps.metrics.direct.end(reason);
    }

    fn mesh_drop(&mut self, key: &LinkKey, reason: DirectEndReason) {
        self.mesh_end(key, reason, None);
        self.direct.mesh.links.remove(key);
    }

    fn mesh_withdraw(&mut self, key: &LinkKey, now: Instant) {
        if !self.direct.mesh.links.get(key).is_some_and(Link::live) {
            return;
        }
        if self.mesh_frozen() {
            if let Some(link) = self.direct.mesh.links.get_mut(key) {
                let deadline = link.deadline.take();
                let renew = link.renew.take();
                self.timers.cancel(deadline);
                self.timers.cancel(renew);
            }
        } else {
            self.mesh_end(key, DirectEndReason::Withdrawn, None);
        }
        if let Some(link) = self.direct.mesh.links.get_mut(key) {
            let index = usize::try_from(link.failures)
                .unwrap_or(usize::MAX)
                .min(VOICE_DIRECT_MESH_RETRY_MS.len() - 1);
            link.state = LinkState::Retrying {
                retry_at: now + Duration::from_millis(u64::from(VOICE_DIRECT_MESH_RETRY_MS[index])),
            };
        }
    }

    fn mesh_relay_unavailable(&self, key: &RosterKey) -> bool {
        !self.deps.direct.relays() && self.roster.get(key).is_some_and(effective_relay_only)
    }

    fn mesh_prepare(&mut self, key: LinkKey, members: [Member; 2], now: Instant) {
        let Some(grants) = self.direct_side_grants(&members) else {
            return;
        };
        let claims: Vec<_> = members
            .iter()
            .filter_map(|member| self.direct_claim(&member.key))
            .collect();
        let relay_only = members.clone().map(|member| {
            self.roster
                .get(&member.key)
                .is_some_and(effective_relay_only)
        });
        let Some((id, generation)) = self.direct_new_id() else {
            return;
        };
        let probe_ms = self.direct_probe_ms(&claims);
        let ttl_s = self.deps.direct.ice_ttl_s;
        let expires_unix = unix_now().saturating_add(u64::from(ttl_s));
        let mut prepares = Vec::with_capacity(2);
        for (side, member) in members.iter().enumerate() {
            let other = &members[1 - side];
            let prepare = DirectPrepare {
                direct_id: id.clone(),
                generation,
                mode: DirectRoomMode::Mesh,
                peer: DirectPeer {
                    user_id: other.key.user_id.to_string(),
                    connection_id: other.key.connection_id.clone(),
                },
                role: if side == 0 {
                    DirectRole::Controlling
                } else {
                    DirectRole::Controlled
                },
                probe_ms,
                relay_only: relay_only[side],
                ice_servers: self.direct_ice_servers(
                    &member.key,
                    &id,
                    relay_only[side],
                    expires_unix,
                ),
                ice_expires_ms: u64::from(ttl_s) * 1_000,
                servers_rev: 1,
                peer_video: grants[side].peer_video.clone(),
                grant_rev: 1,
                grant: grants[side].grant.clone(),
                peer_grant: grants[side].peer_grant.clone(),
            };
            if prepare.validate().is_err() {
                tracing::warn!(
                    event = "voice_direct_mesh_prepare_invalid",
                    room = self.id.0.as_str(),
                    "voice mesh link prepare did not validate"
                );
                return;
            }
            prepares.push((member.key.clone(), prepare));
        }
        let previous = self.direct.mesh.links.remove(&key);
        let (failures, retries) = previous
            .map(|link| (link.failures, link.retries))
            .unwrap_or_default();
        let deadline = self.timers.arm(
            now + Duration::from_millis(u64::from(probe_ms)),
            TimerKind::Direct {
                generation,
                kind: DirectTimer::Deadline,
            },
        );
        let ice_expires_at = now + Duration::from_secs(u64::from(ttl_s));
        let renew = self.timers.arm(
            ice_expires_at
                .checked_sub(DIRECT_RENEW_BEFORE)
                .unwrap_or(now)
                .max(now),
            TimerKind::Direct {
                generation,
                kind: DirectTimer::Renew,
            },
        );
        self.direct.mesh.links.insert(
            key,
            Link {
                id,
                generation,
                members,
                signal: LinkSignal::default(),
                state: LinkState::Preparing {
                    connected: [false; 2],
                },
                deadline: Some(deadline),
                renew: Some(renew),
                ice_expires_at,
                servers_rev: 1,
                grant_rev: 1,
                grants: Some(grants),
                frozen: false,
                failures,
                retries,
            },
        );
        for (member, prepare) in prepares {
            self.direct_send(&member, VoiceOpcode::DirectPrepare, prepare.to_value());
        }
        self.deps
            .metrics
            .direct
            .attempt(DirectRoomMode::Mesh, relay_only.iter().any(|only| *only));
    }

    fn mesh_disable(&mut self) {
        let first = !self.direct.mesh.disabled;
        self.direct.mesh.disabled = true;
        let keys: Vec<LinkKey> = self.direct.mesh.links.keys().cloned().collect();
        for key in keys {
            if self.direct.mesh.links.get(&key).is_some_and(Link::live) {
                self.mesh_end(&key, DirectEndReason::Disabled, None);
            }
            if let Some(link) = self.direct.mesh.links.remove(&key) {
                self.timers.cancel(link.deadline);
                self.timers.cancel(link.renew);
            }
        }
        for member in self.roster.keys() {
            if let Some(peer) = self.roster.get_mut(&member) {
                Self::close_session(peer, VoiceCloseCode::Disconnected, MESH_UNAVAILABLE_REASON);
            }
        }
        if first {
            tracing::info!(
                event = "voice_direct_mesh_disabled",
                room = self.id.0.as_str(),
                "voice mesh members were disconnected because direct calls were turned off"
            );
        }
    }

    pub(super) fn settle_mesh(&mut self, now: Instant) {
        if !self.deps.direct.usable() {
            self.mesh_disable();
            return;
        }
        self.direct.mesh.disabled = false;
        let unrelayed: Vec<RosterKey> = self
            .roster
            .keys()
            .into_iter()
            .filter(|key| self.mesh_relay_unavailable(key))
            .collect();
        for key in &unrelayed {
            if let Some(peer) = self.roster.get_mut(key) {
                Self::close_session(peer, VoiceCloseCode::Disconnected, MESH_UNAVAILABLE_REASON);
            }
        }
        let members = self.mesh_members();
        let frozen = self.mesh_frozen();
        let roster = &self.roster;
        self.direct.mesh.moving.retain(|key| roster.contains(key));
        if !self.mesh_adopting(now) {
            self.direct.mesh.adopt_until = None;
            self.direct.mesh.adopting.clear();
        }
        let keys: Vec<LinkKey> = self.direct.mesh.links.keys().cloned().collect();
        for key in &keys {
            let Some(link) = self.direct.mesh.links.get(key) else {
                continue;
            };
            let absent: Vec<&RosterKey> = link
                .members
                .iter()
                .filter(|member| !members.iter().any(|current| current.key == member.key))
                .map(|member| &member.key)
                .collect();
            let moved = absent.iter().any(|member| {
                self.direct.mesh.moving.contains(*member) || self.moves.holds(member)
            });
            let left = absent.iter().any(|member| {
                self.roster
                    .get(member)
                    .is_none_or(|peer| peer.leaving.is_some())
            });
            let replaced = link.members.iter().any(|member| {
                members.iter().any(|current| {
                    current.key == member.key && current.generation != member.generation
                })
            });
            let present = absent.is_empty();
            if present {
                if replaced && !frozen {
                    self.mesh_drop(key, DirectEndReason::Replaced);
                }
            } else if moved {
                if left || !frozen {
                    self.mesh_forget(key);
                }
            } else if left {
                self.mesh_drop(key, DirectEndReason::Left);
            }
        }
        if frozen {
            self.mesh_send_grants();
            return;
        }
        let adopting = self.mesh_adopting(now);
        for (index, first) in members.iter().enumerate() {
            for second in &members[index + 1..] {
                let key = link_key(&first.key, &second.key);
                let consented = [first, second].iter().all(|member| {
                    self.roster.get(&member.key).is_some_and(effective_consent)
                        && !self.mesh_relay_unavailable(&member.key)
                });
                if !consented {
                    continue;
                }
                let due = match self.direct.mesh.links.get(&key).map(|link| &link.state) {
                    None => !adopting,
                    Some(LinkState::Retrying { retry_at }) => now >= *retry_at,
                    Some(LinkState::Unreachable { next_at }) => now >= *next_at,
                    Some(LinkState::Preparing { .. } | LinkState::Up) => false,
                };
                if due {
                    self.mesh_prepare(key, [first.clone(), second.clone()], now);
                }
            }
        }
        self.mesh_send_grants();
    }

    fn mesh_retry_budget(&mut self, key: &LinkKey, now: Instant) -> bool {
        let Some(link) = self.direct.mesh.links.get_mut(key) else {
            return false;
        };
        while link
            .retries
            .front()
            .is_some_and(|at| now.saturating_duration_since(*at) >= UNREACHABLE_WINDOW)
        {
            link.retries.pop_front();
        }
        if link.retries.len() >= VOICE_DIRECT_UNREACHABLE_RETRIES_PER_HOUR as usize {
            return false;
        }
        link.retries.push_back(now);
        true
    }

    fn mesh_send_grants(&mut self) {
        let frozen = self.mesh_frozen();
        let keys: Vec<LinkKey> = self
            .direct
            .mesh
            .links
            .iter()
            .filter(|(_, link)| link.live())
            .map(|(key, _)| key.clone())
            .collect();
        for key in keys {
            let Some(members) = self
                .direct
                .mesh
                .links
                .get(&key)
                .map(|link| link.members.clone())
            else {
                continue;
            };
            let Some(grants) = self.direct_side_grants(&members) else {
                continue;
            };
            let Some(link) = self.direct.mesh.links.get_mut(&key) else {
                continue;
            };
            if link.grants.as_ref() == Some(&grants) && link.frozen == frozen {
                continue;
            }
            link.grant_rev = link.grant_rev.saturating_add(1);
            let messages: Vec<(RosterKey, DirectGrant)> = link
                .members
                .iter()
                .zip(&grants)
                .map(|(member, side)| {
                    (
                        member.key.clone(),
                        DirectGrant {
                            direct_id: link.id.clone(),
                            generation: link.generation,
                            grant_rev: link.grant_rev,
                            grant: side.grant.clone(),
                            peer_video: side.peer_video.clone(),
                            peer_grant: side.peer_grant.clone(),
                            frozen,
                        },
                    )
                })
                .collect();
            link.grants = Some(grants);
            link.frozen = frozen;
            for (member, grant) in messages {
                self.direct_send(&member, VoiceOpcode::DirectGrant, grant.to_value());
            }
        }
    }

    fn mesh_link_of(
        &self,
        key: &RosterKey,
        direct_id: &str,
        generation: u32,
    ) -> Result<(LinkKey, usize), &'static str> {
        let (link_key, link) = self
            .direct
            .mesh
            .links
            .iter()
            .find(|(_, link)| link.id == direct_id && link.generation == generation)
            .ok_or("stale")?;
        let side = link.side_of(key).ok_or("stale")?;
        if !link.live() {
            return Err("phase");
        }
        let consented = link.members.iter().all(|member| {
            self.roster.get(&member.key).is_some_and(|peer| {
                peer.entry.generation == member.generation && effective_consent(peer)
            })
        });
        if !consented {
            return Err("consent");
        }
        Ok((link_key.clone(), side))
    }

    pub(super) fn mesh_offer(&mut self, key: &RosterKey, offer: DirectOffer) {
        if self.mesh_frozen() && offer.ice_generation > 1 {
            self.deps.metrics.direct.dropped("phase");
            return;
        }
        let (link_key, side) = match self.mesh_link_of(key, &offer.direct_id, offer.generation) {
            Ok(found) => found,
            Err(reason) => {
                self.deps.metrics.direct.dropped(reason);
                return;
            }
        };
        let link = self
            .direct
            .mesh
            .links
            .get_mut(&link_key)
            .expect("the link is present");
        match link.signal.offer(side, &offer) {
            Relay::Forward => {}
            Relay::Ignore => return,
            Relay::Drop(reason) => {
                self.deps.metrics.direct.dropped(reason);
                return;
            }
        }
        let other = link.members[1 - side].key.clone();
        if offer.ice_generation > 1 {
            self.deps.metrics.direct.ice_restart();
        }
        self.direct_send(&other, VoiceOpcode::DirectOffer, offer.to_value());
    }

    pub(super) fn mesh_candidate(&mut self, key: &RosterKey, candidate: DirectCandidate) {
        let (link_key, side) =
            match self.mesh_link_of(key, &candidate.direct_id, candidate.generation) {
                Ok(found) => found,
                Err(reason) => {
                    self.deps.metrics.direct.dropped(reason);
                    return;
                }
            };
        let relay_only = self.roster.get(key).is_some_and(effective_relay_only);
        let link = self
            .direct
            .mesh
            .links
            .get_mut(&link_key)
            .expect("the link is present");
        match link.signal.candidate(side, &candidate, relay_only) {
            Relay::Forward => {}
            Relay::Ignore => return,
            Relay::Drop(reason) => {
                self.deps.metrics.direct.dropped(reason);
                return;
            }
        }
        let other = link.members[1 - side].key.clone();
        self.direct_send(&other, VoiceOpcode::DirectCandidate, candidate.to_value());
    }

    pub(super) fn mesh_status(&mut self, key: &RosterKey, status: &DirectStatus) {
        let now = Instant::now();
        let found = self
            .direct
            .mesh
            .links
            .iter()
            .find(|(_, link)| link.id == status.direct_id && link.generation == status.generation)
            .and_then(|(link_key, link)| link.side_of(key).map(|side| (link_key.clone(), side)));
        let Some((link_key, side)) = found else {
            if !self.mesh_adopt(key, status, now) {
                self.deps.metrics.direct.dropped("stale");
            }
            return;
        };
        let link = self
            .direct
            .mesh
            .links
            .get_mut(&link_key)
            .expect("the link is present");
        match link.signal.status(side, status) {
            StatusAdmission::Accept => {}
            StatusAdmission::Ignore => return,
            StatusAdmission::Drop(reason) => {
                self.deps.metrics.direct.dropped(reason);
                return;
            }
        }
        if let (Some(path), Some(family)) = (status.path, status.family) {
            self.deps.metrics.direct.path(path, family);
        }
        if status.reason == Some(DirectStatusReason::Ingress) {
            self.deps.metrics.direct.ingress_violation();
        }
        match (link.state.clone(), status.state) {
            (_, DirectState::Withdrawn)
                if matches!(status.reason, None | Some(DirectStatusReason::Consent)) =>
            {
                if let Some(peer) = self.roster.get_mut(key) {
                    peer.direct_consent = false;
                }
                self.mesh_withdrawn(key);
            }
            (_, DirectState::Withdrawn) => self.mesh_withdraw(&link_key, now),
            (LinkState::Preparing { mut connected }, DirectState::Connected) => {
                connected[side] = true;
                if connected.iter().all(|done| *done) {
                    link.state = LinkState::Up;
                    link.failures = 0;
                    let deadline = link.deadline.take();
                    self.timers.cancel(deadline);
                    self.deps.metrics.direct.connected(DirectRoomMode::Mesh);
                } else {
                    link.state = LinkState::Preparing { connected };
                }
            }
            (
                LinkState::Preparing { .. } | LinkState::Up,
                DirectState::Lost | DirectState::Failed,
            ) => {
                let reason = if status.state == DirectState::Failed {
                    DirectEndReason::Failed
                } else {
                    DirectEndReason::Lost
                };
                self.mesh_failed(&link_key, reason, now);
            }
            (LinkState::Unreachable { .. }, DirectState::Checking)
                if status.reason == Some(DirectStatusReason::Network) =>
            {
                if self.mesh_retry_budget(&link_key, now)
                    && let Some(link) = self.direct.mesh.links.get_mut(&link_key)
                {
                    link.state = LinkState::Unreachable { next_at: now };
                }
            }
            _ => {}
        }
    }

    fn mesh_adopt(&mut self, key: &RosterKey, status: &DirectStatus, now: Instant) -> bool {
        if !matches!(
            status.state,
            DirectState::Up | DirectState::Connected | DirectState::Path
        ) || !self.mesh_adopting(now)
            || self
                .direct
                .mesh
                .links
                .values()
                .any(|link| link.id == status.direct_id)
            || self
                .roster
                .get(key)
                .is_none_or(|peer| !effective_consent(peer))
        {
            return false;
        }
        let members = self.mesh_members();
        let Some(reporter) = members.iter().find(|member| member.key == *key).cloned() else {
            return false;
        };
        let first = match self.direct.mesh.adopting.get(&status.direct_id) {
            Some((generation, first)) if *generation == status.generation && first != key => {
                first.clone()
            }
            Some(_) => return true,
            None => {
                let reported = self
                    .direct
                    .mesh
                    .adopting
                    .values()
                    .filter(|(_, reporter)| reporter == key)
                    .count();
                if reported >= VOICE_DIRECT_LINKS_MAX
                    || self.direct.mesh.adopting.len() >= ADOPTING_MAX
                {
                    return false;
                }
                self.direct
                    .mesh
                    .adopting
                    .insert(status.direct_id.clone(), (status.generation, key.clone()));
                return true;
            }
        };
        self.direct.mesh.adopting.remove(&status.direct_id);
        let Some(other) = members.iter().find(|member| member.key == first).cloned() else {
            return false;
        };
        if self
            .roster
            .get(&other.key)
            .is_none_or(|peer| !effective_consent(peer))
        {
            return false;
        }
        let link_key = link_key(&other.key, &reporter.key);
        if self
            .direct
            .mesh
            .links
            .get(&link_key)
            .is_some_and(Link::live)
        {
            return false;
        }
        let (failures, retries) = self
            .direct
            .mesh
            .links
            .remove(&link_key)
            .map(|link| {
                self.timers.cancel(link.deadline);
                self.timers.cancel(link.renew);
                (link.failures, link.retries)
            })
            .unwrap_or_default();
        let mut members = [other, reporter];
        members.sort_by_key(|member| member.generation);
        let renew = self.timers.arm(
            now,
            TimerKind::Direct {
                generation: status.generation,
                kind: DirectTimer::Renew,
            },
        );
        let baseline = adopted_rev(0);
        self.direct.mesh.links.insert(
            link_key,
            Link {
                id: status.direct_id.clone(),
                generation: status.generation,
                members,
                signal: LinkSignal::default(),
                state: LinkState::Up,
                deadline: None,
                renew: Some(renew),
                ice_expires_at: now,
                servers_rev: baseline,
                grant_rev: baseline,
                grants: None,
                frozen: false,
                failures,
                retries,
            },
        );
        self.deps.metrics.direct.connected(DirectRoomMode::Mesh);
        self.mesh_send_grants();
        true
    }

    fn mesh_failed(&mut self, key: &LinkKey, reason: DirectEndReason, now: Instant) {
        self.deps.metrics.direct.mesh_link_failure();
        let frozen = self.mesh_frozen();
        let Some(link) = self.direct.mesh.links.get_mut(key) else {
            return;
        };
        link.failures = link.failures.saturating_add(1);
        let attempt = usize::try_from(link.failures).unwrap_or(usize::MAX);
        let (state, end, retry_after_ms) = match VOICE_DIRECT_MESH_RETRY_MS.get(attempt - 1) {
            Some(retry) => (
                LinkState::Retrying {
                    retry_at: now + Duration::from_millis(u64::from(*retry)),
                },
                reason,
                Some(*retry),
            ),
            None => (
                LinkState::Unreachable {
                    next_at: now + UNREACHABLE_RETRY,
                },
                DirectEndReason::Unreachable,
                None,
            ),
        };
        if !frozen {
            self.mesh_end(key, end, retry_after_ms);
        }
        if let Some(link) = self.direct.mesh.links.get_mut(key) {
            link.state = state;
        }
    }

    pub(super) fn mesh_withdrawn(&mut self, key: &RosterKey) {
        let now = Instant::now();
        self.direct
            .mesh
            .adopting
            .retain(|_, (_, reporter)| reporter != key);
        let keys: Vec<LinkKey> = self
            .direct
            .mesh
            .links
            .keys()
            .filter(|(first, second)| first == key || second == key)
            .cloned()
            .collect();
        for link in keys {
            self.mesh_withdraw(&link, now);
        }
    }

    pub(super) fn mesh_timer(
        &mut self,
        timer: TimerId,
        generation: u32,
        kind: DirectTimer,
        now: Instant,
    ) {
        let Some(key) = self
            .direct
            .mesh
            .links
            .iter()
            .find(|(_, link)| {
                link.generation == generation
                    && (link.deadline == Some(timer) || link.renew == Some(timer))
            })
            .map(|(key, _)| key.clone())
        else {
            return;
        };
        let link = self
            .direct
            .mesh
            .links
            .get_mut(&key)
            .expect("the link is present");
        match kind {
            DirectTimer::Deadline if link.deadline == Some(timer) => {
                link.deadline = None;
                if matches!(link.state, LinkState::Preparing { .. }) {
                    self.mesh_failed(&key, DirectEndReason::Timeout, now);
                }
            }
            DirectTimer::Renew if link.renew == Some(timer) => {
                link.renew = None;
                self.mesh_renew(&key, now);
            }
            _ => {}
        }
    }

    fn mesh_renew(&mut self, key: &LinkKey, now: Instant) {
        let Some(link) = self.direct.mesh.links.get(key) else {
            return;
        };
        if !link.live() {
            return;
        }
        let members = link.members.clone();
        let id = link.id.clone();
        let generation = link.generation;
        let servers_rev = link.servers_rev.saturating_add(1);
        let ttl_s = self.deps.direct.ice_ttl_s;
        let expires_unix = unix_now().saturating_add(u64::from(ttl_s));
        let mut messages = Vec::with_capacity(2);
        for member in &members {
            let relay_only = self
                .roster
                .get(&member.key)
                .is_some_and(effective_relay_only);
            let message = DirectIceServers {
                direct_id: id.clone(),
                generation,
                servers_rev,
                ice_servers: self.direct_ice_servers(&member.key, &id, relay_only, expires_unix),
                ice_expires_ms: u64::from(ttl_s) * 1_000,
            };
            if message.validate().is_err() {
                return;
            }
            messages.push((member.key.clone(), message));
        }
        let ice_expires_at = now + Duration::from_secs(u64::from(ttl_s));
        let renew = self.timers.arm(
            ice_expires_at
                .checked_sub(DIRECT_RENEW_BEFORE)
                .unwrap_or(now)
                .max(now),
            TimerKind::Direct {
                generation,
                kind: DirectTimer::Renew,
            },
        );
        if let Some(link) = self.direct.mesh.links.get_mut(key) {
            link.servers_rev = servers_rev;
            link.ice_expires_at = ice_expires_at;
            link.renew = Some(renew);
        }
        for (member, message) in messages {
            self.direct_send(&member, VoiceOpcode::DirectIceServers, message.to_value());
        }
        self.deps.metrics.direct.renewal();
    }

    pub(super) fn mesh_wake_at(&self) -> Option<Instant> {
        self.direct
            .mesh
            .links
            .values()
            .filter_map(|link| match link.state {
                LinkState::Retrying { retry_at } => Some(retry_at),
                LinkState::Unreachable { next_at } => Some(next_at),
                LinkState::Preparing { .. } | LinkState::Up => None,
            })
            .chain(self.direct.mesh.adopt_until)
            .min()
    }
}
