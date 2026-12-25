// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::atomic::{AtomicU32, AtomicU64, Ordering};
use std::sync::{Arc, OnceLock, Weak};
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::frame::LinkSnapshotHeader;
use fluxer_voice_protocol::link::{
    ALPN_LINK, LinkControl, LinkHeartbeat, LinkHeartbeatAck, LinkPins, LinkRole,
};
use fluxer_voice_protocol::migrate::control::{LinkGrant, LinkHealth, LinkState};
use tokio::sync::{Notify, mpsc};
use tokio_util::sync::CancellationToken;

use super::link::{
    Keepalive, KeepaliveAction, LINK_HEARTBEAT, LinkAuthority, LinkConnection, LinkCount, LinkDesk,
    LinkError, LinkIdentity, LinkMeter, LinkRates, LinkUni, OpenedRoom, RelinkBudget, RoomStream,
    decode_pins, dial_resolved, read_uni, redial, resolve_grant_addresses,
};

pub const SNAPSHOT_MAILBOX_MAX: usize = 64;
pub const SNAPSHOT_MAILBOX_TTL: Duration = Duration::from_secs(10);
pub const UNI_READS_MAX: usize = 8;
pub const LINK_DIAL_ATTEMPTS: u32 = 2;

pub trait LinkHost: Send + Sync {
    fn heartbeat_vouch(&self, peer: &str, seq: u64, sent_at: Instant) -> Option<u32>;
    fn heard_heartbeat(&self, peer: &Arc<str>, vouch_ms: Option<u32>, received_at: Instant)
    -> bool;
    fn heard_ack(
        &self,
        peer: &str,
        ack: LinkHeartbeatAck,
        rtt: Option<Duration>,
        received_at: Instant,
    );
    fn room_opened(
        self: Arc<Self>,
        link: Arc<LinkConnection>,
        opened: OpenedRoom,
        stream: RoomStream,
    );
    fn link_installed(self: Arc<Self>, link: Arc<LinkConnection>);
    fn link_lost(&self, link: &Arc<LinkConnection>);
    fn spans_with(&self, peer: &str) -> bool;
    fn snapshot_dropped(&self, peer: &str, room_tag: u32);
}

struct Slot {
    generation: u64,
    id: u64,
    link: Arc<LinkConnection>,
    stop: CancellationToken,
    meter: LinkMeter,
    keepalive: Arc<parking_lot::Mutex<Keepalive>>,
}

fn dialler<'a>(link: &'a LinkConnection, local: &'a str) -> &'a str {
    match link.role() {
        LinkRole::Dialler => local,
        LinkRole::Acceptor => link.peer(),
    }
}

fn keeps_over(current: &Slot, incoming: &LinkConnection, generation: u64, local: &str) -> bool {
    if current.link.connection().close_reason().is_some() {
        return false;
    }
    if current.generation != generation {
        return current.generation > generation;
    }
    let preferred = local.min(incoming.peer().as_ref());
    dialler(&current.link, local) == preferred && dialler(incoming, local) != preferred
}

struct Mailed {
    header: LinkSnapshotHeader,
    bytes: Vec<u8>,
    at: Instant,
}

#[derive(Default)]
struct Mailbox {
    mailed: HashMap<(Arc<str>, u32), Mailed>,
    dropped: HashMap<(Arc<str>, u32), Instant>,
}

impl Mailbox {
    fn expire(&mut self, now: Instant) {
        self.mailed
            .retain(|_, mailed| now.saturating_duration_since(mailed.at) < SNAPSHOT_MAILBOX_TTL);
        self.dropped
            .retain(|_, at| now.saturating_duration_since(*at) < SNAPSHOT_MAILBOX_TTL);
    }

    fn take(&mut self, key: &(Arc<str>, u32)) -> Option<Option<Mailed>> {
        if let Some(mailed) = self.mailed.remove(key) {
            return Some(Some(mailed));
        }
        self.dropped.remove(key).map(|_| None)
    }
}

pub struct LinkPlane {
    desk: Arc<LinkDesk>,
    endpoint: quinn::Endpoint,
    links: parking_lot::Mutex<HashMap<Arc<str>, Slot>>,
    dialling: parking_lot::Mutex<HashMap<Arc<str>, Arc<tokio::sync::Mutex<()>>>>,
    mailbox: parking_lot::Mutex<Mailbox>,
    mailed: Notify,
    host: OnceLock<Weak<dyn LinkHost>>,
    next_tag: AtomicU32,
    next_slot: AtomicU64,
    stopping: CancellationToken,
}

impl std::fmt::Debug for LinkPlane {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkPlane")
            .field("node", &self.desk.identity().node)
            .finish_non_exhaustive()
    }
}

impl LinkPlane {
    pub fn new(
        desk: Arc<LinkDesk>,
        endpoint: quinn::Endpoint,
        stopping: CancellationToken,
    ) -> Arc<Self> {
        Arc::new(Self {
            desk,
            endpoint,
            links: parking_lot::Mutex::new(HashMap::new()),
            dialling: parking_lot::Mutex::new(HashMap::new()),
            mailbox: parking_lot::Mutex::new(Mailbox::default()),
            mailed: Notify::new(),
            host: OnceLock::new(),
            next_tag: AtomicU32::new(1),
            next_slot: AtomicU64::new(1),
            stopping,
        })
    }

    pub fn attach_host(&self, host: Weak<dyn LinkHost>) {
        assert!(
            self.host.set(host).is_ok(),
            "the link host is attached once"
        );
    }

    fn host(&self) -> Option<Arc<dyn LinkHost>> {
        self.host.get().and_then(Weak::upgrade)
    }

    pub fn node(&self) -> &Arc<str> {
        &self.desk.identity().node
    }

    pub fn identity(&self) -> &LinkIdentity {
        self.desk.identity()
    }

    pub fn link_desk(&self) -> &Arc<LinkDesk> {
        &self.desk
    }

    pub fn links(&self) -> usize {
        self.links.lock().len()
    }

    pub fn link(&self, peer: &str) -> Option<Arc<LinkConnection>> {
        self.links
            .lock()
            .get(peer)
            .map(|slot| Arc::clone(&slot.link))
    }

    pub fn rates(&self) -> Vec<LinkRates> {
        let now = crate::clock::now();
        self.links
            .lock()
            .values_mut()
            .map(|slot| {
                slot.meter
                    .sample(now, LinkCount::of(&slot.link.connection().stats()))
            })
            .collect()
    }

    pub fn health(&self, peer: Option<&str>) -> Vec<LinkHealth> {
        let now = crate::clock::now();
        let mut links = self.links.lock();
        let mut health: Vec<LinkHealth> = links
            .iter_mut()
            .filter(|(name, _)| peer.is_none_or(|peer| name.as_ref() == peer))
            .map(|(name, slot)| {
                let stats = slot.link.connection().stats();
                let rates = slot.meter.sample(now, LinkCount::of(&stats));
                let pins = self
                    .desk
                    .pending()
                    .lock()
                    .get(name, crate::clock::now())
                    .map(|authority| authority.pins.iter().map(hex::encode).collect())
                    .unwrap_or_default();
                LinkHealth {
                    peer: name.to_string(),
                    state: if slot.link.connection().close_reason().is_some() {
                        LinkState::Closed
                    } else {
                        LinkState::Up
                    },
                    rtt_ms: u32::try_from(stats.path.rtt.as_millis()).unwrap_or(u32::MAX),
                    send_bps: rates.send_bps,
                    receive_bps: rates.receive_bps,
                    loss_permille: rates.loss_permille,
                    certificate_hashes: pins,
                    lapsed_for_ms: None,
                    vouch_ack_age_ms: None,
                    silent_for_ms: Some(
                        u64::try_from(slot.keepalive.lock().silent_for(now).as_millis())
                            .unwrap_or(u64::MAX),
                    ),
                }
            })
            .collect();
        health.sort_by(|left, right| left.peer.cmp(&right.peer));
        health
    }

    pub fn next_tag(&self) -> u32 {
        loop {
            let tag = self.next_tag.fetch_add(1, Ordering::Relaxed);
            if tag != 0 {
                return tag;
            }
        }
    }

    pub async fn announce(&self, grant: &LinkGrant) -> Result<LinkAuthority, LinkError> {
        let addresses = resolve_grant_addresses(&grant.peer.address).await?;
        let authority = LinkAuthority::from_grant(grant, addresses, crate::clock::now())?;
        self.desk.announce(authority.clone());
        Ok(authority)
    }

    pub async fn connect(
        self: &Arc<Self>,
        grant: &LinkGrant,
    ) -> Result<Arc<LinkConnection>, LinkError> {
        let gate = self.dial_gate(&grant.peer.server_id);
        let _dialling = gate.lock().await;
        if let Some(link) = self.current(&grant.peer.server_id, grant.generation) {
            return Ok(link);
        }
        let mut authority = self.announce(grant).await?;
        let mut attempts = 0;
        let dialled = loop {
            attempts += 1;
            match dial_resolved(&self.endpoint, self.desk.identity(), &authority, ALPN_LINK).await {
                Err(LinkError::TimedOut) if attempts < LINK_DIAL_ATTEMPTS => {}
                Err(LinkError::Handshake(error)) => match self.heard_pins(&authority) {
                    Some(pins) => {
                        tracing::info!(
                            event = "voice_mig_link_pins_heard",
                            peer = &*authority.peer,
                            %error,
                            "the granted pins failed, dialling with the pins the peer announced"
                        );
                        authority.pins = pins;
                    }
                    None => break Err(LinkError::Handshake(error)),
                },
                dialled => break dialled,
            }
        };
        match dialled {
            Ok(link) => Ok(self.install(link, authority.generation)),
            Err(error) => self
                .current(&grant.peer.server_id, grant.generation)
                .ok_or(error),
        }
    }

    fn heard_pins(
        &self,
        authority: &LinkAuthority,
    ) -> Option<Vec<[u8; fluxer_voice_protocol::signalling::VOICE_CERTIFICATE_SHA256_BYTES]>> {
        let mut pending = self.desk.pending().lock();
        let heard = pending
            .heard_pins(&authority.peer)
            .filter(|heard| *heard != authority.pins.as_slice())?
            .to_vec();
        pending.update_pins(&authority.peer, heard.clone());
        Some(heard)
    }

    fn dial_gate(&self, peer: &str) -> Arc<tokio::sync::Mutex<()>> {
        let mut gates = self.dialling.lock();
        gates.retain(|_, gate| Arc::strong_count(gate) > 1);
        Arc::clone(gates.entry(Arc::from(peer)).or_default())
    }

    fn current(&self, peer: &str, generation: u64) -> Option<Arc<LinkConnection>> {
        let links = self.links.lock();
        let slot = links.get(peer)?;
        (slot.generation >= generation && slot.link.connection().close_reason().is_none())
            .then(|| Arc::clone(&slot.link))
    }

    fn install(self: &Arc<Self>, link: LinkConnection, generation: u64) -> Arc<LinkConnection> {
        let link = Arc::new(link);
        let id = self.next_slot.fetch_add(1, Ordering::Relaxed);
        let stop = self.stopping.child_token();
        let mut links = self.links.lock();
        if let Some(current) = links.get(link.peer())
            && keeps_over(current, &link, generation, self.node())
        {
            let kept = Arc::clone(&current.link);
            drop(links);
            link.close();
            return kept;
        }
        let keepalive = Arc::new(parking_lot::Mutex::new(Keepalive::new(crate::clock::now())));
        let replaced = links.insert(
            Arc::clone(link.peer()),
            Slot {
                generation,
                id,
                link: Arc::clone(&link),
                stop: stop.clone(),
                meter: LinkMeter::default(),
                keepalive: Arc::clone(&keepalive),
            },
        );
        drop(links);
        if let Some(replaced) = replaced {
            replaced.stop.cancel();
            replaced.link.close();
        }
        tokio::spawn(Arc::clone(self).supervise(Arc::clone(&link), id, stop, keepalive));
        if let Some(host) = self.host() {
            host.link_installed(Arc::clone(&link));
        }
        link
    }

    fn wants_relink(&self, peer: &str) -> bool {
        self.current(peer, 0).is_none() && self.host().is_some_and(|host| host.spans_with(peer))
    }

    fn relink_authority(&self, peer: &str) -> Option<LinkAuthority> {
        let pending = self.desk.pending().lock();
        let mut authority = pending.get(peer, crate::clock::now())?.clone();
        if let Some(heard) = pending.heard_pins(peer) {
            authority.pins = heard.to_vec();
        }
        Some(authority)
    }

    async fn relink(self: Arc<Self>, peer: Arc<str>) {
        let mut budget = RelinkBudget::new();
        while let Some(attempt) = budget.next_attempt(crate::clock::now()) {
            let deadline = tokio::time::Instant::from_std(attempt.deadline);
            tokio::select! {
                () = self.stopping.cancelled() => return,
                () = tokio::time::sleep_until(tokio::time::Instant::from_std(attempt.at)) => {}
            }
            if !self.wants_relink(&peer) {
                return;
            }
            let gate = self.dial_gate(&peer);
            let Ok(_dialling) = tokio::time::timeout_at(deadline, gate.lock()).await else {
                continue;
            };
            if !self.wants_relink(&peer) {
                return;
            }
            let Some(authority) = self.relink_authority(&peer) else {
                break;
            };
            match redial(&self.endpoint, self.desk.identity(), &authority, deadline).await {
                Ok(link) => {
                    tracing::info!(
                        event = "voice_mig_link_relinked",
                        peer = &*peer,
                        generation = authority.generation,
                        "a lapsed link relinked in band"
                    );
                    self.install(link, authority.generation);
                    return;
                }
                Err(error) => tracing::debug!(
                    event = "voice_mig_link_relink_failed_attempt",
                    peer = &*peer,
                    %error,
                    "a relink attempt failed"
                ),
            }
        }
        tracing::warn!(
            event = "voice_mig_link_relink_failed",
            peer = &*peer,
            "a lapsed link did not relink in band, its rooms lapse"
        );
    }

    pub async fn run(
        self: Arc<Self>,
        mut established: mpsc::Receiver<LinkConnection>,
        stopping: CancellationToken,
    ) {
        loop {
            let link = tokio::select! {
                () = stopping.cancelled() => break,
                link = established.recv() => match link {
                    Some(link) => link,
                    None => break,
                },
            };
            let generation = self
                .desk
                .pending()
                .lock()
                .get(link.peer(), crate::clock::now())
                .map_or(0, |authority| authority.generation);
            self.install(link, generation);
        }
        let slots: Vec<Slot> = self.links.lock().drain().map(|(_, slot)| slot).collect();
        for slot in slots {
            slot.stop.cancel();
            slot.link.close();
        }
    }

    pub async fn take_snapshot(
        &self,
        peer: &Arc<str>,
        room_tag: u32,
        within: Duration,
    ) -> Option<(LinkSnapshotHeader, Vec<u8>)> {
        let key = (Arc::clone(peer), room_tag);
        let deadline = tokio::time::Instant::now() + within;
        loop {
            let notified = self.mailed.notified();
            if let Some(taken) = self.mailbox.lock().take(&key) {
                return taken.map(|mailed| (mailed.header, mailed.bytes));
            }
            if tokio::time::timeout_at(deadline, notified).await.is_err() {
                return self
                    .mailbox
                    .lock()
                    .take(&key)
                    .flatten()
                    .map(|mailed| (mailed.header, mailed.bytes));
            }
        }
    }

    fn mail(&self, peer: &Arc<str>, header: LinkSnapshotHeader, bytes: Vec<u8>) {
        let now = crate::clock::now();
        let key = (Arc::clone(peer), header.room_tag);
        let mut mailbox = self.mailbox.lock();
        mailbox.expire(now);
        let room_tag = header.room_tag;
        let kept = mailbox.mailed.len() < SNAPSHOT_MAILBOX_MAX;
        if kept {
            mailbox.dropped.remove(&key);
            mailbox.mailed.insert(
                key,
                Mailed {
                    header,
                    bytes,
                    at: now,
                },
            );
        } else {
            mailbox.dropped.insert(key, now);
        }
        drop(mailbox);
        self.mailed.notify_waiters();
        if !kept {
            tracing::warn!(
                event = "voice_mig_snapshot_dropped",
                peer = &**peer,
                room_tag,
                "a link snapshot found the mailbox full and was dropped"
            );
            if let Some(host) = self.host() {
                host.snapshot_dropped(peer, room_tag);
            }
        }
    }

    fn forget(&self, peer: &str, id: u64) {
        let mut links = self.links.lock();
        if links.get(peer).is_some_and(|slot| slot.id == id) {
            links.remove(peer);
        }
    }

    async fn supervise(
        self: Arc<Self>,
        link: Arc<LinkConnection>,
        id: u64,
        stop: CancellationToken,
        keepalive: Arc<parking_lot::Mutex<Keepalive>>,
    ) {
        let peer = Arc::clone(link.peer());
        let control = Arc::clone(&self).control_loop(Arc::clone(&link), stop.clone(), keepalive);
        let rooms = Arc::clone(&self).room_loop(Arc::clone(&link));
        let unis = Arc::clone(&self).uni_loop(Arc::clone(&link));
        let media = media_loop(Arc::clone(&link), Arc::clone(self.desk.media()));
        tokio::select! {
            () = stop.cancelled() => {}
            () = control => {}
            () = rooms => {}
            () = unis => {}
            () = media => {}
        }
        link.close();
        self.forget(&peer, id);
        let Some(host) = self.host() else {
            return;
        };
        host.link_lost(&link);
        if !stop.is_cancelled() && link.role() == LinkRole::Dialler && host.spans_with(&peer) {
            tokio::spawn(Arc::clone(&self).relink(peer));
        }
    }

    async fn control_loop(
        self: Arc<Self>,
        link: Arc<LinkConnection>,
        stop: CancellationToken,
        keepalive: Arc<parking_lot::Mutex<Keepalive>>,
    ) {
        let peer = Arc::clone(link.peer());
        let reader = {
            let link = Arc::clone(&link);
            let keepalive = Arc::clone(&keepalive);
            let plane = Arc::clone(&self);
            let peer = Arc::clone(&peer);
            async move {
                loop {
                    let control = match link.recv_control().await {
                        Ok(Some(control)) => control,
                        Ok(None) | Err(_) => return,
                    };
                    let now = crate::clock::now();
                    keepalive.lock().heard(crate::clock::now());
                    let Some(host) = plane.host() else {
                        continue;
                    };
                    match control {
                        LinkControl::Heartbeat(heartbeat) => {
                            let counted = host.heard_heartbeat(&peer, heartbeat.vouch_ms, now);
                            let ack = LinkControl::HeartbeatAck(LinkHeartbeatAck {
                                seq: heartbeat.seq,
                                vouch_acknowledged: counted,
                            });
                            if link.send_control(&ack).await.is_err() {
                                return;
                            }
                        }
                        LinkControl::HeartbeatAck(ack) => {
                            let rtt = keepalive.lock().acknowledged(ack.seq, now);
                            host.heard_ack(&peer, ack, rtt, now);
                        }
                        LinkControl::Pins(pins) => {
                            if let Ok(pins) = decode_pins(&pins.certificate_hashes) {
                                plane.desk.pending().lock().hear_pins(&peer, pins, now);
                            }
                        }
                        LinkControl::Hello(_)
                        | LinkControl::RoomOpen { .. }
                        | LinkControl::RoomClose { .. } => {}
                    }
                }
            }
        };
        let beater = async {
            let mut announced = Vec::new();
            loop {
                let pins = self.desk.local_pins();
                if !pins.is_empty() && pins != announced {
                    let control = LinkControl::Pins(LinkPins {
                        certificate_hashes: pins.iter().map(hex::encode).collect(),
                    });
                    if link.send_control(&control).await.is_err() {
                        return;
                    }
                    announced = pins;
                }
                let action = keepalive.lock().poll(crate::clock::now());
                match action {
                    KeepaliveAction::Lapsed => return,
                    KeepaliveAction::SendHeartbeat(seq) => {
                        let vouch_ms = self
                            .host()
                            .and_then(|host| host.heartbeat_vouch(&peer, seq, crate::clock::now()));
                        let heartbeat = LinkControl::Heartbeat(LinkHeartbeat { seq, vouch_ms });
                        keepalive.lock().sent(seq, crate::clock::now());
                        if link.send_control(&heartbeat).await.is_err() {
                            return;
                        }
                    }
                    KeepaliveAction::Idle => {}
                }
                let deadline = keepalive.lock().deadline();
                let wait = deadline
                    .saturating_duration_since(crate::clock::now())
                    .min(LINK_HEARTBEAT);
                tokio::time::sleep(wait.max(Duration::from_millis(1))).await;
            }
        };
        tokio::select! {
            () = stop.cancelled() => {}
            () = reader => {}
            () = beater => {}
        }
    }

    async fn room_loop(self: Arc<Self>, link: Arc<LinkConnection>) {
        loop {
            let Ok((opened, stream)) = link.accept_room().await else {
                return;
            };
            match self.host() {
                Some(host) => host.room_opened(Arc::clone(&link), opened, stream),
                None => drop(stream),
            }
        }
    }

    async fn uni_loop(self: Arc<Self>, link: Arc<LinkConnection>) {
        let peer = Arc::clone(link.peer());
        let reads = Arc::new(tokio::sync::Semaphore::new(UNI_READS_MAX));
        let mut reading = tokio::task::JoinSet::new();
        loop {
            let permit = tokio::select! {
                permit = Arc::clone(&reads).acquire_owned() => {
                    permit.expect("the read semaphore is never closed")
                }
                Some(_) = reading.join_next(), if !reading.is_empty() => continue,
            };
            let recv = tokio::select! {
                recv = link.accept_uni_stream() => recv,
                Some(_) = reading.join_next(), if !reading.is_empty() => {
                    drop(permit);
                    continue;
                }
            };
            let recv = match recv {
                Ok(recv) => recv,
                Err(_) if link.connection().close_reason().is_none() => continue,
                Err(_) => return,
            };
            let plane = Arc::clone(&self);
            let peer = Arc::clone(&peer);
            reading.spawn(async move {
                let read = tokio::time::timeout(SNAPSHOT_MAILBOX_TTL, read_uni(recv)).await;
                drop(permit);
                match read {
                    Ok(Ok(LinkUni::Snapshot { header, bytes })) => plane.mail(&peer, header, bytes),
                    Ok(Ok(LinkUni::Keyframe { header, bytes })) => {
                        plane.desk.media().keyframe(&peer, header, bytes);
                    }
                    Ok(Err(_)) | Err(_) => {}
                }
            });
        }
    }
}

async fn media_loop(link: Arc<LinkConnection>, media: Arc<super::link_media::LinkMedia>) {
    let peer = Arc::clone(link.peer());
    loop {
        match link.recv_media().await {
            Ok((header, payload)) => {
                media.datagram(&peer, header, payload);
            }
            Err(LinkError::Wire(_)) => {}
            Err(_) => return,
        }
    }
}
