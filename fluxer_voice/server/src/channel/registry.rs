// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, OnceLock, Weak};

use fluxer_voice_protocol::stage::{RoomKind, StageFacts};
use tokio::sync::{mpsc, watch};

use crate::channel::api::{ChannelError, ChannelHandle, RoomId};
use crate::channel::migrate::kept_strikes;
use crate::channel::room::{Room, RoomDeps, room_commands_max, run};
use crate::channel::span::SpanBinder;
use crate::channel::stage::{RoomMode, StagePresence, claim_facts};
use crate::dave::session::DaveCredit;
use crate::http::NodeState;
use crate::migrate::arrival::ArrivalDesk;
use crate::migrate::legacy::Restore;
use crate::qos::strikes::StrikeKey;
use crate::signalling::session::RoomDirectory;

#[derive(Debug)]
struct Hosted {
    handle: ChannelHandle,
    incarnation: u64,
    channel_id: u64,
    members: Arc<AtomicUsize>,
    retired: watch::Receiver<()>,
}

#[derive(Debug, Default)]
struct Rooms {
    hosted: HashMap<RoomId, Hosted>,
    channels: HashMap<u64, RoomId>,
    next_incarnation: u64,
}

pub struct Registry {
    rooms: Mutex<Rooms>,
    deps: RoomDeps,
    node: Arc<NodeState>,
    rooms_max: usize,
    spans: OnceLock<Arc<dyn SpanBinder>>,
    arrivals: OnceLock<Arc<dyn ArrivalDesk>>,
    stage: OnceLock<Weak<dyn StagePresence>>,
    me: Weak<Registry>,
}

impl Registry {
    pub fn new(node: Arc<NodeState>, deps: RoomDeps, rooms_max: usize) -> Arc<Self> {
        assert!(rooms_max > 0);
        Arc::new_cyclic(|me| Self {
            rooms: Mutex::default(),
            deps,
            node,
            rooms_max,
            spans: OnceLock::new(),
            arrivals: OnceLock::new(),
            stage: OnceLock::new(),
            me: me.clone(),
        })
    }

    pub fn bind_spans(&self, binder: Arc<dyn SpanBinder>) {
        let _ = self.spans.set(binder);
    }

    pub fn bind_arrivals(&self, desk: Arc<dyn ArrivalDesk>) {
        let _ = self.arrivals.set(desk);
    }

    pub fn bind_stage(&self, presence: Weak<dyn StagePresence>) {
        let _ = self.stage.set(presence);
    }

    pub fn len(&self) -> usize {
        self.lock().hosted.len()
    }

    pub fn hold_restore(&self, room: &RoomId, restore: Restore, now_ms: u64) -> bool {
        let Ok(user_id) = restore.user_id.parse::<u64>() else {
            return false;
        };
        for (source, strikes) in kept_strikes(&restore.strikes, now_ms) {
            self.deps.qos.merge_strikes(
                StrikeKey {
                    user_id,
                    room: room.0.clone(),
                    source,
                },
                strikes,
                now_ms,
            );
        }
        self.deps
            .control
            .hold_restore(room, restore, crate::clock::now())
    }

    pub fn rooms_max(&self) -> usize {
        self.rooms_max
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub fn find(&self, room: &RoomId) -> Option<ChannelHandle> {
        self.lock()
            .hosted
            .get(room)
            .map(|hosted| hosted.handle.clone())
    }

    pub fn find_channel(&self, channel_id: u64) -> Option<ChannelHandle> {
        let rooms = self.lock();
        let room = rooms.channels.get(&channel_id)?;
        rooms.hosted.get(room).map(|hosted| hosted.handle.clone())
    }

    pub fn largest_room(&self) -> usize {
        self.lock()
            .hosted
            .values()
            .map(|hosted| hosted.members.load(Ordering::Relaxed))
            .max()
            .unwrap_or(0)
    }

    pub fn handles(&self) -> Vec<ChannelHandle> {
        self.lock()
            .hosted
            .values()
            .map(|hosted| hosted.handle.clone())
            .collect()
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, Rooms> {
        self.rooms
            .lock()
            .unwrap_or_else(|poison| poison.into_inner())
    }

    pub(super) fn retire(&self, room: &RoomId, incarnation: u64) {
        let mut rooms = self.lock();
        if rooms
            .hosted
            .get(room)
            .is_some_and(|hosted| hosted.incarnation == incarnation)
            && let Some(hosted) = rooms.hosted.remove(room)
        {
            rooms.channels.remove(&hosted.channel_id);
        }
    }
}

impl RoomDirectory for Registry {
    fn hosts(&self, room: &RoomId) -> bool {
        self.lock()
            .hosted
            .get(room)
            .is_some_and(|hosted| !hosted.handle.is_closed())
    }

    fn find_or_start(&self, room: &RoomId) -> Result<ChannelHandle, ChannelError> {
        self.find_or_start_kind(room, None)
    }

    fn find_or_start_for(
        &self,
        room: &RoomId,
        metadata: &str,
    ) -> Result<ChannelHandle, ChannelError> {
        let facts = claim_facts(metadata, room)?;
        self.find_or_start_kind(room, Some(facts))
    }

    fn arrivals(&self) -> Option<Arc<dyn ArrivalDesk>> {
        self.arrivals.get().cloned()
    }

    fn retiring(&self, room: &RoomId) -> Option<watch::Receiver<()>> {
        self.lock()
            .hosted
            .get(room)
            .filter(|hosted| hosted.handle.is_closed())
            .map(|hosted| hosted.retired.clone())
    }
}

impl Registry {
    fn find_or_start_kind(
        &self,
        room: &RoomId,
        claim: Option<StageFacts>,
    ) -> Result<ChannelHandle, ChannelError> {
        let (handle, started) = self.find_or_spawn(room, claim)?;
        if started
            && handle.kind() == RoomKind::Voice
            && let Some(binder) = self.spans.get()
        {
            binder.bind(room, &handle);
        }
        Ok(handle)
    }

    fn find_or_spawn(
        &self,
        room: &RoomId,
        claim: Option<StageFacts>,
    ) -> Result<(ChannelHandle, bool), ChannelError> {
        let mut rooms = self.lock();
        if let Some(hosted) = rooms.hosted.get(room) {
            if hosted.handle.is_closed() {
                return Err(ChannelError::Closed);
            }
            if let Some(facts) = claim {
                hosted.handle.admits(facts)?;
            }
            return Ok((hosted.handle.clone(), false));
        }
        if self.node.is_draining() {
            return Err(ChannelError::Closed);
        }
        let Some(channel_id) = room.channel_id() else {
            return Err(ChannelError::Closed);
        };
        if rooms.hosted.len() >= self.rooms_max || rooms.channels.contains_key(&channel_id) {
            return Err(ChannelError::Busy);
        }
        rooms.next_incarnation += 1;
        let incarnation = rooms.next_incarnation;
        let kind = claim.map_or(RoomKind::Voice, StageFacts::kind);
        let room_connections = self.deps.limits.hard_limit();
        let (commands, inbox) = mpsc::channel(room_commands_max(room_connections));
        let task = Room::new(
            room.clone(),
            channel_id,
            incarnation,
            self.deps.clone(),
            RoomMode::presented(kind, self.stage.get().cloned()),
        )
        .map_err(|fault| {
            tracing::error!(
                event = "voice_channel_dave_start_failed",
                room = room.0.as_str(),
                fault = ?fault,
                "voice channel dave external sender could not start"
            );
            ChannelError::Closed
        })?;
        let handle = ChannelHandle::hosted(
            room.clone(),
            kind,
            task.roster.census(),
            commands,
            Arc::new(DaveCredit::for_room(room_connections)),
        );
        assert_eq!(handle.kind(), task.mode().kind());
        let members = task.roster.members();
        let (retire, retired) = watch::channel(());
        tokio::spawn(run(task, inbox, self.me.clone(), retire));
        rooms.channels.insert(channel_id, room.clone());
        rooms.hosted.insert(
            room.clone(),
            Hosted {
                handle: handle.clone(),
                incarnation,
                channel_id,
                members,
                retired,
            },
        );
        Ok((handle, true))
    }
}
