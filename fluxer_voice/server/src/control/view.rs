// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::time::Duration;

use futures::future::join_all;

use crate::auth::CLOCK_TOLERANCE_SECS;
use crate::channel::api::{
    ChannelCommand, ChannelError, ChannelHandle, ParticipantsReply, RemovalCause, RemovalScope,
    RoomId, RosterKey,
};
use crate::channel::registry::Registry;
use crate::channel::stage::StageCounts;
use crate::control::events::Participant;
use crate::control::pending::{ControlTables, Override, PENDING_OVERRIDE_TTL_SECS};
use crate::control::revocation::removal_cut_us;
use crate::migrate::legacy::Restore;
use crate::signalling::session::{canonical_snowflake, valid_connection_id};

pub const ROOM_REPLY_TIMEOUT: Duration = Duration::from_millis(1_000);

pub trait ControlRooms: Send + Sync {
    fn find(&self, room: &RoomId) -> Option<ChannelHandle>;
    fn hosted(&self) -> Vec<ChannelHandle>;
    fn hold_restore(&self, _room: &RoomId, _restore: Restore, _now_ms: u64) -> bool {
        false
    }
    fn start(&self, room: &RoomId) -> Option<ChannelHandle> {
        self.find(room)
    }
    fn bind_spans(&self, _binder: std::sync::Arc<dyn crate::channel::span::SpanBinder>) {}
    fn bind_arrivals(&self, _desk: std::sync::Arc<dyn crate::migrate::arrival::ArrivalDesk>) {}
    fn bind_stage(&self, _presence: std::sync::Weak<dyn crate::channel::stage::StagePresence>) {}
}

impl ControlRooms for Registry {
    fn find(&self, room: &RoomId) -> Option<ChannelHandle> {
        Registry::find(self, room)
    }

    fn hosted(&self) -> Vec<ChannelHandle> {
        self.handles()
    }

    fn hold_restore(&self, room: &RoomId, restore: Restore, now_ms: u64) -> bool {
        Registry::hold_restore(self, room, restore, now_ms)
    }

    fn start(&self, room: &RoomId) -> Option<ChannelHandle> {
        crate::signalling::session::RoomDirectory::find_or_start(self, room).ok()
    }

    fn bind_spans(&self, binder: std::sync::Arc<dyn crate::channel::span::SpanBinder>) {
        Registry::bind_spans(self, binder);
    }

    fn bind_arrivals(&self, desk: std::sync::Arc<dyn crate::migrate::arrival::ArrivalDesk>) {
        Registry::bind_arrivals(self, desk);
    }

    fn bind_stage(&self, presence: std::sync::Weak<dyn crate::channel::stage::StagePresence>) {
        Registry::bind_stage(self, presence);
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
#[error("a room did not answer the control call")]
pub struct Unavailable;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Updated {
    Applied,
    Pending,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RoomListing {
    pub name: String,
    pub num_participants: usize,
    pub stage: Option<StageCounts>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RoomListings {
    pub rooms: Vec<RoomListing>,
    pub unlisted: usize,
}

pub fn parse_identity(identity: &str) -> Option<RosterKey> {
    let (user_id, connection_id) = identity.strip_prefix("user_")?.split_once('_')?;
    if !canonical_snowflake(user_id) || !valid_connection_id(connection_id) {
        return None;
    }
    Some(RosterKey {
        user_id: user_id.parse().ok()?,
        connection_id: connection_id.to_owned(),
    })
}

pub fn valid_room(room: &str) -> bool {
    let id = RoomId(room.to_owned());
    id.channel_id().is_some()
        && (id.is_stream() || room.starts_with("guild_") || room.starts_with("dm_channel_"))
}

pub struct ControlView {
    rooms: Arc<dyn ControlRooms>,
    tables: Arc<ControlTables>,
    clock: fn() -> u64,
}

impl ControlView {
    pub fn new(
        rooms: Arc<dyn ControlRooms>,
        tables: Arc<ControlTables>,
        clock: fn() -> u64,
    ) -> Self {
        Self {
            rooms,
            tables,
            clock,
        }
    }

    pub fn directory(&self) -> Arc<dyn ControlRooms> {
        Arc::clone(&self.rooms)
    }

    pub async fn update(
        &self,
        room: &RoomId,
        user_id: u64,
        connection_id: Option<&str>,
        change: Override,
    ) -> Result<Updated, Unavailable> {
        let recorded =
            self.tables
                .record_override(room, user_id, connection_id, change, (self.clock)());
        let mut matched = 0;
        if let Some(handle) = self.rooms.find(room) {
            let connection = connection_id.map(str::to_owned);
            matched = answered(
                handle
                    .call(
                        |reply| ChannelCommand::UpdateParticipant {
                            user_id,
                            connection_id: connection,
                            update: change.update,
                            versions: change.versions,
                            reply,
                        },
                        ROOM_REPLY_TIMEOUT,
                    )
                    .await,
            )?
            .unwrap_or(0);
        }
        if recorded.is_err() {
            tracing::error!(
                event = "voice_control_overrides_full",
                room = room.0.as_str(),
                "voice control could not record a participant update"
            );
            return Err(Unavailable);
        }
        Ok(if matched > 0 {
            Updated::Applied
        } else {
            Updated::Pending
        })
    }

    pub async fn remove(
        &self,
        room: &RoomId,
        key: &RosterKey,
        jti: Option<&str>,
        decided_us: Option<u64>,
        cause: RemovalCause,
    ) -> Result<(), Unavailable> {
        let now = (self.clock)();
        let (recorded, scope) = match jti.filter(|jti| !jti.is_empty()) {
            Some(jti) => (
                self.tables
                    .deny(&key.identity(), jti, now + PENDING_OVERRIDE_TTL_SECS, now),
                RemovalScope::Token(jti.to_owned()),
            ),
            None => {
                let cut_us = removal_cut_us(decided_us, now, CLOCK_TOLERANCE_SECS);
                match self.tables.revoke(room, &key.identity(), cut_us, now) {
                    Ok(stored) => (Ok(()), RemovalScope::AuthorizedThrough(stored.cut_us())),
                    Err(full) => (Err(full), RemovalScope::AuthorizedThrough(cut_us)),
                }
            }
        };
        if let Some(handle) = self.rooms.find(room) {
            let target = key.clone();
            answered(
                handle
                    .call(
                        |reply| ChannelCommand::RemoveParticipant {
                            key: target,
                            scope,
                            cause,
                            reply,
                        },
                        ROOM_REPLY_TIMEOUT,
                    )
                    .await,
            )?;
        }
        if recorded.is_err() {
            tracing::error!(
                event = "voice_control_denials_full",
                room = room.0.as_str(),
                "voice control could not record a removed token"
            );
            return Err(Unavailable);
        }
        Ok(())
    }

    pub async fn participants(&self, room: &RoomId) -> Result<Vec<Participant>, Unavailable> {
        let Some(handle) = self.rooms.find(room) else {
            return Ok(Vec::new());
        };
        Ok(participants(&handle).await?.unwrap_or_default())
    }

    pub async fn participant(
        &self,
        room: &RoomId,
        key: &RosterKey,
    ) -> Result<Option<Participant>, Unavailable> {
        let identity = key.identity();
        Ok(self
            .participants(room)
            .await?
            .into_iter()
            .find(|participant| participant.identity == identity))
    }

    pub async fn rooms(&self) -> RoomListings {
        let handles = self.rooms.hosted();
        let answers = join_all(handles.iter().map(participant_count)).await;
        let mut listings = RoomListings {
            rooms: Vec::with_capacity(handles.len()),
            unlisted: 0,
        };
        for (handle, answer) in handles.iter().zip(answers) {
            match answer {
                Ok(Some(num_participants)) => listings.rooms.push(RoomListing {
                    name: handle.room().0.clone(),
                    num_participants,
                    stage: handle.stage_counts(),
                }),
                Ok(None) => {}
                Err(Unavailable) => {
                    listings.unlisted += 1;
                    tracing::warn!(
                        event = "voice_control_room_unlisted",
                        room = handle.room().0.as_str(),
                        "a room did not answer list_rooms in time and is left out"
                    );
                }
            }
        }
        listings
            .rooms
            .sort_by(|left, right| left.name.cmp(&right.name));
        listings
    }
}

async fn participants(handle: &ChannelHandle) -> Result<Option<Vec<Participant>>, Unavailable> {
    answered(
        handle
            .call(
                |reply| ChannelCommand::Participants {
                    reply: ParticipantsReply::Listed(reply),
                },
                ROOM_REPLY_TIMEOUT,
            )
            .await,
    )
}

async fn participant_count(handle: &ChannelHandle) -> Result<Option<usize>, Unavailable> {
    answered(
        handle
            .call(
                |reply| ChannelCommand::Participants {
                    reply: ParticipantsReply::Counted(reply),
                },
                ROOM_REPLY_TIMEOUT,
            )
            .await,
    )
}

fn answered<T>(reply: Result<T, ChannelError>) -> Result<Option<T>, Unavailable> {
    match reply {
        Ok(value) => Ok(Some(value)),
        Err(ChannelError::Closed) => Ok(None),
        Err(_) => Err(Unavailable),
    }
}
