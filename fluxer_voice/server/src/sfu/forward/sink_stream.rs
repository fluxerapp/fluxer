// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Instant;

use crate::sfu::media_write_epoch::SinkMediaEpochSource;
use crate::sfu::pixel_count::PixelCount;
use crate::sfu::session::{SessionKey, TrackSource};
use crate::sfu::session_table::SessionHandle;

use super::SessionMediaKey;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SinkWantSource {
    pub source: TrackSource,
    pub any: bool,
}

#[derive(Debug, Clone)]
pub(super) struct SinkWants {
    pub(super) sources: Arc<[SinkWantSource]>,
    pub(super) publisher_generation: u64,
    pub(super) subscriber_generation: u64,
    pub(super) publisher_handle: SessionHandle,
    pub(super) subscriber_handle: SessionHandle,
    pub(super) camera_media_epoch: SinkMediaEpochSource,
    pub(super) screen_media_epoch: SinkMediaEpochSource,
    pub(super) staged_stream_generation: u64,
}

impl SinkWants {
    pub(super) fn media_key(&self, source: TrackSource) -> SessionMediaKey {
        SessionMediaKey::new(self.publisher_handle, self.subscriber_handle, source)
    }

    pub(super) fn handles_match(
        &self,
        publisher: SessionHandle,
        subscriber: SessionHandle,
    ) -> bool {
        self.publisher_handle == publisher && self.subscriber_handle == subscriber
    }

    pub(super) fn matches_stream_snapshot(
        &self,
        sources: &[SinkWantSource],
        publisher_generation: u64,
        subscriber_generation: u64,
    ) -> bool {
        self.sources.as_ref() == sources
            && self.publisher_generation == publisher_generation
            && self.subscriber_generation == subscriber_generation
    }

    pub(super) fn wants(&self, source: TrackSource) -> bool {
        self.sources
            .iter()
            .any(|item| item.source == source && item.any)
    }

    pub(super) fn active_sources(&self) -> impl Iterator<Item = TrackSource> + '_ {
        self.sources
            .iter()
            .filter(|item| item.any)
            .map(|item| item.source)
    }
}

#[derive(Debug)]
pub(super) struct StagedSinkWants {
    pub(super) sources: Arc<[SinkWantSource]>,
    pub(super) publisher_generation: u64,
    pub(super) subscriber_generation: u64,
    pub(super) staged_stream_generation: u64,
}

impl StagedSinkWants {
    pub(super) fn activate(
        self,
        publisher_handle: SessionHandle,
        subscriber_handle: SessionHandle,
    ) -> SinkWants {
        assert_ne!(publisher_handle, subscriber_handle);
        SinkWants {
            sources: self.sources,
            publisher_generation: self.publisher_generation,
            subscriber_generation: self.subscriber_generation,
            publisher_handle,
            subscriber_handle,
            camera_media_epoch: SinkMediaEpochSource::new(),
            screen_media_epoch: SinkMediaEpochSource::new(),
            staged_stream_generation: self.staged_stream_generation,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LayerSelection {
    pub source: TrackSource,
    pub rid: Arc<str>,
    pub pixel_count: PixelCount,
    pub quality: u32,
    pub max_fps: Option<u16>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ChannelSinkSession {
    pub key: SessionKey,
    pub generation: u64,
}

#[derive(Debug, Clone)]
pub struct StreamPublisherSinkConnection {
    pub subscriber: ChannelSinkSession,
    pub sources: Arc<[SinkWantSource]>,
    pub selections: Arc<[LayerSelection]>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PublisherSinkStreamMode {
    Replacement,
    Differential,
}

#[derive(Debug, Clone)]
pub enum StreamPublisherSinkChange {
    Replace(StreamPublisherSinkConnection),
    Add(StreamPublisherSinkConnection),
    Update(StreamPublisherSinkConnection),
    Remove(ChannelSinkSession),
}

impl StreamPublisherSinkChange {
    pub(super) fn subscriber(&self) -> &ChannelSinkSession {
        match self {
            Self::Replace(connection) | Self::Add(connection) | Self::Update(connection) => {
                &connection.subscriber
            }
            Self::Remove(subscriber) => subscriber,
        }
    }
}

#[derive(Debug)]
pub struct PublisherSinkStreamStart<'a> {
    pub channel: &'a str,
    pub incarnation: u64,
    pub revision: u64,
    pub publisher: ChannelSinkSession,
    pub mode: PublisherSinkStreamMode,
}

#[derive(Debug, Clone, Copy)]
pub struct PublisherSinkStreamAbort<'a> {
    pub channel: &'a str,
    pub incarnation: u64,
    pub revision: u64,
    pub publisher: &'a ChannelSinkSession,
    pub mode: PublisherSinkStreamMode,
}

#[derive(Debug)]
pub struct PublisherSinkStreamAppend<'a> {
    pub channel: &'a str,
    pub incarnation: u64,
    pub revision: u64,
    pub publisher: &'a ChannelSinkSession,
    pub mode: PublisherSinkStreamMode,
    pub sequence: u32,
    pub connection_count: u64,
    pub payload_hash: [u8; 32],
    pub payload: &'a [u8],
    pub changes: Vec<StreamPublisherSinkChange>,
}

#[derive(Debug, Clone, Copy)]
pub struct PublisherSinkStreamCommit<'a> {
    pub channel: &'a str,
    pub incarnation: u64,
    pub revision: u64,
    pub publisher: &'a ChannelSinkSession,
    pub mode: PublisherSinkStreamMode,
    pub sequence: u32,
    pub connection_count: u64,
    pub payload_hash: [u8; 32],
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChannelSinkApplyResult {
    Staged,
    Applied,
    Idempotent,
    MissingChannel,
    StaleRevision,
    RevisionGap,
    RevisionConflict,
    InvalidSnapshot,
    InvalidPayloadHash,
    TransactionTooLarge,
    StaleSession,
    Backpressure,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct AppliedChannelSinkRevision {
    pub(super) incarnation: u64,
    pub(super) revision: u64,
}

#[derive(Debug, Clone)]
pub(super) struct AppliedPublisherSinkCompletion {
    pub(super) incarnation: u64,
    pub(super) revision: u64,
    pub(super) publisher: ChannelSinkSession,
    pub(super) sequence: u32,
    pub(super) connection_count: u64,
    pub(super) payload_hash: [u8; 32],
    pub(super) mode: PublisherSinkStreamMode,
}

#[derive(Debug)]
pub(super) struct StagedPublisherSinkStream {
    pub(super) incarnation: u64,
    pub(super) revision: u64,
    pub(super) publisher: ChannelSinkSession,
    pub(super) publisher_plan_generation: u64,
    pub(super) mode: PublisherSinkStreamMode,
    pub(super) stream_generation: u64,
    pub(super) next_sequence: u32,
    pub(super) last_sequence: Option<u32>,
    pub(super) connection_count: u64,
    pub(super) payload_hash: [u8; 32],
    pub(super) changes: BTreeMap<SessionKey, StagedPublisherSinkChange>,
    pub(super) expires_at: Instant,
    pub(super) invalidated: bool,
}

#[derive(Debug)]
pub(super) struct StagedPublisherSinkConnection {
    pub(super) wants: StagedSinkWants,
    pub(super) selections: Arc<[LayerSelection]>,
}

pub(super) struct ActivePublisherSinkConnection {
    pub(super) wants: SinkWants,
    pub(super) selections: Arc<[LayerSelection]>,
}

#[derive(Debug)]
pub(super) enum StagedPublisherSinkChange {
    Replace(StagedPublisherSinkConnection),
    Add(StagedPublisherSinkConnection),
    Update(StagedPublisherSinkConnection),
    Remove { subscriber_generation: u64 },
}
