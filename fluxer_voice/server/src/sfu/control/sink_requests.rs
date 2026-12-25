// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;

use crate::sfu::forward::SharedChannelGraph;
use crate::sfu::forward::channel_owners::ChannelOwners;
use crate::sfu::forward::sink_stream::{
    ChannelSinkApplyResult, ChannelSinkSession, LayerSelection, PublisherSinkStreamAbort,
    PublisherSinkStreamAppend, PublisherSinkStreamCommit, PublisherSinkStreamMode,
    PublisherSinkStreamStart, SinkWantSource, StreamPublisherSinkChange,
    StreamPublisherSinkConnection,
};
use crate::sfu::session::TrackSource;

use super::proto::{
    self, CompactChannelSinkConnection, CompactChannelSinkPayload, Outbound,
    PublisherSinkConnectionOperation, PublisherSinkStreamPhase, Request,
    SinkWantSource as ProtoSinkWantSource,
};
use super::request_completion::await_media_write_barriers;
use super::request_identity::{request_channel_key, request_session_key};
use super::request_routing::stale_session_error;

type ParsedSinkProfile = (Arc<[SinkWantSource]>, Arc<[LayerSelection]>);

pub(super) async fn dispatch_sink_control_request(
    owners: &ChannelOwners,
    request: Request,
) -> Outbound {
    let command = match sink_command(request) {
        Ok(command) => command,
        Err(error) => return error,
    };
    let channel_key = request_channel_key(command.channel_id);
    let Some(graph) = owners.graph_for_channel(&channel_key) else {
        return stale_session_error();
    };
    stream_publisher_sink_wants(&graph, &channel_key, command).await
}

fn sink_command(request: Request) -> Result<PublisherSinkStreamCommand, Outbound> {
    let Request::StreamPublisherSinkWants {
        channel_id,
        incarnation,
        revision,
        phase,
        publisher,
        sequence,
        connection_count,
        payload_hash,
        compact,
        publisher_bytes,
        differential,
    } = request
    else {
        unreachable!("sink dispatcher received another request kind")
    };
    let publisher = ChannelSinkSession {
        key: request_session_key(publisher.user_id, publisher.session_id),
        generation: publisher.generation,
    };
    let mode = if differential {
        PublisherSinkStreamMode::Differential
    } else {
        PublisherSinkStreamMode::Replacement
    };
    let phase = parse_sink_phase(PublisherSinkPhaseInput {
        phase,
        publisher: &publisher,
        mode,
        sequence,
        connection_count,
        payload_hash,
        compact,
        publisher_bytes,
    })?;
    Ok(PublisherSinkStreamCommand {
        channel_id,
        incarnation,
        revision,
        publisher,
        mode,
        phase,
    })
}

struct PublisherSinkPhaseInput<'a> {
    phase: PublisherSinkStreamPhase,
    publisher: &'a ChannelSinkSession,
    mode: PublisherSinkStreamMode,
    sequence: u32,
    connection_count: u64,
    payload_hash: [u8; 32],
    compact: Option<CompactChannelSinkPayload>,
    publisher_bytes: Vec<u8>,
}

fn parse_sink_phase(
    input: PublisherSinkPhaseInput<'_>,
) -> Result<PublisherSinkPhaseCommand, Outbound> {
    match input.phase {
        PublisherSinkStreamPhase::Start => Ok(PublisherSinkPhaseCommand::Start),
        PublisherSinkStreamPhase::Append => {
            let compact = input
                .compact
                .ok_or_else(|| channel_sink_error("invalid_snapshot"))?;
            let changes = parse_streamed_publisher_changes(compact, input.publisher, input.mode)
                .map_err(streamed_publisher_changes_error)?;
            Ok(PublisherSinkPhaseCommand::Append {
                sequence: input.sequence,
                connection_count: input.connection_count,
                payload_hash: input.payload_hash,
                publisher_bytes: input.publisher_bytes,
                changes,
            })
        }
        PublisherSinkStreamPhase::Commit => Ok(PublisherSinkPhaseCommand::Commit {
            sequence: input.sequence,
            connection_count: input.connection_count,
            payload_hash: input.payload_hash,
        }),
        PublisherSinkStreamPhase::Abort => Ok(PublisherSinkPhaseCommand::Abort),
    }
}

fn parse_sink_profile(sources: &[ProtoSinkWantSource]) -> Option<ParsedSinkProfile> {
    let mut parsed_sources = Vec::with_capacity(sources.len());
    let mut selections = Vec::with_capacity(sources.len());
    let mut seen_sources = 0u8;
    for source in sources {
        let track = TrackSource::from_wire(&source.source)?;
        let source_bit = match track {
            TrackSource::Mic => 1 << 0,
            TrackSource::Camera => 1 << 1,
            TrackSource::ScreenVideo => 1 << 2,
            TrackSource::ScreenAudio => 1 << 3,
            TrackSource::Rtx => unreachable!("wire sink source cannot be RTX"),
        };
        if seen_sources & source_bit != 0 {
            return None;
        }
        seen_sources |= source_bit;
        parsed_sources.push(SinkWantSource {
            source: track,
            any: source.any != 0,
        });
        if !track.is_video() {
            continue;
        }
        if source.quality == 0 {
            continue;
        }
        if source.quality > u32::from(u8::MAX) {
            return None;
        }
        selections.push(LayerSelection {
            source: track,
            rid: Arc::from(source.rid.as_str()),
            pixel_count: source.pixel_count,
            quality: source.quality,
            max_fps: source.max_fps,
        });
    }
    Some((Arc::from(parsed_sources), Arc::from(selections)))
}

pub(super) struct PublisherSinkStreamCommand {
    channel_id: u64,
    incarnation: u64,
    revision: u64,
    publisher: ChannelSinkSession,
    mode: PublisherSinkStreamMode,
    phase: PublisherSinkPhaseCommand,
}

pub(super) enum PublisherSinkPhaseCommand {
    Start,
    Append {
        sequence: u32,
        connection_count: u64,
        payload_hash: [u8; 32],
        publisher_bytes: Vec<u8>,
        changes: Vec<StreamPublisherSinkChange>,
    },
    Commit {
        sequence: u32,
        connection_count: u64,
        payload_hash: [u8; 32],
    },
    Abort,
}

async fn stream_publisher_sink_wants(
    graph: &SharedChannelGraph,
    channel_key: &str,
    command: PublisherSinkStreamCommand,
) -> Outbound {
    let (result, barriers) = {
        let mut guard = graph.lock();
        let result = match command.phase {
            PublisherSinkPhaseCommand::Start => {
                guard.start_publisher_sink_stream(PublisherSinkStreamStart {
                    channel: channel_key,
                    incarnation: command.incarnation,
                    revision: command.revision,
                    publisher: command.publisher,
                    mode: command.mode,
                })
            }
            PublisherSinkPhaseCommand::Append {
                sequence,
                connection_count,
                payload_hash,
                publisher_bytes,
                changes,
            } => guard.append_publisher_sink_stream(PublisherSinkStreamAppend {
                channel: channel_key,
                incarnation: command.incarnation,
                revision: command.revision,
                publisher: &command.publisher,
                mode: command.mode,
                sequence,
                connection_count,
                payload_hash,
                payload: &publisher_bytes,
                changes,
            }),
            PublisherSinkPhaseCommand::Commit {
                sequence,
                connection_count,
                payload_hash,
            } => guard.commit_publisher_sink_stream(PublisherSinkStreamCommit {
                channel: channel_key,
                incarnation: command.incarnation,
                revision: command.revision,
                publisher: &command.publisher,
                mode: command.mode,
                sequence,
                connection_count,
                payload_hash,
            }),
            PublisherSinkPhaseCommand::Abort => {
                guard.abort_publisher_sink_stream(PublisherSinkStreamAbort {
                    channel: channel_key,
                    incarnation: command.incarnation,
                    revision: command.revision,
                    publisher: &command.publisher,
                    mode: command.mode,
                })
            }
        };
        (result, guard.take_teardown_barriers(channel_key))
    };
    await_media_write_barriers(barriers).await;
    channel_sink_result(result)
}

enum StreamedPublisherChangesError {
    InvalidSnapshot,
    Backpressure,
}

fn streamed_publisher_changes_error(error: StreamedPublisherChangesError) -> Outbound {
    match error {
        StreamedPublisherChangesError::InvalidSnapshot => channel_sink_error("invalid_snapshot"),
        StreamedPublisherChangesError::Backpressure => channel_sink_error("backpressure"),
    }
}

fn parse_streamed_publisher_changes(
    compact: CompactChannelSinkPayload,
    expected_publisher: &ChannelSinkSession,
    mode: PublisherSinkStreamMode,
) -> Result<Vec<StreamPublisherSinkChange>, StreamedPublisherChangesError> {
    if compact.sessions.len() > proto::SINK_SESSIONS_PER_CHUNK_MAX {
        return Err(StreamedPublisherChangesError::InvalidSnapshot);
    }
    let sessions: Vec<ChannelSinkSession> = compact
        .sessions
        .into_iter()
        .map(|session| ChannelSinkSession {
            key: request_session_key(session.user_id, session.session_id),
            generation: session.generation,
        })
        .collect();
    let mut profiles: Vec<ParsedSinkProfile> = Vec::with_capacity(compact.profiles.len());
    for profile in compact.profiles {
        profiles.push(
            parse_sink_profile(&profile).ok_or(StreamedPublisherChangesError::InvalidSnapshot)?,
        );
    }
    let publishers = compact.publishers;
    let [publisher] = publishers.as_slice() else {
        return Err(StreamedPublisherChangesError::InvalidSnapshot);
    };
    let publisher_index = usize::try_from(publisher.publisher_index)
        .map_err(|_| StreamedPublisherChangesError::InvalidSnapshot)?;
    let publisher_session = sessions
        .get(publisher_index)
        .ok_or(StreamedPublisherChangesError::InvalidSnapshot)?;
    if publisher_session != expected_publisher {
        return Err(StreamedPublisherChangesError::InvalidSnapshot);
    }
    let mut changes = Vec::new();
    changes
        .try_reserve(publisher.connections.len())
        .map_err(|_| StreamedPublisherChangesError::Backpressure)?;
    for connection in &publisher.connections {
        changes.push(parse_streamed_publisher_change(
            connection, &sessions, &profiles, mode,
        )?);
    }
    Ok(changes)
}

fn parse_streamed_publisher_change(
    connection: &CompactChannelSinkConnection,
    sessions: &[ChannelSinkSession],
    profiles: &[ParsedSinkProfile],
    mode: PublisherSinkStreamMode,
) -> Result<StreamPublisherSinkChange, StreamedPublisherChangesError> {
    let subscriber_index = usize::try_from(connection.subscriber_index)
        .map_err(|_| StreamedPublisherChangesError::InvalidSnapshot)?;
    let profile_index = usize::try_from(connection.profile_index)
        .map_err(|_| StreamedPublisherChangesError::InvalidSnapshot)?;
    let subscriber = sessions
        .get(subscriber_index)
        .ok_or(StreamedPublisherChangesError::InvalidSnapshot)?
        .clone();
    let profile = profiles
        .get(profile_index)
        .ok_or(StreamedPublisherChangesError::InvalidSnapshot)?;
    let streamed = StreamPublisherSinkConnection {
        subscriber: subscriber.clone(),
        sources: Arc::clone(&profile.0),
        selections: Arc::clone(&profile.1),
    };
    match connection.operation {
        PublisherSinkConnectionOperation::Replace => {
            if mode != PublisherSinkStreamMode::Replacement {
                return Err(StreamedPublisherChangesError::InvalidSnapshot);
            }
            if profile.0.is_empty() {
                return Err(StreamedPublisherChangesError::InvalidSnapshot);
            }
            Ok(StreamPublisherSinkChange::Replace(streamed))
        }
        PublisherSinkConnectionOperation::Add => {
            parse_differential_sink_change(mode, profile, StreamPublisherSinkChange::Add(streamed))
        }
        PublisherSinkConnectionOperation::Update => parse_differential_sink_change(
            mode,
            profile,
            StreamPublisherSinkChange::Update(streamed),
        ),
        PublisherSinkConnectionOperation::Remove => {
            if mode != PublisherSinkStreamMode::Differential {
                return Err(StreamedPublisherChangesError::InvalidSnapshot);
            }
            if !profile.0.is_empty() {
                return Err(StreamedPublisherChangesError::InvalidSnapshot);
            }
            if !profile.1.is_empty() {
                return Err(StreamedPublisherChangesError::InvalidSnapshot);
            }
            Ok(StreamPublisherSinkChange::Remove(subscriber))
        }
    }
}

fn parse_differential_sink_change(
    mode: PublisherSinkStreamMode,
    profile: &ParsedSinkProfile,
    change: StreamPublisherSinkChange,
) -> Result<StreamPublisherSinkChange, StreamedPublisherChangesError> {
    if mode != PublisherSinkStreamMode::Differential {
        return Err(StreamedPublisherChangesError::InvalidSnapshot);
    }
    if profile.0.is_empty() {
        return Err(StreamedPublisherChangesError::InvalidSnapshot);
    }
    Ok(change)
}

pub(super) fn channel_sink_result(result: ChannelSinkApplyResult) -> Outbound {
    match result {
        ChannelSinkApplyResult::Staged
        | ChannelSinkApplyResult::Applied
        | ChannelSinkApplyResult::Idempotent => Outbound::Ok,
        ChannelSinkApplyResult::MissingChannel | ChannelSinkApplyResult::StaleSession => {
            stale_session_error()
        }
        ChannelSinkApplyResult::StaleRevision => channel_sink_error("stale_revision"),
        ChannelSinkApplyResult::RevisionGap => channel_sink_error("revision_gap"),
        ChannelSinkApplyResult::RevisionConflict => channel_sink_error("revision_conflict"),
        ChannelSinkApplyResult::InvalidSnapshot => channel_sink_error("invalid_snapshot"),
        ChannelSinkApplyResult::InvalidPayloadHash => channel_sink_error("invalid_payload_hash"),
        ChannelSinkApplyResult::TransactionTooLarge => channel_sink_error("transaction_too_large"),
        ChannelSinkApplyResult::Backpressure => channel_sink_error("backpressure"),
    }
}

pub(super) fn channel_sink_error(code: &'static str) -> Outbound {
    Outbound::Error {
        code: format!("channel_sink_{code}"),
    }
}
