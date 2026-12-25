// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashSet;

use super::{
    CONTROL_STRING_BYTES_MAX, CompactChannelSinkPayload, CompactChannelSinkPublisher,
    ControlDecodeError, SINK_CHUNK_BYTES_MAX, SINK_CONNECTIONS_PER_CHUNK_MAX,
    SINK_PROFILES_PER_CHUNK_MAX, SINK_PUBLISHERS_PER_CHUNK_MAX, SINK_SESSIONS_PER_CHUNK_MAX,
    SINK_SOURCES_PER_PROFILE_MAX, SessionRef, SinkCanonicalError, SinkWantSource,
};

pub fn canonical_compact_channel_sink_payload(
    compact: &CompactChannelSinkPayload,
) -> Result<Vec<u8>, ControlDecodeError> {
    let mut bytes = Vec::new();
    write_canonical_sink_chunk(&mut bytes, compact)
        .map_err(|error| ControlDecodeError::InvalidPayload(format!("{error:?}")))?;
    Ok(bytes)
}

fn write_canonical_sink_chunk(
    out: &mut Vec<u8>,
    compact: &CompactChannelSinkPayload,
) -> Result<(), SinkCanonicalError> {
    let payload_start = out.len();
    write_canonical_sink_dictionary(out, compact)?;
    write_sink_u32_count(
        out,
        "stream_publisher_sink_wants.publishers",
        compact.publishers.len(),
        SINK_PUBLISHERS_PER_CHUNK_MAX,
    )?;
    write_canonical_sink_publishers(out, compact)?;
    let payload_bytes = out.len() - payload_start;
    if payload_bytes > SINK_CHUNK_BYTES_MAX {
        return Err(SinkCanonicalError::TooManyItems {
            tag: "stream_publisher_sink_wants.chunk_bytes",
            count: payload_bytes,
            max: SINK_CHUNK_BYTES_MAX,
        });
    }
    Ok(())
}

fn write_canonical_sink_dictionary(
    out: &mut Vec<u8>,
    compact: &CompactChannelSinkPayload,
) -> Result<(), SinkCanonicalError> {
    let mut sessions = HashSet::with_capacity(compact.sessions.len());
    write_sink_u32_count(
        out,
        "stream_publisher_sink_wants.sessions",
        compact.sessions.len(),
        SINK_SESSIONS_PER_CHUNK_MAX,
    )?;
    for session in &compact.sessions {
        if session.user_id == 0 {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        if session.session_id.is_empty() {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        if !sessions.insert(session) {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        write_canonical_sink_session_ref(out, session)?;
    }
    let mut profiles = HashSet::with_capacity(compact.profiles.len());
    write_sink_u32_count(
        out,
        "stream_publisher_sink_wants.profiles",
        compact.profiles.len(),
        SINK_PROFILES_PER_CHUNK_MAX,
    )?;
    for profile in &compact.profiles {
        if !profiles.insert(profile) {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        write_canonical_sink_profile(out, profile)?;
    }
    Ok(())
}

fn write_canonical_sink_publishers(
    out: &mut Vec<u8>,
    compact: &CompactChannelSinkPayload,
) -> Result<(), SinkCanonicalError> {
    let mut publishers = HashSet::with_capacity(compact.publishers.len());
    for publisher in &compact.publishers {
        let publisher_index =
            usize::try_from(publisher.publisher_index).expect("bounded publisher index fits usize");
        if publisher_index >= compact.sessions.len() {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        if !publishers.insert(publisher.publisher_index) {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        out.extend_from_slice(&publisher.publisher_index.to_be_bytes());
        write_sink_u32_count(
            out,
            "stream_publisher_sink_wants.connections",
            publisher.connections.len(),
            SINK_CONNECTIONS_PER_CHUNK_MAX,
        )?;
        write_canonical_sink_connections(out, compact, publisher)?;
    }
    Ok(())
}

fn write_canonical_sink_connections(
    out: &mut Vec<u8>,
    compact: &CompactChannelSinkPayload,
    publisher: &CompactChannelSinkPublisher,
) -> Result<(), SinkCanonicalError> {
    let mut subscribers = HashSet::with_capacity(publisher.connections.len());
    for connection in &publisher.connections {
        let subscriber_index = usize::try_from(connection.subscriber_index)
            .expect("bounded subscriber index fits usize");
        let profile_index =
            usize::try_from(connection.profile_index).expect("bounded profile index fits usize");
        if subscriber_index >= compact.sessions.len() {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        if profile_index >= compact.profiles.len() {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        if !subscribers.insert(connection.subscriber_index) {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        out.extend_from_slice(&connection.subscriber_index.to_be_bytes());
        out.extend_from_slice(&connection.profile_index.to_be_bytes());
        out.push(connection.operation.canonical_code());
    }
    Ok(())
}

fn write_canonical_sink_profile(
    out: &mut Vec<u8>,
    profile: &[SinkWantSource],
) -> Result<(), SinkCanonicalError> {
    write_sink_u8_count(
        out,
        "stream_publisher_sink_wants.sources",
        profile.len(),
        SINK_SOURCES_PER_PROFILE_MAX,
    )?;
    for source in profile {
        if !matches!(source.any, 0 | 1) {
            return Err(SinkCanonicalError::InvalidChunk);
        }
        write_sink_string(out, "sink_source.source", &source.source)?;
        out.push(source.any as u8);
        out.extend_from_slice(&source.quality.to_be_bytes());
        write_sink_string(out, "sink_source.rid", &source.rid)?;
        out.extend_from_slice(&source.pixel_count.to_be_bytes());
        out.extend_from_slice(&source.max_fps.unwrap_or(0).to_be_bytes());
    }
    Ok(())
}

fn write_canonical_sink_session_ref(
    out: &mut Vec<u8>,
    value: &SessionRef,
) -> Result<(), SinkCanonicalError> {
    out.extend_from_slice(&value.user_id.to_be_bytes());
    write_sink_string(out, "session_id", &value.session_id)?;
    out.extend_from_slice(&value.generation.to_be_bytes());
    Ok(())
}

fn write_sink_u8_count(
    out: &mut Vec<u8>,
    tag: &'static str,
    count: usize,
    max: usize,
) -> Result<(), SinkCanonicalError> {
    if count > max {
        return Err(SinkCanonicalError::TooManyItems { tag, count, max });
    }
    out.push(u8::try_from(count).expect("sink u8 count maximum fits in u8"));
    Ok(())
}

fn write_sink_u32_count(
    out: &mut Vec<u8>,
    tag: &'static str,
    count: usize,
    max: usize,
) -> Result<(), SinkCanonicalError> {
    if count > max {
        return Err(SinkCanonicalError::TooManyItems { tag, count, max });
    }
    out.extend_from_slice(
        &u32::try_from(count)
            .expect("sink u32 count maximum fits in u32")
            .to_be_bytes(),
    );
    Ok(())
}

fn write_sink_string(
    out: &mut Vec<u8>,
    field: &'static str,
    value: &str,
) -> Result<(), SinkCanonicalError> {
    let len = value.len();
    if len > CONTROL_STRING_BYTES_MAX {
        return Err(SinkCanonicalError::StringTooLong {
            field,
            len,
            max: CONTROL_STRING_BYTES_MAX,
        });
    }
    let encoded_len = u16::try_from(len).expect("bounded control string length fits u16");
    out.extend_from_slice(&encoded_len.to_be_bytes());
    out.extend_from_slice(value.as_bytes());
    Ok(())
}
