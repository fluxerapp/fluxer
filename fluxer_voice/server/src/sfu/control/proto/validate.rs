// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashSet;

use crate::limits::{CAMERA_FRAMERATE_MAX, SCREEN_FRAMERATE_MAX};
use crate::sfu::ingress_limit::{ASSIGNED_POLICE_HEADROOM_PERCENT, ASSIGNED_RATE_HEADROOM_PERCENT};
use crate::sfu::session::{QosLayerGrant, QosSourceLevel, TrackSource, VIDEO_LAYERS_MAX};
use fluxer_voice_dave::identity::validate_session_id;
use fluxer_voice_protocol::signalling::{VOICE_CAMERA_BACKUP_RID, VOICE_RTP_RID_BYTES_MAX};

use super::sink_canonical::canonical_compact_channel_sink_payload;
use super::{
    CONTROL_ACTIVE_RIDS_MAX, CONTROL_CODEC_STATES_MAX, CONTROL_CODECS_MAX,
    CONTROL_OFFERED_STREAMS_MAX, CONTROL_QOS_AUDIO_BPS_MAX, CONTROL_QOS_CLASS_MAX,
    CONTROL_QOS_LAYERS_MAX, CONTROL_QOS_LEVEL_MAX, CONTROL_QOS_LEVELS_MAX,
    CONTROL_STRING_BYTES_MAX, Codec, CompactChannelSinkPayload, ControlDecodeError, OfferedStream,
    PublisherSinkConnectionOperation, PublisherSinkStreamPhase, Request,
    SINK_CONNECTIONS_PER_APPEND_MAX, SessionCodecState, SessionRef, SinkWantSource, StreamType,
};

impl Request {
    pub fn validate(&self) -> Result<(), ControlDecodeError> {
        match self {
            Self::CreateChannel { channel_id }
            | Self::DestroyChannel { channel_id }
            | Self::SetChannelMesh { channel_id, .. } => require_channel_id(*channel_id),
            Self::AddSession {
                channel_id,
                user_id,
                session_id,
                generation,
                streams,
                pinned,
                ..
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("add_session.generation", *generation)?;
                require_count(
                    "add_session.offered_streams",
                    streams.len(),
                    CONTROL_OFFERED_STREAMS_MAX,
                )?;
                if let Some(pinned) = pinned {
                    require_count(
                        "add_session.pinned_layers",
                        pinned.layers.len(),
                        CONTROL_OFFERED_STREAMS_MAX,
                    )?;
                }
                validate_offered_streams(streams)
            }
            Self::RemoveSession {
                channel_id,
                user_id,
                session_id,
                generation,
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("remove_session.generation", *generation)
            }
            Self::DeclareSsrcs {
                channel_id,
                user_id,
                session_id,
                generation,
                active_rids,
                ..
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_count(
                    "declare_ssrcs.active_rids",
                    active_rids.len(),
                    CONTROL_ACTIVE_RIDS_MAX,
                )?;
                require_generation("declare_ssrcs.generation", *generation)?;
                validate_active_rids(active_rids)
            }
            Self::SetSpeaking {
                channel_id,
                user_id,
                session_id,
                generation,
                ..
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("set_speaking.generation", *generation)
            }
            Self::SetCodecs {
                channel_id,
                user_id,
                session_id,
                codecs,
                generation,
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("set_codecs.generation", *generation)?;
                validate_codecs(codecs)
            }
            Self::SetCodecStates { channel_id, states } => {
                require_channel_id(*channel_id)?;
                require_count(
                    "set_codec_states.states",
                    states.len(),
                    CONTROL_CODEC_STATES_MAX,
                )?;
                states.iter().try_for_each(validate_codec_state)
            }
            Self::SetSessionPermissions {
                channel_id,
                user_id,
                session_id,
                session_generation,
                ..
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation(
                    "set_session_permissions.session_generation",
                    *session_generation,
                )
            }
            Self::SetSessionQos {
                channel_id,
                user_id,
                session_id,
                generation,
                layers,
                audio,
                levels,
                ..
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("set_session_qos.generation", *generation)?;
                require_count(
                    "set_session_qos.layers",
                    layers.len(),
                    CONTROL_QOS_LAYERS_MAX,
                )?;
                require_count(
                    "set_session_qos.levels",
                    levels.len(),
                    CONTROL_QOS_LEVELS_MAX,
                )?;
                validate_qos_layers(layers)?;
                validate_qos_levels(levels)?;
                if audio.is_some_and(|audio| {
                    audio.mic_bps > CONTROL_QOS_AUDIO_BPS_MAX
                        || audio.screen_audio_bps > CONTROL_QOS_AUDIO_BPS_MAX
                }) {
                    return Err(ControlDecodeError::InvalidField("set_session_qos.audio"));
                }
                Ok(())
            }
            Self::SetSessionAudience {
                channel_id,
                user_id,
                session_id,
                generation,
                ..
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("set_session_audience.generation", *generation)
            }
            Self::SetSessionReceiveBudget {
                channel_id,
                user_id,
                session_id,
                generation,
                budget,
                ..
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("set_session_receive_budget.generation", *generation)?;
                budget.map_or(Ok(()), |budget| {
                    budget.validate().map_err(|_| {
                        ControlDecodeError::InvalidField("set_session_receive_budget.budget")
                    })
                })
            }
            Self::SetCameraPaused {
                channel_id,
                user_id,
                session_id,
                generation,
                ..
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("set_camera_paused.generation", *generation)
            }
            Self::SetSessionContention {
                channel_id,
                user_id,
                session_id,
                generation,
                class,
                egress_max_bps,
                ..
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("set_session_contention.generation", *generation)?;
                if *class > CONTROL_QOS_CLASS_MAX {
                    return Err(ControlDecodeError::InvalidField(
                        "set_session_contention.class",
                    ));
                }
                if *egress_max_bps == Some(0) {
                    return Err(ControlDecodeError::InvalidField(
                        "set_session_contention.egress_max_bps",
                    ));
                }
                Ok(())
            }
            Self::SetRoomQos {
                channel_id,
                video_ceiling_bps,
                egress_budget_bps,
                ingress_budget_bps,
                ..
            } => {
                require_channel_id(*channel_id)?;
                if *video_ceiling_bps == Some(0)
                    || *egress_budget_bps == Some(0)
                    || *ingress_budget_bps == Some(0)
                {
                    return Err(ControlDecodeError::InvalidField("set_room_qos.budget"));
                }
                Ok(())
            }
            Self::SetIngressHeadroom {
                channel_id,
                user_id,
                session_id,
                generation,
                source,
                ssrc,
                headroom_percent,
            } => {
                require_session(*channel_id, *user_id, session_id)?;
                require_generation("set_ingress_headroom.generation", *generation)?;
                let headroom = u64::from(*headroom_percent);
                if !source.is_video()
                    || *ssrc == Some(0)
                    || !(ASSIGNED_POLICE_HEADROOM_PERCENT..=ASSIGNED_RATE_HEADROOM_PERCENT)
                        .contains(&headroom)
                {
                    return Err(ControlDecodeError::InvalidField(
                        "set_ingress_headroom.headroom_percent",
                    ));
                }
                Ok(())
            }
            Self::StreamPublisherSinkWants {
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
            } => {
                require_channel_id(*channel_id)?;
                if *incarnation == 0 || *revision == 0 {
                    return Err(ControlDecodeError::InvalidField(
                        "stream_publisher_sink_wants.transaction",
                    ));
                }
                validate_session_ref(publisher)?;
                if let Some(payload) = compact {
                    validate_compact_channel_sink(payload)?;
                }
                let valid_phase = publisher_sink_progress_is_valid(PublisherSinkProgress {
                    phase: *phase,
                    compact: compact.as_ref(),
                    differential: *differential,
                    sequence: *sequence,
                    connection_count: *connection_count,
                    payload_hash: *payload_hash,
                });
                if !valid_phase {
                    return Err(ControlDecodeError::InvalidField(
                        "stream_publisher_sink_wants.progress",
                    ));
                }
                let canonical = match compact {
                    Some(payload) => canonical_compact_channel_sink_payload(payload)?,
                    None => Vec::new(),
                };
                if canonical != *publisher_bytes {
                    return Err(ControlDecodeError::InvalidField(
                        "stream_publisher_sink_wants.publisher_bytes",
                    ));
                }
                Ok(())
            }
            Self::Stats => Ok(()),
        }
    }
}

fn validate_qos_layers(layers: &[QosLayerGrant]) -> Result<(), ControlDecodeError> {
    let mut seen = HashSet::with_capacity(layers.len());
    for layer in layers {
        let framerate_valid = layer.max_framerate <= SCREEN_FRAMERATE_MAX;
        if layer.ssrc == 0 || !seen.insert(layer.ssrc) || !framerate_valid {
            return Err(ControlDecodeError::InvalidField("set_session_qos.layer"));
        }
    }
    Ok(())
}

fn validate_qos_levels(levels: &[QosSourceLevel]) -> Result<(), ControlDecodeError> {
    let mut seen = HashSet::with_capacity(levels.len());
    for level in levels {
        let shed_valid = level.shed_layers.is_none_or(|shed_layers| {
            usize::from(shed_layers) <= VIDEO_LAYERS_MAX
                && (shed_layers == 0 || level.source.is_video())
        });
        if level.source == TrackSource::Rtx
            || !seen.insert(level.source)
            || level
                .level
                .is_some_and(|level| level > CONTROL_QOS_LEVEL_MAX)
            || !shed_valid
        {
            return Err(ControlDecodeError::InvalidField("set_session_qos.level"));
        }
    }
    Ok(())
}

fn validate_active_rids(active_rids: &[String]) -> Result<(), ControlDecodeError> {
    let mut seen = HashSet::with_capacity(active_rids.len());
    for rid in active_rids {
        if rid.is_empty() || rid.len() > VOICE_RTP_RID_BYTES_MAX {
            return Err(ControlDecodeError::InvalidField("declare_ssrcs.active_rid"));
        }
        require_string("declare_ssrcs.active_rid", rid)?;
        if !seen.insert(rid.as_str()) {
            return Err(ControlDecodeError::InvalidField(
                "declare_ssrcs.active_rids",
            ));
        }
    }
    Ok(())
}

struct PublisherSinkProgress<'a> {
    phase: PublisherSinkStreamPhase,
    compact: Option<&'a CompactChannelSinkPayload>,
    differential: bool,
    sequence: u32,
    connection_count: u64,
    payload_hash: [u8; 32],
}

fn publisher_sink_progress_is_valid(progress: PublisherSinkProgress<'_>) -> bool {
    match progress.phase {
        PublisherSinkStreamPhase::Start | PublisherSinkStreamPhase::Abort => {
            if !publisher_sink_zero_progress(&progress) {
                return false;
            }
            progress.compact.is_none()
        }
        PublisherSinkStreamPhase::Append => publisher_sink_append_is_valid(&progress),
        PublisherSinkStreamPhase::Commit => publisher_sink_commit_is_valid(&progress),
    }
}

fn publisher_sink_zero_progress(progress: &PublisherSinkProgress<'_>) -> bool {
    if progress.sequence != 0 {
        return false;
    }
    if progress.connection_count != 0 {
        return false;
    }
    progress.payload_hash == [0; 32]
}

fn publisher_sink_append_is_valid(progress: &PublisherSinkProgress<'_>) -> bool {
    let Some(payload) = progress.compact else {
        return false;
    };
    let [publisher] = payload.publishers.as_slice() else {
        return false;
    };
    if publisher.connections.is_empty() {
        return false;
    }
    if publisher.connections.len() > SINK_CONNECTIONS_PER_APPEND_MAX {
        return false;
    }
    for connection in &publisher.connections {
        let replaces = connection.operation == PublisherSinkConnectionOperation::Replace;
        if progress.differential == replaces {
            return false;
        }
    }
    true
}

fn publisher_sink_commit_is_valid(progress: &PublisherSinkProgress<'_>) -> bool {
    if progress.compact.is_some() {
        return false;
    }
    if progress.sequence != 0 {
        return true;
    }
    if progress.connection_count != 0 {
        return false;
    }
    progress.payload_hash == [0; 32]
}

fn validate_compact_channel_sink(
    compact: &CompactChannelSinkPayload,
) -> Result<(), ControlDecodeError> {
    compact.sessions.iter().try_for_each(validate_session_ref)?;
    for profile in &compact.profiles {
        profile
            .iter()
            .try_for_each(validate_publisher_sink_source)?;
    }
    Ok(())
}

fn validate_publisher_sink_source(source: &SinkWantSource) -> Result<(), ControlDecodeError> {
    require_string("publisher_sink_source.source", &source.source)?;
    require_string("publisher_sink_source.rid", &source.rid)?;
    if !matches!(source.any, 0 | 1) {
        return Err(ControlDecodeError::InvalidField(
            "publisher_sink_source.any",
        ));
    }
    Ok(())
}

fn validate_offered_stream(stream: &OfferedStream) -> Result<(), ControlDecodeError> {
    if stream.rid.is_empty() || stream.rid.len() > VOICE_RTP_RID_BYTES_MAX {
        return Err(ControlDecodeError::InvalidField("offered_stream.rid"));
    }
    require_string("offered_stream.rid", &stream.rid)?;
    if stream.quality == 0 || stream.quality > u32::from(u8::MAX) {
        return Err(ControlDecodeError::InvalidField("offered_stream.quality"));
    }
    if stream.max_bitrate_bps == 0 {
        return Err(ControlDecodeError::InvalidField(
            "offered_stream.max_bitrate_bps",
        ));
    }
    let framerate_max = match stream.stream_type {
        StreamType::Video => CAMERA_FRAMERATE_MAX,
        StreamType::Screen => SCREEN_FRAMERATE_MAX,
    };
    if stream.max_framerate == 0 || stream.max_framerate > framerate_max {
        return Err(ControlDecodeError::InvalidField(
            "offered_stream.max_framerate",
        ));
    }
    Ok(())
}

fn validate_offered_streams(streams: &[OfferedStream]) -> Result<(), ControlDecodeError> {
    streams.iter().try_for_each(validate_offered_stream)?;
    let mut video_layers = 0usize;
    let mut screen_layers = 0usize;
    for (index, stream) in streams.iter().enumerate() {
        let count = match stream.stream_type {
            StreamType::Video => &mut video_layers,
            StreamType::Screen => &mut screen_layers,
        };
        *count += 1;
        if *count > VIDEO_LAYERS_MAX {
            return Err(ControlDecodeError::TooManyItems {
                field: "add_session.offered_streams_per_source",
                count: *count,
                max: VIDEO_LAYERS_MAX,
            });
        }
        if streams[..index].iter().any(|previous| {
            previous.stream_type == stream.stream_type && previous.rid == stream.rid
        }) {
            return Err(ControlDecodeError::InvalidField(
                "add_session.offered_streams",
            ));
        }
    }
    let backup = |stream: &&OfferedStream| stream.rid == VOICE_CAMERA_BACKUP_RID;
    let backup_valid = streams.iter().filter(backup).all(|stream| {
        stream.stream_type == StreamType::Video
            && streams.iter().any(|primary| {
                primary.stream_type == StreamType::Video && primary.rid != VOICE_CAMERA_BACKUP_RID
            })
    });
    if !backup_valid {
        return Err(ControlDecodeError::InvalidField(
            "add_session.offered_streams",
        ));
    }
    Ok(())
}

fn validate_codec_state(state: &SessionCodecState) -> Result<(), ControlDecodeError> {
    validate_session_ref(&state.session)?;
    require_string(
        "codec_state.negotiated_video_codec",
        &state.negotiated_video_codec,
    )?;
    if let Some(codec) = &state.negotiated_screen_codec {
        require_string("codec_state.negotiated_screen_codec", codec)?;
    }
    if let Some(codec) = &state.backup_video_codec {
        require_string("codec_state.backup_video_codec", codec)?;
    }
    validate_codecs(&state.codecs)
}

fn validate_codecs(codecs: &[Codec]) -> Result<(), ControlDecodeError> {
    require_count("codecs", codecs.len(), CONTROL_CODECS_MAX)?;
    codecs
        .iter()
        .try_for_each(|codec| require_string("codec.name", &codec.name))
}

fn validate_session_ref(session: &SessionRef) -> Result<(), ControlDecodeError> {
    if session.user_id == 0 {
        return Err(ControlDecodeError::InvalidField("session_ref"));
    }
    require_session_id("session_ref", &session.session_id)?;
    require_generation("session_ref.generation", session.generation)
}

fn require_channel_id(channel_id: u64) -> Result<(), ControlDecodeError> {
    if channel_id == 0 {
        return Err(ControlDecodeError::InvalidField("channel_id"));
    }
    Ok(())
}

fn require_session(
    channel_id: u64,
    user_id: u64,
    session_id: &str,
) -> Result<(), ControlDecodeError> {
    require_channel_id(channel_id)?;
    if user_id == 0 {
        return Err(ControlDecodeError::InvalidField("session"));
    }
    require_session_id("session", session_id)
}

fn require_session_id(field: &'static str, session_id: &str) -> Result<(), ControlDecodeError> {
    validate_session_id(session_id).map_err(|_| ControlDecodeError::InvalidField(field))
}

fn require_string(field: &'static str, value: &str) -> Result<(), ControlDecodeError> {
    if value.len() > CONTROL_STRING_BYTES_MAX {
        return Err(ControlDecodeError::TooManyItems {
            field,
            count: value.len(),
            max: CONTROL_STRING_BYTES_MAX,
        });
    }
    Ok(())
}

fn require_generation(field: &'static str, generation: u64) -> Result<(), ControlDecodeError> {
    if generation == 0 {
        return Err(ControlDecodeError::InvalidField(field));
    }
    Ok(())
}

fn require_count(field: &'static str, count: usize, max: usize) -> Result<(), ControlDecodeError> {
    if count > max {
        return Err(ControlDecodeError::TooManyItems { field, count, max });
    }
    Ok(())
}
