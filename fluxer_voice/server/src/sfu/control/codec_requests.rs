// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashSet;

use crate::sfu::forward::channel_owners::ChannelOwners;
use crate::sfu::session::{BACKUP_VIDEO_RTP_CODECS, MediaCodec, SessionKey, VideoCodecSelection};
use fluxer_voice_protocol::codec::contract::{
    CodecAdvertisement, CodecAdvertisementError, VoiceCodecMappings, validate_codec_advertisements,
};
use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;

use super::proto::{self, Codec, Outbound, Request, SessionCodecState};
use super::request_identity::{request_channel_key, request_session_key};
use super::request_routing::stale_session_error;

pub(super) async fn dispatch_codec_control_request(
    owners: &ChannelOwners,
    request: Request,
) -> Outbound {
    match request {
        request @ Request::SetCodecs { .. } => set_codecs(owners, request).await,
        Request::SetCodecStates { channel_id, states } => {
            set_codec_states(owners, channel_id, states).await
        }
        _ => unreachable!("codec dispatcher received another request kind"),
    }
}

async fn set_codecs(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetCodecs {
        channel_id,
        user_id,
        session_id,
        codecs,
        generation,
    } = request
    else {
        unreachable!("codec mapping dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Ok(parsed) = parse_codecs(&codecs) else {
        return Outbound::Error {
            code: "invalid_codecs".into(),
        };
    };
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return Outbound::Error {
            code: "missing_session".into(),
        };
    };
    let mut guard = graph.lock();
    if !guard.session_generation_matches(&channel, &key, generation) {
        return stale_session_error();
    }
    if guard.replace_codecs(&channel, &key, parsed) {
        return Outbound::Ok;
    }
    Outbound::Error {
        code: "missing_session".into(),
    }
}

pub(super) struct ParsedSessionCodecState {
    key: SessionKey,
    generation: u64,
    codecs: VoiceCodecMappings,
    selection: VideoCodecSelection,
}

pub(super) async fn set_codec_states(
    owners: &ChannelOwners,
    channel_id: u64,
    states: Vec<SessionCodecState>,
) -> Outbound {
    let Some(parsed) = parse_session_codec_states(states) else {
        return Outbound::Error {
            code: "invalid_codec_states".into(),
        };
    };
    let channel_key = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel_key) else {
        return stale_session_error();
    };
    let mut guard = graph.lock();
    let (live, stale): (Vec<_>, Vec<_>) = parsed.into_iter().partition(|state| {
        guard.session_generation_matches(&channel_key, &state.key, state.generation)
    });
    if !live.is_empty() {
        let states = live
            .into_iter()
            .map(|state| (state.key, state.codecs, state.selection))
            .collect();
        if !guard.apply_codec_states(&channel_key, states) {
            return Outbound::Error {
                code: "missing_session".into(),
            };
        }
    }
    if !stale.is_empty() {
        return stale_session_error();
    }
    Outbound::Ok
}

pub(super) fn parse_session_codec_states(
    states: Vec<SessionCodecState>,
) -> Option<Vec<ParsedSessionCodecState>> {
    if states.is_empty() {
        return None;
    }
    if states.len() > proto::CONTROL_CODEC_STATES_MAX {
        return None;
    }
    let mut keys = HashSet::with_capacity(states.len());
    let mut parsed = Vec::with_capacity(states.len());
    for state in states {
        let key = request_session_key(state.session.user_id, state.session.session_id);
        if !keys.insert(key.clone()) {
            return None;
        }
        let codecs = parse_codecs(&state.codecs).ok()?;
        let encodable = |name: &str| -> Option<VideoRtpCodec> {
            let codec = MediaCodec::from_name(name)?.video_rtp_codec()?;
            codecs
                .video(codec)
                .filter(|mapping| mapping.encode)
                .map(|_| codec)
        };
        let camera = if codecs.encodes_video() {
            Some(encodable(&state.negotiated_video_codec)?)
        } else {
            None
        };
        let screen = match (&state.negotiated_screen_codec, camera) {
            (Some(name), Some(_)) => Some(encodable(name)?),
            _ => None,
        };
        let backup = match &state.backup_video_codec {
            Some(name) => Some(encodable(name)?),
            None => None,
        };
        if backup.is_some() && backup == camera
            || backup.is_some_and(|codec| !BACKUP_VIDEO_RTP_CODECS.contains(&codec))
        {
            return None;
        }
        parsed.push(ParsedSessionCodecState {
            key,
            generation: state.session.generation,
            codecs,
            selection: VideoCodecSelection {
                camera,
                screen,
                backup,
            },
        });
    }
    Some(parsed)
}

pub(super) fn parse_codecs(
    codecs: &[Codec],
) -> Result<VoiceCodecMappings, CodecAdvertisementError> {
    validate_codec_advertisements(codecs.iter().map(|codec| CodecAdvertisement {
        name: &codec.name,
        media_type: codec.codec_type.media_type(),
        priority: codec.priority,
        payload_type: codec.payload_type,
        rtx_payload_type: codec_rtx_payload_type(codec),
        encode: Some(codec.encode),
        decode: Some(codec.decode),
    }))
}

fn codec_rtx_payload_type(codec: &Codec) -> Option<u32> {
    if codec.rtx_payload_type == 0 {
        return None;
    }
    Some(codec.rtx_payload_type)
}
