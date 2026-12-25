// SPDX-License-Identifier: AGPL-3.0-or-later

mod codes;
mod dave_backend;
mod events;
mod panics;
mod transmits;

use std::time::Duration;

use fluxer_voice_client_core::dave::{CipherUpdateSink, DaveEffects, DaveGroup, DaveJob};
use fluxer_voice_client_core::limits::{self, VideoFormat};
use fluxer_voice_client_core::migrate::{
    MoveSwitch, MoveSwitchMode, MoveSwitchTrack, ReadyMove, move_proof as core_move_proof,
};
use fluxer_voice_client_core::{
    AudioLimits, AudioSource, ClientConfig, ClientSession, ConnectToken, ConnectionId, CpuPressure,
    DaveInbound, EncodeLimits, EncoderSettings, IdentityHandle, LayerGrant, LayerLimit,
    LocalMember, MediaError, MediaLimits, MediaProtection, MediaSession, MediaSinkState,
    MediaSinkStateEntry, MediaSinkStateKind, Micros, MoveOffer, PathInfo, PathSlot, PeerConnection,
    PlayoutStream, RemoteVideoGrant, ResizeKeyframe, SessionDescription, SinkStateError, SinkWant,
    SourceLimit, SsrcAssignment, TransportFactory, VideoFrame, VoiceFrame, VoiceQosNegotiation,
    dsp, voice,
};
use js_sys::{Uint8Array, Uint32Array};
use wasm_bindgen::prelude::*;

pub use dave_backend::{JsDaveCipher, JsDaveMls};
pub use panics::{set_panic_reporter, take_failed_allocation_bytes, wasm_memory_bytes};

const IDENTITY: IdentityHandle = IdentityHandle(1);

const MEDIA_PROTECTION_DAVE: u8 = 0;
const MEDIA_PROTECTION_TRANSPORT: u8 = 1;

fn media_protection(code: u8) -> Option<MediaProtection> {
    match code {
        MEDIA_PROTECTION_DAVE => Some(MediaProtection::Dave),
        MEDIA_PROTECTION_TRANSPORT => Some(MediaProtection::Transport),
        _ => None,
    }
}

const fn media_protection_code(protection: MediaProtection) -> u8 {
    match protection {
        MediaProtection::Dave => MEDIA_PROTECTION_DAVE,
        MediaProtection::Transport => MEDIA_PROTECTION_TRANSPORT,
    }
}

fn micros(now_us: f64) -> Micros {
    Micros(now_us.max(0.0) as u64)
}

fn input_error(error: impl std::fmt::Display) -> JsError {
    JsError::new(&error.to_string())
}

fn outcome<E: std::fmt::Display>(result: Result<(), E>) -> Option<String> {
    result.err().map(|error| error.to_string())
}

fn peer(user_id: u64, connection_id: &str) -> Result<PeerConnection, JsError> {
    let session_id = ConnectionId::new(connection_id)
        .ok_or_else(|| JsError::new("invalid voice connection id"))?;
    Ok(PeerConnection {
        user_id,
        session_id,
    })
}

fn ssrc_assignments(flat: &[u32]) -> Result<Vec<SsrcAssignment>, JsError> {
    let (pairs, []) = flat.as_chunks::<2>() else {
        return Err(JsError::new("ssrc assignments come in pairs"));
    };
    pairs
        .iter()
        .map(|&[ssrc, code]| {
            let kind = codes::ssrc_kind(code).ok_or_else(|| JsError::new("invalid ssrc kind"))?;
            Ok(SsrcAssignment { ssrc, kind })
        })
        .collect()
}

fn layer_grants(flat: &[u32]) -> Result<Vec<LayerGrant>, JsError> {
    let (triples, []) = flat.as_chunks::<3>() else {
        return Err(JsError::new("layer grants come in triples"));
    };
    triples
        .iter()
        .map(|&[code, max_bitrate_bps, max_framerate]| {
            let (track, layer) = codes::video_layer(code)
                .ok_or_else(|| JsError::new("invalid layer grant track"))?;
            Ok(LayerGrant {
                track,
                layer,
                max_bitrate_bps,
                max_framerate,
            })
        })
        .collect()
}

fn media_sink_state(
    revision: f64,
    ssrcs: &[u32],
    paused: &[u8],
    rids: Vec<String>,
) -> Result<MediaSinkState, SinkStateError> {
    let revision_valid = revision.is_finite() && revision.fract() == 0.0 && revision >= 1.0;
    if !revision_valid || ssrcs.len() != paused.len() || ssrcs.len() != rids.len() {
        return Err(SinkStateError::Malformed);
    }
    let sinks = ssrcs
        .iter()
        .zip(paused)
        .zip(rids)
        .map(|((&ssrc, &paused), rid)| MediaSinkStateEntry {
            ssrc,
            state: if paused == 0 {
                MediaSinkStateKind::Forwarded
            } else {
                MediaSinkStateKind::Paused
            },
            rid: (!rid.is_empty()).then_some(rid),
        })
        .collect();
    Ok(MediaSinkState {
        revision: revision as u64,
        sinks,
    })
}

fn layer_limits(flat: &[u32]) -> Result<Vec<LayerLimit>, JsError> {
    let (rows, []) = flat.as_chunks::<6>() else {
        return Err(JsError::new("layer limits come in sixes"));
    };
    rows.iter()
        .map(
            |&[
                code,
                max_bitrate_bps,
                max_framerate,
                max_pixels,
                max_long_edge,
                active,
            ]| {
                let (track, layer) = codes::video_layer(code)
                    .ok_or_else(|| JsError::new("invalid layer limit track"))?;
                Ok(LayerLimit {
                    grant: LayerGrant {
                        track,
                        layer,
                        max_bitrate_bps,
                        max_framerate,
                    },
                    max_pixels: (max_pixels != 0).then_some(u64::from(max_pixels)),
                    max_long_edge: (max_long_edge != 0).then_some(max_long_edge),
                    active: active != 0,
                })
            },
        )
        .collect()
}

fn source_limits(flat: &[u8]) -> Result<Vec<SourceLimit>, JsError> {
    let (rows, []) = flat.as_chunks::<3>() else {
        return Err(JsError::new("source limits come in triples"));
    };
    rows.iter()
        .map(|&[screen, degradation, active]| {
            let degradation = codes::degradation(degradation)
                .ok_or_else(|| JsError::new("invalid degradation preference"))?;
            Ok(SourceLimit {
                track: codes::track_from_screen(screen != 0),
                degradation,
                active: active != 0,
            })
        })
        .collect()
}

#[wasm_bindgen]
pub fn fit_encode_size(
    screen: bool,
    capture_width: u32,
    capture_height: u32,
    max_pixels: f64,
    max_long_edge: u32,
) -> Uint32Array {
    let limits = EncodeLimits {
        max_pixels: max_pixels.max(1.0) as u64,
        max_long_edge: max_long_edge.max(1),
        max_framerate: 1,
        degradation: Default::default(),
        active: true,
    };
    let (width, height) = limits::fit_encode_size(
        codes::track_from_screen(screen),
        (capture_width, capture_height),
        &limits,
    );
    Uint32Array::from(&[width, height][..])
}

#[wasm_bindgen]
pub fn degraded_format(
    width: u32,
    height: u32,
    framerate: u32,
    bitrate_bps: u32,
    degradation: u8,
) -> Result<Uint32Array, JsError> {
    let preference = codes::degradation(degradation)
        .ok_or_else(|| JsError::new("invalid degradation preference"))?;
    let format = limits::degraded_format(
        VideoFormat {
            width,
            height,
            framerate,
        },
        bitrate_bps,
        preference,
    );
    Ok(Uint32Array::from(
        &[format.width, format.height, format.framerate][..],
    ))
}

#[wasm_bindgen]
pub fn move_proof(resume_credential: &[u8], move_id: &str) -> String {
    core_move_proof(resume_credential, move_id)
}

fn slot(index: u8) -> Result<PathSlot, JsError> {
    PathSlot::from_index(index).ok_or_else(|| JsError::new("invalid path slot"))
}

fn path_info(max_datagram_size: Option<u32>, kind: u8) -> Option<PathInfo> {
    Some(PathInfo {
        max_datagram_size: max_datagram_size.map(|size| size as usize),
        kind: codes::transport_kind(kind)?,
    })
}

fn switch_tracks(flat: &[u32]) -> Result<Vec<MoveSwitchTrack>, JsError> {
    let (rows, []) = flat.as_chunks::<3>() else {
        return Err(JsError::new("move tracks come in triples"));
    };
    rows.iter()
        .map(|&[ssrc, first_seq, keyframe]| {
            Ok(MoveSwitchTrack {
                ssrc,
                first_seq: u16::try_from(first_seq)
                    .map_err(|_| JsError::new("invalid move track sequence"))?,
                mode: if keyframe != 0 {
                    MoveSwitchMode::Keyframe
                } else {
                    MoveSwitchMode::Continuous
                },
            })
        })
        .collect()
}

#[wasm_bindgen]
pub fn early_client_setup(binding: &[u8], voice_token: &[u8]) -> Result<Uint8Array, JsError> {
    let frame =
        fluxer_voice_client_core::early_client_setup(binding, voice_token).map_err(input_error)?;
    Ok(Uint8Array::from(&frame[..]))
}

#[wasm_bindgen]
pub struct SessionConfig {
    config: ClientConfig,
}

#[wasm_bindgen]
impl SessionConfig {
    #[wasm_bindgen(constructor)]
    pub fn new(
        connect_token: &[u8],
        advertised_capabilities: u64,
        local_user_id: u64,
        connection_id: &str,
        local_ssrcs: &[u32],
        local_grants: &[u32],
        protection: u8,
    ) -> Result<SessionConfig, JsError> {
        let protection =
            media_protection(protection).ok_or_else(|| JsError::new("invalid media protection"))?;
        let local = LocalMember {
            user_id: local_user_id,
            session_id: ConnectionId::new(connection_id)
                .ok_or_else(|| JsError::new("invalid voice connection id"))?,
            identity: IDENTITY,
        };
        let config = ClientConfig::new(
            ConnectToken::from_slice(connect_token).map_err(input_error)?,
            advertised_capabilities,
            local,
            &ssrc_assignments(local_ssrcs)?,
            &layer_grants(local_grants)?,
        )
        .map_err(input_error)?
        .with_media_protection(protection);
        Ok(Self { config })
    }

    #[wasm_bindgen(getter)]
    pub fn identity(&self) -> u32 {
        self.config.local().identity.0
    }
}

#[wasm_bindgen]
pub struct Session {
    inner: ClientSession,
    transmits: [transmits::TransmitWriter; 2],
    datagrams_dropped_send_full: u64,
    peers: events::Peers,
}

#[wasm_bindgen]
impl Session {
    #[wasm_bindgen(constructor)]
    pub fn new(
        config: SessionConfig,
        dave: Option<JsDaveCipher>,
        receive_only: bool,
        publish_generation: u32,
        now_us: f64,
    ) -> Result<Session, JsError> {
        let config = config
            .config
            .with_receive_only(receive_only, u64::from(publish_generation));
        let now = micros(now_us);
        let inner = match (config.media_protection(), dave) {
            (MediaProtection::Dave, Some(cipher)) => ClientSession::with_remote_group(
                config,
                Box::new(dave_backend::WebDaveCipher::new(cipher)),
                now,
            ),
            (MediaProtection::Transport, None) => {
                ClientSession::new(config, Box::new(TransportFactory), now)
            }
            (MediaProtection::Dave, None) => {
                return Err(JsError::new("a dave protected session needs a dave cipher"));
            }
            (MediaProtection::Transport, Some(_)) => {
                return Err(JsError::new(
                    "a transport protected session takes no dave cipher",
                ));
            }
        };
        Ok(Self {
            inner,
            transmits: [
                transmits::TransmitWriter::new(),
                transmits::TransmitWriter::new(),
            ],
            datagrams_dropped_send_full: 0,
            peers: events::Peers::default(),
        })
    }

    pub fn media_protection(&self) -> u8 {
        media_protection_code(self.inner.media_protection())
    }

    pub fn receive_only(&self) -> bool {
        self.inner.receive_only()
    }

    pub fn set_receive_only(&mut self, receive_only: bool, generation: u32) -> Option<String> {
        outcome(
            self.inner
                .set_receive_only(receive_only, u64::from(generation)),
        )
    }

    pub fn on_connected(&mut self, max_datagram_size: Option<u32>, kind: u8, now_us: f64) {
        let Some(kind) = codes::transport_kind(kind) else {
            return;
        };
        let path = PathInfo {
            max_datagram_size: max_datagram_size.map(|size| size as usize),
            kind,
        };
        self.inner.on_connected(path, micros(now_us));
    }

    pub fn on_early_connected(&mut self, max_datagram_size: Option<u32>, kind: u8, now_us: f64) {
        let Some(kind) = codes::transport_kind(kind) else {
            return;
        };
        let path = PathInfo {
            max_datagram_size: max_datagram_size.map(|size| size as usize),
            kind,
        };
        self.inner.on_early_connected(path, micros(now_us));
    }

    pub fn on_early_transport_lost(&mut self, now_us: f64) -> bool {
        let lost = self.inner.on_early_transport_lost(micros(now_us));
        if lost {
            self.primary_transmits().clear();
        }
        lost
    }

    pub fn on_datagram(&mut self, bytes: &[u8], now_us: f64) {
        self.inner.on_datagram(bytes, micros(now_us));
    }

    pub fn on_control_bytes(&mut self, chunk: &[u8], now_us: f64) {
        self.inner.on_control_bytes(chunk, micros(now_us));
    }

    pub fn on_keyframe_stream(&mut self, id: u32, chunk: &[u8], fin: bool, now_us: f64) {
        self.inner
            .on_keyframe_stream(id, chunk, fin, micros(now_us));
    }

    pub fn on_transport_closed(&mut self, end: u8, now_us: f64) {
        let end = codes::transport_end(end)
            .unwrap_or(fluxer_voice_client_core::TransportEnd::TransportFailure);
        self.primary_transmits().clear();
        self.inner.on_transport_closed(end, micros(now_us));
    }

    pub fn poll_transmits(
        &mut self,
        max_payload_bytes: u32,
        max_records: u32,
    ) -> Result<Uint8Array, JsError> {
        let primary = self.inner.primary_slot();
        self.poll_slot(primary, max_payload_bytes, max_records)
    }

    pub fn report_send_failure(&mut self, error: u8) {
        if error == codes::SEND_ERROR_FULL {
            self.datagrams_dropped_send_full += 1;
        }
    }

    pub fn set_datagram_room(&mut self, room: u32) {
        self.inner.set_datagram_room(Some(room as usize));
    }

    pub fn poll_timeout(&self) -> f64 {
        self.inner
            .poll_timeout()
            .map_or(-1.0, |deadline| deadline.0 as f64)
    }

    pub fn on_timeout(&mut self, now_us: f64) {
        self.inner.on_timeout(micros(now_us));
    }

    pub fn poll_event(&mut self) -> JsValue {
        while let Some(event) = self.inner.poll_event() {
            let mut spent_frame = None;
            let value = events::session_event(
                event,
                self.datagrams_dropped_send_full,
                &mut spent_frame,
                &mut self.peers,
            );
            if let Some(frame) = spent_frame {
                self.inner.recycle_frame(frame);
            }
            if let Some(value) = value {
                return value;
            }
        }
        self.peers.keep_roster(&self.inner);
        JsValue::NULL
    }

    pub fn close(&mut self, now_us: f64) {
        for writer in &mut self.transmits {
            writer.clear();
        }
        self.peers.clear();
        self.inner.close(micros(now_us));
    }

    pub fn set_audio_level(&mut self, source: u8, level_dbov: u8) -> Option<String> {
        let Some(source) = codes::audio_source(source) else {
            return Some(codes::media_error(MediaError::UnassignedSource).to_owned());
        };
        self.inner
            .set_audio_level(source, level_dbov)
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn set_camera_backup(&mut self, rung: Option<u8>) -> Option<String> {
        self.inner
            .set_camera_backup(rung)
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn set_video_published(&mut self, screen: bool, published: bool) -> Option<String> {
        self.inner
            .set_video_published(codes::track_from_screen(screen), published)
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn push_audio_frame(&mut self, source: u8, opus: &[u8], now_us: f64) -> Option<String> {
        let Some(source) = codes::audio_source(source) else {
            return Some(codes::MEDIA_ERROR_INVALID_FRAME.to_owned());
        };
        self.inner
            .push_audio_frame(source, opus, micros(now_us))
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn push_voice_frame(
        &mut self,
        opus: &[u8],
        level_dbov: u8,
        gate: u8,
        now_us: f64,
    ) -> Option<String> {
        let Some(gate) = codes::voice_gate(gate) else {
            return Some(codes::MEDIA_ERROR_INVALID_FRAME.to_owned());
        };
        self.inner
            .push_voice_frame(
                VoiceFrame {
                    opus,
                    level_dbov,
                    gate,
                },
                micros(now_us),
            )
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn skip_audio(&mut self, source: u8, now_us: f64) -> Option<String> {
        let Some(source) = codes::audio_source(source) else {
            return Some(codes::media_error(MediaError::UnassignedSource).to_owned());
        };
        self.inner
            .skip_audio(source, micros(now_us))
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn resume_audio(&mut self, source: u8, now_us: f64) -> Option<String> {
        let Some(source) = codes::audio_source(source) else {
            return Some(codes::media_error(MediaError::UnassignedSource).to_owned());
        };
        self.inner
            .resume_audio(source, micros(now_us))
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn set_audio_dtx(&mut self, enabled: bool, now_us: f64) {
        self.inner.set_audio_dtx(enabled, micros(now_us));
    }

    pub fn push_video_frame(
        &mut self,
        track_layer: u32,
        codec: u8,
        frame_kind: u8,
        rtp_timestamp: u32,
        access_unit: &[u8],
        now_us: f64,
    ) -> Option<String> {
        let (Some((track, layer)), Some(codec), Some((keyframe, temporal))) = (
            codes::video_layer(track_layer),
            fluxer_voice_client_core::VideoRtpCodec::from_id(codec),
            codes::video_frame_kind(frame_kind),
        ) else {
            return Some(codes::MEDIA_ERROR_INVALID_FRAME.to_owned());
        };
        let frame = VideoFrame {
            track,
            layer,
            codec,
            access_unit,
            keyframe,
            rtp_timestamp,
            temporal,
        };
        self.inner
            .push_video_frame(frame, micros(now_us))
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn dave_effects(&mut self, effects: &[u8], now_us: f64) -> Result<(), JsError> {
        let effects =
            DaveEffects::decode(effects).map_err(|error| JsError::new(&error.to_string()))?;
        self.inner
            .on_dave_effects(effects, micros(now_us))
            .map_err(|_| JsError::new("DAVE effects arrived out of order"))
    }

    pub fn dave_host_lost(&mut self, now_us: f64) {
        self.inner.on_dave_host_lost(micros(now_us));
    }

    pub fn local_dave_user_id(&self) -> u64 {
        self.inner.local_dave_user_id()
    }

    pub fn dave_execute_transition(&mut self, transition_id: u16, now_us: f64) {
        self.inner.on_dave(
            DaveInbound::ExecuteTransition { transition_id },
            micros(now_us),
        );
    }

    pub fn dave_prepare_epoch(
        &mut self,
        transition_id: u16,
        epoch_id: u64,
        protocol_version: u16,
        now_us: f64,
    ) {
        self.inner.on_dave(
            DaveInbound::PrepareEpoch {
                transition_id,
                epoch_id,
                protocol_version,
            },
            micros(now_us),
        );
    }

    pub fn dave_external_sender_package(&mut self, bytes: &[u8], now_us: f64) {
        self.inner
            .on_dave(DaveInbound::ExternalSenderPackage(bytes), micros(now_us));
    }

    pub fn dave_proposals(&mut self, bytes: &[u8], now_us: f64) {
        self.inner
            .on_dave(DaveInbound::Proposals(bytes), micros(now_us));
    }

    pub fn dave_announce_commit(&mut self, transition_id: u16, commit: &[u8], now_us: f64) {
        self.inner.on_dave(
            DaveInbound::AnnounceCommit {
                transition_id,
                commit,
            },
            micros(now_us),
        );
    }

    pub fn dave_welcome(&mut self, transition_id: u16, welcome: &[u8], now_us: f64) {
        self.inner.on_dave(
            DaveInbound::Welcome {
                transition_id,
                welcome,
            },
            micros(now_us),
        );
    }

    pub fn on_session_description(
        &mut self,
        media_session_id: u64,
        dave_protocol_version: u16,
    ) -> Option<String> {
        outcome(self.inner.on_session_description(SessionDescription {
            media_session_id,
            dave_protocol_version,
        }))
    }

    pub fn on_early_session_description(
        &mut self,
        media_session_id: u64,
        dave_protocol_version: u16,
    ) -> Option<String> {
        outcome(self.inner.on_early_session_description(SessionDescription {
            media_session_id,
            dave_protocol_version,
        }))
    }

    pub fn sink_wants(
        &mut self,
        ssrcs: &[u32],
        qualities: &[u8],
        pixel_counts: &[f64],
    ) -> Option<String> {
        if ssrcs.len() != qualities.len() || ssrcs.len() != pixel_counts.len() {
            return Some("sink wants columns differ in length".to_owned());
        }
        let wants: Vec<SinkWant> = ssrcs
            .iter()
            .zip(qualities)
            .zip(pixel_counts)
            .map(|((&ssrc, &quality), &pixels)| SinkWant {
                ssrc,
                quality,
                pixel_count: (pixels >= 0.0).then_some(pixels as u64),
            })
            .collect();
        outcome(self.inner.sink_wants(&wants))
    }

    pub fn members_joined(
        &mut self,
        user_ids: &[u64],
        connection_ids: Vec<String>,
    ) -> Option<String> {
        if user_ids.len() != connection_ids.len() {
            return Some("member columns differ in length".to_owned());
        }
        let mut members = Vec::with_capacity(user_ids.len());
        for (&user_id, connection_id) in user_ids.iter().zip(&connection_ids) {
            match peer(user_id, connection_id) {
                Ok(member) => members.push(member),
                Err(_) => return Some("invalid peer connection".to_owned()),
            }
        }
        outcome(self.inner.members_joined(&members))
    }

    pub fn member_left(&mut self, user_id: u64, connection_id: &str) -> Option<String> {
        match peer(user_id, connection_id) {
            Ok(member) => {
                self.peers.forget(member);
                outcome(self.inner.member_left(member))
            }
            Err(_) => Some("invalid peer connection".to_owned()),
        }
    }

    pub fn peer_ssrcs(
        &mut self,
        user_id: u64,
        connection_id: &str,
        ssrcs: &[u32],
    ) -> Option<String> {
        let member = match peer(user_id, connection_id) {
            Ok(member) => member,
            Err(_) => return Some("invalid peer connection".to_owned()),
        };
        match ssrc_assignments(ssrcs) {
            Ok(assignments) => outcome(self.inner.peer_ssrcs(member, &assignments)),
            Err(_) => Some("invalid peer ssrcs".to_owned()),
        }
    }

    pub fn decoder_needs_keyframe(
        &mut self,
        user_id: u64,
        connection_id: &str,
        screen: bool,
        now_us: f64,
    ) -> Option<String> {
        let member = match peer(user_id, connection_id) {
            Ok(member) => member,
            Err(_) => return Some("invalid peer connection".to_owned()),
        };
        self.inner
            .decoder_needs_keyframe(member, codes::track_from_screen(screen), micros(now_us));
        None
    }

    pub fn report_playout_delay(
        &mut self,
        user_id: u64,
        connection_id: &str,
        screen: bool,
        video: bool,
        delay_us: f64,
    ) -> Option<String> {
        let member = match peer(user_id, connection_id) {
            Ok(member) => member,
            Err(_) => return Some("invalid peer connection".to_owned()),
        };
        let track = codes::track_from_screen(screen);
        let stream = if video {
            PlayoutStream::Video(track)
        } else if screen {
            PlayoutStream::Audio(AudioSource::ScreenAudio)
        } else {
            PlayoutStream::Audio(AudioSource::Microphone)
        };
        self.inner
            .report_playout_delay(member, stream, Duration::from_micros(micros(delay_us).0));
        None
    }

    pub fn report_audio_playout_target(
        &mut self,
        user_id: u64,
        connection_id: &str,
        screen: bool,
        target_us: f64,
        now_us: f64,
    ) -> Option<String> {
        let member = match peer(user_id, connection_id) {
            Ok(member) => member,
            Err(_) => return Some("invalid peer connection".to_owned()),
        };
        let source = if screen {
            AudioSource::ScreenAudio
        } else {
            AudioSource::Microphone
        };
        self.inner.report_audio_playout_target(
            member,
            source,
            Duration::from_micros(micros(target_us).0),
            micros(now_us),
        );
        None
    }

    pub fn replace_grants(
        &mut self,
        revision: u64,
        layers: &[u32],
        sources: &[u8],
        microphone_max_bps: Option<u32>,
        screen_audio_max_bps: Option<u32>,
    ) -> Option<String> {
        let layers = match layer_limits(layers) {
            Ok(layers) => layers,
            Err(_) => return Some("invalidLimits".to_owned()),
        };
        let sources = match source_limits(sources) {
            Ok(sources) => sources,
            Err(_) => return Some("invalidLimits".to_owned()),
        };
        let limits = MediaLimits {
            layers: &layers,
            sources: &sources,
            audio: AudioLimits {
                microphone_max_bps,
                screen_audio_max_bps,
            },
        };
        self.inner
            .replace_grants(revision, &limits)
            .err()
            .map(|error| codes::limits_error(error).to_owned())
    }

    pub fn set_audio_ceiling(&mut self, source: u8, bps: u32) -> Option<String> {
        let Some(source) = codes::audio_source(source) else {
            return Some(codes::media_error(MediaError::UnassignedSource).to_owned());
        };
        self.inner
            .set_audio_ceiling(source, bps)
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn encode_limits(&self, screen: bool) -> JsValue {
        events::encode_limits(&self.inner.encode_limits(codes::track_from_screen(screen)))
    }

    pub fn encoder_configured(
        &mut self,
        track_layer: u32,
        width: u32,
        height: u32,
        framerate: u32,
        bitrate_bps: u32,
    ) -> Option<String> {
        let Some((track, layer)) = codes::video_layer(track_layer) else {
            return Some(codes::media_error(MediaError::UnassignedSource).to_owned());
        };
        let settings = EncoderSettings {
            width,
            height,
            framerate,
            bitrate_bps,
        };
        self.inner
            .encoder_configured(track, layer, Some(settings), ResizeKeyframe::Request)
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn encoder_stopped(&mut self, track_layer: u32) -> Option<String> {
        let Some((track, layer)) = codes::video_layer(track_layer) else {
            return Some(codes::media_error(MediaError::UnassignedSource).to_owned());
        };
        self.inner
            .encoder_configured(track, layer, None, ResizeKeyframe::Request)
            .err()
            .map(|error| codes::media_error(error).to_owned())
    }

    pub fn set_remote_video_grant(
        &mut self,
        user_id: u64,
        connection_id: &str,
        screen: bool,
        max_width: Option<u32>,
        max_height: Option<u32>,
        max_framerate: Option<u32>,
    ) -> Option<String> {
        let member = match peer(user_id, connection_id) {
            Ok(member) => member,
            Err(_) => return Some("invalid peer connection".to_owned()),
        };
        let grant = max_width
            .zip(max_height)
            .map(|(max_width, max_height)| RemoteVideoGrant {
                max_width,
                max_height,
                max_framerate: max_framerate.unwrap_or(0),
            });
        outcome(
            self.inner
                .set_remote_video_grant(member, codes::track_from_screen(screen), grant),
        )
    }

    pub fn video_decoded(
        &mut self,
        user_id: u64,
        connection_id: &str,
        width: u32,
        height: u32,
        frame: u32,
        now_us: f64,
    ) -> bool {
        let Ok(member) = peer(user_id, connection_id) else {
            return true;
        };
        let (track, timing) = codes::decoded_frame(frame);
        self.inner
            .video_decoded(member, track, width, height, timing, micros(now_us))
    }

    pub fn video_frames_dropped(
        &mut self,
        user_id: u64,
        connection_id: &str,
        screen: bool,
        frames: u32,
    ) -> Option<String> {
        let member = match peer(user_id, connection_id) {
            Ok(member) => member,
            Err(_) => return Some("invalid peer connection".to_owned()),
        };
        self.inner
            .video_frames_dropped(member, codes::track_from_screen(screen), frames);
        None
    }

    pub fn request_receive_reports(&mut self, ssrcs: &[u32], interval_ms: u32) -> Option<String> {
        self.inner
            .request_receive_reports(ssrcs, Duration::from_millis(u64::from(interval_ms)))
            .err()
            .map(|error| codes::limits_error(error).to_owned())
    }

    pub fn set_qos_version(&mut self, version: u16, now_us: f64) {
        let negotiation = if version == 0 {
            VoiceQosNegotiation::Legacy
        } else {
            VoiceQosNegotiation::Negotiated { version }
        };
        self.inner.set_qos_negotiation(negotiation, micros(now_us));
    }

    pub fn set_cpu_pressure(&mut self, pressure: &str, now_us: f64) -> Option<String> {
        let Some(pressure) = CpuPressure::from_wire_value(pressure) else {
            return Some("invalidPressure".to_owned());
        };
        self.inner.set_cpu_pressure(pressure, micros(now_us));
        None
    }

    pub fn set_downlink_estimate(&mut self, bps: Option<f64>, now_us: f64) {
        let bps = bps
            .filter(|bps| bps.is_finite() && *bps >= 0.0)
            .map(|bps| bps as u64);
        self.inner.set_downlink_estimate(bps, micros(now_us));
    }

    pub fn on_media_sink_state(
        &mut self,
        revision: f64,
        ssrcs: &[u32],
        paused: &[u8],
        rids: Vec<String>,
    ) -> Option<String> {
        let state = match media_sink_state(revision, ssrcs, paused, rids) {
            Ok(state) => state,
            Err(error) => return Some(codes::sink_state_error(error).to_owned()),
        };
        self.inner
            .on_media_sink_state(state)
            .err()
            .map(|error| codes::sink_state_error(error).to_owned())
    }

    pub fn primary_slot(&self) -> u8 {
        self.inner.primary_slot().index()
    }

    pub fn begin_move(
        &mut self,
        move_id: &str,
        deadline_ms: u32,
        now_us: f64,
    ) -> Result<u8, JsError> {
        let offer = MoveOffer::new(move_id, Duration::from_millis(u64::from(deadline_ms)))
            .map_err(input_error)?;
        let slot = self
            .inner
            .begin_move(offer, micros(now_us))
            .map_err(input_error)?;
        self.transmits[usize::from(slot.index())].clear();
        Ok(slot.index())
    }

    pub fn bind_move(
        &mut self,
        move_id: &str,
        bound: bool,
        leaf_index: u32,
        epoch: u64,
        transition_id: u16,
        now_us: f64,
    ) -> Option<String> {
        let ready = ReadyMove {
            bound,
            leaf_index,
            epoch,
            transition_id,
        };
        outcome(self.inner.bind_move(move_id, ready, micros(now_us)))
    }

    pub fn switch_move_signalling(
        &mut self,
        move_id: &str,
        last_seq: u16,
        now_us: f64,
    ) -> Option<String> {
        let switch = MoveSwitch::Signalling {
            move_id: move_id.to_owned(),
            last_seq,
        };
        outcome(self.inner.switch_move(&switch, micros(now_us)))
    }

    pub fn switch_move_tracks(
        &mut self,
        move_id: &str,
        tracks: &[u32],
        now_us: f64,
    ) -> Option<String> {
        let tracks = match switch_tracks(tracks) {
            Ok(tracks) => tracks,
            Err(_) => return Some("invalid move tracks".to_owned()),
        };
        let switch = MoveSwitch::Tracks {
            move_id: move_id.to_owned(),
            tracks,
        };
        outcome(self.inner.switch_move(&switch, micros(now_us)))
    }

    pub fn cancel_move(&mut self, move_id: &str, now_us: f64) -> Option<String> {
        outcome(self.inner.cancel_move(move_id, micros(now_us)))
    }

    pub fn set_standby(&mut self, held: bool) {
        self.inner.set_standby(held);
    }

    pub fn set_video_paused(&mut self, ssrc: u32, paused: bool) {
        self.inner.set_video_paused(ssrc, paused);
    }

    pub fn on_path_connected(
        &mut self,
        slot_index: u8,
        max_datagram_size: Option<u32>,
        kind: u8,
        now_us: f64,
    ) -> Result<(), JsError> {
        let slot = slot(slot_index)?;
        let path = path_info(max_datagram_size, kind)
            .ok_or_else(|| JsError::new("invalid transport kind"))?;
        self.inner.on_path_connected(slot, path, micros(now_us));
        Ok(())
    }

    pub fn on_path_datagram(
        &mut self,
        slot_index: u8,
        bytes: &[u8],
        now_us: f64,
    ) -> Result<(), JsError> {
        self.inner
            .on_path_datagram(slot(slot_index)?, bytes, micros(now_us));
        Ok(())
    }

    pub fn on_path_control_bytes(
        &mut self,
        slot_index: u8,
        chunk: &[u8],
        now_us: f64,
    ) -> Result<(), JsError> {
        self.inner
            .on_path_control_bytes(slot(slot_index)?, chunk, micros(now_us));
        Ok(())
    }

    pub fn on_path_keyframe_stream(
        &mut self,
        slot_index: u8,
        id: u32,
        chunk: &[u8],
        fin: bool,
        now_us: f64,
    ) -> Result<(), JsError> {
        self.inner
            .on_path_keyframe_stream(slot(slot_index)?, id, chunk, fin, micros(now_us));
        Ok(())
    }

    pub fn on_path_closed(&mut self, slot_index: u8, end: u8, now_us: f64) -> Result<(), JsError> {
        let slot = slot(slot_index)?;
        let end = codes::transport_end(end)
            .unwrap_or(fluxer_voice_client_core::TransportEnd::TransportFailure);
        self.transmits[usize::from(slot.index())].clear();
        self.inner.on_path_closed(slot, end, micros(now_us));
        Ok(())
    }

    pub fn poll_path_transmits(
        &mut self,
        slot_index: u8,
        max_payload_bytes: u32,
        max_records: u32,
    ) -> Result<Uint8Array, JsError> {
        self.poll_slot(slot(slot_index)?, max_payload_bytes, max_records)
    }

    pub fn report_path_send_failure(&mut self, slot_index: u8, error: u8) -> Result<(), JsError> {
        slot(slot_index)?;
        self.report_send_failure(error);
        Ok(())
    }

    pub fn set_path_datagram_room(&mut self, slot_index: u8, room: u32) -> Result<(), JsError> {
        self.inner
            .set_path_datagram_room(slot(slot_index)?, Some(room as usize));
        Ok(())
    }

    pub fn set_path_write_backlog(
        &mut self,
        slot_index: u8,
        oldest_us: f64,
    ) -> Result<(), JsError> {
        let oldest = Duration::from_micros(oldest_us.max(0.0) as u64);
        self.inner.set_path_write_backlog(slot(slot_index)?, oldest);
        Ok(())
    }

    pub fn set_path_rtt(&mut self, slot_index: u8, rtt_us: f64) -> Result<(), JsError> {
        let rtt = Duration::from_micros(rtt_us.max(0.0) as u64);
        self.inner.set_path_rtt(slot(slot_index)?, rtt);
        Ok(())
    }
}

impl Session {
    fn primary_transmits(&mut self) -> &mut transmits::TransmitWriter {
        &mut self.transmits[usize::from(self.inner.primary_slot().index())]
    }

    fn poll_slot(
        &mut self,
        slot: PathSlot,
        max_payload_bytes: u32,
        max_records: u32,
    ) -> Result<Uint8Array, JsError> {
        self.transmits[usize::from(slot.index())]
            .poll(
                &mut self.inner,
                slot,
                max_payload_bytes as usize,
                max_records as usize,
            )
            .map(Uint8Array::from)
            .map_err(JsError::new)
    }
}

#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
pub struct DeepFilterModel {
    inner: dsp::DeepFilterModel,
}

#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
impl DeepFilterModel {
    #[wasm_bindgen(constructor)]
    pub fn new(archive: &[u8]) -> Result<DeepFilterModel, JsError> {
        dsp::DeepFilterModel::from_archive(archive)
            .map(|inner| Self { inner })
            .map_err(input_error)
    }
}

#[cfg(all(target_arch = "wasm32", not(target_feature = "atomics")))]
struct DeepFilterStage(dsp::DeepFilterProcessor);

#[cfg(all(target_arch = "wasm32", not(target_feature = "atomics")))]
unsafe impl Send for DeepFilterStage {}

#[cfg(all(target_arch = "wasm32", not(target_feature = "atomics")))]
impl dsp::NoiseStage for DeepFilterStage {
    fn process(
        &mut self,
        frame: &mut [f32; dsp::FRAME_SAMPLES],
    ) -> Result<(), dsp::NoiseStageError> {
        self.0.denoise(frame).map_err(|error| match error {
            dsp::DeepFilterError::NonFiniteOutput => dsp::NoiseStageError::NonFiniteOutput,
            _ => dsp::NoiseStageError::Failed,
        })
    }

    fn reset(&mut self) {
        self.0.clear();
    }
}

#[wasm_bindgen]
pub struct CaptureChain {
    inner: dsp::CaptureChain,
}

#[wasm_bindgen]
impl CaptureChain {
    #[wasm_bindgen(constructor)]
    pub fn new(
        channels: u16,
        aec_enabled: bool,
        high_pass_enabled: bool,
        agc_enabled: bool,
        vad_on: f32,
        vad_off: f32,
    ) -> Result<CaptureChain, JsError> {
        let inner = dsp::CaptureChain::new(dsp::CaptureConfig {
            channels,
            apm: dsp::ApmConfig {
                aec_enabled,
                high_pass_enabled,
                agc_enabled,
            },
            vad: dsp::VadThresholds {
                on: vad_on,
                off: vad_off,
            },
        })
        .map_err(input_error)?;
        Ok(Self { inner })
    }

    #[cfg(all(target_arch = "wasm32", not(target_feature = "atomics")))]
    pub fn install_deep_filter(&mut self, model: &DeepFilterModel) -> Result<(), JsError> {
        let stage = DeepFilterStage(dsp::DeepFilterProcessor::new(&model.inner));
        match self.inner.set_noise_stage(Box::new(stage)) {
            Ok(()) | Err(dsp::DspError::NsUnavailableForStereo) => Ok(()),
            Err(error) => Err(input_error(error)),
        }
    }

    pub fn suspend_deep_filter(&mut self) {
        self.inner.suspend_deep_filter();
    }

    pub fn report_deep_filter_cost(&mut self, frames: u32, elapsed_us: f64) {
        let elapsed_us = if elapsed_us.is_finite() {
            elapsed_us.max(0.0) as u64
        } else {
            0
        };
        self.inner.report_deep_filter_cost(frames, elapsed_us);
    }

    pub fn process(
        &mut self,
        pcm: &[f32],
        rate: u32,
        channels: u16,
        stamp: f64,
    ) -> Result<JsValue, JsError> {
        let frame = self
            .inner
            .process(pcm, rate, channels, stamp.max(0.0) as u64)
            .map_err(input_error)?;
        Ok(frame.map_or(JsValue::NULL, |frame| events::capture_frame(&frame)))
    }

    pub fn next_frame(&mut self) -> JsValue {
        self.inner
            .next_frame()
            .map_or(JsValue::NULL, |frame| events::capture_frame(&frame))
    }

    pub fn prepare_reference(
        &mut self,
        source: u8,
        rate: u32,
        channels: u16,
    ) -> Result<(), JsError> {
        let source = codes::reference_source(source)
            .ok_or_else(|| JsError::new("invalid reference source"))?;
        self.inner
            .prepare_reference(source, rate, channels)
            .map_err(input_error)
    }

    pub fn push_reference(
        &mut self,
        source: u8,
        pcm: &[f32],
        rate: u32,
        channels: u16,
        stamp: f64,
    ) -> Result<(), JsError> {
        let source = codes::reference_source(source)
            .ok_or_else(|| JsError::new("invalid reference source"))?;
        self.inner
            .push_reference(source, pcm, rate, channels, stamp.max(0.0) as u64)
            .map_err(input_error)
    }

    pub fn set_apm_config(
        &mut self,
        aec_enabled: bool,
        high_pass_enabled: bool,
        agc_enabled: bool,
    ) {
        self.inner.set_apm_config(dsp::ApmConfig {
            aec_enabled,
            high_pass_enabled,
            agc_enabled,
        });
    }

    pub fn set_vad_thresholds(&mut self, vad_on: f32, vad_off: f32) -> Result<(), JsError> {
        self.inner
            .set_vad_thresholds(dsp::VadThresholds {
                on: vad_on,
                off: vad_off,
            })
            .map_err(input_error)
    }

    pub fn set_noise_mode(&mut self, mode: u8) -> Result<(), JsError> {
        let mode = codes::ns_mode(mode).ok_or_else(|| JsError::new("invalid noise mode"))?;
        match self.inner.set_noise_mode(mode) {
            Ok(()) | Err(dsp::DspError::DeepFilterStageMissing) => Ok(()),
            Err(error) => Err(input_error(error)),
        }
    }

    pub fn stats(&self) -> JsValue {
        events::capture_stats(&self.inner.stats())
    }
}

#[wasm_bindgen]
pub struct MicrophoneEncoder {
    gate: voice::MicGate,
    encoder: voice::VoiceEncoder,
    channels: u16,
    level_sum_squares: f64,
    level_samples: usize,
    packet_gate: Option<voice::VoiceGate>,
    level_dbov: u8,
}

#[wasm_bindgen]
impl MicrophoneEncoder {
    #[wasm_bindgen(constructor)]
    pub fn new(channels: u16, bitrate_bps: u32, music: bool) -> Result<MicrophoneEncoder, JsError> {
        let encoder = voice::VoiceEncoder::new(voice::VoiceEncoderConfig {
            channels,
            bitrate_bps,
            music,
        })
        .map_err(input_error)?;
        let mode = if music {
            voice::GateMode::Open
        } else {
            voice::GateMode::VoiceActivity
        };
        Ok(Self {
            gate: voice::MicGate::new(mode),
            encoder,
            channels,
            level_sum_squares: 0.0,
            level_samples: 0,
            packet_gate: None,
            level_dbov: fluxer_voice_client_core::send::AUDIO_LEVEL_SILENCE_DBOV,
        })
    }

    pub fn set_push_to_talk(&mut self, push_to_talk: bool) {
        if self.gate.mode() == voice::GateMode::Open {
            return;
        }
        self.gate.set_mode(if push_to_talk {
            voice::GateMode::PushToTalk
        } else {
            voice::GateMode::VoiceActivity
        });
    }

    pub fn set_dtx(&mut self, dtx: bool) {
        self.gate
            .set_dtx(dtx && self.gate.mode() != voice::GateMode::Open);
    }

    pub fn set_bitrate(&mut self, bps: u32) -> Result<(), JsError> {
        self.encoder.set_bitrate(bps).map_err(input_error)
    }

    pub fn apply(
        &mut self,
        complexity: u8,
        packet_loss_perc: u8,
        dtx: bool,
    ) -> Result<(), JsError> {
        let dtx = dtx && self.gate.mode() != voice::GateMode::Open;
        self.encoder
            .apply(voice::OpusSettings {
                complexity: complexity.min(10),
                packet_loss_perc: packet_loss_perc
                    .clamp(voice::PACKET_LOSS_PERC_MIN, voice::PACKET_LOSS_PERC_MAX),
                dtx,
            })
            .map_err(input_error)
    }

    pub fn reset(&mut self) -> Result<(), JsError> {
        self.gate.reset();
        self.level_sum_squares = 0.0;
        self.level_samples = 0;
        self.packet_gate = None;
        self.encoder.reset().map_err(input_error)
    }

    pub fn encode(&mut self, pcm: &mut [f32], speaking: bool) -> Result<Option<Vec<u8>>, JsError> {
        let gate = self.gate.process(pcm, self.channels, speaking);
        for sample in pcm.iter() {
            let sample = if sample.is_finite() {
                f64::from(sample.clamp(-1.0, 1.0))
            } else {
                0.0
            };
            self.level_sum_squares += sample * sample;
        }
        self.level_samples += pcm.len();
        let packet = self
            .encoder
            .push_10ms(pcm)
            .map_err(input_error)?
            .map(<[u8]>::to_vec);
        let Some(gate) = gate else {
            return Ok(None);
        };
        self.level_dbov = voice::audio_level_dbov(self.level_sum_squares, self.level_samples);
        self.level_sum_squares = 0.0;
        self.level_samples = 0;
        self.packet_gate = Some(gate);
        Ok(packet)
    }

    pub fn gate(&self) -> Option<u8> {
        self.packet_gate.map(codes::voice_gate_code)
    }

    pub fn level_dbov(&self) -> u8 {
        self.level_dbov
    }
}

#[wasm_bindgen]
pub struct DaveGroupHost {
    inner: fluxer_voice_client_core::dave::DaveGroupHost,
}

#[wasm_bindgen]
impl DaveGroupHost {
    #[wasm_bindgen(constructor)]
    pub fn new(self_user_id: u64, identity: u32, mls: JsDaveMls) -> Result<DaveGroupHost, JsError> {
        if self_user_id == 0 {
            return Err(JsError::new("a DAVE group needs its DAVE user id"));
        }
        let updates = CipherUpdateSink::default();
        let backend = dave_backend::WebDaveMls::new(mls, updates.clone());
        let group = DaveGroup::new(self_user_id, IdentityHandle(identity), Box::new(backend));
        Ok(Self {
            inner: fluxer_voice_client_core::dave::DaveGroupHost::new(group, updates),
        })
    }

    pub fn run(&mut self, job: &[u8]) -> Result<Vec<u8>, JsError> {
        let job = DaveJob::decode(job).map_err(|error| JsError::new(&error.to_string()))?;
        if job.seq != self.inner.next_seq() {
            return Err(JsError::new("DAVE job arrived out of order"));
        }
        Ok(self.inner.run(&job).encode())
    }
}
