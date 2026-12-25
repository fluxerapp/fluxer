// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::dsp::{AecMetrics, CaptureStats, Frame10ms};
use fluxer_voice_client_core::{
    ClientSession, DaveOutbound, DaveStats, EncodeLimits, LimitsAck, MediaReceiveBudget,
    MediaTrack, MoveEvent, PeerConnection, ReceiveReport, RecvStreamStats, RemoteVideoSink,
    RemoteVideoSinkState, SessionEvent, SessionStats, SsrcKind, UplinkStats,
};
use std::collections::HashMap;
use std::time::Duration;

use js_sys::{Array, Float32Array, Object, Reflect, Uint8Array, Uint32Array};
use wasm_bindgen::{JsValue, intern};

use crate::codes;

fn object(entries: &[(&'static str, JsValue)]) -> JsValue {
    let value = Object::new();
    for (key, entry) in entries {
        set(&value, key, entry);
    }
    value.into()
}

fn duration_ms(duration: Duration) -> f64 {
    duration.as_secs_f64() * 1_000.0
}

fn text(value: &'static str) -> JsValue {
    JsValue::from_str(intern(value))
}

fn number(value: impl Into<f64>) -> JsValue {
    JsValue::from_f64(value.into())
}

fn count(value: u64) -> JsValue {
    JsValue::from_f64(value as f64)
}

fn bytes(value: &[u8]) -> JsValue {
    Uint8Array::from(value).into()
}

fn optional(value: Option<impl Into<f64>>) -> JsValue {
    value.map_or(JsValue::NULL, number)
}

pub(crate) struct Peers<V = JsValue>(HashMap<PeerConnection, V>);

impl<V> Default for Peers<V> {
    fn default() -> Self {
        Self(HashMap::new())
    }
}

impl Peers {
    fn get(&mut self, peer: PeerConnection) -> JsValue {
        self.get_with(peer, |peer| {
            let value = Object::new();
            set(&value, "userId", &JsValue::from(peer.user_id));
            set(
                &value,
                "connectionId",
                &JsValue::from_str(peer.session_id.as_str()),
            );
            Object::freeze(&value).into()
        })
    }
}

impl<V: Clone> Peers<V> {
    fn get_with(&mut self, peer: PeerConnection, make: impl FnOnce(PeerConnection) -> V) -> V {
        self.0.entry(peer).or_insert_with(|| make(peer)).clone()
    }

    pub(crate) fn forget(&mut self, peer: PeerConnection) {
        self.0.remove(&peer);
    }

    pub(crate) fn clear(&mut self) {
        self.0.clear();
    }

    pub(crate) fn keep_roster(&mut self, session: &ClientSession) {
        if self.0.len() > session.roster_len() {
            self.0.retain(|peer, _| session.knows_member(*peer));
        }
    }
}

fn media_track(track: MediaTrack) -> JsValue {
    match track {
        MediaTrack::Audio(source) => object(&[
            ("kind", text("audio")),
            ("source", text(codes::audio_source_name(source))),
        ]),
        MediaTrack::Video { track, layer } => object(&[
            ("kind", text("video")),
            ("track", text(codes::video_track_name(track))),
            ("layer", number(layer)),
        ]),
    }
}

fn dave_outbound(message: DaveOutbound) -> Option<JsValue> {
    Some(match message {
        DaveOutbound::KeyPackage(key_package) => {
            object(&[("kind", text("keyPackage")), ("bytes", bytes(&key_package))])
        }
        DaveOutbound::CommitWelcome(commit_welcome) => object(&[
            ("kind", text("commitWelcome")),
            ("bytes", bytes(&commit_welcome)),
        ]),
        DaveOutbound::TransitionReady { transition_id } => object(&[
            ("kind", text("transitionReady")),
            ("transitionId", number(transition_id)),
        ]),
        DaveOutbound::InvalidCommitWelcome { transition_id } => object(&[
            ("kind", text("invalidCommitWelcome")),
            ("transitionId", number(transition_id)),
        ]),
        _ => return None,
    })
}

fn numbers(entries: &[(&'static str, f64)]) -> Object {
    let value = Object::new();
    for (key, entry) in entries {
        set(&value, key, &JsValue::from_f64(*entry));
    }
    value
}

fn set(target: &Object, key: &'static str, value: &JsValue) {
    let _set = Reflect::set(target, &JsValue::from_str(intern(key)), value);
}

fn session_stats(stats: &SessionStats, datagrams_dropped_send_full: u64) -> JsValue {
    let value = numbers(&[
        ("datagramsReceived", stats.datagrams_received as f64),
        (
            "datagramsDroppedMalformed",
            stats.datagrams_dropped_malformed as f64,
        ),
        (
            "datagramsDroppedEarly",
            stats.datagrams_dropped_early as f64,
        ),
        (
            "datagramsDroppedSendFull",
            stats
                .datagrams_dropped_send_full
                .saturating_add(datagrams_dropped_send_full) as f64,
        ),
        (
            "keyframeStreamsReceived",
            stats.keyframe_streams_received as f64,
        ),
        (
            "keyframeStreamsDropped",
            stats.keyframe_streams_dropped as f64,
        ),
        (
            "keyframeRequestsReceived",
            stats.keyframe_requests_received as f64,
        ),
        ("eventsDropped", stats.events_dropped as f64),
        ("audioPacketsSent", stats.audio_packets_sent as f64),
        ("videoPacketsSent", stats.video_packets_sent as f64),
        (
            "keyframeStreamsQueued",
            stats.keyframe_streams_queued as f64,
        ),
        ("videoFramesDropped", stats.video_frames_dropped as f64),
        (
            "datagramsDroppedPaced",
            stats.datagrams_dropped_paced as f64,
        ),
        ("retransmitsSent", stats.retransmits_sent as f64),
        (
            "retransmitsRefusedBudget",
            stats.retransmits_refused_budget as f64,
        ),
    ]);
    set(&value, "dave", &dave_stats(&stats.dave).into());
    let path_rtt = if stats.path_rtt_micros == 0 {
        JsValue::NULL
    } else {
        JsValue::from_f64(stats.path_rtt_micros as f64 / 1_000.0)
    };
    set(&value, "pathRttMs", &path_rtt);
    set(&value, "uplink", &uplink_stats(&stats.uplink).into());
    value.into()
}

fn uplink_stats(uplink: &UplinkStats) -> Object {
    numbers(&[
        ("reportsReceived", uplink.reports_received as f64),
        ("audioPacketsExpected", uplink.audio_packets_expected as f64),
        ("audioPacketsLost", uplink.audio_packets_lost as f64),
        ("videoPacketsExpected", uplink.video_packets_expected as f64),
        ("videoPacketsLost", uplink.video_packets_lost as f64),
        ("audioJitterMs", uplink.audio_jitter_micros as f64 / 1_000.0),
        ("videoJitterMs", uplink.video_jitter_micros as f64 / 1_000.0),
    ])
}

fn dave_stats(dave: &DaveStats) -> Object {
    numbers(&[
        ("epoch", dave.epoch as f64),
        ("protocolVersion", f64::from(dave.protocol_version)),
        ("transitions", dave.transitions as f64),
        ("groupResets", dave.group_resets as f64),
        ("groupFailures", dave.group_failures as f64),
        ("messagesRejected", dave.messages_rejected as f64),
        ("encryptFailures", dave.encrypt_failures as f64),
        (
            "decryptFailuresUnkeyed",
            dave.decrypt_failures_unkeyed as f64,
        ),
        (
            "decryptFailuresUnmapped",
            dave.decrypt_failures_unmapped as f64,
        ),
        (
            "decryptFailuresUndecryptable",
            dave.decrypt_failures_undecryptable as f64,
        ),
    ])
}

fn stream_stats(streams: &[RecvStreamStats], peers: &mut Peers) -> JsValue {
    let array = Array::new();
    for stream in streams {
        let (source, layer) = match stream.kind {
            SsrcKind::Audio(source) => (codes::audio_source_name(source), JsValue::NULL),
            SsrcKind::Video { track, layer } | SsrcKind::Rtx { track, layer } => {
                (codes::video_track_name(track), number(layer))
            }
        };
        let entry = numbers(&[
            ("ssrc", f64::from(stream.ssrc)),
            ("packetsReceived", stream.packets_received as f64),
            ("packetsLost", f64::from(stream.packets_lost)),
            ("jitterMs", stream.jitter_micros as f64 / 1_000.0),
            ("framesReceived", stream.frames_received as f64),
            ("framesConcealed", stream.frames_concealed as f64),
            ("framesDropped", stream.frames_dropped as f64),
            ("decryptFailures", stream.decrypt_failures as f64),
        ]);
        set(&entry, "avOffsetMs", &optional(stream.av_offset_ms));
        set(
            &entry,
            "transitMs",
            &optional(stream.transit_micros.map(|micros| micros as f64 / 1_000.0)),
        );
        set(&entry, "peer", &peers.get(stream.peer));
        set(&entry, "source", &text(source));
        set(&entry, "layer", &layer);
        array.push(&entry);
    }
    array.into()
}

pub(crate) fn encode_limits(limits: &EncodeLimits) -> JsValue {
    object(&[
        ("maxPixels", count(limits.max_pixels)),
        ("maxLongEdge", number(limits.max_long_edge)),
        ("maxFramerate", number(limits.max_framerate)),
        (
            "degradation",
            text(codes::degradation_name(limits.degradation)),
        ),
        ("active", JsValue::from_bool(limits.active)),
    ])
}

fn limits_ack(ack: &LimitsAck) -> JsValue {
    let layers = Array::new();
    for layer in &ack.layers {
        let entry = object(&[
            ("track", text(codes::video_track_name(layer.track))),
            ("layer", number(layer.layer)),
            ("ssrc", number(layer.ssrc)),
            ("width", number(layer.settings.width)),
            ("height", number(layer.settings.height)),
            ("framerate", number(layer.settings.framerate)),
            ("bitrate", number(layer.settings.bitrate_bps)),
        ]);
        layers.push(&entry);
    }
    object(&[
        ("kind", text("limitsAck")),
        ("revision", count(ack.revision)),
        ("applied", JsValue::from_bool(ack.applied)),
        ("layers", layers.into()),
    ])
}

fn receive_budget(budget: &MediaReceiveBudget) -> JsValue {
    object(&[
        ("kind", text("receiveBudget")),
        (
            "budget",
            object(&[
                ("maxLiveVideos", number(budget.max_live_videos)),
                (
                    "maxDecodedPixelsPerSecond",
                    count(budget.max_decoded_pixels_per_second),
                ),
                ("cpuPressure", text(budget.cpu_pressure.wire_value())),
            ]),
        ),
    ])
}

fn remote_video_sinks(revision: u64, sinks: &[RemoteVideoSink], peers: &mut Peers) -> JsValue {
    let entries = Array::new();
    for sink in sinks {
        let rid = match &sink.state {
            RemoteVideoSinkState::Forwarded { rid: Some(rid) } => JsValue::from_str(rid),
            _ => JsValue::NULL,
        };
        let entry = object(&[
            ("peer", peers.get(sink.peer)),
            ("track", text(codes::video_track_name(sink.track))),
            ("ssrc", number(sink.ssrc)),
            ("state", text(codes::sink_state_name(&sink.state))),
            ("rid", rid),
        ]);
        entries.push(&entry);
    }
    object(&[
        ("kind", text("remoteVideoSinks")),
        ("revision", count(revision)),
        ("sinks", entries.into()),
    ])
}

fn receive_reports(reports: &[ReceiveReport]) -> JsValue {
    let entries = Array::new();
    for report in reports {
        let entry = object(&[
            ("ssrc", number(report.ssrc)),
            ("decodedWidth", number(report.decoded_width)),
            ("decodedHeight", number(report.decoded_height)),
            ("decodedFps", number(report.decoded_fps)),
            ("framesDropped", count(report.frames_dropped)),
        ]);
        entries.push(&entry);
    }
    object(&[
        ("kind", text("receiveReports")),
        ("reports", entries.into()),
    ])
}

pub(crate) fn session_event(
    event: SessionEvent,
    datagrams_dropped_send_full: u64,
    spent_frame: &mut Option<Vec<u8>>,
    peers: &mut Peers,
) -> Option<JsValue> {
    Some(match event {
        SessionEvent::Connected { capabilities } => object(&[
            ("kind", text("connected")),
            ("capabilities", count(capabilities)),
        ]),
        SessionEvent::Ended(end) => object(&[
            ("kind", text("ended")),
            ("end", text(codes::transport_end_name(end))),
        ]),
        SessionEvent::AudioFrame {
            peer: from,
            source,
            timestamp,
            marker,
            voice_activity,
            arrival,
            opus,
        } => {
            let value = object(&[
                ("kind", text("audioFrame")),
                ("peer", peers.get(from)),
                ("source", text(codes::audio_source_name(source))),
                ("timestamp", number(timestamp)),
                ("marker", JsValue::from_bool(marker)),
                (
                    "voiceActivity",
                    voice_activity.map_or(JsValue::NULL, JsValue::from_bool),
                ),
                ("arrival", count(arrival.0)),
                ("opus", bytes(&opus)),
            ]);
            *spent_frame = Some(opus);
            value
        }
        SessionEvent::JitterFloor(floor) => object(&[
            ("kind", text("jitterFloor")),
            ("ms", number(duration_ms(floor))),
        ]),
        SessionEvent::VideoAccessUnit {
            peer: from,
            track,
            codec,
            data,
            keyframe,
            rtp_timestamp,
        } => {
            let value = object(&[
                ("kind", text("videoAccessUnit")),
                ("peer", peers.get(from)),
                ("track", text(codes::video_track_name(track))),
                ("codec", number(codec as u8)),
                ("data", bytes(&data)),
                ("keyframe", JsValue::from_bool(keyframe)),
                ("rtpTimestamp", number(rtp_timestamp)),
            ]);
            *spent_frame = Some(data);
            value
        }
        SessionEvent::AudioEncoder(settings) => object(&[
            ("kind", text("audioEncoder")),
            ("complexity", number(settings.complexity)),
            ("packetLossPerc", number(settings.packet_loss_perc)),
            ("dtx", JsValue::from_bool(settings.dtx)),
        ]),
        SessionEvent::TargetBitrate { track, bps } => object(&[
            ("kind", text("targetBitrate")),
            ("track", media_track(track)),
            ("bps", number(bps)),
        ]),
        SessionEvent::KeyframeRequest { track, layer } => object(&[
            ("kind", text("keyframeRequest")),
            ("track", text(codes::video_track_name(track))),
            ("layer", number(layer)),
        ]),
        SessionEvent::DaveOutbound { message } => object(&[
            ("kind", text("daveOutbound")),
            ("message", dave_outbound(message)?),
        ]),
        SessionEvent::DaveJob { job } => {
            object(&[("kind", text("daveJob")), ("bytes", bytes(&job.encode()))])
        }
        SessionEvent::EpochAuthenticator {
            bytes: authenticator,
        } => object(&[
            ("kind", text("epochAuthenticator")),
            ("bytes", bytes(&authenticator)),
        ]),
        SessionEvent::StreamPreviewSecret(secret) => object(&[
            ("kind", text("streamPreviewSecret")),
            ("epoch", JsValue::from(secret.epoch)),
            ("secret", bytes(&secret.secret)),
            ("membersAdded", JsValue::from_bool(secret.members_added)),
        ]),
        SessionEvent::PeerIdentity {
            peer: from,
            public_key,
        } => object(&[
            ("kind", text("peerIdentity")),
            ("peer", peers.get(from)),
            ("publicKey", bytes(&public_key)),
        ]),
        SessionEvent::GroupKeyed => object(&[("kind", text("groupKeyed"))]),
        SessionEvent::GroupFailed { reason } => object(&[
            ("kind", text("groupFailed")),
            ("reason", text(codes::group_failure_name(reason))),
        ]),
        SessionEvent::PlayoutDelay {
            peer: from,
            track,
            audio,
            video,
        } => object(&[
            ("kind", text("playoutDelay")),
            ("peer", peers.get(from)),
            ("track", text(codes::video_track_name(track))),
            ("audioMs", number(duration_ms(audio))),
            ("videoMs", number(duration_ms(video))),
        ]),
        SessionEvent::Stats(stats) => object(&[
            ("kind", text("stats")),
            ("stats", session_stats(&stats, datagrams_dropped_send_full)),
            ("streams", stream_stats(&stats.streams, peers)),
        ]),
        SessionEvent::LimitsAck(ack) => limits_ack(&ack),
        SessionEvent::EncodeLimits { track, limits } => object(&[
            ("kind", text("encodeLimits")),
            ("track", text(codes::video_track_name(track))),
            ("limits", encode_limits(&limits)),
        ]),
        SessionEvent::RemoteVideoRefused {
            peer: from,
            track,
            max_pixel_count,
        } => object(&[
            ("kind", text("remoteVideoRefused")),
            ("peer", peers.get(from)),
            ("track", text(codes::video_track_name(track))),
            ("maxPixelCount", count(max_pixel_count)),
        ]),
        SessionEvent::RemoteVideoRestored { peer: from, track } => object(&[
            ("kind", text("remoteVideoRestored")),
            ("peer", peers.get(from)),
            ("track", text(codes::video_track_name(track))),
        ]),
        SessionEvent::ReceiveReports(reports) => receive_reports(&reports),
        SessionEvent::ReceiveBudget(budget) => receive_budget(&budget),
        SessionEvent::RemoteVideoSinks { revision, sinks } => {
            remote_video_sinks(revision, &sinks, peers)
        }
        SessionEvent::Move(event) => return move_event(event),
        _ => return None,
    })
}

fn move_event(event: MoveEvent) -> Option<JsValue> {
    Some(match event {
        MoveEvent::Status(status) => object(&[
            ("kind", text("moveStatus")),
            ("moveId", JsValue::from_str(&status.move_id)),
            ("state", text(status.state.wire_value())),
            (
                "reason",
                status
                    .reason
                    .map_or(JsValue::NULL, |reason| text(reason.wire_value())),
            ),
            ("rttMs", optional(status.rtt_ms)),
            ("gapAudioMs", optional(status.gap_audio_ms)),
            ("gapVideoMs", optional(status.gap_video_ms)),
            ("overlapMs", optional(status.overlap_ms)),
        ]),
        MoveEvent::RequestTracks { move_id, ssrcs } => object(&[
            ("kind", text("moveRequestTracks")),
            ("moveId", JsValue::from_str(&move_id)),
            ("ssrcs", Uint32Array::from(&ssrcs[..]).into()),
        ]),
        MoveEvent::SourceSwitched { ssrc } => {
            object(&[("kind", text("moveSourceSwitched")), ("ssrc", number(ssrc))])
        }
        MoveEvent::PayloadMismatch { ssrc, video } => object(&[
            ("kind", text("movePayloadMismatch")),
            ("ssrc", number(ssrc)),
            ("video", JsValue::from_bool(video)),
        ]),
        MoveEvent::UplinkSwitched { track } => object(&[
            ("kind", text("moveUplinkSwitched")),
            ("track", text(codes::video_track_name(track))),
        ]),
        MoveEvent::Completed {
            primary,
            move_id,
            generation,
        } => object(&[
            ("kind", text("moveCompleted")),
            ("primary", number(primary.index())),
            ("moveId", JsValue::from_str(&move_id)),
            ("generation", count(generation)),
        ]),
        MoveEvent::Aborted {
            slot,
            move_id,
            generation,
            reason,
        } => object(&[
            ("kind", text("moveAborted")),
            ("slot", number(slot.index())),
            ("moveId", JsValue::from_str(&move_id)),
            ("generation", count(generation)),
            ("reason", text(reason.wire_value())),
        ]),
        MoveEvent::Detached { slot } => object(&[
            ("kind", text("moveDetached")),
            ("slot", number(slot.index())),
        ]),
        MoveEvent::Reattached => object(&[("kind", text("moveReattached"))]),
        _ => return None,
    })
}

pub(crate) fn capture_frame(frame: &Frame10ms) -> JsValue {
    object(&[
        ("pcm", Float32Array::from(frame.pcm()).into()),
        ("channels", number(frame.channels())),
        ("stamp", count(frame.stamp())),
        ("speaking", JsValue::from_bool(frame.speaking())),
        ("voiceProbability", number(frame.voice_probability())),
        ("reference", text(codes::reference_name(frame.reference()))),
    ])
}

fn aec_metrics(aec: &AecMetrics) -> JsValue {
    object(&[
        ("echoReturnLossDb", optional(aec.echo_return_loss_db)),
        (
            "echoReturnLossEnhancementDb",
            optional(aec.echo_return_loss_enhancement_db),
        ),
        ("delayMs", optional(aec.delay_ms)),
    ])
}

pub(crate) fn capture_stats(stats: &CaptureStats) -> JsValue {
    object(&[
        ("frames", count(stats.frames)),
        ("aec", aec_metrics(&stats.aec)),
        ("reference", text(codes::reference_name(stats.reference))),
        ("noise", text(codes::ns_mode_name(stats.noise))),
        ("speaking", JsValue::from_bool(stats.speaking)),
        ("voiceProbability", number(stats.voice_probability)),
        (
            "droppedReferenceFrames",
            count(stats.dropped_reference_frames),
        ),
        ("droppedOutputFrames", count(stats.dropped_output_frames)),
        ("sanitizedSamples", count(stats.sanitized_samples)),
        ("silencedFrames", count(stats.silenced_frames)),
        ("noiseStageErrors", count(stats.noise_stage_errors)),
        (
            "deepFilterSuspended",
            JsValue::from_bool(stats.deep_filter_suspended),
        ),
    ])
}
