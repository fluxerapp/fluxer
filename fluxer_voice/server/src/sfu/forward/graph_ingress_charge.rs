// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use crate::sfu::ingress_limit::IngressLimiter;
use crate::sfu::session::AudioIngressPacket;

const INGRESS_PACKET_BYTES_MAX: u64 = 262_144;

impl ChannelGraph {
    pub(super) fn charge_ingress(&mut self, charge: IngressCharge<'_>) -> IngressDecision {
        let source = charge.source;
        self.charge_session_ingress(charge, |limit, bytes, now| limit.charge(source, bytes, now))
    }

    fn charge_session_ingress(
        &mut self,
        charge: IngressCharge<'_>,
        charge_limit: impl FnOnce(&mut IngressLimiter, u64, Instant) -> IngressDecision,
    ) -> IngressDecision {
        let IngressCharge {
            channel,
            publisher,
            source: _,
            bytes,
            now,
        } = charge;
        if channel.is_empty() {
            return IngressDecision::Allow;
        }
        if bytes > INGRESS_PACKET_BYTES_MAX {
            return IngressDecision::Drop;
        }
        let (decision, abusive, generation) = {
            let Some(entry) = self.channels.get_mut(channel) else {
                return IngressDecision::Allow;
            };
            let Some(session) = entry.sessions.get_mut(publisher) else {
                return IngressDecision::Allow;
            };
            let decision = charge_limit(&mut session.ingress_limit, bytes, now);
            let abusive = session.abuse_tracker.observe(decision, now);
            (decision, abusive, session.generation)
        };
        if abusive {
            self.emit_ingress_abuse(channel, publisher, generation, IngressAbuseCause::Flood);
        }
        decision
    }

    pub(super) fn charge_media_ingress(
        &mut self,
        charge: MediaIngressCharge<'_>,
    ) -> MediaIngressVerdict {
        let MediaIngressCharge {
            channel,
            publisher,
            source,
            meta,
            payload,
            now,
        } = charge;
        let bytes = u64::try_from(payload.len()).expect("ingress payload length fits u64");
        if bytes > INGRESS_PACKET_BYTES_MAX {
            return MediaIngressVerdict {
                decision: IngressDecision::Drop,
                video_frame_start: false,
            };
        }
        if channel.is_empty() {
            return MediaIngressVerdict {
                decision: IngressDecision::Allow,
                video_frame_start: false,
            };
        }
        let Some(entry) = self.channels.get_mut(channel) else {
            return MediaIngressVerdict {
                decision: IngressDecision::Allow,
                video_frame_start: false,
            };
        };
        let video_frame_start = if source.is_video() {
            entry.ingress_frame_start(meta) || meta.keyframe_start
        } else {
            assert!(!meta.keyframe_start);
            false
        };
        let breach_exempt = meta.keyframe
            && entry.tracking.keyframe_pli_last.node_requested_keyframe(
                meta.ssrc,
                meta.timestamp,
                now,
            );
        let relayed = entry.span_relayed();
        if entry.remote_publisher(publisher) || entry.span_link_origin() {
            return MediaIngressVerdict {
                decision: IngressDecision::Allow,
                video_frame_start,
            };
        }
        let Some(session) = entry.sessions.get_mut(publisher) else {
            return MediaIngressVerdict {
                decision: IngressDecision::Allow,
                video_frame_start,
            };
        };
        session
            .dave_seal
            .begin_packet(source, meta.ssrc, meta.timestamp, meta.keyframe);
        if source == TrackSource::Camera {
            session.settle_camera_bucket(now);
        }
        let shed = source.is_video() && session.video_ingress_shed(meta.ssrc);
        let mut decision = if shed {
            session.ingress_limit.charge_shed(bytes, now)
        } else {
            session.ingress_limit.charge(source, bytes, now)
        };
        let mut gross_overrun = false;
        let mut video = None;
        if (decision.admitted() || decision == IngressDecision::Shed) && source.is_video() {
            let verdict = session.charge_video_ingress(VideoIngressPacket {
                ssrc: meta.ssrc,
                payload_type: meta.payload_type,
                timestamp: meta.timestamp,
                sequence: meta.sequence,
                marker: meta.marker,
                frame_start: video_frame_start,
                keyframe_start: meta.keyframe_start,
                keyframe_stream: meta.keyframe,
                relayed,
                breach_exempt,
                payload,
                bytes,
                now,
            });
            decision = verdict.decision;
            gross_overrun = verdict.gross_overrun;
            video = Some(verdict);
        } else if decision.admitted() && source.is_audio() {
            decision = session.charge_audio_ingress(
                source,
                AudioIngressPacket {
                    ssrc: meta.ssrc,
                    payload_type: meta.payload_type,
                    timestamp: meta.timestamp,
                    payload,
                },
                now,
            );
        }
        let abuse = if session.abuse_tracker.observe(decision, now) {
            Some(IngressAbuseCause::Flood)
        } else if gross_overrun && session.abuse_tracker.observe_gross_overrun(now) {
            Some(IngressAbuseCause::GrossOverrun)
        } else {
            None
        };
        let generation = session.generation;
        let restarted = session
            .dave_seal
            .take_restart()
            .then(|| session.dave_seal.generation());
        let codec = session
            .codec_for_payload_type(meta.payload_type)
            .map_or("unknown", qos_codec_label);
        if let Some(seal_generation) = restarted {
            entry.release_dave_seal_holds(publisher, seal_generation, now);
        }
        if let Some(verdict) = video {
            self.record_video_qos(verdict, video_frame_start, codec);
        }
        if let Some(cause) = abuse {
            self.emit_ingress_abuse(channel, publisher, generation, cause);
        }
        MediaIngressVerdict {
            decision,
            video_frame_start,
        }
    }

    fn record_video_qos(
        &self,
        verdict: VideoIngressVerdict,
        frame_start: bool,
        codec: &'static str,
    ) {
        let qos = self.qos.metrics();
        if verdict.newer_nonce {
            qos.frames("nonce", 1);
        }
        if frame_start {
            qos.frames("timestamp", 1);
        }
        if verdict.closed_by_marker {
            qos.frames("marker", 1);
        }
        if verdict.reason == VideoIngressReason::KeyframeOffStream {
            qos.keyframe_violation("keyframe_off_stream", codec);
        }
    }

    pub(crate) fn inspect_keyframe_stream_frame<'a>(
        &mut self,
        channel: &str,
        publisher: &SessionKey,
        frame: KeyframeStreamFrame,
        payloads: impl IntoIterator<Item = &'a [u8]>,
        now: Instant,
    ) -> KeyframeStreamVerdict {
        let Some(session) = self
            .channels
            .get_mut(channel)
            .and_then(|entry| entry.sessions.get_mut(publisher))
        else {
            return KeyframeStreamVerdict::Unknown;
        };
        let codec = session
            .codec_for_payload_type(frame.payload_type)
            .map_or("unknown", qos_codec_label);
        let inspected = session.inspect_keyframe_stream_frame(
            frame.ssrc,
            frame.payload_type,
            frame.timestamp,
            payloads,
            frame.frame_bytes,
            now,
        );
        let restarted = session
            .dave_seal
            .take_restart()
            .then(|| session.dave_seal.generation());
        if let Some(seal_generation) = restarted
            && let Some(entry) = self.channels.get_mut(channel)
        {
            entry.release_dave_seal_holds(publisher, seal_generation, now);
        }
        let qos = self.qos.metrics();
        if let Some(conformance) = inspected.conformance {
            qos.dave_conformance(codec, qos_conformance_label(conformance));
        }
        if let Some(resolution) = inspected.resolution {
            qos.resolution_check(codec, "verified", resolution.label());
        }
        if inspected.verdict == KeyframeStreamVerdict::NotKey {
            qos.keyframe_violation("keyframe_not_key", codec);
        }
        inspected.verdict
    }

    pub fn session_generation(&self, channel: &str, publisher: &SessionKey) -> Option<u64> {
        self.channels
            .get(channel)
            .and_then(|entry| entry.sessions.get(publisher))
            .map(|session| session.generation)
    }

    pub fn session_qos_sample(
        &mut self,
        channel: &str,
        publisher: &SessionKey,
        source: TrackSource,
        now: Instant,
    ) -> Option<SourceSample> {
        let entry = self.channels.get_mut(channel)?;
        let mut sample = entry.sessions.get_mut(publisher)?.qos_sample(source, now);
        let mut user_ingress_bps = 0u64;
        for key in entry.sessions.user_session_keys(&publisher.user_id) {
            if let Some(session) = entry.sessions.get_mut(&key) {
                user_ingress_bps =
                    user_ingress_bps.saturating_add(session.qos.ingress_bps(source, now));
            }
        }
        sample.user_ingress_bps = user_ingress_bps;
        Some(sample)
    }

    pub fn apply_session_qos(
        &mut self,
        channel: &str,
        publisher: &SessionKey,
        update: SessionQosUpdate,
        now: Instant,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        let Some(session) = entry.sessions.get_mut(publisher) else {
            return false;
        };
        session.apply_qos(update, now);
        entry.qos_source_changed(publisher);
        true
    }

    pub fn set_session_ingress_headroom(
        &mut self,
        channel: &str,
        publisher: &SessionKey,
        source: TrackSource,
        ssrc: Option<u32>,
        headroom_percent: u64,
        now: Instant,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        let applied = entry.sessions.get_mut(publisher).is_some_and(|session| {
            session.set_ingress_headroom(source, ssrc, headroom_percent, now)
        });
        if applied {
            entry.qos_source_changed(publisher);
        }
        applied
    }

    pub(crate) fn strip_unmatched_red(
        &mut self,
        channel: &str,
        publisher: &SessionKey,
        source: TrackSource,
        meta: &IngestMeta,
        payload: &bytes::Bytes,
    ) -> Option<bytes::Bytes> {
        if !source.is_audio() {
            return None;
        }
        let session = self
            .channels
            .get_mut(channel)
            .and_then(|entry| entry.sessions.get_mut(publisher))?;
        let stripped =
            session.strip_unmatched_red(source, meta.timestamp, meta.payload_type, payload)?;
        self.qos.metrics().red_blocks_stripped(1);
        Some(stripped)
    }

    pub fn charge_unknown_ingress(
        &mut self,
        channel: &str,
        publisher: &SessionKey,
        bytes: u64,
        now: Instant,
    ) -> IngressDecision {
        if channel.is_empty() || bytes > INGRESS_PACKET_BYTES_MAX {
            return IngressDecision::Drop;
        }
        let (decision, abusive, generation) = {
            let Some(entry) = self.channels.get_mut(channel) else {
                return IngressDecision::Drop;
            };
            let Some(session) = entry.sessions.get_mut(publisher) else {
                return IngressDecision::Drop;
            };
            let decision = session.ingress_limit.charge_unknown(bytes, now);
            let abusive = session.abuse_tracker.observe(decision, now);
            (decision, abusive, session.generation)
        };
        if abusive {
            self.emit_ingress_abuse(channel, publisher, generation, IngressAbuseCause::Flood);
        }
        decision
    }

    pub fn charge_padding_probe_ingress(&mut self, charge: IngressCharge<'_>) -> IngressDecision {
        let bytes = charge.bytes;
        let decision = self.charge_session_ingress(charge, IngressLimiter::charge_padding);
        if decision == IngressDecision::Drop {
            self.metrics
                .record_ingress_drop(IngressDropReason::PaddingBudget, bytes);
        }
        decision
    }

    pub(crate) fn charge_rejected_publish_ingress(&mut self, charge: IngressCharge<'_>) {
        let bytes = charge.bytes;
        if self.charge_listen_only_ingress(&charge) {
            self.metrics
                .record_ingress_drop(IngressDropReason::UnpermittedSource, bytes);
            return;
        }
        if self.charge_ingress(charge) == IngressDecision::Drop {
            self.metrics
                .record_ingress_drop(IngressDropReason::UnpermittedSource, bytes);
        }
    }

    fn charge_listen_only_ingress(&mut self, charge: &IngressCharge<'_>) -> bool {
        let Some(session) = self
            .channels
            .get_mut(charge.channel)
            .and_then(|entry| entry.sessions.get_mut(charge.publisher))
        else {
            return false;
        };
        if !session.ingress_limit.listen_only() {
            return false;
        }
        let decision = session.ingress_limit.charge_listen_only(charge.bytes);
        let abusive = session.abuse_tracker.observe(decision, charge.now);
        let generation = session.generation;
        if abusive {
            self.emit_ingress_abuse(
                charge.channel,
                charge.publisher,
                generation,
                IngressAbuseCause::ListenOnly(charge.source),
            );
        }
        true
    }

    pub fn set_session_audience(
        &mut self,
        channel: &str,
        key: &SessionKey,
        audience: bool,
    ) -> bool {
        let Some(session) = self
            .channels
            .get_mut(channel)
            .and_then(|entry| entry.sessions.get_mut(key))
        else {
            return false;
        };
        session.ingress_limit.set_listen_only(audience);
        true
    }

    pub fn charge_rtcp_feedback(
        &mut self,
        channel: &str,
        reporter: &SessionKey,
        bytes: u64,
        now: Instant,
    ) -> IngressDecision {
        if channel.is_empty() {
            return IngressDecision::Allow;
        }
        let (decision, abusive, generation) = {
            let Some(entry) = self.channels.get_mut(channel) else {
                return IngressDecision::Allow;
            };
            let Some(session) = entry.sessions.get_mut(reporter) else {
                return IngressDecision::Allow;
            };
            let decision = session.ingress_limit.charge_feedback(bytes, now);
            let abusive = session.abuse_tracker.observe(decision, now);
            (decision, abusive, session.generation)
        };
        if abusive {
            self.emit_ingress_abuse(channel, reporter, generation, IngressAbuseCause::Flood);
        }
        decision
    }

    pub(super) fn charge_nack_rtx_egress(
        &mut self,
        channel: &str,
        reporter_ssrc: u32,
        bytes: u64,
        now: Instant,
    ) -> IngressDecision {
        let Some(entry) = self.channels.get_mut(channel) else {
            return IngressDecision::Drop;
        };
        let Some(session) = entry.sessions.get_mut_by_ssrc(reporter_ssrc) else {
            return IngressDecision::Drop;
        };
        session.ingress_limit.charge_nack_rtx(bytes, now)
    }
}
