// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::qos::{
    MaxResolution, MediaLimits, MediaLimitsAck, MediaLimitsAudio, MediaLimitsLayer,
    MediaLimitsSource, MediaReceiveReport, QosClaim, QosDegradation, QosReason,
};
use fluxer_voice_protocol::signalling::{VoiceMediaSource, VoiceQosNegotiation};
use serde_json::Value;

use crate::auth::{ConnectClaims, Grants};
use crate::channel::caps::{self, GrantedOffer, SourceCeilings};
use crate::qos::NodeQos;
use crate::qos::mode::QosMode;
use crate::qos::policy::{Origin, SessionPolicy};
use crate::signalling::ready::{StreamAssignment, StreamOffer};

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SessionQos {
    pub base: SessionPolicy,
    pub policy: SessionPolicy,
    pub claim: Option<QosClaim>,
    pub applied: Option<QosClaim>,
    pub negotiation: VoiceQosNegotiation,
    pub mode: QosMode,
    pub revision: u64,
}

pub const FIRST_LIMITS_REVISION: u64 = 1;

impl SessionQos {
    pub fn enforcing(&self) -> bool {
        self.mode.applies_grants() && self.policy.origin != Origin::MediaCaps
    }

    pub fn continue_after(&mut self, source_revision: u64) {
        self.revision = source_revision.saturating_add(1).max(FIRST_LIMITS_REVISION);
    }
}

pub fn parse_qos_limits(value: Option<&Value>) -> Option<Option<u64>> {
    match value {
        None => Some(None),
        Some(value) => value.as_u64().filter(|offered| *offered >= 1).map(Some),
    }
}

pub fn claim(claims: &ConnectClaims) -> Option<QosClaim> {
    let value = claims.qos.as_ref()?;
    match QosClaim::from_value(value) {
        Ok(claim) => Some(claim),
        Err(error) => {
            tracing::warn!(
                event = "voice_qos_claim_refused",
                error = %error,
                "voice qos claim did not validate and the session falls back to media caps"
            );
            None
        }
    }
}

pub fn kept_claims(
    claims: &ConnectClaims,
    kept: Option<&fluxer_voice_protocol::link::snapshot::PeerQos>,
) -> Option<ConnectClaims> {
    let value: Value = serde_json::from_str(&kept?.claim).ok()?;
    let kept = QosClaim::from_value(&value).ok()?;
    if claim(claims).is_some_and(|token| token.ver >= kept.ver) {
        return None;
    }
    let mut moved = claims.clone();
    moved.qos = Some(value);
    Some(moved)
}

pub fn resolve(
    qos: &NodeQos,
    claims: &ConnectClaims,
    user_id: u64,
    offered: Option<u64>,
    now_secs: u64,
) -> SessionQos {
    let bounds = qos.source_bounds();
    let base = SessionPolicy::from_media_caps(
        &claims.media_caps,
        u64::from(qos.config().camera_legacy_bitrate_bps),
        &bounds,
    );
    if qos.ceiling_mode() == QosMode::Off {
        return SessionQos {
            policy: base.clone(),
            base,
            claim: None,
            applied: None,
            negotiation: VoiceQosNegotiation::Legacy,
            mode: QosMode::Off,
            revision: FIRST_LIMITS_REVISION,
        };
    }
    let token = claim(claims);
    let pending = qos.pending_for(&claims.room, user_id, &claims.conn, now_secs);
    let newest = match (&token, pending) {
        (Some(token), Some(pending)) if pending.ver > token.ver => Some(pending),
        (Some(token), _) => Some(token.clone()),
        (None, pending) => pending,
    };
    let now_ms = qos.now_ms();
    let (applied, policy) = match newest {
        Some(claim) => {
            let (advanced, policy) = SessionPolicy::advanced(&claim, now_ms, &base, &bounds);
            (Some(advanced), policy)
        }
        None => (None, base.clone()),
    };
    let negotiation = match offered {
        Some(offered) if token.is_some() || staged(claims) => {
            VoiceQosNegotiation::from_identify(Some(offered)).unwrap_or(VoiceQosNegotiation::Legacy)
        }
        _ => VoiceQosNegotiation::Legacy,
    };
    let mode = qos.effective_mode(None, policy.mode);
    if token.is_some() {
        qos.metrics().policy_apply("session", "claim", "applied");
    }
    SessionQos {
        base,
        policy,
        claim: token,
        applied,
        negotiation,
        mode,
        revision: FIRST_LIMITS_REVISION,
    }
}

fn staged(claims: &ConnectClaims) -> bool {
    crate::channel::permissions::MediaGrant::from_claims(claims)
        .stage_role
        .is_some()
}

pub fn offer_grants(claims: &ConnectClaims) -> Grants {
    if staged(claims) {
        Grants {
            video: true,
            ..claims.grants
        }
    } else {
        claims.grants
    }
}

pub fn granted(
    qos: &NodeQos,
    session: &SessionQos,
    offers: &[StreamOffer],
    grants: &Grants,
    caps: &crate::auth::MediaCaps,
    ceilings: &SourceCeilings,
) -> Vec<GrantedOffer> {
    if session.enforcing() {
        return caps::policy_offers(offers, grants, &session.policy.fields, ceilings);
    }
    let legacy = SourceCeilings {
        camera_bitrate_bps: ceilings
            .camera_bitrate_bps
            .min(qos.config().camera_legacy_bitrate_bps),
        ..*ceilings
    };
    let mut granted = caps::granted_offers(offers, grants, caps, &legacy);
    if session.mode.applies_grants() {
        granted.retain(|granted| {
            caps::permitted(granted.offer.source, grants, session.policy.fields.deny)
        });
    }
    granted
}

pub fn join_limits(session: &SessionQos, streams: &[StreamAssignment]) -> Option<MediaLimits> {
    let mut sources = Vec::new();
    for source in VoiceMediaSource::ALL.iter().copied() {
        let mut layers: Vec<&StreamAssignment> = streams
            .iter()
            .filter(|stream| stream.source == source)
            .collect();
        if layers.is_empty() {
            continue;
        }
        layers.sort_by_key(|stream| stream.quality);
        let wire: Vec<MediaLimitsLayer> = layers
            .iter()
            .map(|stream| MediaLimitsLayer {
                rid: stream.rid.clone(),
                ssrc: stream.ssrc,
                max_bitrate: stream.max_bitrate.max(1),
                max_framerate: stream.max_framerate.max(1),
                max_resolution: MaxResolution::Fixed {
                    width: stream.max_long_edge.clamp(1, 16_384),
                    height: stream.max_height.clamp(1, 16_384),
                },
                max_pixels: stream.max_pixels.max(1),
                active: stream.active,
            })
            .collect();
        sources.push(MediaLimitsSource {
            source,
            ssrc: wire.last().map_or(0, |layer| layer.ssrc),
            degradation: QosDegradation::for_source(source),
            active: true,
            layers: wire,
        });
    }
    let audio = &session.policy.fields.audio;
    let limits = MediaLimits {
        revision: session.revision,
        reason: QosReason::Entitlement,
        mode: session.mode.to_protocol(),
        grace_ms: 0,
        sources,
        audio: MediaLimitsAudio {
            mic_max_bitrate: if session.mode.applies_grants() {
                audio.mic_max_bitrate_bps.unwrap_or(0)
            } else {
                0
            },
            screen_audio_max_bitrate: if session.mode.applies_grants() {
                audio.screen_audio_max_bitrate_bps.unwrap_or(0)
            } else {
                0
            },
        },
        attest: None,
    };
    limits.validate().ok().map(|()| limits)
}

pub fn parse_ack(d: &Value) -> Option<MediaLimitsAck> {
    MediaLimitsAck::from_value(d).ok()
}

pub fn parse_report(d: &Value, negotiation: VoiceQosNegotiation) -> Option<MediaReceiveReport> {
    MediaReceiveReport::from_value_for(d, negotiation).ok()
}
