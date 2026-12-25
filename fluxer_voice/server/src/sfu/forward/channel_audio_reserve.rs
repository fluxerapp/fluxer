// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use fluxer_voice_protocol::media_contract::VOICE_MICROPHONE_BITRATE_BPS_DEFAULT;

const DOWNLINK_AUDIO_BOOTSTRAP_RESERVE_MULTIPLIER: u32 = 2;
const DOWNLINK_AUDIO_UNOBSERVED_RESERVE_BPS: u32 =
    VOICE_MICROPHONE_BITRATE_BPS_DEFAULT * DOWNLINK_AUDIO_BOOTSTRAP_RESERVE_MULTIPLIER;

pub(super) fn egress_packet_overhead_bytes(meta: &IngestMeta) -> usize {
    rtp_header::egress_rtp_header_len_max(meta.csrcs, meta.header_extension)
        .unwrap_or(rtp_header::RTP_HEADER_LEN_MAX)
        + bwe_estimator::DOWNLINK_DATAGRAM_OVERHEAD_BYTES
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PublisherAudioReserveOrigin {
    Observed,
    Bootstrap,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct PublisherAudioReserve {
    pub(super) bitrate_bps: u32,
    pub(super) primary_bps: u32,
    origin: PublisherAudioReserveOrigin,
}

impl PublisherAudioReserve {
    const fn observed(bitrate_bps: u32, primary_bps: u32) -> Self {
        assert!(bitrate_bps > 0);
        assert!(primary_bps <= bitrate_bps);
        Self {
            bitrate_bps,
            primary_bps,
            origin: PublisherAudioReserveOrigin::Observed,
        }
    }

    const fn bootstrap() -> Self {
        Self {
            bitrate_bps: DOWNLINK_AUDIO_UNOBSERVED_RESERVE_BPS,
            primary_bps: DOWNLINK_AUDIO_UNOBSERVED_RESERVE_BPS,
            origin: PublisherAudioReserveOrigin::Bootstrap,
        }
    }

    const fn is_bootstrap(self) -> bool {
        matches!(self.origin, PublisherAudioReserveOrigin::Bootstrap)
    }

    pub(super) const fn stream(self) -> AudioReserve {
        AudioReserve {
            red_bps: self.bitrate_bps,
            primary_bps: self.primary_bps,
            streams: 1,
        }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(super) struct AudioReserve {
    pub(super) red_bps: u32,
    pub(super) primary_bps: u32,
    pub(super) streams: u32,
}

impl AudioReserve {
    pub(super) fn combine(self, other: Self, ceiling_bps: u32) -> Self {
        Self {
            red_bps: combine_audio_reserves_bps(self.red_bps, other.red_bps, ceiling_bps),
            primary_bps: combine_audio_reserves_bps(
                self.primary_bps,
                other.primary_bps,
                ceiling_bps,
            ),
            streams: self.streams.saturating_add(other.streams),
        }
    }
}

impl Channel {
    pub(super) fn subscriber_audio_reserve(
        &self,
        subscriber: &SessionKey,
        now: Instant,
    ) -> AudioReserve {
        if !self
            .sessions
            .get(subscriber)
            .is_some_and(Session::can_receive)
        {
            return AudioReserve::default();
        }
        let mic_reserve = self.broadcast_mic_reserve(subscriber);
        let screen_audio_reserve =
            self.explicit_audio_reserve(subscriber, TrackSource::ScreenAudio, now);
        mic_reserve.combine(screen_audio_reserve, self.feedback.bitrate_ceiling_bps)
    }

    pub(super) fn broadcast_mic_reserve(&self, subscriber: &SessionKey) -> AudioReserve {
        self.broadcast_microphone
            .reserve_excluding(subscriber, self.feedback.bitrate_ceiling_bps)
    }

    pub(super) fn refresh_broadcast_mic_reserve(
        &mut self,
        publisher: &SessionKey,
        now: Instant,
    ) -> bool {
        let previous_totals = self.broadcast_microphone.totals_bps();
        let next = self
            .sessions
            .get(publisher)
            .and_then(|session| self.publisher_audio_reserve(session, TrackSource::Mic, now));
        self.replace_broadcast_mic_reserve(publisher, next, now);
        self.broadcast_microphone.totals_bps() != previous_totals
    }

    fn refresh_broadcast_mic_reserve_at_deadline(&mut self, publisher: &SessionKey, now: Instant) {
        let next = self
            .sessions
            .get(publisher)
            .and_then(|session| self.publisher_audio_reserve(session, TrackSource::Mic, now))
            .filter(|reserve| !reserve.is_bootstrap());
        self.replace_broadcast_mic_reserve(publisher, next, now);
    }

    fn replace_broadcast_mic_reserve(
        &mut self,
        publisher: &SessionKey,
        reserve: Option<PublisherAudioReserve>,
        now: Instant,
    ) {
        self.broadcast_microphone
            .replace_reserve(publisher, reserve);
        if reserve.is_some_and(PublisherAudioReserve::is_bootstrap) {
            self.broadcast_microphone
                .ensure_grace(publisher, now + SPEAKING_SILENCE_GRACE);
        } else {
            self.broadcast_microphone.cancel_grace(publisher);
        }
    }

    pub(super) fn forget_broadcast_mic_reserve(&mut self, publisher: &SessionKey) {
        self.broadcast_microphone.cancel_grace(publisher);
        self.broadcast_microphone.remove_reserve(publisher);
    }

    pub(super) fn update_broadcast_mic_grace(
        &mut self,
        publisher: &SessionKey,
        active: bool,
        now: Instant,
    ) {
        if active {
            return;
        }
        if !self.broadcast_microphone.contains_reserve(publisher) {
            self.broadcast_microphone.cancel_grace(publisher);
            return;
        }
        self.broadcast_microphone
            .schedule_grace(publisher, now + SPEAKING_SILENCE_GRACE);
    }

    pub(super) fn expire_broadcast_mic_grace(&mut self, now: Instant, limit: usize) -> usize {
        assert!(limit > 0);
        let expired = self.broadcast_microphone.take_expired_grace(now, limit);
        let expired_count = expired.len();
        for publisher in expired {
            self.refresh_broadcast_mic_reserve_at_deadline(&publisher, now);
        }
        expired_count
    }

    pub(super) fn explicit_audio_reserve(
        &self,
        subscriber: &SessionKey,
        source: TrackSource,
        now: Instant,
    ) -> AudioReserve {
        assert!(source.is_audio());
        let ceiling_bps = self.feedback.bitrate_ceiling_bps;
        let mut reserve = AudioReserve::default();
        let Some(publishers) = self.sinks.publishers_by_subscriber.get(subscriber) else {
            return reserve;
        };
        for publisher in publishers {
            if publisher == subscriber {
                continue;
            }
            let Some(wants) = self
                .sinks
                .wants
                .get(publisher)
                .and_then(|subscribers| subscribers.get(subscriber))
            else {
                continue;
            };
            let Some(session) = self.sessions.get(publisher) else {
                continue;
            };
            if !wants.wants(source) {
                continue;
            }
            let Some(publisher_reserve) = self.publisher_audio_reserve(session, source, now) else {
                continue;
            };
            reserve = reserve.combine(publisher_reserve.stream(), ceiling_bps);
            if reserve.red_bps >= ceiling_bps && reserve.primary_bps >= ceiling_bps {
                return reserve;
            }
        }
        reserve
    }

    pub(super) fn publisher_audio_reserve(
        &self,
        session: &Session,
        source: TrackSource,
        now: Instant,
    ) -> Option<PublisherAudioReserve> {
        if !session.can_publish(source)
            || (source == TrackSource::Mic
                && !(session.mic_audio_allowed(now) && self.mic_forwarded(&session.key)))
        {
            return None;
        }
        let ssrc = session.egress_ssrc_for(source)?;
        let Some(rate) = self.tracking.layer_rates.get(&ssrc) else {
            return Some(PublisherAudioReserve::bootstrap());
        };
        if let (Some(fresh_bitrate_bps), Some(fresh_primary_bps)) =
            (rate.estimate(now), rate.primary_estimate(now))
        {
            return Some(PublisherAudioReserve::observed(
                layer_allocation_bps(fresh_bitrate_bps),
                layer_allocation_bps(fresh_primary_bps),
            ));
        }
        if let (Some(retained_bitrate_bps), Some(retained_primary_bps)) =
            (rate.retained_estimate(), rate.retained_primary_estimate())
        {
            return Some(PublisherAudioReserve::observed(
                layer_allocation_bps(retained_bitrate_bps),
                layer_allocation_bps(retained_primary_bps),
            ));
        }
        Some(PublisherAudioReserve::bootstrap())
    }
}

fn combine_audio_reserves_bps(left_bps: u32, right_bps: u32, ceiling_bps: u32) -> u32 {
    assert!(left_bps <= ceiling_bps);
    if right_bps >= ceiling_bps - left_bps {
        return ceiling_bps;
    }
    left_bps + right_bps
}
