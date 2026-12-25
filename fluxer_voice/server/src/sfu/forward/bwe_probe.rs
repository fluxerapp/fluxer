// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::{Duration, Instant};

use fluxer_voice_protocol::media_contract::{RTP_PROBE_PAYLOAD_TYPE, VOICE_VIDEO_CODECS};
use fluxer_voice_protocol::rtp::packet::RTX_ORIGINAL_SEQUENCE_LEN;

use crate::sfu::media_write_epoch::{MediaWritePermit, PublisherSinkEpoch, SinkMediaEpoch};

use super::bwe_estimator::DOWNLINK_DATAGRAM_OVERHEAD_BYTES;
use super::egress::EgressPayload;
use super::rtp_header::RTP_HEADER_LEN_MAX;

pub(crate) const DOWNLINK_PROBE_SOURCES: usize = 8;
pub(crate) const DOWNLINK_PROBE_SOURCE_AGE_MAX: Duration = Duration::from_secs(1);
pub(crate) const DOWNLINK_PROBE_BURST: Duration = Duration::from_millis(5);
pub(crate) const DOWNLINK_PROBE_PADDING_LEN_MAX: usize = 255;
pub(crate) const DOWNLINK_PROBE_PADDING_SSRC: u32 = 0x5052_4f42;
pub(crate) const DOWNLINK_PROBE_BURST_PACKETS_MAX: usize = 32;
pub(crate) const DOWNLINK_PROBE_CLUSTER_PACKETS: u32 = cluster::CLUSTER_PACKETS as u32;

const DOWNLINK_PROBE_PACKET_BYTES_MIN: usize = 1_200;
const COMPACT_PROBE_WIRE_BYTES: usize = 400;
const _: () = assert!(
    COMPACT_PROBE_WIRE_BYTES
        > DOWNLINK_DATAGRAM_OVERHEAD_BYTES + RTP_HEADER_LEN_MAX + RTX_ORIGINAL_SEQUENCE_LEN
);

const _: () = assert!(DOWNLINK_PROBE_SOURCES > 0);
const _: () = assert!(DOWNLINK_PROBE_PADDING_LEN_MAX <= u8::MAX as usize);
const _: () = assert!(DOWNLINK_PROBE_BURST_PACKETS_MAX > 0);
const _: () = assert!(
    cluster::CLUSTER_PACKET_WIRE_BYTES
        == (DOWNLINK_PROBE_PACKET_BYTES_MIN + DOWNLINK_DATAGRAM_OVERHEAD_BYTES) as u64
);
const _: () = assert!(cluster::CLUSTER_PACKETS <= u32::MAX as u64);

#[path = "bwe_probe_cluster.rs"]
mod cluster;

pub(crate) fn probe_cluster_duration(probe_bps: u32) -> Duration {
    Duration::from_micros(cluster::cluster_duration_us(probe_bps))
}

pub(crate) fn probe_cluster_reached(measured_bps: u32, probe_bps: u32) -> bool {
    cluster::cluster_reached(measured_bps, probe_bps)
}

pub(crate) fn rtx_payload_type_for(payload_type: u8) -> Option<u8> {
    VOICE_VIDEO_CODECS
        .iter()
        .find(|codec| codec.payload_type == payload_type)
        .map(|codec| codec.rtx_payload_type)
}

#[derive(Clone)]
pub(crate) struct DownlinkProbeSource {
    pub(crate) rtx_ssrc: u32,
    pub(crate) rtx_payload_type: u8,
    pub(crate) original_sequence: u16,
    pub(crate) timestamp: u32,
    pub(crate) marker: bool,
    pub(crate) payload: EgressPayload,
    pub(crate) publisher_epoch: PublisherSinkEpoch,
    pub(crate) sink_media_epoch: SinkMediaEpoch,
}

impl DownlinkProbeSource {
    fn wire_len(&self) -> usize {
        RTP_HEADER_LEN_MAX + RTX_ORIGINAL_SEQUENCE_LEN + self.payload.len()
    }

    fn sendable(&self) -> bool {
        self.publisher_epoch.is_current() && self.sink_media_epoch.is_current()
    }
}

#[derive(Clone)]
struct RememberedProbeSource {
    source: DownlinkProbeSource,
    sent_at: Instant,
    uses: u32,
    order: u64,
}

pub(crate) enum DownlinkProbePacket {
    Rtx {
        ssrc: u32,
        payload_type: u8,
        sequence: u16,
        timestamp: u32,
        marker: bool,
        original_sequence: u16,
        payload: EgressPayload,
        publisher_epoch: PublisherSinkEpoch,
        sink_media_epoch: SinkMediaEpoch,
    },
    Padding {
        ssrc: u32,
        payload_type: u8,
        sequence: u16,
        timestamp: u32,
        padding_len: u8,
    },
}

impl DownlinkProbePacket {
    pub(crate) fn rtx_payload_len(&self) -> usize {
        match self {
            Self::Rtx { payload, .. } => RTX_ORIGINAL_SEQUENCE_LEN + payload.len(),
            Self::Padding { padding_len, .. } => usize::from(*padding_len),
        }
    }

    pub(crate) fn try_enter_write(&self) -> Option<(MediaWritePermit, MediaWritePermit)> {
        match self {
            Self::Rtx {
                publisher_epoch,
                sink_media_epoch,
                ..
            } => Some((
                publisher_epoch.try_enter_write()?,
                sink_media_epoch.try_enter_write()?,
            )),
            Self::Padding { .. } => {
                Some((MediaWritePermit::unfenced(), MediaWritePermit::unfenced()))
            }
        }
    }
}

pub(crate) enum DownlinkProbeDecision {
    Idle,
    Wait(Instant),
    Send(DownlinkProbePacket),
}

pub(crate) struct DownlinkProbeCluster {
    target_bps: Option<u32>,
    duration: Duration,
    rtp_len_max: usize,
    ends_at: Option<Instant>,
    tokens_microbits: i128,
    refilled_at: Option<Instant>,
    sources: [Option<RememberedProbeSource>; DOWNLINK_PROBE_SOURCES],
    next_order: u64,
    rtx_sequence: u16,
    padding_timestamp: u32,
}

impl Default for DownlinkProbeCluster {
    fn default() -> Self {
        Self {
            target_bps: None,
            duration: Duration::ZERO,
            rtp_len_max: usize::MAX,
            ends_at: None,
            tokens_microbits: 0,
            refilled_at: None,
            sources: std::array::from_fn(|_| None),
            next_order: 0,
            rtx_sequence: 0,
            padding_timestamp: 0,
        }
    }
}

impl DownlinkProbeCluster {
    pub(crate) fn target_bps(&self) -> Option<u32> {
        self.target_bps
    }

    pub(crate) fn start(&mut self, target_bps: u32, duration: Duration) {
        assert!(target_bps > 0);
        assert!(!duration.is_zero());
        self.target_bps = Some(target_bps);
        self.duration = duration;
        self.rtp_len_max = usize::MAX;
        self.ends_at = None;
        self.tokens_microbits = 0;
        self.refilled_at = None;
    }

    pub(crate) fn start_compact(&mut self, target_bps: u32) -> Duration {
        let duration = Duration::from_micros(cluster::cluster_duration_for_packet_us(
            target_bps,
            COMPACT_PROBE_WIRE_BYTES as u64,
        ));
        self.start(target_bps, duration);
        self.rtp_len_max = COMPACT_PROBE_WIRE_BYTES - DOWNLINK_DATAGRAM_OVERHEAD_BYTES;
        duration
    }

    pub(crate) fn awaiting_first_drive(&self) -> bool {
        self.target_bps.is_some() && self.ends_at.is_none()
    }

    fn begin_on_first_drive(&mut self, now: Instant) {
        if !self.awaiting_first_drive() {
            return;
        }
        self.ends_at = Some(
            now.checked_add(self.duration)
                .expect("a probe cluster end fits the monotonic clock"),
        );
        self.refilled_at = Some(now);
    }

    pub(crate) fn stop(&mut self) {
        self.target_bps = None;
        self.duration = Duration::ZERO;
        self.ends_at = None;
        self.tokens_microbits = 0;
        self.refilled_at = None;
    }

    fn expire(&mut self, now: Instant) {
        if self.ends_at.is_some_and(|ends_at| now >= ends_at) {
            self.stop();
        }
    }

    pub(crate) fn charge(&mut self, packet_bytes: usize, now: Instant) {
        self.expire(now);
        let Some(target_bps) = self.target_bps else {
            return;
        };
        if self.awaiting_first_drive() {
            return;
        }
        self.refill(now);
        self.tokens_microbits =
            (self.tokens_microbits - microbits(packet_bytes)).max(-burst_microbits(target_bps));
    }

    pub(crate) fn remember(&mut self, source: DownlinkProbeSource, now: Instant) {
        let order = self.next_order;
        self.next_order = order.wrapping_add(1);
        let slot = self
            .sources
            .iter()
            .position(Option::is_none)
            .or_else(|| {
                self.sources
                    .iter()
                    .enumerate()
                    .filter_map(|(index, slot)| slot.as_ref().map(|remembered| (index, remembered)))
                    .min_by_key(|(_, remembered)| remembered.order)
                    .map(|(index, _)| index)
            })
            .expect("a probe source slot exists");
        self.sources[slot] = Some(RememberedProbeSource {
            source,
            sent_at: now,
            uses: 0,
            order,
        });
    }

    pub(crate) fn next_probe(
        &mut self,
        now: Instant,
        datagram_rtp_len_max: usize,
    ) -> DownlinkProbeDecision {
        self.expire(now);
        let Some(target_bps) = self.target_bps else {
            return DownlinkProbeDecision::Idle;
        };
        self.begin_on_first_drive(now);
        self.refill(now);
        if self.tokens_microbits <= 0 {
            let missing = u128::try_from(1 - self.tokens_microbits)
                .expect("missing probe credit is positive");
            let wait_us = u64::try_from(missing.div_ceil(u128::from(target_bps)))
                .unwrap_or(u64::MAX)
                .max(1);
            let due = now
                .checked_add(Duration::from_micros(wait_us))
                .expect("probe wait fits the monotonic clock");
            return DownlinkProbeDecision::Wait(due);
        }
        let slot = self.best_source(now, datagram_rtp_len_max.min(self.rtp_len_max));
        let sequence = self.rtx_sequence;
        self.rtx_sequence = sequence.wrapping_add(1);
        let Some(index) = slot else {
            return DownlinkProbeDecision::Send(DownlinkProbePacket::Padding {
                ssrc: DOWNLINK_PROBE_PADDING_SSRC,
                payload_type: RTP_PROBE_PAYLOAD_TYPE,
                sequence,
                timestamp: self.padding_timestamp,
                padding_len: u8::try_from(DOWNLINK_PROBE_PADDING_LEN_MAX)
                    .expect("padding length fits u8"),
            });
        };
        let remembered = self.sources[index]
            .as_mut()
            .expect("selected probe source exists");
        remembered.uses = remembered.uses.saturating_add(1);
        let source = &remembered.source;
        self.padding_timestamp = source.timestamp;
        DownlinkProbeDecision::Send(DownlinkProbePacket::Rtx {
            ssrc: source.rtx_ssrc,
            payload_type: source.rtx_payload_type,
            sequence,
            timestamp: source.timestamp,
            marker: source.marker,
            original_sequence: source.original_sequence,
            payload: source.payload.clone(),
            publisher_epoch: source.publisher_epoch.clone(),
            sink_media_epoch: source.sink_media_epoch.clone(),
        })
    }

    fn best_source(&mut self, now: Instant, datagram_rtp_len_max: usize) -> Option<usize> {
        let mut best: Option<(usize, u32, u64)> = None;
        for (index, slot) in self.sources.iter_mut().enumerate() {
            let Some(remembered) = slot.as_ref() else {
                continue;
            };
            let stale = now.saturating_duration_since(remembered.sent_at)
                > DOWNLINK_PROBE_SOURCE_AGE_MAX
                || !remembered.source.sendable();
            if stale {
                *slot = None;
                continue;
            }
            if remembered.source.wire_len() > datagram_rtp_len_max {
                continue;
            }
            let better = best.is_none_or(|(_, uses, order)| {
                remembered.uses < uses || (remembered.uses == uses && remembered.order > order)
            });
            if better {
                best = Some((index, remembered.uses, remembered.order));
            }
        }
        best.map(|(index, _, _)| index)
    }

    fn refill(&mut self, now: Instant) {
        let Some(target_bps) = self.target_bps else {
            return;
        };
        let Some(refilled_at) = self.refilled_at else {
            return;
        };
        if now <= refilled_at {
            return;
        }
        let elapsed_us = i128::try_from(now.duration_since(refilled_at).as_micros())
            .expect("elapsed probe time fits i128");
        self.tokens_microbits = (self.tokens_microbits + i128::from(target_bps) * elapsed_us)
            .min(burst_microbits(target_bps));
        self.refilled_at = Some(now);
    }
}

fn microbits(packet_bytes: usize) -> i128 {
    i128::try_from(packet_bytes).expect("packet length fits i128") * 8 * 1_000_000
}

fn burst_microbits(target_bps: u32) -> i128 {
    let burst_us = i128::try_from(DOWNLINK_PROBE_BURST.as_micros()).expect("probe burst fits i128");
    (i128::from(target_bps) * burst_us).max(microbits(DOWNLINK_PROBE_PACKET_BYTES_MIN))
}
