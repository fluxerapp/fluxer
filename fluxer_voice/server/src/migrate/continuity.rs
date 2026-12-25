// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::room::{EgressMapping, IngressBoundary, RoomMessage};
use fluxer_voice_protocol::migrate::wire::{
    MoveSwitchMode, MoveSwitchTrack, VOICE_MOVE_KEYFRAME_COALESCE_MS,
};

pub const KEYFRAME_COALESCE: Duration =
    Duration::from_millis(VOICE_MOVE_KEYFRAME_COALESCE_MS as u64);
const RTP_HEADER_BYTES: usize = 12;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct IngressPacket {
    pub ext_seq: u64,
    pub timestamp: u32,
    pub marker: bool,
}

#[derive(Debug, Default)]
pub struct BoundaryPicker {
    asked: bool,
    seeded: bool,
    last: Option<IngressPacket>,
    boundary: Option<IngressBoundary>,
}

impl BoundaryPicker {
    pub fn ask(&mut self) {
        self.asked = true;
        self.seeded = self.last.is_some();
    }

    pub const fn boundary(&self) -> Option<IngressBoundary> {
        self.boundary
    }

    pub fn observe(&mut self, packet: IngressPacket) -> Option<IngressBoundary> {
        if self.boundary.is_some() {
            return None;
        }
        let starts_frame = self.last.is_some_and(|last| {
            (!self.seeded || last.ext_seq.checked_add(1) == Some(packet.ext_seq))
                && (last.marker || last.timestamp != packet.timestamp)
        });
        let newer = self.last.is_none_or(|last| packet.ext_seq > last.ext_seq);
        if newer {
            self.last = Some(packet);
            self.seeded = false;
        }
        if self.asked && newer && starts_frame {
            self.boundary = Some(IngressBoundary {
                ext_seq: packet.ext_seq,
                rtp_timestamp: packet.timestamp,
            });
            return self.boundary;
        }
        None
    }

    pub fn forwards(&self, ext_seq: u64) -> bool {
        self.boundary
            .is_none_or(|boundary| ext_seq < boundary.ext_seq)
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct EgressRewrite {
    pub egress_ssrc: u32,
    pub seq_offset: u16,
    pub timestamp_offset: u32,
}

impl EgressRewrite {
    pub fn of(mapping: &EgressMapping) -> Self {
        Self {
            egress_ssrc: mapping.egress_ssrc,
            seq_offset: mapping.seq_offset,
            timestamp_offset: mapping.timestamp_offset,
        }
    }

    pub const fn egress_seq(self, ingress_seq: u16) -> u16 {
        ingress_seq.wrapping_add(self.seq_offset)
    }

    pub fn apply(self, packet: &mut [u8]) -> bool {
        if packet.len() < RTP_HEADER_BYTES || packet[0] >> 6 != 2 {
            return false;
        }
        let seq = u16::from_be_bytes([packet[2], packet[3]]);
        let timestamp = u32::from_be_bytes([packet[4], packet[5], packet[6], packet[7]]);
        packet[2..4].copy_from_slice(&self.egress_seq(seq).to_be_bytes());
        packet[4..8].copy_from_slice(&timestamp.wrapping_add(self.timestamp_offset).to_be_bytes());
        packet[8..12].copy_from_slice(&self.egress_ssrc.to_be_bytes());
        true
    }
}

pub fn continuity_handoff(
    conn: &str,
    ssrc: u32,
    boundary: IngressBoundary,
    egress: Vec<EgressMapping>,
) -> RoomMessage {
    RoomMessage::ContinuityHandoff {
        conn: conn.to_owned(),
        ssrc,
        boundary,
        egress,
    }
}

#[derive(Debug, Eq, PartialEq)]
pub struct Takeover {
    pub track: MoveSwitchTrack,
    pub rewrites: BTreeMap<String, EgressRewrite>,
    pub keyframe: bool,
}

pub fn take_over(
    ssrc: u32,
    boundary: IngressBoundary,
    egress: &[EgressMapping],
    mover: &str,
    held_from: Option<u64>,
) -> Option<Takeover> {
    let mapping = egress.iter().find(|mapping| mapping.subscriber == mover)?;
    let rewrite = EgressRewrite::of(mapping);
    let continuous = held_from.is_some_and(|oldest| oldest <= boundary.ext_seq);
    let first_seq = if continuous {
        rewrite.egress_seq(boundary.ext_seq as u16)
    } else {
        mapping.last_egress_seq.wrapping_add(1)
    };
    Some(Takeover {
        track: MoveSwitchTrack {
            ssrc,
            first_seq,
            mode: if continuous {
                MoveSwitchMode::Continuous
            } else {
                MoveSwitchMode::Keyframe
            },
        },
        rewrites: egress
            .iter()
            .map(|mapping| (mapping.subscriber.clone(), EgressRewrite::of(mapping)))
            .collect(),
        keyframe: !continuous,
    })
}

#[derive(Debug, Default)]
pub struct KeyframeCoalescer {
    asked: BTreeMap<u32, Instant>,
}

impl KeyframeCoalescer {
    pub fn ask(&mut self, ssrc: u32, now: Instant) -> bool {
        self.asked
            .retain(|_, at| now.saturating_duration_since(*at) < KEYFRAME_COALESCE);
        if self.asked.contains_key(&ssrc) {
            return false;
        }
        self.asked.insert(ssrc, now);
        true
    }

    pub fn ask_batch(&mut self, ssrcs: impl IntoIterator<Item = u32>, now: Instant) -> Vec<u32> {
        let mut asked: Vec<u32> = ssrcs
            .into_iter()
            .filter(|ssrc| self.ask(*ssrc, now))
            .collect();
        asked.sort_unstable();
        asked.dedup();
        asked
    }
}
