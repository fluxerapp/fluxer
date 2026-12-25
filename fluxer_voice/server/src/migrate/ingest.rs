// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{HashMap, VecDeque};
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Instant;

use bytes::Bytes;
use fluxer_voice_protocol::link::datagram::LinkDatagramKind;
use fluxer_voice_protocol::link::room::DedupeWindow;
use fluxer_voice_protocol::media_contract::VOICE_KEYFRAME_STREAM_PACKETS_MAX;

use super::dedupe::{UnionCounters, UnionIngest, UnionVerdict};

pub const ALTERNATES_QUEUED_MAX: usize = 1_024;
const RTP_HEADER_BYTES: usize = 12;

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum AlternateSend {
    Datagram {
        decider: Arc<str>,
        kind: LinkDatagramKind,
        packet: Bytes,
    },
    Keyframe {
        decider: Arc<str>,
        ssrc: u32,
        group_id: u32,
        packets: Vec<Bytes>,
    },
}

#[derive(Debug)]
struct ReliableGroup {
    decider: Arc<str>,
    group_id: u32,
    packets: Vec<Bytes>,
}

fn rtp_marker_and_timestamp(packet: &[u8]) -> Option<(bool, u32)> {
    if packet.len() < RTP_HEADER_BYTES {
        return None;
    }
    Some((
        packet[1] & 0x80 != 0,
        u32::from_be_bytes([packet[4], packet[5], packet[6], packet[7]]),
    ))
}

fn rtp_ssrc(packet: &[u8]) -> Option<u32> {
    let bytes = packet.get(8..RTP_HEADER_BYTES)?;
    Some(u32::from_be_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]))
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct AlternateCopy {
    pub decider: Arc<str>,
    pub kind: LinkDatagramKind,
    pub reliable: bool,
    pub packet: Bytes,
}

#[derive(Clone, Copy, Debug)]
pub struct SpanPacket<'a> {
    pub ssrc: u32,
    pub sequence: u16,
    pub rtx: bool,
    pub reliable: bool,
    pub packet: &'a Bytes,
}

#[derive(Debug)]
pub struct SpanIngest {
    union: UnionIngest,
    alternates: VecDeque<AlternateCopy>,
    alternates_dropped: u64,
    reliable: HashMap<u32, ReliableGroup>,
    origin: SpanOrigin,
    spanned_channels: Arc<AtomicUsize>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SpanOrigin {
    Local,
    LinkCopy,
    Alternate,
}

impl SpanIngest {
    pub fn new(spanned_channels: Arc<AtomicUsize>) -> Self {
        spanned_channels.fetch_add(1, Ordering::Relaxed);
        Self {
            spanned_channels,
            union: UnionIngest::new(),
            alternates: VecDeque::new(),
            alternates_dropped: 0,
            reliable: HashMap::new(),
            origin: SpanOrigin::Local,
        }
    }

    pub fn link_origin(&self) -> bool {
        self.origin == SpanOrigin::LinkCopy
    }

    pub fn relayed(&self) -> bool {
        self.origin != SpanOrigin::Local
    }

    pub fn set_origin(&mut self, origin: SpanOrigin) {
        self.origin = origin;
    }

    pub fn counters(&self) -> UnionCounters {
        self.union.counters()
    }

    pub const fn alternates_dropped(&self) -> u64 {
        self.alternates_dropped
    }

    pub fn defer_to(&mut self, ssrc: u32, decider: Arc<str>) -> Option<DedupeWindow> {
        self.union.defer_to(ssrc, decider)
    }

    pub fn take_decision(&mut self, window: Option<&DedupeWindow>, ssrc: u32) {
        self.union.take_decision(window, ssrc);
        self.reliable.remove(&ssrc);
    }

    pub fn decider_for(&self, ssrc: u32) -> Option<&Arc<str>> {
        self.union.decider_for(ssrc)
    }

    pub fn forget(&mut self, ssrc: u32) {
        self.union.forget(ssrc);
        self.reliable.remove(&ssrc);
    }

    pub fn admit(&mut self, packet: SpanPacket<'_>, now: Instant) -> UnionVerdict {
        if packet.rtx && self.union.decider_for(packet.ssrc).is_none() {
            return UnionVerdict::Forward;
        }
        let verdict = self.union.admit(packet.ssrc, packet.sequence, now);
        if verdict == UnionVerdict::Alternate {
            let decider = Arc::clone(
                self.union
                    .decider_for(packet.ssrc)
                    .expect("an alternate ssrc has a decider"),
            );
            if self.alternates.len() >= ALTERNATES_QUEUED_MAX {
                self.alternates.pop_front();
                self.alternates_dropped += 1;
            }
            self.alternates.push_back(AlternateCopy {
                decider,
                kind: if packet.rtx {
                    LinkDatagramKind::Rtx
                } else {
                    LinkDatagramKind::Media
                },
                reliable: packet.reliable,
                packet: packet.packet.clone(),
            });
        }
        verdict
    }

    pub fn take_sends(&mut self) -> Vec<AlternateSend> {
        let mut sends = Vec::with_capacity(self.alternates.len());
        while let Some(copy) = self.alternates.pop_front() {
            if !copy.reliable || copy.kind != LinkDatagramKind::Media {
                sends.push(AlternateSend::Datagram {
                    decider: copy.decider,
                    kind: copy.kind,
                    packet: copy.packet,
                });
                continue;
            }
            self.gather_reliable(copy, &mut sends);
        }
        sends
    }

    fn gather_reliable(&mut self, copy: AlternateCopy, sends: &mut Vec<AlternateSend>) {
        let (Some((marker, timestamp)), Some(ssrc)) = (
            rtp_marker_and_timestamp(&copy.packet),
            rtp_ssrc(&copy.packet),
        ) else {
            sends.push(AlternateSend::Datagram {
                decider: copy.decider,
                kind: copy.kind,
                packet: copy.packet,
            });
            return;
        };
        let stale = self
            .reliable
            .get(&ssrc)
            .is_some_and(|group| group.group_id != timestamp || group.decider != copy.decider);
        if stale {
            Self::flush_group(
                self.reliable.remove(&ssrc).expect("a stale group exists"),
                sends,
            );
        }
        let group = self.reliable.entry(ssrc).or_insert_with(|| ReliableGroup {
            decider: Arc::clone(&copy.decider),
            group_id: timestamp,
            packets: Vec::new(),
        });
        group.packets.push(copy.packet);
        if group.packets.len() >= VOICE_KEYFRAME_STREAM_PACKETS_MAX {
            Self::flush_group(
                self.reliable.remove(&ssrc).expect("a full group exists"),
                sends,
            );
            return;
        }
        if marker {
            let group = self.reliable.remove(&ssrc).expect("a marked group exists");
            sends.push(AlternateSend::Keyframe {
                decider: group.decider,
                ssrc,
                group_id: group.group_id,
                packets: group.packets,
            });
        }
    }

    fn flush_group(group: ReliableGroup, sends: &mut Vec<AlternateSend>) {
        for packet in group.packets {
            sends.push(AlternateSend::Datagram {
                decider: Arc::clone(&group.decider),
                kind: LinkDatagramKind::Media,
                packet,
            });
        }
    }
}

impl Drop for SpanIngest {
    fn drop(&mut self) {
        let previous = self.spanned_channels.fetch_sub(1, Ordering::Relaxed);
        assert!(previous > 0);
    }
}

pub fn rtx_original_sequence(payload: &[u8]) -> Option<u16> {
    let bytes = payload.get(..2)?;
    Some(u16::from_be_bytes([bytes[0], bytes[1]]))
}
