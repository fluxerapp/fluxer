// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    MEDIA_DATAGRAM_LEN_MAX, RTP_RETRANSMIT_CACHE_CAP, RTX_TRACKED_SSRC_MAX,
};
use crate::video_rtp::codec::PacketizedVideoPayload;
use bytes::{BufMut, BytesMut};
use std::time::Duration;

use crate::time::Micros;

use crate::rtp::VoiceRtpError;
use crate::rtp::packet::{RtpFrame, RtpOneByteHeaderExtension, validate_rtp_payload_type};

pub const RTP_RETRANSMIT_CACHE_MAX_AGE: Duration = Duration::from_secs(1);

pub const RTP_RETRANSMIT_HISTORY_RTT_MULTIPLE: u32 = 3;

pub const RTP_RETRANSMIT_HISTORY_PACKETS_MAX: usize = 1 << 15;

const RTP_RETRANSMIT_HISTORY_PACKET_BYTES: u64 = 1_000;

const _: () = assert!(RTP_RETRANSMIT_CACHE_CAP <= RTP_RETRANSMIT_HISTORY_PACKETS_MAX);
const _: () = assert!(RTP_RETRANSMIT_CACHE_CAP.is_power_of_two());
const _: () = assert!(RTP_RETRANSMIT_HISTORY_PACKETS_MAX.is_power_of_two());
const _: () = assert!(RTP_RETRANSMIT_HISTORY_PACKETS_MAX <= 1 << 15);

#[must_use]
pub fn retransmit_history(rtt: Option<Duration>) -> Duration {
    let scaled = rtt.map_or(Duration::ZERO, |rtt| {
        rtt.saturating_mul(RTP_RETRANSMIT_HISTORY_RTT_MULTIPLE)
    });
    scaled.max(RTP_RETRANSMIT_CACHE_MAX_AGE)
}

#[must_use]
pub fn retransmit_history_packets(rate_bps: u64, history: Duration) -> usize {
    let bits = u128::from(rate_bps) * history.as_micros();
    let packets = bits.div_ceil(u128::from(RTP_RETRANSMIT_HISTORY_PACKET_BYTES) * 8 * 1_000_000);
    let packets = usize::try_from(packets).unwrap_or(usize::MAX);
    packets
        .clamp(RTP_RETRANSMIT_CACHE_CAP, RTP_RETRANSMIT_HISTORY_PACKETS_MAX)
        .next_power_of_two()
}

enum RetransmitPayload<'a> {
    Frame(&'a [u8]),
    PacketizedVideo(&'a PacketizedVideoPayload),
}

impl RetransmitPayload<'_> {
    fn len(&self) -> usize {
        match self {
            Self::Frame(payload) => payload.len(),
            Self::PacketizedVideo(payload) => payload.len(),
        }
    }

    fn copy_to_slice(self, output: &mut [u8]) {
        assert_eq!(self.len(), output.len());
        match self {
            Self::Frame(payload) => output.copy_from_slice(payload),
            Self::PacketizedVideo(payload) => payload.copy_to_slice(output),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RtxConfig {
    pub ssrc: u32,
    pub payload_type: u8,
}

impl RtxConfig {
    pub fn validate(self) -> Result<(), VoiceRtpError> {
        if self.ssrc == 0 {
            return Err(VoiceRtpError::SsrcZero);
        }
        validate_rtp_payload_type(self.payload_type)?;
        assert!(self.ssrc != 0);
        assert!(self.payload_type != 0);
        Ok(())
    }
}

pub fn validate_rtx_ssrc(media_ssrc: u32, rtx_ssrc: u32) -> Result<(), VoiceRtpError> {
    if media_ssrc == 0 || rtx_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if rtx_ssrc == media_ssrc {
        return Err(VoiceRtpError::RtxSsrcCollision { ssrc: media_ssrc });
    }
    Ok(())
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CachedRtpHeader {
    pub payload_type: u8,
    pub sequence: u16,
    pub timestamp: u32,
    pub ssrc: u32,
    pub marker: bool,
    pub header_extension: Option<RtpOneByteHeaderExtension>,
    pub payload_len: usize,
}

#[derive(Clone, Copy)]
struct RetransmitEntry {
    extended: u64,
    payload_type: u8,
    sequence: u16,
    timestamp: u32,
    marker: bool,
    header_extension: Option<RtpOneByteHeaderExtension>,
    payload_len: usize,
    stored_at: Micros,
}

impl RetransmitEntry {
    const EMPTY: Self = Self {
        extended: u64::MAX,
        payload_type: 0,
        sequence: 0,
        timestamp: 0,
        marker: false,
        header_extension: None,
        payload_len: 0,
        stored_at: Micros::ZERO,
    };

    fn is_ready(&self) -> bool {
        self.payload_len != 0
    }
}

struct SsrcRetransmitRing {
    ssrc: u32,
    last_used: u64,
    newest: Option<u64>,
    entries: Box<[RetransmitEntry]>,
    payloads: Box<[u8]>,
}

fn timestamp_after(timestamp: u32, other: u32) -> bool {
    let forward = timestamp.wrapping_sub(other);
    forward != 0 && forward < 0x8000_0000
}

fn extend_sequence(newest: Option<u64>, sequence: u16) -> u64 {
    let Some(newest) = newest else {
        return (1 << 16) + u64::from(sequence);
    };
    let forward = sequence.wrapping_sub(newest as u16);
    if forward < 0x8000 {
        newest + u64::from(forward)
    } else {
        newest.saturating_sub(u64::from(forward.wrapping_neg()))
    }
}

impl SsrcRetransmitRing {
    fn with_capacity(capacity: usize) -> Self {
        assert!(
            (RTP_RETRANSMIT_CACHE_CAP..=RTP_RETRANSMIT_HISTORY_PACKETS_MAX).contains(&capacity)
        );
        Self {
            ssrc: 0,
            last_used: 0,
            newest: None,
            entries: vec![RetransmitEntry::EMPTY; capacity].into_boxed_slice(),
            payloads: vec![0; capacity * MEDIA_DATAGRAM_LEN_MAX].into_boxed_slice(),
        }
    }

    fn capacity(&self) -> usize {
        self.entries.len()
    }

    fn reset(&mut self, ssrc: u32, last_used: u64) {
        assert!(ssrc != 0);
        self.clear();
        self.ssrc = ssrc;
        self.last_used = last_used;
    }

    fn clear(&mut self) {
        self.ssrc = 0;
        self.last_used = 0;
        self.empty();
    }

    fn empty(&mut self) {
        self.newest = None;
        self.entries.fill(RetransmitEntry::EMPTY);
    }

    fn slot(&self, extended: u64) -> usize {
        usize::try_from(extended % self.capacity() as u64).expect("a ring slot fits usize")
    }

    fn payload_range(&self, slot: usize, len: usize) -> std::ops::Range<usize> {
        assert!(len <= MEDIA_DATAGRAM_LEN_MAX);
        let start = slot * MEDIA_DATAGRAM_LEN_MAX;
        assert!(start + len <= self.payloads.len());
        start..start + len
    }

    fn write(&mut self, entry: RetransmitEntry, payload: RetransmitPayload<'_>) {
        if let Some(newest) = self.newest {
            let capacity = self.capacity() as u64;
            let newest_timestamp = self.entries[self.slot(newest)].timestamp;
            let restarted = entry.extended > newest + capacity
                || (entry.extended < newest && timestamp_after(entry.timestamp, newest_timestamp));
            if restarted {
                self.empty();
            } else if entry.extended + capacity <= newest {
                return;
            }
        }
        let slot = self.slot(entry.extended);
        let range = self.payload_range(slot, entry.payload_len);
        payload.copy_to_slice(&mut self.payloads[range]);
        self.entries[slot] = entry;
        if self.newest.is_none_or(|newest| entry.extended > newest) {
            self.newest = Some(entry.extended);
        }
    }

    fn find(&self, sequence: u16) -> Option<(usize, &RetransmitEntry)> {
        let newest = self.newest?;
        let extended = extend_sequence(Some(newest), sequence);
        if extended > newest || newest - extended >= self.capacity() as u64 {
            return None;
        }
        let slot = self.slot(extended);
        let entry = &self.entries[slot];
        (entry.is_ready() && entry.extended == extended).then_some((slot, entry))
    }

    fn resized(&self, capacity: usize) -> Self {
        let mut ring = Self::with_capacity(capacity);
        ring.ssrc = self.ssrc;
        ring.last_used = self.last_used;
        let Some(newest) = self.newest else {
            return ring;
        };
        let kept = (capacity.min(self.capacity()) as u64).min(newest + 1);
        for extended in newest + 1 - kept..=newest {
            let slot = self.slot(extended);
            let entry = self.entries[slot];
            if !entry.is_ready() || entry.extended != extended {
                continue;
            }
            let range = self.payload_range(slot, entry.payload_len);
            ring.write(entry, RetransmitPayload::Frame(&self.payloads[range]));
        }
        ring
    }
}

pub struct RtpRetransmitCache {
    rings: Vec<SsrcRetransmitRing>,
    write_order: u64,
    history: Duration,
}

impl RtpRetransmitCache {
    pub fn new() -> Self {
        let cache = Self {
            rings: Vec::with_capacity(RTX_TRACKED_SSRC_MAX),
            write_order: 0,
            history: RTP_RETRANSMIT_CACHE_MAX_AGE,
        };
        assert!(cache.rings.capacity() >= RTX_TRACKED_SSRC_MAX);
        cache
    }

    pub fn history(&self) -> Duration {
        self.history
    }

    pub fn set_history(&mut self, history: Duration) {
        self.history = history.max(RTP_RETRANSMIT_CACHE_MAX_AGE);
    }

    pub fn capacity_of(&self, ssrc: u32) -> Option<usize> {
        self.rings
            .iter()
            .find(|ring| ring.ssrc == ssrc && ssrc != 0)
            .map(SsrcRetransmitRing::capacity)
    }

    pub fn reserve(&mut self, ssrc: u32, rate_bps: u64) -> Result<usize, VoiceRtpError> {
        if ssrc == 0 {
            return Err(VoiceRtpError::SsrcZero);
        }
        let wanted = retransmit_history_packets(rate_bps, self.history);
        let write_order = self.next_write_order();
        let ring = self.ring_for_write_order(ssrc, write_order);
        let capacity = ring.capacity();
        if wanted > capacity || wanted.saturating_mul(4) < capacity {
            *ring = ring.resized(wanted);
        }
        Ok(ring.capacity())
    }

    pub fn forget(&mut self, ssrc: u32) {
        if ssrc == 0 {
            return;
        }
        if let Some(ring) = self.rings.iter_mut().find(|ring| ring.ssrc == ssrc) {
            ring.clear();
        }
    }

    pub fn store_packetized_video_payload(
        &mut self,
        frame: &RtpFrame,
        payload: &PacketizedVideoPayload,
        now: Micros,
    ) -> Result<(), VoiceRtpError> {
        self.write_ready(frame, RetransmitPayload::PacketizedVideo(payload), now)
    }

    pub fn clear(&mut self) {
        for ring in &mut self.rings {
            ring.clear();
        }
        assert!(self.rings.iter().all(|ring| ring.ssrc == 0));
    }

    pub fn empty(&mut self) {
        for ring in &mut self.rings {
            ring.empty();
        }
    }

    pub fn store_at(&mut self, frame: &RtpFrame, now: Micros) -> Result<(), VoiceRtpError> {
        self.write_ready(frame, RetransmitPayload::Frame(&frame.payload), now)
    }

    pub fn store_payload_at(
        &mut self,
        header: CachedRtpHeader,
        payload: &[u8],
        now: Micros,
    ) -> Result<(), VoiceRtpError> {
        let frame = RtpFrame {
            payload_type: header.payload_type,
            sequence: header.sequence,
            timestamp: header.timestamp,
            ssrc: header.ssrc,
            marker: header.marker,
            header_extension: header.header_extension,
            payload: bytes::Bytes::new(),
        };
        self.write_ready(&frame, RetransmitPayload::Frame(payload), now)
    }

    fn write_ready(
        &mut self,
        frame: &RtpFrame,
        payload: RetransmitPayload<'_>,
        stored_at: Micros,
    ) -> Result<(), VoiceRtpError> {
        if frame.ssrc == 0 {
            return Err(VoiceRtpError::SsrcZero);
        }
        validate_rtp_payload_type(frame.payload_type)?;
        let payload_len = payload.len();
        if payload_len == 0 {
            return Err(VoiceRtpError::EmptyPayload);
        }
        if payload_len > MEDIA_DATAGRAM_LEN_MAX {
            return Err(VoiceRtpError::PayloadTooLarge {
                len: payload_len,
                limit: MEDIA_DATAGRAM_LEN_MAX,
            });
        }
        let write_order = self.next_write_order();
        let ring = self.ring_for_write_order(frame.ssrc, write_order);
        assert_eq!(ring.ssrc, frame.ssrc);
        let extended = extend_sequence(ring.newest, frame.sequence);
        ring.write(
            RetransmitEntry {
                extended,
                payload_type: frame.payload_type,
                sequence: frame.sequence,
                timestamp: frame.timestamp,
                marker: frame.marker,
                header_extension: frame.header_extension,
                payload_len,
                stored_at,
            },
            payload,
        );
        Ok(())
    }

    fn next_write_order(&mut self) -> u64 {
        self.write_order = self
            .write_order
            .checked_add(1)
            .expect("RTP retransmit write order must not overflow");
        assert!(self.rings.len() <= RTX_TRACKED_SSRC_MAX);
        self.write_order
    }

    fn ring_for_write_order(&mut self, ssrc: u32, write_order: u64) -> &mut SsrcRetransmitRing {
        assert!(ssrc != 0);
        assert!(self.rings.len() <= RTX_TRACKED_SSRC_MAX);
        assert!(self.rings.iter().all(|ring| ring.last_used < write_order));
        if let Some(index) = self.rings.iter().position(|ring| ring.ssrc == ssrc) {
            self.rings[index].last_used = write_order;
            return &mut self.rings[index];
        }
        if let Some(index) = self.rings.iter().position(|ring| ring.ssrc == 0) {
            self.rings[index].reset(ssrc, write_order);
            return &mut self.rings[index];
        }
        if self.rings.len() < RTX_TRACKED_SSRC_MAX {
            let index = self.rings.len();
            let mut ring = SsrcRetransmitRing::with_capacity(RTP_RETRANSMIT_CACHE_CAP);
            ring.reset(ssrc, write_order);
            self.rings.push(ring);
            assert_eq!(self.rings[index].ssrc, ssrc);
            return &mut self.rings[index];
        }
        let victim = self.lru_index();
        self.rings[victim].reset(ssrc, write_order);
        &mut self.rings[victim]
    }

    fn lru_index(&self) -> usize {
        assert!(!self.rings.is_empty());
        assert_eq!(self.rings.len(), RTX_TRACKED_SSRC_MAX);
        assert!(self.rings.iter().all(|ring| ring.ssrc != 0));
        let mut victim = 0;
        for index in 1..self.rings.len() {
            if self.rings[index].last_used < self.rings[victim].last_used {
                victim = index;
            }
        }
        victim
    }

    #[doc = "Restarts the age of a stored packet when it actually leaves the pacer, so the history"]
    #[doc = "counts from the send as libwebrtc `RtpPacketHistory` does."]
    pub fn mark_sent(&mut self, media_ssrc: u32, sequence: u16, now: Micros) {
        if media_ssrc == 0 {
            return;
        }
        let Some(ring) = self.rings.iter_mut().find(|ring| ring.ssrc == media_ssrc) else {
            return;
        };
        let Some((slot, _)) = ring.find(sequence) else {
            return;
        };
        let entry = &mut ring.entries[slot];
        entry.stored_at = entry.stored_at.max(now);
    }

    pub fn copy_payload_into(
        &self,
        media_ssrc: u32,
        sequence: u16,
        now: Micros,
        out: &mut BytesMut,
    ) -> Option<CachedRtpHeader> {
        if media_ssrc == 0 {
            return None;
        }
        let ring = self.rings.iter().find(|ring| ring.ssrc == media_ssrc)?;
        let (slot, entry) = ring.find(sequence)?;
        let age = now
            .checked_duration_since(entry.stored_at)
            .expect("RTP retransmit lookup clock moved backwards");
        if age > self.history {
            return None;
        }
        assert!(entry.payload_len > 0);
        let range = ring.payload_range(slot, entry.payload_len);
        out.put_slice(&ring.payloads[range]);
        Some(CachedRtpHeader {
            payload_type: entry.payload_type,
            sequence: entry.sequence,
            timestamp: entry.timestamp,
            ssrc: media_ssrc,
            marker: entry.marker,
            header_extension: entry.header_extension,
            payload_len: entry.payload_len,
        })
    }
}

impl Default for RtpRetransmitCache {
    fn default() -> Self {
        Self::new()
    }
}
