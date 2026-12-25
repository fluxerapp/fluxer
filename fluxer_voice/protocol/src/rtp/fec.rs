// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::media_contract::RTP_TRANSPORT_CC_EXTENSION_ID;
use crate::rtp::packet::RtpOneByteHeaderExtension;
use crate::time::Micros;

#[path = "fec_masks.rs"]
mod masks;

use masks::{RANDOM_FEC_MAX, RANDOM_MASKS, RANDOM_MEDIA_MAX};

pub const FEC_MEDIA_PACKETS_MAX: usize = 48;
pub const FEC_HEADER_LEN: usize = 17;
pub const FEC_RECEIVE_WINDOW: usize = 128;
pub const FEC_PENDING_MAX: usize = 32;
pub const FEC_FRAMES_MAX: usize = 6;
pub const FEC_MIN_MEDIA_PACKETS: usize = 4;
pub const FEC_LOW_RTT: Duration = Duration::from_millis(20);
pub const FEC_REPAIR_WAIT_PER_FRAME: Duration = Duration::from_millis(2);
pub const FEC_RESIDUAL_MIN: f64 = 0.01;
pub const FEC_RESIDUAL_MAX: f64 = 0.1;
pub const FEC_OVERHEAD_MAX: f64 = 0.5;
pub const FEC_LOSS_FLOOR: f64 = 0.001;
pub const FEC_LOSS_WINDOWS: usize = 10;
pub const FEC_LOSS_WINDOW: Duration = Duration::from_secs(1);
pub const FEC_LOSS_HOLD: Duration =
    Duration::from_secs(FEC_LOSS_WINDOW.as_secs() * FEC_LOSS_WINDOWS as u64);
pub const FEC_LOSS_SAMPLE_PACKETS: u64 = 100;
pub const FEC_ITEM_EXTENSIONS_LEN_MAX: usize = 51;
pub const PROTECTION_WINDOW: Duration = Duration::from_secs(1);
pub const PROTECTION_BUCKETS: usize = 10;

const FEC_MASK_LEN: usize = 6;
const FEC_MASK_BITS: u64 = (1 << (8 * FEC_MASK_LEN)) - 1;
const MARKER_BIT: u8 = 0x80;

const _: () = assert!(FEC_MEDIA_PACKETS_MAX <= 8 * FEC_MASK_LEN);
const _: () = assert!(FEC_RECEIVE_WINDOW >= 2 * FEC_MEDIA_PACKETS_MAX);
const _: () = assert!(FEC_RECEIVE_WINDOW.is_power_of_two());
const _: () = assert!(RANDOM_MEDIA_MAX <= FEC_MEDIA_PACKETS_MAX);
const _: () = assert!(RANDOM_FEC_MAX as f64 >= RANDOM_MEDIA_MAX as f64 * FEC_OVERHEAD_MAX);

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum FecError {
    #[error("FEC packet shorter than its header")]
    Truncated,
    #[error("FEC packet protects {count} media packets, outside 1..=48")]
    Count { count: usize },
    #[error("FEC mask is empty or reaches past its media count")]
    Mask,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct FecParams {
    pub loss: f64,
    pub residual: f64,
    pub frames_max: usize,
}

#[derive(Debug, Clone, Copy)]
pub struct FecMediaPacket<'a> {
    pub sequence: u16,
    pub payload_type: u8,
    pub marker: bool,
    pub timestamp: u32,
    pub extensions: Option<RtpOneByteHeaderExtension>,
    pub payload: &'a [u8],
}

#[derive(Debug, Clone, Copy)]
pub struct FecGenerated<'a> {
    pub sequence: u16,
    pub timestamp: u32,
    pub body: &'a [u8],
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FecRecovered<'a> {
    pub sequence: u16,
    pub payload_type: u8,
    pub marker: bool,
    pub timestamp: u32,
    pub extensions: Option<RtpOneByteHeaderExtension>,
    pub payload: &'a [u8],
}

fn pt_marker(payload_type: u8, marker: bool) -> u8 {
    let marker = if marker { MARKER_BIT } else { 0 };
    (payload_type & !MARKER_BIT) | marker
}

fn serial_diff(newer: u16, older: u16) -> i32 {
    i32::from(newer.wrapping_sub(older) as i16)
}

fn write_item(packet: &FecMediaPacket<'_>, out: &mut Vec<u8>) {
    out.clear();
    out.push(0);
    if let Some(set) = packet.extensions {
        for index in 0..set.extension_count() {
            let element = set
                .extension_at(index)
                .expect("a header extension index is in range");
            if element.id == RTP_TRANSPORT_CC_EXTENSION_ID {
                continue;
            }
            let len = element.value_len();
            out.push((element.id << 4) | (len as u8 - 1));
            out.extend_from_slice(element.value_slice());
        }
    }
    let extensions_len = out.len() - 1;
    assert!(extensions_len <= FEC_ITEM_EXTENSIONS_LEN_MAX);
    out[0] = extensions_len as u8;
    out.extend_from_slice(packet.payload);
}

fn read_item(item: &[u8]) -> Option<(Option<RtpOneByteHeaderExtension>, &[u8])> {
    let (&extensions_len, rest) = item.split_first()?;
    let extensions_len = usize::from(extensions_len);
    if extensions_len > FEC_ITEM_EXTENSIONS_LEN_MAX || extensions_len > rest.len() {
        return None;
    }
    let (mut elements, payload) = rest.split_at(extensions_len);
    if payload.is_empty() {
        return None;
    }
    let mut extensions: Option<RtpOneByteHeaderExtension> = None;
    while let Some((&head, tail)) = elements.split_first() {
        let id = head >> 4;
        let len = usize::from(head & 0x0F) + 1;
        if tail.len() < len {
            return None;
        }
        let element = RtpOneByteHeaderExtension::new(id, &tail[..len]).ok()?;
        extensions = Some(match extensions {
            Some(set) => set.append(element).ok()?,
            None => element,
        });
        elements = &tail[len..];
    }
    Some((extensions, payload))
}

fn xor_into(target: &mut [u8], source: &[u8]) {
    assert!(source.len() <= target.len());
    for index in 0..source.len() {
        target[index] ^= source[index];
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct RowParity {
    pt_marker: u8,
    timestamp: u32,
    length: u16,
}

fn masks_index(mask: u64, index: usize) -> bool {
    assert!(index < FEC_MEDIA_PACKETS_MAX);
    mask & (1u64 << index) != 0
}

fn row_item_len(protected: &[Protected], mask: u64) -> usize {
    assert!(protected.len() <= FEC_MEDIA_PACKETS_MAX);
    let mut item_len = 0;
    let mut covered = false;
    let mut index = 0;
    while index < protected.len() {
        if masks_index(mask, index) {
            covered = true;
            item_len = item_len.max(protected[index].item.len());
        }
        index += 1;
    }
    assert!(covered, "every FEC row protects a packet");
    item_len
}

fn row_parity(protected: &[Protected], mask: u64, parity: &mut [u8]) -> RowParity {
    assert!(protected.len() <= FEC_MEDIA_PACKETS_MAX);
    let mut row = RowParity {
        pt_marker: 0,
        timestamp: 0,
        length: 0,
    };
    let mut index = 0;
    while index < protected.len() {
        if masks_index(mask, index) {
            let packet = &protected[index];
            row.pt_marker ^= packet.pt_marker;
            row.timestamp ^= packet.timestamp;
            row.length ^= packet.item.len() as u16;
            xor_into(parity, &packet.item);
        }
        index += 1;
    }
    row
}

fn slot_holds(slots: &[Slot], sequence: u16) -> bool {
    let index = FecDecoder::slot_index(sequence);
    if index >= slots.len() {
        return false;
    }
    slots[index].sequence == Some(sequence)
}

fn row_missing(slots: &[Slot], header: &FecHeader) -> (usize, u16) {
    assert!(usize::from(header.count) <= FEC_MEDIA_PACKETS_MAX);
    let mut missing = 0;
    let mut which = 0;
    for index in 0..usize::from(header.count) {
        if !masks_index(header.mask, index) {
            continue;
        }
        let sequence = header.sn_base.wrapping_add(index as u16);
        if !slot_holds(slots, sequence) {
            missing += 1;
            which = sequence;
        }
    }
    (missing, which)
}

fn row_unxor(
    slots: &[Slot],
    header: &FecHeader,
    sequence: u16,
    scratch: &mut [u8],
) -> Option<RowParity> {
    assert!(usize::from(header.count) <= FEC_MEDIA_PACKETS_MAX);
    let mut row = RowParity {
        pt_marker: header.pt_marker,
        timestamp: header.timestamp,
        length: header.length,
    };
    for index in 0..usize::from(header.count) {
        if !masks_index(header.mask, index) {
            continue;
        }
        let other = header.sn_base.wrapping_add(index as u16);
        if other == sequence {
            continue;
        }
        let slot = &slots[FecDecoder::slot_index(other)];
        if slot.item.len() > scratch.len() {
            return None;
        }
        row.pt_marker ^= slot.pt_marker;
        row.timestamp ^= slot.timestamp;
        row.length ^= slot.item.len() as u16;
        xor_into(scratch, &slot.item);
    }
    Some(row)
}

fn row_mask(count: usize, fec_count: usize, row: usize) -> u64 {
    assert!(row < fec_count && fec_count <= count && count <= FEC_MEDIA_PACKETS_MAX);
    if count <= RANDOM_MEDIA_MAX {
        assert!(fec_count <= RANDOM_FEC_MAX);
        return u64::from(RANDOM_MASKS[count - 1][fec_count - 1][row]);
    }
    (0..count)
        .filter(|column| column % fec_count == row)
        .fold(0u64, |mask, column| mask | (1 << column))
}

fn row_recovers(packets: usize, loss: f64) -> f64 {
    let n = packets as f64 + 1.0;
    let keep = 1.0 - loss;
    keep.powf(n) + n * loss * keep.powf(n - 1.0)
}

fn residual(count: usize, fec_count: usize, loss: f64) -> f64 {
    if fec_count == 0 {
        return 1.0 - (1.0 - loss).powi(count as i32);
    }
    if count <= RANDOM_MEDIA_MAX {
        let packets = count + fec_count;
        return RANDOM_FAILURES[count - 1][fec_count - 1][..=packets]
            .iter()
            .enumerate()
            .map(|(lost, &patterns)| {
                f64::from(patterns)
                    * loss.powi(lost as i32)
                    * (1.0 - loss).powi((packets - lost) as i32)
            })
            .sum();
    }
    let base = count / fec_count;
    let longer = count % fec_count;
    let recovered = row_recovers(base + 1, loss).powi(longer as i32)
        * row_recovers(base, loss).powi((fec_count - longer) as i32);
    1.0 - recovered
}

const RANDOM_FAILURES: [[[u16; RANDOM_MEDIA_MAX + RANDOM_FEC_MAX + 1]; RANDOM_FEC_MAX];
    RANDOM_MEDIA_MAX] = [
    [
        [0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
    ],
    [
        [0, 0, 3, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 1, 4, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
    ],
    [
        [0, 0, 6, 4, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 2, 10, 5, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 4, 15, 6, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
    ],
    [
        [0, 0, 10, 10, 5, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 4, 20, 15, 6, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 1, 11, 35, 21, 7, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 4, 25, 56, 28, 8, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
    ],
    [
        [0, 0, 15, 20, 15, 6, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 6, 35, 35, 21, 7, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 2, 21, 70, 56, 28, 8, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 0, 7, 51, 126, 84, 36, 9, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [
            0, 0, 0, 5, 40, 131, 210, 120, 45, 10, 1, 0, 0, 0, 0, 0, 0, 0, 0,
        ],
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
    ],
    [
        [0, 0, 21, 35, 35, 21, 7, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [0, 0, 9, 56, 70, 56, 28, 8, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [
            0, 0, 3, 34, 126, 126, 84, 36, 9, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 0, 10, 85, 252, 210, 120, 45, 10, 1, 0, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 0, 6, 58, 235, 462, 330, 165, 55, 11, 1, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 0, 3, 34, 179, 520, 792, 495, 220, 66, 12, 1, 0, 0, 0, 0, 0, 0,
        ],
    ],
    [
        [0, 0, 28, 56, 70, 56, 28, 8, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        [
            0, 0, 12, 84, 126, 126, 84, 36, 9, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 5, 55, 210, 252, 210, 120, 45, 10, 1, 0, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 1, 22, 155, 462, 462, 330, 165, 55, 11, 1, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 0, 9, 97, 432, 924, 792, 495, 220, 66, 12, 1, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 0, 4, 49, 285, 954, 1716, 1287, 715, 286, 78, 13, 1, 0, 0, 0, 0, 0,
        ],
    ],
    [
        [
            0, 0, 36, 84, 126, 126, 84, 36, 9, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 16, 120, 210, 252, 210, 120, 45, 10, 1, 0, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 7, 81, 330, 462, 462, 330, 165, 55, 11, 1, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 2, 37, 255, 792, 924, 792, 495, 220, 66, 12, 1, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 0, 12, 143, 711, 1716, 1716, 1287, 715, 286, 78, 13, 1, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 0, 8, 103, 590, 1900, 3432, 3003, 2002, 1001, 364, 91, 14, 1, 0, 0, 0, 0,
        ],
    ],
    [
        [
            0, 0, 45, 120, 210, 252, 210, 120, 45, 10, 1, 0, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 20, 165, 330, 462, 462, 330, 165, 55, 11, 1, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 13, 130, 495, 792, 924, 792, 495, 220, 66, 12, 1, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 5, 72, 434, 1287, 1716, 1716, 1287, 715, 286, 78, 13, 1, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 2, 38, 303, 1290, 3003, 3432, 3003, 2002, 1001, 364, 91, 14, 1, 0, 0, 0, 0,
        ],
        [
            0, 0, 0, 7, 110, 777, 3040, 6435, 6435, 5005, 3003, 1365, 455, 105, 15, 1, 0, 0, 0,
        ],
    ],
    [
        [
            0, 0, 55, 165, 330, 462, 462, 330, 165, 55, 11, 1, 0, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 25, 220, 495, 792, 924, 792, 495, 220, 66, 12, 1, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 15, 171, 715, 1287, 1716, 1716, 1287, 715, 286, 78, 13, 1, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 4, 76, 569, 2002, 3003, 3432, 3003, 2002, 1001, 364, 91, 14, 1, 0, 0, 0, 0,
        ],
        [
            0, 0, 1, 32, 342, 1815, 5005, 6435, 6435, 5005, 3003, 1365, 455, 105, 15, 1, 0, 0, 0,
        ],
        [
            0, 0, 0, 13, 202, 1392, 5320, 11440, 12870, 11440, 8008, 4368, 1820, 560, 120, 16, 1,
            0, 0,
        ],
    ],
    [
        [
            0, 0, 66, 220, 495, 792, 924, 792, 495, 220, 66, 12, 1, 0, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 23, 286, 715, 1287, 1716, 1716, 1287, 715, 286, 78, 13, 1, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 9, 163, 1001, 2002, 3003, 3432, 3003, 2002, 1001, 364, 91, 14, 1, 0, 0, 0, 0,
        ],
        [
            0, 0, 4, 86, 743, 3003, 5005, 6435, 6435, 5005, 3003, 1365, 455, 105, 15, 1, 0, 0, 0,
        ],
        [
            0, 0, 5, 83, 647, 2976, 8008, 11440, 12870, 11440, 8008, 4368, 1820, 560, 120, 16, 1,
            0, 0,
        ],
        [
            0, 0, 0, 13, 231, 1814, 7979, 19448, 24310, 24310, 19448, 12376, 6188, 2380, 680, 136,
            17, 1, 0,
        ],
    ],
    [
        [
            0, 0, 78, 286, 715, 1287, 1716, 1716, 1287, 715, 286, 78, 13, 1, 0, 0, 0, 0, 0,
        ],
        [
            0, 0, 31, 364, 1001, 2002, 3003, 3432, 3003, 2002, 1001, 364, 91, 14, 1, 0, 0, 0, 0,
        ],
        [
            0, 0, 13, 220, 1365, 3003, 5005, 6435, 6435, 5005, 3003, 1365, 455, 105, 15, 1, 0, 0, 0,
        ],
        [
            0, 0, 6, 125, 1061, 4368, 8008, 11440, 12870, 11440, 8008, 4368, 1820, 560, 120, 16, 1,
            0, 0,
        ],
        [
            0, 0, 4, 83, 777, 4129, 12376, 19448, 24310, 24310, 19448, 12376, 6188, 2380, 680, 136,
            17, 1, 0,
        ],
        [
            0, 0, 1, 35, 448, 3104, 12932, 31824, 43758, 48620, 43758, 31824, 18564, 8568, 3060,
            816, 153, 18, 1,
        ],
    ],
];

#[must_use]
pub fn fec_packet_count(count: usize, loss: f64, target: f64) -> usize {
    if count == 0 || loss < FEC_LOSS_FLOOR {
        return 0;
    }
    let loss = loss.min(0.5);
    if residual(count, 0, loss) <= target {
        return 0;
    }
    let most = ((count as f64 * FEC_OVERHEAD_MAX).ceil() as usize).clamp(1, count);
    if let Some(enough) = (1..=most).find(|&m| residual(count, m, loss) <= target) {
        return enough;
    }
    let floor = residual(count, most, loss) * 1.1;
    (1..=most)
        .find(|&m| residual(count, m, loss) <= floor)
        .unwrap_or(most)
}

#[derive(Default)]
struct Protected {
    sequence: u16,
    pt_marker: u8,
    timestamp: u32,
    item: Vec<u8>,
}

pub struct FecEncoder {
    protected: Vec<Protected>,
    len: usize,
    frames: usize,
    params: Option<FecParams>,
    pending: Option<FecParams>,
    sequence: u16,
    body: Vec<u8>,
}

impl Default for FecEncoder {
    fn default() -> Self {
        Self::new()
    }
}

impl FecEncoder {
    #[must_use]
    pub fn new() -> Self {
        Self {
            protected: Vec::new(),
            len: 0,
            frames: 0,
            params: None,
            pending: None,
            sequence: 0,
            body: Vec::new(),
        }
    }

    pub fn set_params(&mut self, params: Option<FecParams>) {
        self.pending = params;
    }

    pub fn reset(&mut self) {
        self.len = 0;
        self.frames = 0;
        self.params = None;
    }

    pub fn push(&mut self, packet: &FecMediaPacket<'_>, out: &mut impl FnMut(FecGenerated<'_>)) {
        if self.len > 0 {
            let last = self.protected[self.len - 1].sequence;
            if packet.sequence != last.wrapping_add(1) {
                self.reset();
            }
        }
        if self.len == 0 {
            self.params = self.pending;
        }
        let Some(params) = self.params else {
            return;
        };
        if self.protected.len() == self.len {
            self.protected.push(Protected::default());
        }
        let slot = &mut self.protected[self.len];
        slot.sequence = packet.sequence;
        slot.pt_marker = pt_marker(packet.payload_type, packet.marker);
        slot.timestamp = packet.timestamp;
        write_item(packet, &mut slot.item);
        self.len += 1;
        if packet.marker {
            self.frames += 1;
        }
        let full = self.len == FEC_MEDIA_PACKETS_MAX;
        let frame_ready = packet.marker
            && (self.frames >= params.frames_max.clamp(1, FEC_FRAMES_MAX)
                || self.len >= FEC_MIN_MEDIA_PACKETS);
        if full || frame_ready {
            self.generate(params, out);
            self.reset();
        }
    }

    fn generate(&mut self, params: FecParams, out: &mut impl FnMut(FecGenerated<'_>)) {
        let count = self.len;
        let fec_count = fec_packet_count(count, params.loss, params.residual);
        if fec_count == 0 {
            return;
        }
        let sn_base = self.protected[0].sequence;
        let timestamp = self.protected[count - 1].timestamp;
        let protected = &self.protected[..count];
        for mask in (0..fec_count).map(|row| row_mask(count, fec_count, row)) {
            let item_len = row_item_len(protected, mask);
            self.body.clear();
            self.body.resize(FEC_HEADER_LEN + item_len, 0);
            let row = row_parity(protected, mask, &mut self.body[FEC_HEADER_LEN..]);
            write_header(
                &mut self.body,
                FecHeader {
                    sn_base,
                    count: count as u8,
                    mask,
                    pt_marker: row.pt_marker,
                    timestamp: row.timestamp,
                    length: row.length,
                },
            );
            out(FecGenerated {
                sequence: self.sequence,
                timestamp,
                body: &self.body,
            });
            self.sequence = self.sequence.wrapping_add(1);
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct FecHeader {
    sn_base: u16,
    count: u8,
    mask: u64,
    pt_marker: u8,
    timestamp: u32,
    length: u16,
}

fn write_header(body: &mut [u8], header: FecHeader) {
    body[0..2].copy_from_slice(&header.sn_base.to_be_bytes());
    body[2] = header.count;
    body[3] = 0;
    body[4..10].copy_from_slice(&header.mask.to_be_bytes()[8 - FEC_MASK_LEN..]);
    body[10] = header.pt_marker;
    body[11..15].copy_from_slice(&header.timestamp.to_be_bytes());
    body[15..17].copy_from_slice(&header.length.to_be_bytes());
}

fn read_header(body: &[u8]) -> Result<FecHeader, FecError> {
    if body.len() <= FEC_HEADER_LEN {
        return Err(FecError::Truncated);
    }
    let count = usize::from(body[2]);
    if count == 0 || count > FEC_MEDIA_PACKETS_MAX {
        return Err(FecError::Count { count });
    }
    let mut mask_bytes = [0u8; 8];
    mask_bytes[8 - FEC_MASK_LEN..].copy_from_slice(&body[4..10]);
    let mask = u64::from_be_bytes(mask_bytes) & FEC_MASK_BITS;
    if mask == 0 || mask >> count != 0 {
        return Err(FecError::Mask);
    }
    Ok(FecHeader {
        sn_base: u16::from_be_bytes([body[0], body[1]]),
        count: body[2],
        mask,
        pt_marker: body[10],
        timestamp: u32::from_be_bytes([body[11], body[12], body[13], body[14]]),
        length: u16::from_be_bytes([body[15], body[16]]),
    })
}

#[derive(Default)]
struct Slot {
    sequence: Option<u16>,
    pt_marker: u8,
    timestamp: u32,
    item: Vec<u8>,
}

struct PendingFec {
    header: FecHeader,
    body: Vec<u8>,
}

pub struct FecDecoder {
    slots: Vec<Slot>,
    newest: Option<u16>,
    pending: Vec<PendingFec>,
    spare: Vec<Vec<u8>>,
    scratch: Vec<u8>,
    recovered: u64,
}

impl Default for FecDecoder {
    fn default() -> Self {
        Self::new()
    }
}

impl FecDecoder {
    #[must_use]
    pub fn new() -> Self {
        Self {
            slots: Vec::new(),
            newest: None,
            pending: Vec::new(),
            spare: Vec::new(),
            scratch: Vec::new(),
            recovered: 0,
        }
    }

    #[must_use]
    pub fn recovered(&self) -> u64 {
        self.recovered
    }

    pub fn clear(&mut self) {
        for slot in &mut self.slots {
            slot.sequence = None;
        }
        self.newest = None;
        while let Some(pending) = self.pending.pop() {
            self.spare.push(pending.body);
        }
    }

    fn slot_index(sequence: u16) -> usize {
        usize::from(sequence) % FEC_RECEIVE_WINDOW
    }

    fn holds(&self, sequence: u16) -> bool {
        slot_holds(&self.slots, sequence)
    }

    fn in_window(&self, sequence: u16) -> bool {
        self.newest
            .is_none_or(|newest| serial_diff(newest, sequence) < FEC_RECEIVE_WINDOW as i32)
    }

    fn store(&mut self, packet: &FecMediaPacket<'_>) -> bool {
        if !self.in_window(packet.sequence) || self.holds(packet.sequence) {
            return false;
        }
        if self.slots.is_empty() {
            self.slots.resize_with(FEC_RECEIVE_WINDOW, Slot::default);
        }
        if self
            .newest
            .is_none_or(|newest| serial_diff(packet.sequence, newest) > 0)
        {
            self.newest = Some(packet.sequence);
        }
        let slot = &mut self.slots[Self::slot_index(packet.sequence)];
        slot.sequence = Some(packet.sequence);
        slot.pt_marker = pt_marker(packet.payload_type, packet.marker);
        slot.timestamp = packet.timestamp;
        write_item(packet, &mut slot.item);
        true
    }

    pub fn on_media(
        &mut self,
        packet: &FecMediaPacket<'_>,
        out: &mut impl FnMut(FecRecovered<'_>),
    ) {
        if !self.store(packet) {
            return;
        }
        if self.pending.is_empty() {
            return;
        }
        self.recover(out);
    }

    pub fn on_fec(
        &mut self,
        body: &[u8],
        out: &mut impl FnMut(FecRecovered<'_>),
    ) -> Result<(), FecError> {
        let header = read_header(body)?;
        let last = header.sn_base.wrapping_add(u16::from(header.count) - 1);
        if self
            .newest
            .is_some_and(|newest| serial_diff(newest, last) >= FEC_RECEIVE_WINDOW as i32)
        {
            return Ok(());
        }
        if self.pending.len() == FEC_PENDING_MAX {
            let oldest = self.pending.remove(0);
            self.spare.push(oldest.body);
        }
        let mut stored = self.spare.pop().unwrap_or_default();
        stored.clear();
        stored.extend_from_slice(&body[FEC_HEADER_LEN..]);
        self.pending.push(PendingFec {
            header,
            body: stored,
        });
        self.recover(out);
        Ok(())
    }

    fn expired(&self, header: &FecHeader) -> bool {
        let Some(newest) = self.newest else {
            return false;
        };
        serial_diff(newest, header.sn_base) >= FEC_RECEIVE_WINDOW as i32
    }

    fn recover(&mut self, out: &mut impl FnMut(FecRecovered<'_>)) {
        loop {
            let mut progressed = false;
            let mut index = 0;
            while index < self.pending.len() {
                let header = self.pending[index].header;
                if self.expired(&header) {
                    let done = self.pending.remove(index);
                    self.spare.push(done.body);
                    continue;
                }
                let (missing, sequence) = row_missing(&self.slots, &header);
                if missing == 0 {
                    let done = self.pending.remove(index);
                    self.spare.push(done.body);
                    continue;
                }
                if missing > 1 || !self.in_window(sequence) {
                    index += 1;
                    continue;
                }
                let done = self.pending.remove(index);
                if self.rebuild(&done, sequence, out) {
                    progressed = true;
                }
                self.spare.push(done.body);
            }
            if !progressed {
                return;
            }
        }
    }

    fn rebuild(
        &mut self,
        fec: &PendingFec,
        sequence: u16,
        out: &mut impl FnMut(FecRecovered<'_>),
    ) -> bool {
        self.scratch.clear();
        self.scratch.extend_from_slice(&fec.body);
        let Some(row) = row_unxor(&self.slots, &fec.header, sequence, &mut self.scratch) else {
            return false;
        };
        let RowParity {
            pt_marker,
            timestamp,
            length,
        } = row;
        let length = usize::from(length);
        if length == 0 || length > self.scratch.len() {
            return false;
        }
        if read_item(&self.scratch[..length]).is_none() {
            return false;
        }
        self.scratch.truncate(length);
        if self.slots.is_empty() {
            self.slots.resize_with(FEC_RECEIVE_WINDOW, Slot::default);
        }
        if self
            .newest
            .is_none_or(|newest| serial_diff(sequence, newest) > 0)
        {
            self.newest = Some(sequence);
        }
        let slot = &mut self.slots[Self::slot_index(sequence)];
        std::mem::swap(&mut slot.item, &mut self.scratch);
        slot.sequence = Some(sequence);
        slot.pt_marker = pt_marker;
        slot.timestamp = timestamp;
        let (extensions, payload) =
            read_item(&slot.item).expect("a recovered item was checked before it was stored");
        self.recovered += 1;
        out(FecRecovered {
            sequence,
            payload_type: pt_marker & !MARKER_BIT,
            marker: pt_marker & MARKER_BIT != 0,
            timestamp,
            extensions,
            payload,
        });
        true
    }
}

#[derive(Debug, Clone, Default)]
pub struct FecController {
    window: Option<(Micros, u64, u64)>,
    peaks: [(u64, f64); FEC_LOSS_WINDOWS],
    rtt: Option<Duration>,
}

impl FecController {
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn set_round_trip_time(&mut self, rtt: Option<Duration>) {
        self.rtt = rtt;
    }

    pub fn observe_packets(&mut self, lost: u64, received: u64, now: Micros) {
        let (started, window_lost, window_received) = self.window.get_or_insert((now, 0, 0));
        *window_lost += lost;
        *window_received += received;
        let elapsed = now
            .checked_duration_since(*started)
            .unwrap_or(Duration::ZERO);
        if elapsed < FEC_LOSS_WINDOW {
            return;
        }
        let total = *window_lost + *window_received;
        let sample = if total == 0 {
            0.0
        } else {
            *window_lost as f64 / total as f64
        };
        self.window = Some((now, 0, 0));
        let window = now.0 / FEC_LOSS_WINDOW.as_micros() as u64;
        let slot = &mut self.peaks[(window % FEC_LOSS_WINDOWS as u64) as usize];
        if slot.0 != window {
            *slot = (window, 0.0);
        }
        slot.1 = slot.1.max(sample);
    }

    #[must_use]
    pub fn loss(&self, now: Micros) -> f64 {
        let window = now.0 / FEC_LOSS_WINDOW.as_micros() as u64;
        let closed = self
            .peaks
            .iter()
            .filter(|(at, _)| *at <= window && window - *at < FEC_LOSS_WINDOWS as u64)
            .map(|(_, loss)| *loss)
            .fold(0.0, f64::max);
        let open = self
            .window
            .filter(|(started, _, _)| {
                now.checked_duration_since(*started)
                    .unwrap_or(Duration::ZERO)
                    < FEC_LOSS_HOLD
            })
            .map_or(0.0, |(_, lost, received)| {
                lost as f64 / (lost + received).max(FEC_LOSS_SAMPLE_PACKETS) as f64
            });
        closed.max(open)
    }

    #[must_use]
    pub fn params(&self, frame_rate: f64, now: Micros) -> Option<FecParams> {
        let rtt = self.rtt?;
        if rtt < FEC_LOW_RTT {
            return None;
        }
        let loss = self.loss(now);
        if loss < FEC_LOSS_FLOOR {
            return None;
        }
        let frames = (frame_rate.max(1.0) * rtt.as_secs_f64()).floor() as usize;
        let residual = (FEC_REPAIR_WAIT_PER_FRAME.as_secs_f64() / rtt.as_secs_f64())
            .clamp(FEC_RESIDUAL_MIN, FEC_RESIDUAL_MAX);
        Some(FecParams {
            loss,
            residual,
            frames_max: frames.clamp(1, FEC_FRAMES_MAX),
        })
    }
}

#[derive(Debug, Clone, Copy, Default)]
struct ProtectionBucket {
    index: u64,
    protection_bytes: u64,
    total_bytes: u64,
}

#[derive(Debug, Clone, Default)]
pub struct ProtectionMeter {
    buckets: [ProtectionBucket; PROTECTION_BUCKETS],
    current: Option<u64>,
}

impl ProtectionMeter {
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    fn bucket_index(now: Micros) -> u64 {
        let bucket_us = PROTECTION_WINDOW.as_micros() as u64 / PROTECTION_BUCKETS as u64;
        now.0 / bucket_us
    }

    pub fn on_sent(&mut self, protection: bool, len: usize, now: Micros) -> Option<f64> {
        let index = Self::bucket_index(now);
        if self
            .current
            .is_some_and(|current| index + PROTECTION_BUCKETS as u64 <= current)
        {
            return None;
        }
        let started = self.current.is_none_or(|current| index > current);
        let share = started.then(|| self.share_before(index));
        if started {
            self.current = Some(index);
        }
        let slot = &mut self.buckets[(index % PROTECTION_BUCKETS as u64) as usize];
        if slot.index != index {
            *slot = ProtectionBucket {
                index,
                ..ProtectionBucket::default()
            };
        }
        slot.total_bytes += len as u64;
        if protection {
            slot.protection_bytes += len as u64;
        }
        share
    }

    #[must_use]
    pub fn idle(&self, now: Micros) -> bool {
        self.current
            .is_some_and(|current| Self::bucket_index(now) >= current + PROTECTION_BUCKETS as u64)
    }

    fn share_before(&self, index: u64) -> f64 {
        let oldest = index.saturating_sub(PROTECTION_BUCKETS as u64);
        let (protection, total) = self
            .buckets
            .iter()
            .filter(|bucket| {
                bucket.total_bytes > 0 && bucket.index >= oldest && bucket.index < index
            })
            .fold((0, 0), |(protection, total), bucket| {
                (
                    protection + bucket.protection_bytes,
                    total + bucket.total_bytes,
                )
            });
        if total == 0 {
            return 0.0;
        }
        (protection as f64 / total as f64).min(FEC_OVERHEAD_MAX)
    }
}
