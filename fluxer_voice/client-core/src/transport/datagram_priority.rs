// SPDX-License-Identifier: AGPL-3.0-or-later

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DatagramClass {
    Realtime,
    Paced,
}

pub fn next_datagram_class(realtime_queued: usize, paced_queued: usize) -> Option<DatagramClass> {
    if realtime_queued > 0 {
        Some(DatagramClass::Realtime)
    } else if paced_queued > 0 {
        Some(DatagramClass::Paced)
    } else {
        None
    }
}

pub fn paced_lendable(host_room: Option<usize>) -> bool {
    match host_room {
        None => true,
        Some(room) => room > 0,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PacedKind {
    Retransmission,
    Media,
}

pub fn next_paced_kind(
    retransmits_queued: usize,
    retransmit_paced: bool,
    media_queued: usize,
) -> Option<PacedKind> {
    if retransmits_queued > 0 && retransmit_paced {
        Some(PacedKind::Retransmission)
    } else if media_queued > 0 {
        Some(PacedKind::Media)
    } else {
        None
    }
}

pub fn retransmit_fits(window_bytes: u64, len: u64, max_bps: u32, window_micros: u64) -> bool {
    if window_bytes == 0 {
        return true;
    }
    let wanted = (u128::from(window_bytes) + u128::from(len)) * 8_000_000;
    wanted <= u128::from(max_bps) * u128::from(window_micros)
}

pub fn realtime_admits(open: bool, realtime_queued: usize, capacity: usize) -> bool {
    open && realtime_queued < capacity
}

pub fn paced_admits(
    open: bool,
    realtime_queued: usize,
    paced_queued: usize,
    capacity: usize,
    host_room: Option<usize>,
) -> bool {
    if !open || paced_queued >= capacity {
        return false;
    }
    match host_room {
        None => true,
        Some(room) => paced_queued < room && realtime_queued < room - paced_queued,
    }
}
