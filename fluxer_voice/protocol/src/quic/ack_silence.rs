// SPDX-License-Identifier: AGPL-3.0-or-later

pub const ACK_SILENCE_PROBE_INTERVAL_MICROS: u64 = 500_000;

pub const ACK_SILENCE_PROBE_DATAGRAMS: u64 = 2;

pub const ACK_SILENCE_MTU_MAX: u64 = 65_535;

pub const ACK_SILENCE_IN_FLIGHT_MAX: u64 = 1 << 40;

pub const ACK_SILENCE_CLOCK_MAX: u64 = 1 << 62;

pub fn ack_silence_slot_after(now_micros: u64) -> u64 {
    now_micros.min(ACK_SILENCE_CLOCK_MAX) + ACK_SILENCE_PROBE_INTERVAL_MICROS
}

pub fn ack_silence_slot_open(now_micros: u64, next_slot_micros: u64) -> bool {
    now_micros >= next_slot_micros
}

pub fn ack_silence_probe_limit_bytes(in_flight: u64, mtu: u64) -> u64 {
    assert!(mtu > 0);
    assert!(mtu <= ACK_SILENCE_MTU_MAX);
    in_flight.min(ACK_SILENCE_IN_FLIGHT_MAX) + ACK_SILENCE_PROBE_DATAGRAMS * mtu
}
