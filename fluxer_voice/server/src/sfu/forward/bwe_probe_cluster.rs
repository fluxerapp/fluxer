// SPDX-License-Identifier: AGPL-3.0-or-later

pub(super) const CLUSTER_DURATION_MIN_US: u64 = 15_000;

pub(super) const CLUSTER_DURATION_MAX_US: u64 = 200_000;

pub(super) const CLUSTER_PACKETS: u64 = 5;

pub(super) const CLUSTER_PACKET_WIRE_BYTES: u64 = 1_259;

pub(super) const CLUSTER_REACHED_PERMILLE: u64 = 900;

const MICROS_PER_SECOND: u64 = 1_000_000;

const BITS_PER_BYTE: u64 = 8;

pub(super) fn cluster_duration_us(probe_bps: u32) -> u64 {
    cluster_duration_for_packet_us(probe_bps, CLUSTER_PACKET_WIRE_BYTES)
}

pub(super) fn cluster_duration_for_packet_us(probe_bps: u32, packet_wire_bytes: u64) -> u64 {
    assert!(probe_bps > 0);
    let packets_us = (CLUSTER_PACKETS * packet_wire_bytes * BITS_PER_BYTE * MICROS_PER_SECOND)
        .div_ceil(probe_bps as u64);
    if packets_us <= CLUSTER_DURATION_MIN_US {
        return CLUSTER_DURATION_MIN_US;
    }
    if packets_us >= CLUSTER_DURATION_MAX_US {
        return CLUSTER_DURATION_MAX_US;
    }
    packets_us
}

pub(super) fn cluster_reached(measured_bps: u32, probe_bps: u32) -> bool {
    measured_bps as u64 * 1_000 >= probe_bps as u64 * CLUSTER_REACHED_PERMILLE
}
