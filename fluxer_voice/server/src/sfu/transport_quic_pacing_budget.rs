// SPDX-License-Identifier: AGPL-3.0-or-later

pub(super) const PACING_DEBT_MAX_NANOS: u64 = 250_000_000;

pub(super) const PACING_BURST_INTERVAL_NANOS: u64 = 5_000_000;

pub(super) const PACED_BYTES_MAX: u64 = 1 << 20;

pub(super) const PACKET_OVERHEAD_MAX: u64 = 1_024;

pub(super) const KEYFRAME_QUEUE_TIME_MAX_NANOS: u64 = 2_000_000_000;

pub(super) const SHARED_KEYFRAME_TARGET_NANOS: u64 = 900_000_000;
pub(super) const KEYFRAME_QUEUE_TIME_LEFT_MIN_NANOS: u64 = 1_000_000;

pub(super) const KEYFRAME_QUEUE_BYTES_MAX: u64 = 1 << 32;

pub(super) const KEYFRAME_BURST_NANOS: u64 = 20_000_000;

const NANOS_PER_SECOND: u64 = 1_000_000_000;

const BITS_PER_BYTE: u64 = 8;

pub(super) fn paced_wire_bytes(bytes: u64, packet_len_max: u64, packet_overhead: u64) -> u64 {
    assert!(bytes > 0);
    assert!(bytes <= PACED_BYTES_MAX);
    assert!(packet_len_max > 0);
    assert!(packet_overhead <= PACKET_OVERHEAD_MAX);
    bytes + bytes.div_ceil(packet_len_max) * packet_overhead
}

pub(super) fn pacing_interval_nanos(wire_bytes: u64, pacing_bps: u32) -> u64 {
    assert!(wire_bytes > 0);
    assert!(wire_bytes <= PACED_BYTES_MAX * (PACKET_OVERHEAD_MAX + 1));
    assert!(pacing_bps > 0);
    (wire_bytes * BITS_PER_BYTE * NANOS_PER_SECOND).div_ceil(pacing_bps as u64)
}

pub(super) fn charged_ahead_nanos(ahead_nanos: u64, interval_nanos: u64) -> u64 {
    if ahead_nanos >= PACING_DEBT_MAX_NANOS {
        return ahead_nanos;
    }
    if interval_nanos >= PACING_DEBT_MAX_NANOS - ahead_nanos {
        return PACING_DEBT_MAX_NANOS;
    }
    ahead_nanos + interval_nanos
}

pub(super) fn keyframe_queue_wire_bytes(
    queued_bytes: u64,
    packet_len_max: u64,
    packet_overhead: u64,
) -> u64 {
    assert!(queued_bytes <= KEYFRAME_QUEUE_BYTES_MAX);
    assert!(packet_len_max > 0);
    assert!(packet_overhead <= PACKET_OVERHEAD_MAX);
    queued_bytes + queued_bytes.div_ceil(packet_len_max) * packet_overhead
}

pub(super) fn shared_media_pacing_bps(media_bps: u32, keyframe_bps: u32) -> u32 {
    assert!(keyframe_bps > 0 && keyframe_bps <= media_bps);
    if keyframe_bps == media_bps {
        return media_bps;
    }
    let probe = media_bps.saturating_add(media_bps / 4);
    media_bps.max(probe.min(keyframe_bps.saturating_mul(2)))
}

pub(super) fn keyframe_drain_bps(
    queued_wire_bytes: u64,
    queued_for_nanos: u64,
    pacing_bps: u32,
) -> u32 {
    assert!(queued_wire_bytes <= KEYFRAME_QUEUE_BYTES_MAX * (PACKET_OVERHEAD_MAX + 1));
    assert!(pacing_bps > 0);
    drain_bps(
        queued_wire_bytes,
        queued_for_nanos,
        pacing_bps,
        KEYFRAME_QUEUE_TIME_MAX_NANOS,
    )
}

pub(super) fn drain_bps(
    queued_wire_bytes: u64,
    queued_for_nanos: u64,
    pacing_bps: u32,
    deadline_nanos: u64,
) -> u32 {
    assert!(pacing_bps > 0);
    assert!(deadline_nanos > 0);
    let time_left = deadline_nanos
        .saturating_sub(queued_for_nanos)
        .max(KEYFRAME_QUEUE_TIME_LEFT_MIN_NANOS);
    let needed_bps =
        (u128::from(queued_wire_bytes) * u128::from(BITS_PER_BYTE) * u128::from(NANOS_PER_SECOND))
            .div_ceil(u128::from(time_left));
    let drain_bps = needed_bps.clamp(1, u128::from(pacing_bps));
    u32::try_from(drain_bps).expect("keyframe drain rate at or below the media pacing fits u32")
}

pub(super) fn merged_queue_age_nanos(age_nanos: u64, queued_bytes: u64, added_bytes: u64) -> u64 {
    assert!(added_bytes > 0);
    assert!(queued_bytes <= KEYFRAME_QUEUE_BYTES_MAX);
    assert!(added_bytes <= KEYFRAME_QUEUE_BYTES_MAX - queued_bytes);
    let merged =
        u128::from(age_nanos) * u128::from(queued_bytes) / u128::from(queued_bytes + added_bytes);
    u64::try_from(merged).expect("merged keyframe queue age stays within the older age")
}

pub(super) fn keyframe_due_nanos(
    media_ahead: u64,
    keyframe_ahead: u64,
    drain_ahead: u64,
    burst_nanos: u64,
) -> u64 {
    assert!(burst_nanos <= KEYFRAME_BURST_NANOS);
    media_ahead.max(keyframe_ahead.saturating_sub(burst_nanos).min(drain_ahead))
}

pub(super) fn paced_chunk_len(pacing_bps: u32, len_min: usize, len_max: usize) -> usize {
    assert!(pacing_bps > 0);
    assert!(len_min > 0);
    assert!(len_min <= len_max);
    let burst_bytes =
        pacing_bps as u64 * PACING_BURST_INTERVAL_NANOS / (BITS_PER_BYTE * NANOS_PER_SECOND);
    if burst_bytes <= len_min as u64 {
        return len_min;
    }
    if burst_bytes >= len_max as u64 {
        return len_max;
    }
    burst_bytes as usize
}
