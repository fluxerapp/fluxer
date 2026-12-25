// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_client_core::Micros;
use fluxer_voice_client_core::playout::{
    InsertOutcome, OPUS_PACKET_BYTES_MAX, PLAYOUT_FRAME_SAMPLES, PLAYOUT_OUTPUT_CHANNELS, Playout,
    PlayoutError, PlayoutPacket, PlayoutStreamConfig, SpeakingEdge,
};

const PACKET_BYTES_MAX: usize = 1_500;
const EDGES_MAX: usize = 128;
const STATS_FIELDS: usize = 13;
const ERROR_UNKNOWN_STREAM: i32 = -1;
const ERROR_STREAM_EXISTS: i32 = -2;
const ERROR_FULL: i32 = -3;
const ERROR_DECODER: i32 = -4;
const ERROR_ARGUMENT: i32 = -5;

const _: () = assert!(OPUS_PACKET_BYTES_MAX < PACKET_BYTES_MAX);

pub struct Host {
    playout: Playout,
    packet: [u8; PACKET_BYTES_MAX],
    out: [f32; PLAYOUT_FRAME_SAMPLES * PLAYOUT_OUTPUT_CHANNELS],
    edges: [SpeakingEdge; EDGES_MAX],
    edge_words: [u32; EDGES_MAX * 2],
    stats: [f64; STATS_FIELDS],
}

fn code(error: PlayoutError) -> i32 {
    match error {
        PlayoutError::UnknownStream(_) => ERROR_UNKNOWN_STREAM,
        PlayoutError::StreamExists(_) => ERROR_STREAM_EXISTS,
        PlayoutError::Full(_) => ERROR_FULL,
        PlayoutError::Decoder(_) => ERROR_DECODER,
    }
}

fn status(result: Result<(), PlayoutError>) -> i32 {
    result.map_or_else(code, |()| 0)
}

fn micros(us: f64) -> Micros {
    Micros(if us.is_finite() && us > 0.0 {
        us as u64
    } else {
        0
    })
}

unsafe fn host<'a>(host: *mut Host) -> &'a mut Host {
    assert!(!host.is_null());
    unsafe { &mut *host }
}

#[unsafe(no_mangle)]
pub extern "C" fn fluxplayout_new(capacity: u32) -> *mut Host {
    let capacity = usize::try_from(capacity.max(1)).unwrap_or(1);
    Box::into_raw(Box::new(Host {
        playout: Playout::new(capacity),
        packet: [0; PACKET_BYTES_MAX],
        out: [0.0; PLAYOUT_FRAME_SAMPLES * PLAYOUT_OUTPUT_CHANNELS],
        edges: [SpeakingEdge {
            stream: 0,
            speaking: false,
        }; EDGES_MAX],
        edge_words: [0; EDGES_MAX * 2],
        stats: [0.0; STATS_FIELDS],
    }))
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_add_stream(
    host: *mut Host,
    id: u32,
    channels: u32,
    music: u32,
    complexity: u32,
) -> i32 {
    let host = unsafe { self::host(host) };
    let (Ok(channels), Ok(complexity)) = (u16::try_from(channels), u8::try_from(complexity)) else {
        return ERROR_ARGUMENT;
    };
    status(host.playout.add_stream(
        id,
        PlayoutStreamConfig {
            channels,
            music: music != 0,
            decoder_complexity: complexity,
            minimum_delay: Duration::ZERO,
        },
    ))
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_remove_stream(host: *mut Host, id: u32) -> i32 {
    status(unsafe { self::host(host) }.playout.remove_stream(id))
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_packet(host: *mut Host) -> *mut u8 {
    unsafe { self::host(host) }.packet.as_mut_ptr()
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_insert(
    host: *mut Host,
    id: u32,
    payload_type: u32,
    timestamp: u32,
    marker: u32,
    voice_activity: u32,
    len: u32,
    arrival_us: f64,
) -> i32 {
    let host = unsafe { self::host(host) };
    let (Ok(payload_type), Ok(len)) = (u8::try_from(payload_type), usize::try_from(len)) else {
        return ERROR_ARGUMENT;
    };
    if len > PACKET_BYTES_MAX {
        return ERROR_ARGUMENT;
    }
    let packet = PlayoutPacket {
        payload_type,
        timestamp,
        marker: marker != 0,
        voice_activity: match voice_activity {
            0 => Some(false),
            1 => Some(true),
            _ => None,
        },
        payload: &host.packet[..len],
    };
    match host.playout.insert(id, packet, micros(arrival_us)) {
        Ok(InsertOutcome::Stored) => 0,
        Ok(InsertOutcome::Duplicate) => 1,
        Ok(InsertOutcome::Late) => 2,
        Ok(InsertOutcome::Overflow) => 3,
        Ok(InsertOutcome::Malformed) => 4,
        Err(error) => code(error),
    }
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_pull(host: *mut Host, now_us: f64) -> *const f32 {
    let host = unsafe { self::host(host) };
    host.playout.pull_10ms(&mut host.out, micros(now_us));
    host.out.as_ptr()
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_set_gain(
    host: *mut Host,
    id: u32,
    gain: f32,
    pan: f32,
) -> i32 {
    status(unsafe { self::host(host) }.playout.set_gain(id, gain, pan))
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_set_cut(host: *mut Host, id: u32, cut: u32) -> i32 {
    status(unsafe { self::host(host) }.playout.set_cut(id, cut != 0))
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_decode_ahead(host: *mut Host, budget: u32) -> u32 {
    let budget = usize::try_from(budget).unwrap_or(usize::MAX);
    let decoded = unsafe { self::host(host) }.playout.decode_ahead(budget);
    u32::try_from(decoded).expect("decodes fit u32")
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_set_live(host: *mut Host, id: u32, live: u32) -> i32 {
    status(unsafe { self::host(host) }.playout.set_live(id, live != 0))
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_set_minimum_delay(host: *mut Host, id: u32, ms: u32) -> i32 {
    status(
        unsafe { self::host(host) }
            .playout
            .set_minimum_delay(id, Duration::from_millis(u64::from(ms))),
    )
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_take_edges(host: *mut Host) -> u32 {
    let host = unsafe { self::host(host) };
    let taken = host.playout.take_speaking_edges(&mut host.edges);
    for (index, edge) in host.edges[..taken].iter().enumerate() {
        host.edge_words[index * 2] = edge.stream;
        host.edge_words[index * 2 + 1] = u32::from(edge.speaking);
    }
    u32::try_from(taken).expect("edges fit u32")
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_edges(host: *mut Host) -> *const u32 {
    unsafe { self::host(host) }.edge_words.as_ptr()
}

#[allow(clippy::missing_safety_doc)]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn fluxplayout_stats(host: *mut Host, id: u32) -> *const f64 {
    let host = unsafe { self::host(host) };
    let (Ok(stats), Ok(target)) = (host.playout.stats(id), host.playout.target_delay(id)) else {
        return core::ptr::null();
    };
    host.stats = [
        stats.emitted_samples as f64,
        stats.concealed_samples as f64,
        stats.silent_concealed_samples as f64,
        stats.concealment_events as f64,
        stats.inserted_samples_for_deceleration as f64,
        stats.removed_samples_for_acceleration as f64,
        stats.interruptions as f64,
        stats.interruption_micros as f64,
        stats.jitter_buffer_emitted_samples as f64,
        stats.jitter_buffer_delay_micros as f64,
        stats.jitter_buffer_target_micros as f64,
        stats.jitter_buffer_minimum_micros as f64,
        target.as_micros() as f64,
    ];
    host.stats.as_ptr()
}
