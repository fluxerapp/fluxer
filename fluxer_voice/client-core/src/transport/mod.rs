// SPDX-License-Identifier: AGPL-3.0-or-later

pub(crate) mod control;
pub(crate) mod datagram_priority;
#[cfg(feature = "quic")]
pub mod driver;
#[cfg(feature = "direct")]
pub mod ice_socket;
pub(crate) mod keyframe;
#[cfg(feature = "quic")]
pub mod priority;
pub(crate) mod queue;
#[cfg(feature = "quic")]
pub mod quinn;

pub use datagram_priority::DatagramClass;
pub use fluxer_voice_protocol::quic::protocol::MediaTransport as TransportKind;
pub use keyframe::{
    KEYFRAME_STREAM_READ_TIMEOUT, KEYFRAME_STREAMS_CONCURRENT_MAX, KEYFRAME_STREAMS_STOPPED_MAX,
};
pub use queue::{
    CONTROL_TRANSMITS_MAX, DATAGRAM_TRANSMITS_MAX, KEYFRAME_CHUNK_BYTES_MAX,
    KEYFRAME_SEND_STREAMS_MAX, KEYFRAME_STREAM_SEND_ORDER,
};

use crate::migrate::PathSlot;
use crate::session::MediaSession;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Transmit<'a> {
    Datagram {
        bytes: &'a [u8],
        class: DatagramClass,
    },
    Control(&'a [u8]),
    OpenKeyframeStream {
        id: u32,
        send_order: i64,
    },
    KeyframeChunk {
        id: u32,
        bytes: &'a [u8],
        fin: bool,
    },
    StopKeyframeStream {
        id: u32,
    },
    Close {
        code: u32,
        reason: &'static [u8],
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PathInfo {
    pub max_datagram_size: Option<usize>,
    pub kind: TransportKind,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TransportEnd {
    Closed,
    TimedOut,
    TransportFailure,
    MediaUnreachable,
    ProtocolViolation,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum SendError {
    #[error("transport send buffer full")]
    Full,
    #[error("transport closed")]
    Closed,
}

pub trait MediaTransport {
    fn max_datagram_size(&self) -> Option<usize>;
    fn datagram_room(&self) -> Option<usize>;
    fn send_datagram(&mut self, payload: &[u8]) -> Result<(), SendError>;
    fn write_control(&mut self, bytes: &[u8]) -> Result<(), SendError>;
    fn open_keyframe_stream(&mut self, id: u32, send_order: i64) -> Result<(), SendError>;
    fn write_keyframe(&mut self, id: u32, bytes: &[u8], fin: bool) -> Result<(), SendError>;
    fn stop_keyframe_stream(&mut self, id: u32);
    fn close(&mut self, code: u32, reason: &[u8]);
    fn set_pacing_bps(&mut self, _pacing_bps: u32) {}
    fn take_ecn(&mut self) -> Option<EcnCounts> {
        None
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct EcnCounts {
    pub ce_marks: u64,
    pub acked_packets: u64,
}

pub fn drive<S, T>(session: &mut S, transport: &mut T) -> Result<(), SendError>
where
    S: MediaSession + ?Sized,
    T: MediaTransport + ?Sized,
{
    if let Some(pacing_bps) = session.pacing_bps() {
        transport.set_pacing_bps(pacing_bps);
    }
    if let Some(ecn) = transport.take_ecn() {
        session.on_ecn(ecn);
    }
    session.set_datagram_room(transport.datagram_room());
    loop {
        let Some(transmit) = session.poll_transmit() else {
            return Ok(());
        };
        let (result, datagram) = match transmit {
            Transmit::Datagram { bytes, .. } => (transport.send_datagram(bytes), true),
            Transmit::Control(bytes) => (transport.write_control(bytes), false),
            Transmit::OpenKeyframeStream { id, send_order } => {
                (transport.open_keyframe_stream(id, send_order), false)
            }
            Transmit::KeyframeChunk { id, bytes, fin } => {
                (transport.write_keyframe(id, bytes, fin), false)
            }
            Transmit::StopKeyframeStream { id } => {
                transport.stop_keyframe_stream(id);
                (Ok(()), false)
            }
            Transmit::Close { code, reason } => {
                transport.close(code, reason);
                return Ok(());
            }
        };
        let Err(error) = result else {
            continue;
        };
        session.report_send_failure(error);
        if datagram && error == SendError::Full {
            continue;
        }
        return Err(error);
    }
}

pub fn drive_path<S, T>(session: &mut S, slot: PathSlot, transport: &mut T) -> Result<(), SendError>
where
    S: MediaSession + ?Sized,
    T: MediaTransport + ?Sized,
{
    if let Some(pacing_bps) = session.path_pacing_bps(slot) {
        transport.set_pacing_bps(pacing_bps);
    }
    if let Some(ecn) = transport.take_ecn() {
        session.on_path_ecn(slot, ecn);
    }
    session.set_path_datagram_room(slot, transport.datagram_room());
    loop {
        let Some(transmit) = session.poll_path_transmit(slot) else {
            return Ok(());
        };
        let (result, datagram) = match transmit {
            Transmit::Datagram { bytes, .. } => (transport.send_datagram(bytes), true),
            Transmit::Control(bytes) => (transport.write_control(bytes), false),
            Transmit::OpenKeyframeStream { id, send_order } => {
                (transport.open_keyframe_stream(id, send_order), false)
            }
            Transmit::KeyframeChunk { id, bytes, fin } => {
                (transport.write_keyframe(id, bytes, fin), false)
            }
            Transmit::StopKeyframeStream { id } => {
                transport.stop_keyframe_stream(id);
                (Ok(()), false)
            }
            Transmit::Close { code, reason } => {
                transport.close(code, reason);
                return Ok(());
            }
        };
        let Err(error) = result else {
            continue;
        };
        session.report_path_send_failure(slot, error);
        if datagram && error == SendError::Full {
            continue;
        }
        return Err(error);
    }
}
