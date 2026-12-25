// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::transport::KEYFRAME_CHUNK_BYTES_MAX;
use fluxer_voice_client_core::{DatagramClass, MediaSession, PathSlot, Transmit};

const RECORD_HEADER_BYTES: usize = 20;
const PAYLOAD_BYTES_MIN: usize = KEYFRAME_CHUNK_BYTES_MAX;

const KIND_DATAGRAM: u8 = 0;
const KIND_CONTROL: u8 = 1;
const KIND_OPEN_KEYFRAME_STREAM: u8 = 2;
const KIND_KEYFRAME_CHUNK: u8 = 3;
const KIND_STOP_KEYFRAME_STREAM: u8 = 4;
const KIND_CLOSE: u8 = 5;
const FLAG_FIN: u8 = 1;
const FLAG_REALTIME: u8 = 2;

struct Record {
    kind: u8,
    flags: u8,
    id: u32,
    aux: i64,
    payload: Vec<u8>,
}

impl Record {
    fn view(&self) -> RecordView<'_> {
        RecordView {
            kind: self.kind,
            flags: self.flags,
            id: self.id,
            aux: self.aux,
            payload: &self.payload,
        }
    }
}

#[derive(Clone, Copy)]
struct RecordView<'a> {
    kind: u8,
    flags: u8,
    id: u32,
    aux: i64,
    payload: &'a [u8],
}

impl<'a> RecordView<'a> {
    fn from_transmit(transmit: &Transmit<'a>) -> Self {
        let (kind, flags, id, aux, payload): (u8, u8, u32, i64, &[u8]) = match *transmit {
            Transmit::Datagram { bytes, class } => (
                KIND_DATAGRAM,
                match class {
                    DatagramClass::Realtime => FLAG_REALTIME,
                    DatagramClass::Paced => 0,
                },
                0,
                0,
                bytes,
            ),
            Transmit::Control(bytes) => (KIND_CONTROL, 0, 0, 0, bytes),
            Transmit::OpenKeyframeStream { id, send_order } => {
                (KIND_OPEN_KEYFRAME_STREAM, 0, id, send_order, &[])
            }
            Transmit::KeyframeChunk { id, bytes, fin } => (
                KIND_KEYFRAME_CHUNK,
                if fin { FLAG_FIN } else { 0 },
                id,
                0,
                bytes,
            ),
            Transmit::StopKeyframeStream { id } => (KIND_STOP_KEYFRAME_STREAM, 0, id, 0, &[]),
            Transmit::Close { code, reason } => (KIND_CLOSE, 0, 0, i64::from(code), reason),
        };
        Self {
            kind,
            flags,
            id,
            aux,
            payload,
        }
    }

    fn to_record(self) -> Record {
        Record {
            kind: self.kind,
            flags: self.flags,
            id: self.id,
            aux: self.aux,
            payload: self.payload.to_vec(),
        }
    }
}

struct Batch<'a> {
    out: &'a mut Vec<u8>,
    payload_left: usize,
    records_left: usize,
}

impl Batch<'_> {
    fn write(&mut self, kind: u8, flags: u8, id: u32, aux: i64, payload: &[u8]) {
        assert!(payload.len() <= self.payload_left);
        assert!(self.records_left > 0);
        let len = u32::try_from(payload.len()).expect("a transmit payload fits u32");
        let mut header = [0; RECORD_HEADER_BYTES];
        header[0] = kind;
        header[1] = flags;
        header[4..8].copy_from_slice(&id.to_le_bytes());
        header[8..16].copy_from_slice(&aux.to_le_bytes());
        header[16..20].copy_from_slice(&len.to_le_bytes());
        self.out.extend_from_slice(&header);
        self.out.extend_from_slice(payload);
        self.payload_left -= payload.len();
        self.records_left -= 1;
    }

    fn take(&mut self, record: RecordView<'_>) -> Option<Record> {
        if record.payload.len() <= self.payload_left {
            self.write(
                record.kind,
                record.flags,
                record.id,
                record.aux,
                record.payload,
            );
            return None;
        }
        if record.kind == KIND_CONTROL && self.payload_left > 0 {
            let (first, rest) = record.payload.split_at(self.payload_left);
            self.write(KIND_CONTROL, 0, 0, 0, first);
            return Some(
                RecordView {
                    payload: rest,
                    ..record
                }
                .to_record(),
            );
        }
        Some(record.to_record())
    }
}

pub(crate) struct TransmitWriter {
    held: Option<Record>,
    out: Vec<u8>,
}

impl TransmitWriter {
    pub(crate) fn new() -> Self {
        Self {
            held: None,
            out: Vec::new(),
        }
    }

    pub(crate) fn clear(&mut self) {
        self.held = None;
    }

    pub(crate) fn poll(
        &mut self,
        session: &mut impl MediaSession,
        slot: PathSlot,
        max_payload_bytes: usize,
        max_records: usize,
    ) -> Result<&[u8], &'static str> {
        if max_payload_bytes < PAYLOAD_BYTES_MIN || max_records == 0 {
            return Err("transmit batch is smaller than one keyframe chunk");
        }
        let Self { held, out } = self;
        out.clear();
        let mut batch = Batch {
            out,
            payload_left: max_payload_bytes,
            records_left: max_records,
        };
        if let Some(record) = held.take() {
            *held = batch.take(record.view());
        }
        while held.is_none() && batch.records_left > 0 {
            let Some(transmit) = session.poll_path_transmit(slot) else {
                break;
            };
            *held = batch.take(RecordView::from_transmit(&transmit));
        }
        Ok(&self.out)
    }
}
