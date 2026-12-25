// SPDX-License-Identifier: AGPL-3.0-or-later

use bytes::Bytes;

use crate::video_rtp::depacketizer_payload_arena::{
    DepacketizedVideoPayload, DepacketizerPayloadFinalizeError, DepacketizerPayloadLane,
    DepacketizerPayloadWriteError, DepacketizerPayloadWriteLease,
};
use crate::video_rtp::error::VideoRtpError;

pub(crate) struct FrameSink<'a> {
    frame: &'a mut DepacketizerPayloadWriteLease,
    poisoned: &'a mut bool,
    storage_error: &'a mut Option<DepacketizerPayloadWriteError>,
    frame_len_max: usize,
}

impl FrameSink<'_> {
    pub(crate) fn append(&mut self, bytes: &[u8]) {
        if *self.poisoned {
            return;
        }
        if self.storage_error.is_some() {
            return;
        }
        let Some(next_len) = self.frame.len().checked_add(bytes.len()) else {
            *self.storage_error = Some(DepacketizerPayloadWriteError::Finalize(
                DepacketizerPayloadFinalizeError::PayloadTooLarge {
                    offered: usize::MAX,
                    limit: self.frame_len_max,
                },
            ));
            return;
        };
        if next_len > self.frame_len_max {
            *self.storage_error = Some(DepacketizerPayloadWriteError::Finalize(
                DepacketizerPayloadFinalizeError::PayloadTooLarge {
                    offered: next_len,
                    limit: self.frame_len_max,
                },
            ));
            return;
        }
        if let Err(error) = self.frame.append(bytes) {
            *self.storage_error = Some(error);
            return;
        }
        assert!(self.frame.len() <= self.frame_len_max);
    }

    pub(crate) fn poison(&mut self) {
        *self.poisoned = true;
    }
}

pub(crate) trait FrameAssembler {
    fn accumulate(&mut self, sink: &mut FrameSink<'_>, payload: &Bytes);

    fn reset(&mut self) {}

    fn pending(&self) -> bool {
        false
    }
}

pub(crate) struct ReassemblingDepacketizer<A: FrameAssembler> {
    assembler: A,
    payload_lane: DepacketizerPayloadLane,
    frame: Option<DepacketizerPayloadWriteLease>,
    expected_sequence: Option<u16>,
    started: bool,
    poisoned: bool,
    storage_error: Option<DepacketizerPayloadWriteError>,
    frame_len_max: usize,
    input_bytes: usize,
    packet_count: usize,
    packet_count_max: usize,
}

impl<A: FrameAssembler> ReassemblingDepacketizer<A> {
    pub(crate) fn new_with_packet_count_max(
        assembler: A,
        payload_lane: DepacketizerPayloadLane,
        frame_len_max: usize,
        packet_count_max: usize,
    ) -> Self {
        assert!(frame_len_max > 0);
        assert!(frame_len_max <= isize::MAX as usize);
        assert!(packet_count_max > 0);
        assert!(packet_count_max <= frame_len_max);
        Self {
            assembler,
            payload_lane,
            frame: None,
            expected_sequence: None,
            started: false,
            poisoned: false,
            storage_error: None,
            frame_len_max,
            input_bytes: 0,
            packet_count: 0,
            packet_count_max,
        }
    }

    pub(crate) fn in_progress(&self) -> bool {
        self.started
    }

    pub(crate) fn push(
        &mut self,
        sequence: u16,
        marker: bool,
        payload: &Bytes,
    ) -> Result<Option<DepacketizedVideoPayload>, VideoRtpError> {
        if payload.is_empty() {
            return Err(VideoRtpError::EmptyPayload);
        }
        if !self.started {
            self.acquire_frame_storage()?;
        }
        if self.packet_count == self.packet_count_max {
            let limit = self.packet_count_max;
            self.reset();
            return Err(VideoRtpError::PacketCountTooLarge {
                count: limit + 1,
                limit,
            });
        }
        self.packet_count += 1;
        assert!(self.packet_count <= self.packet_count_max);
        if self
            .expected_sequence
            .is_some_and(|expected| sequence != expected)
        {
            self.poisoned = true;
        }
        self.expected_sequence = Some(sequence.wrapping_add(1));
        self.started = true;
        self.accumulate(payload);
        if let Some(error) = self.storage_error.take() {
            self.reset();
            return Err(error.into());
        }
        if !marker {
            return Ok(None);
        }
        self.take_completed_frame()
    }

    pub(crate) fn finish(&mut self) -> Result<Option<DepacketizedVideoPayload>, VideoRtpError> {
        if !self.started {
            return Ok(None);
        }
        self.take_completed_frame()
    }

    pub(crate) fn discard(&mut self) {
        self.reset();
    }

    fn accumulate(&mut self, payload: &Bytes) {
        if self.poisoned {
            return;
        }
        let Some(next_input_bytes) = self.input_bytes.checked_add(payload.len()) else {
            self.storage_error = Some(DepacketizerPayloadWriteError::Finalize(
                DepacketizerPayloadFinalizeError::PayloadTooLarge {
                    offered: usize::MAX,
                    limit: self.frame_len_max,
                },
            ));
            return;
        };
        if next_input_bytes > self.frame_len_max {
            self.storage_error = Some(DepacketizerPayloadWriteError::Finalize(
                DepacketizerPayloadFinalizeError::PayloadTooLarge {
                    offered: next_input_bytes,
                    limit: self.frame_len_max,
                },
            ));
            return;
        }
        self.input_bytes = next_input_bytes;
        let frame = self
            .frame
            .as_mut()
            .expect("started depacketizer owns frame storage");
        let mut sink = FrameSink {
            frame,
            poisoned: &mut self.poisoned,
            storage_error: &mut self.storage_error,
            frame_len_max: self.frame_len_max,
        };
        self.assembler.accumulate(&mut sink, payload);
    }

    fn take_completed_frame(&mut self) -> Result<Option<DepacketizedVideoPayload>, VideoRtpError> {
        let invalid = self.poisoned
            || self.assembler.pending()
            || self
                .frame
                .as_ref()
                .is_none_or(DepacketizerPayloadWriteLease::is_empty);
        if invalid {
            self.reset();
            return Ok(None);
        }
        let frame = self
            .frame
            .take()
            .expect("valid completed frame owns storage");
        self.reset_state();
        let frame = frame.finish().map_err(VideoRtpError::from)?;
        assert!(!frame.is_empty());
        assert!(frame.len() <= self.frame_len_max);
        Ok(Some(frame))
    }

    fn reset(&mut self) {
        self.frame = None;
        self.reset_state();
    }

    fn reset_state(&mut self) {
        self.assembler.reset();
        self.expected_sequence = None;
        self.started = false;
        self.poisoned = false;
        self.storage_error = None;
        self.input_bytes = 0;
        self.packet_count = 0;
    }

    fn acquire_frame_storage(&mut self) -> Result<(), VideoRtpError> {
        if self.frame.is_some() {
            return Ok(());
        }
        self.frame = Some(
            self.payload_lane
                .try_acquire()
                .map_err(VideoRtpError::from)?,
        );
        Ok(())
    }
}
