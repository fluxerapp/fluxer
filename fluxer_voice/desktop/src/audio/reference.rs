// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::dsp::{CaptureChain, DspError, Frame10ms, ReferenceSource};

use crate::audio::io::convert::{
    FRAME_SAMPLES_10MS, FRAME_SAMPLES_20MS, SAMPLE_RATE_HZ, i16_to_f32,
};
use crate::audio::io::echo_reference::{ECHO_REFERENCE_FRAMES_PER_CAPTURE, EchoReferenceFrames};
use crate::audio::mix::SOURCE_CHANNELS_STEREO;
use crate::rt::{NS_PER_SEC, mul_div_u64};

const MICROSECONDS_PER_SECOND: u64 = NS_PER_SEC / 1_000;
const CAPTURE_SAMPLES_MAX: usize = FRAME_SAMPLES_20MS * SOURCE_CHANNELS_STEREO as usize;
const REFERENCE_CHANNELS: u16 = 1;

const _: () = assert!(ECHO_REFERENCE_FRAMES_PER_CAPTURE == 2);

pub fn stamp_from_pts_us(pts_us: u64) -> u64 {
    mul_div_u64(pts_us, u64::from(SAMPLE_RATE_HZ), MICROSECONDS_PER_SECOND)
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct CapturedFrames {
    frames: [Option<Frame10ms>; ECHO_REFERENCE_FRAMES_PER_CAPTURE],
}

impl CapturedFrames {
    pub fn iter(&self) -> impl Iterator<Item = &Frame10ms> {
        self.frames.iter().flatten()
    }

    pub fn len(&self) -> usize {
        self.iter().count()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

pub struct CaptureInput {
    capture: Box<[f32; CAPTURE_SAMPLES_MAX]>,
    reference: [f32; FRAME_SAMPLES_10MS],
}

impl CaptureInput {
    pub fn new() -> Self {
        Self {
            capture: Box::new([0.0; CAPTURE_SAMPLES_MAX]),
            reference: [0.0; FRAME_SAMPLES_10MS],
        }
    }

    pub fn prepare(chain: &mut CaptureChain) -> Result<(), DspError> {
        chain.prepare_reference(
            ReferenceSource::Loopback,
            SAMPLE_RATE_HZ,
            REFERENCE_CHANNELS,
        )?;
        chain.prepare_reference(ReferenceSource::Playout, SAMPLE_RATE_HZ, REFERENCE_CHANNELS)
    }

    pub fn process(
        &mut self,
        chain: &mut CaptureChain,
        capture: &[i16],
        channels: u16,
        pts_us: u64,
        references: &EchoReferenceFrames,
    ) -> Result<CapturedFrames, DspError> {
        let expected = FRAME_SAMPLES_20MS * usize::from(channels);
        if capture.len() != expected || expected > CAPTURE_SAMPLES_MAX {
            return Err(DspError::FrameLengthMismatch {
                expected,
                observed: capture.len(),
            });
        }
        let stamp = stamp_from_pts_us(pts_us);
        for (index, reference) in references.iter().enumerate() {
            let offset = u64::try_from(index * FRAME_SAMPLES_10MS)
                .expect("a reference frame offset fits u64");
            let reference_stamp = stamp.saturating_add(offset);
            if let Some(loopback) = reference.loopback() {
                self.push_reference(chain, ReferenceSource::Loopback, loopback, reference_stamp)?;
            }
            if let Some(playout) = reference.playout() {
                self.push_reference(chain, ReferenceSource::Playout, playout, reference_stamp)?;
            }
        }
        for (slot, sample) in self.capture[..expected].iter_mut().zip(capture) {
            *slot = i16_to_f32(*sample);
        }
        let first = chain.process(&self.capture[..expected], SAMPLE_RATE_HZ, channels, stamp)?;
        let second = first.and_then(|_| chain.next_frame());
        Ok(CapturedFrames {
            frames: [first, second],
        })
    }

    fn push_reference(
        &mut self,
        chain: &mut CaptureChain,
        source: ReferenceSource,
        samples: &[i16; FRAME_SAMPLES_10MS],
        stamp: u64,
    ) -> Result<(), DspError> {
        for (slot, sample) in self.reference.iter_mut().zip(samples) {
            *slot = i16_to_f32(*sample);
        }
        chain.push_reference(
            source,
            &self.reference,
            SAMPLE_RATE_HZ,
            REFERENCE_CHANNELS,
            stamp,
        )
    }
}

impl Default for CaptureInput {
    fn default() -> Self {
        Self::new()
    }
}
