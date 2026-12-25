// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;

use super::resample::{Layout, StreamFramer, validate_input};
use super::{DspError, FRAME_SAMPLES};

pub(crate) const REFERENCE_RING_FRAMES: usize = 100;
const STALE_AFTER_SAMPLES: u64 = 9_600;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum ReferenceSource {
    Loopback,
    Playout,
    #[default]
    Missing,
}

struct ReferenceFrame {
    stamp: u64,
    samples: [f32; FRAME_SAMPLES],
}

struct Lane {
    framer: Option<StreamFramer>,
    frames: VecDeque<ReferenceFrame>,
    newest_end: Option<u64>,
    dropped_frames: u64,
}

impl Lane {
    fn new() -> Self {
        Self {
            framer: None,
            frames: VecDeque::with_capacity(REFERENCE_RING_FRAMES),
            newest_end: None,
            dropped_frames: 0,
        }
    }

    fn push(&mut self, pcm: &[f32], rate: u32, channels: u16, stamp: u64) -> Result<(), DspError> {
        validate_input(pcm.len(), rate, channels)?;
        let framer = framer_for(&mut self.framer, rate, channels)?;
        let frames = &mut self.frames;
        let newest_end = &mut self.newest_end;
        let dropped_frames = &mut self.dropped_frames;
        framer.push(pcm, stamp, |mono, stamp| {
            if frames.len() == REFERENCE_RING_FRAMES {
                frames.pop_front();
                *dropped_frames += 1;
            }
            let mut samples = [0.0; FRAME_SAMPLES];
            samples.copy_from_slice(mono);
            frames.push_back(ReferenceFrame { stamp, samples });
            *newest_end = Some(stamp.saturating_add(FRAME_SAMPLES as u64));
            Ok(())
        })
    }

    fn active_at(&self, capture_stamp: u64) -> bool {
        self.newest_end
            .is_some_and(|end| end.saturating_add(STALE_AFTER_SAMPLES) >= capture_stamp)
    }

    fn drain_until<E>(
        &mut self,
        capture_stamp: u64,
        mut supply: impl FnMut(&[f32; FRAME_SAMPLES]) -> Result<(), E>,
    ) -> Result<(), E> {
        while let Some(front) = self.frames.front() {
            if front.stamp > capture_stamp {
                break;
            }
            supply(&front.samples)?;
            self.frames.pop_front();
        }
        Ok(())
    }

    fn discard_until(&mut self, capture_stamp: u64) {
        while self
            .frames
            .front()
            .is_some_and(|front| front.stamp <= capture_stamp)
        {
            self.frames.pop_front();
        }
    }
}

fn framer_for(
    slot: &mut Option<StreamFramer>,
    rate: u32,
    channels: u16,
) -> Result<&mut StreamFramer, DspError> {
    Ok(match slot.take() {
        Some(framer) if framer.rate() == rate && framer.channels() == channels => {
            slot.insert(framer)
        }
        _ => slot.insert(StreamFramer::new(Layout::Downmix, rate, channels)?),
    })
}

pub(crate) struct ReferenceRing {
    loopback: Lane,
    playout: Lane,
}

impl ReferenceRing {
    pub(crate) fn new() -> Self {
        Self {
            loopback: Lane::new(),
            playout: Lane::new(),
        }
    }

    pub(crate) fn prepare(
        &mut self,
        source: ReferenceSource,
        rate: u32,
        channels: u16,
    ) -> Result<(), DspError> {
        let lane = match source {
            ReferenceSource::Loopback => &mut self.loopback,
            ReferenceSource::Playout => &mut self.playout,
            ReferenceSource::Missing => return Err(DspError::MissingIsNotAReference),
        };
        framer_for(&mut lane.framer, rate, channels).map(|_| ())
    }

    pub(crate) fn push(
        &mut self,
        source: ReferenceSource,
        pcm: &[f32],
        rate: u32,
        channels: u16,
        stamp: u64,
    ) -> Result<(), DspError> {
        match source {
            ReferenceSource::Loopback => self.loopback.push(pcm, rate, channels, stamp),
            ReferenceSource::Playout => self.playout.push(pcm, rate, channels, stamp),
            ReferenceSource::Missing => Err(DspError::MissingIsNotAReference),
        }
    }

    pub(crate) fn select_and_drain<E>(
        &mut self,
        capture_stamp: u64,
        supply: impl FnMut(&[f32; FRAME_SAMPLES]) -> Result<(), E>,
    ) -> Result<ReferenceSource, E> {
        let source = if self.loopback.active_at(capture_stamp) {
            ReferenceSource::Loopback
        } else if self.playout.active_at(capture_stamp) {
            ReferenceSource::Playout
        } else {
            ReferenceSource::Missing
        };
        match source {
            ReferenceSource::Loopback => {
                self.loopback.drain_until(capture_stamp, supply)?;
                self.playout.discard_until(capture_stamp);
            }
            ReferenceSource::Playout => {
                self.playout.drain_until(capture_stamp, supply)?;
                self.loopback.discard_until(capture_stamp);
            }
            ReferenceSource::Missing => {
                self.loopback.discard_until(capture_stamp);
                self.playout.discard_until(capture_stamp);
            }
        }
        Ok(source)
    }

    pub(crate) fn dropped_frames(&self) -> u64 {
        self.loopback.dropped_frames + self.playout.dropped_frames
    }
}
