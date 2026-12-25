// SPDX-License-Identifier: AGPL-3.0-or-later

#[cfg(target_os = "macos")]
use cpal::BufferSize;
use cpal::{SupportedBufferSize, SupportedStreamConfig};

#[cfg(target_os = "macos")]
const CAPTURE_BUFFER_PERIODS_PER_SECOND: u32 = 100;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct DeviceStreamFormat {
    rate_hz: u32,
    channels: u16,
    buffer_frames_min: Option<u32>,
    buffer_frames_max: Option<u32>,
}

impl DeviceStreamFormat {
    pub(crate) fn new(
        rate_hz: u32,
        channels: u16,
        buffer_frames_min: Option<u32>,
        buffer_frames_max: Option<u32>,
    ) -> Self {
        assert!(rate_hz > 0);
        assert!(channels > 0);
        if let (Some(minimum), Some(maximum)) = (buffer_frames_min, buffer_frames_max) {
            assert!(minimum <= maximum);
        }
        Self {
            rate_hz,
            channels,
            buffer_frames_min,
            buffer_frames_max,
        }
    }

    pub(crate) fn from_supported(config: &SupportedStreamConfig) -> Self {
        let (buffer_frames_min, buffer_frames_max) = match config.buffer_size() {
            SupportedBufferSize::Range { min, max } => {
                assert!(min <= max);
                (Some(*min), Some(*max))
            }
            SupportedBufferSize::Unknown => (None, None),
        };
        Self::new(
            config.sample_rate(),
            config.channels(),
            buffer_frames_min,
            buffer_frames_max,
        )
    }

    pub(crate) fn rate_hz(self) -> u32 {
        self.rate_hz
    }

    pub(crate) fn channels(self) -> u16 {
        self.channels
    }

    pub(crate) fn buffer_frames_min(self) -> Option<u32> {
        self.buffer_frames_min
    }

    pub(crate) fn buffer_frames_max(self) -> Option<u32> {
        self.buffer_frames_max
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn capture_buffer_size(self) -> BufferSize {
        let (Some(minimum), Some(maximum)) = (self.buffer_frames_min, self.buffer_frames_max)
        else {
            return BufferSize::Default;
        };
        let period_frames = self
            .rate_hz
            .div_ceil(CAPTURE_BUFFER_PERIODS_PER_SECOND)
            .clamp(minimum.max(1), maximum.max(1));
        assert!(period_frames > 0);
        BufferSize::Fixed(period_frames)
    }
}
