// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicU64, Ordering};

use parking_lot::Mutex;

use crate::audio::io::convert::{FRAME_SAMPLES_10MS, FRAME_SAMPLES_20MS};
#[cfg(any(target_os = "windows", target_os = "linux"))]
use crate::audio::io::output_loopback::{OutputLoopbackConsumer, OutputLoopbackFill};
use crate::audio::io::ring::RenderRefConsumer;

pub const ECHO_REFERENCE_FRAMES_PER_CAPTURE: usize = FRAME_SAMPLES_20MS / FRAME_SAMPLES_10MS;

const _: () = assert!(ECHO_REFERENCE_FRAMES_PER_CAPTURE * FRAME_SAMPLES_10MS == FRAME_SAMPLES_20MS);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EchoReferenceFrame {
    playout: [i16; FRAME_SAMPLES_10MS],
    loopback: [i16; FRAME_SAMPLES_10MS],
    playout_ready: bool,
    loopback_ready: bool,
}

impl EchoReferenceFrame {
    pub const fn new() -> Self {
        Self {
            playout: [0; FRAME_SAMPLES_10MS],
            loopback: [0; FRAME_SAMPLES_10MS],
            playout_ready: false,
            loopback_ready: false,
        }
    }

    pub fn playout(&self) -> Option<&[i16; FRAME_SAMPLES_10MS]> {
        self.playout_ready.then_some(&self.playout)
    }

    pub fn loopback(&self) -> Option<&[i16; FRAME_SAMPLES_10MS]> {
        self.loopback_ready.then_some(&self.loopback)
    }

    pub(crate) fn clear(&mut self) {
        self.playout_ready = false;
        self.loopback_ready = false;
    }
}

impl Default for EchoReferenceFrame {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OutputLoopbackStatus {
    Opening,
    Active,
    AecDisabled,
    NoCaptureReference,
    UnsupportedPlatform,
    NoOutputDevice,
    ExplicitOutputDevice,
    PipewireUnavailable,
    OpenFailed,
    SilentWhilePlaying,
    #[cfg(feature = "virtual-audio")]
    VirtualAudio,
}

impl OutputLoopbackStatus {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Opening => "opening",
            Self::Active => "active",
            Self::AecDisabled => "aec_disabled",
            Self::NoCaptureReference => "no_capture_reference",
            Self::UnsupportedPlatform => "unsupported_platform",
            Self::NoOutputDevice => "no_output_device",
            Self::ExplicitOutputDevice => "explicit_output_device",
            Self::PipewireUnavailable => "pipewire_unavailable",
            Self::OpenFailed => "open_failed",
            Self::SilentWhilePlaying => "silent_while_playing",
            #[cfg(feature = "virtual-audio")]
            Self::VirtualAudio => "virtual_audio",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct OutputLoopbackSnapshot {
    pub(crate) status: OutputLoopbackStatus,
    pub(crate) error_code: Option<i32>,
    pub(crate) underrun_samples: u64,
    pub(crate) discarded_samples: u64,
    pub(crate) inserted_samples: u64,
    pub(crate) dropped_samples: u64,
    pub(crate) slack_samples: u64,
}

impl OutputLoopbackSnapshot {
    pub(crate) const fn idle(status: OutputLoopbackStatus, error_code: Option<i32>) -> Self {
        Self {
            status,
            error_code,
            underrun_samples: 0,
            discarded_samples: 0,
            inserted_samples: 0,
            dropped_samples: 0,
            slack_samples: 0,
        }
    }
}

pub type EchoReferenceFrames = [EchoReferenceFrame; ECHO_REFERENCE_FRAMES_PER_CAPTURE];

pub struct EchoReference {
    render_ref: Mutex<Option<RenderRefConsumer>>,
    streams_render_ref: Mutex<Option<RenderRefConsumer>>,
    #[cfg(any(target_os = "windows", target_os = "linux"))]
    output_loopback: Mutex<Option<OutputLoopbackConsumer>>,
    dropped_samples: AtomicU64,
}

impl EchoReference {
    pub(crate) fn new(render_ref: Option<RenderRefConsumer>) -> Self {
        Self {
            render_ref: Mutex::new(render_ref),
            streams_render_ref: Mutex::new(None),
            #[cfg(any(target_os = "windows", target_os = "linux"))]
            output_loopback: Mutex::new(None),
            dropped_samples: AtomicU64::new(0),
        }
    }

    pub(crate) fn attach_render_reference(&self, render_ref: RenderRefConsumer) {
        let mut slot = self.render_ref.lock();
        assert!(slot.is_none());
        *slot = Some(render_ref);
        assert!(slot.is_some());
    }

    pub(crate) fn attach_streams_render_reference(
        &self,
        render_ref: RenderRefConsumer,
    ) -> Option<RenderRefConsumer> {
        self.streams_render_ref.lock().replace(render_ref)
    }

    pub(crate) fn detach_streams_render_reference(&self) -> Option<RenderRefConsumer> {
        self.streams_render_ref.lock().take()
    }

    #[cfg(any(target_os = "windows", target_os = "linux"))]
    pub(crate) fn attach_output_loopback(&self, consumer: OutputLoopbackConsumer) {
        let mut slot = self.output_loopback.lock();
        assert!(slot.is_none());
        *slot = Some(consumer);
        assert!(slot.is_some());
    }

    #[cfg(any(target_os = "windows", target_os = "linux"))]
    pub(crate) fn detach_output_loopback(&self) -> Option<OutputLoopbackConsumer> {
        let mut slot = self.output_loopback.lock();
        let consumer = slot.take();
        assert!(slot.is_none());
        consumer
    }

    pub(crate) fn fill(&self, frame: &mut EchoReferenceFrame) {
        frame.clear();
        frame.playout_ready = match self.render_ref.try_lock() {
            Some(mut slot) => slot
                .as_mut()
                .is_some_and(|consumer| consumer.drain_frame(&mut frame.playout)),
            None => {
                self.record_dropped_samples(FRAME_SAMPLES_10MS as u64);
                false
            }
        };
        self.add_streams_reference(frame);
        #[cfg(any(target_os = "windows", target_os = "linux"))]
        self.fill_loopback(frame);
    }

    fn add_streams_reference(&self, frame: &mut EchoReferenceFrame) {
        let Some(mut slot) = self.streams_render_ref.try_lock() else {
            return;
        };
        let Some(consumer) = slot.as_mut() else {
            return;
        };
        let mut streams = [0i16; FRAME_SAMPLES_10MS];
        if !consumer.drain_frame(&mut streams) {
            return;
        }
        if !frame.playout_ready {
            frame.playout = streams;
            frame.playout_ready = true;
            return;
        }
        for (sample, stream) in frame.playout.iter_mut().zip(streams) {
            *sample = sample.saturating_add(stream);
        }
    }

    #[cfg(any(target_os = "windows", target_os = "linux"))]
    fn fill_loopback(&self, frame: &mut EchoReferenceFrame) {
        let Some(mut slot) = self.output_loopback.try_lock() else {
            return;
        };
        let Some(consumer) = slot.as_mut() else {
            return;
        };
        let playout = frame.playout_ready.then_some(&frame.playout);
        frame.loopback_ready =
            consumer.fill_frame(&mut frame.loopback, playout) == OutputLoopbackFill::Use;
    }

    pub fn dropped_samples(&self) -> u64 {
        self.dropped_samples.load(Ordering::Relaxed)
    }

    fn record_dropped_samples(&self, samples: u64) {
        assert!(samples > 0);
        self.dropped_samples
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |current| {
                Some(current.saturating_add(samples))
            })
            .expect("echo reference dropped sample update always succeeds");
    }
}
