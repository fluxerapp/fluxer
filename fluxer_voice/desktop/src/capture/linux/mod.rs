// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod crop;
pub mod dmabuf;
pub mod events;
pub mod formats;
pub mod frame;
pub mod gamescope;
pub mod geometry;
pub mod hdr;
pub mod layout;
pub mod nv12;
pub mod policy;
pub mod pool;
pub mod spa_pod;
pub mod staging;
pub mod start_retry;
pub mod streams;

#[cfg(target_os = "linux")]
mod pipewire;
#[cfg(target_os = "linux")]
mod portal;
#[cfg(target_os = "linux")]
mod session;
#[cfg(target_os = "linux")]
mod sink;

#[cfg(target_os = "linux")]
pub use self::pipewire::{CaptureCounters, NegotiatedFormat, PipeWireError, list_video_sources};
#[cfg(target_os = "linux")]
pub use self::session::{
    GamescopeCaptureRequest, LinuxCaptureDiagnostics, LinuxCaptureError, LinuxCaptureRequest,
    LinuxCaptureStarted, LinuxScreenCapture,
};
#[cfg(target_os = "linux")]
pub use self::sink::{
    DmabufFds, DmabufFrame, DmabufPlane, LinuxFramePayload, LinuxFrameSink, LinuxScreenFrame,
};
