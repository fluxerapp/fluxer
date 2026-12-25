// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::AtomicBool;
use std::time::Duration;

use super::{
    CaptureBackend, CaptureWatch, PreviewSource, PreviewSurface, ScreenFrame, ScreenRequest,
    StartFailure, cursor_visible,
};
use crate::capture::linux::crop::region_size;
use crate::capture::linux::dmabuf::DmabufFeedback;
use crate::capture::linux::events::{LinuxCaptureEvent, LinuxCaptureEvents};
use crate::capture::linux::formats::{
    self, BufferTransport, CaptureFormat, DmabufPolicy, FrameColor,
};
use crate::capture::linux::frame::NewestFrameMailbox;
use crate::capture::linux::gamescope::{
    CaptureOpener, GamingModeEnv, StartError, VideoNode, start_source,
};
use crate::capture::linux::geometry::FrameSize;
use crate::capture::linux::policy::{
    ParentWindow, RestoreToken, ShareFailureCode, SourceSelection,
};
use crate::capture::linux::start_retry::{
    DowngradeKey, dmabuf_downgraded, remember_dmabuf_downgrade,
};
use crate::capture::linux::{
    GamescopeCaptureRequest, LinuxCaptureError, LinuxCaptureRequest, LinuxFramePayload,
    LinuxFrameSink, LinuxScreenCapture, LinuxScreenFrame, list_video_sources,
};
use crate::capture::source_id::NativeScreenSource;
use crate::host::protocol::ScreenStartError;
use crate::preview::linux::{dmabuf_surface_layout, snapshot_color, snapshot_linux_frame};
use crate::preview::snapshot::{RgbaSnapshot, ScreenSnapshotter, SnapshotError};
use crate::preview::surface::{PreviewHold, SurfacePixelFormat, SurfacePlane};
use crate::video::encode::drm::DmabufInput;
use crate::video::encode::gpu::{DmabufImporters, GpuFrameSource, capture_dmabuf_policy};
use crate::video::encode::{EncodeInput, EncoderMode, Nv12Frame, candidates};
use crate::video::hw_probe::{Backend, hardware_encoders};
use crate::video::lease::{ColorMetadata, ColorPrimaries, ColorTransfer};
use fluxer_voice_client_core::VideoRtpCodec;

impl LinuxCaptureEvents for CaptureWatch {
    fn on_capture_event(&self, kind: LinuxCaptureEvent, message: &str) {
        if kind.is_terminal() {
            self.close(message);
        }
    }
}

pub fn frame_color(color: FrameColor, height: u32) -> ColorMetadata {
    let fallback = ColorMetadata::sdr_for_output_height(height);
    let (matrix, range) = snapshot_color(color, height);
    let primaries = match color.primaries {
        formats::ColorPrimaries::Bt709 => ColorPrimaries::Bt709,
        formats::ColorPrimaries::Bt601 => ColorPrimaries::Bt601,
        formats::ColorPrimaries::Bt2020 => ColorPrimaries::Bt2020,
        formats::ColorPrimaries::Unspecified => fallback.primaries,
    };
    let transfer = match color.transfer {
        formats::ColorTransfer::Bt709 => ColorTransfer::Bt709,
        formats::ColorTransfer::Srgb => ColorTransfer::Srgb,
        formats::ColorTransfer::Pq => ColorTransfer::Pq,
        formats::ColorTransfer::Hlg => ColorTransfer::Hlg,
        formats::ColorTransfer::Unspecified => fallback.transfer,
    };
    ColorMetadata {
        primaries,
        transfer,
        matrix,
        range,
    }
}

pub struct LinuxFrame(LinuxScreenFrame);

impl LinuxFrame {
    fn encoded_color(&self) -> FrameColor {
        let metadata = self.0.metadata;
        match (metadata.transport, metadata.format) {
            (BufferTransport::Dmabuf, format) if format != CaptureFormat::Nv12 => {
                FrameColor::bt709_limited()
            }
            _ => metadata.color,
        }
    }
}

impl ScreenFrame for LinuxFrame {
    fn timestamp_us(&self) -> i64 {
        self.0.metadata.timestamp_us
    }

    fn size(&self) -> (u32, u32) {
        let size = self.0.metadata.size;
        (size.width, size.height)
    }

    fn color(&self) -> ColorMetadata {
        frame_color(self.encoded_color(), self.0.metadata.size.height)
    }

    fn gpu_source(&self) -> GpuFrameSource {
        match &self.0.payload {
            LinuxFramePayload::Dmabuf(frame) => GpuFrameSource::Dmabuf {
                format: self.0.metadata.format,
                modifier: frame.modifier,
            },
            LinuxFramePayload::Nv12(_) => GpuFrameSource::Host,
        }
    }

    fn with_gpu(&self, encode: &mut dyn FnMut(EncodeInput<'_>)) -> bool {
        let LinuxFramePayload::Dmabuf(frame) = &self.0.payload else {
            return false;
        };
        assert_eq!(region_size(frame.region()), self.0.metadata.size);
        encode(EncodeInput::Dmabuf(&DmabufInput {
            frame,
            format: self.0.metadata.format,
            source_color: self.0.metadata.color,
        }));
        true
    }

    fn preview_source(&self) -> Option<PreviewSource<'_>> {
        let LinuxFramePayload::Dmabuf(frame) = &self.0.payload else {
            return None;
        };
        let size = frame.extent();
        let layout = dmabuf_surface_layout(self.0.metadata.format, size, frame.region())?;
        let planes = surface_planes(frame, layout.format, size.height)?;
        Some(PreviewSource {
            identity: frame.identity(),
            hold: PreviewHold::new(Arc::clone(frame)),
            surface: PreviewSurface {
                layout,
                color: frame_color(self.0.metadata.color, size.height),
                planes,
                modifier: Some(frame.modifier),
                handle: frame,
            },
        })
    }

    fn with_nv12(&self, read: &mut dyn FnMut(&Nv12Frame<'_>)) -> Result<(), SnapshotError> {
        let LinuxFramePayload::Nv12(pooled) = &self.0.payload else {
            return Err(SnapshotError::GpuOnly);
        };
        let size = self.0.metadata.size;
        let width = size.width as usize;
        let luma = width * size.height as usize;
        let bytes = pooled.as_slice();
        if bytes.len() < luma + luma / 2 {
            return Err(SnapshotError::PlaneTooSmall {
                plane: 1,
                len: bytes.len(),
                need: luma + luma / 2,
            });
        }
        let (y, uv) = bytes.split_at(luma);
        read(&Nv12Frame {
            width: size.width,
            height: size.height,
            y,
            y_stride: width,
            uv,
            uv_stride: width,
            color: self.color(),
        });
        Ok(())
    }

    fn snapshot(
        &self,
        snapshotter: &mut ScreenSnapshotter,
        max_edge: u32,
    ) -> Result<RgbaSnapshot, SnapshotError> {
        snapshot_linux_frame(snapshotter, &self.0, max_edge)
    }
}

pub fn plane_rows(format: SurfacePixelFormat, plane: usize, height: u32) -> Option<u32> {
    match (format, plane) {
        (SurfacePixelFormat::Nv12, 0)
        | (SurfacePixelFormat::Bgra | SurfacePixelFormat::Rgba, 0) => Some(height),
        (SurfacePixelFormat::Nv12, 1) => Some(height.div_ceil(2)),
        _ => None,
    }
}

fn surface_planes(
    frame: &crate::capture::linux::DmabufFrame,
    format: SurfacePixelFormat,
    height: u32,
) -> Option<Vec<SurfacePlane>> {
    frame
        .planes()
        .iter()
        .enumerate()
        .map(|(index, plane)| {
            let rows = plane_rows(format, index, height)?;
            Some(SurfacePlane {
                fd_index: u32::try_from(plane.fd_index).ok()?,
                offset: plane.offset,
                stride: plane.stride,
                size: plane.stride.checked_mul(rows)?,
            })
        })
        .collect()
}

pub struct LinuxCapture {
    capture: LinuxScreenCapture,
    mailbox: Arc<NewestFrameMailbox<LinuxScreenFrame>>,
}

fn first_encoder_backend(codecs: &[VideoRtpCodec], mode: EncoderMode) -> Option<Backend> {
    let hardware = hardware_encoders();
    codecs.iter().find_map(|&codec| {
        candidates(codec, hardware, mode, &[])
            .first()
            .map(|candidate| candidate.backend)
    })
}

fn dmabuf_downgrade_key(first: Option<Backend>) -> Option<DowngradeKey> {
    first.map(|backend| DowngradeKey::current(backend.as_str()))
}

fn dmabuf_policy(first: Option<Backend>) -> DmabufPolicy {
    if dmabuf_downgrade_key(first).is_some_and(|key| dmabuf_downgraded(&key)) {
        return DmabufPolicy::Disabled;
    }
    let vaapi = (first == Some(Backend::Vaapi))
        .then(crate::video::encode::vaapi::importable_formats)
        .flatten();
    let cuda = (first == Some(Backend::Nvenc))
        .then(crate::video::encode::cuda::importable_formats)
        .flatten();
    capture_dmabuf_policy(
        first,
        DmabufImporters {
            vaapi: vaapi.map(Vec::as_slice),
            cuda: cuda.map(Vec::as_slice),
        },
    )
}

fn start_failure(error: &LinuxCaptureError) -> StartFailure {
    let kind = match error.code() {
        ShareFailureCode::Cancelled => ScreenStartError::Cancelled,
        ShareFailureCode::PortalEmpty => ScreenStartError::PortalUnavailable,
        ShareFailureCode::Error => ScreenStartError::Failed,
    };
    StartFailure::new(kind, error.to_string()).with_restore_token(error.restore_token().cloned())
}

struct HostOpener<'a> {
    request: &'a ScreenRequest,
    sink: Arc<dyn LinuxFrameSink>,
    watch: Arc<CaptureWatch>,
    cancel: &'a AtomicBool,
    parent_window: ParentWindow,
    first: Option<Backend>,
    current_desktop: Option<&'a str>,
    gamescope_display: Option<&'a str>,
}

impl CaptureOpener for HostOpener<'_> {
    type Capture = LinuxScreenCapture;
    type Error = LinuxCaptureError;

    fn portal(
        &mut self,
        selection: SourceSelection,
    ) -> Result<LinuxScreenCapture, LinuxCaptureError> {
        let request = self.request;
        LinuxScreenCapture::start(
            LinuxCaptureRequest {
                selection,
                frame_rate: request.frame_rate,
                max_size: request
                    .max_size
                    .map(|(width, height)| FrameSize::new(width, height)),
                show_cursor: cursor_visible(request.cursor, &request.source_id),
                parent_window: self.parent_window.clone(),
                restore_token: request.restore_token.clone(),
                persist: true,
                dmabuf: dmabuf_policy(self.first),
            },
            Arc::clone(&self.sink),
            self.watch.clone(),
            self.cancel,
        )
    }

    fn video_sources(&mut self) -> Result<Vec<VideoNode>, LinuxCaptureError> {
        list_video_sources().map_err(|error| LinuxCaptureError::PipeWire {
            error,
            restore_token: None,
        })
    }

    fn gamescope(&mut self, node_id: u32) -> Result<LinuxScreenCapture, LinuxCaptureError> {
        let request = self.request;
        LinuxScreenCapture::start_gamescope(
            GamescopeCaptureRequest {
                node_id,
                frame_rate: request.frame_rate,
                max_size: request
                    .max_size
                    .map(|(width, height)| FrameSize::new(width, height)),
                dmabuf: dmabuf_policy(self.first),
            },
            Arc::clone(&self.sink),
            self.watch.clone(),
        )
    }

    fn portal_missing(error: &LinuxCaptureError) -> bool {
        error.code() == ShareFailureCode::PortalEmpty
    }

    fn gaming_mode_env(&self) -> GamingModeEnv<'_> {
        GamingModeEnv {
            current_desktop: self.current_desktop,
            gamescope_wayland_display: self.gamescope_display,
        }
    }
}

impl CaptureBackend for LinuxCapture {
    type Frame = LinuxFrame;

    fn start(
        request: &ScreenRequest,
        watch: Arc<CaptureWatch>,
        cancel: &AtomicBool,
    ) -> Result<Self, StartFailure> {
        let source = NativeScreenSource::parse(&request.source_id).map_err(|error| {
            StartFailure::new(ScreenStartError::SourceUnavailable, error.to_string())
        })?;
        let parent_window = match (source, watch.portal_parent()) {
            (NativeScreenSource::Portal(_), handle) if !handle.is_empty() => {
                ParentWindow::x11_from_native_handle(handle).map_err(|error| {
                    StartFailure::new(ScreenStartError::Failed, error.to_string())
                })?
            }
            _ => ParentWindow::Unparented,
        };
        let mailbox = Arc::new(NewestFrameMailbox::<LinuxScreenFrame>::default());
        let first = first_encoder_backend(&request.encodable_codecs(), request.encoder_mode);
        let current_desktop = std::env::var("XDG_CURRENT_DESKTOP").ok();
        let gamescope_display = std::env::var("GAMESCOPE_WAYLAND_DISPLAY").ok();
        let mut opener = HostOpener {
            request,
            sink: mailbox.clone(),
            watch,
            cancel,
            parent_window,
            first,
            current_desktop: current_desktop.as_deref(),
            gamescope_display: gamescope_display.as_deref(),
        };
        let capture = start_source(&mut opener, source).map_err(|error| match error {
            StartError::Capture(error) => start_failure(&error),
            StartError::NotLinuxSource => StartFailure::new(
                ScreenStartError::SourceUnavailable,
                format!(
                    "{} is not a ScreenCast portal or gamescope source",
                    request.source_id
                ),
            ),
            StartError::NoGamescopeNode => StartFailure::new(
                ScreenStartError::SourceUnavailable,
                "gamescope exports no PipeWire video source",
            ),
        })?;
        if capture.started().dmabuf_downgraded
            && let Some(key) = dmabuf_downgrade_key(first)
        {
            remember_dmabuf_downgrade(key);
        }
        Ok(Self { capture, mailbox })
    }

    fn next_frame(&self, timeout: Duration) -> Option<LinuxFrame> {
        self.mailbox.take_newest(timeout).map(LinuxFrame)
    }

    fn gpu_feedback(&self, feedback: DmabufFeedback) {
        self.capture.dmabuf_feedback(feedback);
    }

    fn issued_restore_token(&self) -> Option<RestoreToken> {
        self.capture.started().restore_token.clone()
    }

    fn stop(mut self) {
        self.mailbox.close();
        if let Err(error) = self.capture.stop() {
            eprintln!("fluxer-voice: ScreenCast stop: {error}");
        }
    }
}
