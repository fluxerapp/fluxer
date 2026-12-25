// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::AtomicBool;
use std::time::Duration;

use objc2_core_foundation::{CFRetained, Type};
use objc2_core_video::{
    CVPixelBuffer, CVPixelBufferGetIOSurface, CVPixelBufferGetPixelFormatType,
    kCVPixelFormatType_32BGRA,
};

use super::{
    CaptureBackend, CaptureWatch, PreviewSource, PreviewSurface, ScreenFrame, ScreenRequest,
    StartFailure, cursor_visible,
};
use crate::capture::mac::{MacFrameSink, MacScreenCapture, MacScreenCaptureRequest, availability};
use crate::capture::source_id::NativeScreenSource;
use crate::host::protocol::ScreenStartError;
use crate::preview::mac::{read_nv12, snapshot_pixel_buffer};
use crate::preview::snapshot::{RgbaSnapshot, ScreenSnapshotter, SnapshotError};
use crate::preview::surface::{PreviewHold, SurfaceIdentity, SurfaceLayout, SurfacePixelFormat};
use crate::video::encode::Nv12Frame;
use crate::video::format::core_video::{
    CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE, CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE,
};
use crate::video::lease::{
    ColorMetadata, ColorRange, CvPixelBufferSlot, FrameMailbox, RetainedCvPixelBuffer,
};

const CV_PIXEL_FORMAT_32BGRA: u32 = kCVPixelFormatType_32BGRA;

struct RetainedIoSurface {
    _surface: CFRetained<objc2_io_surface::IOSurfaceRef>,
}

unsafe impl Send for RetainedIoSurface {}

pub struct MacFrame {
    buffer: RetainedCvPixelBuffer,
    width: u32,
    height: u32,
    timestamp_us: i64,
    color: ColorMetadata,
}

impl ScreenFrame for MacFrame {
    fn timestamp_us(&self) -> i64 {
        self.timestamp_us
    }

    fn size(&self) -> (u32, u32) {
        (self.width, self.height)
    }

    fn color(&self) -> ColorMetadata {
        self.color
    }

    fn with_nv12(&self, read: &mut dyn FnMut(&Nv12Frame<'_>)) -> Result<(), SnapshotError> {
        let color = self.color;
        read_nv12(self.buffer.pixel_buffer(), &mut |planes| {
            read(&Nv12Frame {
                width: planes.width,
                height: planes.height,
                y: planes.y,
                y_stride: planes.y_stride,
                uv: planes.uv,
                uv_stride: planes.uv_stride,
                color,
            });
        })
    }

    fn snapshot(
        &self,
        snapshotter: &mut ScreenSnapshotter,
        max_edge: u32,
    ) -> Result<RgbaSnapshot, SnapshotError> {
        snapshot_pixel_buffer(
            snapshotter,
            self.buffer.pixel_buffer(),
            self.color.matrix,
            max_edge,
        )
    }

    fn pixel_buffer(&self) -> Option<&CVPixelBuffer> {
        Some(self.buffer.pixel_buffer())
    }

    fn preview_source(&self) -> Option<PreviewSource<'_>> {
        let pixel_buffer = self.buffer.pixel_buffer();
        let format = match CVPixelBufferGetPixelFormatType(pixel_buffer) {
            CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE
            | CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE => SurfacePixelFormat::Nv12,
            CV_PIXEL_FORMAT_32BGRA => SurfacePixelFormat::Bgra,
            _ => return None,
        };
        let surface = CVPixelBufferGetIOSurface(Some(pixel_buffer))?;
        let handle: &objc2_io_surface::IOSurfaceRef =
            unsafe { &*(&raw const *surface).cast::<objc2_io_surface::IOSurfaceRef>() };
        Some(PreviewSource {
            identity: SurfaceIdentity::retained(
                u64::from(handle.id()),
                RetainedIoSurface {
                    _surface: handle.retain(),
                },
            ),
            hold: PreviewHold::new(self.buffer.clone()),
            surface: PreviewSurface {
                layout: SurfaceLayout::whole(self.width, self.height, format),
                color: self.color,
                planes: Vec::new(),
                modifier: None,
                handle,
            },
        })
    }
}

pub struct MacCapture {
    capture: MacScreenCapture,
    mailbox: Arc<FrameMailbox<CvPixelBufferSlot>>,
}

fn start_failure(source_id: &str, detail: String) -> StartFailure {
    if !availability().screen_recording_granted {
        return StartFailure::new(ScreenStartError::PermissionDenied, detail);
    }
    if NativeScreenSource::parse(source_id).is_err() {
        return StartFailure::new(ScreenStartError::SourceUnavailable, detail);
    }
    StartFailure::new(ScreenStartError::Failed, detail)
}

fn capture_request(request: &ScreenRequest) -> MacScreenCaptureRequest {
    MacScreenCaptureRequest {
        source_id: request.source_id.clone(),
        frame_rate: request.frame_rate,
        max_width: request.max_size.map(|(width, _)| width),
        max_height: request.max_size.map(|(_, height)| height),
        capture_cursor: cursor_visible(request.cursor, &request.source_id),
        color_range: ColorRange::Limited,
    }
}

impl CaptureBackend for MacCapture {
    type Frame = MacFrame;

    fn start(
        request: &ScreenRequest,
        watch: Arc<CaptureWatch>,
        _cancel: &AtomicBool,
    ) -> Result<Self, StartFailure> {
        if !matches!(
            NativeScreenSource::parse(&request.source_id),
            Ok(NativeScreenSource::Desktop(_))
        ) {
            return Err(StartFailure::new(
                ScreenStartError::SourceUnavailable,
                format!("{} is not a macOS capture source", request.source_id),
            ));
        }
        let mailbox = Arc::new(FrameMailbox::<CvPixelBufferSlot>::default());
        let sink: MacFrameSink = mailbox.clone();
        let capture = MacScreenCapture::start(capture_request(request), sink, watch)
            .map_err(|detail| start_failure(&request.source_id, detail))?;
        Ok(Self { capture, mailbox })
    }

    fn next_frame(&self, timeout: Duration) -> Option<MacFrame> {
        let lease = self.mailbox.take_newest(timeout)?;
        let metadata = *lease.metadata();
        let buffer = lease.resource().pixel_buffer()?;
        Some(MacFrame {
            buffer,
            width: metadata.width,
            height: metadata.height,
            timestamp_us: metadata.timestamp_us,
            color: metadata.color,
        })
    }

    fn stop(mut self) {
        self.mailbox.close();
        if let Err(error) = self.capture.stop() {
            eprintln!("fluxer-voice: ScreenCaptureKit stop: {error}");
        }
    }
}
