// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::AtomicBool;
use std::sync::{Arc, Mutex, PoisonError};
use std::time::Duration;

use windows::Win32::Graphics::Direct3D11::{ID3D11Device, ID3D11DeviceContext};

use super::{
    CaptureBackend, CaptureWatch, PreviewSource, PreviewSurface, ScreenFrame, ScreenRequest,
    StartFailure, cursor_visible,
};
use crate::capture::source_id::NativeScreenSource;
use crate::capture::win::{ScreenCaptureRequest, WindowsFrameSink, WindowsScreenCapture};
use crate::host::protocol::ScreenStartError;
use crate::preview::snapshot::{RgbaSnapshot, ScreenSnapshotter, SnapshotError};
use crate::preview::surface::{PreviewHold, SurfaceLayout, SurfacePixelFormat};
use crate::preview::win::{D3d11Readback, SharedNv12Frame};
use crate::video::encode::d3d11::D3d11Frame;
use crate::video::encode::gpu::GpuFrameSource;
use crate::video::encode::{EncodeInput, Nv12Frame, candidates};
use crate::video::gpu_scheduling::{GpuSchedulingReport, process_scheduling_class};
use crate::video::hw_probe::{Backend, hardware_encoders};
use crate::video::lease::{ColorMetadata, D3d11Nv12Texture, FrameLease, FrameMailbox, PixelFormat};

pub struct WindowsFrame {
    lease: FrameLease<D3d11Nv12Texture>,
    readback: Arc<Mutex<D3d11Readback>>,
}

impl WindowsFrame {
    fn devices(&self) -> Result<(ID3D11Device, ID3D11DeviceContext), SnapshotError> {
        let texture = self.lease.resource().texture();
        let device = unsafe { texture.GetDevice() }
            .map_err(|error| SnapshotError::Readback(error.code().0))?;
        let context = unsafe { device.GetImmediateContext() }
            .map_err(|error| SnapshotError::Readback(error.code().0))?;
        Ok((device, context))
    }

    fn shared(&self) -> SharedNv12Frame<'_> {
        let resource = self.lease.resource();
        let color = self.color();
        SharedNv12Frame {
            texture: resource.texture(),
            keyed_mutex: resource.keyed_mutex(),
            matrix: color.matrix,
            range: color.range,
        }
    }
}

impl ScreenFrame for WindowsFrame {
    fn timestamp_us(&self) -> i64 {
        self.lease.metadata().timestamp_us
    }

    fn size(&self) -> (u32, u32) {
        let metadata = self.lease.metadata();
        (metadata.width, metadata.height)
    }

    fn color(&self) -> ColorMetadata {
        self.lease.metadata().color
    }

    fn gpu_source(&self) -> GpuFrameSource {
        let metadata = self.lease.metadata();
        GpuFrameSource::D3d11 {
            adapter_luid: metadata.adapter_luid,
            format: metadata.format,
        }
    }

    fn with_gpu(&self, encode: &mut dyn FnMut(EncodeInput<'_>)) -> bool {
        let resource = self.lease.resource();
        let metadata = self.lease.metadata();
        encode(EncodeInput::D3d11(&D3d11Frame {
            texture: resource.texture(),
            shared_handle: resource.shared_handle(),
            adapter_luid: metadata.adapter_luid,
            width: metadata.width,
            height: metadata.height,
            format: metadata.format,
        }));
        true
    }

    fn preview_source(&self) -> Option<PreviewSource<'_>> {
        let retained = self.lease.try_retain()?;
        let metadata = self.lease.metadata();
        let handle = self.lease.resource().shared_handle();
        Some(PreviewSource {
            identity: self.lease.identity(),
            hold: PreviewHold::new(retained),
            surface: PreviewSurface {
                layout: SurfaceLayout::whole(
                    metadata.width,
                    metadata.height,
                    match metadata.format {
                        PixelFormat::Nv12 => SurfacePixelFormat::Nv12,
                        PixelFormat::Bgra => SurfacePixelFormat::Bgra,
                    },
                ),
                color: metadata.color,
                planes: Vec::new(),
                modifier: None,
                handle,
            },
        })
    }

    fn with_nv12(&self, read: &mut dyn FnMut(&Nv12Frame<'_>)) -> Result<(), SnapshotError> {
        let (device, context) = self.devices()?;
        let color = self.color();
        let mut readback = self.readback.lock().unwrap_or_else(PoisonError::into_inner);
        readback.read_nv12(&device, &context, &self.shared(), &mut |planes| {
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
        let (device, context) = self.devices()?;
        self.readback
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .snapshot_nv12(snapshotter, &device, &context, &self.shared(), max_edge)
    }
}

fn first_encoder(request: &ScreenRequest) -> Option<Backend> {
    let codec = request.encodable_codecs().into_iter().next()?;
    candidates(codec, hardware_encoders(), request.encoder_mode, &[])
        .first()
        .map(|candidate| candidate.backend)
}

fn capture_request(request: &ScreenRequest, encoder: Option<Backend>) -> ScreenCaptureRequest {
    ScreenCaptureRequest {
        source_id: request.source_id.clone(),
        frame_rate: request.frame_rate,
        max_width: request.max_size.map(|(width, _)| width),
        max_height: request.max_size.map(|(_, height)| height),
        capture_cursor: cursor_visible(request.cursor, &request.source_id),
        request_borderless: true,
        encoder,
    }
}

pub struct WindowsCapture {
    capture: WindowsScreenCapture,
    mailbox: Arc<FrameMailbox<D3d11Nv12Texture>>,
    readback: Arc<Mutex<D3d11Readback>>,
}

impl CaptureBackend for WindowsCapture {
    type Frame = WindowsFrame;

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
                format!("{} is not a Windows capture source", request.source_id),
            ));
        }
        let mailbox = Arc::new(FrameMailbox::<D3d11Nv12Texture>::default());
        let sink: WindowsFrameSink = mailbox.clone();
        let encoder = first_encoder(request);
        let capture = WindowsScreenCapture::start(capture_request(request, encoder), sink, watch)
            .map_err(|detail| StartFailure::new(ScreenStartError::Failed, detail))?;
        Ok(Self {
            capture,
            mailbox,
            readback: Arc::new(Mutex::new(D3d11Readback::new())),
        })
    }

    fn next_frame(&self, timeout: Duration) -> Option<WindowsFrame> {
        let lease = self.mailbox.take_newest(timeout)?;
        Some(WindowsFrame {
            lease,
            readback: Arc::clone(&self.readback),
        })
    }

    fn gpu_scheduling(&self) -> GpuSchedulingReport {
        GpuSchedulingReport {
            hardware_scheduling: self.capture.started().hardware_scheduling,
            scheduling_class: process_scheduling_class(),
        }
    }

    fn stop(mut self) {
        self.mailbox.close();
        if let Err(error) = self.capture.stop() {
            eprintln!("fluxer-voice: Windows Graphics Capture stop: {error}");
        }
    }
}
