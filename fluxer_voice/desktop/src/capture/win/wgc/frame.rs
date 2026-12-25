// SPDX-License-Identifier: AGPL-3.0-or-later

use super::gpu::{
    WgcConversionRequest, WgcDevice, WgcGpuPreparation, WgcGpuPrepared, WgcGpuRuntimeFailure,
};
use super::{
    TIME_SPAN_TICK_NANOS, TIME_SPAN_TICKS_PER_MICROSECOND, WGC_FRAME_POOL_BUFFERS,
    WGC_MAX_CONSECUTIVE_FRAME_FAILURES, WGC_MAX_DIMENSION, WgcCaptureFormat, WgcDropReason,
    WgcFrameFailure, WgcFrameFailureKind, WgcRuntime, lock, pack_i32_pair, pack_u32_pair,
};
use crate::capture::win::nv12_gpu::{Nv12Conversion, Nv12ConvertedFrame, Nv12OutputQuarantine};
use std::sync::Arc;
use std::sync::atomic::Ordering;
use windows::Graphics::Capture::{Direct3D11CaptureFrame, Direct3D11CaptureFramePool};
use windows::Graphics::DirectX::Direct3D11::{IDirect3DDevice, IDirect3DSurface};
use windows::Graphics::SizeInt32;
use windows::Win32::Graphics::Direct3D11::ID3D11Texture2D;
use windows::Win32::System::WinRT::Direct3D11::IDirect3DDxgiInterfaceAccess;
use windows::core::Interface;

pub(super) fn on_frame_arrived(runtime: &WgcRuntime) {
    if runtime.stop_requested.load(Ordering::Acquire) {
        return;
    }
    runtime.signal_frame_arrival();
}

struct WgcNewestFrame {
    frame: Direct3D11CaptureFrame,
    preceding_failure: Option<WgcFrameFailureReport>,
}

enum WgcFrameDrainOutcome {
    Empty,
    Failed(WgcFrameFailureReport),
    Ready(WgcNewestFrame),
}

pub(super) fn service_frame_arrivals(
    runtime: &Arc<WgcRuntime>,
    frame_pool: &Direct3D11CaptureFramePool,
) {
    if runtime.stop_requested.load(Ordering::Acquire) {
        return;
    }
    if runtime.frame_control_armed.load(Ordering::Acquire) {
        return;
    }
    let drained_sequence = runtime.frame_drained_sequence.load(Ordering::Acquire);
    let arrival_sequence = runtime.frame_arrival_sequence.load(Ordering::Acquire);
    if arrival_sequence == drained_sequence {
        return;
    }
    assert!(arrival_sequence > drained_sequence);
    let pending = arrival_sequence - drained_sequence;
    let attempts = pending.min(WGC_FRAME_POOL_BUFFERS as u64);
    let overflow = pending - attempts;
    if overflow > 0 {
        runtime.note_dropped_frames(WgcDropReason::NewestWins, overflow);
    }
    let outcome = drain_newest_frame(runtime, frame_pool, attempts as u32);
    runtime
        .frame_drained_sequence
        .store(arrival_sequence, Ordering::Release);
    match outcome {
        WgcFrameDrainOutcome::Empty => {}
        WgcFrameDrainOutcome::Failed(failure) => {
            runtime.note_dropped_frame(WgcDropReason::FrameAcquisitionFailure);
            record_frame_failure(runtime, failure.failure, failure.recovery_required);
        }
        WgcFrameDrainOutcome::Ready(newest) => process_worker_frame(runtime, newest),
    }
}

fn drain_newest_frame(
    runtime: &WgcRuntime,
    frame_pool: &Direct3D11CaptureFramePool,
    attempts: u32,
) -> WgcFrameDrainOutcome {
    assert!(attempts > 0 && attempts <= WGC_FRAME_POOL_BUFFERS as u32);
    let mut newest = match frame_pool.TryGetNextFrame() {
        Ok(frame) => frame,
        Err(error) if error.code().0 == 0 => {
            runtime.note_post_drain_empty();
            return WgcFrameDrainOutcome::Empty;
        }
        Err(error) => {
            return WgcFrameDrainOutcome::Failed(frame_acquisition_failure(
                runtime,
                WgcFrameFailureKind::TryGetNextFrame,
                error.code().0,
            ));
        }
    };
    let mut preceding_failure = None;
    for _ in 1..attempts {
        let next = match frame_pool.TryGetNextFrame() {
            Ok(frame) => frame,
            Err(error) if error.code().0 == 0 => {
                runtime.note_post_drain_empty();
                break;
            }
            Err(error) => {
                runtime.note_dropped_frame(WgcDropReason::FrameAcquisitionFailure);
                preceding_failure = Some(frame_acquisition_failure(
                    runtime,
                    WgcFrameFailureKind::TryGetNextFrameAfterDrain,
                    error.code().0,
                ));
                break;
            }
        };
        runtime.note_dropped_frame(WgcDropReason::NewestWins);
        if let Err(error) = newest.Close() {
            preceding_failure = Some(WgcFrameFailureReport::new(WgcFrameFailure::hresult(
                WgcFrameFailureKind::FrameClose,
                error.code().0,
            )));
        }
        newest = next;
    }
    WgcFrameDrainOutcome::Ready(WgcNewestFrame {
        frame: newest,
        preceding_failure,
    })
}

fn frame_acquisition_failure(
    runtime: &WgcRuntime,
    kind: WgcFrameFailureKind,
    hresult: i32,
) -> WgcFrameFailureReport {
    let failure = WgcFrameFailure::hresult(kind, hresult);
    if runtime.removed_gpu_detected() {
        return WgcFrameFailureReport::recovery(failure);
    }
    WgcFrameFailureReport::new(failure)
}

fn process_worker_frame(runtime: &Arc<WgcRuntime>, newest: WgcNewestFrame) {
    let WgcNewestFrame {
        frame,
        preceding_failure,
    } = newest;
    if runtime.stop_requested.load(Ordering::Acquire) {
        let close = frame.Close().map_err(|error| {
            WgcFrameFailure::hresult(WgcFrameFailureKind::FrameClose, error.code().0)
        });
        if let Some(failure) = merge_frame_failures(preceding_failure, close.err()) {
            runtime.record_stopping_frame_failure(failure.failure);
        }
        return;
    }
    let processing = match frame.ContentSize() {
        Ok(content_size) => match validate_frame_size(content_size) {
            Ok(frame_size) => process_captured_frame(runtime, &frame, frame_size),
            Err(failure) => Err(WgcFrameFailureReport::new(failure)),
        },
        Err(error) => Err(WgcFrameFailureReport::new(WgcFrameFailure::hresult(
            WgcFrameFailureKind::ContentSize,
            error.code().0,
        ))),
    };
    let close = frame
        .Close()
        .map_err(|error| WgcFrameFailure::hresult(WgcFrameFailureKind::FrameClose, error.code().0));
    match complete_captured_frame(runtime, processing, preceding_failure, close) {
        Some(failure) => record_frame_failure(runtime, failure.failure, failure.recovery_required),
        None => runtime.reset_frame_failures(),
    }
}

fn record_frame_failure(runtime: &WgcRuntime, failure: WgcFrameFailure, recovery_required: bool) {
    let failures = runtime.note_frame_failure();
    if recovery_required || failures >= WGC_MAX_CONSECUTIVE_FRAME_FAILURES {
        runtime.defer_frame_recovery(failure);
        runtime.reset_frame_failures();
        return;
    }
    if failures == 1 {
        runtime.defer_frame_diagnostic(failure);
    }
}

#[derive(Clone, Copy)]
struct WgcFrameFailureReport {
    failure: WgcFrameFailure,
    recovery_required: bool,
}

impl WgcFrameFailureReport {
    fn new(failure: WgcFrameFailure) -> Self {
        Self {
            failure,
            recovery_required: false,
        }
    }

    fn recovery(failure: WgcFrameFailure) -> Self {
        Self {
            failure,
            recovery_required: true,
        }
    }

    fn with_independent_close(mut self, hresult: i32) -> Self {
        self.failure = self.failure.with_independent_close(hresult);
        self
    }
}

#[derive(Clone, Copy)]
enum WgcFrameProcessingOutcome {
    Delivered,
    Dropped(WgcDropReason),
}

fn complete_captured_frame(
    runtime: &WgcRuntime,
    processing: Result<WgcFrameProcessingOutcome, WgcFrameFailureReport>,
    preceding_failure: Option<WgcFrameFailureReport>,
    close: Result<(), WgcFrameFailure>,
) -> Option<WgcFrameFailureReport> {
    let processing_failure = match processing {
        Ok(WgcFrameProcessingOutcome::Delivered) => None,
        Ok(WgcFrameProcessingOutcome::Dropped(reason)) => {
            runtime.note_dropped_frame(reason);
            None
        }
        Err(failure) => {
            runtime.note_dropped_frame(WgcDropReason::ProcessingFailure);
            Some(failure)
        }
    };
    let primary = merge_preceding_failure(preceding_failure, processing_failure);
    merge_frame_failures(primary, close.err())
}

fn merge_preceding_failure(
    preceding: Option<WgcFrameFailureReport>,
    processing: Option<WgcFrameFailureReport>,
) -> Option<WgcFrameFailureReport> {
    match (preceding, processing) {
        (Some(preceding), Some(mut processing))
            if matches!(preceding.failure.kind, WgcFrameFailureKind::FrameClose) =>
        {
            processing.recovery_required |= preceding.recovery_required;
            Some(processing.with_independent_close(preceding.failure.data as i32))
        }
        (Some(mut preceding), Some(processing)) => {
            preceding.recovery_required |= processing.recovery_required;
            Some(preceding)
        }
        (Some(preceding), None) => Some(preceding),
        (None, processing) => processing,
    }
}

fn merge_frame_failures(
    primary: Option<WgcFrameFailureReport>,
    close: Option<WgcFrameFailure>,
) -> Option<WgcFrameFailureReport> {
    match (primary, close) {
        (Some(primary), Some(close)) => {
            assert!(matches!(close.kind, WgcFrameFailureKind::FrameClose));
            Some(primary.with_independent_close(close.data as i32))
        }
        (Some(primary), None) => Some(primary),
        (None, Some(close)) => Some(WgcFrameFailureReport::new(close)),
        (None, None) => None,
    }
}

#[derive(Clone, Copy)]
struct WgcFrameSize {
    width: u32,
    height: u32,
}

impl WgcFrameSize {
    fn pool_size(self) -> SizeInt32 {
        SizeInt32 {
            Width: self.width as i32,
            Height: self.height as i32,
        }
    }
}

fn validate_frame_size(content_size: SizeInt32) -> Result<WgcFrameSize, WgcFrameFailure> {
    let invalid = || {
        WgcFrameFailure::new(
            WgcFrameFailureKind::InvalidFrameSize,
            pack_i32_pair(content_size.Width, content_size.Height),
        )
    };
    if content_size.Width <= 0 || content_size.Height <= 0 {
        return Err(invalid());
    }
    let width = content_size.Width as u32;
    let height = content_size.Height as u32;
    if width > WGC_MAX_DIMENSION || height > WGC_MAX_DIMENSION {
        return Err(invalid());
    }
    Ok(WgcFrameSize { width, height })
}

fn process_captured_frame(
    runtime: &Arc<WgcRuntime>,
    frame: &Direct3D11CaptureFrame,
    frame_size: WgcFrameSize,
) -> Result<WgcFrameProcessingOutcome, WgcFrameFailureReport> {
    if request_frame_pool_resize(runtime, frame_size) {
        return Ok(WgcFrameProcessingOutcome::Dropped(
            WgcDropReason::FramePoolResize,
        ));
    }
    let timestamp_ticks = frame_timestamp_ticks(frame).map_err(WgcFrameFailureReport::new)?;
    let timestamp_ns = u64::try_from(timestamp_ticks)
        .unwrap_or(0)
        .saturating_mul(TIME_SPAN_TICK_NANOS);
    if !runtime.claim_pacing_slot(timestamp_ns) {
        return Ok(WgcFrameProcessingOutcome::Dropped(WgcDropReason::Pacing));
    }
    let timestamp_us = timestamp_ticks / TIME_SPAN_TICKS_PER_MICROSECOND;
    let surface = frame.Surface().map_err(|error| {
        WgcFrameFailureReport::new(WgcFrameFailure::hresult(
            WgcFrameFailureKind::Surface,
            error.code().0,
        ))
    })?;
    let source_texture = surface_to_texture(&surface).map_err(WgcFrameFailureReport::new)?;
    emit_nv12_from_texture(runtime, &source_texture, timestamp_us)
}

fn emit_nv12_from_texture(
    runtime: &Arc<WgcRuntime>,
    source_texture: &ID3D11Texture2D,
    timestamp_us: i64,
) -> Result<WgcFrameProcessingOutcome, WgcFrameFailureReport> {
    let request = WgcConversionRequest {
        source_texture,
        output_width: runtime.output_width,
        output_height: runtime.output_height,
        frame_rate: runtime.frame_rate,
        capture_format: runtime.capture_format(),
    };
    let mut gpu = lock(&runtime.gpu);
    let mut conversion = gpu.convert(request);
    let mut preparation = None;
    if let Some((width, height)) = conversion
        .as_ref()
        .err()
        .and_then(|error| error.preparation_descriptor_geometry())
    {
        let prepared = gpu.prepare(gpu_preparation(
            runtime,
            width,
            height,
            request.capture_format,
        ));
        if prepared.is_ok() {
            conversion = gpu.convert(request);
        }
        preparation = Some(prepared);
    }
    drop(gpu);
    match preparation {
        None => {}
        Some(Ok(prepared)) => note_gpu_prepared(runtime, prepared),
        Some(Err(error)) => report_gpu_rebuild_failure(
            runtime,
            &format!("WGC texture descriptor geometry preparation failed: {error}"),
        ),
    }
    let frame = match conversion {
        Ok(Nv12Conversion::Frame(frame)) => frame,
        Ok(Nv12Conversion::Backpressured) => {
            return Ok(WgcFrameProcessingOutcome::Dropped(
                WgcDropReason::Nv12OutputBackpressure,
            ));
        }
        Ok(Nv12Conversion::OutputQuarantined(quarantine)) => {
            runtime.defer_nv12_output_repair(quarantine);
            return Ok(WgcFrameProcessingOutcome::Dropped(
                WgcDropReason::Nv12OutputQuarantine,
            ));
        }
        Err(error) => {
            if error.preparation_descriptor_geometry().is_some() {
                return Ok(WgcFrameProcessingOutcome::Dropped(
                    WgcDropReason::ProcessingFailure,
                ));
            }
            let failure = wgc_gpu_failure(error);
            if error.device_removed() {
                return Err(WgcFrameFailureReport::recovery(failure));
            }
            return Err(WgcFrameFailureReport::new(failure));
        }
    };
    publish_nv12_frame(runtime, frame, timestamp_us)
}

fn publish_nv12_frame(
    runtime: &WgcRuntime,
    frame: Nv12ConvertedFrame,
    timestamp_us: i64,
) -> Result<WgcFrameProcessingOutcome, WgcFrameFailureReport> {
    let width = frame.width;
    let height = frame.height;
    assert_eq!(width, runtime.output_width);
    assert_eq!(height, runtime.output_height);
    assert_eq!(frame.adapter_luid, runtime.adapter_luid);
    let lease = frame.publish(timestamp_us).map_err(|_| {
        WgcFrameFailureReport::new(WgcFrameFailure::new(WgcFrameFailureKind::FrameMetadata, 0))
    })?;
    if !runtime.frame_sink.offer(lease).delivered() {
        return Ok(WgcFrameProcessingOutcome::Dropped(
            WgcDropReason::SinkRejection,
        ));
    }
    runtime.note_delivered_frame(width, height, timestamp_us);
    Ok(WgcFrameProcessingOutcome::Delivered)
}

fn wgc_gpu_failure(failure: WgcGpuRuntimeFailure) -> WgcFrameFailure {
    match failure {
        WgcGpuRuntimeFailure::SourceTextureFormat { expected, actual } => WgcFrameFailure::new(
            WgcFrameFailureKind::SourceTextureFormat,
            pack_i32_pair(expected, actual),
        ),
        WgcGpuRuntimeFailure::SourceTextureSize { width, height } => WgcFrameFailure::new(
            WgcFrameFailureKind::SourceTextureSize,
            pack_u32_pair(width, height),
        ),
        WgcGpuRuntimeFailure::SourceDescriptorTooSmall { width, height } => WgcFrameFailure::new(
            WgcFrameFailureKind::SourceDescriptorTooSmall,
            pack_u32_pair(width, height),
        ),
        WgcGpuRuntimeFailure::PreparedDescriptorGeometryChanged { width, height } => {
            WgcFrameFailure::new(
                WgcFrameFailureKind::PreparedDescriptorGeometryChanged,
                pack_u32_pair(width, height),
            )
        }
        WgcGpuRuntimeFailure::PreparedResourcesMissing { .. } => {
            WgcFrameFailure::new(WgcFrameFailureKind::PreparedResourcesMissing, 0)
        }
        WgcGpuRuntimeFailure::Nv12VideoProcessor(failure) => WgcFrameFailure::new(
            WgcFrameFailureKind::Nv12VideoProcessor,
            pack_i32_pair(failure.blt_hresult(), failure.device_hresult()),
        ),
    }
}

fn frame_control_work_pending(runtime: &WgcRuntime) -> bool {
    runtime.pending_frame_failures.has_pending()
        || runtime.gpu_rebuild_requested.load(Ordering::Acquire)
        || runtime.frame_pool_resize_requested.load(Ordering::Acquire)
        || runtime.nv12_output_repair_pending.load(Ordering::Acquire) != 0
}

struct WgcFrameControlArm<'a> {
    runtime: &'a WgcRuntime,
}

impl Drop for WgcFrameControlArm<'_> {
    fn drop(&mut self) {
        self.runtime
            .frame_control_armed
            .store(frame_control_work_pending(self.runtime), Ordering::Release);
    }
}

pub(super) fn service_frame_control(
    runtime: &Arc<WgcRuntime>,
    frame_pool: &Direct3D11CaptureFramePool,
) {
    if !frame_control_work_pending(runtime) {
        return;
    }
    runtime.frame_control_armed.store(true, Ordering::Release);
    let control_arm = WgcFrameControlArm { runtime };
    if runtime.stop_requested.load(Ordering::Acquire) {
        return;
    }
    if let Some(failure) = runtime.pending_frame_failures.recovery.take() {
        runtime.request_device_recovery(&failure.message());
    }
    if runtime.stop_requested.load(Ordering::Acquire) {
        return;
    }
    if let Some(failure) = runtime.pending_frame_failures.diagnostic.take() {
        runtime.diagnostic(&failure.message());
    }
    let output_repair = runtime.nv12_output_repair_pending.swap(0, Ordering::AcqRel);
    if output_repair != 0 {
        let quarantine = Nv12OutputQuarantine::from_code(output_repair)
            .expect("a queued NV12 output repair has a valid quarantine code");
        runtime.request_nv12_output_repair(quarantine);
    }
    if runtime.stop_requested.load(Ordering::Acquire) {
        return;
    }
    if runtime.gpu_rebuild_requested.swap(false, Ordering::AcqRel) {
        rebuild_gpu(runtime, frame_pool);
        return;
    }
    if runtime.frame_pool_resize_requested.load(Ordering::Acquire) {
        recreate_requested_frame_pool(runtime, frame_pool);
    }
    drop(control_arm);
}

fn rebuild_gpu(runtime: &Arc<WgcRuntime>, frame_pool: &Direct3D11CaptureFramePool) {
    let size = match requested_pool_size(runtime) {
        Ok(size) => size,
        Err(error) => {
            report_gpu_rebuild_failure(runtime, &error);
            return;
        }
    };
    let recreation = match rebuild_gpu_resources(runtime, frame_pool, size) {
        Ok(recreation) => recreation,
        Err(error) => {
            report_gpu_rebuild_failure(runtime, &error);
            return;
        }
    };
    runtime.reset_frame_failures();
    runtime
        .device_rebuild_awaiting_frame
        .store(true, Ordering::Release);
    if let Some(error) = recreation.hdr_failure {
        runtime.diagnostic(&format!(
            "WGC HDR device rebuild failed, using SDR: {error}"
        ));
    }
    runtime.diagnostic(&format!(
        "WGC D3D11 device and frame pool rebuilt for {}x{}",
        size.Width, size.Height
    ));
}

fn rebuild_gpu_resources(
    runtime: &Arc<WgcRuntime>,
    frame_pool: &Direct3D11CaptureFramePool,
    size: SizeInt32,
) -> Result<WgcFramePoolRecreation, String> {
    let mut device = WgcDevice::create(runtime.target(), runtime.capture_format())
        .map_err(|error| format!("WGC D3D11 device rebuild failed: {error}"))?;
    let replacement_adapter_luid = device.adapter_luid();
    if replacement_adapter_luid != runtime.adapter_luid {
        return Err(format!(
            "WGC D3D11 adapter changed from {:#018x} to {replacement_adapter_luid:#018x}; capture restart is required",
            runtime.adapter_luid
        ));
    }
    for warning in device.take_warnings() {
        runtime.diagnostic(&format!("WGC device: {warning}"));
    }
    let winrt_device = device.winrt_device();
    let recreation =
        recreate_frame_pool_for_device(frame_pool, &winrt_device, runtime.capture_format(), size)
            .map_err(|error| format!("WGC frame pool device rebuild failed: {error}"))?;
    let replaced = lock(&runtime.gpu).replace_device(device);
    store_frame_pool_state(runtime, size, recreation.capture_format);
    replaced
        .map_err(|error| format!("WGC GPU replacement after device rebuild failed: {error}"))?;
    Ok(recreation)
}

fn gpu_preparation(
    runtime: &WgcRuntime,
    width: u32,
    height: u32,
    capture_format: WgcCaptureFormat,
) -> WgcGpuPreparation {
    assert!(width >= 2 && height >= 2);
    assert!(width <= WGC_MAX_DIMENSION && height <= WGC_MAX_DIMENSION);
    assert!(width.is_multiple_of(2) && height.is_multiple_of(2));
    WgcGpuPreparation {
        descriptor_width: width,
        descriptor_height: height,
        output_width: runtime.output_width,
        output_height: runtime.output_height,
        frame_rate: runtime.frame_rate,
        capture_format,
    }
}

fn note_gpu_prepared(runtime: &WgcRuntime, prepared: WgcGpuPrepared) {
    match prepared {
        WgcGpuPrepared::Unchanged => {}
        WgcGpuPrepared::CpuConversion(reason) => runtime.diagnostic(&format!(
            "WGC converts frames on the CPU, the D3D11 video processor is unavailable: {reason}"
        )),
    }
}

fn store_frame_pool_state(runtime: &WgcRuntime, size: SizeInt32, capture_format: WgcCaptureFormat) {
    assert!(size.Width > 0 && size.Height > 0);
    runtime.set_capture_format(capture_format);
    runtime.pool_width.store(size.Width, Ordering::Release);
    runtime.pool_height.store(size.Height, Ordering::Release);
    runtime
        .frame_pool_resize_requested
        .store(false, Ordering::Release);
}

fn requested_pool_size(runtime: &WgcRuntime) -> Result<SizeInt32, String> {
    let stored = if runtime.frame_pool_resize_requested.load(Ordering::Acquire) {
        SizeInt32 {
            Width: runtime.pending_pool_width.load(Ordering::Acquire),
            Height: runtime.pending_pool_height.load(Ordering::Acquire),
        }
    } else {
        SizeInt32 {
            Width: runtime.pool_width.load(Ordering::Acquire),
            Height: runtime.pool_height.load(Ordering::Acquire),
        }
    };
    validate_frame_size(stored)
        .map(WgcFrameSize::pool_size)
        .map_err(|failure| {
            format!(
                "WGC stored frame pool size is invalid: {}",
                failure.message()
            )
        })
}

fn report_gpu_rebuild_failure(runtime: &Arc<WgcRuntime>, detail: &str) {
    runtime.diagnostic(detail);
    runtime.request_device_recovery(detail);
}

struct WgcFramePoolRecreation {
    capture_format: WgcCaptureFormat,
    hdr_failure: Option<String>,
}

fn recreate_frame_pool_for_device(
    frame_pool: &Direct3D11CaptureFramePool,
    winrt_device: &IDirect3DDevice,
    capture_format: WgcCaptureFormat,
    size: SizeInt32,
) -> Result<WgcFramePoolRecreation, String> {
    match frame_pool.Recreate(
        winrt_device,
        capture_format.pixel_format(),
        WGC_FRAME_POOL_BUFFERS,
        size,
    ) {
        Ok(()) => Ok(WgcFramePoolRecreation {
            capture_format,
            hdr_failure: None,
        }),
        Err(primary) if capture_format == WgcCaptureFormat::HdrRgba16Float => {
            frame_pool
                .Recreate(
                    winrt_device,
                    WgcCaptureFormat::SdrBgra8.pixel_format(),
                    WGC_FRAME_POOL_BUFFERS,
                    size,
                )
                .map_err(|fallback| {
                    format!(
                        "WGC HDR frame pool recreation failed ({primary}); SDR recreation failed ({fallback})"
                    )
                })?;
            Ok(WgcFramePoolRecreation {
                capture_format: WgcCaptureFormat::SdrBgra8,
                hdr_failure: Some(primary.to_string()),
            })
        }
        Err(error) => Err(format!("WGC frame pool recreation failed: {error}")),
    }
}

fn request_frame_pool_resize(runtime: &WgcRuntime, frame_size: WgcFrameSize) -> bool {
    let content_size = frame_size.pool_size();
    let pool_width = runtime.pool_width.load(Ordering::Acquire);
    let pool_height = runtime.pool_height.load(Ordering::Acquire);
    if content_size.Width == pool_width && content_size.Height == pool_height {
        return false;
    }
    runtime
        .pending_pool_width
        .store(content_size.Width, Ordering::Release);
    runtime
        .pending_pool_height
        .store(content_size.Height, Ordering::Release);
    runtime
        .frame_pool_resize_requested
        .store(true, Ordering::Release);
    runtime.frame_control_armed.store(true, Ordering::Release);
    true
}

fn recreate_requested_frame_pool(
    runtime: &Arc<WgcRuntime>,
    frame_pool: &Direct3D11CaptureFramePool,
) {
    let content_size = match requested_pool_size(runtime) {
        Ok(content_size) => content_size,
        Err(error) => {
            report_frame_pool_recreation_failure(runtime, &error);
            return;
        }
    };
    let winrt_device = lock(&runtime.gpu).winrt_device();
    let recreation = match recreate_frame_pool_for_device(
        frame_pool,
        &winrt_device,
        runtime.capture_format(),
        content_size,
    ) {
        Ok(recreation) => recreation,
        Err(error) => {
            report_frame_pool_recreation_failure(
                runtime,
                &format!(
                    "WGC frame pool recreate failed for {}x{}: {error}",
                    content_size.Width, content_size.Height
                ),
            );
            return;
        }
    };
    store_frame_pool_state(runtime, content_size, recreation.capture_format);
    match recreation.hdr_failure {
        Some(error) => runtime.diagnostic(&format!(
            "WGC HDR frame pool resize failed, using SDR: {error}"
        )),
        None => runtime.diagnostic(&format!(
            "WGC frame pool recreated for {}x{}",
            content_size.Width, content_size.Height
        )),
    }
}

fn report_frame_pool_recreation_failure(runtime: &Arc<WgcRuntime>, detail: &str) {
    runtime.diagnostic(detail);
    runtime
        .frame_pool_resize_requested
        .store(true, Ordering::Release);
    runtime.request_device_recovery(detail);
}

fn surface_to_texture(surface: &IDirect3DSurface) -> Result<ID3D11Texture2D, WgcFrameFailure> {
    let access = surface
        .cast::<IDirect3DDxgiInterfaceAccess>()
        .map_err(|error| {
            WgcFrameFailure::hresult(WgcFrameFailureKind::SurfaceInterfaceAccess, error.code().0)
        })?;
    unsafe { access.GetInterface::<ID3D11Texture2D>() }.map_err(|error| {
        WgcFrameFailure::hresult(WgcFrameFailureKind::TextureInterface, error.code().0)
    })
}

fn frame_timestamp_ticks(frame: &Direct3D11CaptureFrame) -> Result<i64, WgcFrameFailure> {
    let time = frame.SystemRelativeTime().map_err(|error| {
        WgcFrameFailure::hresult(WgcFrameFailureKind::SystemRelativeTime, error.code().0)
    })?;
    if time.Duration / TIME_SPAN_TICKS_PER_MICROSECOND <= 0 {
        return Err(WgcFrameFailure::new(
            WgcFrameFailureKind::NonPositiveTimestamp,
            time.Duration,
        ));
    }
    Ok(time.Duration)
}
