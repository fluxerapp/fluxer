// SPDX-License-Identifier: AGPL-3.0-or-later

mod api;
mod hdr;
mod nv12_gpu;
mod target;
mod thread;
mod wgc;

use crate::capture::events::{CaptureEvents, EventGate};
use crate::capture::recovery::DeviceRecoverySnapshot;
use crate::video::format::{clamp_screen_frame_rate, screen_frame_interval};
use crate::video::gpu_scheduling::HardwareScheduling;
use crate::video::hw_probe::Backend;
use crate::video::lease::{D3d11Nv12Texture, FrameSink, PixelFormat};
use std::sync::Arc;
use std::sync::mpsc::{RecvTimeoutError, sync_channel};
use std::thread::JoinHandle;
use std::time::{Duration, Instant};

pub use self::api::BorderlessConsent;
pub use self::wgc::{WgcCaptureFormat, WgcDropCounterSnapshot};

pub type WindowsFrameSink = Arc<dyn FrameSink<D3d11Nv12Texture>>;

const CAPTURE_THREAD_NAME: &str = "fluxer-voice-wgc";
const CAPTURE_START_TIMEOUT: Duration = Duration::from_secs(15);
const CAPTURE_STOP_TIMEOUT: Duration = Duration::from_secs(5);
const CAPTURE_JOIN_POLL_INTERVAL: Duration = Duration::from_millis(5);

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ScreenCaptureRequest {
    pub source_id: String,
    pub frame_rate: u32,
    pub max_width: Option<u32>,
    pub max_height: Option<u32>,
    pub capture_cursor: bool,
    pub request_borderless: bool,
    pub encoder: Option<Backend>,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ScreenCaptureStarted {
    pub width: u32,
    pub height: u32,
    pub frame_rate: u32,
    pub capture_format: WgcCaptureFormat,
    pub output_format: PixelFormat,
    pub hardware_scheduling: HardwareScheduling,
    pub sdr_white_nits: Option<f32>,
    pub session: SessionOptionsApplied,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SessionOptionsApplied {
    pub min_update_interval: bool,
    pub cursor_capture: bool,
    pub secondary_windows: bool,
    pub border_required: bool,
    pub borderless_consent: BorderlessConsent,
}

#[derive(Debug, Clone, PartialEq)]
pub struct CaptureDiagnostics {
    pub started: ScreenCaptureStarted,
    pub frames_delivered: u64,
    pub frames_dropped: u64,
    pub last_width: u32,
    pub last_height: u32,
    pub last_timestamp_us: i64,
    pub capture_format: WgcCaptureFormat,
    pub device_recovery: DeviceRecoverySnapshot,
    pub drops: WgcDropCounterSnapshot,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WgcAvailability {
    pub available: bool,
    pub reason: Option<String>,
    pub min_update_interval: bool,
    pub border_control: bool,
    pub borderless_access_api: bool,
}

pub fn availability() -> WgcAvailability {
    match wgc::wgc_supported() {
        Ok(true) => WgcAvailability {
            available: true,
            reason: None,
            min_update_interval: api::min_update_interval_present(),
            border_control: api::border_control_present(),
            borderless_access_api: api::borderless_access_api_present(),
        },
        Ok(false) => WgcAvailability {
            available: false,
            reason: Some("os-version-too-old".to_owned()),
            min_update_interval: false,
            border_control: false,
            borderless_access_api: false,
        },
        Err(error) => WgcAvailability {
            available: false,
            reason: Some(format!("wgc-capability-query-failed: {error}")),
            min_update_interval: false,
            border_control: false,
            borderless_access_api: false,
        },
    }
}

pub struct WindowsScreenCapture {
    runtime: Arc<wgc::WgcRuntime>,
    started: ScreenCaptureStarted,
    worker: Option<JoinHandle<()>>,
}

impl WindowsScreenCapture {
    pub fn start(
        request: ScreenCaptureRequest,
        frame_sink: WindowsFrameSink,
        events: Arc<dyn CaptureEvents>,
    ) -> Result<Self, String> {
        let frame_rate = clamp_screen_frame_rate(request.frame_rate);
        let gate = Arc::new(EventGate::new(events));
        let start = wgc::WgcStartRequest {
            source_id: request.source_id,
            options: wgc::WgcOptions {
                capture_cursor: request.capture_cursor,
                request_borderless: request.request_borderless,
            },
            requested_width: request.max_width,
            requested_height: request.max_height,
            encoder: request.encoder,
            frame_rate,
            target_frame_interval: screen_frame_interval(frame_rate),
            frame_sink,
            gate: Arc::clone(&gate),
        };
        let (startup_sender, startup_receiver) = sync_channel(1);
        let worker = std::thread::Builder::new()
            .name(CAPTURE_THREAD_NAME.to_owned())
            .spawn(move || wgc::run_capture_thread(start, startup_sender))
            .map_err(|error| format!("failed to spawn the WGC capture thread: {error}"))?;
        match startup_receiver.recv_timeout(CAPTURE_START_TIMEOUT) {
            Ok(Ok((runtime, started))) => Ok(Self {
                runtime,
                started,
                worker: Some(worker),
            }),
            Ok(Err(error)) => {
                gate.close();
                if wait_for_worker(&worker, CAPTURE_STOP_TIMEOUT) {
                    join_worker(worker)?;
                }
                Err(error)
            }
            Err(RecvTimeoutError::Timeout) => {
                gate.close();
                Err(format!(
                    "WGC capture did not start within {} s",
                    CAPTURE_START_TIMEOUT.as_secs()
                ))
            }
            Err(RecvTimeoutError::Disconnected) => {
                gate.close();
                if wait_for_worker(&worker, CAPTURE_STOP_TIMEOUT) {
                    join_worker(worker)?;
                }
                Err("the WGC capture thread exited before it reported its start".to_owned())
            }
        }
    }

    pub fn started(&self) -> ScreenCaptureStarted {
        self.started
    }

    pub fn is_running(&self) -> bool {
        self.worker
            .as_ref()
            .is_some_and(|worker| !worker.is_finished())
    }

    pub fn diagnostics(&self) -> CaptureDiagnostics {
        let (last_width, last_height) = self.runtime.last_dimensions();
        CaptureDiagnostics {
            started: self.started,
            frames_delivered: self.runtime.frame_count(),
            frames_dropped: self.runtime.dropped_count(),
            last_width,
            last_height,
            last_timestamp_us: self.runtime.last_timestamp_us(),
            capture_format: self.runtime.capture_format(),
            device_recovery: self.runtime.device_recovery_snapshot(),
            drops: self.runtime.drop_counter_snapshot(),
        }
    }

    pub fn stop(&mut self) -> Result<(), String> {
        self.runtime.request_stop();
        let Some(worker) = self.worker.take() else {
            return Ok(());
        };
        if !wait_for_worker(&worker, CAPTURE_STOP_TIMEOUT) {
            self.runtime.close_events();
            return Err(format!(
                "the WGC capture thread did not stop within {} ms and was detached",
                CAPTURE_STOP_TIMEOUT.as_millis()
            ));
        }
        let joined = join_worker(worker);
        self.runtime.close_events();
        joined
    }
}

impl Drop for WindowsScreenCapture {
    fn drop(&mut self) {
        self.runtime.request_stop();
        self.runtime.close_events();
        if let Some(worker) = self.worker.take()
            && worker.is_finished()
            && worker.join().is_err()
        {
            eprintln!("fluxer-voice: the WGC capture thread panicked");
        }
    }
}

fn wait_for_worker(worker: &JoinHandle<()>, timeout: Duration) -> bool {
    let deadline = Instant::now() + timeout;
    while !worker.is_finished() {
        let Some(remaining) = deadline.checked_duration_since(Instant::now()) else {
            return false;
        };
        std::thread::park_timeout(remaining.min(CAPTURE_JOIN_POLL_INTERVAL));
    }
    true
}

fn join_worker(worker: JoinHandle<()>) -> Result<(), String> {
    assert!(worker.is_finished());
    worker
        .join()
        .map_err(|_| "the WGC capture thread panicked".to_owned())
}
