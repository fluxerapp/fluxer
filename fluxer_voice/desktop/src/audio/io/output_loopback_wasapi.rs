// SPDX-License-Identifier: AGPL-3.0-or-later

use std::mem::size_of;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::ptr;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{Receiver, SyncSender, TryRecvError, sync_channel};
use std::thread::{self, JoinHandle};

use crate::rt::{PriorityProfile, RealtimePriorityGuard, RtError};
use windows::Win32::Foundation::{HANDLE, WAIT_FAILED, WAIT_OBJECT_0, WAIT_TIMEOUT};
use windows::Win32::Media::Audio::{
    AUDCLNT_BUFFERFLAGS_SILENT, AUDCLNT_SHAREMODE_SHARED, AUDCLNT_STREAMFLAGS_AUTOCONVERTPCM,
    AUDCLNT_STREAMFLAGS_EVENTCALLBACK, AUDCLNT_STREAMFLAGS_LOOPBACK,
    AUDCLNT_STREAMFLAGS_SRC_DEFAULT_QUALITY, IAudioCaptureClient, IAudioClient,
    IMMDeviceEnumerator, MMDeviceEnumerator, WAVEFORMATEX, WAVEFORMATEXTENSIBLE,
    WAVEFORMATEXTENSIBLE_0,
};
use windows::Win32::Media::KernelStreaming::{
    SPEAKER_FRONT_LEFT, SPEAKER_FRONT_RIGHT, WAVE_FORMAT_EXTENSIBLE,
};
use windows::Win32::Media::Multimedia::KSDATAFORMAT_SUBTYPE_IEEE_FLOAT;
use windows::Win32::System::Com::{CLSCTX_ALL, CoCreateInstance};
use windows::Win32::System::Threading::{SetEvent, WaitForMultipleObjects};
use windows::core::PCWSTR;

use crate::audio::io::capture::{WindowsCaptureError, WindowsCaptureStage};
use crate::audio::io::capture_wasapi::{
    CAPTURE_PACKETS_PER_WAKE_MAX, ComApartment, OwnedHandle, parse_endpoint_id,
    wasapi_packet_flags_supported,
};
use crate::audio::io::convert::SAMPLE_RATE_HZ;
use crate::audio::io::output_loopback::{
    OUTPUT_LOOPBACK_PACKET_FRAMES_MAX, OutputLoopbackFailure, OutputLoopbackProducer,
    claim_output_loopback_worker, open_failed, settle_output_loopback_worker,
};

const OUTPUT_LOOPBACK_CHANNELS: u16 = 2;
const OUTPUT_LOOPBACK_BITS_PER_SAMPLE: u16 = 32;
const OUTPUT_LOOPBACK_BLOCK_ALIGN_BYTES: u16 =
    OUTPUT_LOOPBACK_CHANNELS * (OUTPUT_LOOPBACK_BITS_PER_SAMPLE / 8);
const OUTPUT_LOOPBACK_FORMAT_EXTENSION_BYTES: u16 =
    (size_of::<WAVEFORMATEXTENSIBLE>() - size_of::<WAVEFORMATEX>()) as u16;
const OUTPUT_LOOPBACK_BUFFER_DURATION_HNS: i64 = 1_000_000;
const OUTPUT_LOOPBACK_WAIT_TIMEOUT_MS: u32 = 10;
const OUTPUT_LOOPBACK_STREAM_FLAGS: u32 = AUDCLNT_STREAMFLAGS_LOOPBACK
    | AUDCLNT_STREAMFLAGS_EVENTCALLBACK
    | AUDCLNT_STREAMFLAGS_AUTOCONVERTPCM
    | AUDCLNT_STREAMFLAGS_SRC_DEFAULT_QUALITY;

static OUTPUT_LOOPBACK_SILENCE: [i16; OUTPUT_LOOPBACK_PACKET_FRAMES_MAX] =
    [0; OUTPUT_LOOPBACK_PACKET_FRAMES_MAX];

const _: () = assert!(OUTPUT_LOOPBACK_CHANNELS == 2);
const _: () = assert!(OUTPUT_LOOPBACK_BITS_PER_SAMPLE as usize == size_of::<f32>() * 8);
const _: () = assert!(OUTPUT_LOOPBACK_BUFFER_DURATION_HNS > 0);
const _: () = assert!(OUTPUT_LOOPBACK_WAIT_TIMEOUT_MS > 0);
const _: () = assert!(
    OUTPUT_LOOPBACK_BUFFER_DURATION_HNS * SAMPLE_RATE_HZ as i64 / 10_000_000
        <= OUTPUT_LOOPBACK_PACKET_FRAMES_MAX as i64
);

pub(crate) struct WasapiOutputLoopback {
    stop_event: Arc<OwnedHandle>,
    cancelled: Arc<AtomicBool>,
    lost: Arc<AtomicBool>,
    initialised: Receiver<Result<(), OutputLoopbackFailure>>,
    worker: Option<JoinHandle<()>>,
}

struct WorkerRequest {
    endpoint_id: Vec<u16>,
    producer: OutputLoopbackProducer,
    stop_event: Arc<OwnedHandle>,
    cancelled: Arc<AtomicBool>,
    initialised: SyncSender<Result<(), OutputLoopbackFailure>>,
}

struct LoopbackContext {
    capture_client: IAudioCaptureClient,
    audio_client: IAudioClient,
    buffer_event: OwnedHandle,
    buffer_frames: u32,
    _com: ComApartment,
}

struct LoopbackLost;

impl WasapiOutputLoopback {
    pub(crate) fn open(
        endpoint_id: &str,
        producer: OutputLoopbackProducer,
    ) -> Result<Self, OutputLoopbackFailure> {
        let endpoint_id = parse_endpoint_id(endpoint_id).map_err(capture_failure)?;
        assert_eq!(endpoint_id.last(), Some(&0));
        let stop_event = Arc::new(
            OwnedHandle::create(WindowsCaptureStage::ControlEvent).map_err(capture_failure)?,
        );
        let cancelled = Arc::new(AtomicBool::new(false));
        let lost = Arc::new(AtomicBool::new(false));
        let (initialised_tx, initialised_rx) = sync_channel(1);
        let request = WorkerRequest {
            endpoint_id,
            producer,
            stop_event: Arc::clone(&stop_event),
            cancelled: Arc::clone(&cancelled),
            initialised: initialised_tx,
        };
        let worker_claim = claim_output_loopback_worker()?;
        let worker_lost = Arc::clone(&lost);
        let worker = thread::Builder::new()
            .name("fluxer-wasapi-output-loopback".to_string())
            .spawn(move || {
                let result = catch_unwind(AssertUnwindSafe(|| {
                    output_loopback_worker(request, worker_lost.as_ref());
                }));
                if result.is_err() {
                    worker_lost.store(true, Ordering::Release);
                }
                drop(worker_claim);
            })
            .map_err(|_| open_failed(None))?;
        Ok(Self {
            stop_event,
            cancelled,
            lost,
            initialised: initialised_rx,
            worker: Some(worker),
        })
    }

    pub(crate) fn poll_open(&self) -> Option<Result<(), OutputLoopbackFailure>> {
        match self.initialised.try_recv() {
            Ok(result) => Some(result),
            Err(TryRecvError::Empty) => None,
            Err(TryRecvError::Disconnected) => Some(Err(open_failed(None))),
        }
    }

    pub(crate) fn is_lost(&self) -> bool {
        self.lost.load(Ordering::Acquire)
    }

    fn shutdown(&mut self) {
        let Some(worker) = self.worker.take() else {
            return;
        };
        self.cancelled.store(true, Ordering::Release);
        if let Err(error) = unsafe { SetEvent(self.stop_event.raw()) } {
            eprintln!(
                "audio-io: Windows output loopback stop event failed: hr=0x{:08x}",
                error.code().0 as u32
            );
        }
        settle_output_loopback_worker(worker);
        assert!(self.worker.is_none());
    }
}

impl Drop for WasapiOutputLoopback {
    fn drop(&mut self) {
        self.shutdown();
    }
}

fn capture_failure(error: WindowsCaptureError) -> OutputLoopbackFailure {
    open_failed(error.code)
}

fn hresult_failure(error: &windows::core::Error) -> OutputLoopbackFailure {
    open_failed(Some(error.code().0))
}

fn output_loopback_worker(request: WorkerRequest, lost: &AtomicBool) {
    let WorkerRequest {
        endpoint_id,
        mut producer,
        stop_event,
        cancelled,
        initialised,
    } = request;
    let context = match initialise_loopback(&endpoint_id) {
        Ok(context) => context,
        Err(failure) => {
            let _ = initialised.send(Err(failure));
            return;
        }
    };
    let _priority = match RealtimePriorityGuard::acquire(PriorityProfile::Audio) {
        Ok(guard) => guard,
        Err(error) => {
            let _ = initialised.send(Err(priority_failure(&error)));
            return;
        }
    };
    if let Err(error) = unsafe { context.audio_client.Start() } {
        let _ = initialised.send(Err(hresult_failure(&error)));
        return;
    }
    let pumped = if initialised.send(Ok(())).is_ok() {
        pump_loopback(
            &context,
            &mut producer,
            stop_event.raw(),
            cancelled.as_ref(),
        )
    } else {
        Ok(())
    };
    let stopped = unsafe { context.audio_client.Stop() };
    if pumped.is_err() {
        lost.store(true, Ordering::Release);
    }
    if let Err(error) = stopped {
        eprintln!(
            "audio-io: Windows output loopback stop failed: hr=0x{:08x}",
            error.code().0 as u32
        );
    }
}

fn priority_failure(error: &RtError) -> OutputLoopbackFailure {
    match error {
        RtError::PlatformDenied(code) => open_failed(Some(*code)),
        RtError::AlreadyAcquired | RtError::Unsupported => open_failed(None),
    }
}

fn initialise_loopback(endpoint_id: &[u16]) -> Result<LoopbackContext, OutputLoopbackFailure> {
    assert_eq!(endpoint_id.last(), Some(&0));
    let _com = ComApartment::initialise().map_err(capture_failure)?;
    let enumerator: IMMDeviceEnumerator =
        unsafe { CoCreateInstance(&MMDeviceEnumerator, None, CLSCTX_ALL) }
            .map_err(|error| hresult_failure(&error))?;
    let device = unsafe { enumerator.GetDevice(PCWSTR(endpoint_id.as_ptr())) }
        .map_err(|error| hresult_failure(&error))?;
    let audio_client: IAudioClient =
        unsafe { device.Activate(CLSCTX_ALL, None) }.map_err(|error| hresult_failure(&error))?;
    let format = loopback_format();
    unsafe {
        audio_client
            .Initialize(
                AUDCLNT_SHAREMODE_SHARED,
                OUTPUT_LOOPBACK_STREAM_FLAGS,
                OUTPUT_LOOPBACK_BUFFER_DURATION_HNS,
                0,
                ptr::from_ref(&format).cast::<WAVEFORMATEX>(),
                None,
            )
            .map_err(|error| hresult_failure(&error))?;
    }
    let buffer_frames =
        unsafe { audio_client.GetBufferSize() }.map_err(|error| hresult_failure(&error))?;
    if buffer_frames == 0 {
        return Err(open_failed(None));
    }
    let buffer_event =
        OwnedHandle::create(WindowsCaptureStage::BufferEvent).map_err(capture_failure)?;
    unsafe { audio_client.SetEventHandle(buffer_event.raw()) }
        .map_err(|error| hresult_failure(&error))?;
    let capture_client = unsafe { audio_client.GetService::<IAudioCaptureClient>() }
        .map_err(|error| hresult_failure(&error))?;
    Ok(LoopbackContext {
        capture_client,
        audio_client,
        buffer_event,
        buffer_frames,
        _com,
    })
}

fn loopback_format() -> WAVEFORMATEXTENSIBLE {
    let block_align = OUTPUT_LOOPBACK_BLOCK_ALIGN_BYTES;
    let extension_bytes = OUTPUT_LOOPBACK_FORMAT_EXTENSION_BYTES;
    assert_eq!(usize::from(block_align), 2 * size_of::<f32>());
    assert_eq!(usize::from(extension_bytes), 22);
    WAVEFORMATEXTENSIBLE {
        Format: WAVEFORMATEX {
            wFormatTag: WAVE_FORMAT_EXTENSIBLE as u16,
            nChannels: OUTPUT_LOOPBACK_CHANNELS,
            nSamplesPerSec: SAMPLE_RATE_HZ,
            nAvgBytesPerSec: SAMPLE_RATE_HZ * u32::from(block_align),
            nBlockAlign: block_align,
            wBitsPerSample: OUTPUT_LOOPBACK_BITS_PER_SAMPLE,
            cbSize: extension_bytes,
        },
        Samples: WAVEFORMATEXTENSIBLE_0 {
            wValidBitsPerSample: OUTPUT_LOOPBACK_BITS_PER_SAMPLE,
        },
        dwChannelMask: SPEAKER_FRONT_LEFT | SPEAKER_FRONT_RIGHT,
        SubFormat: KSDATAFORMAT_SUBTYPE_IEEE_FLOAT,
    }
}

fn pump_loopback(
    context: &LoopbackContext,
    producer: &mut OutputLoopbackProducer,
    stop_event: HANDLE,
    cancelled: &AtomicBool,
) -> Result<(), LoopbackLost> {
    assert!(!stop_event.is_invalid());
    assert!(!context.buffer_event.raw().is_invalid());
    let handles = [stop_event, context.buffer_event.raw()];
    loop {
        if cancelled.load(Ordering::Acquire) {
            return Ok(());
        }
        let wait =
            unsafe { WaitForMultipleObjects(&handles, false, OUTPUT_LOOPBACK_WAIT_TIMEOUT_MS) };
        if wait == WAIT_OBJECT_0 {
            continue;
        }
        if wait == WAIT_FAILED {
            return Err(LoopbackLost);
        }
        if wait.0 != WAIT_OBJECT_0.0 + 1 && wait != WAIT_TIMEOUT {
            return Err(LoopbackLost);
        }
        drain_packets(context, producer)?;
    }
}

fn drain_packets(
    context: &LoopbackContext,
    producer: &mut OutputLoopbackProducer,
) -> Result<(), LoopbackLost> {
    for _ in 0..CAPTURE_PACKETS_PER_WAKE_MAX {
        let packet_frames =
            unsafe { context.capture_client.GetNextPacketSize() }.map_err(|_| LoopbackLost)?;
        if packet_frames == 0 {
            return Ok(());
        }
        if packet_frames > context.buffer_frames {
            return Err(LoopbackLost);
        }
        read_packet(context, producer, packet_frames)?;
    }
    Ok(())
}

fn read_packet(
    context: &LoopbackContext,
    producer: &mut OutputLoopbackProducer,
    expected_frames: u32,
) -> Result<(), LoopbackLost> {
    assert!(expected_frames > 0);
    let mut data = ptr::null_mut();
    let mut frames = 0;
    let mut flags = 0;
    unsafe {
        context
            .capture_client
            .GetBuffer(&mut data, &mut frames, &mut flags, None, None)
    }
    .map_err(|_| LoopbackLost)?;
    let pushed = if frames == expected_frames {
        push_packet(producer, data, frames, flags)
    } else {
        Err(LoopbackLost)
    };
    let released =
        unsafe { context.capture_client.ReleaseBuffer(frames) }.map_err(|_| LoopbackLost);
    pushed?;
    released
}

fn push_packet(
    producer: &mut OutputLoopbackProducer,
    data: *mut u8,
    frames: u32,
    flags: u32,
) -> Result<(), LoopbackLost> {
    if !wasapi_packet_flags_supported(flags) {
        return Err(LoopbackLost);
    }
    let frames = usize::try_from(frames).map_err(|_| LoopbackLost)?;
    if frames > OUTPUT_LOOPBACK_PACKET_FRAMES_MAX {
        return Err(LoopbackLost);
    }
    if flags & AUDCLNT_BUFFERFLAGS_SILENT.0 as u32 != 0 {
        producer.push_mono_i16(&OUTPUT_LOOPBACK_SILENCE[..frames]);
        return Ok(());
    }
    if data.is_null() {
        return Err(LoopbackLost);
    }
    let samples = data.cast::<f32>();
    assert!(samples.is_aligned());
    let sample_count = frames * usize::from(OUTPUT_LOOPBACK_CHANNELS);
    let interleaved = unsafe { std::slice::from_raw_parts(samples.cast_const(), sample_count) };
    producer.push_stereo_f32(interleaved);
    Ok(())
}
