// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::CStr;
use std::ops::Range;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{Receiver, SyncSender, TryRecvError, sync_channel};
use std::thread::{self, JoinHandle};

use pipewire as pw;
use pw::context::ContextRc;
use pw::keys;
use pw::main_loop::MainLoopRc;
use pw::properties::{PropertiesBox, properties};
use pw::spa;
use pw::stream::{Stream, StreamFlags, StreamListener, StreamRc, StreamState};
use spa::pod::Pod;

use crate::audio::io::echo_reference::OutputLoopbackStatus;
use crate::audio::io::output_loopback::{
    OUTPUT_LOOPBACK_PACKET_FRAMES_MAX, OutputLoopbackFailure, OutputLoopbackProducer,
    OutputLoopbackRetry, claim_output_loopback_worker, open_failed, settle_output_loopback_worker,
};

const OUTPUT_LOOPBACK_SAMPLE_RATE_HZ: u32 = 48_000;
const OUTPUT_LOOPBACK_CHANNELS: u32 = 1;
const OUTPUT_LOOPBACK_SAMPLE_BYTES: usize = std::mem::size_of::<i16>();
const OUTPUT_LOOPBACK_STREAM_NAME: &str = "fluxer-output-loopback";
const PIPEWIRE_LIBRARY_VERSION_MIN: (u32, u32, u32) = (0, 3, 49);

const _: () = assert!(OUTPUT_LOOPBACK_PACKET_FRAMES_MAX > 0);
const _: () = assert!(OUTPUT_LOOPBACK_SAMPLE_BYTES == 2);

struct StopRequest;

type OpenResult = Result<(), OutputLoopbackFailure>;

pub(crate) struct PipewireOutputLoopback {
    lost: Arc<AtomicBool>,
    stop: pw::channel::Sender<StopRequest>,
    ready: Receiver<OpenResult>,
    worker: Option<JoinHandle<()>>,
}

impl PipewireOutputLoopback {
    pub(crate) fn open(producer: OutputLoopbackProducer) -> Result<Self, OutputLoopbackFailure> {
        if !pipewire_library_supported() {
            return Err(OutputLoopbackFailure {
                status: OutputLoopbackStatus::PipewireUnavailable,
                code: None,
                retry: OutputLoopbackRetry::Never,
            });
        }
        let lost = Arc::new(AtomicBool::new(false));
        let (stop, stop_receiver) = pw::channel::channel::<StopRequest>();
        let (ready_sender, ready_receiver) = sync_channel::<OpenResult>(1);
        let worker_claim = claim_output_loopback_worker()?;
        let worker_lost = lost.clone();
        let spawned = thread::Builder::new()
            .name("fluxer-pipewire-output-loopback".into())
            .spawn(move || {
                let panic_lost = worker_lost.clone();
                let worker_result = catch_unwind(AssertUnwindSafe(|| {
                    run_worker(producer, worker_lost, stop_receiver, ready_sender);
                }));
                if worker_result.is_err() {
                    panic_lost.store(true, Ordering::Release);
                }
                drop(worker_claim);
            });
        let worker = match spawned {
            Ok(worker) => worker,
            Err(error) => return Err(open_failed(error.raw_os_error())),
        };
        Ok(Self {
            lost,
            stop,
            ready: ready_receiver,
            worker: Some(worker),
        })
    }

    pub(crate) fn poll_open(&self) -> Option<OpenResult> {
        match self.ready.try_recv() {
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
        if self.stop.send(StopRequest).is_err() {
            eprintln!("audio-io: PipeWire output loopback stop request failed");
        }
        settle_output_loopback_worker(worker);
        assert!(self.worker.is_none());
    }
}

impl Drop for PipewireOutputLoopback {
    fn drop(&mut self) {
        self.shutdown();
    }
}

fn pipewire_library_supported() -> bool {
    let version = unsafe { pw::sys::pw_get_library_version() };
    if version.is_null() {
        return false;
    }
    let Ok(version) = unsafe { CStr::from_ptr(version) }.to_str() else {
        return false;
    };
    let mut parts = version.split('.').map(str::parse::<u32>);
    let (Some(Ok(major)), Some(Ok(minor)), Some(Ok(micro))) =
        (parts.next(), parts.next(), parts.next())
    else {
        return false;
    };
    (major, minor, micro) >= PIPEWIRE_LIBRARY_VERSION_MIN
}

fn pipewire_unavailable(code: Option<i32>) -> OutputLoopbackFailure {
    OutputLoopbackFailure {
        status: OutputLoopbackStatus::PipewireUnavailable,
        code,
        retry: OutputLoopbackRetry::Counted,
    }
}

fn last_os_error_code() -> Option<i32> {
    std::io::Error::last_os_error()
        .raw_os_error()
        .map(|errno| -errno)
}

struct ProcessState {
    producer: OutputLoopbackProducer,
    scratch: Box<[i16]>,
    lost: Arc<AtomicBool>,
}

struct ConnectedStream {
    stream: StreamRc,
    process_listener: StreamListener<ProcessState>,
    state_listener: StreamListener<()>,
}

impl ConnectedStream {
    fn close(self) {
        if self.stream.disconnect().is_err() {
            eprintln!("audio-io: PipeWire output loopback disconnect failed");
        }
        let Self {
            stream,
            process_listener,
            state_listener,
        } = self;
        drop(process_listener);
        drop(state_listener);
        drop(stream);
    }
}

fn run_worker(
    producer: OutputLoopbackProducer,
    lost: Arc<AtomicBool>,
    stop_receiver: pw::channel::Receiver<StopRequest>,
    ready_sender: SyncSender<OpenResult>,
) {
    pw::init();
    let Ok(mainloop) = MainLoopRc::new(None) else {
        let _ = ready_sender.try_send(Err(pipewire_unavailable(last_os_error_code())));
        return;
    };
    let Ok(context) = ContextRc::new(
        &mainloop,
        Some(properties! {
            *keys::CONFIG_NAME => "client-rt.conf",
        }),
    ) else {
        let _ = ready_sender.try_send(Err(pipewire_unavailable(last_os_error_code())));
        return;
    };
    let Ok(core) = context.connect_rc(None) else {
        let _ = ready_sender.try_send(Err(pipewire_unavailable(last_os_error_code())));
        return;
    };
    let connected = match connect_stream(&core, producer, &lost) {
        Ok(connected) => connected,
        Err(failure) => {
            let _ = ready_sender.try_send(Err(failure));
            return;
        }
    };
    let quit_mainloop = mainloop.clone();
    let _stop = stop_receiver.attach(mainloop.loop_(), move |StopRequest| {
        quit_mainloop.quit();
    });
    if ready_sender.try_send(Ok(())).is_ok() {
        mainloop.run();
    }
    connected.close();
}

fn build_stream_props() -> PropertiesBox {
    properties! {
        *keys::NODE_NAME => OUTPUT_LOOPBACK_STREAM_NAME,
        *keys::NODE_DESCRIPTION => "Fluxer echo reference",
        *keys::MEDIA_TYPE => "Audio",
        *keys::MEDIA_CATEGORY => "Capture",
        *keys::MEDIA_CLASS => "Stream/Input/Audio",
        *keys::STREAM_CAPTURE_SINK => "true",
        *keys::STREAM_MONITOR => "true",
        *keys::NODE_PASSIVE => "true",
    }
}

fn build_enum_format() -> Option<Vec<u8>> {
    let mut audio_info = spa::param::audio::AudioInfoRaw::new();
    audio_info.set_format(spa::param::audio::AudioFormat::S16LE);
    audio_info.set_rate(OUTPUT_LOOPBACK_SAMPLE_RATE_HZ);
    audio_info.set_channels(OUTPUT_LOOPBACK_CHANNELS);
    let mut position = [0; spa::param::audio::MAX_CHANNELS];
    position[0] = spa::sys::SPA_AUDIO_CHANNEL_MONO;
    audio_info.set_position(position);
    let object = spa::pod::Object {
        type_: spa::utils::SpaTypes::ObjectParamFormat.as_raw(),
        id: spa::param::ParamType::EnumFormat.as_raw(),
        properties: audio_info.into(),
    };
    let serialized = spa::pod::serialize::PodSerializer::serialize(
        std::io::Cursor::new(Vec::new()),
        &spa::pod::Value::Object(object),
    )
    .ok()?;
    Some(serialized.0.into_inner())
}

fn connect_stream(
    core: &pw::core::CoreRc,
    producer: OutputLoopbackProducer,
    lost: &Arc<AtomicBool>,
) -> Result<ConnectedStream, OutputLoopbackFailure> {
    let Some(format_bytes) = build_enum_format() else {
        return Err(open_failed(None));
    };
    let Some(format) = Pod::from_bytes(&format_bytes) else {
        return Err(open_failed(None));
    };
    let stream = StreamRc::new(
        core.clone(),
        OUTPUT_LOOPBACK_STREAM_NAME,
        build_stream_props(),
    )
    .map_err(|_| pipewire_unavailable(last_os_error_code()))?;
    let state = ProcessState {
        producer,
        scratch: vec![0; OUTPUT_LOOPBACK_PACKET_FRAMES_MAX].into_boxed_slice(),
        lost: lost.clone(),
    };
    assert_eq!(state.scratch.len(), OUTPUT_LOOPBACK_PACKET_FRAMES_MAX);
    let process_listener = stream
        .add_local_listener_with_user_data(state)
        .process(|stream, state| {
            let processed = catch_unwind(AssertUnwindSafe(|| process_buffer(stream, state)));
            if processed.is_err() {
                state.lost.store(true, Ordering::Release);
            }
        })
        .register()
        .map_err(|_| open_failed(None))?;
    let state_lost = lost.clone();
    let state_listener = stream
        .add_local_listener_with_user_data(())
        .state_changed(move |_, _, _, state| {
            if matches!(state, StreamState::Error(_) | StreamState::Unconnected) {
                state_lost.store(true, Ordering::Release);
            }
        })
        .register()
        .map_err(|_| open_failed(None))?;
    let connected = ConnectedStream {
        stream,
        process_listener,
        state_listener,
    };
    let flags = StreamFlags::AUTOCONNECT | StreamFlags::MAP_BUFFERS | StreamFlags::RT_PROCESS;
    let mut params = [format];
    if connected
        .stream
        .connect(spa::utils::Direction::Input, None, flags, &mut params)
        .is_err()
    {
        connected.close();
        return Err(open_failed(None));
    }
    Ok(connected)
}

fn chunk_payload_range(raw_len: usize, offset: usize, size: usize) -> Option<Range<usize>> {
    let end = offset.checked_add(size)?;
    if end > raw_len {
        return None;
    }
    if !size.is_multiple_of(OUTPUT_LOOPBACK_SAMPLE_BYTES) {
        return None;
    }
    Some(offset..end)
}

fn process_buffer(stream: &Stream, state: &mut ProcessState) {
    let Some(mut buffer) = stream.dequeue_buffer() else {
        return;
    };
    let datas = buffer.datas_mut();
    let Some(data) = datas.first_mut() else {
        return;
    };
    let offset = data.chunk().offset() as usize;
    let size = data.chunk().size() as usize;
    let Some(raw) = data.data() else {
        return;
    };
    let Some(payload) = chunk_payload_range(raw.len(), offset, size) else {
        return;
    };
    push_payload(state, &raw[payload]);
}

fn push_payload(state: &mut ProcessState, payload: &[u8]) {
    let (samples, remainder) = payload.as_chunks::<OUTPUT_LOOPBACK_SAMPLE_BYTES>();
    assert!(remainder.is_empty());
    assert_eq!(state.scratch.len(), OUTPUT_LOOPBACK_PACKET_FRAMES_MAX);
    for packet in samples.chunks(OUTPUT_LOOPBACK_PACKET_FRAMES_MAX) {
        assert!(packet.len() <= OUTPUT_LOOPBACK_PACKET_FRAMES_MAX);
        let target = &mut state.scratch[..packet.len()];
        for (slot, bytes) in target.iter_mut().zip(packet) {
            *slot = i16::from_le_bytes(*bytes);
        }
        state.producer.push_mono_i16(target);
    }
}
