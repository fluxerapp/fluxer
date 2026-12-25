// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::RefCell;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::rc::Rc;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use std::sync::mpsc::SyncSender;

use pipewire as pw;
use pw::context::ContextRc;
use pw::keys;
use pw::main_loop::{MainLoopRc, MainLoopWeak};
use pw::properties::properties;
use pw::spa;
use pw::stream::{Stream, StreamFlags, StreamRc, StreamState};
use spa::param::format::{MediaSubtype, MediaType};
use spa::param::format_utils;
use spa::param::video::VideoInfoRaw;
use spa::pod::Pod;

use super::super::crop::{region_size, visible_region};
use super::super::dmabuf::{DmabufFeedback, DmabufNegotiation, LayoutRejections, LayoutVerdict};
use super::super::events::{EventGate, LinuxCaptureEvent};
use super::super::formats::{
    BufferTransport, CaptureFormat, DataKind, DmabufPolicy, SpaColorimetry, frame_color_from_spa,
    resolve_transport, source_color,
};
use super::super::frame::{LinuxFrameMetadata, VideoStream};
use super::super::geometry::{CaptureGeometry, Fraction, FrameSize, negotiated_frame_rate};
use super::super::sink::{DmabufFrame, LinuxFramePayload, LinuxFrameSink, LinuxScreenFrame};
use super::super::spa_pod::{ModifierState, modifier_state};
use super::super::staging::CpuFrameSpec;
use super::buffers::{
    DequeuedBuffer, DmabufRegistry, FrameTimestamp, ReturnedBuffer, SPA_BUFFER_DATAS_MAX,
    data_kinds, dmabuf_layout, frame_timestamp, monotonic_now_us,
};
use super::convert::{StageOutcome, StagingProducer};
use super::pod::{
    PIPEWIRE_VIDEO_BUFFER_COUNT, PodBytes, buffer_params, capture_format, enum_format_pods,
};
use super::{Command, Counters, NegotiatedFormat, PipeWireError, PipeWireRemote, Shared};
use crate::rt::{PriorityProfile, RealtimePriorityGuard};
use crate::video::format::VideoRect;

pub(super) struct Worker {
    pub(super) remote: PipeWireRemote,
    pub(super) node_id: u32,
    pub(super) frame_rate: u32,
    pub(super) geometry: CaptureGeometry,
    pub(super) dmabuf: DmabufPolicy,
    pub(super) sink: Arc<dyn LinuxFrameSink>,
    pub(super) gate: EventGate,
    pub(super) shared: Arc<Shared>,
    pub(super) staging: StagingProducer,
    pub(super) commands: pw::channel::Receiver<Command>,
    pub(super) feedback: pw::channel::Sender<Command>,
    pub(super) ready: SyncSender<Result<NegotiatedFormat, PipeWireError>>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum Exit {
    Running,
    Stopped,
    SourceClosed,
    Failed(PipeWireError),
}

type SharedExit = Rc<RefCell<Exit>>;

type SharedNegotiation = Rc<RefCell<DmabufNegotiation>>;

const DMABUF_LAYOUT_REJECTIONS_MAX: u32 = 2 * PIPEWIRE_VIDEO_BUFFER_COUNT as u32;

struct UserData {
    frame_rate: u32,
    geometry: CaptureGeometry,
    negotiation: SharedNegotiation,
    sink: Arc<dyn LinuxFrameSink>,
    gate: EventGate,
    shared: Arc<Shared>,
    staging: StagingProducer,
    feedback: pw::channel::Sender<Command>,
    ready: Option<SyncSender<Result<NegotiatedFormat, PipeWireError>>>,
    current: Option<NegotiatedFormat>,
    visible: Option<FrameSize>,
    streaming: bool,
    registry: Rc<RefCell<DmabufRegistry>>,
    layout_rejections: LayoutRejections,
    exit: SharedExit,
    mainloop: MainLoopWeak,
    priority_raised: bool,
}

impl UserData {
    fn finish(&mut self, exit: Exit) {
        {
            let mut state = self.exit.borrow_mut();
            if *state == Exit::Running {
                *state = exit;
            }
        }
        if let Some(mainloop) = self.mainloop.upgrade() {
            mainloop.quit();
        }
    }

    fn fail(&mut self, error: PipeWireError) {
        self.finish(Exit::Failed(error));
    }

    fn is_finishing(&self) -> bool {
        *self.exit.borrow() != Exit::Running
    }
}

pub(super) fn run(worker: Worker) {
    let gate = worker.gate.clone();
    let shared = Arc::clone(&worker.shared);
    let ready = worker.ready.clone();
    let outcome = catch_unwind(AssertUnwindSafe(|| run_loop(worker)));
    shared.running.store(false, Ordering::Release);
    let exit = match outcome {
        Ok(Ok(exit)) => exit,
        Ok(Err(error)) => Exit::Failed(error),
        Err(_) => Exit::Failed(PipeWireError::Negotiate(
            "the PipeWire capture thread panicked".to_owned(),
        )),
    };
    let startup_error = match &exit {
        Exit::Failed(error) => error.clone(),
        Exit::Running | Exit::Stopped | Exit::SourceClosed => PipeWireError::WorkerExited,
    };
    if ready.try_send(Err(startup_error)).is_ok() {
        return;
    }
    match exit {
        Exit::Stopped => gate.emit(LinuxCaptureEvent::ClosedClean, "screen capture stopped"),
        Exit::SourceClosed => gate.emit(
            LinuxCaptureEvent::Closed,
            "the shared screen or window is no longer available",
        ),
        Exit::Failed(error) => gate.fail(&error.to_string()),
        Exit::Running => gate.fail("the PipeWire main loop ended on its own"),
    }
}

fn run_loop(worker: Worker) -> Result<Exit, PipeWireError> {
    pw::init();
    let mainloop = MainLoopRc::new(None).map_err(|_| PipeWireError::DaemonUnreachable)?;
    let context = ContextRc::new(
        &mainloop,
        Some(properties! {
            *keys::CONFIG_NAME => "client-rt.conf",
        }),
    )
    .map_err(|_| PipeWireError::DaemonUnreachable)?;
    let core = match worker.remote {
        PipeWireRemote::Portal(remote) => context.connect_fd_rc(remote, None),
        PipeWireRemote::Session => context.connect_rc(None),
    }
    .map_err(|_| PipeWireError::DaemonUnreachable)?;
    let stream = StreamRc::new(
        core,
        "fluxer-screen-capture",
        properties! {
            *keys::MEDIA_TYPE => "Video",
            *keys::MEDIA_CATEGORY => "Capture",
            *keys::MEDIA_ROLE => "Screen",
            *keys::NODE_NAME => "fluxer-screen-capture",
        },
    )
    .map_err(|error| PipeWireError::Negotiate(format!("pw_stream_new failed: {error}")))?;
    let (returns_tx, returns_rx) = pw::channel::channel::<ReturnedBuffer>();
    let registry = Rc::new(RefCell::new(DmabufRegistry::new(returns_tx)));
    let exit: SharedExit = Rc::new(RefCell::new(Exit::Running));
    let negotiation: SharedNegotiation =
        Rc::new(RefCell::new(DmabufNegotiation::new(worker.dmabuf)));
    let priority = RealtimePriorityGuard::acquire(PriorityProfile::Video);
    let geometry = worker.geometry;
    let frame_rate = worker.frame_rate;
    let feedback_gate = worker.gate.clone();
    let user_data = UserData {
        frame_rate: worker.frame_rate,
        geometry: worker.geometry,
        negotiation: Rc::clone(&negotiation),
        sink: worker.sink,
        gate: worker.gate,
        shared: worker.shared,
        staging: worker.staging,
        feedback: worker.feedback,
        ready: Some(worker.ready),
        current: None,
        visible: None,
        streaming: false,
        registry: Rc::clone(&registry),
        layout_rejections: LayoutRejections::new(DMABUF_LAYOUT_REJECTIONS_MAX),
        exit: Rc::clone(&exit),
        mainloop: mainloop.downgrade(),
        priority_raised: priority.is_ok(),
    };
    let enum_pods = format_pods(negotiation.borrow().policy(), &geometry, frame_rate)
        .ok_or_else(|| PipeWireError::Negotiate("the format pods did not serialize".to_owned()))?;
    let listener = stream
        .add_local_listener_with_user_data(user_data)
        .state_changed(|_, data, old, new| on_state_changed(data, old, new))
        .param_changed(on_param_changed)
        .add_buffer(|_, data, buffer| on_add_buffer(data, buffer))
        .remove_buffer(|_, data, buffer| {
            let _ = data.registry.borrow_mut().remove(buffer);
        })
        .process(on_process)
        .register()
        .map_err(|error| PipeWireError::Negotiate(format!("stream listener failed: {error}")))?;
    let mut params: Vec<&Pod> = enum_pods.iter().map(|pod| pod.pod()).collect();
    stream
        .connect(
            spa::utils::Direction::Input,
            Some(worker.node_id),
            StreamFlags::AUTOCONNECT | StreamFlags::MAP_BUFFERS | StreamFlags::DONT_RECONNECT,
            &mut params,
        )
        .map_err(|error| PipeWireError::Negotiate(format!("pw_stream_connect failed: {error}")))?;
    let stop_loop = mainloop.downgrade();
    let stop_exit = Rc::clone(&exit);
    let renegotiate_stream = stream.downgrade();
    let _commands = worker.commands.attach(mainloop.loop_(), move |command| {
        let exit = match command {
            Command::Stop => Exit::Stopped,
            Command::SourceClosed => Exit::SourceClosed,
            Command::Dmabuf(feedback) => {
                if *stop_exit.borrow() != Exit::Running {
                    return;
                }
                let Some(stream) = renegotiate_stream.upgrade() else {
                    return;
                };
                if let Err(message) = renegotiate(
                    &stream,
                    &negotiation,
                    feedback,
                    &geometry,
                    frame_rate,
                    &feedback_gate,
                ) {
                    feedback_gate.emit(LinuxCaptureEvent::Diagnostic, &message);
                }
                return;
            }
        };
        {
            let mut state = stop_exit.borrow_mut();
            if *state == Exit::Running {
                *state = exit;
            }
        }
        if let Some(mainloop) = stop_loop.upgrade() {
            mainloop.quit();
        }
    });
    let return_stream = stream.downgrade();
    let return_registry = Rc::clone(&registry);
    let _returns = returns_rx.attach(mainloop.loop_(), move |returned: ReturnedBuffer| {
        if !return_registry.borrow_mut().take_back(returned) {
            return;
        }
        if let Some(stream) = return_stream.upgrade() {
            unsafe { stream.queue_raw_buffer(returned.raw()) };
        }
    });
    mainloop.run();
    drop(priority);
    let disconnected = stream.disconnect();
    registry.borrow_mut().clear();
    drop(listener);
    disconnected.map_err(|error| {
        PipeWireError::Negotiate(format!("pw_stream_disconnect failed: {error}"))
    })?;
    let state = exit.borrow().clone();
    Ok(state)
}

fn format_pods(
    policy: &DmabufPolicy,
    geometry: &CaptureGeometry,
    frame_rate: u32,
) -> Option<Vec<PodBytes>> {
    enum_format_pods(
        &policy.offers(),
        |format| policy.modifiers_for(format).map(<[u64]>::to_vec),
        geometry,
        frame_rate,
    )
}

fn renegotiate(
    stream: &Stream,
    negotiation: &SharedNegotiation,
    feedback: DmabufFeedback,
    geometry: &CaptureGeometry,
    frame_rate: u32,
    gate: &EventGate,
) -> Result<(), String> {
    if !negotiation.borrow_mut().apply(feedback) {
        return Ok(());
    }
    let pods = format_pods(negotiation.borrow().policy(), geometry, frame_rate)
        .ok_or("the renegotiated format pods did not serialize")?;
    let mut params: Vec<&Pod> = pods.iter().map(PodBytes::pod).collect();
    stream
        .update_params(&mut params)
        .map_err(|error| format!("the renegotiated formats were refused: {error}"))?;
    let detail = match feedback {
        DmabufFeedback::ImportFailed { format, modifier } => format!(
            "the encoder could not import {} DMA-BUF with modifier {modifier:#x}, PipeWire renegotiates with {} modifiers left",
            format.label(),
            negotiation.borrow().offered_modifiers()
        ),
        DmabufFeedback::HostMemoryRequired => {
            "the encoder reads host memory only, PipeWire renegotiates shared memory buffers"
                .to_owned()
        }
    };
    gate.emit(LinuxCaptureEvent::Diagnostic, &detail);
    Ok(())
}

fn on_state_changed(data: &mut UserData, old: StreamState, new: StreamState) {
    match new {
        StreamState::Streaming => {
            data.streaming = true;
            let Some(negotiated) = data.current else {
                data.fail(PipeWireError::Negotiate(
                    "the stream started without a negotiated format".to_owned(),
                ));
                return;
            };
            if let Some(ready) = data.ready.take() {
                let _ = ready.try_send(Ok(negotiated));
                if !data.priority_raised {
                    data.gate.emit(
                        LinuxCaptureEvent::Diagnostic,
                        "the PipeWire capture thread runs at normal priority because nice -10 was refused",
                    );
                }
            }
        }
        StreamState::Paused | StreamState::Connecting => {}
        StreamState::Error(message) => data.fail(PipeWireError::Negotiate(message)),
        StreamState::Unconnected => {
            if matches!(old, StreamState::Streaming | StreamState::Paused) && data.streaming {
                data.finish(Exit::SourceClosed);
            } else {
                data.fail(PipeWireError::ClosedDuringNegotiation);
            }
        }
    }
}

fn on_param_changed(stream: &Stream, data: &mut UserData, id: u32, param: Option<&Pod>) {
    if id != spa::param::ParamType::Format.as_raw() || data.is_finishing() {
        return;
    }
    let Some(param) = param else {
        forget_format(data);
        return;
    };
    if let Err(message) = negotiate(stream, data, param) {
        forget_format(data);
        data.fail(PipeWireError::Negotiate(message));
    }
}

fn forget_format(data: &mut UserData) {
    data.current = None;
    data.visible = None;
    *data.shared.negotiated() = None;
}

fn negotiate(stream: &Stream, data: &mut UserData, param: &Pod) -> Result<(), String> {
    let (media_type, media_subtype) =
        format_utils::parse_format(param).map_err(|_| "the format pod is invalid".to_owned())?;
    if media_type != MediaType::Video || media_subtype != MediaSubtype::Raw {
        return Err("the producer offered something other than raw video".to_owned());
    }
    let mut info = VideoInfoRaw::new();
    info.parse(param)
        .map_err(|_| "the raw video format did not parse".to_owned())?;
    let format = capture_format(info.format())
        .ok_or_else(|| format!("the pixel format {:?} is not supported", info.format()))?;
    let (transport, modifier) =
        match modifier_state(param.as_bytes()).ok_or("the modifier is malformed")? {
            ModifierState::Unfixed(offered) => {
                await_producer_fixation(data, format, offered.len());
                return Ok(());
            }
            ModifierState::Fixed(modifier) => (BufferTransport::Dmabuf, Some(modifier)),
            ModifierState::Absent => (BufferTransport::MappedMemory, None),
        };
    if let Some(modifier) = modifier {
        let negotiation = data.negotiation.borrow();
        let offered = negotiation
            .policy()
            .modifiers_for(format)
            .ok_or("the producer chose a DMA-BUF format that was not offered")?;
        if !offered.contains(&modifier) {
            return Err(format!(
                "the producer fixated the modifier {modifier:#x}, which was not offered"
            ));
        }
    }
    let size = FrameSize::new(info.size().width, info.size().height);
    if !data.geometry.accepts(size) {
        return Err(format!(
            "the negotiated size {}x{} is outside the capture bounds",
            size.width, size.height
        ));
    }
    let frame_rate = negotiated_frame_rate(
        Fraction {
            num: info.framerate().num,
            denom: info.framerate().denom,
        },
        Fraction {
            num: info.max_framerate().num,
            denom: info.max_framerate().denom,
        },
        data.frame_rate,
    );
    let source = source_color(
        format,
        frame_color_from_spa(SpaColorimetry {
            primaries: info.color_primaries(),
            transfer: info.transfer_function(),
            matrix: info.color_matrix(),
            range: info.color_range(),
        }),
    );
    if transport == BufferTransport::Dmabuf && source.tone_map().is_some() {
        request_host_memory(
            data,
            &format!(
                "PipeWire offered HDR or wide gamut {} over DMA-BUF, renegotiating shared memory buffers to tone map it",
                format.label()
            ),
        );
        return Ok(());
    }
    let preparation = VideoStream {
        transport,
        format,
        frame_rate,
        modifier,
        color: source.encoded(),
    }
    .preparation(size, &data.geometry);
    data.sink.prepare(&preparation)?;
    let negotiated = NegotiatedFormat {
        transport,
        format,
        size,
        delivered: preparation.size,
        frame_rate,
        modifier,
        color: preparation.color,
        tone_map: source.tone_map(),
    };
    if data.streaming && data.current.is_some() {
        Counters::bump(&data.shared.counters.renegotiations);
        data.gate.emit(
            LinuxCaptureEvent::Diagnostic,
            &format!(
                "PipeWire renegotiated {} {} {}x{} at {} fps",
                transport.label(),
                format.label(),
                size.width,
                size.height,
                frame_rate
            ),
        );
    }
    data.current = Some(negotiated);
    data.visible = Some(size);
    data.layout_rejections = LayoutRejections::new(DMABUF_LAYOUT_REJECTIONS_MAX);
    *data.shared.negotiated() = Some(negotiated);
    let params = buffer_params(transport).ok_or("the buffer params did not serialize")?;
    let mut params: Vec<&Pod> = params.iter().map(PodBytes::pod).collect();
    stream
        .update_params(&mut params)
        .map_err(|error| format!("the buffer params were refused: {error}"))
}

fn request_host_memory(data: &mut UserData, detail: &str) {
    forget_format(data);
    if data
        .feedback
        .send(Command::Dmabuf(DmabufFeedback::HostMemoryRequired))
        .is_err()
    {
        data.fail(PipeWireError::WorkerExited);
        return;
    }
    data.gate.emit(LinuxCaptureEvent::Diagnostic, detail);
}

fn request_host_memory_for_layout(data: &mut UserData, format: CaptureFormat, modifier: u64) {
    request_host_memory(
        data,
        &format!(
            "{DMABUF_LAYOUT_REJECTIONS_MAX} {} DMA-BUF frames in a row with modifier {modifier:#x} had planes outside their buffer, renegotiating shared memory buffers",
            format.label()
        ),
    );
}

fn await_producer_fixation(data: &mut UserData, format: CaptureFormat, offered: usize) {
    forget_format(data);
    data.gate.emit(
        LinuxCaptureEvent::Diagnostic,
        &format!(
            "PipeWire offered {offered} DMA-BUF modifiers for {}, waiting for the producer to fixate one",
            format.label()
        ),
    );
}

fn on_add_buffer(data: &mut UserData, buffer: *mut pw::sys::pw_buffer) {
    match data.current.map(|negotiated| negotiated.transport) {
        Some(BufferTransport::Dmabuf) => {
            if let Err(error) = unsafe { data.registry.borrow_mut().add(buffer) } {
                data.fail(PipeWireError::Negotiate(error.to_string()));
            }
        }
        Some(BufferTransport::MappedMemory) => {}
        None => data.fail(PipeWireError::Negotiate(
            "PipeWire added a buffer before a format was negotiated".to_owned(),
        )),
    }
}

fn latest_buffer<'stream>(
    stream: &'stream Stream,
    counters: &Counters,
) -> Option<DequeuedBuffer<'stream>> {
    let mut latest = DequeuedBuffer::dequeue(stream)?;
    for _ in 1..PIPEWIRE_VIDEO_BUFFER_COUNT {
        let Some(next) = DequeuedBuffer::dequeue(stream) else {
            break;
        };
        latest = next;
        Counters::bump(&counters.dropped_stale);
    }
    Some(latest)
}

fn reprepare_visible(
    data: &mut UserData,
    negotiated: NegotiatedFormat,
    visible: FrameSize,
) -> bool {
    if data.visible == Some(visible) {
        return true;
    }
    let preparation = VideoStream {
        transport: negotiated.transport,
        format: negotiated.format,
        frame_rate: negotiated.frame_rate,
        modifier: negotiated.modifier,
        color: negotiated.color,
    }
    .preparation(visible, &data.geometry);
    if let Err(message) = data.sink.prepare(&preparation) {
        data.fail(PipeWireError::Negotiate(message));
        return false;
    }
    if negotiated.transport == BufferTransport::Dmabuf {
        assert_eq!(preparation.size, visible);
    }
    data.visible = Some(visible);
    Counters::bump(&data.shared.counters.crop_resizes);
    true
}

fn on_process(stream: &Stream, data: &mut UserData) {
    if data.is_finishing() {
        return;
    }
    let Some(mut buffer) = latest_buffer(stream, &data.shared.counters) else {
        return;
    };
    let Some(negotiated) = data.current else {
        return;
    };
    let timestamp_us = match frame_timestamp(buffer.header()) {
        FrameTimestamp::Valid(timestamp_us) => timestamp_us,
        FrameTimestamp::Missing => {
            Counters::bump(&data.shared.counters.timestamps_synthesised);
            monotonic_now_us()
        }
        FrameTimestamp::Invalid => {
            Counters::bump(&data.shared.counters.rejected_invalid);
            return;
        }
    };
    let Some(region) = visible_region(buffer.video_crop(), negotiated.size, negotiated.format)
    else {
        Counters::bump(&data.shared.counters.rejected_invalid);
        return;
    };
    if !reprepare_visible(data, negotiated, region_size(region)) {
        return;
    }
    let frame = ProcessedFrame {
        negotiated,
        region,
        timestamp_us,
    };
    let raw = buffer.raw();
    let Some(datas) = buffer.datas() else {
        Counters::bump(&data.shared.counters.rejected_invalid);
        return;
    };
    let mut kinds = [DataKind::Other; SPA_BUFFER_DATAS_MAX];
    let count = data_kinds(datas, &mut kinds);
    if resolve_transport(&kinds[..count]) != Some(negotiated.transport) {
        data.fail(PipeWireError::Negotiate(
            "a buffer arrived over a different transport than was negotiated".to_owned(),
        ));
        return;
    }
    match negotiated.transport {
        BufferTransport::MappedMemory => stage_frame(data, &mut datas[0], frame),
        BufferTransport::Dmabuf => {
            if offer_dmabuf(data, raw, datas, frame) {
                buffer.lend();
            }
        }
    }
}

#[derive(Clone, Copy)]
struct ProcessedFrame {
    negotiated: NegotiatedFormat,
    region: VideoRect,
    timestamp_us: i64,
}

fn stage_frame(data: &mut UserData, plane: &mut spa::buffer::Data, frame: ProcessedFrame) {
    let negotiated = frame.negotiated;
    let spec = CpuFrameSpec {
        format: negotiated.format,
        extent: negotiated.size,
        region: frame.region,
        delivered: data.geometry.delivered(region_size(frame.region)),
        timestamp_us: frame.timestamp_us,
        color: negotiated.color,
        tone_map: negotiated.tone_map,
    };
    match data.staging.stage(plane, spec) {
        StageOutcome::Queued => {}
        StageOutcome::Dropped => Counters::bump(&data.shared.counters.dropped_staging_busy),
        StageOutcome::Oversized => Counters::bump(&data.shared.counters.dropped_oversized),
        StageOutcome::Invalid => Counters::bump(&data.shared.counters.rejected_invalid),
        StageOutcome::ConverterGone => data.fail(PipeWireError::WorkerExited),
    }
}

fn offer_dmabuf(
    data: &mut UserData,
    raw: std::ptr::NonNull<pw::sys::pw_buffer>,
    datas: &[spa::buffer::Data],
    frame: ProcessedFrame,
) -> bool {
    let negotiated = frame.negotiated;
    let Some(modifier) = negotiated.modifier else {
        data.fail(PipeWireError::Negotiate(
            "a DMA-BUF format was negotiated without a modifier".to_owned(),
        ));
        return false;
    };
    let object_sizes = data.registry.borrow().object_sizes(raw);
    let object_sizes = match object_sizes {
        Ok(object_sizes) => object_sizes,
        Err(error) => {
            data.fail(PipeWireError::Negotiate(error.to_string()));
            return false;
        }
    };
    let planned = dmabuf_layout(
        datas,
        &object_sizes,
        negotiated.format,
        negotiated.size,
        modifier,
    );
    let layout = match data.layout_rejections.judge(planned) {
        LayoutVerdict::Import(layout) => layout,
        LayoutVerdict::Skip => {
            Counters::bump(&data.shared.counters.rejected_invalid);
            return false;
        }
        LayoutVerdict::HostMemoryRequired => {
            Counters::bump(&data.shared.counters.rejected_invalid);
            request_host_memory_for_layout(data, negotiated.format, modifier);
            return false;
        }
    };
    let lent = data.registry.borrow_mut().lend(raw, datas);
    let (fds, release) = match lent {
        Ok(lent) => lent,
        Err(error) => {
            data.fail(PipeWireError::Negotiate(error.to_string()));
            return false;
        }
    };
    let dmabuf = DmabufFrame::new(
        negotiated.format.drm_fourcc(),
        modifier,
        negotiated.size,
        frame.region,
        layout.planes(),
        fds,
        release,
    );
    let outcome = data.sink.offer(LinuxScreenFrame {
        metadata: LinuxFrameMetadata {
            transport: BufferTransport::Dmabuf,
            format: negotiated.format,
            size: region_size(frame.region),
            timestamp_us: frame.timestamp_us,
            color: negotiated.color,
        },
        payload: LinuxFramePayload::Dmabuf(Arc::new(dmabuf)),
    });
    data.shared.counters.record(outcome);
    true
}
