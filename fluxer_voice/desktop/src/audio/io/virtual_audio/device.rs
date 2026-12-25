// SPDX-License-Identifier: AGPL-3.0-or-later

use std::hash::{Hash, Hasher};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::thread::JoinHandle;
use std::time::Duration;

use cpal::traits::{DeviceTrait, HostTrait, StreamTrait};
use cpal::{
    BufferSize, Data, DeviceDescription, DeviceDescriptionBuilder, DeviceId, Error, ErrorKind,
    FrameCount, HostId, InputCallbackInfo, InputStreamTimestamp, OutputCallbackInfo,
    OutputStreamTimestamp, SampleFormat, StreamConfig, StreamInstant, SupportedBufferSize,
    SupportedStreamConfig, SupportedStreamConfigRange,
};

use super::clock::VirtualClock;
use super::media::InputMedia;
use super::pacer::Pacer;
use super::recorder::{CallbackTiming, RecordTap, Recorder, Segment};
use crate::rt::{PriorityProfile, RealtimePriorityGuard};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum VirtualDirection {
    Input,
    Output,
}

pub(crate) enum OutputSink {
    Discard,
    Record(Arc<Recorder>),
}

pub(crate) enum DeviceSource {
    Input(InputMedia),
    Output(OutputSink),
}

pub(crate) struct DeviceSpec {
    pub(crate) id: String,
    pub(crate) label: String,
    pub(crate) rate_hz: u32,
    pub(crate) channels: u16,
    pub(crate) skew_ppm: i32,
    pub(crate) period_frames: u32,
    pub(crate) source: DeviceSource,
}

impl DeviceSpec {
    pub(crate) fn direction(&self) -> VirtualDirection {
        match self.source {
            DeviceSource::Input(_) => VirtualDirection::Input,
            DeviceSource::Output(_) => VirtualDirection::Output,
        }
    }

    fn range(&self) -> SupportedStreamConfigRange {
        SupportedStreamConfigRange::new(
            self.channels,
            self.rate_hz,
            self.rate_hz,
            SupportedBufferSize::Range {
                min: self.period_frames,
                max: self.period_frames,
            },
            SampleFormat::F32,
        )
    }
}

#[derive(Clone)]
pub struct VirtualDevice {
    spec: Arc<DeviceSpec>,
    clock: Arc<dyn VirtualClock>,
}

impl VirtualDevice {
    pub(crate) fn new(spec: DeviceSpec, clock: Arc<dyn VirtualClock>) -> Self {
        Self {
            spec: Arc::new(spec),
            clock,
        }
    }

    pub(crate) fn device_id(&self) -> DeviceId {
        DeviceId::new(HostId::Custom, &self.spec.id)
    }

    fn configs(
        &self,
        direction: VirtualDirection,
    ) -> std::option::IntoIter<SupportedStreamConfigRange> {
        (self.spec.direction() == direction)
            .then(|| self.spec.range())
            .into_iter()
    }

    fn default_config(&self, direction: VirtualDirection) -> Result<SupportedStreamConfig, Error> {
        self.configs(direction)
            .next()
            .map(|range| range.with_sample_rate(self.spec.rate_hz))
            .ok_or_else(|| Error::new(ErrorKind::UnsupportedConfig))
    }

    fn checked_period(
        &self,
        direction: VirtualDirection,
        config: &StreamConfig,
        sample_format: SampleFormat,
    ) -> Result<u32, Error> {
        if self.spec.direction() != direction
            || sample_format != SampleFormat::F32
            || config.channels != self.spec.channels
            || config.sample_rate != self.spec.rate_hz
        {
            return Err(Error::new(ErrorKind::UnsupportedConfig));
        }
        let period = match config.buffer_size {
            BufferSize::Default => self.spec.period_frames,
            BufferSize::Fixed(frames) => frames,
        };
        if !(super::config::VIRTUAL_PERIOD_FRAMES_MIN..=super::config::VIRTUAL_PERIOD_FRAMES_MAX)
            .contains(&period)
        {
            return Err(Error::new(ErrorKind::UnsupportedConfig));
        }
        Ok(period)
    }

    fn pacer(&self, period_frames: u32) -> Pacer {
        Pacer::new(
            self.spec.rate_hz,
            self.spec.skew_ppm,
            period_frames,
            self.clock.now(),
        )
    }
}

impl PartialEq for VirtualDevice {
    fn eq(&self, other: &Self) -> bool {
        self.spec.id == other.spec.id && self.spec.direction() == other.spec.direction()
    }
}

impl Eq for VirtualDevice {}

impl Hash for VirtualDevice {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.spec.id.hash(state);
        self.spec.direction().hash(state);
    }
}

impl core::fmt::Debug for VirtualDevice {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("VirtualDevice")
            .field("id", &self.spec.id)
            .field("direction", &self.spec.direction())
            .finish()
    }
}

impl core::fmt::Display for VirtualDevice {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.write_str(&self.spec.label)
    }
}

fn instant(at: Duration) -> StreamInstant {
    StreamInstant::new(at.as_secs(), at.subsec_nanos())
}

struct StreamControls {
    stop: AtomicBool,
    playing: AtomicBool,
}

pub struct VirtualStream {
    controls: Arc<StreamControls>,
    clock: Arc<dyn VirtualClock>,
    period_frames: u32,
    thread: Option<JoinHandle<()>>,
}

impl VirtualStream {
    fn spawn(
        device: &VirtualDevice,
        period_frames: u32,
        name: &str,
        run: impl FnOnce(Arc<StreamControls>, Pacer) + Send + 'static,
    ) -> Result<Self, Error> {
        let controls = Arc::new(StreamControls {
            stop: AtomicBool::new(false),
            playing: AtomicBool::new(false),
        });
        let clock = Arc::clone(&device.clock);
        let pacer = device.pacer(period_frames);
        clock.attach();
        let thread_controls = Arc::clone(&controls);
        let thread_clock = Arc::clone(&clock);
        let spawned = std::thread::Builder::new()
            .name(format!("virtual-audio-{name}"))
            .spawn(move || {
                let _priority = RealtimePriorityGuard::acquire(PriorityProfile::Audio).ok();
                run(thread_controls, pacer);
                thread_clock.detach();
            });
        match spawned {
            Ok(thread) => Ok(Self {
                controls,
                clock,
                period_frames,
                thread: Some(thread),
            }),
            Err(_) => {
                clock.detach();
                Err(Error::new(ErrorKind::ResourceExhausted))
            }
        }
    }
}

impl StreamTrait for VirtualStream {
    fn play(&self) -> Result<(), Error> {
        self.controls.playing.store(true, Ordering::Release);
        Ok(())
    }

    fn pause(&self) -> Result<(), Error> {
        self.controls.playing.store(false, Ordering::Release);
        Ok(())
    }

    fn now(&self) -> StreamInstant {
        instant(self.clock.now())
    }

    fn buffer_size(&self) -> Result<FrameCount, Error> {
        Ok(self.period_frames)
    }
}

impl Drop for VirtualStream {
    fn drop(&mut self) {
        self.controls.stop.store(true, Ordering::Release);
        self.clock.wake();
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

struct InputLoop {
    media: InputMedia,
    position: usize,
}

impl InputLoop {
    fn fill(&mut self, out: &mut [f32]) {
        let samples = &self.media.samples;
        let mut written = 0;
        while written < out.len() {
            let take = (out.len() - written).min(samples.len() - self.position);
            out[written..written + take]
                .copy_from_slice(&samples[self.position..self.position + take]);
            written += take;
            self.position = (self.position + take) % samples.len();
        }
    }
}

fn run_input<D>(
    controls: &StreamControls,
    clock: &dyn VirtualClock,
    mut pacer: Pacer,
    media: InputMedia,
    mut data_callback: D,
) where
    D: FnMut(&Data, &InputCallbackInfo) + Send + 'static,
{
    let channels = usize::from(media.channels);
    let mut buffer = vec![0.0f32; pacer.period_frames() as usize * channels];
    let mut source = InputLoop { media, position: 0 };
    loop {
        let deadline = pacer.next_deadline();
        clock.wait_until(deadline, &controls.stop);
        if controls.stop.load(Ordering::Acquire) {
            return;
        }
        if controls.playing.load(Ordering::Acquire) {
            source.fill(&mut buffer);
            let data = unsafe {
                Data::from_parts(buffer.as_mut_ptr().cast(), buffer.len(), SampleFormat::F32)
            };
            let info = InputCallbackInfo::new(InputStreamTimestamp {
                callback: instant(clock.now()),
                capture: instant(pacer.period_start()),
            });
            data_callback(&data, &info);
        }
        pacer.advance();
    }
}

struct OutputRun {
    sink_channels: u16,
    tap: Option<RecordTap>,
}

fn run_output<D>(
    controls: &StreamControls,
    clock: &dyn VirtualClock,
    mut pacer: Pacer,
    mut run: OutputRun,
    mut data_callback: D,
) where
    D: FnMut(&mut Data, &OutputCallbackInfo) + Send + 'static,
{
    let channels = usize::from(run.sink_channels);
    let mut buffer = vec![0.0f32; pacer.period_frames() as usize * channels];
    let mut timing = CallbackTiming::default();
    while !controls.stop.load(Ordering::Acquire) {
        let deadline = pacer.next_deadline();
        let period_start = pacer.period_start();
        clock.wait_until(period_start, &controls.stop);
        if controls.stop.load(Ordering::Acquire) {
            break;
        }
        if controls.playing.load(Ordering::Acquire) {
            buffer.fill(0.0);
            let woke = clock.now();
            let mut data = unsafe {
                Data::from_parts(buffer.as_mut_ptr().cast(), buffer.len(), SampleFormat::F32)
            };
            let info = OutputCallbackInfo::new(OutputStreamTimestamp {
                callback: instant(woke),
                playback: instant(deadline),
            });
            data_callback(&mut data, &info);
            let late_ns = woke.saturating_sub(period_start).as_nanos() as u64;
            let callback_ns = clock.now().saturating_sub(woke).as_nanos() as u64;
            let period_ns = deadline.saturating_sub(period_start).as_nanos() as u64;
            timing.record(
                u64::from(pacer.period_frames()),
                late_ns,
                period_ns,
                callback_ns,
            );
            if buffer.iter().all(|sample| *sample == 0.0) {
                timing.silent_callbacks += 1;
            }
            if let Some(tap) = run.tap.as_mut() {
                tap.write(&buffer, timing);
            }
        }
        pacer.advance();
    }
}

impl DeviceTrait for VirtualDevice {
    type SupportedInputConfigs = std::option::IntoIter<SupportedStreamConfigRange>;
    type SupportedOutputConfigs = std::option::IntoIter<SupportedStreamConfigRange>;
    type Stream = VirtualStream;

    fn description(&self) -> Result<DeviceDescription, Error> {
        Ok(DeviceDescriptionBuilder::new(&self.spec.label).build())
    }

    fn id(&self) -> Result<DeviceId, Error> {
        Ok(self.device_id())
    }

    fn supported_input_configs(&self) -> Result<Self::SupportedInputConfigs, Error> {
        Ok(self.configs(VirtualDirection::Input))
    }

    fn supported_output_configs(&self) -> Result<Self::SupportedOutputConfigs, Error> {
        Ok(self.configs(VirtualDirection::Output))
    }

    fn default_input_config(&self) -> Result<SupportedStreamConfig, Error> {
        self.default_config(VirtualDirection::Input)
    }

    fn default_output_config(&self) -> Result<SupportedStreamConfig, Error> {
        self.default_config(VirtualDirection::Output)
    }

    fn build_input_stream_raw<D, E>(
        &self,
        config: StreamConfig,
        sample_format: SampleFormat,
        data_callback: D,
        _error_callback: E,
        _timeout: Option<Duration>,
    ) -> Result<Self::Stream, Error>
    where
        D: FnMut(&Data, &InputCallbackInfo) + Send + 'static,
        E: FnMut(Error) + Send + 'static,
    {
        let period = self.checked_period(VirtualDirection::Input, &config, sample_format)?;
        let DeviceSource::Input(media) = &self.spec.source else {
            return Err(Error::new(ErrorKind::UnsupportedConfig));
        };
        let media = media.clone();
        let clock = Arc::clone(&self.clock);
        VirtualStream::spawn(self, period, &self.spec.id, move |controls, pacer| {
            run_input(&controls, clock.as_ref(), pacer, media, data_callback);
        })
    }

    fn build_output_stream_raw<D, E>(
        &self,
        config: StreamConfig,
        sample_format: SampleFormat,
        data_callback: D,
        _error_callback: E,
        _timeout: Option<Duration>,
    ) -> Result<Self::Stream, Error>
    where
        D: FnMut(&mut Data, &OutputCallbackInfo) + Send + 'static,
        E: FnMut(Error) + Send + 'static,
    {
        let period = self.checked_period(VirtualDirection::Output, &config, sample_format)?;
        let spec = Arc::clone(&self.spec);
        let clock = Arc::clone(&self.clock);
        let tap = match &spec.source {
            DeviceSource::Output(OutputSink::Record(recorder)) => Some(
                recorder
                    .begin(Segment {
                        start_frame: 0,
                        start_ns: clock.now().as_nanos() as u64,
                        sample_rate: spec.rate_hz,
                        channels: spec.channels,
                        skew_ppm: spec.skew_ppm,
                        period_frames: period,
                    })
                    .map_err(|error| {
                        Error::with_message(ErrorKind::PermissionDenied, error.to_string())
                    })?,
            ),
            _ => None,
        };
        let run = OutputRun {
            sink_channels: spec.channels,
            tap,
        };
        VirtualStream::spawn(self, period, &self.spec.id, move |controls, pacer| {
            run_output(&controls, clock.as_ref(), pacer, run, data_callback);
        })
    }
}

#[derive(Clone, Default)]
pub struct VirtualHost {
    devices: Arc<Vec<VirtualDevice>>,
}

impl VirtualHost {
    pub(crate) fn new(devices: Vec<VirtualDevice>) -> Self {
        Self {
            devices: Arc::new(devices),
        }
    }

    fn default_device(&self, direction: VirtualDirection) -> Option<VirtualDevice> {
        self.devices
            .iter()
            .find(|device| device.spec.direction() == direction)
            .cloned()
    }
}

impl HostTrait for VirtualHost {
    type Devices = std::vec::IntoIter<VirtualDevice>;
    type Device = VirtualDevice;

    fn is_available() -> bool {
        true
    }

    fn devices(&self) -> Result<Self::Devices, Error> {
        Ok(self.devices.as_ref().clone().into_iter())
    }

    fn default_input_device(&self) -> Option<Self::Device> {
        self.default_device(VirtualDirection::Input)
    }

    fn default_output_device(&self) -> Option<Self::Device> {
        self.default_device(VirtualDirection::Output)
    }
}
