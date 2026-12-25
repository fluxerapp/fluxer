// SPDX-License-Identifier: AGPL-3.0-or-later

use std::fs::File;
use std::io::{BufWriter, Write};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::thread::JoinHandle;
use std::time::{Duration, Instant};

use parking_lot::Mutex;
use rtrb::{Consumer, Producer, RingBuffer};
use serde::Serialize;

use super::config::VirtualAudioError;

const RECORD_BUFFER_BYTES: usize = 1 << 20;
const RECORD_RING_SECONDS: u32 = 8;
const RECORD_DRAIN_INTERVAL: Duration = Duration::from_millis(5);
const RECORD_FLUSH_INTERVAL: Duration = Duration::from_secs(1);

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct CallbackTiming {
    pub(crate) callbacks: u64,
    pub(crate) frames: u64,
    pub(crate) underruns: u64,
    pub(crate) late_callbacks: u64,
    pub(crate) max_late_ns: u64,
    pub(crate) max_callback_ns: u64,
    pub(crate) silent_callbacks: u64,
}

impl CallbackTiming {
    pub(crate) fn record(&mut self, frames: u64, late_ns: u64, period_ns: u64, callback_ns: u64) {
        self.callbacks += 1;
        self.frames += frames;
        if late_ns > period_ns / 2 {
            self.late_callbacks += 1;
        }
        if late_ns >= period_ns {
            self.underruns += 1;
        }
        self.max_late_ns = self.max_late_ns.max(late_ns);
        self.max_callback_ns = self.max_callback_ns.max(callback_ns);
    }

    fn combined(self, other: Self) -> Self {
        Self {
            callbacks: self.callbacks + other.callbacks,
            frames: self.frames + other.frames,
            underruns: self.underruns + other.underruns,
            late_callbacks: self.late_callbacks + other.late_callbacks,
            max_late_ns: self.max_late_ns.max(other.max_late_ns),
            max_callback_ns: self.max_callback_ns.max(other.max_callback_ns),
            silent_callbacks: self.silent_callbacks + other.silent_callbacks,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Segment {
    pub(crate) start_frame: u64,
    pub(crate) start_ns: u64,
    pub(crate) sample_rate: u32,
    pub(crate) channels: u16,
    pub(crate) skew_ppm: i32,
    pub(crate) period_frames: u32,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
struct Sidecar<'a> {
    format: &'static str,
    file: String,
    frames: u64,
    dropped_frames: u64,
    timing: CallbackTiming,
    segments: &'a [Segment],
}

pub(crate) struct RecordTap {
    samples: Producer<f32>,
    timings: Producer<CallbackTiming>,
    channels: usize,
    dropped_frames: Arc<AtomicU64>,
    done: Arc<AtomicBool>,
}

impl RecordTap {
    pub(crate) fn write(&mut self, interleaved: &[f32], timing: CallbackTiming) {
        let fits = self.samples.slots() >= interleaved.len() && self.timings.slots() > 0;
        if !fits {
            let frames = (interleaved.len() / self.channels) as u64;
            self.dropped_frames.fetch_add(frames, Ordering::Relaxed);
            return;
        }
        if let Ok(chunk) = self.samples.write_chunk_uninit(interleaved.len()) {
            chunk.fill_from_iter(interleaved.iter().copied());
        }
        let _ = self.timings.push(timing);
    }
}

impl Drop for RecordTap {
    fn drop(&mut self) {
        self.done.store(true, Ordering::Release);
    }
}

struct TapReader {
    samples: Consumer<f32>,
    timings: Consumer<CallbackTiming>,
    channels: u16,
    timing: CallbackTiming,
    dropped_frames: Arc<AtomicU64>,
    done: Arc<AtomicBool>,
}

struct RecorderState {
    file: Option<BufWriter<File>>,
    frames: u64,
    dropped_frames: u64,
    closed_timing: CallbackTiming,
    taps: Vec<TapReader>,
    segments: Vec<Segment>,
    error: Option<String>,
    last_flush: Instant,
}

impl RecorderState {
    fn drain(&mut self, path: &Path) {
        let mut finished_any = false;
        let mut index = 0;
        while index < self.taps.len() {
            let finished = self.taps[index].done.load(Ordering::Acquire);
            self.drain_tap(index);
            if finished {
                let tap = self.taps.swap_remove(index);
                self.closed_timing = self.closed_timing.combined(tap.timing);
                self.dropped_frames += tap.dropped_frames.load(Ordering::Relaxed);
                finished_any = true;
            } else {
                index += 1;
            }
        }
        if finished_any || self.last_flush.elapsed() >= RECORD_FLUSH_INTERVAL {
            self.flush(path);
        }
    }

    fn drain_tap(&mut self, index: usize) {
        let tap = &mut self.taps[index];
        while let Ok(timing) = tap.timings.pop() {
            tap.timing = timing;
        }
        let available = tap.samples.slots();
        let Ok(chunk) = tap.samples.read_chunk(available) else {
            return;
        };
        let channels = usize::from(tap.channels);
        let (first, second) = chunk.as_slices();
        let mut failure = None;
        if let Some(file) = self.file.as_mut() {
            for sample in first.iter().chain(second) {
                if let Err(error) = file.write_all(&sample.to_le_bytes()) {
                    failure = Some(error.to_string());
                    break;
                }
            }
        }
        chunk.commit_all();
        self.frames += (available / channels) as u64;
        if let Some(error) = failure {
            self.error.get_or_insert(error);
        }
    }

    fn timing(&self) -> CallbackTiming {
        self.taps.iter().fold(self.closed_timing, |timing, tap| {
            timing.combined(tap.timing)
        })
    }

    fn dropped(&self) -> u64 {
        self.taps.iter().fold(self.dropped_frames, |dropped, tap| {
            dropped + tap.dropped_frames.load(Ordering::Relaxed)
        })
    }

    fn flush(&mut self, path: &Path) {
        self.last_flush = Instant::now();
        if let Some(file) = self.file.as_mut()
            && let Err(error) = file.flush()
        {
            self.error.get_or_insert(error.to_string());
        }
        let sidecar = Sidecar {
            format: "f32le",
            file: path.display().to_string(),
            frames: self.frames,
            dropped_frames: self.dropped(),
            timing: self.timing(),
            segments: &self.segments,
        };
        let Ok(text) = serde_json::to_string_pretty(&sidecar) else {
            return;
        };
        let target = sidecar_path(path);
        let staging = target.with_extension("json.tmp");
        let written =
            std::fs::write(&staging, text).and_then(|()| std::fs::rename(&staging, &target));
        if let Err(error) = written {
            self.error.get_or_insert(error.to_string());
        }
    }
}

struct Writer {
    stop: Arc<AtomicBool>,
    thread: JoinHandle<()>,
}

pub(crate) struct Recorder {
    path: PathBuf,
    state: Arc<Mutex<RecorderState>>,
    writer: Mutex<Option<Writer>>,
}

impl Recorder {
    pub(crate) fn new(path: PathBuf) -> Arc<Self> {
        Arc::new(Self {
            path,
            state: Arc::new(Mutex::new(RecorderState {
                file: None,
                frames: 0,
                dropped_frames: 0,
                closed_timing: CallbackTiming::default(),
                taps: Vec::new(),
                segments: Vec::new(),
                error: None,
                last_flush: Instant::now(),
            })),
            writer: Mutex::new(None),
        })
    }

    pub(crate) fn begin(&self, segment: Segment) -> Result<RecordTap, VirtualAudioError> {
        self.begin_with_capacity(segment, RECORD_RING_SECONDS)
    }

    pub(crate) fn begin_with_capacity(
        &self,
        segment: Segment,
        seconds: u32,
    ) -> Result<RecordTap, VirtualAudioError> {
        assert!(segment.channels > 0 && segment.period_frames > 0 && seconds > 0);
        let mut state = self.state.lock();
        state.drain(&self.path);
        if state.file.is_none() {
            if let Some(parent) = self.path.parent() {
                std::fs::create_dir_all(parent)
                    .map_err(|error| VirtualAudioError::Record(error.to_string()))?;
            }
            let file = File::create(&self.path)
                .map_err(|error| VirtualAudioError::Record(error.to_string()))?;
            state.file = Some(BufWriter::with_capacity(RECORD_BUFFER_BYTES, file));
        }
        self.start_writer()?;
        let frames = segment.sample_rate as usize * seconds as usize;
        let (samples, samples_reader) =
            RingBuffer::<f32>::new(frames * usize::from(segment.channels));
        let (timings, timings_reader) =
            RingBuffer::<CallbackTiming>::new(frames.div_ceil(segment.period_frames as usize));
        let dropped_frames = Arc::new(AtomicU64::new(0));
        let done = Arc::new(AtomicBool::new(false));
        let start_frame = state.frames;
        state.segments.push(Segment {
            start_frame,
            ..segment
        });
        state.taps.push(TapReader {
            samples: samples_reader,
            timings: timings_reader,
            channels: segment.channels,
            timing: CallbackTiming::default(),
            dropped_frames: Arc::clone(&dropped_frames),
            done: Arc::clone(&done),
        });
        Ok(RecordTap {
            samples,
            timings,
            channels: usize::from(segment.channels),
            dropped_frames,
            done,
        })
    }

    fn start_writer(&self) -> Result<(), VirtualAudioError> {
        let mut writer = self.writer.lock();
        if writer.is_some() {
            return Ok(());
        }
        let stop = Arc::new(AtomicBool::new(false));
        let state = Arc::clone(&self.state);
        let path = self.path.clone();
        let thread_stop = Arc::clone(&stop);
        let thread = std::thread::Builder::new()
            .name("virtual-audio-recorder".to_owned())
            .spawn(move || {
                while !thread_stop.load(Ordering::Acquire) {
                    std::thread::sleep(RECORD_DRAIN_INTERVAL);
                    state.lock().drain(&path);
                }
            })
            .map_err(|error| VirtualAudioError::Record(error.to_string()))?;
        *writer = Some(Writer { stop, thread });
        Ok(())
    }

    pub(crate) fn sync(&self) {
        let mut state = self.state.lock();
        state.drain(&self.path);
        state.flush(&self.path);
    }
}

impl Drop for Recorder {
    fn drop(&mut self) {
        if let Some(writer) = self.writer.get_mut().take() {
            writer.stop.store(true, Ordering::Release);
            let _ = writer.thread.join();
        }
        self.sync();
    }
}

pub(crate) fn sidecar_path(record: &Path) -> PathBuf {
    let mut name = record.as_os_str().to_owned();
    name.push(".json");
    PathBuf::from(name)
}
