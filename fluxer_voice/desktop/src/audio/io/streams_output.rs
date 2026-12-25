// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::time::{Duration, Instant};

use parking_lot::Mutex;

use crate::audio::io::echo_reference::EchoReference;
use crate::audio::io::engine::AudioIoError;
use crate::audio::io::enumerate::{DeviceDirection, default_device_id, validate_device_id};
use crate::audio::io::playout::{PlayoutBuilder, PlayoutStream, open_playout};
use crate::audio::io::playout_pull::RemotePlayout;
use crate::audio::io::render_identity::STREAMS_IDENTITY;
use crate::audio::io::ring::{RENDER_REF_RING_CAP_SAMPLES, RenderRefRing};
use crate::rt::AudioCallbackPriorityRequest;

pub const STREAMS_OUTPUT_RETRY_INTERVAL: Duration = Duration::from_secs(5);

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub enum StreamsOutputChoice {
    #[default]
    SameAsVoice,
    SystemDefault,
    Device(String),
}

pub fn streams_device_id(
    choice: &StreamsOutputChoice,
    voice_output_id: Option<&str>,
) -> Option<String> {
    match choice {
        StreamsOutputChoice::SameAsVoice => voice_output_id.map(str::to_owned),
        StreamsOutputChoice::SystemDefault => None,
        StreamsOutputChoice::Device(id) => Some(id.clone()),
    }
}

pub fn same_output_device(
    voice_output_id: Option<&str>,
    streams_output_id: Option<&str>,
    default_output_id: Option<&str>,
) -> bool {
    let voice = voice_output_id.or(default_output_id);
    let streams = streams_output_id.or(default_output_id);
    voice.is_some() && voice == streams
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct StreamsOutputKey {
    device_id: Option<String>,
    voice_output_id: Option<String>,
    voice_default_id: Option<String>,
    echo: Option<usize>,
}

#[derive(Clone, Default)]
pub(crate) struct StreamsOutputContext {
    pub playing: bool,
    pub voice_output_id: Option<String>,
    pub voice_default_id: Option<String>,
    pub echo: Option<Arc<EchoReference>>,
}

pub(crate) struct StreamsOutput {
    remote: Arc<RemotePlayout>,
    voice: Arc<RemotePlayout>,
    choice: StreamsOutputChoice,
    context: StreamsOutputContext,
    stream: Option<Box<PlayoutStream>>,
    built: Option<StreamsOutputKey>,
    echo: Option<Arc<EchoReference>>,
    retry_at: Option<Instant>,
    open_failures: u64,
    callback_priority_request: AudioCallbackPriorityRequest,
}

pub(crate) struct StreamsOutputOpen {
    wanted: StreamsOutputKey,
    remote: Arc<RemotePlayout>,
    echo: Option<Arc<EchoReference>>,
    voice: Option<String>,
    callback_priority_request: AudioCallbackPriorityRequest,
    now: Instant,
}

struct OpenedStreams {
    stream: Box<PlayoutStream>,
    echo: Option<Arc<EchoReference>>,
}

impl StreamsOutput {
    pub(crate) fn new(
        remote: Arc<RemotePlayout>,
        voice: Arc<RemotePlayout>,
        callback_priority_request: AudioCallbackPriorityRequest,
    ) -> Self {
        assert!(!Arc::ptr_eq(&remote, &voice));
        voice.set_fallback(Some(Arc::clone(&remote)));
        Self {
            remote,
            voice,
            choice: StreamsOutputChoice::SameAsVoice,
            context: StreamsOutputContext::default(),
            stream: None,
            built: None,
            echo: None,
            retry_at: None,
            open_failures: 0,
            callback_priority_request,
        }
    }

    pub(crate) fn remote(&self) -> &Arc<RemotePlayout> {
        &self.remote
    }

    pub(crate) fn choice(&self) -> &StreamsOutputChoice {
        &self.choice
    }

    pub(crate) fn set_choice(&mut self, choice: StreamsOutputChoice) {
        if let StreamsOutputChoice::Device(id) = &choice {
            assert!(validate_device_id(id).is_ok());
        }
        if self.choice != choice {
            self.choice = choice;
            self.retry_at = None;
        }
    }

    pub(crate) fn set_context(&mut self, context: StreamsOutputContext) {
        self.context = context;
    }

    pub(crate) fn stream(&self) -> Option<&PlayoutStream> {
        self.stream.as_deref()
    }

    pub(crate) fn is_open(&self) -> bool {
        self.stream.is_some()
    }

    pub(crate) fn open_failures(&self) -> u64 {
        self.open_failures
    }

    fn wanted_key(&self) -> Option<StreamsOutputKey> {
        if !self.context.playing {
            return None;
        }
        Some(StreamsOutputKey {
            device_id: streams_device_id(&self.choice, self.context.voice_output_id.as_deref()),
            voice_output_id: self.context.voice_output_id.clone(),
            voice_default_id: self.context.voice_default_id.clone(),
            echo: self
                .context
                .echo
                .as_ref()
                .map(|echo| Arc::as_ptr(echo) as usize),
        })
    }

    fn retry_pending(&self, now: Instant) -> bool {
        self.retry_at.is_some_and(|at| now < at)
    }

    pub(crate) fn due(&self, now: Instant) -> bool {
        let wanted = self.wanted_key();
        if wanted.is_none() {
            return self.built.is_some() || self.stream.is_some();
        }
        if self.retry_pending(now) {
            return false;
        }
        wanted != self.built
            || self.stream.is_none()
            || self
                .stream
                .as_ref()
                .is_some_and(|stream| stream.device_adapter_lost())
    }

    fn plan(&mut self, now: Instant) -> (Option<StreamsOutputOpen>, Option<Box<PlayoutStream>>) {
        if !self.due(now) {
            return (None, None);
        }
        let retired = self.take_stream();
        let Some(wanted) = self.wanted_key() else {
            return (None, retired);
        };
        let open = StreamsOutputOpen {
            wanted,
            remote: Arc::clone(&self.remote),
            echo: self.context.echo.clone(),
            voice: self
                .context
                .voice_output_id
                .clone()
                .or_else(|| self.context.voice_default_id.clone()),
            callback_priority_request: self.callback_priority_request.clone(),
            now,
        };
        (Some(open), retired)
    }

    fn finish(&mut self, open: StreamsOutputOpen, opened: Result<OpenedStreams, AudioIoError>) {
        assert!(self.stream.is_none());
        assert!(self.echo.is_none());
        match opened {
            Ok(opened) => {
                self.stream = Some(opened.stream);
                self.echo = opened.echo;
                self.retry_at = None;
            }
            Err(_) => {
                self.open_failures = self.open_failures.saturating_add(1);
                self.retry_at = Some(open.now + STREAMS_OUTPUT_RETRY_INTERVAL);
            }
        }
        self.built = Some(open.wanted);
    }

    fn take_stream(&mut self) -> Option<Box<PlayoutStream>> {
        let stream = self.stream.take();
        if let Some(echo) = self.echo.take() {
            drop(echo.detach_streams_render_reference());
        }
        self.built = None;
        stream
    }

    pub(crate) fn close(&mut self) -> Option<Box<PlayoutStream>> {
        self.take_stream()
    }
}

impl StreamsOutputOpen {
    fn open(&self) -> Result<OpenedStreams, AudioIoError> {
        let mut builder = PlayoutBuilder::new(Arc::clone(&self.remote))
            .with_identity(STREAMS_IDENTITY)
            .with_callback_priority_request(self.callback_priority_request.clone());
        let mut tapped = None;
        if let Some(echo) = self.echo.as_ref() {
            let default_output_id = default_device_id(DeviceDirection::Output);
            if same_output_device(
                self.voice.as_deref(),
                self.wanted.device_id.as_deref(),
                default_output_id.as_deref(),
            ) {
                let (producer, consumer) = RenderRefRing::create(RENDER_REF_RING_CAP_SAMPLES)
                    .map_err(|_| AudioIoError::EchoReferenceInit)?;
                drop(echo.attach_streams_render_reference(consumer));
                tapped = Some(Arc::clone(echo));
                builder = builder.with_render_ref(producer);
            }
        }
        let opened = open_playout(self.wanted.device_id.as_deref(), builder)
            .map_err(AudioIoError::from)
            .and_then(|stream| {
                stream.play()?;
                Ok(Box::new(stream))
            });
        match opened {
            Ok(stream) => Ok(OpenedStreams {
                stream,
                echo: tapped,
            }),
            Err(error) => {
                if let Some(echo) = tapped {
                    drop(echo.detach_streams_render_reference());
                }
                Err(error)
            }
        }
    }
}

pub(crate) fn sync_streams_output(streams: &Mutex<StreamsOutput>, now: Instant) {
    let (open, retired) = streams.lock().plan(now);
    drop(retired);
    let Some(open) = open else {
        return;
    };
    let opened = open.open();
    streams.lock().finish(open, opened);
}

impl Drop for StreamsOutput {
    fn drop(&mut self) {
        drop(self.take_stream());
        self.voice.set_fallback(None);
    }
}
