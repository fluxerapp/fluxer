// SPDX-License-Identifier: AGPL-3.0-or-later

mod clock;
mod config;
mod device;
mod media;
mod pacer;
mod recorder;

use std::path::Path;
use std::sync::{Arc, OnceLock};

pub use clock::{MonotonicVirtualClock, VirtualClock};
pub use config::{
    InputFileFormat, VIRTUAL_AUDIO_ENV, VirtualAudioConfig, VirtualAudioError, VirtualInputConfig,
    VirtualOutputConfig,
};
pub use device::{VirtualDevice, VirtualHost};

use device::{DeviceSource, DeviceSpec, OutputSink};
use recorder::Recorder;

pub struct VirtualAudio {
    host: VirtualHost,
    load_error: Option<String>,
}

impl VirtualAudio {
    pub fn from_config(
        config: &VirtualAudioConfig,
        clock: Arc<dyn VirtualClock>,
    ) -> Result<Self, VirtualAudioError> {
        let mut inputs: Vec<&VirtualInputConfig> = config.inputs.iter().collect();
        inputs.sort_by_key(|input| !input.default);
        let mut outputs: Vec<&VirtualOutputConfig> = config.outputs.iter().collect();
        outputs.sort_by_key(|output| !output.default);
        let mut devices = Vec::with_capacity(inputs.len() + outputs.len());
        for input in inputs {
            let media = media::load_input(input)?;
            devices.push(VirtualDevice::new(
                DeviceSpec {
                    id: input.id.clone(),
                    label: input.label.clone().unwrap_or_else(|| input.id.clone()),
                    rate_hz: media.rate_hz,
                    channels: media.channels,
                    skew_ppm: input.skew_ppm,
                    period_frames: config::period_frames(input.period_frames, media.rate_hz),
                    source: DeviceSource::Input(media),
                },
                Arc::clone(&clock),
            ));
        }
        for output in outputs {
            let rate_hz = config::output_rate_hz(output);
            let sink = output.record.clone().map_or(OutputSink::Discard, |path| {
                OutputSink::Record(Recorder::new(path))
            });
            devices.push(VirtualDevice::new(
                DeviceSpec {
                    id: output.id.clone(),
                    label: output.label.clone().unwrap_or_else(|| output.id.clone()),
                    rate_hz,
                    channels: config::output_channels(output),
                    skew_ppm: output.skew_ppm,
                    period_frames: config::period_frames(output.period_frames, rate_hz),
                    source: DeviceSource::Output(sink),
                },
                Arc::clone(&clock),
            ));
        }
        Ok(Self {
            host: VirtualHost::new(devices),
            load_error: None,
        })
    }

    pub fn unusable(error: &VirtualAudioError) -> Self {
        Self {
            host: VirtualHost::default(),
            load_error: Some(error.to_string()),
        }
    }

    pub fn load(path: &Path, clock: Arc<dyn VirtualClock>) -> Self {
        match VirtualAudioConfig::read(path).and_then(|config| Self::from_config(&config, clock)) {
            Ok(audio) => audio,
            Err(error) => {
                eprintln!("[fluxer-voice] {error}, no audio device can open");
                Self::unusable(&error)
            }
        }
    }

    pub fn host(&self) -> &VirtualHost {
        &self.host
    }

    pub fn cpal_host(&self) -> cpal::Host {
        cpal::Host::from(cpal::platform::CustomHost::from_host(self.host.clone()))
    }

    pub fn load_error(&self) -> Option<&str> {
        self.load_error.as_deref()
    }
}

static ACTIVE: OnceLock<Option<Arc<VirtualAudio>>> = OnceLock::new();

fn load_from_env() -> Option<Arc<VirtualAudio>> {
    let path = std::env::var_os(VIRTUAL_AUDIO_ENV).filter(|value| !value.is_empty())?;
    Some(Arc::new(VirtualAudio::load(
        Path::new(&path),
        MonotonicVirtualClock::shared(),
    )))
}

pub fn active() -> Option<Arc<VirtualAudio>> {
    ACTIVE.get_or_init(load_from_env).clone()
}

pub fn is_active() -> bool {
    active().is_some()
}
