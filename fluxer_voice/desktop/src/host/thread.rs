// SPDX-License-Identifier: AGPL-3.0-or-later

use std::net::SocketAddr;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, PoisonError};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use fluxer_voice_client_core::dave::{DaveBackendFactory, NativeDaveFactory};
use fluxer_voice_client_core::session::direct::{DirectInput, DirectOutput};
use fluxer_voice_client_core::transport::driver::{
    self, DriverHandle, DriverHost, EarlyDial, EarlyOutcome, HostRuntime, HostUnpark, MoveDial,
};
use fluxer_voice_client_core::{
    ClientSession, MediaProtection, Micros, SessionEvent, TransportFactory,
};

use super::audio::AudioDevices;
use super::pressure::OsPressure;
use super::pump::{
    ConnectPlan, DAVE_IDENTITY, EncodedVideo, EventSink, HostInput, MicEncoders, Pump, PumpInputs,
};
use crate::screen_audio::ScreenAudioPcm;

pub const PUMP_IDLE_PARK: Duration = Duration::from_millis(10);

struct Wake {
    driver: Mutex<Option<DriverHandle>>,
    shutdown: AtomicBool,
    pump: HostUnpark,
}

impl Wake {
    fn wake(&self) {
        let driver = self.driver.lock().unwrap_or_else(PoisonError::into_inner);
        match driver.as_ref() {
            Some(handle) => handle.wake(),
            None => self.pump.unpark(),
        }
    }
}

pub struct PumpThread {
    inputs: Arc<PumpInputs>,
    wake: Arc<Wake>,
    join: Option<JoinHandle<()>>,
}

impl PumpThread {
    pub fn spawn(
        sink: Box<dyn EventSink>,
        encoders: Box<dyn MicEncoders>,
        audio: Box<dyn AudioDevices>,
    ) -> std::io::Result<Self> {
        let inputs = Arc::new(PumpInputs::new());
        let runtime = HostRuntime::new().map_err(std::io::Error::other)?;
        let wake = Arc::new(Wake {
            driver: Mutex::new(None),
            shutdown: AtomicBool::new(false),
            pump: runtime.unparker(),
        });
        let frames_wake = Arc::clone(&wake);
        let pump = Pump::new(Arc::clone(&inputs), sink, encoders, audio)
            .with_frame_waker(Arc::new(move || frames_wake.wake()))
            .with_pressure(Box::new(OsPressure::new()));
        let thread_wake = Arc::clone(&wake);
        let join = thread::Builder::new()
            .name("fluxer-voice-pump".to_owned())
            .spawn(move || run(pump, &thread_wake, &runtime))?;
        Ok(Self {
            inputs,
            wake,
            join: Some(join),
        })
    }

    pub fn command(&self, input: HostInput) -> bool {
        let accepted = self.inputs.commands.push(input);
        self.wake();
        accepted
    }

    pub fn push_video(&self, video: EncodedVideo) -> bool {
        let accepted = self.inputs.push_video(video);
        self.wake();
        accepted
    }

    pub fn refuse_video(&self) {
        self.inputs.refuse_video();
    }

    pub fn push_screen_audio(&self, pcm: ScreenAudioPcm) -> bool {
        let accepted = self.inputs.screen_audio.push(pcm);
        self.wake();
        accepted
    }

    #[must_use]
    pub fn is_running(&self) -> bool {
        self.join.as_ref().is_some_and(|join| !join.is_finished())
    }

    pub fn shutdown(&mut self) {
        self.wake.shutdown.store(true, Ordering::Release);
        self.wake();
        if let Some(join) = self.join.take() {
            let _ = join.join();
        }
    }

    fn wake(&self) {
        self.wake.wake();
    }
}

impl Drop for PumpThread {
    fn drop(&mut self) {
        self.shutdown();
    }
}

struct Hosted<'p> {
    pump: &'p mut Pump,
    wake: &'p Wake,
}

impl DriverHost for Hosted<'_> {
    fn on_inputs(&mut self, session: &mut ClientSession, now: Micros) -> bool {
        if self.wake.shutdown.load(Ordering::Acquire) && !self.pump.destroyed() {
            self.pump.destroy(Some(session), now);
        }
        self.pump.tick(Some(session), now)
    }

    fn on_event(&mut self, event: SessionEvent) {
        self.pump.on_session_event(event);
    }

    fn on_dialled(&mut self, remote: SocketAddr) {
        self.pump.media_dialled(remote);
    }

    fn on_early(&mut self, outcome: EarlyOutcome) {
        self.pump.early_outcome(outcome);
    }

    fn take_move_dial(&mut self) -> Option<MoveDial> {
        self.pump.take_move_dial()
    }

    fn take_direct_inputs(&mut self, inputs: &mut Vec<DirectInput>) {
        self.pump.take_direct_inputs(inputs);
    }

    fn on_direct_output(&mut self, output: DirectOutput) {
        self.pump.direct_output(output);
    }
}

fn run(mut pump: Pump, wake: &Wake, runtime: &HostRuntime) {
    let origin = Instant::now();
    let clock = || Micros(u64::try_from(origin.elapsed().as_micros()).unwrap_or(u64::MAX));
    let mut early: Option<EarlyDial> = None;
    loop {
        if wake.shutdown.load(Ordering::Acquire) && !pump.destroyed() {
            pump.destroy::<ClientSession>(None, clock());
        }
        pump.tick::<ClientSession>(None, clock());
        if let Some(plan) = pump.take_early() {
            early = Some(runtime.dial_early(plan.target, plan.setup));
        }
        if early.as_ref().is_some_and(EarlyDial::is_ready) {
            pump.early_dialled();
        }
        if let Some(plan) = pump.take_connect() {
            connect(&mut pump, wake, runtime, plan, early.take());
            continue;
        }
        if pump.destroyed() {
            return;
        }
        runtime.park(PUMP_IDLE_PARK);
    }
}

fn connect(
    pump: &mut Pump,
    wake: &Wake,
    runtime: &HostRuntime,
    plan: ConnectPlan,
    early: Option<EarlyDial>,
) {
    let ConnectPlan {
        target,
        config,
        key,
    } = plan;
    let (handle, inbox) = driver::driver_channel();
    *wake.driver.lock().unwrap_or_else(PoisonError::into_inner) = Some(handle);
    let factory: Box<dyn DaveBackendFactory> = match (config.media_protection(), key) {
        (MediaProtection::Dave, Some(key)) => Box::new(NativeDaveFactory::new(DAVE_IDENTITY, key)),
        (MediaProtection::Transport, None) => Box::new(TransportFactory),
        (protection, key) => {
            panic!(
                "a {protection:?} connect plan has a dave key: {}",
                key.is_some()
            )
        }
    };
    let mut host = Hosted { pump, wake };
    let _ = runtime.run_hosted(target, config, factory, inbox, &mut host, early);
    *wake.driver.lock().unwrap_or_else(PoisonError::into_inner) = None;
    host.pump.connection_finished();
}
