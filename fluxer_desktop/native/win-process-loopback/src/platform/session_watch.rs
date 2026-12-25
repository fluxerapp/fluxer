// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use crate::session_watch_activity::SessionActivity;
use windows::Win32::Foundation::PROPERTYKEY;
use windows::Win32::Media::Audio::{
    AudioSessionDisconnectReason, AudioSessionState, DEVICE_STATE, EDataFlow, ERole,
    IAudioSessionEvents, IAudioSessionEvents_Impl, IAudioSessionNotification,
    IAudioSessionNotification_Impl, IMMNotificationClient, IMMNotificationClient_Impl,
};
use windows::core::{BOOL, GUID};

const SESSION_MIXER_POLL_INTERVAL: Duration = Duration::from_millis(500);
const SESSION_MIXER_RESYNC_INTERVAL: Duration = Duration::from_secs(5);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum SessionMixerMode {
    Events,
    Poll,
}

impl SessionMixerMode {
    fn label(self) -> &'static str {
        match self {
            Self::Events => "events",
            Self::Poll => "poll",
        }
    }

    fn rescan_interval(self) -> Duration {
        match self {
            Self::Events => SESSION_MIXER_RESYNC_INTERVAL,
            Self::Poll => SESSION_MIXER_POLL_INTERVAL,
        }
    }
}

struct WatchSignal {
    event: OwnedHandle,
    devices_dirty: AtomicBool,
    sessions_dirty: AtomicBool,
}

impl WatchSignal {
    fn new() -> std::result::Result<Self, String> {
        let raw = unsafe { CreateEventW(None, false, false, PCWSTR::null()) }.map_err(
            |err: windows::core::Error| {
                format!(
                    "CreateEventW(session watch) failed: hr=0x{:08x}",
                    err.code().0 as u32
                )
            },
        )?;
        let event = OwnedHandle::new(raw)
            .ok_or_else(|| "CreateEventW(session watch) returned invalid handle".to_string())?;
        Ok(Self {
            event,
            devices_dirty: AtomicBool::new(false),
            sessions_dirty: AtomicBool::new(false),
        })
    }

    fn raise_devices(&self) {
        self.devices_dirty.store(true, Ordering::SeqCst);
        unsafe {
            let _ = SetEvent(self.event.raw());
        }
    }

    fn raise_sessions(&self) {
        self.sessions_dirty.store(true, Ordering::SeqCst);
        unsafe {
            let _ = SetEvent(self.event.raw());
        }
    }
}

#[implement(IMMNotificationClient, IAgileObject)]
struct DeviceWatch {
    signal: Arc<WatchSignal>,
}

impl IAgileObject_Impl for DeviceWatch_Impl {}

impl IMMNotificationClient_Impl for DeviceWatch_Impl {
    fn OnDeviceStateChanged(
        &self,
        _device_id: &PCWSTR,
        _state: DEVICE_STATE,
    ) -> windows::core::Result<()> {
        self.signal.raise_devices();
        Ok(())
    }

    fn OnDeviceAdded(&self, _device_id: &PCWSTR) -> windows::core::Result<()> {
        self.signal.raise_devices();
        Ok(())
    }

    fn OnDeviceRemoved(&self, _device_id: &PCWSTR) -> windows::core::Result<()> {
        self.signal.raise_devices();
        Ok(())
    }

    fn OnDefaultDeviceChanged(
        &self,
        flow: EDataFlow,
        role: ERole,
        _device_id: &PCWSTR,
    ) -> windows::core::Result<()> {
        if flow == eRender && role == eConsole {
            self.signal.raise_devices();
        }
        Ok(())
    }

    fn OnPropertyValueChanged(
        &self,
        _device_id: &PCWSTR,
        _key: &PROPERTYKEY,
    ) -> windows::core::Result<()> {
        Ok(())
    }
}

#[implement(IAudioSessionNotification, IAgileObject)]
struct SessionCreatedWatch {
    signal: Arc<WatchSignal>,
}

impl IAgileObject_Impl for SessionCreatedWatch_Impl {}

impl IAudioSessionNotification_Impl for SessionCreatedWatch_Impl {
    fn OnSessionCreated(
        &self,
        _new_session: windows::core::Ref<IAudioSessionControl>,
    ) -> windows::core::Result<()> {
        self.signal.raise_sessions();
        Ok(())
    }
}

#[implement(IAudioSessionEvents, IAgileObject)]
struct SessionStateWatch {
    signal: Arc<WatchSignal>,
}

impl IAgileObject_Impl for SessionStateWatch_Impl {}

impl IAudioSessionEvents_Impl for SessionStateWatch_Impl {
    fn OnDisplayNameChanged(
        &self,
        _name: &PCWSTR,
        _context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnIconPathChanged(
        &self,
        _path: &PCWSTR,
        _context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnSimpleVolumeChanged(
        &self,
        _volume: f32,
        _mute: BOOL,
        _context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnChannelVolumeChanged(
        &self,
        _channel_count: u32,
        _volumes: *const f32,
        _changed_channel: u32,
        _context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnGroupingParamChanged(
        &self,
        _grouping: *const GUID,
        _context: *const GUID,
    ) -> windows::core::Result<()> {
        Ok(())
    }

    fn OnStateChanged(&self, _state: AudioSessionState) -> windows::core::Result<()> {
        self.signal.raise_sessions();
        Ok(())
    }

    fn OnSessionDisconnected(
        &self,
        _reason: AudioSessionDisconnectReason,
    ) -> windows::core::Result<()> {
        self.signal.raise_devices();
        Ok(())
    }
}

struct WatchedManager {
    manager: IAudioSessionManager2,
    created: Option<IAudioSessionNotification>,
}

struct WatchedSession {
    instance: String,
    control: IAudioSessionControl,
    events: Option<IAudioSessionEvents>,
    root_pid: u32,
    active: bool,
    excluded: bool,
}

struct SeenSession {
    instance: String,
    control: IAudioSessionControl,
    pid: u32,
    active: bool,
}

struct SessionWatch {
    signal: Arc<WatchSignal>,
    enumerator: IMMDeviceEnumerator,
    device_watch: Option<IMMNotificationClient>,
    managers: Vec<WatchedManager>,
    sessions: Vec<WatchedSession>,
    unresolved: Vec<String>,
    processes: Vec<process_tree::ProcessEntry>,
    owner_pid: u32,
    mode: SessionMixerMode,
    mode_reason: Option<String>,
}

impl SessionWatch {
    fn new(owner_pid: u32) -> std::result::Result<Self, String> {
        let enumerator = create_device_enumerator().map_err(|err| err.reason.to_string())?;
        let signal = Arc::new(WatchSignal::new()?);
        let client: IMMNotificationClient = DeviceWatch {
            signal: signal.clone(),
        }
        .into();
        let mut watch = Self {
            signal,
            enumerator,
            device_watch: None,
            managers: Vec::new(),
            sessions: Vec::new(),
            unresolved: Vec::new(),
            processes: Vec::new(),
            owner_pid,
            mode: SessionMixerMode::Events,
            mode_reason: None,
        };
        match unsafe {
            watch
                .enumerator
                .RegisterEndpointNotificationCallback(&client)
        } {
            Ok(()) => watch.device_watch = Some(client),
            Err(err) => watch.fall_back_to_polling(format!(
                "RegisterEndpointNotificationCallback failed: hr=0x{:08x}",
                err.code().0 as u32
            )),
        }
        Ok(watch)
    }

    fn signal_event(&self) -> HANDLE {
        self.signal.event.raw()
    }

    fn fall_back_to_polling(&mut self, reason: String) {
        if self.mode == SessionMixerMode::Poll {
            return;
        }
        self.mode = SessionMixerMode::Poll;
        self.mode_reason = Some(reason);
    }

    fn rebuild_devices(&mut self, selector: &EndpointSelector) -> Result<()> {
        self.unwatch_sessions();
        self.unwatch_managers();
        let devices = resolve_render_endpoints(&self.enumerator, selector)?;
        for device in devices {
            let Ok(manager) =
                (unsafe { device.Activate::<IAudioSessionManager2>(CLSCTX_ALL, None) })
            else {
                continue;
            };
            let created = if self.mode == SessionMixerMode::Events {
                let created: IAudioSessionNotification = SessionCreatedWatch {
                    signal: self.signal.clone(),
                }
                .into();
                match unsafe { manager.RegisterSessionNotification(&created) } {
                    Ok(()) => Some(created),
                    Err(err) => {
                        self.fall_back_to_polling(format!(
                            "RegisterSessionNotification failed: hr=0x{:08x}",
                            err.code().0 as u32
                        ));
                        None
                    }
                }
            } else {
                None
            };
            self.managers.push(WatchedManager { manager, created });
        }
        self.rescan_sessions();
        Ok(())
    }

    fn seen_sessions(&self) -> Vec<SeenSession> {
        let mut seen = Vec::new();
        for watched in &self.managers {
            let Ok(sessions) = (unsafe { watched.manager.GetSessionEnumerator() }) else {
                continue;
            };
            let Ok(session_count) = (unsafe { sessions.GetCount() }) else {
                continue;
            };
            for session_index in 0..session_count {
                let Ok(control): std::result::Result<IAudioSessionControl, _> =
                    (unsafe { sessions.GetSession(session_index) })
                else {
                    continue;
                };
                let state = unsafe { control.GetState() }.unwrap_or(AudioSessionStateInactive);
                if state == AudioSessionStateExpired {
                    continue;
                }
                let Ok(control2) = control.cast::<IAudioSessionControl2>() else {
                    continue;
                };
                if unsafe { control2.IsSystemSoundsSession() }.0 <= 0 {
                    continue;
                }
                let Ok(pid) = (unsafe { control2.GetProcessId() }) else {
                    continue;
                };
                let Some(instance) = unsafe { control2.GetSessionInstanceIdentifier() }
                    .ok()
                    .and_then(take_co_task_string)
                else {
                    continue;
                };
                if pid == 0
                    || seen
                        .iter()
                        .any(|entry: &SeenSession| entry.instance == instance)
                {
                    continue;
                }
                seen.push(SeenSession {
                    instance,
                    control,
                    pid,
                    active: state == AudioSessionStateActive,
                });
            }
        }
        seen
    }

    fn rescan_sessions(&mut self) {
        let seen = self.seen_sessions();
        self.unresolved
            .retain(|instance| seen.iter().any(|entry| &entry.instance == instance));
        let mut previous = std::mem::take(&mut self.sessions);
        let mut fresh = Vec::new();
        for entry in seen {
            if self.unresolved.contains(&entry.instance) {
                continue;
            }
            match previous
                .iter()
                .position(|watched| watched.instance == entry.instance)
            {
                Some(index) => {
                    let mut watched = previous.swap_remove(index);
                    watched.active = entry.active;
                    self.sessions.push(watched);
                }
                None => fresh.push(entry),
            }
        }
        for watched in previous {
            unwatch_session(watched);
        }
        if fresh.is_empty() {
            return;
        }
        let Some(processes) = snapshot_processes_with_exe() else {
            return;
        };
        self.processes = process_entries_from(&processes);
        for entry in fresh {
            let Some((root_pid, excluded)) =
                classify_render_session(&processes, &self.processes, entry.pid, self.owner_pid)
            else {
                self.unresolved.push(entry.instance);
                continue;
            };
            let events = self.watch_session_state(&entry.control);
            self.sessions.push(WatchedSession {
                instance: entry.instance,
                control: entry.control,
                events,
                root_pid,
                active: entry.active,
                excluded,
            });
        }
    }

    fn watch_session_state(
        &mut self,
        control: &IAudioSessionControl,
    ) -> Option<IAudioSessionEvents> {
        if self.mode != SessionMixerMode::Events {
            return None;
        }
        let events: IAudioSessionEvents = SessionStateWatch {
            signal: self.signal.clone(),
        }
        .into();
        match unsafe { control.RegisterAudioSessionNotification(&events) } {
            Ok(()) => Some(events),
            Err(err) => {
                self.fall_back_to_polling(format!(
                    "RegisterAudioSessionNotification failed: hr=0x{:08x}",
                    err.code().0 as u32
                ));
                None
            }
        }
    }

    fn candidates(&self) -> (Vec<session_mixer::SessionCandidate>, Vec<u32>) {
        let candidates = self
            .sessions
            .iter()
            .filter(|session| !session.excluded)
            .map(|session| session_mixer::SessionCandidate {
                root_pid: session.root_pid,
                active: session.active,
            })
            .collect();
        let mut excluded: Vec<u32> = self
            .sessions
            .iter()
            .filter(|session| session.excluded)
            .map(|session| session.root_pid)
            .collect();
        excluded.sort_unstable();
        excluded.dedup();
        (candidates, excluded)
    }

    fn unwatch_sessions(&mut self) {
        for watched in self.sessions.drain(..) {
            unwatch_session(watched);
        }
    }

    fn unwatch_managers(&mut self) {
        for watched in self.managers.drain(..) {
            if let Some(created) = watched.created.as_ref() {
                unsafe {
                    let _ = watched.manager.UnregisterSessionNotification(created);
                }
            }
        }
    }
}

impl Drop for SessionWatch {
    fn drop(&mut self) {
        self.unwatch_sessions();
        self.unwatch_managers();
        if let Some(client) = self.device_watch.take() {
            unsafe {
                let _ = self
                    .enumerator
                    .UnregisterEndpointNotificationCallback(&client);
            }
        }
    }
}

fn unwatch_session(watched: WatchedSession) {
    if let Some(events) = watched.events.as_ref() {
        unsafe {
            let _ = watched.control.UnregisterAudioSessionNotification(events);
        }
    }
}

fn report_session_mixer_mode(watch: &SessionWatch) {
    match watch.mode_reason.as_deref() {
        Some(reason) => eprintln!(
            "win-process-loopback: session mixer follows sessions by {} ({reason})",
            watch.mode.label()
        ),
        None => eprintln!(
            "win-process-loopback: session mixer follows sessions by {}",
            watch.mode.label()
        ),
    }
}

pub(super) fn session_watch_capture_thread(
    callbacks: &Callbacks,
    stop_event: HANDLE,
    stop_signal: &AtomicBool,
    endpoints: SessionMixerEndpoints<'_>,
    owner_pid: u32,
) -> std::result::Result<(), String> {
    let sample_rate = audio_contract::TARGET_SAMPLE_RATE;
    let channels = usize::from(audio_contract::TARGET_CHANNELS);
    let mut watch = SessionWatch::new(owner_pid)?;
    endpoints.dirty.store(false, Ordering::SeqCst);
    let mut selector = lock_endpoints(endpoints.selector).clone();
    watch
        .rebuild_devices(&selector)
        .map_err(|err| err.reason.to_string())?;
    report_session_mixer_mode(&watch);
    let mut reported_mode = watch.mode;
    let mut captures: Vec<SessionCapture> = Vec::new();
    let mut activity = SessionActivity::default();
    reconcile_session_mixer_captures(&mut captures, &mut activity, &watch, stop_event);
    callbacks.emit_started();
    let mut handles: Vec<HANDLE> = Vec::with_capacity(MAX_SESSION_MIXER_CAPTURES + 2);
    rebuild_session_watch_handles(&mut handles, &captures, stop_event, watch.signal_event());
    let mut packets: Vec<CapturedPacket> = Vec::new();
    let mut failed: Vec<usize> = Vec::new();
    let mut timeline = session_mixer::MixTimeline::default();
    let mut last_scan = Instant::now();
    while !stop_signal.load(Ordering::SeqCst) {
        let endpoints_changed = endpoints.dirty.swap(false, Ordering::SeqCst);
        if endpoints_changed {
            activity.clear();
            selector = lock_endpoints(endpoints.selector).clone();
        }
        let devices_changed =
            watch.signal.devices_dirty.swap(false, Ordering::SeqCst) || endpoints_changed;
        let sessions_changed = watch.signal.sessions_dirty.swap(false, Ordering::SeqCst)
            || last_scan.elapsed() >= watch.mode.rescan_interval();
        let deadline_passed = activity
            .next_deadline_us()
            .is_some_and(|deadline_us| current_performance_timestamp_us() >= deadline_us);
        if devices_changed || sessions_changed || deadline_passed {
            if devices_changed {
                watch
                    .rebuild_devices(&selector)
                    .map_err(|err| err.reason.to_string())?;
                last_scan = Instant::now();
            } else if sessions_changed {
                watch.rescan_sessions();
                last_scan = Instant::now();
            }
            if watch.mode != reported_mode {
                report_session_mixer_mode(&watch);
                reported_mode = watch.mode;
            }
            reconcile_session_mixer_captures(&mut captures, &mut activity, &watch, stop_event);
            rebuild_session_watch_handles(
                &mut handles,
                &captures,
                stop_event,
                watch.signal_event(),
            );
        }
        let wait =
            unsafe { WaitForMultipleObjects(&handles, false, SESSION_MIXER_WAIT_TIMEOUT_MS) };
        if wait.0 == u32::MAX {
            return Err("WaitForMultipleObjects failed in session mixer".to_string());
        }
        if wait.0 == 0 {
            break;
        }
        packets.clear();
        failed.clear();
        for (index, capture) in captures.iter().enumerate() {
            if let Err(message) =
                drain_packets_into(&capture.capture, capture.sample_format, &mut packets)
            {
                eprintln!(
                    "win-process-loopback: session mixer drops the capture of pid {}: {message}",
                    capture.pid
                );
                failed.push(index);
            }
        }
        if !failed.is_empty() {
            let now_us = current_performance_timestamp_us();
            for index in failed.iter().rev() {
                let capture = captures.remove(*index);
                capture.stop();
                activity.start_failed(capture.pid, now_us);
            }
            rebuild_session_watch_handles(
                &mut handles,
                &captures,
                stop_event,
                watch.signal_event(),
            );
        }
        for packet in packets.drain(..) {
            timeline.push(packet, sample_rate, channels);
        }
        if let Some(mixed) = timeline.drain_ready(
            current_performance_timestamp_us(),
            SESSION_MIXER_HOLD_US,
            sample_rate,
            channels,
        ) {
            callbacks.emit_frame(FramePayload {
                samples: FrameSamples::Owned(mixed.samples),
                timestamp_us: mixed.timestamp_us,
            });
        }
    }
    for capture in &captures {
        capture.stop();
    }
    Ok(())
}

fn rebuild_session_watch_handles(
    handles: &mut Vec<HANDLE>,
    captures: &[SessionCapture],
    stop_event: HANDLE,
    watch_event: HANDLE,
) {
    assert!(captures.len() <= MAX_SESSION_MIXER_CAPTURES);
    handles.clear();
    handles.push(stop_event);
    handles.push(watch_event);
    for capture in captures {
        handles.push(capture.buffer_event.raw());
    }
    assert_eq!(handles.len(), captures.len() + 2);
}

fn reconcile_session_mixer_captures(
    captures: &mut Vec<SessionCapture>,
    activity: &mut SessionActivity,
    watch: &SessionWatch,
    stop_event: HANDLE,
) {
    let (candidates, excluded) = watch.candidates();
    let now_us = current_performance_timestamp_us();
    let selected = activity.select(&candidates, now_us);
    let desired: Vec<u32> =
        process_tree::deduplicate_capture_roots(&watch.processes, &selected, &excluded)
            .into_iter()
            .take(MAX_SESSION_MIXER_CAPTURES)
            .collect();
    captures.retain(|capture| {
        let keep = desired.contains(&capture.pid);
        if !keep {
            capture.stop();
        }
        keep
    });
    for pid in desired {
        if captures.len() >= MAX_SESSION_MIXER_CAPTURES {
            break;
        }
        if captures.iter().any(|capture| capture.pid == pid) {
            continue;
        }
        match SessionCapture::start(pid, stop_event) {
            Ok(capture) => captures.push(capture),
            Err(_) => activity.start_failed(pid, now_us),
        }
    }
}

fn classify_render_session(
    processes: &[ResolveEntry],
    process_entries: &[process_tree::ProcessEntry],
    pid: u32,
    owner_pid: u32,
) -> Option<(u32, bool)> {
    if pid == 0 || !processes.iter().any(|entry| entry.pid == pid) {
        return None;
    }
    if process_tree::pid_overlaps_our_process_tree(process_entries, pid, owner_pid) {
        return Some((pid, true));
    }
    let root_pid = resolve_audio_root_pid_in(processes, pid, owner_pid);
    if root_pid == 0 {
        return None;
    }
    Some((
        root_pid,
        process_tree::pid_overlaps_our_process_tree(process_entries, root_pid, owner_pid),
    ))
}
