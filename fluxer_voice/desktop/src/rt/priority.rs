// SPDX-License-Identifier: AGPL-3.0-or-later

use core::cell::Cell;
use core::fmt;
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU8, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PriorityProfile {
    Audio,
    AudioCallback,
    Video,
}

#[derive(Debug, PartialEq, Eq)]
pub enum RtError {
    AlreadyAcquired,
    PlatformDenied(i32),
    Unsupported,
}

impl fmt::Display for RtError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RtError::AlreadyAcquired => {
                write!(f, "RealtimePriorityGuard already acquired on this thread")
            }
            RtError::PlatformDenied(platform_status) => {
                write!(f, "platform denied RT priority (status={platform_status})")
            }
            RtError::Unsupported => write!(f, "RT priority not supported on this platform/profile"),
        }
    }
}

impl std::error::Error for RtError {}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[cfg_attr(
    not(any(target_os = "linux", target_os = "macos", target_os = "windows")),
    expect(dead_code)
)]
enum RtOutcome {
    Acquired {
        path: PriorityPath,
    },
    PartialFallback {
        platform_status: Option<i32>,
        path: PriorityPath,
    },
}

struct PriorityAcquireReport {
    outcome: PriorityAcquireOutcome,
    platform_status: Option<i32>,
    path: PriorityPath,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[repr(u8)]
pub enum PriorityPath {
    #[default]
    None = 0,
    SchedFifo = 1,
    RtKit = 2,
    Portal = 3,
    RtKitNice = 4,
    PortalNice = 5,
    Nice = 6,
    BrokerPending = 7,
    QosClass = 8,
    TimeConstraint = 9,
    Mmcss = 10,
    ThreadPriority = 11,
}

impl PriorityPath {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::None => "none",
            Self::SchedFifo => "sched_fifo",
            Self::RtKit => "rtkit",
            Self::Portal => "portal",
            Self::RtKitNice => "rtkit_nice",
            Self::PortalNice => "portal_nice",
            Self::Nice => "nice",
            Self::BrokerPending => "broker_pending",
            Self::QosClass => "qos_class",
            Self::TimeConstraint => "time_constraint",
            Self::Mmcss => "mmcss",
            Self::ThreadPriority => "thread_priority",
        }
    }

    fn from_u8(value: u8) -> Self {
        match value {
            0 => Self::None,
            1 => Self::SchedFifo,
            2 => Self::RtKit,
            3 => Self::Portal,
            4 => Self::RtKitNice,
            5 => Self::PortalNice,
            6 => Self::Nice,
            7 => Self::BrokerPending,
            8 => Self::QosClass,
            9 => Self::TimeConstraint,
            10 => Self::Mmcss,
            11 => Self::ThreadPriority,
            _ => unreachable!("priority path value is written only by PriorityOutcomeProbe"),
        }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[repr(u8)]
pub enum PriorityAcquireOutcome {
    #[default]
    NotAttempted = 0,
    Acquired = 1,
    PartialFallback = 2,
    PlatformDenied = 3,
    Unsupported = 4,
    AlreadyAcquired = 5,
}

impl PriorityAcquireOutcome {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::NotAttempted => "not_attempted",
            Self::Acquired => "acquired",
            Self::PartialFallback => "partial_fallback",
            Self::PlatformDenied => "platform_denied",
            Self::Unsupported => "unsupported",
            Self::AlreadyAcquired => "already_acquired",
        }
    }

    fn report_from_result(
        result: &Result<RealtimePriorityGuard, RtError>,
    ) -> PriorityAcquireReport {
        match result {
            Ok(guard) => match guard.outcome {
                RtOutcome::Acquired { path } => PriorityAcquireReport {
                    outcome: Self::Acquired,
                    platform_status: None,
                    path,
                },
                RtOutcome::PartialFallback {
                    platform_status,
                    path,
                } => PriorityAcquireReport {
                    outcome: Self::PartialFallback,
                    platform_status,
                    path,
                },
            },
            Err(RtError::PlatformDenied(platform_status)) => PriorityAcquireReport {
                outcome: Self::PlatformDenied,
                platform_status: (*platform_status != 0).then_some(*platform_status),
                path: PriorityPath::None,
            },
            Err(RtError::Unsupported) => PriorityAcquireReport {
                outcome: Self::Unsupported,
                platform_status: None,
                path: PriorityPath::None,
            },
            Err(RtError::AlreadyAcquired) => PriorityAcquireReport {
                outcome: Self::AlreadyAcquired,
                platform_status: None,
                path: PriorityPath::None,
            },
        }
    }
}

#[derive(Clone, Default)]
pub struct PriorityOutcomeProbe {
    value: Arc<AtomicU8>,
    platform_status: Arc<AtomicI32>,
    path: Arc<AtomicU8>,
}

impl PriorityOutcomeProbe {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn snapshot(&self) -> PriorityAcquireOutcome {
        match self.value.load(Ordering::Acquire) {
            0 => PriorityAcquireOutcome::NotAttempted,
            1 => PriorityAcquireOutcome::Acquired,
            2 => PriorityAcquireOutcome::PartialFallback,
            3 => PriorityAcquireOutcome::PlatformDenied,
            4 => PriorityAcquireOutcome::Unsupported,
            5 => PriorityAcquireOutcome::AlreadyAcquired,
            _ => unreachable!("priority outcome value is written only by PriorityOutcomeProbe"),
        }
    }

    pub fn platform_status(&self) -> Option<i32> {
        let outcome = self.snapshot();
        let platform_status = self.platform_status.load(Ordering::Relaxed);
        match outcome {
            PriorityAcquireOutcome::PartialFallback | PriorityAcquireOutcome::PlatformDenied => {
                (platform_status != 0).then_some(platform_status)
            }
            PriorityAcquireOutcome::NotAttempted
            | PriorityAcquireOutcome::Acquired
            | PriorityAcquireOutcome::Unsupported
            | PriorityAcquireOutcome::AlreadyAcquired => {
                assert_eq!(platform_status, 0);
                None
            }
        }
    }

    pub fn path(&self) -> PriorityPath {
        let outcome = self.snapshot();
        let path = PriorityPath::from_u8(self.path.load(Ordering::Relaxed));
        if outcome == PriorityAcquireOutcome::Acquired {
            assert_ne!(path, PriorityPath::None);
        }
        path
    }

    fn publish(&self, report: PriorityAcquireReport) {
        if report.platform_status.is_some() {
            assert!(matches!(
                report.outcome,
                PriorityAcquireOutcome::PartialFallback | PriorityAcquireOutcome::PlatformDenied
            ));
        }
        match report.outcome {
            PriorityAcquireOutcome::Acquired => assert_ne!(report.path, PriorityPath::None),
            PriorityAcquireOutcome::NotAttempted
            | PriorityAcquireOutcome::Unsupported
            | PriorityAcquireOutcome::AlreadyAcquired => {
                assert_eq!(report.path, PriorityPath::None);
            }
            PriorityAcquireOutcome::PartialFallback | PriorityAcquireOutcome::PlatformDenied => {}
        }
        let platform_status = report.platform_status.unwrap_or(0);
        self.platform_status
            .store(platform_status, Ordering::Relaxed);
        self.path.store(report.path as u8, Ordering::Relaxed);
        self.value.store(report.outcome as u8, Ordering::Release);
    }
}

#[derive(Clone, Default)]
pub struct AudioCallbackPriorityStream {
    thread_id: Arc<AtomicU64>,
    ready: Arc<AtomicBool>,
    outcome: PriorityOutcomeProbe,
}

impl AudioCallbackPriorityStream {
    pub fn outcome_probe(&self) -> PriorityOutcomeProbe {
        self.outcome.clone()
    }

    #[cfg(target_os = "linux")]
    fn publish_thread_id(&self, thread_id: u64) {
        assert!(thread_id > 0);
        self.thread_id.store(thread_id, Ordering::Release);
    }

    fn make_serviceable(&self) {
        if self.thread_id.load(Ordering::Acquire) > 0 {
            self.ready.store(true, Ordering::Release);
        }
    }

    fn take_pending_thread_id(&self) -> Option<u64> {
        if !self.ready.swap(false, Ordering::AcqRel) {
            return None;
        }
        let thread_id = self.thread_id.swap(0, Ordering::AcqRel);
        assert!(thread_id > 0);
        Some(thread_id)
    }
}

#[derive(Clone, Default)]
pub struct AudioCallbackPriorityRequest {
    current: Arc<Mutex<AudioCallbackPriorityStream>>,
}

impl AudioCallbackPriorityRequest {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn begin_stream(&self) -> AudioCallbackPriorityStream {
        let stream = AudioCallbackPriorityStream::default();
        *self.lock_current() = stream.clone();
        stream
    }

    pub fn service_pending(&self) {
        let stream = self.lock_current().clone();
        let Some(thread_id) = stream.take_pending_thread_id() else {
            return;
        };
        platform::elevate_audio_callback_thread(thread_id, &stream.outcome);
    }

    fn lock_current(&self) -> MutexGuard<'_, AudioCallbackPriorityStream> {
        self.current
            .lock()
            .expect("audio callback priority state mutex poisoned")
    }
}

thread_local! {
    static GUARD_ACTIVE: Cell<bool> = const { Cell::new(false) };
}

pub struct RealtimePriorityGuard {
    inner: PlatformGuard,
    outcome: RtOutcome,
}

impl RealtimePriorityGuard {
    pub fn acquire(profile: PriorityProfile) -> Result<Self, RtError> {
        Self::acquire_inner(profile, None)
    }

    fn acquire_inner(
        profile: PriorityProfile,
        callback_stream: Option<&AudioCallbackPriorityStream>,
    ) -> Result<Self, RtError> {
        assert_eq!(
            profile == PriorityProfile::AudioCallback,
            callback_stream.is_some()
        );
        let already = GUARD_ACTIVE.with(|c| c.replace(true));
        if already {
            GUARD_ACTIVE.with(|c| c.set(true));
            return Err(RtError::AlreadyAcquired);
        }
        let acquired = PlatformGuard::acquire(profile, callback_stream);
        match acquired {
            Ok((inner, outcome)) => Ok(Self { inner, outcome }),
            Err(e) => {
                GUARD_ACTIVE.with(|c| c.set(false));
                Err(e)
            }
        }
    }
}

impl Drop for RealtimePriorityGuard {
    fn drop(&mut self) {
        if let Err(platform_status) = self.inner.restore() {
            eprintln!(
                "fluxer-rt-thread: failed to restore thread scheduling (status={platform_status})"
            );
        }
        GUARD_ACTIVE.with(|c| c.set(false));
    }
}

pub struct LazyRealtimePriorityGuard {
    profile: PriorityProfile,
    attempted: bool,
    guard: Option<RealtimePriorityGuard>,
    outcome: PriorityOutcomeProbe,
    callback_stream: Option<AudioCallbackPriorityStream>,
}

impl LazyRealtimePriorityGuard {
    pub fn with_probe(profile: PriorityProfile, outcome: PriorityOutcomeProbe) -> Self {
        assert_eq!(outcome.snapshot(), PriorityAcquireOutcome::NotAttempted);
        Self {
            profile,
            attempted: false,
            guard: None,
            outcome,
            callback_stream: None,
        }
    }

    pub fn for_audio_callback(stream: AudioCallbackPriorityStream) -> Self {
        Self {
            profile: PriorityProfile::AudioCallback,
            attempted: false,
            guard: None,
            outcome: stream.outcome_probe(),
            callback_stream: Some(stream),
        }
    }

    #[inline]
    pub fn ensure_acquired(&mut self) {
        if self.attempted {
            return;
        }
        self.attempted = true;
        let result =
            RealtimePriorityGuard::acquire_inner(self.profile, self.callback_stream.as_ref());
        self.outcome
            .publish(PriorityAcquireOutcome::report_from_result(&result));
        if let Some(stream) = self.callback_stream.as_ref() {
            stream.make_serviceable();
        }
        self.guard = result.ok();
    }
}

pub fn prepare_realtime_scheduling() {
    platform::prepare();
}

#[cfg(target_os = "macos")]
mod platform {
    use core::mem::{align_of, size_of};

    use super::{
        AudioCallbackPriorityStream, PriorityOutcomeProbe, PriorityPath, PriorityProfile, RtError,
        RtOutcome,
    };
    use libc::qos_class_t::{
        QOS_CLASS_DEFAULT, QOS_CLASS_UNSPECIFIED, QOS_CLASS_USER_INITIATED,
        QOS_CLASS_USER_INTERACTIVE,
    };

    const AUDIO_MIX_TICK_NS: u64 = 21_333_333;
    const TIME_CONSTRAINT_COMPUTATION_NUM: u64 = 25;
    const TIME_CONSTRAINT_COMPUTATION_DEN: u64 = 100;
    const TIME_CONSTRAINT_DEADLINE_NUM: u64 = 85;
    const TIME_CONSTRAINT_DEADLINE_DEN: u64 = 100;

    #[repr(C)]
    struct MachTimebaseInfo {
        numer: u32,
        denom: u32,
    }

    const _: () = assert!(size_of::<MachTimebaseInfo>() == 8);
    const _: () = assert!(align_of::<MachTimebaseInfo>() == 4);

    pub struct PlatformGuard {
        prior_qos: libc::qos_class_t,
        prior_relative: i32,
        time_constraint_applied: bool,
    }

    pub fn prepare() {}

    impl PlatformGuard {
        pub fn acquire(
            profile: PriorityProfile,
            callback_stream: Option<&AudioCallbackPriorityStream>,
        ) -> Result<(Self, RtOutcome), RtError> {
            assert_eq!(
                profile == PriorityProfile::AudioCallback,
                callback_stream.is_some()
            );
            if profile == PriorityProfile::AudioCallback {
                return Err(RtError::Unsupported);
            }
            let mut prior_qos: libc::qos_class_t = QOS_CLASS_DEFAULT;
            let mut prior_relative: i32 = 0;
            let read_rc = unsafe {
                libc::pthread_get_qos_class_np(
                    libc::pthread_self(),
                    &mut prior_qos,
                    &mut prior_relative,
                )
            };
            if read_rc != 0 {
                return Err(RtError::PlatformDenied(read_rc));
            }
            let target = map_profile(profile);
            let set_rc = unsafe { libc::pthread_set_qos_class_self_np(target, 0) };
            if set_rc != 0 {
                return Err(RtError::PlatformDenied(set_rc));
            }
            let (time_constraint_applied, outcome) = match profile {
                PriorityProfile::Audio => match apply_audio_time_constraint() {
                    Ok(()) => (
                        true,
                        RtOutcome::Acquired {
                            path: PriorityPath::TimeConstraint,
                        },
                    ),
                    Err(platform_status) => (
                        false,
                        RtOutcome::PartialFallback {
                            platform_status: Some(platform_status),
                            path: PriorityPath::QosClass,
                        },
                    ),
                },
                PriorityProfile::AudioCallback => {
                    unreachable!("audio callbacks retain CoreAudio scheduling")
                }
                PriorityProfile::Video => (
                    false,
                    RtOutcome::Acquired {
                        path: PriorityPath::QosClass,
                    },
                ),
            };
            Ok((
                Self {
                    prior_qos,
                    prior_relative,
                    time_constraint_applied,
                },
                outcome,
            ))
        }

        pub fn restore(&mut self) -> Result<(), i32> {
            let mut failure: Option<i32> = None;
            if self.time_constraint_applied {
                let clear_status = clear_time_constraint();
                if clear_status != libc::KERN_SUCCESS {
                    failure = Some(clear_status);
                }
            }
            if !matches!(self.prior_qos, QOS_CLASS_UNSPECIFIED) {
                let qos_status = unsafe {
                    libc::pthread_set_qos_class_self_np(self.prior_qos, self.prior_relative)
                };
                let permanently_opted_out =
                    self.time_constraint_applied && qos_status == libc::EPERM;
                if qos_status != 0 && !permanently_opted_out && failure.is_none() {
                    failure = Some(qos_status);
                }
            }
            match failure {
                Some(platform_status) => Err(platform_status),
                None => Ok(()),
            }
        }
    }

    pub fn elevate_audio_callback_thread(_thread_id: u64, _outcome: &PriorityOutcomeProbe) {
        unreachable!("macOS audio callbacks never publish RTKit requests")
    }

    fn map_profile(profile: PriorityProfile) -> libc::qos_class_t {
        match profile {
            PriorityProfile::Audio => QOS_CLASS_USER_INTERACTIVE,
            PriorityProfile::AudioCallback => {
                unreachable!("audio callbacks retain CoreAudio scheduling")
            }
            PriorityProfile::Video => QOS_CLASS_USER_INITIATED,
        }
    }

    fn ns_to_abstime(ns: u64, timebase: &MachTimebaseInfo) -> Result<u32, i32> {
        assert!(ns > 0);
        assert!(timebase.numer > 0);
        assert!(timebase.denom > 0);
        let abstime = u128::from(ns) * u128::from(timebase.denom) / u128::from(timebase.numer);
        if abstime == 0 {
            return Err(libc::EINVAL);
        }
        u32::try_from(abstime).map_err(|_| libc::EOVERFLOW)
    }

    fn apply_audio_time_constraint() -> Result<(), i32> {
        let mut timebase = MachTimebaseInfo { numer: 0, denom: 0 };
        let timebase_status = unsafe { mach_timebase_info(&mut timebase) };
        if timebase_status != libc::KERN_SUCCESS {
            return Err(timebase_status);
        }
        if timebase.numer == 0 {
            return Err(libc::EINVAL);
        }
        if timebase.denom == 0 {
            return Err(libc::EINVAL);
        }
        let period = ns_to_abstime(AUDIO_MIX_TICK_NS, &timebase)?;
        let computation = ns_to_abstime(
            AUDIO_MIX_TICK_NS * TIME_CONSTRAINT_COMPUTATION_NUM / TIME_CONSTRAINT_COMPUTATION_DEN,
            &timebase,
        )?;
        let constraint = ns_to_abstime(
            AUDIO_MIX_TICK_NS * TIME_CONSTRAINT_DEADLINE_NUM / TIME_CONSTRAINT_DEADLINE_DEN,
            &timebase,
        )?;
        if computation > constraint {
            return Err(libc::EINVAL);
        }
        if constraint > period {
            return Err(libc::EINVAL);
        }
        let mut policy = libc::thread_time_constraint_policy {
            period,
            computation,
            constraint,
            preemptible: 1,
        };
        let rc = unsafe {
            libc::thread_policy_set(
                libc::pthread_mach_thread_np(libc::pthread_self()),
                libc::THREAD_TIME_CONSTRAINT_POLICY as libc::thread_policy_flavor_t,
                (&mut policy as *mut libc::thread_time_constraint_policy).cast::<libc::integer_t>(),
                libc::THREAD_TIME_CONSTRAINT_POLICY_COUNT,
            )
        };
        if rc != libc::KERN_SUCCESS {
            return Err(rc);
        }
        Ok(())
    }

    fn clear_time_constraint() -> i32 {
        let mut policy = libc::thread_standard_policy { no_data: 0 };
        unsafe {
            libc::thread_policy_set(
                libc::pthread_mach_thread_np(libc::pthread_self()),
                libc::THREAD_STANDARD_POLICY as libc::thread_policy_flavor_t,
                (&mut policy as *mut libc::thread_standard_policy).cast::<libc::integer_t>(),
                libc::THREAD_STANDARD_POLICY_COUNT as libc::mach_msg_type_number_t,
            )
        }
    }

    #[link(name = "System")]
    unsafe extern "C" {
        fn mach_timebase_info(info: *mut MachTimebaseInfo) -> libc::kern_return_t;
    }
}

#[cfg(target_os = "linux")]
mod platform {
    use std::path::Path;
    use std::sync::OnceLock;
    use std::time::Duration;

    use super::super::broker::{
        BrokerBus, BrokerLimits, BrokerRequest, RealtimeBroker, high_priority_request,
        realtime_request, select_broker,
    };
    use super::{
        AudioCallbackPriorityStream, PriorityAcquireOutcome, PriorityAcquireReport,
        PriorityOutcomeProbe, PriorityPath, PriorityProfile, RtError, RtOutcome,
    };
    use zbus::{Proxy, connection};

    const AUDIO_SCHED_FIFO_PRIORITY: i32 = 88;
    const AUDIO_FALLBACK_NICE: i32 = -19;
    const BROKER_METHOD_TIMEOUT: Duration = Duration::from_millis(500);
    const VIDEO_NICE: i32 = -10;
    const FLATPAK_INFO_PATH: &str = "/.flatpak-info";

    struct BrokerClient {
        broker: RealtimeBroker,
        proxy: Proxy<'static>,
        limits: BrokerLimits,
    }

    static BROKER_CLIENT: OnceLock<Option<BrokerClient>> = OnceLock::new();
    static BROKER_RTTIME_LIMIT_CONFIGURED: OnceLock<bool> = OnceLock::new();

    enum RestoreState {
        Scheduling {
            prior_policy: i32,
            prior_param: libc::sched_param,
        },
        Callback {
            prior_policy: i32,
            prior_param: libc::sched_param,
            prior_nice: i32,
        },
        Nice {
            prior_nice: i32,
        },
    }

    pub struct PlatformGuard {
        restore: RestoreState,
    }

    pub fn prepare() {
        let _ = broker_client();
    }

    impl PlatformGuard {
        pub fn acquire(
            profile: PriorityProfile,
            callback_stream: Option<&AudioCallbackPriorityStream>,
        ) -> Result<(Self, RtOutcome), RtError> {
            match profile {
                PriorityProfile::Audio => {
                    assert!(callback_stream.is_none());
                    acquire_audio(None)
                }
                PriorityProfile::AudioCallback => acquire_audio(Some(
                    callback_stream.expect("audio callback priority stream is required"),
                )),
                PriorityProfile::Video => acquire_video(),
            }
        }

        pub fn restore(&mut self) -> Result<(), i32> {
            match &self.restore {
                RestoreState::Scheduling {
                    prior_policy,
                    prior_param,
                } => restore_scheduling(*prior_policy, prior_param),
                RestoreState::Callback {
                    prior_policy,
                    prior_param,
                    prior_nice,
                } => {
                    let scheduling = restore_scheduling(*prior_policy, prior_param);
                    let nice = restore_nice(*prior_nice);
                    scheduling.and(nice)
                }
                RestoreState::Nice { prior_nice } => restore_nice(*prior_nice),
            }
        }
    }

    fn restore_scheduling(prior_policy: i32, prior_param: &libc::sched_param) -> Result<(), i32> {
        let set_rc =
            unsafe { libc::pthread_setschedparam(libc::pthread_self(), prior_policy, prior_param) };
        if set_rc != 0 {
            return Err(set_rc);
        }
        Ok(())
    }

    fn restore_nice(prior_nice: i32) -> Result<(), i32> {
        let set_rc = unsafe { libc::setpriority(libc::PRIO_PROCESS, 0, prior_nice) };
        if set_rc != 0 {
            return Err(last_errno());
        }
        Ok(())
    }

    fn acquire_audio(
        callback_stream: Option<&AudioCallbackPriorityStream>,
    ) -> Result<(PlatformGuard, RtOutcome), RtError> {
        let (prior_policy, prior_param) = read_scheduling()?;
        let sched_priority = audio_sched_priority()?;
        let mut param: libc::sched_param = unsafe { core::mem::zeroed() };
        param.sched_priority = sched_priority;
        let set_rc =
            unsafe { libc::pthread_setschedparam(libc::pthread_self(), libc::SCHED_FIFO, &param) };
        if set_rc == 0 {
            return Ok((
                PlatformGuard {
                    restore: RestoreState::Scheduling {
                        prior_policy,
                        prior_param,
                    },
                },
                RtOutcome::Acquired {
                    path: PriorityPath::SchedFifo,
                },
            ));
        }
        if set_rc != libc::EPERM {
            return Err(RtError::PlatformDenied(set_rc));
        }
        if let Some(stream) = callback_stream {
            let prior_nice = read_nice()?;
            let thread_id =
                current_thread_id().ok_or_else(|| RtError::PlatformDenied(last_errno()))?;
            stream.publish_thread_id(thread_id);
            return Ok((
                PlatformGuard {
                    restore: RestoreState::Callback {
                        prior_policy,
                        prior_param,
                        prior_nice,
                    },
                },
                RtOutcome::PartialFallback {
                    platform_status: Some(set_rc),
                    path: PriorityPath::BrokerPending,
                },
            ));
        }
        if let Some(path) = make_current_thread_realtime() {
            return Ok((
                PlatformGuard {
                    restore: RestoreState::Scheduling {
                        prior_policy,
                        prior_param,
                    },
                },
                RtOutcome::Acquired { path },
            ));
        }
        acquire_nice(AUDIO_FALLBACK_NICE, Some(set_rc))
    }

    fn make_current_thread_realtime() -> Option<PriorityPath> {
        let client = broker_client()?;
        let request = realtime_request(
            current_process_id()?,
            current_thread_id()?,
            audio_broker_priority(),
            &client.limits,
        )?;
        call_broker(client, request).then_some(client.broker.realtime_path())
    }

    fn audio_broker_priority() -> u32 {
        u32::try_from(AUDIO_SCHED_FIFO_PRIORITY).expect("audio realtime priority fits u32")
    }

    fn call_broker(client: &BrokerClient, request: BrokerRequest) -> bool {
        let result: zbus::Result<()> = match request {
            BrokerRequest::Realtime {
                process,
                thread,
                priority,
            } => {
                if !configure_broker_rttime_limit(&client.limits) {
                    return false;
                }
                zbus::block_on(
                    client
                        .proxy
                        .call(request.method(), &(process, thread, priority)),
                )
            }
            BrokerRequest::HighPriority {
                process,
                thread,
                nice,
            } => zbus::block_on(
                client
                    .proxy
                    .call(request.method(), &(process, thread, nice)),
            ),
        };
        result.is_ok()
    }

    fn configure_broker_rttime_limit(limits: &BrokerLimits) -> bool {
        *BROKER_RTTIME_LIMIT_CONFIGURED.get_or_init(|| {
            let mut prior: libc::rlimit = unsafe { core::mem::zeroed() };
            if unsafe { libc::getrlimit(libc::RLIMIT_RTTIME, &mut prior) } != 0 {
                return false;
            }
            let limit: libc::rlim_t = limits.rttime_limit(prior.rlim_max);
            if prior.rlim_cur == limit && prior.rlim_max == limit {
                return true;
            }
            let desired = libc::rlimit {
                rlim_cur: limit,
                rlim_max: limit,
            };
            unsafe { libc::setrlimit(libc::RLIMIT_RTTIME, &desired) == 0 }
        })
    }

    pub fn elevate_audio_callback_thread(thread_id: u64, outcome: &PriorityOutcomeProbe) {
        assert!(thread_id > 0);
        outcome.publish(elevate_thread(thread_id));
    }

    fn elevate_thread(thread_id: u64) -> PriorityAcquireReport {
        let Some(client) = broker_client() else {
            return PriorityAcquireReport {
                outcome: PriorityAcquireOutcome::Unsupported,
                platform_status: None,
                path: PriorityPath::None,
            };
        };
        let Some(process_id) = current_process_id() else {
            return PriorityAcquireReport {
                outcome: PriorityAcquireOutcome::PlatformDenied,
                platform_status: Some(last_errno()),
                path: PriorityPath::None,
            };
        };
        let realtime = realtime_request(
            process_id,
            thread_id,
            audio_broker_priority(),
            &client.limits,
        );
        if realtime.is_some_and(|request| call_broker(client, request)) {
            return PriorityAcquireReport {
                outcome: PriorityAcquireOutcome::Acquired,
                platform_status: None,
                path: client.broker.realtime_path(),
            };
        }
        let high_priority = read_thread_nice(thread_id).ok().and_then(|current_nice| {
            high_priority_request(
                process_id,
                thread_id,
                AUDIO_FALLBACK_NICE,
                current_nice,
                &client.limits,
            )
        });
        if high_priority.is_some_and(|request| call_broker(client, request)) {
            return PriorityAcquireReport {
                outcome: PriorityAcquireOutcome::PartialFallback,
                platform_status: None,
                path: client.broker.nice_path(),
            };
        }
        PriorityAcquireReport {
            outcome: PriorityAcquireOutcome::PlatformDenied,
            platform_status: None,
            path: client.broker.realtime_path(),
        }
    }

    fn broker_client() -> Option<&'static BrokerClient> {
        BROKER_CLIENT.get_or_init(build_broker_client).as_ref()
    }

    fn build_broker_client() -> Option<BrokerClient> {
        let in_flatpak = Path::new(FLATPAK_INFO_PATH).exists();
        let (broker, (proxy, limits)) = select_broker(in_flatpak, connect_broker)?;
        Some(BrokerClient {
            broker,
            proxy,
            limits,
        })
    }

    fn connect_broker(broker: RealtimeBroker) -> Option<(Proxy<'static>, BrokerLimits)> {
        let endpoint = broker.endpoint();
        let builder = match endpoint.bus {
            BrokerBus::System => connection::Builder::system(),
            BrokerBus::Session => connection::Builder::session(),
        };
        zbus::block_on(async {
            let connection = builder
                .method_timeout(BROKER_METHOD_TIMEOUT)
                .build()
                .await
                .ok()?;
            let proxy = Proxy::new_owned(
                connection,
                endpoint.destination,
                endpoint.path,
                endpoint.interface,
            )
            .await
            .ok()?;
            let limits = BrokerLimits::from_properties(
                proxy.get_property("MaxRealtimePriority").await.ok(),
                proxy.get_property("RTTimeUSecMax").await.ok(),
                proxy.get_property("MinNiceLevel").await.ok(),
            )?;
            Some((proxy, limits))
        })
    }

    fn acquire_video() -> Result<(PlatformGuard, RtOutcome), RtError> {
        acquire_nice(VIDEO_NICE, None)
    }

    fn read_scheduling() -> Result<(i32, libc::sched_param), RtError> {
        let mut prior_policy: i32 = 0;
        let mut prior_param: libc::sched_param = unsafe { core::mem::zeroed() };
        let read_rc = unsafe {
            libc::pthread_getschedparam(libc::pthread_self(), &mut prior_policy, &mut prior_param)
        };
        if read_rc != 0 {
            return Err(RtError::PlatformDenied(read_rc));
        }
        Ok((prior_policy, prior_param))
    }

    fn audio_sched_priority() -> Result<i32, RtError> {
        let min = unsafe { libc::sched_get_priority_min(libc::SCHED_FIFO) };
        if min < 0 {
            return Err(RtError::PlatformDenied(last_errno()));
        }
        let max = unsafe { libc::sched_get_priority_max(libc::SCHED_FIFO) };
        if max < 0 {
            return Err(RtError::PlatformDenied(last_errno()));
        }
        if min > max {
            return Err(RtError::PlatformDenied(libc::EINVAL));
        }
        Ok(AUDIO_SCHED_FIFO_PRIORITY.clamp(min, max))
    }

    fn acquire_nice(
        target_nice: i32,
        partial_status: Option<i32>,
    ) -> Result<(PlatformGuard, RtOutcome), RtError> {
        let prior_nice = read_nice()?;
        let applied_nice = prior_nice.min(target_nice);
        let outcome = |path| match partial_status {
            Some(platform_status) => RtOutcome::PartialFallback {
                platform_status: Some(platform_status),
                path,
            },
            None => RtOutcome::Acquired { path },
        };
        let guard = PlatformGuard {
            restore: RestoreState::Nice { prior_nice },
        };
        let set_rc = unsafe { libc::setpriority(libc::PRIO_PROCESS, 0, applied_nice) };
        if set_rc == 0 {
            return Ok((guard, outcome(PriorityPath::Nice)));
        }
        let errno = last_errno();
        if errno != libc::EACCES && errno != libc::EPERM {
            return Err(RtError::PlatformDenied(errno));
        }
        match raise_current_thread_via_broker(target_nice, prior_nice) {
            Some(path) => Ok((guard, outcome(path))),
            None => Err(RtError::PlatformDenied(errno)),
        }
    }

    fn raise_current_thread_via_broker(target_nice: i32, prior_nice: i32) -> Option<PriorityPath> {
        let client = broker_client()?;
        let request = high_priority_request(
            current_process_id()?,
            current_thread_id()?,
            target_nice,
            prior_nice,
            &client.limits,
        )?;
        call_broker(client, request).then_some(client.broker.nice_path())
    }

    fn current_process_id() -> Option<u64> {
        u64::try_from(unsafe { libc::getpid() })
            .ok()
            .filter(|pid| *pid > 0)
    }

    fn current_thread_id() -> Option<u64> {
        u64::try_from(unsafe { libc::syscall(libc::SYS_gettid) })
            .ok()
            .filter(|tid| *tid > 0)
    }

    fn read_nice() -> Result<i32, RtError> {
        read_thread_nice(0)
    }

    fn read_thread_nice(thread_id: u64) -> Result<i32, RtError> {
        let who =
            libc::id_t::try_from(thread_id).map_err(|_| RtError::PlatformDenied(libc::EINVAL))?;
        unsafe {
            *libc::__errno_location() = 0;
            let current = libc::getpriority(libc::PRIO_PROCESS, who);
            let errno = *libc::__errno_location();
            if current == -1 && errno != 0 {
                return Err(RtError::PlatformDenied(errno));
            }
            Ok(current)
        }
    }

    fn last_errno() -> i32 {
        std::io::Error::last_os_error()
            .raw_os_error()
            .unwrap_or(libc::EINVAL)
    }
}

#[cfg(target_os = "windows")]
mod platform {
    use super::{
        AudioCallbackPriorityStream, PriorityOutcomeProbe, PriorityPath, PriorityProfile, RtError,
        RtOutcome,
    };
    use std::thread::ThreadId;

    use windows::Win32::Foundation::HANDLE;
    use windows::Win32::System::Threading::{
        AVRT_PRIORITY_CRITICAL, AVRT_PRIORITY_HIGH, AvRevertMmThreadCharacteristics,
        AvSetMmThreadCharacteristicsW, AvSetMmThreadPriority, GetCurrentThread, GetThreadPriority,
        SetThreadPriority, THREAD_PRIORITY, THREAD_PRIORITY_TIME_CRITICAL,
    };
    use windows::core::PCWSTR;

    #[derive(Clone, Copy)]
    struct ThreadLocalHandle(usize);

    impl ThreadLocalHandle {
        fn new(handle: HANDLE) -> Self {
            Self(handle.0 as usize)
        }

        fn get(self) -> HANDLE {
            HANDLE(self.0 as *mut core::ffi::c_void)
        }
    }

    enum RestoreState {
        Mmcss(ThreadLocalHandle),
        Thread {
            handle: ThreadLocalHandle,
            prior_priority: i32,
        },
    }

    pub struct PlatformGuard {
        restore: RestoreState,
        owner: ThreadId,
    }

    impl PlatformGuard {
        fn new(restore: RestoreState) -> Self {
            Self {
                restore,
                owner: std::thread::current().id(),
            }
        }
    }

    pub fn prepare() {}

    impl PlatformGuard {
        pub fn acquire(
            profile: PriorityProfile,
            callback_stream: Option<&AudioCallbackPriorityStream>,
        ) -> Result<(Self, RtOutcome), RtError> {
            assert_eq!(
                profile == PriorityProfile::AudioCallback,
                callback_stream.is_some()
            );
            match profile {
                PriorityProfile::Audio | PriorityProfile::AudioCallback => acquire_audio(),
                PriorityProfile::Video => acquire_video(),
            }
        }

        pub fn restore(&mut self) -> Result<(), i32> {
            assert_eq!(
                std::thread::current().id(),
                self.owner,
                "Windows thread scheduling is restored on the thread that changed it"
            );
            match &self.restore {
                RestoreState::Mmcss(handle) => {
                    let handle = handle.get();
                    if handle.is_invalid() {
                        return Ok(());
                    }
                    unsafe { AvRevertMmThreadCharacteristics(handle) }
                        .map_err(|error| error.code().0)
                }
                RestoreState::Thread {
                    handle,
                    prior_priority,
                } => {
                    let handle = handle.get();
                    if handle.is_invalid() {
                        return Ok(());
                    }
                    unsafe { SetThreadPriority(handle, THREAD_PRIORITY(*prior_priority)) }
                        .map_err(|error| error.code().0)
                }
            }
        }
    }

    pub fn elevate_audio_callback_thread(_thread_id: u64, _outcome: &PriorityOutcomeProbe) {
        unreachable!("Windows audio callbacks never publish RTKit requests")
    }

    fn acquire_audio() -> Result<(PlatformGuard, RtOutcome), RtError> {
        match acquire_mmcss(&PRO_AUDIO_W) {
            Ok(handle) => {
                let critical_result =
                    unsafe { AvSetMmThreadPriority(handle, AVRT_PRIORITY_CRITICAL) };
                let restore = RestoreState::Mmcss(ThreadLocalHandle::new(handle));
                if let Err(error) = critical_result {
                    return Ok((
                        PlatformGuard::new(restore),
                        RtOutcome::PartialFallback {
                            platform_status: Some(error.code().0),
                            path: PriorityPath::Mmcss,
                        },
                    ));
                }
                Ok((
                    PlatformGuard::new(restore),
                    RtOutcome::Acquired {
                        path: PriorityPath::Mmcss,
                    },
                ))
            }
            Err(RtError::PlatformDenied(platform_status)) => {
                let platform_status = (platform_status != 0).then_some(platform_status);
                acquire_audio_fallback(platform_status)
            }
            Err(error) => Err(error),
        }
    }

    fn acquire_video() -> Result<(PlatformGuard, RtOutcome), RtError> {
        let handle = acquire_mmcss(&CAPTURE_W)?;
        let high_result = unsafe { AvSetMmThreadPriority(handle, AVRT_PRIORITY_HIGH) };
        let guard = PlatformGuard::new(RestoreState::Mmcss(ThreadLocalHandle::new(handle)));
        match high_result {
            Ok(()) => Ok((
                guard,
                RtOutcome::Acquired {
                    path: PriorityPath::Mmcss,
                },
            )),
            Err(error) => Ok((
                guard,
                RtOutcome::PartialFallback {
                    platform_status: Some(error.code().0),
                    path: PriorityPath::Mmcss,
                },
            )),
        }
    }

    fn acquire_audio_fallback(
        platform_status: Option<i32>,
    ) -> Result<(PlatformGuard, RtOutcome), RtError> {
        let handle = unsafe { GetCurrentThread() };
        if handle.is_invalid() {
            return Err(RtError::PlatformDenied(0));
        }
        let prior_priority = unsafe { GetThreadPriority(handle) };
        if prior_priority == i32::MAX {
            return Err(RtError::PlatformDenied(
                windows::core::Error::from_thread().code().0,
            ));
        }
        unsafe { SetThreadPriority(handle, THREAD_PRIORITY_TIME_CRITICAL) }
            .map_err(|error| RtError::PlatformDenied(error.code().0))?;
        Ok((
            PlatformGuard::new(RestoreState::Thread {
                handle: ThreadLocalHandle::new(handle),
                prior_priority,
            }),
            RtOutcome::PartialFallback {
                platform_status,
                path: PriorityPath::ThreadPriority,
            },
        ))
    }

    fn acquire_mmcss(task_name: &[u16]) -> Result<HANDLE, RtError> {
        let mut task_index: u32 = 0;
        let handle =
            unsafe { AvSetMmThreadCharacteristicsW(PCWSTR(task_name.as_ptr()), &mut task_index) }
                .map_err(|error| RtError::PlatformDenied(error.code().0))?;
        if handle.is_invalid() {
            return Err(RtError::PlatformDenied(0));
        }
        Ok(handle)
    }

    const PRO_AUDIO_W: [u16; 10] = [
        b'P' as u16,
        b'r' as u16,
        b'o' as u16,
        b' ' as u16,
        b'A' as u16,
        b'u' as u16,
        b'd' as u16,
        b'i' as u16,
        b'o' as u16,
        0,
    ];
    const CAPTURE_W: [u16; 8] = [
        b'C' as u16,
        b'a' as u16,
        b'p' as u16,
        b't' as u16,
        b'u' as u16,
        b'r' as u16,
        b'e' as u16,
        0,
    ];
}

#[cfg(not(any(target_os = "linux", target_os = "macos", target_os = "windows")))]
mod platform {
    use super::{
        AudioCallbackPriorityStream, PriorityOutcomeProbe, PriorityProfile, RtError, RtOutcome,
    };

    pub struct PlatformGuard {}

    pub fn prepare() {}

    impl PlatformGuard {
        pub fn acquire(
            profile: PriorityProfile,
            callback_stream: Option<&AudioCallbackPriorityStream>,
        ) -> Result<(Self, RtOutcome), RtError> {
            assert_eq!(
                profile == PriorityProfile::AudioCallback,
                callback_stream.is_some()
            );
            Err(RtError::Unsupported)
        }

        pub fn restore(&mut self) -> Result<(), i32> {
            Ok(())
        }
    }

    pub fn elevate_audio_callback_thread(_thread_id: u64, _outcome: &PriorityOutcomeProbe) {
        unreachable!("unsupported platforms never publish RTKit requests")
    }
}

use platform::PlatformGuard;
