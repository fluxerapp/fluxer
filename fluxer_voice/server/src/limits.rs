// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Duration;

use fluxer_voice_protocol::rtp::congestion::BITRATE_BPS_FLOOR;
use fluxer_voice_protocol::signalling::VoiceMediaSource;
use tokio::time::{Instant, MissedTickBehavior};
use tokio_util::sync::CancellationToken;

use crate::qos::mode::QosMode;
use crate::sfu::api::Sfu;
use crate::sfu::egress_budget::EgressBudget;
use crate::sfu::forward::VIDEO_REMB_CEILING_BPS;
use crate::sfu::metrics::QuicMetrics;
use crate::sfu::qos::{
    Contention, ContentionAction, ContentionPolicy, LedgerScreen, QosClass,
    SCREEN_UNCONFIRMED_GRACE, ScreenId, ScreenLedger,
};

pub const SCREEN_FRAMERATE_MAX: u32 = 120;
pub const CAMERA_FRAMERATE_MAX: u32 = 60;

pub const CHANNEL_BITRATE_CEILING_BPS_MIN: u32 = BITRATE_BPS_FLOOR;
pub const CHANNEL_BITRATE_CEILING_BPS_MAX: u32 = 80_000_000;
pub const CHANNEL_BITRATE_CEILING_BPS_DEFAULT: u32 = 70_000_000;

pub const SCREEN_BITRATE_BPS_DEFAULT: u32 = 50_000_000;
pub const CAMERA_BITRATE_BPS_DEFAULT: u32 = 4_000_000;

pub const SCREEN_INGRESS_BYTES_PER_SECOND_MIN: u64 = VIDEO_REMB_CEILING_BPS as u64 / 8 + 1;
pub const SCREEN_INGRESS_PACKETS_PER_SECOND_DEFAULT: u64 = 12_000;
pub const TOTAL_INGRESS_PACKETS_PER_SECOND_DEFAULT: u64 = 20_000;

pub const INGRESS_BPS_MAX_DEFAULT: u64 = 1_000_000_000;

const BUDGET_SAMPLE_INTERVAL: Duration = Duration::from_secs(1);

const _: () = assert!(CAMERA_FRAMERATE_MAX < SCREEN_FRAMERATE_MAX);
const _: () = assert!(CHANNEL_BITRATE_CEILING_BPS_DEFAULT <= CHANNEL_BITRATE_CEILING_BPS_MAX);
const _: () = assert!(CHANNEL_BITRATE_CEILING_BPS_MAX < VIDEO_REMB_CEILING_BPS);
const _: () = assert!(SCREEN_BITRATE_BPS_DEFAULT <= CHANNEL_BITRATE_CEILING_BPS_DEFAULT);
const _: () = assert!(SCREEN_BITRATE_BPS_DEFAULT as u64 / 8 <= SCREEN_INGRESS_BYTES_PER_SECOND_MIN);
const _: () = assert!(SCREEN_BITRATE_BPS_DEFAULT as u64 <= INGRESS_BPS_MAX_DEFAULT);

pub const fn framerate_max(source: VoiceMediaSource) -> u32 {
    match source {
        VoiceMediaSource::Camera => CAMERA_FRAMERATE_MAX,
        VoiceMediaSource::Screen => SCREEN_FRAMERATE_MAX,
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ScreenAdmission {
    pub id: ScreenId,
    pub class: QosClass,
    pub granted_bps: u64,
    pub floor_bps: u64,
}

#[derive(Debug)]
pub struct IngressBudget {
    max_bps: u64,
    estimate_bps: AtomicU64,
    refusals: AtomicU64,
    qos: Arc<Contention>,
}

pub fn session_reserve_slots(sessions_max: usize, policy: &ContentionPolicy) -> usize {
    sessions_max
        .saturating_mul(usize::from(policy.session_reserve_percent))
        .div_ceil(100)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SessionSlots {
    pub limit: usize,
    classed: usize,
    legacy: usize,
    mode: QosMode,
}

impl SessionSlots {
    pub fn record(&self, sessions: usize, qos: &Contention) {
        if (sessions < self.classed) != (sessions < self.legacy) {
            qos.record_in(ContentionAction::SessionReserve, self.mode);
        }
    }
}

pub fn session_slots(sessions_max: usize, class: QosClass, qos: &Contention) -> SessionSlots {
    let policy = qos.policy();
    let mode = policy.node_mode();
    let classed = if mode == QosMode::Off || class.reserved() || !qos.high_class_publishing() {
        sessions_max
    } else {
        sessions_max.saturating_sub(session_reserve_slots(sessions_max, &policy))
    };
    SessionSlots {
        limit: if mode.orders_contention() {
            classed
        } else {
            sessions_max
        },
        classed,
        legacy: sessions_max,
        mode,
    }
}

impl IngressBudget {
    pub fn new(max_bps: u64) -> Self {
        Self::with_qos(max_bps, Arc::new(Contention::default()))
    }

    pub fn with_qos(max_bps: u64, qos: Arc<Contention>) -> Self {
        assert!(max_bps > 0);
        Self {
            max_bps,
            estimate_bps: AtomicU64::new(0),
            refusals: AtomicU64::new(0),
            qos,
        }
    }

    pub fn qos(&self) -> &Arc<Contention> {
        &self.qos
    }

    pub fn record_estimate(&self, bps: u64) {
        self.estimate_bps.store(bps, Ordering::Relaxed);
    }

    pub fn admit_screen(&self, granted_bps: u64) -> bool {
        let admitted = self
            .estimate_bps
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |estimate| {
                estimate
                    .checked_add(granted_bps)
                    .filter(|reserved| *reserved <= self.max_bps)
            })
            .is_ok();
        if !admitted {
            self.refusals.fetch_add(1, Ordering::Relaxed);
        }
        admitted
    }

    pub fn admit_screen_qos(&self, request: &ScreenAdmission, now: std::time::Instant) -> bool {
        let policy = self.qos.policy();
        let mode = policy.node_mode();
        if mode == QosMode::Off {
            let admitted = self.admit_screen(request.granted_bps);
            if admitted {
                record_screen(&mut self.qos.ledger(), request, now);
            }
            return admitted;
        }
        let max_bps = if mode.orders_contention() {
            policy
                .ingress_budget_bps
                .map_or(self.max_bps, |bps| bps.min(self.max_bps))
        } else {
            self.max_bps
        };
        let mut ledger = self.qos.ledger();
        let estimate = self.estimate_bps.load(Ordering::Relaxed);
        let requested = estimate.saturating_add(request.granted_bps);
        let legacy = requested <= self.max_bps;
        let threshold_bps = u64::try_from(
            u128::from(max_bps) * u128::from(100 - policy.ingress_reserve_percent) / 100,
        )
        .expect("an ingress reserve threshold fits u64");
        let high_present = ledger
            .screens()
            .iter()
            .any(|(id, screen)| *id != request.id && screen.class.reserved());
        let limit_bps = if request.class.reserved() || !high_present || estimate < threshold_bps {
            max_bps
        } else {
            threshold_bps
        };
        if (requested <= limit_bps) != legacy {
            self.qos.record_in(ContentionAction::IngressReserve, mode);
        }
        let plan = if requested <= limit_bps {
            Some(Vec::new())
        } else {
            make_room_plan(&ledger, request, requested - limit_bps)
        };
        if plan.as_ref().is_some_and(|steps| !steps.is_empty()) {
            self.qos.record_in(ContentionAction::MakeRoom, mode);
        }
        let admitted = if mode.orders_contention() {
            match plan {
                Some(steps) => {
                    let freed = apply_make_room(&mut ledger, &steps);
                    self.estimate_bps
                        .fetch_max(requested.saturating_sub(freed), Ordering::Relaxed);
                    true
                }
                None => {
                    self.refusals.fetch_add(1, Ordering::Relaxed);
                    false
                }
            }
        } else {
            self.admit_screen(request.granted_bps)
        };
        if admitted {
            record_screen(&mut ledger, request, now);
        }
        admitted
    }

    pub fn refusals(&self) -> u64 {
        self.refusals.load(Ordering::Relaxed)
    }
}

fn apply_make_room(ledger: &mut ScreenLedger, steps: &[(ScreenId, u64)]) -> u64 {
    let imposer = ledger.peek_admission();
    let mut freed = 0u64;
    for (id, cap_bps) in steps {
        let running_bps = ledger
            .cap(id, *cap_bps, imposer)
            .expect("a make-room victim is running");
        freed = freed.saturating_add(running_bps.saturating_sub(*cap_bps));
    }
    freed
}

fn record_screen(ledger: &mut ScreenLedger, request: &ScreenAdmission, now: std::time::Instant) {
    let admission = ledger.next_admission();
    ledger.insert(
        request.id.clone(),
        LedgerScreen {
            class: request.class,
            granted_bps: request.granted_bps,
            floor_bps: Some(request.floor_bps),
            rate_bps: None,
            cap_bps: None,
            capped_for: None,
            admission,
            unconfirmed_until: Some(now + SCREEN_UNCONFIRMED_GRACE),
        },
    );
}

fn make_room_plan(
    ledger: &ScreenLedger,
    request: &ScreenAdmission,
    needed_bps: u64,
) -> Option<Vec<(ScreenId, u64)>> {
    let mut victims: Vec<(&ScreenId, &LedgerScreen)> = ledger
        .screens()
        .iter()
        .filter(|(id, screen)| **id != request.id && screen.class < request.class)
        .collect();
    victims.sort_by(|(left_id, left), (right_id, right)| {
        left.class
            .cmp(&right.class)
            .then_with(|| right.current_bps().cmp(&left.current_bps()))
            .then_with(|| left.admission.cmp(&right.admission))
            .then_with(|| left_id.cmp(right_id))
    });
    let mut freed = 0u64;
    let mut steps = Vec::new();
    for (id, screen) in victims {
        if freed >= needed_bps {
            break;
        }
        let Some(stepped) = screen.stepped_bps() else {
            continue;
        };
        freed = freed.saturating_add(screen.current_bps() - stepped);
        steps.push((id.clone(), stepped));
    }
    (freed >= needed_bps).then_some(steps)
}

impl Default for IngressBudget {
    fn default() -> Self {
        Self::new(INGRESS_BPS_MAX_DEFAULT)
    }
}

#[derive(Debug, Default)]
struct RateMeter {
    last: Option<(Instant, u64)>,
}

impl RateMeter {
    fn sample(&mut self, now: Instant, bytes_total: u64) -> Option<u64> {
        let (at, bytes) = self.last.replace((now, bytes_total))?;
        let elapsed_micros = now.checked_duration_since(at)?.as_micros();
        if elapsed_micros == 0 {
            return None;
        }
        let delta = bytes_total.checked_sub(bytes)?;
        let bps = u128::from(delta) * 8_000_000 / elapsed_micros;
        Some(u64::try_from(bps).unwrap_or(u64::MAX))
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct MediaBytes {
    pub ingress: u64,
    pub egress: u64,
}

pub trait MediaByteCounters: Send + Sync {
    fn media_bytes(&self) -> MediaBytes;
}

impl MediaByteCounters for Sfu {
    fn media_bytes(&self) -> MediaBytes {
        media_bytes_total(&self.quic_metrics())
    }
}

fn media_bytes_total(workers: &[Arc<QuicMetrics>]) -> MediaBytes {
    workers.iter().fold(MediaBytes::default(), |total, worker| {
        let quic = worker.snapshot(0);
        MediaBytes {
            ingress: total.ingress.saturating_add(quic.media_ingress_bytes),
            egress: total
                .egress
                .saturating_add(quic.media_egress_bytes)
                .saturating_add(quic.downlink_probe_bytes),
        }
    })
}

pub async fn run_budget_meter(
    media: Arc<dyn MediaByteCounters>,
    ingress: Arc<IngressBudget>,
    egress: Arc<EgressBudget>,
    stopping: CancellationToken,
) {
    let mut ticks = tokio::time::interval(BUDGET_SAMPLE_INTERVAL);
    ticks.set_missed_tick_behavior(MissedTickBehavior::Delay);
    let mut ingress_meter = RateMeter::default();
    let mut egress_meter = RateMeter::default();
    loop {
        tokio::select! {
            () = stopping.cancelled() => return,
            _ = ticks.tick() => {}
        }
        let now = Instant::now();
        let bytes = media.media_bytes();
        if let Some(bps) = ingress_meter.sample(now, bytes.ingress) {
            ingress.record_estimate(bps);
        }
        egress.record_transfer(bytes.egress);
        if let Some(bps) = egress_meter.sample(now, bytes.egress) {
            egress.record_window(bps);
        }
    }
}
