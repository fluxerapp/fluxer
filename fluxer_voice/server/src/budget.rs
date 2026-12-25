// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};
use std::time::{Duration, Instant};

use tokio::time::MissedTickBehavior;
use tokio_util::sync::CancellationToken;

use crate::metrics::Exposition;
use crate::sfu::egress_budget::EgressBudget;
use crate::signalling::payload::{FRAME_BYTES_MAX, MLS_FRAME_BYTES_MAX};

pub const MIB: u64 = 1024 * 1024;
pub const SESSIONS_FLOOR: usize = 64;
pub const PROCESS_BASE_BYTES: u64 = 256 * MIB;
pub const HOST_MEMORY_USABLE_PERCENT: u64 = 80;
pub const HOST_MEMORY_FALLBACK_BYTES: u64 = 4 * 1024 * MIB;
pub const SESSION_ENVELOPE_BYTES: u64 = 2 * MIB;
pub const SESSIONS_PER_SHARD_PRIOR: u64 = 512;
pub const SHARDS_PER_CORE_MAX: usize = 4;
pub const BUSY_TARGET_PERMILLE: u64 = 750;
pub const SAMPLE_SESSIONS_MIN: usize = 32;
pub const MEMORY_SAMPLE_HIGH_WATER_PERMILLE: u64 = 875;
pub const SMOOTHING_WEIGHT: u64 = 8;
pub const SAMPLE_INTERVAL: Duration = Duration::from_secs(1);
pub const PRE_IDENTIFY_MEMORY_PERCENT: u64 = 10;
pub const PRE_IDENTIFY_SOCKET_BYTES: u64 = 4 * FRAME_BYTES_MAX as u64;

pub const LIFECYCLE_CHANNEL_FENCES_PER_ROOM: usize = 8;
pub const LIFECYCLE_SESSION_FENCES_PER_SESSION: usize = 64;
pub const UPGRADE_BUCKETS_PER_SESSION: usize = 64;
pub const EARLY_MEDIA_BOUND_PER_SESSION: usize = 4;

pub const DAVE_WELCOME_FIXED_BYTES: usize = 33_600;
pub const DAVE_WELCOME_MEMBER_BYTES: usize = 9_251;
pub const DAVE_MEMBERS_CEILING: usize =
    (MLS_FRAME_BYTES_MAX - DAVE_WELCOME_FIXED_BYTES) / DAVE_WELCOME_MEMBER_BYTES;

const USER_HZ: u64 = 100;

const _: () = assert!(DAVE_MEMBERS_CEILING >= 400);

pub const NODE_SESSIONS_ENVELOPE: &str = "fluxer_voice_node_sessions_envelope";
pub const NODE_SESSIONS_BUDGET: &str = "fluxer_voice_node_sessions_budget";
pub const NODE_SESSIONS_HEADROOM: &str = "fluxer_voice_node_sessions_headroom";
pub const NODE_ROOMS_ENVELOPE: &str = "fluxer_voice_node_rooms_envelope";
pub const NODE_ROOMS_BUDGET: &str = "fluxer_voice_node_rooms_budget";
pub const NODE_ROOMS_HEADROOM: &str = "fluxer_voice_node_rooms_headroom";
pub const NODE_EGRESS_HEADROOM_BPS: &str = "fluxer_voice_node_egress_headroom_bps";
pub const NODE_SESSION_MEMORY_BYTES: &str = "fluxer_voice_node_session_memory_bytes";
pub const NODE_BUSY_PERMILLE: &str = "fluxer_voice_node_busy_permille";
pub const NODE_DAVE_MEMBERS_CEILING: &str = "fluxer_voice_node_dave_members_ceiling";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct HostFacts {
    pub memory_bytes: u64,
    pub cores: usize,
}

impl HostFacts {
    pub fn probe() -> Self {
        let cores = std::thread::available_parallelism().map_or(1, usize::from);
        let memory_bytes = host_memory_bytes().unwrap_or_else(|| {
            tracing::warn!(
                event = "voice_budget_host_memory_unknown",
                assumed_bytes = HOST_MEMORY_FALLBACK_BYTES,
                "host memory could not be read, the node budget assumes a fallback"
            );
            HOST_MEMORY_FALLBACK_BYTES
        });
        Self {
            memory_bytes,
            cores: cores.max(1),
        }
    }

    pub fn usable_bytes(self, keyframe_buffer_bytes: u64) -> u64 {
        (self.memory_bytes / 100)
            .saturating_mul(HOST_MEMORY_USABLE_PERCENT)
            .saturating_sub(PROCESS_BASE_BYTES)
            .saturating_sub(keyframe_buffer_bytes)
    }

    pub fn sessions_envelope(self, keyframe_buffer_bytes: u64) -> usize {
        let sessions = self.usable_bytes(keyframe_buffer_bytes) / SESSION_ENVELOPE_BYTES;
        usize::try_from(sessions)
            .unwrap_or(usize::MAX)
            .max(SESSIONS_FLOOR)
    }

    pub fn pending_sockets_max(self, keyframe_buffer_bytes: u64) -> usize {
        let share = self.usable_bytes(keyframe_buffer_bytes) / 100 * PRE_IDENTIFY_MEMORY_PERCENT;
        usize::try_from(share / PRE_IDENTIFY_SOCKET_BYTES)
            .unwrap_or(usize::MAX)
            .max(1)
    }

    pub fn shards_max(self, sessions: usize) -> usize {
        self.cores
            .saturating_mul(SHARDS_PER_CORE_MAX)
            .min(sessions)
            .min(usize::from(u16::MAX))
            .max(1)
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct BudgetOverrides {
    pub sessions: Option<usize>,
    pub shards: Option<usize>,
    pub pending_sockets: Option<usize>,
    pub room_connections_hard_max: Option<u32>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct NodeBudget {
    pub host: HostFacts,
    pub keyframe_buffer_bytes: u64,
    pub sessions: usize,
    pub rooms: usize,
    pub shards: usize,
    pub provisioned_channels: usize,
    pub lifecycle_channel_fences: usize,
    pub lifecycle_session_fences: usize,
    pub keyframe_ingress_streams: usize,
    pub keyframe_egress_streams: usize,
    pub keyframe_write_tasks: usize,
    pub pending_sockets: usize,
    pub proxy_handshakes: usize,
    pub upgrade_buckets: usize,
    pub early_media_held: usize,
    pub early_media_bound: usize,
    pub room_connections_hard_max: u32,
}

impl NodeBudget {
    pub fn plan(host: HostFacts, keyframe_buffer_bytes: u64, overrides: BudgetOverrides) -> Self {
        let sessions = overrides
            .sessions
            .unwrap_or_else(|| host.sessions_envelope(keyframe_buffer_bytes))
            .max(SESSIONS_FLOOR);
        let rooms = sessions;
        let shards = overrides
            .shards
            .unwrap_or(host.cores)
            .clamp(1, host.shards_max(sessions));
        let pending_sockets = overrides
            .pending_sockets
            .unwrap_or(sessions / 4)
            .min(host.pending_sockets_max(keyframe_buffer_bytes))
            .max(1);
        let room_connections_hard_max = overrides
            .room_connections_hard_max
            .unwrap_or_else(|| u32::try_from(sessions).unwrap_or(u32::MAX));
        Self {
            host,
            keyframe_buffer_bytes,
            sessions,
            rooms,
            shards,
            provisioned_channels: rooms,
            lifecycle_channel_fences: rooms.saturating_mul(LIFECYCLE_CHANNEL_FENCES_PER_ROOM),
            lifecycle_session_fences: sessions.saturating_mul(LIFECYCLE_SESSION_FENCES_PER_SESSION),
            keyframe_ingress_streams: (sessions / 4).max(1),
            keyframe_egress_streams: sessions,
            keyframe_write_tasks: (sessions / 2).max(1),
            pending_sockets,
            proxy_handshakes: sessions,
            upgrade_buckets: sessions.saturating_mul(UPGRADE_BUCKETS_PER_SESSION),
            early_media_held: (sessions / 2).max(1),
            early_media_bound: sessions.saturating_mul(EARLY_MEDIA_BOUND_PER_SESSION),
            room_connections_hard_max,
        }
    }

    pub fn for_sessions(sessions: usize) -> Self {
        let host = HostFacts {
            memory_bytes: u64::try_from(sessions)
                .unwrap_or(u64::MAX)
                .saturating_mul(SESSION_ENVELOPE_BYTES)
                .saturating_add(PROCESS_BASE_BYTES)
                .saturating_mul(100)
                / HOST_MEMORY_USABLE_PERCENT,
            cores: 1,
        };
        Self::plan(
            host,
            0,
            BudgetOverrides {
                sessions: Some(sessions),
                ..BudgetOverrides::default()
            },
        )
    }

    pub fn dave_room_items(&self) -> usize {
        usize::try_from(self.room_connections_hard_max).unwrap_or(usize::MAX)
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct LoadSample {
    pub sessions: usize,
    pub rooms: usize,
    pub rss_bytes: Option<u64>,
    pub busy_permille: Option<u64>,
    pub egress_bps: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Headroom {
    pub sessions: u64,
    pub rooms: u64,
    pub egress_bps: u64,
}

#[derive(Debug)]
pub struct NodeCapacity {
    envelope: NodeBudget,
    egress_budget_bps: u64,
    idle_rss_bytes: AtomicU64,
    sessions_high: AtomicUsize,
    session_bytes: AtomicU64,
    session_busy_ppm: AtomicU64,
    session_egress_bps: AtomicU64,
    busy_permille: AtomicU64,
    sessions: AtomicUsize,
    rooms: AtomicUsize,
    egress_bps: AtomicU64,
    sessions_budget: AtomicUsize,
    rooms_budget: AtomicUsize,
}

impl NodeCapacity {
    pub fn new(envelope: NodeBudget, egress_budget_bps: u64) -> Self {
        let capacity = Self {
            envelope,
            egress_budget_bps,
            idle_rss_bytes: AtomicU64::new(u64::MAX),
            sessions_high: AtomicUsize::new(0),
            session_bytes: AtomicU64::new(SESSION_ENVELOPE_BYTES),
            session_busy_ppm: AtomicU64::new(busy_ppm_prior(envelope.shards)),
            session_egress_bps: AtomicU64::new(0),
            busy_permille: AtomicU64::new(0),
            sessions: AtomicUsize::new(0),
            rooms: AtomicUsize::new(0),
            egress_bps: AtomicU64::new(0),
            sessions_budget: AtomicUsize::new(0),
            rooms_budget: AtomicUsize::new(0),
        };
        capacity.publish();
        capacity
    }

    pub fn envelope(&self) -> &NodeBudget {
        &self.envelope
    }

    pub fn egress_budget_bps(&self) -> u64 {
        self.egress_budget_bps
    }

    pub fn sessions_budget(&self) -> usize {
        self.sessions_budget.load(Ordering::Relaxed)
    }

    pub fn rooms_budget(&self) -> usize {
        self.rooms_budget.load(Ordering::Relaxed)
    }

    pub fn session_bytes(&self) -> u64 {
        self.session_bytes.load(Ordering::Relaxed)
    }

    pub fn dave_members_ceiling(&self) -> usize {
        DAVE_MEMBERS_CEILING
    }

    pub fn headroom(&self) -> Headroom {
        let sessions = self.sessions.load(Ordering::Relaxed);
        let rooms = self.rooms.load(Ordering::Relaxed);
        Headroom {
            sessions: as_u64(self.sessions_budget().saturating_sub(sessions)),
            rooms: as_u64(self.rooms_budget().saturating_sub(rooms)),
            egress_bps: self
                .egress_budget_bps
                .saturating_sub(self.egress_bps.load(Ordering::Relaxed)),
        }
    }

    pub fn refine(&self, sample: LoadSample) {
        self.sessions.store(sample.sessions, Ordering::Relaxed);
        self.rooms.store(sample.rooms, Ordering::Relaxed);
        self.egress_bps.store(sample.egress_bps, Ordering::Relaxed);
        if let Some(busy) = sample.busy_permille {
            self.busy_permille.store(busy, Ordering::Relaxed);
        }
        if sample.sessions == 0 {
            if let Some(rss) = sample.rss_bytes {
                self.idle_rss_bytes.fetch_min(rss, Ordering::Relaxed);
            }
        } else if sample.sessions >= SAMPLE_SESSIONS_MIN {
            let sessions = as_u64(sample.sessions);
            if let Some(rss) = sample.rss_bytes
                && self.near_session_high_water(sample.sessions)
            {
                let per_session = (rss.saturating_sub(self.idle_rss_bytes()) / sessions)
                    .max(SESSION_ENVELOPE_BYTES);
                smooth(&self.session_bytes, per_session);
            }
            if let Some(busy) = sample.busy_permille {
                let per_session = (busy.saturating_mul(1_000) / sessions).max(1);
                smooth(&self.session_busy_ppm, per_session);
            }
            smooth(
                &self.session_egress_bps,
                (sample.egress_bps / sessions).max(1),
            );
        }
        self.publish();
    }

    fn idle_rss_bytes(&self) -> u64 {
        match self.idle_rss_bytes.load(Ordering::Relaxed) {
            u64::MAX => PROCESS_BASE_BYTES,
            idle => idle,
        }
    }

    fn near_session_high_water(&self, sessions: usize) -> bool {
        let high = self
            .sessions_high
            .fetch_max(sessions, Ordering::Relaxed)
            .max(sessions);
        as_u64(sessions) * 1_000 >= as_u64(high) * MEMORY_SAMPLE_HIGH_WATER_PERMILLE
    }

    fn publish(&self) {
        let envelope = self.envelope.sessions;
        let usable = self
            .envelope
            .host
            .usable_bytes(self.envelope.keyframe_buffer_bytes)
            .saturating_add(PROCESS_BASE_BYTES)
            .saturating_sub(self.idle_rss_bytes());
        let by_memory = usable / self.session_bytes.load(Ordering::Relaxed).max(1);
        let by_cpu =
            BUSY_TARGET_PERMILLE * 1_000 / self.session_busy_ppm.load(Ordering::Relaxed).max(1);
        let by_egress = match self.session_egress_bps.load(Ordering::Relaxed) {
            0 => u64::MAX,
            per_session => self.egress_budget_bps / per_session,
        };
        let soft = by_memory.min(by_cpu).min(by_egress);
        let sessions = usize::try_from(soft).unwrap_or(usize::MAX).min(envelope);
        self.sessions_budget.store(sessions, Ordering::Relaxed);
        self.rooms_budget
            .store(sessions.min(self.envelope.rooms), Ordering::Relaxed);
    }

    pub fn render(&self, out: &mut Exposition) {
        let headroom = self.headroom();
        out.gauge(NODE_SESSIONS_ENVELOPE, as_u64(self.envelope.sessions));
        out.gauge(NODE_SESSIONS_BUDGET, as_u64(self.sessions_budget()));
        out.gauge(NODE_SESSIONS_HEADROOM, headroom.sessions);
        out.gauge(NODE_ROOMS_ENVELOPE, as_u64(self.envelope.rooms));
        out.gauge(NODE_ROOMS_BUDGET, as_u64(self.rooms_budget()));
        out.gauge(NODE_ROOMS_HEADROOM, headroom.rooms);
        out.gauge(NODE_EGRESS_HEADROOM_BPS, headroom.egress_bps);
        out.gauge(NODE_SESSION_MEMORY_BYTES, self.session_bytes());
        out.gauge(
            NODE_BUSY_PERMILLE,
            self.busy_permille.load(Ordering::Relaxed),
        );
        out.gauge(NODE_DAVE_MEMBERS_CEILING, as_u64(DAVE_MEMBERS_CEILING));
    }
}

fn busy_ppm_prior(shards: usize) -> u64 {
    let sessions = as_u64(shards)
        .saturating_mul(SESSIONS_PER_SHARD_PRIOR)
        .max(1);
    (BUSY_TARGET_PERMILLE * 1_000 / sessions).max(1)
}

fn smooth(slot: &AtomicU64, sample: u64) {
    let current = slot.load(Ordering::Relaxed);
    let next = if current == 0 {
        sample
    } else if sample >= current {
        current + (sample - current).div_ceil(SMOOTHING_WEIGHT)
    } else {
        current - (current - sample) / SMOOTHING_WEIGHT
    };
    slot.store(next.max(1), Ordering::Relaxed);
}

fn as_u64(value: usize) -> u64 {
    u64::try_from(value).unwrap_or(u64::MAX)
}

pub trait LoadSource: Send + Sync {
    fn sessions(&self) -> usize;
    fn rooms(&self) -> usize;
}

#[derive(Debug, Default)]
pub struct ProcessMeter {
    last: Option<(Instant, u64)>,
}

impl ProcessMeter {
    pub fn busy_permille(&mut self, now: Instant, shards: usize) -> Option<u64> {
        let cpu_micros = process_cpu_micros()?;
        let previous = self.last.replace((now, cpu_micros));
        let (at, before) = previous?;
        let wall = u64::try_from(now.saturating_duration_since(at).as_micros()).ok()?;
        let capacity = wall.checked_mul(as_u64(shards))?;
        if capacity == 0 {
            return None;
        }
        Some(cpu_micros.saturating_sub(before).saturating_mul(1_000) / capacity)
    }
}

pub async fn run_node_budget(
    capacity: Arc<NodeCapacity>,
    load: Arc<dyn LoadSource>,
    egress: Arc<EgressBudget>,
    stopping: CancellationToken,
) {
    let mut ticks = tokio::time::interval(SAMPLE_INTERVAL);
    ticks.set_missed_tick_behavior(MissedTickBehavior::Delay);
    let mut meter = ProcessMeter::default();
    loop {
        tokio::select! {
            () = stopping.cancelled() => return,
            _ = ticks.tick() => {}
        }
        capacity.refine(LoadSample {
            sessions: load.sessions(),
            rooms: load.rooms(),
            rss_bytes: process_rss_bytes(),
            busy_permille: meter.busy_permille(Instant::now(), capacity.envelope().shards),
            egress_bps: egress.estimate_bps(),
        });
    }
}

fn read(path: &str) -> Option<String> {
    std::fs::read_to_string(path).ok()
}

fn host_memory_bytes() -> Option<u64> {
    let cgroup = read("/sys/fs/cgroup/memory.max").and_then(|raw| parse_cgroup_max(&raw));
    let physical = read("/proc/meminfo")
        .and_then(|raw| parse_kib_field(&raw, "MemTotal:"))
        .or_else(darwin_memory_bytes);
    match (cgroup, physical) {
        (Some(limit), Some(total)) => Some(limit.min(total)),
        (limit, total) => limit.or(total),
    }
}

#[cfg(target_os = "macos")]
fn darwin_memory_bytes() -> Option<u64> {
    let output = std::process::Command::new("/usr/sbin/sysctl")
        .args(["-n", "hw.memsize"])
        .output()
        .ok()?;
    String::from_utf8(output.stdout).ok()?.trim().parse().ok()
}

#[cfg(not(target_os = "macos"))]
fn darwin_memory_bytes() -> Option<u64> {
    None
}

fn process_rss_bytes() -> Option<u64> {
    read("/proc/self/status").and_then(|raw| parse_kib_field(&raw, "VmRSS:"))
}

fn process_cpu_micros() -> Option<u64> {
    if let Some(usage) = read("/sys/fs/cgroup/cpu.stat").and_then(|raw| parse_cpu_stat(&raw)) {
        return Some(usage);
    }
    read("/proc/self/stat").and_then(|raw| parse_proc_stat_micros(&raw))
}

pub fn parse_cgroup_max(raw: &str) -> Option<u64> {
    let raw = raw.trim();
    if raw == "max" {
        return None;
    }
    raw.parse().ok()
}

pub fn parse_kib_field(raw: &str, field: &str) -> Option<u64> {
    raw.lines()
        .find_map(|line| line.strip_prefix(field))
        .and_then(|rest| rest.split_whitespace().next())
        .and_then(|kib| kib.parse::<u64>().ok())
        .map(|kib| kib.saturating_mul(1024))
}

pub fn parse_cpu_stat(raw: &str) -> Option<u64> {
    raw.lines()
        .find_map(|line| line.strip_prefix("usage_usec "))
        .and_then(|value| value.trim().parse().ok())
}

pub fn parse_proc_stat_micros(raw: &str) -> Option<u64> {
    let after_name = &raw[raw.rfind(')')? + 1..];
    let mut fields = after_name.split_whitespace().skip(11);
    let user: u64 = fields.next()?.parse().ok()?;
    let system: u64 = fields.next()?.parse().ok()?;
    Some(
        user.saturating_add(system)
            .saturating_mul(1_000_000 / USER_HZ),
    )
}
