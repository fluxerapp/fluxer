// SPDX-License-Identifier: AGPL-3.0-or-later

#![doc = "When to probe and at what rate, after libwebrtc goog_cc `probe_controller.cc` with its"]
#![doc = "defaults, and the send budget of one probe cluster after libwebrtc `BitrateProber`: every"]
#![doc = "packet sent while a cluster runs spends credit earned at the cluster rate, and padding fills"]
#![doc = "only what media leaves of it."]

use std::time::Duration;

use crate::time::Micros;

const FIRST_EXPONENTIAL_PROBE_SCALE: u64 = 3;
const SECOND_EXPONENTIAL_PROBE_SCALE: u64 = 6;
const FURTHER_EXPONENTIAL_PROBE_SCALE: u64 = 2;
const FURTHER_PROBE_THRESHOLD_PERMILLE: u64 = 700;
const ALR_PROBE_SCALE: u64 = 2;
const FIRST_ALLOCATION_PROBE_SCALE: u64 = 1;
const SECOND_ALLOCATION_PROBE_SCALE: u64 = 2;
const ALLOCATION_PROBE_LIMIT_BY_CURRENT_SCALE: u64 = 2;
const LOSS_LIMITED_PROBE_SCALE_PERMILLE: u64 = 1_500;
const CLEAR_PROBE_LIFT_PERMILLE: u64 = 1_250;

#[doc = "How often an application-limited sender probes for capacity it does not use, in microseconds."]
pub const ALR_PROBING_INTERVAL_US: u64 = 5_000_000;

#[doc = "How often a sender whose demand exceeds its estimate probes for capacity it could use, as"]
#[doc = "LiveKit's stream allocator probes while a subscriber is deficient. Without it a link that"]
#[doc = "recovers from a drop is found only by the additive increase of about 30 kbps a second. In"]
#[doc = "microseconds."]
pub const DEFICIENT_PROBING_INTERVAL_US: u64 = 3_000_000;

#[doc = "The most times [`DEFICIENT_PROBING_INTERVAL_US`] doubles after slow deficient probes in a row"]
#[doc = "that did not raise the estimate, as LiveKit's stream allocator backs off a probe that failed."]
#[doc = "A slow cluster runs where the estimate is too low to fill full probe packets, so each of its"]
#[doc = "packets has a large share of per-datagram wire bytes and its burst is a large share of a"]
#[doc = "narrow link's queue: a narrow link that keeps failing them is probed every 24 s, and a link"]
#[doc = "that comes back is found within that. Faster deficient probes keep their interval, as they"]
#[doc = "also hold an estimate near a full link."]
pub const DEFICIENT_PROBING_DOUBLINGS_MAX: u32 = 3;

#[doc = "How long the controller waits for the result of a probe that may lead to a further one, in"]
#[doc = "microseconds."]
pub const PROBE_RESULT_WAIT_MAX_US: u64 = 1_000_000;

#[doc = "The least time one probe cluster runs, in microseconds."]
pub const PROBE_CLUSTER_DURATION_MIN_US: u64 = 15_000;

#[doc = "The packets a probe cluster sends, libwebrtc `BitrateProber`'s `min_probe_packets_sent`. With"]
#[doc = "[`PROBE_CLUSTER_DURATION_MIN_US`] it sizes the cluster window as libwebrtc sizes a cluster by"]
#[doc = "its minimum probe count and duration, so a cluster near a narrow link's rate lasts a few of its"]
#[doc = "packets and that link queues no more of it than a few packets past its rate."]
pub const PROBE_CLUSTER_PACKETS: u32 = 5;

#[doc = "How much credit a running cluster may hold, as microseconds at its rate, and at least one of"]
#[doc = "its probe packets."]
pub const PROBE_CLUSTER_BURST_US: u32 = 5_000;

#[doc = "The packets a cluster sends while feedback arrives out of order, as a few packets spread by"]
#[doc = "reordering measure nothing."]
pub const PROBE_CLUSTER_REORDERED_PACKETS: u32 = 24;

#[doc = "The shortest probe packet, so the bytes every datagram costs on the wire stay a bounded share"]
#[doc = "of a slow cluster."]
pub const PROBE_PACKET_BYTES_MIN: usize = 64;

#[doc = "The clusters the controller may have queued at once: the two exponential start probes."]
pub const PROBE_CLUSTERS_PENDING_MAX: usize = 2;

const _: () = assert!(PROBE_CLUSTER_PACKETS > 0);
const _: () = assert!(PROBE_CLUSTER_PACKETS <= PROBE_CLUSTER_REORDERED_PACKETS);
const _: () = assert!(SECOND_EXPONENTIAL_PROBE_SCALE > FIRST_EXPONENTIAL_PROBE_SCALE);

#[doc = "Why the estimate sits where it is, as libwebrtc's `BandwidthLimitedCause`."]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProbeLimit {
    DelayBased,
    DelayIncreased,
    LossLimitedIncreasing,
    LossLimitedDecreasing,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ProbeClusterRequest {
    pub id: u32,
    pub bps: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ProbeState {
    Init,
    Waiting,
    Complete,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ProbeContext {
    pub estimate_bps: u32,
    pub max_bps: u32,
    pub limit: ProbeLimit,
    #[doc = "When the delay detector last lowered the estimate. A deficient sender probes only after"]
    #[doc = "a calm [`DEFICIENT_PROBING_INTERVAL_US`], so a jittery link that keeps reading as overuse"]
    #[doc = "is not probed into a deeper cut."]
    pub last_decrease: Option<Micros>,
}

#[derive(Debug, Clone)]
pub struct ProbeController {
    state: ProbeState,
    further_above_bps: Option<u32>,
    last_initiated_at: Option<Micros>,
    periodic_since: Option<Micros>,
    max_allocated_bps: u32,
    alr_start: Option<Micros>,
    pending: [Option<ProbeClusterRequest>; PROBE_CLUSTERS_PENDING_MAX],
    next_id: u32,
    packet_bytes_max: usize,
    deficient_failures: u32,
    deficient_clear_failures: u32,
    deficient_cluster: Option<ProbeClusterRequest>,
    clear_failures: u32,
    clear_failed_bps: u32,
    clear_cluster: Option<ClearProbe>,
    last_clear_at: Option<Micros>,
    link_impaired: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct ClearProbe {
    id: u32,
    goal_bps: u32,
}

impl ProbeController {
    #[doc = "A controller for a sender whose probe packets are at most `packet_bytes_max` long."]
    #[must_use]
    pub fn new(packet_bytes_max: usize) -> Self {
        assert!(packet_bytes_max > 0);
        Self {
            state: ProbeState::Init,
            further_above_bps: None,
            last_initiated_at: None,
            periodic_since: None,
            max_allocated_bps: 0,
            alr_start: None,
            pending: [None; PROBE_CLUSTERS_PENDING_MAX],
            next_id: 0,
            packet_bytes_max,
            deficient_failures: 0,
            deficient_clear_failures: 0,
            deficient_cluster: None,
            clear_failures: 0,
            clear_failed_bps: 0,
            clear_cluster: None,
            last_clear_at: None,
            link_impaired: false,
        }
    }

    pub fn set_alr_start(&mut self, alr_start: Option<Micros>) {
        self.alr_start = alr_start;
    }

    #[doc = "Whether the link loses more than background loss now. A clear-link probe that fails on"]
    #[doc = "an impaired link measured the loss more than the capacity, so it does not back the next"]
    #[doc = "one off. A deficient probe that fails on an impaired link backs the next one off only"]
    #[doc = "while the link stays impaired: once it clears, the deficient interval falls back to what"]
    #[doc = "failures on a clear link earned, as libwebrtc probes again on a network change."]
    pub fn set_link_impaired(&mut self, impaired: bool) {
        if self.link_impaired && !impaired {
            self.deficient_failures = self.deficient_clear_failures;
        }
        self.link_impaired = impaired;
    }

    pub fn on_estimate(&mut self, context: ProbeContext, now: Micros) {
        if self.state != ProbeState::Waiting {
            return;
        }
        let above = match self.further_above_bps {
            Some(above) => context.estimate_bps > above,
            None => false,
        };
        if above {
            let further = scaled(context.estimate_bps, FURTHER_EXPONENTIAL_PROBE_SCALE, 1);
            self.initiate([further, 0], 1, true, context, now);
        }
    }

    pub fn on_max_allocated(&mut self, max_allocated_bps: u32, context: ProbeContext, now: Micros) {
        let changed = max_allocated_bps != self.max_allocated_bps;
        self.max_allocated_bps = max_allocated_bps;
        if !changed
            || self.state != ProbeState::Complete
            || context.estimate_bps >= context.max_bps
            || context.estimate_bps >= max_allocated_bps
        {
            return;
        }
        let limit_bps = scaled(
            context.estimate_bps,
            ALLOCATION_PROBE_LIMIT_BY_CURRENT_SCALE,
            1,
        );
        let mut first = scaled(max_allocated_bps, FIRST_ALLOCATION_PROBE_SCALE, 1);
        let limited = limit_bps < first;
        if limited {
            first = limit_bps;
        }
        let mut rates = [first, 0];
        let mut count = 1;
        if !limited {
            let second = scaled(max_allocated_bps, SECOND_ALLOCATION_PROBE_SCALE, 1).min(limit_bps);
            if second > first {
                rates[1] = second;
                count = 2;
            }
        }
        self.initiate(rates, count, limited, context, now);
    }

    pub fn on_link_clear(&mut self, context: ProbeContext, goal_bps: u32, now: Micros) -> bool {
        if self.state == ProbeState::Init
            || matches!(
                context.limit,
                ProbeLimit::DelayIncreased | ProbeLimit::LossLimitedDecreasing
            )
        {
            return false;
        }
        if self.clear_cluster.is_some() {
            self.on_clear_failed(context.estimate_bps);
            self.clear_cluster = None;
        }
        if let Some(last) = self.last_clear_at
            && clear_backoff_waits(last, self.clear_failures, now)
            && context.estimate_bps
                < scaled(self.clear_failed_bps, CLEAR_PROBE_LIFT_PERMILLE, 1_000)
        {
            return false;
        }
        let periodic_since = self.periodic_since;
        let rate = scaled(context.estimate_bps, ALR_PROBE_SCALE, 1).max(goal_bps);
        let further = fills_full_packets(rate, self.packet_bytes_max);
        self.initiate([rate, 0], 1, further, context, now);
        self.periodic_since = periodic_since;
        if let Some(request) = self.pending[0] {
            self.clear_cluster = Some(ClearProbe {
                id: request.id,
                goal_bps,
            });
            self.last_clear_at = Some(now);
        }
        true
    }

    pub fn process(&mut self, context: ProbeContext, now: Micros) {
        if self.state == ProbeState::Init {
            let first = scaled(context.estimate_bps, FIRST_EXPONENTIAL_PROBE_SCALE, 1);
            let second = scaled(context.estimate_bps, SECOND_EXPONENTIAL_PROBE_SCALE, 1);
            self.initiate([first, second], 2, true, context, now);
            return;
        }
        if self.state == ProbeState::Waiting && waited_past(now, self.last_initiated_at) {
            self.state = ProbeState::Complete;
            self.further_above_bps = None;
        }
        if self.state != ProbeState::Complete {
            return;
        }
        let mut deficient = false;
        let due = match self.alr_start {
            Some(alr_start) => {
                let since = match self.periodic_since {
                    Some(last) if last.0 > alr_start.0 => last,
                    _ => alr_start,
                };
                after(since, ALR_PROBING_INTERVAL_US)
            }
            None if context.estimate_bps < context.max_bps
                && context.limit == ProbeLimit::DelayBased =>
            {
                deficient = true;
                match latest(self.periodic_since, context.last_decrease) {
                    Some(last) => after(last, deficient_interval_us(self.deficient_failures)),
                    None => None,
                }
            }
            None => None,
        };
        let reached = match due {
            Some(due) => now.0 >= due.0,
            None => false,
        };
        if reached {
            let rate = scaled(context.estimate_bps, ALR_PROBE_SCALE, 1);
            self.initiate([rate, 0], 1, true, context, now);
            if deficient && let Some(request) = self.pending[0] {
                self.deficient_cluster = Some(request);
            }
        }
    }

    #[doc = "The outcome of probe cluster `id`: whether its result raised the estimate, and the"]
    #[doc = "estimate after it. A deficient probe that did not raise it backs the next one off; any"]
    #[doc = "probe that raised it ends that backoff. A clear-link probe that left the estimate short of"]
    #[doc = "its goal backs the next clear-link probe off until the estimate grows a quarter past what"]
    #[doc = "it left; one that reached it ends that backoff."]
    pub fn on_probe_result(&mut self, id: u32, raised: bool, estimate_bps: u32) {
        if let Some(clear) = self.clear_cluster.filter(|clear| clear.id == id) {
            if estimate_bps >= clear.goal_bps {
                self.clear_failures = 0;
            } else {
                self.on_clear_failed(estimate_bps);
            }
            self.clear_cluster = None;
        }
        let deficient = self.deficient_cluster.filter(|request| request.id == id);
        if raised {
            self.deficient_failures = 0;
            self.deficient_clear_failures = 0;
        } else if deficient
            .is_some_and(|request| !fills_full_packets(request.bps, self.packet_bytes_max))
        {
            self.deficient_failures = deficient_failed(self.deficient_failures);
            if !self.link_impaired {
                self.deficient_clear_failures = deficient_failed(self.deficient_clear_failures);
            }
        }
        assert!(self.deficient_clear_failures <= self.deficient_failures);
        if deficient.is_some() {
            self.deficient_cluster = None;
        }
    }

    fn on_clear_failed(&mut self, estimate_bps: u32) {
        if self.link_impaired {
            return;
        }
        self.clear_failures = clear_failed(self.clear_failures);
        self.clear_failed_bps = estimate_bps;
    }

    pub fn take_cluster(&mut self) -> Option<ProbeClusterRequest> {
        let first = self.pending[0];
        match first {
            Some(request) => {
                self.pending[0] = self.pending[1];
                self.pending[1] = None;
                Some(request)
            }
            None => None,
        }
    }

    pub fn cancel_pending(&mut self) {
        self.pending = [None; PROBE_CLUSTERS_PENDING_MAX];
    }

    fn initiate(
        &mut self,
        rates: [u32; PROBE_CLUSTERS_PENDING_MAX],
        count: usize,
        mut further: bool,
        context: ProbeContext,
        now: Micros,
    ) {
        assert!(count > 0);
        assert!(count <= PROBE_CLUSTERS_PENDING_MAX);
        let max_probe_bps = match context.limit {
            ProbeLimit::DelayIncreased | ProbeLimit::LossLimitedDecreasing => return,
            ProbeLimit::LossLimitedIncreasing => context.max_bps.min(scaled(
                context.estimate_bps,
                LOSS_LIMITED_PROBE_SCALE_PERMILLE,
                1_000,
            )),
            ProbeLimit::DelayBased => context.max_bps,
        };
        self.cancel_pending();
        let mut last = context.estimate_bps;
        let mut queued = 0;
        let mut index = 0;
        while index < count {
            let rate = rates[index];
            index += 1;
            let rate = if rate >= max_probe_bps {
                further = false;
                max_probe_bps
            } else {
                rate
            };
            let repeated = rate <= last && queued > 0;
            last = rate;
            if rate <= context.estimate_bps || repeated {
                continue;
            }
            let id = self.next_id;
            self.next_id = self.next_id.wrapping_add(1);
            self.pending[queued] = Some(ProbeClusterRequest { id, bps: rate });
            queued += 1;
        }
        self.last_initiated_at = Some(now);
        self.periodic_since = Some(now);
        if further {
            self.state = ProbeState::Waiting;
            self.further_above_bps = Some(scaled(last, FURTHER_PROBE_THRESHOLD_PERMILLE, 1_000));
        } else {
            self.state = ProbeState::Complete;
            self.further_above_bps = None;
        }
    }
}

#[doc = "The send budget of the running probe cluster."]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ProbeCluster {
    pub id: u32,
    pub bps: u32,
    pub packet_bytes: usize,
    pub packets: u32,
    pub start: Micros,
    pub planned_end: Micros,
}

impl ProbeCluster {
    #[doc = "A cluster for `request` whose probe packets are at most `packet_bytes_max` long. It sends"]
    #[doc = "[`PROBE_CLUSTER_PACKETS`] packets, or [`PROBE_CLUSTER_REORDERED_PACKETS`] while"]
    #[doc = "`reordering`, for at least [`PROBE_CLUSTER_DURATION_MIN_US`]: full packets when its burst"]
    #[doc = "holds one, otherwise packets of its burst, at least [`PROBE_PACKET_BYTES_MIN`], as"]
    #[doc = "libwebrtc sizes probe packets to the cluster rate."]
    #[must_use]
    pub fn new(
        request: ProbeClusterRequest,
        packet_bytes_max: usize,
        reordering: bool,
        start: Micros,
    ) -> Self {
        assert!(request.bps > 0);
        assert!(packet_bytes_max > 0);
        let (packet_bytes, packets) = probe_packets(request.bps, packet_bytes_max, reordering);
        let packets_bits = u64::from(packets) * packet_bytes as u64 * 8;
        let packets_us = packets_bits * 1_000_000 / u64::from(request.bps);
        let duration_us = PROBE_CLUSTER_DURATION_MIN_US.max(packets_us);
        Self {
            id: request.id,
            bps: request.bps,
            packet_bytes,
            packets,
            start,
            planned_end: Micros(
                start
                    .0
                    .checked_add(duration_us)
                    .expect("a probe cluster end fits Micros"),
            ),
        }
    }

    #[must_use]
    pub fn window(&self) -> Duration {
        self.planned_end
            .checked_duration_since(self.start)
            .expect("a cluster ends after it starts")
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProbeSend {
    Idle,
    Wait(Micros),
    Send,
}

#[derive(Debug, Clone, Default)]
pub struct ProbeBudget {
    cluster: Option<ProbeCluster>,
    tokens_microbits: i128,
    refilled_at: Option<Micros>,
}

impl ProbeBudget {
    pub fn start(&mut self, cluster: ProbeCluster) {
        self.cluster = Some(cluster);
        self.tokens_microbits = 0;
        self.refilled_at = Some(cluster.start);
    }

    pub fn stop(&mut self) {
        self.cluster = None;
        self.tokens_microbits = 0;
        self.refilled_at = None;
    }

    #[must_use]
    pub fn cluster(&self) -> Option<ProbeCluster> {
        self.cluster
    }

    pub fn charge(&mut self, packet_bytes: usize, now: Micros) {
        self.expire(now);
        let Some(cluster) = self.cluster else {
            return;
        };
        self.refill(cluster, now);
        self.tokens_microbits = (self.tokens_microbits - microbits(packet_bytes))
            .max(-cluster_burst_microbits(cluster));
    }

    pub fn next(&mut self, packet_bytes: usize, now: Micros) -> ProbeSend {
        self.expire(now);
        let Some(cluster) = self.cluster else {
            return ProbeSend::Idle;
        };
        self.refill(cluster, now);
        let cost = microbits(packet_bytes);
        if self.tokens_microbits >= cost {
            return ProbeSend::Send;
        }
        assert!(cost > self.tokens_microbits);
        let missing = (cost - self.tokens_microbits) as u128;
        let wait = missing.div_ceil(u128::from(cluster.bps));
        let wait_us = if wait > u128::from(u64::MAX) {
            u64::MAX
        } else {
            (wait as u64).max(1)
        };
        ProbeSend::Wait(Micros(
            now.0
                .checked_add(wait_us)
                .expect("a probe wait fits Micros"),
        ))
    }

    fn expire(&mut self, now: Micros) {
        let ended = match self.cluster {
            Some(cluster) => now.0 >= cluster.planned_end.0,
            None => false,
        };
        if ended {
            self.stop();
        }
    }

    fn refill(&mut self, cluster: ProbeCluster, now: Micros) {
        let Some(refilled_at) = self.refilled_at else {
            self.refilled_at = Some(now);
            return;
        };
        if now.0 < refilled_at.0 {
            return;
        }
        let elapsed_us = i128::from(now.0 - refilled_at.0);
        self.tokens_microbits = (self.tokens_microbits + i128::from(cluster.bps) * elapsed_us)
            .min(cluster_burst_microbits(cluster));
        self.refilled_at = Some(now);
    }
}

fn deficient_interval_us(failures: u32) -> u64 {
    assert!(failures <= DEFICIENT_PROBING_DOUBLINGS_MAX);
    DEFICIENT_PROBING_INTERVAL_US << failures
}

fn deficient_failed(failures: u32) -> u32 {
    failures
        .saturating_add(1)
        .min(DEFICIENT_PROBING_DOUBLINGS_MAX)
}

fn clear_failed(failures: u32) -> u32 {
    failures
        .saturating_add(1)
        .min(DEFICIENT_PROBING_DOUBLINGS_MAX + 1)
}

fn clear_backoff_waits(last: Micros, failures: u32, now: Micros) -> bool {
    assert!(failures <= DEFICIENT_PROBING_DOUBLINGS_MAX + 1);
    match failures.checked_sub(1) {
        Some(doublings) => match after(last, deficient_interval_us(doublings)) {
            Some(due) => now.0 < due.0,
            None => true,
        },
        None => false,
    }
}

fn waited_past(now: Micros, last: Option<Micros>) -> bool {
    match last {
        Some(last) => now.0 >= last.0 && now.0 - last.0 > PROBE_RESULT_WAIT_MAX_US,
        None => false,
    }
}

fn latest(first: Option<Micros>, second: Option<Micros>) -> Option<Micros> {
    match (first, second) {
        (Some(first), Some(second)) if second.0 > first.0 => Some(second),
        (Some(first), _) => Some(first),
        (None, second) => second,
    }
}

fn after(since: Micros, interval_us: u64) -> Option<Micros> {
    if since.0 > u64::MAX - interval_us {
        return None;
    }
    Some(Micros(since.0 + interval_us))
}

fn microbits(packet_bytes: usize) -> i128 {
    packet_bytes as i128 * 8 * 1_000_000
}

fn burst_microbits(bps: u32) -> i128 {
    i128::from(bps) * i128::from(PROBE_CLUSTER_BURST_US)
}

fn cluster_burst_microbits(cluster: ProbeCluster) -> i128 {
    burst_microbits(cluster.bps).max(microbits(cluster.packet_bytes))
}

fn burst_bytes(bps: u32) -> u64 {
    u64::from(bps) * u64::from(PROBE_CLUSTER_BURST_US) / 8_000_000
}

fn fills_full_packets(bps: u32, packet_bytes_max: usize) -> bool {
    burst_bytes(bps) >= packet_bytes_max as u64
}

fn probe_packets(bps: u32, packet_bytes_max: usize, reordering: bool) -> (usize, u32) {
    let packets = if reordering {
        PROBE_CLUSTER_REORDERED_PACKETS
    } else {
        PROBE_CLUSTER_PACKETS
    };
    if fills_full_packets(bps, packet_bytes_max) {
        return (packet_bytes_max, packets);
    }
    let bytes = usize::try_from(burst_bytes(bps)).expect("a burst below a packet fits usize");
    (
        bytes.max(PROBE_PACKET_BYTES_MIN).min(packet_bytes_max),
        packets,
    )
}

fn scaled(bps: u32, numerator: u64, denominator: u64) -> u32 {
    let scaled = u64::from(bps) * numerator / denominator;
    if scaled > u64::from(u32::MAX) {
        return u32::MAX;
    }
    scaled as u32
}
