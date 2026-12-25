// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicU64, Ordering};

use fluxer_voice_protocol::migrate::control::{AdminState, LinkState, MoveMode, RoomRole};

use super::link_refusal::LinkRefusal;
use super::moves::MoveOutcome;
use crate::metrics::{Exposition, Histogram, add, slot};

pub const MIG_PARTICIPANTS_TOTAL: &str = "fluxer_voice_mig_participants_total";
pub const MIG_PHASE_SECONDS: &str = "fluxer_voice_mig_phase_seconds";
pub const MIG_OVERLAP_SECONDS: &str = "fluxer_voice_mig_overlap_seconds";
pub const MIG_CLIENT_GAP_MS: &str = "fluxer_voice_mig_client_gap_ms";
pub const MIG_DAVE_TOTAL: &str = "fluxer_voice_mig_dave_total";
pub const MIG_HANDOFFS_TOTAL: &str = "fluxer_voice_mig_handoffs_total";
pub const MIG_PROMOTIONS_TOTAL: &str = "fluxer_voice_mig_promotions_total";
pub const MIG_HOLDS_TOTAL: &str = "fluxer_voice_mig_holds_total";
pub const MIG_LONG_HOLDS_TOTAL: &str = "fluxer_voice_mig_long_holds_total";
pub const MIG_LAGGING_TOTAL: &str = "fluxer_voice_mig_lagging_total";
pub const MIG_ROOMS: &str = "fluxer_voice_mig_rooms";
pub const MIG_LINKS: &str = "fluxer_voice_mig_links";
pub const MIG_LINK_BPS: &str = "fluxer_voice_mig_link_bps";
pub const MIG_LINK_RTT_SECONDS: &str = "fluxer_voice_mig_link_rtt_seconds";
pub const MIG_LINK_LOSS_RATIO: &str = "fluxer_voice_mig_link_loss_ratio";
pub const MIG_TOMBSTONE_REDIRECTS_TOTAL: &str = "fluxer_voice_mig_tombstone_redirects_total";
pub const MIG_GHOSTS_CLOSED_TOTAL: &str = "fluxer_voice_mig_ghosts_closed_total";
pub const MIG_SSRC_CLASHES_TOTAL: &str = "fluxer_voice_mig_ssrc_clashes_total";
pub const MIG_RESERVATIONS: &str = "fluxer_voice_mig_reservations";
pub const MIG_RESYNCS_TOTAL: &str = "fluxer_voice_mig_resyncs_total";
pub const MIG_SNAPSHOTS_DROPPED_TOTAL: &str = "fluxer_voice_mig_snapshots_dropped_total";
pub const MIG_LINK_REFUSED_TOTAL: &str = "fluxer_voice_mig_link_refused_total";
pub const ADMIN_STATE: &str = "fluxer_voice_admin_state";

pub const MIG_FAMILIES: [&str; 23] = [
    MIG_PARTICIPANTS_TOTAL,
    MIG_PHASE_SECONDS,
    MIG_OVERLAP_SECONDS,
    MIG_CLIENT_GAP_MS,
    MIG_DAVE_TOTAL,
    MIG_HANDOFFS_TOTAL,
    MIG_PROMOTIONS_TOTAL,
    MIG_HOLDS_TOTAL,
    MIG_LONG_HOLDS_TOTAL,
    MIG_LAGGING_TOTAL,
    MIG_ROOMS,
    MIG_LINKS,
    MIG_LINK_BPS,
    MIG_LINK_RTT_SECONDS,
    MIG_LINK_LOSS_RATIO,
    MIG_TOMBSTONE_REDIRECTS_TOTAL,
    MIG_GHOSTS_CLOSED_TOTAL,
    MIG_SSRC_CLASHES_TOTAL,
    MIG_RESERVATIONS,
    MIG_RESYNCS_TOTAL,
    MIG_SNAPSHOTS_DROPPED_TOTAL,
    MIG_LINK_REFUSED_TOTAL,
    ADMIN_STATE,
];

const MODES: [&str; 2] = ["seamless", "legacy"];
const PHASES: [&str; 6] = ["offered", "bound", "aligned", "swapped", "switched", "cut"];
const MEDIA: [&str; 2] = ["audio_lost", "video"];
const DAVE_OUTCOMES: [&str; 3] = ["kept", "fresh_group", "refused"];
const HANDOFF_OUTCOMES: [&str; 7] = [
    "handed_off",
    "demoted",
    "resumed",
    "refused",
    "behind",
    "failed",
    "rehomed",
];
const PROMOTION_CAUSES: [&str; 3] = ["handoff", "rescue", "settle"];
const DIRECTIONS: [&str; 2] = ["send", "receive"];
const RESERVATION_STATES: [&str; 2] = ["held", "claimed"];
const RESYNC_OUTCOMES: [&str; 3] = ["sent", "applied", "failed"];
const GAP_MS_BUCKETS: &[f64] = &[
    0.0, 20.0, 50.0, 100.0, 250.0, 500.0, 1_000.0, 2_500.0, 10_000.0,
];

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct MigGauges {
    pub rooms_home: u64,
    pub rooms_satellite: u64,
    pub rooms_preparing: u64,
    pub links: [u64; 5],
    pub link_send_bps: u64,
    pub link_receive_bps: u64,
    pub link_loss_permille: u64,
    pub reservations_held: u64,
    pub reservations_claimed: u64,
    pub admin_state: Option<AdminState>,
}

#[derive(Debug)]
pub struct MigMetrics {
    participants: [[AtomicU64; MoveOutcome::ALL.len()]; MODES.len()],
    phases: [Histogram; PHASES.len()],
    overlap: Histogram,
    gaps: [Histogram; MEDIA.len()],
    dave: [AtomicU64; DAVE_OUTCOMES.len()],
    handoffs: [AtomicU64; HANDOFF_OUTCOMES.len()],
    promotions: [AtomicU64; PROMOTION_CAUSES.len()],
    holds: AtomicU64,
    long_holds: AtomicU64,
    lagging: AtomicU64,
    link_rtt: Histogram,
    tombstone_redirects: AtomicU64,
    ghosts_closed: AtomicU64,
    ssrc_clashes: AtomicU64,
    resyncs: [AtomicU64; RESYNC_OUTCOMES.len()],
    snapshots_dropped: AtomicU64,
    link_refused: [AtomicU64; LinkRefusal::ALL.len()],
}

impl Default for MigMetrics {
    fn default() -> Self {
        Self {
            participants: Default::default(),
            phases: std::array::from_fn(|_| Histogram::seconds()),
            overlap: Histogram::seconds(),
            gaps: std::array::from_fn(|_| Histogram::new(GAP_MS_BUCKETS)),
            dave: Default::default(),
            handoffs: Default::default(),
            promotions: Default::default(),
            holds: AtomicU64::new(0),
            long_holds: AtomicU64::new(0),
            lagging: AtomicU64::new(0),
            link_rtt: Histogram::seconds(),
            tombstone_redirects: AtomicU64::new(0),
            ghosts_closed: AtomicU64::new(0),
            ssrc_clashes: AtomicU64::new(0),
            resyncs: Default::default(),
            snapshots_dropped: AtomicU64::new(0),
            link_refused: Default::default(),
        }
    }
}

const fn mode_label(mode: MoveMode) -> &'static str {
    match mode {
        MoveMode::Seamless => "seamless",
        MoveMode::Legacy => "legacy",
    }
}

impl MigMetrics {
    pub fn participant(&self, mode: MoveMode, outcome: MoveOutcome) {
        add(&self.participants[slot(&MODES, mode_label(mode))][slot(&MoveOutcome::ALL, outcome)]);
    }

    pub fn participants(&self, mode: MoveMode, outcome: MoveOutcome) -> u64 {
        self.participants[slot(&MODES, mode_label(mode))][slot(&MoveOutcome::ALL, outcome)]
            .load(Ordering::Relaxed)
    }

    pub fn phase(&self, phase: &'static str, seconds: f64) {
        if let Some(index) = PHASES.iter().position(|known| *known == phase) {
            self.phases[index].observe(seconds);
        }
    }

    pub fn phases(&self, phase: &'static str) -> u64 {
        self.phases[slot(&PHASES, phase)].count()
    }

    pub fn overlap(&self, seconds: f64) {
        self.overlap.observe(seconds);
    }

    pub fn overlaps(&self) -> u64 {
        self.overlap.count()
    }

    pub fn client_gap(&self, media: &'static str, ms: u32) {
        self.gaps[slot(&MEDIA, media)].observe(f64::from(ms));
    }

    pub fn dave(&self, outcome: &'static str) {
        add(&self.dave[slot(&DAVE_OUTCOMES, outcome)]);
    }

    pub fn handoff(&self, outcome: &'static str) {
        add(&self.handoffs[slot(&HANDOFF_OUTCOMES, outcome)]);
    }

    pub fn handoffs(&self, outcome: &'static str) -> u64 {
        self.handoffs[slot(&HANDOFF_OUTCOMES, outcome)].load(Ordering::Relaxed)
    }

    pub fn promotion(&self, cause: &'static str) {
        add(&self.promotions[slot(&PROMOTION_CAUSES, cause)]);
    }

    pub fn promotions(&self, cause: &'static str) -> u64 {
        self.promotions[slot(&PROMOTION_CAUSES, cause)].load(Ordering::Relaxed)
    }

    pub fn hold(&self) {
        add(&self.holds);
    }

    pub fn long_hold(&self) {
        add(&self.long_holds);
    }

    pub fn long_holds(&self) -> u64 {
        self.long_holds.load(Ordering::Relaxed)
    }

    pub fn lagging(&self) {
        add(&self.lagging);
    }

    pub fn link_rtt(&self, seconds: f64) {
        self.link_rtt.observe(seconds);
    }

    pub fn tombstone_redirect(&self) {
        add(&self.tombstone_redirects);
    }

    pub fn tombstone_redirects(&self) -> u64 {
        self.tombstone_redirects.load(Ordering::Relaxed)
    }

    pub fn ghost_closed(&self) {
        add(&self.ghosts_closed);
    }

    pub fn ssrc_clash(&self) {
        add(&self.ssrc_clashes);
    }

    pub fn ssrc_clashes(&self) -> u64 {
        self.ssrc_clashes.load(Ordering::Relaxed)
    }

    pub fn resync(&self, outcome: &'static str) {
        add(&self.resyncs[slot(&RESYNC_OUTCOMES, outcome)]);
    }

    pub fn resyncs(&self, outcome: &'static str) -> u64 {
        self.resyncs[slot(&RESYNC_OUTCOMES, outcome)].load(Ordering::Relaxed)
    }

    pub fn lagged(&self) -> u64 {
        self.lagging.load(Ordering::Relaxed)
    }

    pub fn snapshot_dropped(&self) {
        add(&self.snapshots_dropped);
    }

    pub fn snapshots_dropped(&self) -> u64 {
        self.snapshots_dropped.load(Ordering::Relaxed)
    }

    pub fn link_refused(&self, reason: LinkRefusal) {
        add(&self.link_refused[slot(&LinkRefusal::ALL, reason)]);
    }

    pub fn render(&self, gauges: &MigGauges, out: &mut Exposition) {
        let load = |counter: &AtomicU64| counter.load(Ordering::Relaxed);
        out.labelled(
            MIG_PARTICIPANTS_TOTAL,
            "counter",
            MODES.iter().enumerate().flat_map(|(mode_index, mode)| {
                MoveOutcome::ALL
                    .iter()
                    .enumerate()
                    .map(move |(outcome_index, outcome)| {
                        (
                            vec![("mode", *mode), ("outcome", outcome.label())],
                            load(&self.participants[mode_index][outcome_index]),
                        )
                    })
            }),
        );
        out.histograms(
            MIG_PHASE_SECONDS,
            PHASES
                .iter()
                .zip(&self.phases)
                .map(|(phase, histogram)| (vec![("phase", *phase)], histogram)),
        );
        out.histogram(MIG_OVERLAP_SECONDS, &self.overlap);
        out.histograms(
            MIG_CLIENT_GAP_MS,
            MEDIA
                .iter()
                .zip(&self.gaps)
                .map(|(media, histogram)| (vec![("media", *media)], histogram)),
        );
        labelled_counters(out, MIG_DAVE_TOTAL, "outcome", &DAVE_OUTCOMES, &self.dave);
        labelled_counters(
            out,
            MIG_HANDOFFS_TOTAL,
            "outcome",
            &HANDOFF_OUTCOMES,
            &self.handoffs,
        );
        labelled_counters(
            out,
            MIG_PROMOTIONS_TOTAL,
            "cause",
            &PROMOTION_CAUSES,
            &self.promotions,
        );
        out.counter(MIG_HOLDS_TOTAL, load(&self.holds));
        out.counter(MIG_LONG_HOLDS_TOTAL, load(&self.long_holds));
        out.counter(MIG_LAGGING_TOTAL, load(&self.lagging));
        out.labelled(
            MIG_ROOMS,
            "gauge",
            RoomRole::ALL.iter().map(|role| {
                let value = match role {
                    RoomRole::Home => gauges.rooms_home,
                    RoomRole::Satellite => gauges.rooms_satellite,
                    RoomRole::Preparing => gauges.rooms_preparing,
                };
                (vec![("role", role.wire_value())], value)
            }),
        );
        out.labelled(
            MIG_LINKS,
            "gauge",
            LinkState::ALL
                .iter()
                .zip(gauges.links)
                .map(|(state, value)| (vec![("state", state.wire_value())], value)),
        );
        out.labelled(
            MIG_LINK_BPS,
            "gauge",
            DIRECTIONS.iter().map(|direction| {
                let value = if *direction == "send" {
                    gauges.link_send_bps
                } else {
                    gauges.link_receive_bps
                };
                (vec![("direction", *direction)], value)
            }),
        );
        out.histogram(MIG_LINK_RTT_SECONDS, &self.link_rtt);
        out.family(MIG_LINK_LOSS_RATIO, "gauge");
        out.sample(
            MIG_LINK_LOSS_RATIO,
            &[],
            gauges.link_loss_permille.min(1_000) as f64 / 1_000.0,
        );
        out.counter(
            MIG_TOMBSTONE_REDIRECTS_TOTAL,
            load(&self.tombstone_redirects),
        );
        out.counter(MIG_GHOSTS_CLOSED_TOTAL, load(&self.ghosts_closed));
        out.counter(MIG_SSRC_CLASHES_TOTAL, load(&self.ssrc_clashes));
        labelled_counters(
            out,
            MIG_RESYNCS_TOTAL,
            "outcome",
            &RESYNC_OUTCOMES,
            &self.resyncs,
        );
        out.counter(MIG_SNAPSHOTS_DROPPED_TOTAL, load(&self.snapshots_dropped));
        out.labelled(
            MIG_LINK_REFUSED_TOTAL,
            "counter",
            LinkRefusal::ALL
                .iter()
                .zip(&self.link_refused)
                .map(|(reason, counter)| (vec![("reason", reason.label())], load(counter))),
        );
        out.labelled(
            MIG_RESERVATIONS,
            "gauge",
            RESERVATION_STATES.iter().map(|state| {
                let value = if *state == "held" {
                    gauges.reservations_held
                } else {
                    gauges.reservations_claimed
                };
                (vec![("state", *state)], value)
            }),
        );
        out.labelled(
            ADMIN_STATE,
            "gauge",
            AdminState::ALL.iter().map(|state| {
                (
                    vec![("state", state.wire_value())],
                    u64::from(gauges.admin_state == Some(*state)),
                )
            }),
        );
    }
}

fn labelled_counters(
    out: &mut Exposition,
    name: &'static str,
    label: &'static str,
    values: &[&'static str],
    counters: &[AtomicU64],
) {
    out.labelled(
        name,
        "counter",
        values
            .iter()
            .zip(counters)
            .map(|(value, counter)| (vec![(label, *value)], counter.load(Ordering::Relaxed))),
    );
}
