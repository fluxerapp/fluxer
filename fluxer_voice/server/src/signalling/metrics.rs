// SPDX-License-Identifier: AGPL-3.0-or-later

use std::array;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Duration;

use fluxer_voice_protocol::signalling::VoiceCloseCode;

use crate::metrics::{DirectMetrics, Exposition, Histogram, add, slot};
use crate::signalling::client_class::ClientClass;
use crate::signalling::session::{Close, reason};

pub const REPLAY_EVICTIONS_TOTAL: &str = "fluxer_voice_replay_evictions_total";
pub const IDENTIFY_TOTAL: &str = "fluxer_voice_identify_total";
pub const RESUME_TOTAL: &str = "fluxer_voice_resume_total";
pub const CLOSE_TOTAL: &str = "fluxer_voice_close_total";
pub const MEDIA_UNREACHABLE_TOTAL: &str = "fluxer_voice_media_unreachable_total";
pub const NO_ROUTE_TOTAL: &str = "fluxer_voice_no_route_total";
pub const TIME_TO_FIRST_MEDIA_SECONDS: &str = "fluxer_voice_time_to_first_media_seconds";
pub const ROOM_FULL_TOTAL: &str = "fluxer_voice_room_full_total";

const CLASSES: usize = ClientClass::ALL.len();
const OUTCOMES: usize = JoinOutcome::ALL.len();
const CLOSE_CODES: usize = VoiceCloseCode::ALL.len();
const CLOSE_SLOTS: usize = CLOSE_CODES + 1;
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RoomFullReason {
    RoomHardMax,
    NodeSessions,
}

impl RoomFullReason {
    pub const ALL: [Self; 2] = [Self::RoomHardMax, Self::NodeSessions];

    pub const fn label(self) -> &'static str {
        match self {
            Self::RoomHardMax => "room_hard_max",
            Self::NodeSessions => "node_sessions",
        }
    }

    pub fn of(close: &Close) -> Option<Self> {
        let code = VoiceCloseCode::from_value(close.code)?;
        match (code, close.reason.as_str()) {
            (VoiceCloseCode::SessionNoLongerValid, reason::ROOM_FULL) => Some(Self::RoomHardMax),
            (VoiceCloseCode::VoiceServerCrashed, reason::NODE_FULL) => Some(Self::NodeSessions),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum JoinOutcome {
    Ok,
    Refused,
    Draining,
    Full,
    Unavailable,
    Abandoned,
    Failed,
}

impl JoinOutcome {
    pub const ALL: [Self; 7] = [
        Self::Ok,
        Self::Refused,
        Self::Draining,
        Self::Full,
        Self::Unavailable,
        Self::Abandoned,
        Self::Failed,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::Ok => "ok",
            Self::Refused => "refused",
            Self::Draining => "draining",
            Self::Full => "full",
            Self::Unavailable => "unavailable",
            Self::Abandoned => "abandoned",
            Self::Failed => "failed",
        }
    }

    pub fn closed(close: &Close) -> Self {
        let refused = [
            VoiceCloseCode::AuthenticationFailed,
            VoiceCloseCode::AlreadyAuthenticated,
            VoiceCloseCode::SessionNoLongerValid,
            VoiceCloseCode::ServerNotFound,
        ];
        if close.reason == reason::SERVER_DRAINING {
            Self::Draining
        } else if RoomFullReason::of(close).is_some() {
            Self::Full
        } else if close.reason == reason::SERVER_UNAVAILABLE {
            Self::Unavailable
        } else if VoiceCloseCode::from_value(close.code).is_some_and(|code| refused.contains(&code))
        {
            Self::Refused
        } else {
            Self::Failed
        }
    }
}

#[derive(Debug)]
pub struct SignallingMetrics {
    replay_evictions: AtomicU64,
    identify: [[AtomicU64; CLASSES]; OUTCOMES],
    resume: [AtomicU64; OUTCOMES],
    closes: [AtomicU64; CLOSE_SLOTS],
    room_full: [AtomicU64; RoomFullReason::ALL.len()],
    media_unreachable: [AtomicU64; CLASSES],
    no_route: [AtomicU64; CLASSES],
    time_to_first_media: [Histogram; CLASSES],
    pub direct: DirectMetrics,
}

impl Default for SignallingMetrics {
    fn default() -> Self {
        Self {
            replay_evictions: AtomicU64::new(0),
            identify: Default::default(),
            resume: Default::default(),
            closes: Default::default(),
            room_full: Default::default(),
            media_unreachable: Default::default(),
            no_route: Default::default(),
            time_to_first_media: array::from_fn(|_| Histogram::seconds()),
            direct: DirectMetrics::default(),
        }
    }
}

impl SignallingMetrics {
    pub fn record_replay_evictions(&self, frames: u64) {
        if frames > 0 {
            self.replay_evictions.fetch_add(frames, Ordering::Relaxed);
        }
    }

    pub fn replay_evictions(&self) -> u64 {
        self.replay_evictions.load(Ordering::Relaxed)
    }

    pub fn counters(&self) -> [(&'static str, u64); 1] {
        [(REPLAY_EVICTIONS_TOTAL, self.replay_evictions())]
    }

    pub fn identify(&self, outcome: JoinOutcome, class: ClientClass) {
        add(&self.identify[slot(&JoinOutcome::ALL, outcome)][slot(&ClientClass::ALL, class)]);
    }

    pub fn identified(&self, outcome: JoinOutcome, class: ClientClass) -> u64 {
        self.identify[slot(&JoinOutcome::ALL, outcome)][slot(&ClientClass::ALL, class)]
            .load(Ordering::Relaxed)
    }

    pub fn resume(&self, outcome: JoinOutcome) {
        add(&self.resume[slot(&JoinOutcome::ALL, outcome)]);
    }

    pub fn resumed(&self, outcome: JoinOutcome) -> u64 {
        self.resume[slot(&JoinOutcome::ALL, outcome)].load(Ordering::Relaxed)
    }

    pub fn close(&self, close: &Close) {
        add(&self.closes[close_slot(close.code)]);
        if let Some(reason) = RoomFullReason::of(close) {
            add(&self.room_full[slot(&RoomFullReason::ALL, reason)]);
        }
    }

    pub fn room_full(&self, reason: RoomFullReason) -> u64 {
        self.room_full[slot(&RoomFullReason::ALL, reason)].load(Ordering::Relaxed)
    }

    pub fn closed(&self, code: u16) -> u64 {
        self.closes[close_slot(code)].load(Ordering::Relaxed)
    }

    pub fn media_unreachable(&self, class: ClientClass) {
        add(&self.media_unreachable[slot(&ClientClass::ALL, class)]);
    }

    pub fn unreachable(&self, class: ClientClass) -> u64 {
        self.media_unreachable[slot(&ClientClass::ALL, class)].load(Ordering::Relaxed)
    }

    pub fn no_route(&self, class: ClientClass) {
        add(&self.no_route[slot(&ClientClass::ALL, class)]);
    }

    pub fn no_routes(&self, class: ClientClass) -> u64 {
        self.no_route[slot(&ClientClass::ALL, class)].load(Ordering::Relaxed)
    }

    pub fn first_media(&self, class: ClientClass, after: Duration) {
        self.time_to_first_media[slot(&ClientClass::ALL, class)].observe(after.as_secs_f64());
    }

    pub fn render(&self, out: &mut Exposition) {
        for (name, value) in self.counters() {
            out.counter(name, value);
        }
        out.labelled(
            IDENTIFY_TOTAL,
            "counter",
            JoinOutcome::ALL.iter().flat_map(|outcome| {
                ClientClass::ALL.iter().map(move |class| {
                    (
                        vec![
                            ("outcome", outcome.label()),
                            ("client_class", class.label()),
                        ],
                        self.identified(*outcome, *class),
                    )
                })
            }),
        );
        out.labelled(
            RESUME_TOTAL,
            "counter",
            JoinOutcome::ALL
                .iter()
                .map(|outcome| (vec![("outcome", outcome.label())], self.resumed(*outcome))),
        );
        out.family(CLOSE_TOTAL, "counter");
        for (index, count) in self.closes.iter().enumerate() {
            let code = close_label(index);
            out.sample(
                CLOSE_TOTAL,
                &[("code", code.as_str())],
                count.load(Ordering::Relaxed),
            );
        }
        out.labelled(
            ROOM_FULL_TOTAL,
            "counter",
            RoomFullReason::ALL
                .iter()
                .map(|reason| (vec![("reason", reason.label())], self.room_full(*reason))),
        );
        out.labelled(
            MEDIA_UNREACHABLE_TOTAL,
            "counter",
            ClientClass::ALL.iter().map(|class| {
                (
                    vec![("client_class", class.label())],
                    self.unreachable(*class),
                )
            }),
        );
        out.labelled(
            NO_ROUTE_TOTAL,
            "counter",
            ClientClass::ALL.iter().map(|class| {
                (
                    vec![("client_class", class.label())],
                    self.no_routes(*class),
                )
            }),
        );
        out.histograms(
            TIME_TO_FIRST_MEDIA_SECONDS,
            ClientClass::ALL
                .iter()
                .zip(&self.time_to_first_media)
                .map(|(class, histogram)| (vec![("client_class", class.label())], histogram)),
        );
        self.direct.render(out);
    }
}

fn close_label(slot: usize) -> String {
    VoiceCloseCode::ALL
        .get(slot)
        .map_or_else(|| "other".to_owned(), |code| code.value().to_string())
}

fn close_slot(code: u16) -> usize {
    VoiceCloseCode::ALL
        .iter()
        .position(|known| known.value() == code)
        .unwrap_or(CLOSE_CODES)
}
