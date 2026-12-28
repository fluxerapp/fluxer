// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::time::Duration;

use fluxer_voice_protocol::direct::{
    VOICE_DIRECT_CONSENT_PER_SECOND_MAX, VOICE_DIRECT_LINKS_MAX,
    VOICE_DIRECT_REMOTE_CANDIDATES_MAX, VOICE_DIRECT_STATUS_PER_SECOND_MAX,
};
use fluxer_voice_protocol::qos::VOICE_MEDIA_LIMITS_ACKS_PER_SECOND_MAX;
use tokio::time::Instant;

use crate::channel::qos::RECEIVE_REPORTS_PER_SECOND_MAX;

pub const OP_RATE_LIMIT: u32 = 200;
pub const SESSION_UPDATE_RATE_LIMIT: u32 = 2;
pub const RATE_WINDOW: Duration = Duration::from_millis(1_000);
pub const TELEMETRY_BURST_SECONDS: u32 = 2;
pub const TELEMETRY_ROOM_SLACK_SECONDS: u32 = 1;
pub const TELEMETRY_ABUSE_FACTOR: u32 = 4;
pub const TELEMETRY_ABUSE_WINDOWS: u32 = 3;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Admission {
    Admitted,
    Limited,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct Window {
    start: Option<Instant>,
    count: u32,
}

impl Window {
    fn admit(&mut self, limit: u32, now: Instant) -> Admission {
        match self.start {
            Some(start) if now.duration_since(start) < RATE_WINDOW => {
                let count = self.count + 1;
                if count > limit {
                    self.count = limit + 1;
                    Admission::Limited
                } else {
                    self.count = count;
                    Admission::Admitted
                }
            }
            _ => {
                self.start = Some(now);
                self.count = 1;
                Admission::Admitted
            }
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TelemetryCap {
    interval: Duration,
    tolerance: Duration,
}

impl TelemetryCap {
    const fn new(per_second: u32, burst: u32) -> Self {
        let interval = match RATE_WINDOW.checked_div(per_second) {
            Some(interval) => interval,
            None => RATE_WINDOW,
        };
        Self {
            interval,
            tolerance: interval.saturating_mul(burst.saturating_sub(1)),
        }
    }

    pub const fn session(per_second: u32) -> Self {
        Self::new(per_second, per_second * TELEMETRY_BURST_SECONDS)
    }

    pub const fn room(per_second: u32) -> Self {
        Self::new(
            per_second,
            per_second * (TELEMETRY_BURST_SECONDS + TELEMETRY_ROOM_SLACK_SECONDS),
        )
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Cadence {
    theoretical: Option<Instant>,
}

impl Cadence {
    pub fn admit(&mut self, cap: TelemetryCap, now: Instant) -> Admission {
        let theoretical = self
            .theoretical
            .map_or(now, |theoretical| theoretical.max(now));
        if theoretical.duration_since(now) > cap.tolerance {
            return Admission::Limited;
        }
        self.theoretical = Some(theoretical + cap.interval);
        Admission::Admitted
    }

    fn due(&self, cap: TelemetryCap) -> Option<Instant> {
        self.theoretical.map(|theoretical| {
            theoretical
                .checked_sub(cap.tolerance)
                .unwrap_or(theoretical)
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TelemetryKind {
    MediaLimitsAck,
    MediaReceiveReport,
}

impl TelemetryKind {
    pub const ALL: [Self; 2] = [Self::MediaLimitsAck, Self::MediaReceiveReport];

    pub const fn label(self) -> &'static str {
        match self {
            Self::MediaLimitsAck => "media_limits_ack",
            Self::MediaReceiveReport => "media_receive_report",
        }
    }

    pub const fn per_second(self) -> u32 {
        match self {
            Self::MediaLimitsAck => VOICE_MEDIA_LIMITS_ACKS_PER_SECOND_MAX,
            Self::MediaReceiveReport => RECEIVE_REPORTS_PER_SECOND_MAX,
        }
    }

    pub const fn index(self) -> usize {
        self as usize
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Telemetry {
    Forward,
    Hold,
    Abusive,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct TelemetryLimit {
    cadence: Cadence,
    abuse: Window,
    flooded: bool,
    strikes: u32,
}

impl TelemetryLimit {
    fn admit(&mut self, per_second: u32, now: Instant) -> Telemetry {
        if self.strike(per_second * TELEMETRY_ABUSE_FACTOR, now) >= TELEMETRY_ABUSE_WINDOWS {
            return Telemetry::Abusive;
        }
        match self.cadence.admit(TelemetryCap::session(per_second), now) {
            Admission::Admitted => Telemetry::Forward,
            Admission::Limited => Telemetry::Hold,
        }
    }

    fn strike(&mut self, limit: u32, now: Instant) -> u32 {
        if let Some(start) = self.abuse.start {
            let elapsed = now.duration_since(start);
            if elapsed >= RATE_WINDOW {
                if !self.flooded || elapsed >= RATE_WINDOW * 2 {
                    self.strikes = 0;
                }
                self.flooded = false;
            }
        }
        if self.abuse.admit(limit, now) == Admission::Limited && !self.flooded {
            self.flooded = true;
            self.strikes = self.strikes.saturating_add(1);
        }
        self.strikes
    }
}

pub const DIRECT_RELAY_PER_SECOND_MAX: u32 = 2 * VOICE_DIRECT_REMOTE_CANDIDATES_MAX as u32;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DirectKind {
    Relay,
    Status,
    Consent,
}

impl DirectKind {
    pub const ALL: [Self; 3] = [Self::Relay, Self::Status, Self::Consent];

    pub const fn per_second(self) -> u32 {
        match self {
            Self::Relay => DIRECT_RELAY_PER_SECOND_MAX,
            Self::Status => VOICE_DIRECT_STATUS_PER_SECOND_MAX * VOICE_DIRECT_LINKS_MAX as u32,
            Self::Consent => VOICE_DIRECT_CONSENT_PER_SECOND_MAX,
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct SessionRate {
    incoming: Window,
    session_update: Window,
    telemetry: [TelemetryLimit; TelemetryKind::ALL.len()],
    direct: [Window; DirectKind::ALL.len()],
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct DirectStatusRate {
    links: VecDeque<(String, Window)>,
}

impl DirectStatusRate {
    pub fn admit(&mut self, direct_id: &str, now: Instant) -> Admission {
        if let Some((_, window)) = self.links.iter_mut().find(|(id, _)| id == direct_id) {
            return window.admit(VOICE_DIRECT_STATUS_PER_SECOND_MAX, now);
        }
        if self.links.len() > VOICE_DIRECT_LINKS_MAX {
            self.links.pop_front();
        }
        let mut window = Window::default();
        let admission = window.admit(VOICE_DIRECT_STATUS_PER_SECOND_MAX, now);
        self.links.push_back((direct_id.to_owned(), window));
        admission
    }
}

impl SessionRate {
    pub fn admit_incoming(&mut self, now: Instant) -> Admission {
        self.incoming.admit(OP_RATE_LIMIT, now)
    }

    pub fn admit_session_update(&mut self, now: Instant) -> Admission {
        self.session_update.admit(SESSION_UPDATE_RATE_LIMIT, now)
    }

    pub fn admit_direct(&mut self, kind: DirectKind, now: Instant) -> Admission {
        self.direct[kind as usize].admit(kind.per_second(), now)
    }

    pub fn admit_telemetry(&mut self, kind: TelemetryKind, now: Instant) -> Telemetry {
        self.telemetry[kind.index()].admit(kind.per_second(), now)
    }

    pub fn release_telemetry(&mut self, kind: TelemetryKind, now: Instant) -> bool {
        self.telemetry[kind.index()]
            .cadence
            .admit(TelemetryCap::session(kind.per_second()), now)
            == Admission::Admitted
    }

    pub fn telemetry_due(&self, kind: TelemetryKind) -> Option<Instant> {
        self.telemetry[kind.index()]
            .cadence
            .due(TelemetryCap::session(kind.per_second()))
    }
}
