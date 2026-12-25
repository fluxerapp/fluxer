// SPDX-License-Identifier: AGPL-3.0-or-later

use super::priority::PriorityPath;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RealtimeBroker {
    RtKit,
    Portal,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BrokerBus {
    System,
    Session,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BrokerEndpoint {
    pub bus: BrokerBus,
    pub destination: &'static str,
    pub path: &'static str,
    pub interface: &'static str,
}

impl RealtimeBroker {
    pub const fn endpoint(self) -> BrokerEndpoint {
        match self {
            Self::RtKit => BrokerEndpoint {
                bus: BrokerBus::System,
                destination: "org.freedesktop.RealtimeKit1",
                path: "/org/freedesktop/RealtimeKit1",
                interface: "org.freedesktop.RealtimeKit1",
            },
            Self::Portal => BrokerEndpoint {
                bus: BrokerBus::Session,
                destination: "org.freedesktop.portal.Desktop",
                path: "/org/freedesktop/portal/desktop",
                interface: "org.freedesktop.portal.Realtime",
            },
        }
    }

    pub const fn realtime_path(self) -> PriorityPath {
        match self {
            Self::RtKit => PriorityPath::RtKit,
            Self::Portal => PriorityPath::Portal,
        }
    }

    pub const fn nice_path(self) -> PriorityPath {
        match self {
            Self::RtKit => PriorityPath::RtKitNice,
            Self::Portal => PriorityPath::PortalNice,
        }
    }
}

pub const fn broker_candidates(in_flatpak: bool) -> &'static [RealtimeBroker] {
    if in_flatpak {
        &[RealtimeBroker::Portal]
    } else {
        &[RealtimeBroker::RtKit, RealtimeBroker::Portal]
    }
}

pub fn select_broker<T>(
    in_flatpak: bool,
    mut connect: impl FnMut(RealtimeBroker) -> Option<T>,
) -> Option<(RealtimeBroker, T)> {
    broker_candidates(in_flatpak)
        .iter()
        .find_map(|&broker| connect(broker).map(|client| (broker, client)))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BrokerLimits {
    pub max_realtime_priority: u32,
    pub rttime_usec_max: u64,
    pub min_nice_level: Option<i32>,
}

impl BrokerLimits {
    pub fn from_properties(
        max_realtime_priority: Option<i32>,
        rttime_usec_max: Option<i64>,
        min_nice_level: Option<i32>,
    ) -> Option<Self> {
        let max_realtime_priority = max_realtime_priority
            .and_then(|value| u32::try_from(value).ok())
            .unwrap_or(0);
        let rttime_usec_max = rttime_usec_max
            .and_then(|value| u64::try_from(value).ok())
            .unwrap_or(0);
        let limits = Self {
            max_realtime_priority,
            rttime_usec_max,
            min_nice_level,
        };
        (limits.grants_realtime() || limits.min_nice_level.is_some()).then_some(limits)
    }

    pub const fn grants_realtime(&self) -> bool {
        self.max_realtime_priority > 0 && self.rttime_usec_max > 0
    }

    pub fn rttime_limit(&self, prior_hard_limit: u64) -> u64 {
        assert!(self.rttime_usec_max > 0);
        prior_hard_limit.min(self.rttime_usec_max)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BrokerRequest {
    Realtime {
        process: u64,
        thread: u64,
        priority: u32,
    },
    HighPriority {
        process: u64,
        thread: u64,
        nice: i32,
    },
}

impl BrokerRequest {
    pub const fn method(self) -> &'static str {
        match self {
            Self::Realtime { .. } => "MakeThreadRealtimeWithPID",
            Self::HighPriority { .. } => "MakeThreadHighPriorityWithPID",
        }
    }
}

pub fn realtime_request(
    process: u64,
    thread: u64,
    requested_priority: u32,
    limits: &BrokerLimits,
) -> Option<BrokerRequest> {
    if process == 0 || thread == 0 || requested_priority == 0 || !limits.grants_realtime() {
        return None;
    }
    Some(BrokerRequest::Realtime {
        process,
        thread,
        priority: requested_priority.min(limits.max_realtime_priority),
    })
}

pub fn high_priority_request(
    process: u64,
    thread: u64,
    target_nice: i32,
    current_nice: i32,
    limits: &BrokerLimits,
) -> Option<BrokerRequest> {
    if process == 0 || thread == 0 {
        return None;
    }
    let nice = target_nice.max(limits.min_nice_level?);
    if nice >= current_nice {
        return None;
    }
    Some(BrokerRequest::HighPriority {
        process,
        thread,
        nice,
    })
}
