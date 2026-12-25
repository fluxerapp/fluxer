// SPDX-License-Identifier: AGPL-3.0-or-later

use serde::{Deserialize, Serialize};

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum QosMode {
    Off,
    Observe,
    Hint,
    Enforce,
}

impl QosMode {
    pub const ALL: [Self; 4] = [Self::Off, Self::Observe, Self::Hint, Self::Enforce];

    pub fn label(self) -> &'static str {
        match self {
            Self::Off => "off",
            Self::Observe => "observe",
            Self::Hint => "hint",
            Self::Enforce => "enforce",
        }
    }

    pub fn parse(value: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|mode| mode.label() == value)
    }

    pub fn from_protocol(mode: fluxer_voice_protocol::qos::QosMode) -> Self {
        use fluxer_voice_protocol::qos::QosMode as Wire;
        match mode {
            Wire::Off => Self::Off,
            Wire::Observe => Self::Observe,
            Wire::Hint => Self::Hint,
            Wire::Enforce => Self::Enforce,
        }
    }

    pub fn to_protocol(self) -> fluxer_voice_protocol::qos::QosMode {
        use fluxer_voice_protocol::qos::QosMode as Wire;
        match self {
            Self::Off => Wire::Off,
            Self::Observe => Wire::Observe,
            Self::Hint => Wire::Hint,
            Self::Enforce => Wire::Enforce,
        }
    }

    pub fn parsed(self) -> bool {
        self != Self::Off
    }

    pub fn applies_grants(self) -> bool {
        self >= Self::Hint
    }

    pub fn orders_contention(self) -> bool {
        self >= Self::Hint
    }

    pub fn applies(self, level: Level) -> bool {
        match self {
            Self::Off | Self::Observe => false,
            Self::Hint => level <= Level::Shed,
            Self::Enforce => true,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Level {
    Inform,
    Pace,
    Shed,
    Thin,
    Police,
    Pause,
    Revoke,
    Disconnect,
}

impl Level {
    pub const ALL: [Self; 8] = [
        Self::Inform,
        Self::Pace,
        Self::Shed,
        Self::Thin,
        Self::Police,
        Self::Pause,
        Self::Revoke,
        Self::Disconnect,
    ];

    pub fn label(self) -> &'static str {
        match self {
            Self::Inform => "l0_inform",
            Self::Pace => "l1_pace",
            Self::Shed => "l2_shed",
            Self::Thin => "l3_thin",
            Self::Police => "l4_police",
            Self::Pause => "l5_pause",
            Self::Revoke => "l6_revoke",
            Self::Disconnect => "l7_disconnect",
        }
    }

    pub fn index(self) -> u8 {
        self as u8
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum FrozenBy {
    Local,
    Node,
}

impl FrozenBy {
    pub fn label(self) -> &'static str {
        match self {
            Self::Local => "local",
            Self::Node => "node",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ModeInputs {
    pub env: QosMode,
    pub node: Option<QosMode>,
    pub room: Option<QosMode>,
    pub session: Option<QosMode>,
}

impl ModeInputs {
    pub fn ceiling(self) -> QosMode {
        self.node.map_or(self.env, |node| node.min(self.env))
    }

    pub fn effective(self) -> QosMode {
        let ceiling = self.ceiling();
        let default = self.session.or(self.room).unwrap_or(ceiling);
        ceiling.min(default)
    }
}
