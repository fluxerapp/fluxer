// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod auth;
pub mod budget;
pub mod clock;
pub mod config;
pub mod entropy;
pub mod http;
pub mod limits;
pub mod metrics;
pub mod migrate;
pub mod probe;
pub mod qos;
pub mod release;
pub mod sfu;

pub mod channel;

pub mod control {
    pub mod events;
    pub mod http;
    pub mod migrate;
    pub mod outbox;
    pub mod pending;
    pub mod qos;
    pub mod revocation;
    pub mod stage;
    pub mod view;
}

pub mod dave {
    pub mod host;
    pub mod join_wave;
    pub mod metrics;
    pub mod pacing;
    pub mod session;
}

pub mod drain;
pub mod early_media;
pub mod signalling;
pub mod stage;
pub mod tls_readiness;

pub const VERSION: &str = release::VERSION;
