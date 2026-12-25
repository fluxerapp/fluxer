// SPDX-License-Identifier: AGPL-3.0-or-later

pub use fluxer_voice_protocol::stage::MediaProtection;
use fluxer_voice_protocol::stage::VOICE_STAGE_DAVE_PROTOCOL_VERSION;

use super::types::PublishError;
use crate::dave::{DaveBackend, DaveBackendFactory};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DescribedVersion {
    Supported,
    Unsupported,
    Downgrade,
}

#[must_use]
pub const fn described_version(protection: MediaProtection, version: u16) -> DescribedVersion {
    if protection.accepts_dave_protocol_version(version) {
        return DescribedVersion::Supported;
    }
    let end_to_end = version != VOICE_STAGE_DAVE_PROTOCOL_VERSION;
    match protection {
        MediaProtection::Dave if end_to_end => DescribedVersion::Unsupported,
        MediaProtection::Dave | MediaProtection::Transport => DescribedVersion::Downgrade,
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct TransportFactory;

impl DaveBackendFactory for TransportFactory {
    fn create(&mut self) -> Option<Box<dyn DaveBackend>> {
        panic!("a transport protected session never builds a DAVE group");
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PublishGate {
    receive_only: bool,
    generation: u64,
}

impl PublishGate {
    #[must_use]
    pub const fn new(receive_only: bool, generation: u64) -> Self {
        Self {
            receive_only,
            generation,
        }
    }

    #[must_use]
    pub const fn receive_only(&self) -> bool {
        self.receive_only
    }

    #[must_use]
    pub const fn generation(&self) -> u64 {
        self.generation
    }

    pub fn apply(&mut self, receive_only: bool, generation: u64) -> Result<bool, PublishError> {
        if generation <= self.generation {
            return Err(PublishError::StaleGeneration {
                generation,
                held: self.generation,
            });
        }
        let changed = self.receive_only != receive_only;
        self.generation = generation;
        self.receive_only = receive_only;
        assert!(self.generation == generation);
        assert!(self.receive_only == receive_only);
        Ok(changed)
    }
}
