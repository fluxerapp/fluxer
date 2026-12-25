// SPDX-License-Identifier: AGPL-3.0-or-later

mod backend;
mod group;
#[cfg(feature = "dave-native")]
mod native;
mod remote;
mod thread;

pub use backend::{
    CommitOutcome, DaveBackend, DaveBackendFactory, DaveCipher, DaveCodec, IdentityHandle,
    MediaKind,
};
pub use group::{
    DAVE_FRAME_MARKER, DaveGroup, EnteredBy, GroupEvent, STREAM_PREVIEW_SECRET_BYTES,
    StreamPreviewSecret,
};
#[cfg(feature = "dave-native")]
pub use native::{NativeDaveBackend, NativeDaveFactory, NativeRemoteCipher};
pub use remote::{
    AppliedEffects, CipherUpdate, CipherUpdateSink, DaveEffects, DaveGroupHost, DaveJob,
    DaveJobKind, DaveRemoteCipher, DecodeError, EffectsError, GroupSnapshot,
    KEY_RATCHET_SECRET_BYTES, KeyRatchetSecret, OwnedDaveInbound, RemoteGroup,
};
pub use thread::{DaveHostThread, HostPoll};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DaveInbound<'a> {
    ExecuteTransition {
        transition_id: u16,
    },
    PrepareEpoch {
        transition_id: u16,
        epoch_id: u64,
        protocol_version: u16,
    },
    ExternalSenderPackage(&'a [u8]),
    Proposals(&'a [u8]),
    AnnounceCommit {
        transition_id: u16,
        commit: &'a [u8],
    },
    Welcome {
        transition_id: u16,
        welcome: &'a [u8],
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum DaveOutbound {
    KeyPackage(Vec<u8>),
    CommitWelcome(Vec<u8>),
    TransitionReady { transition_id: u16 },
    InvalidCommitWelcome { transition_id: u16 },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum GroupFailure {
    BackendUnavailable,
    MlsRejected,
    Reset,
}
