// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_dave::transition::{
    AcceptedPayloadDecision, AcceptedPayloadKind, AcceptedPayloadPlan, DaveControlReducer,
    ExecuteDecision, PrepareContext, PrepareDecision, PrepareKeyPackageAction, ProposalDecision,
    TransitionOutput,
};

use fluxer_voice_protocol::video_rtp::av1::{
    av1_frame_with_last_obu_size, av1_frame_without_last_obu_size,
};

use zeroize::Zeroizing;

use super::remote::GroupSnapshot;
use super::{
    CommitOutcome, DaveBackend, DaveCipher, DaveCodec, DaveInbound, DaveOutbound, GroupFailure,
    IdentityHandle, MediaKind,
};
use crate::session::{CONNECTION_SSRCS_MAX, MediaError};

pub const DAVE_FRAME_MARKER: [u8; 2] = [0xFA, 0xFA];

pub const STREAM_PREVIEW_SECRET_BYTES: usize = 48;

const STREAM_PREVIEW_EXPORT_BYTES: usize = 8 + STREAM_PREVIEW_SECRET_BYTES;

#[derive(Clone, PartialEq, Eq)]
pub struct StreamPreviewSecret {
    pub epoch: u64,
    pub secret: Zeroizing<Vec<u8>>,
    pub members_added: bool,
}

impl StreamPreviewSecret {
    #[must_use]
    pub fn from_export(export: &[u8]) -> Option<Self> {
        if export.len() != STREAM_PREVIEW_EXPORT_BYTES {
            return None;
        }
        let (epoch, secret) = export.split_at(8);
        let epoch = u64::from_le_bytes(epoch.try_into().ok()?);
        Some(Self {
            epoch,
            secret: Zeroizing::new(secret.to_vec()),
            members_added: false,
        })
    }
}

impl std::fmt::Debug for StreamPreviewSecret {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("StreamPreviewSecret")
            .field("epoch", &self.epoch)
            .field("members_added", &self.members_added)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum GroupEvent {
    Outbound(DaveOutbound),
    Keyed,
    Failed(GroupFailure),
    EpochAuthenticator(Vec<u8>),
    StreamPreviewSecret(StreamPreviewSecret),
    MembersChanged,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum AcceptedPayload<'a> {
    Commit(&'a [u8]),
    Welcome(&'a [u8]),
}

impl AcceptedPayload<'_> {
    fn kind(self) -> AcceptedPayloadKind {
        match self {
            Self::Commit(_) => AcceptedPayloadKind::AnnounceCommit,
            Self::Welcome(_) => AcceptedPayloadKind::Welcome,
        }
    }

    fn bytes(&self) -> &[u8] {
        match self {
            Self::Commit(bytes) | Self::Welcome(bytes) => bytes,
        }
    }
}

pub struct DaveGroup {
    group_id: Option<u64>,
    self_user_id: u64,
    identity: IdentityHandle,
    backend: Box<dyn DaveBackend>,
    control: DaveControlReducer,
    external_sender: Option<Vec<u8>>,
    initialized: bool,
    sender_applied: bool,
    early_pending: bool,
    has_group: bool,
    keyed: bool,
    recovering: bool,
    authenticator: Vec<u8>,
    epoch: u64,
    entered_by: Option<EnteredBy>,
    protocol_version: u16,
    epochs_entered: u64,
    scratch: Vec<u8>,
    members: Vec<u64>,
    members_scratch: Vec<u64>,
    frames: FrameProtection,
}

struct Refused;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EnteredBy {
    pub transition_id: u16,
    pub from_epoch: u64,
}

pub(crate) struct FrameProtection {
    codecs: Vec<(u32, DaveCodec)>,
    sealed: Vec<u8>,
    received: Vec<u8>,
    opened: Vec<u8>,
}

impl FrameProtection {
    pub(crate) fn new() -> Self {
        Self {
            codecs: Vec::with_capacity(CONNECTION_SSRCS_MAX),
            sealed: Vec::new(),
            received: Vec::new(),
            opened: Vec::new(),
        }
    }

    pub(crate) fn clear(&mut self) {
        self.codecs.clear();
        self.sealed.clear();
        self.opened.clear();
    }

    pub(crate) fn seal(
        &mut self,
        cipher: &mut dyn DaveCipher,
        media: MediaKind,
        ssrc: u32,
        codec: DaveCodec,
        frame: &[u8],
    ) -> Result<&[u8], MediaError> {
        if frame.is_empty() {
            return Err(MediaError::ProtectionFailed);
        }
        self.assign_codec(cipher, ssrc, codec)?;
        self.sealed.clear();
        if !cipher.encrypt(media, ssrc, codec, frame, &mut self.sealed) {
            self.sealed.clear();
            return Err(MediaError::ProtectionFailed);
        }
        if self.sealed.is_empty() {
            return Err(MediaError::ProtectionFailed);
        }
        Ok(&self.sealed)
    }

    pub(crate) fn open(
        &mut self,
        cipher: &mut dyn DaveCipher,
        user_id: u64,
        codec: DaveCodec,
        frame: &[u8],
    ) -> Option<&[u8]> {
        if !frame.ends_with(&DAVE_FRAME_MARKER) {
            return None;
        }
        let av1 = codec == DaveCodec::Av1;
        let frame = if av1 {
            if !av1_frame_without_last_obu_size(frame, &mut self.received) {
                return None;
            }
            self.received.as_slice()
        } else {
            frame
        };
        self.opened.clear();
        let opened = cipher.decrypt(user_id, codec.media(), frame, &mut self.opened)
            && !self.opened.is_empty()
            && (!av1 || av1_frame_with_last_obu_size(&mut self.opened));
        if !opened {
            self.opened.clear();
            return None;
        }
        Some(&self.opened)
    }

    pub(crate) fn swap_opened(&mut self, spare: Vec<u8>) -> Vec<u8> {
        std::mem::replace(&mut self.opened, spare)
    }

    fn assign_codec(
        &mut self,
        cipher: &mut dyn DaveCipher,
        ssrc: u32,
        codec: DaveCodec,
    ) -> Result<(), MediaError> {
        if let Some(entry) = self.codecs.iter_mut().find(|(known, _)| *known == ssrc) {
            if entry.1 != codec {
                cipher.assign_ssrc_codec(ssrc, codec);
                entry.1 = codec;
            }
            return Ok(());
        }
        if self.codecs.len() >= CONNECTION_SSRCS_MAX {
            return Err(MediaError::ProtectionFailed);
        }
        cipher.assign_ssrc_codec(ssrc, codec);
        self.codecs.push((ssrc, codec));
        assert!(self.codecs.len() <= CONNECTION_SSRCS_MAX);
        Ok(())
    }
}

impl DaveGroup {
    #[must_use]
    pub fn new(self_user_id: u64, identity: IdentityHandle, backend: Box<dyn DaveBackend>) -> Self {
        assert!(self_user_id != 0);
        Self {
            group_id: None,
            self_user_id,
            identity,
            backend,
            control: DaveControlReducer::new(),
            external_sender: None,
            initialized: false,
            sender_applied: false,
            early_pending: false,
            has_group: false,
            keyed: false,
            recovering: false,
            authenticator: Vec::new(),
            epoch: 0,
            entered_by: None,
            protocol_version: 0,
            epochs_entered: 0,
            scratch: Vec::new(),
            members: Vec::new(),
            members_scratch: Vec::new(),
            frames: FrameProtection::new(),
        }
    }

    pub fn set_call_group_id(&mut self, group_id: u64) -> bool {
        if group_id == 0 {
            return false;
        }
        match self.group_id {
            Some(held) => held == group_id,
            None => {
                self.group_id = Some(group_id);
                true
            }
        }
    }

    pub fn send_early_key_package(
        &mut self,
        protocol_version: u16,
        events: &mut Vec<GroupEvent>,
    ) -> bool {
        let Some(group_id) = self.group_id else {
            return false;
        };
        if self.initialized
            || self.control.prepared_context().is_some()
            || protocol_version != self.backend.protocol_version()
        {
            return false;
        }
        let self_user_id = self.self_user_id.to_string();
        if !self
            .backend
            .init(protocol_version, group_id, &self_user_id, self.identity)
        {
            return false;
        }
        self.initialized = true;
        self.apply_external_sender();
        let recorded = self.generated_key_package().filter(|bytes| {
            self.control
                .record_early_key_package(group_id, protocol_version, bytes)
                .is_ok()
        });
        let Some(key_package) = recorded else {
            self.reset_platform();
            return false;
        };
        self.early_pending = true;
        events.push(GroupEvent::Outbound(DaveOutbound::KeyPackage(key_package)));
        true
    }

    #[must_use]
    pub fn is_keyed(&self) -> bool {
        self.keyed
    }

    #[must_use]
    pub fn can_open(&self) -> bool {
        self.has_group
    }

    #[must_use]
    pub fn epoch(&self) -> u64 {
        self.epoch
    }

    #[must_use]
    pub fn matches_epoch(&self, epoch: u64, transition_id: u16) -> bool {
        self.snapshot().matches_epoch(epoch, transition_id)
    }

    #[must_use]
    pub fn snapshot(&self) -> GroupSnapshot {
        GroupSnapshot {
            keyed: self.keyed,
            has_group: self.has_group,
            epoch: self.epoch,
            protocol_version: self.protocol_version,
            epochs_entered: self.epochs_entered,
            entered_by: self.entered_by,
            prepared: self
                .control
                .prepared_context()
                .map(|context| (context.transition_id, context.epoch_id)),
        }
    }

    #[must_use]
    pub fn protocol_version(&self) -> u16 {
        self.protocol_version
    }

    #[must_use]
    pub fn epochs_entered(&self) -> u64 {
        self.epochs_entered
    }

    #[must_use]
    pub fn external_sender(&self) -> Option<&[u8]> {
        self.external_sender.as_deref()
    }

    pub fn stop(&mut self) {
        self.reset_platform();
        self.control.reset();
    }

    pub fn send_ratchet_refused(&mut self, recover: Option<u16>, events: &mut Vec<GroupEvent>) {
        let _always_handled = match recover {
            Some(transition_id) => self.recover(transition_id, events),
            None => self.fail(events),
        };
    }

    pub fn peer_public_key(&self, user_id: u64, out: &mut Vec<u8>) -> bool {
        out.clear();
        self.has_group && self.backend.peer_public_key(user_id, out) && !out.is_empty()
    }

    pub fn handle(
        &mut self,
        input: DaveInbound<'_>,
        roster: &[u64],
        events: &mut Vec<GroupEvent>,
    ) -> bool {
        let Some(group_id) = self.group_id else {
            return false;
        };
        let result = match input {
            DaveInbound::ExternalSenderPackage(package) => self.external_sender_package(package),
            DaveInbound::PrepareEpoch {
                transition_id,
                epoch_id,
                protocol_version,
            } => self.prepare_epoch(
                PrepareContext {
                    transition_id,
                    epoch_id,
                    protocol_version,
                    group_id,
                },
                events,
            ),
            DaveInbound::Proposals(proposals) => self.proposals(proposals, roster, events),
            DaveInbound::AnnounceCommit {
                transition_id,
                commit,
            } => self.accepted_payload(
                transition_id,
                AcceptedPayload::Commit(commit),
                roster,
                events,
            ),
            DaveInbound::Welcome {
                transition_id,
                welcome,
            } => self.accepted_payload(
                transition_id,
                AcceptedPayload::Welcome(welcome),
                roster,
                events,
            ),
            DaveInbound::ExecuteTransition { transition_id } => {
                self.execute_transition(transition_id, events)
            }
        };
        result.is_ok()
    }

    pub fn seal(
        &mut self,
        media: MediaKind,
        ssrc: u32,
        codec: DaveCodec,
        frame: &[u8],
    ) -> Result<&[u8], MediaError> {
        if !self.keyed {
            return Err(MediaError::NotKeyed);
        }
        let backend: &mut dyn DaveCipher = &mut *self.backend;
        self.frames.seal(backend, media, ssrc, codec, frame)
    }

    pub fn open(&mut self, user_id: u64, codec: DaveCodec, frame: &[u8]) -> Option<&[u8]> {
        if !self.has_group {
            return None;
        }
        let backend: &mut dyn DaveCipher = &mut *self.backend;
        self.frames.open(backend, user_id, codec, frame)
    }

    pub fn swap_opened(&mut self, spare: Vec<u8>) -> Vec<u8> {
        self.frames.swap_opened(spare)
    }

    fn external_sender_package(&mut self, package: &[u8]) -> Result<(), Refused> {
        if package.is_empty() {
            return Err(Refused);
        }
        if let Some(pinned) = self.external_sender.as_deref() {
            if pinned != package {
                return Err(Refused);
            }
        } else {
            self.external_sender = Some(package.to_vec());
        }
        self.apply_external_sender();
        Ok(())
    }

    fn apply_external_sender(&mut self) {
        if !self.initialized || self.sender_applied {
            return;
        }
        if let Some(package) = self.external_sender.as_deref() {
            self.backend.set_external_sender(package);
            self.sender_applied = true;
        }
    }

    fn ensure_initialized(&mut self) -> bool {
        if self.initialized {
            return self.sender_applied;
        }
        let (Some(group_id), Some(package)) = (self.group_id, self.external_sender.as_deref())
        else {
            return false;
        };
        let self_user_id = self.self_user_id.to_string();
        if !self.backend.init(
            self.backend.protocol_version(),
            group_id,
            &self_user_id,
            self.identity,
        ) {
            return false;
        }
        self.backend.set_external_sender(package);
        self.initialized = true;
        self.sender_applied = true;
        true
    }

    fn reset_platform(&mut self) {
        self.initialized = false;
        self.sender_applied = false;
        self.early_pending = false;
        self.has_group = false;
        self.keyed = false;
        self.recovering = false;
        self.epoch = 0;
        self.entered_by = None;
        self.protocol_version = 0;
        self.authenticator.clear();
        self.frames.clear();
        self.members.clear();
    }

    fn fail(&mut self, events: &mut Vec<GroupEvent>) -> Result<(), Refused> {
        self.stop();
        events.push(GroupEvent::Failed(GroupFailure::MlsRejected));
        Ok(())
    }

    fn generated_key_package(&mut self) -> Option<Vec<u8>> {
        self.scratch.clear();
        if !self.backend.key_package(&mut self.scratch) || self.scratch.is_empty() {
            return None;
        }
        Some(self.scratch.clone())
    }

    fn prepare_epoch(
        &mut self,
        context: PrepareContext,
        events: &mut Vec<GroupEvent>,
    ) -> Result<(), Refused> {
        if context.protocol_version != self.backend.protocol_version() {
            return Err(Refused);
        }
        let plan = match self.control.begin_prepare(context, self.has_group) {
            Err(_) => return Err(Refused),
            Ok(PrepareDecision::Replay { key_package }) => {
                if let Some(bytes) = key_package {
                    events.push(GroupEvent::Outbound(DaveOutbound::KeyPackage(bytes)));
                }
                return Ok(());
            }
            Ok(PrepareDecision::Apply(plan)) => plan,
        };
        if self.early_pending && !plan.early {
            self.reset_platform();
        }
        if plan.reset_group {
            let had_keys = self.keyed || self.has_group;
            self.reset_platform();
            if had_keys {
                events.push(GroupEvent::Failed(GroupFailure::Reset));
            }
        }
        if !self.ensure_initialized() {
            return self.fail(events);
        }
        let generated = if plan.key_package_action == PrepareKeyPackageAction::Generate {
            let Some(bytes) = self.generated_key_package() else {
                return self.fail(events);
            };
            Some(bytes)
        } else {
            None
        };
        match self.control.record_prepare(plan, generated.as_deref()) {
            Ok(key_package) => {
                self.early_pending = false;
                if let Some(bytes) = key_package {
                    events.push(GroupEvent::Outbound(DaveOutbound::KeyPackage(bytes)));
                }
                Ok(())
            }
            Err(_) => self.fail(events),
        }
    }

    fn proposals(
        &mut self,
        proposals: &[u8],
        roster: &[u64],
        events: &mut Vec<GroupEvent>,
    ) -> Result<(), Refused> {
        let plan = match self.control.begin_proposals(proposals) {
            Err(_) => return Err(Refused),
            Ok(ProposalDecision::Replay { candidate }) => {
                Self::offer_commit(candidate, events);
                return Ok(());
            }
            Ok(ProposalDecision::Process(plan)) => plan,
        };
        if !self.ensure_initialized() {
            return self.fail(events);
        }
        self.scratch.clear();
        if !self
            .backend
            .process_proposals(proposals, roster, &mut self.scratch)
            || self.scratch.is_empty()
        {
            return Err(Refused);
        }
        match self.control.record_proposals(plan, &self.scratch) {
            Ok(candidate) => {
                Self::offer_commit(candidate, events);
                Ok(())
            }
            Err(_) => self.fail(events),
        }
    }

    fn offer_commit(candidate: Vec<u8>, events: &mut Vec<GroupEvent>) {
        events.push(GroupEvent::Outbound(DaveOutbound::CommitWelcome(candidate)));
    }

    fn accepted_payload(
        &mut self,
        transition_id: u16,
        payload: AcceptedPayload<'_>,
        roster: &[u64],
        events: &mut Vec<GroupEvent>,
    ) -> Result<(), Refused> {
        let plan = match self.control.begin_accepted_payload(
            transition_id,
            payload.kind(),
            payload.bytes(),
        ) {
            Err(_) => return Err(Refused),
            Ok(AcceptedPayloadDecision::Replay { output }) => {
                push_transition_output(output, events);
                return Ok(());
            }
            Ok(AcceptedPayloadDecision::Process(plan)) => plan,
        };
        if !self.ensure_initialized() {
            return Err(Refused);
        }
        let applied = match payload {
            AcceptedPayload::Commit(commit) => match self.backend.process_commit(commit) {
                CommitOutcome::Ignored => return Ok(()),
                CommitOutcome::Failed => false,
                CommitOutcome::Applied => true,
            },
            AcceptedPayload::Welcome(welcome) => self.backend.process_welcome(welcome, roster),
        };
        if !applied {
            if self.recovering && payload.kind() == AcceptedPayloadKind::AnnounceCommit {
                return Err(Refused);
            }
            return self.recover(transition_id, events);
        }
        self.has_group = true;
        self.recovering = false;
        self.scratch.clear();
        if !self.backend.epoch_authenticator(&mut self.scratch) || self.scratch.is_empty() {
            return self.recover(transition_id, events);
        }
        let members_added = self.take_members();
        self.enter_epoch(transition_id, roster, events);
        self.report_stream_preview_secret(members_added, events);
        if transition_id == 0 && !self.key_sender(events) {
            return self.recover(transition_id, events);
        }
        self.record_accepted(plan, transition_id, events)
    }

    fn enter_epoch(&mut self, transition_id: u16, roster: &[u64], events: &mut Vec<GroupEvent>) {
        let announced = self
            .control
            .prepared_context()
            .filter(|context| context.transition_id == transition_id);
        let from_epoch = self.epoch;
        self.epoch = announced.map_or(0, |context| context.epoch_id);
        self.entered_by = announced.map(|_| EnteredBy {
            transition_id,
            from_epoch,
        });
        self.protocol_version = announced.map_or(0, |context| context.protocol_version);
        self.epochs_entered += 1;
        if self.scratch != self.authenticator {
            self.authenticator.clear();
            self.authenticator.extend_from_slice(&self.scratch);
            events.push(GroupEvent::EpochAuthenticator(self.authenticator.clone()));
        }
        events.push(GroupEvent::MembersChanged);
        for &user_id in roster {
            if user_id != self.self_user_id {
                self.backend.apply_recv_ratchet(user_id, transition_id);
            }
        }
    }

    fn take_members(&mut self) -> bool {
        self.members_scratch.clear();
        self.backend.members(&mut self.members_scratch);
        self.members_scratch.sort_unstable();
        self.members_scratch.dedup();
        let added = self.members_scratch.iter().any(|&user_id| {
            user_id != self.self_user_id && self.members.binary_search(&user_id).is_err()
        });
        std::mem::swap(&mut self.members, &mut self.members_scratch);
        added
    }

    fn report_stream_preview_secret(&self, members_added: bool, events: &mut Vec<GroupEvent>) {
        let mut export = Zeroizing::new(Vec::with_capacity(STREAM_PREVIEW_EXPORT_BYTES));
        if !self.backend.stream_preview_secret(&mut export) {
            return;
        }
        if let Some(mut secret) = StreamPreviewSecret::from_export(&export) {
            secret.members_added = members_added;
            events.push(GroupEvent::StreamPreviewSecret(secret));
        }
    }

    fn record_accepted(
        &mut self,
        plan: AcceptedPayloadPlan,
        transition_id: u16,
        events: &mut Vec<GroupEvent>,
    ) -> Result<(), Refused> {
        match self.control.record_accepted_payload(plan) {
            Ok(output) => {
                push_transition_output(output, events);
                Ok(())
            }
            Err(_) => self.recover(transition_id, events),
        }
    }

    fn key_sender(&mut self, events: &mut Vec<GroupEvent>) -> bool {
        if !self.backend.apply_send_ratchet(self.self_user_id) {
            return false;
        }
        if !self.keyed {
            self.keyed = true;
            events.push(GroupEvent::Keyed);
        }
        true
    }

    fn execute_transition(
        &mut self,
        transition_id: u16,
        events: &mut Vec<GroupEvent>,
    ) -> Result<(), Refused> {
        let plan = match self.control.begin_execute(transition_id) {
            Err(_) => return Err(Refused),
            Ok(ExecuteDecision::Replay) => return Ok(()),
            Ok(ExecuteDecision::Apply(plan)) => plan,
        };
        if !self.key_sender(events) {
            return self.fail(events);
        }
        if self.control.record_execute(plan).is_err() {
            return self.fail(events);
        }
        Ok(())
    }

    fn recover(&mut self, transition_id: u16, events: &mut Vec<GroupEvent>) -> Result<(), Refused> {
        self.reset_platform();
        self.recovering = true;
        events.push(GroupEvent::Outbound(DaveOutbound::InvalidCommitWelcome {
            transition_id,
        }));
        events.push(GroupEvent::Failed(GroupFailure::MlsRejected));
        if !self.ensure_initialized() {
            return self.recover_without_key_package();
        }
        let Some(key_package) = self.generated_key_package() else {
            return self.recover_without_key_package();
        };
        if self.control.recover(Some(&key_package)).is_err() {
            self.control.reset();
            return Ok(());
        }
        events.push(GroupEvent::Outbound(DaveOutbound::KeyPackage(key_package)));
        Ok(())
    }

    fn recover_without_key_package(&mut self) -> Result<(), Refused> {
        if self.control.recover(None).is_err() {
            self.control.reset();
        }
        Ok(())
    }
}

fn push_transition_output(output: TransitionOutput, events: &mut Vec<GroupEvent>) {
    if let TransitionOutput::Ready(transition_id) = output {
        events.push(GroupEvent::Outbound(DaveOutbound::TransitionReady {
            transition_id,
        }));
    }
}
