// SPDX-License-Identifier: AGPL-3.0-or-later

use std::fmt;

pub const WEBSOCKET_FRAME_BYTES_MAX: usize = 256 * 1024;
pub const MLS_FRAME_BYTES_MAX: usize = 4 * 1024 * 1024;
pub const MLS_INPUT_BYTES_MAX: usize = 1024 * 1024;
pub const CONTROL_BLOB_BYTES_MAX: usize = WEBSOCKET_FRAME_BYTES_MAX - 1;
pub const SERVER_BINARY_PAYLOAD_BYTES_MAX: usize = WEBSOCKET_FRAME_BYTES_MAX - 3;
pub const PROPOSALS_PAYLOAD_BYTES_MAX: usize = MLS_INPUT_BYTES_MAX;
pub const COMMIT_WELCOME_BYTES_MAX: usize = MLS_FRAME_BYTES_MAX - 1;
pub const MLS_SERVER_BINARY_PAYLOAD_BYTES_MAX: usize = MLS_FRAME_BYTES_MAX - 3;
pub const TRANSITION_BLOB_BYTES_MAX: usize = MLS_SERVER_BINARY_PAYLOAD_BYTES_MAX - 2;
pub const PROPOSAL_HISTORY_FRAMES_MAX: usize = 1_024;
pub const PROPOSAL_HISTORY_BYTES_MAX: usize = MLS_SERVER_BINARY_PAYLOAD_BYTES_MAX;
pub const PROPOSAL_STATE_BYTES_MAX: usize = PROPOSAL_HISTORY_BYTES_MAX + TRANSITION_BLOB_BYTES_MAX;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct PrepareContext {
    pub transition_id: u16,
    pub epoch_id: u64,
    pub protocol_version: u16,
    pub group_id: u64,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PrepareKeyPackageAction {
    None,
    Generate,
    Cached,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PreparePlan {
    revision: u64,
    context: PrepareContext,
    pub reset_group: bool,
    pub early: bool,
    new_context: bool,
    pub key_package_action: PrepareKeyPackageAction,
    cached_key_package: Option<Vec<u8>>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum PrepareDecision {
    Replay { key_package: Option<Vec<u8>> },
    Apply(PreparePlan),
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ProposalPlan {
    revision: u64,
    transition_id: u16,
    payload: Vec<u8>,
}

impl ProposalPlan {
    pub fn transition_id(&self) -> u16 {
        self.transition_id
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ProposalDecision {
    Replay { candidate: Vec<u8> },
    Process(ProposalPlan),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AcceptedPayloadKind {
    AnnounceCommit,
    Welcome,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TransitionOutput {
    None,
    Ready(u16),
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct AcceptedPayloadPlan {
    revision: u64,
    transition_id: u16,
    kind: AcceptedPayloadKind,
    payload: Vec<u8>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum AcceptedPayloadDecision {
    Replay { output: TransitionOutput },
    Process(AcceptedPayloadPlan),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ExecutePlan {
    revision: u64,
    transition_id: u16,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ExecuteDecision {
    Replay,
    Apply(ExecutePlan),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ControlError {
    PrepareEpochInvalid,
    PrepareProtocolVersionInvalid,
    PrepareGroupIdInvalid,
    PrepareContextConflict,
    TransitionOverlap,
    TransitionNotPrepared,
    ProposalHistoryFrameLimit,
    ProposalHistoryByteLimit,
    PayloadEmpty,
    PayloadTooLarge,
    PlanStale,
    PlanMismatch,
}

impl ControlError {
    pub fn message(self) -> &'static str {
        match self {
            Self::PrepareEpochInvalid => "DAVE prepared epoch must be positive",
            Self::PrepareProtocolVersionInvalid => {
                "DAVE prepared epoch protocol version must be positive"
            }
            Self::PrepareGroupIdInvalid => "DAVE prepared epoch group ID must be positive",
            Self::PrepareContextConflict => "DAVE prepared epoch context changed",
            Self::TransitionOverlap => "DAVE transition overlaps unresolved control state",
            Self::TransitionNotPrepared => "DAVE transition is not prepared",
            Self::ProposalHistoryFrameLimit => "DAVE proposal history frame limit reached",
            Self::ProposalHistoryByteLimit => "DAVE proposal history byte limit reached",
            Self::PayloadEmpty => "DAVE control payload must be non-empty",
            Self::PayloadTooLarge => "DAVE control payload exceeds the byte limit",
            Self::PlanStale => "DAVE control plan is stale",
            Self::PlanMismatch => "DAVE control plan does not match reducer state",
        }
    }
}

impl fmt::Display for ControlError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.message())
    }
}

impl std::error::Error for ControlError {}

struct CachedKeyPackage {
    context: Option<PrepareContext>,
    bytes: Vec<u8>,
}

struct EarlyKeyPackage {
    group_id: u64,
    protocol_version: u16,
    bytes: Vec<u8>,
}

struct ProposalRecord {
    payload: Vec<u8>,
}

struct AcceptedPayloadRecord {
    transition_id: u16,
    kind: AcceptedPayloadKind,
    payload: Vec<u8>,
    output: TransitionOutput,
}

pub struct DaveControlReducer {
    revision: u64,
    prepared_context: Option<PrepareContext>,
    key_package: Option<CachedKeyPackage>,
    early_key_package: Option<EarlyKeyPackage>,
    proposal_history: Vec<ProposalRecord>,
    proposal_history_input_bytes: usize,
    latest_proposal_candidate: Option<Vec<u8>>,
    accepted_payload: Option<AcceptedPayloadRecord>,
    last_executed_transition_id: Option<u16>,
}

impl Default for DaveControlReducer {
    fn default() -> Self {
        Self::new()
    }
}

impl DaveControlReducer {
    pub fn new() -> Self {
        Self {
            revision: 0,
            prepared_context: None,
            key_package: None,
            early_key_package: None,
            proposal_history: Vec::with_capacity(PROPOSAL_HISTORY_FRAMES_MAX),
            proposal_history_input_bytes: 0,
            latest_proposal_candidate: None,
            accepted_payload: None,
            last_executed_transition_id: None,
        }
    }

    pub fn prepared_transition_id(&self) -> Option<u16> {
        self.prepared_context.map(|context| context.transition_id)
    }

    pub fn prepared_context(&self) -> Option<PrepareContext> {
        self.prepared_context
    }

    pub fn early_key_package(&self) -> Option<&[u8]> {
        self.early_key_package
            .as_ref()
            .map(|early| early.bytes.as_slice())
    }

    pub fn record_early_key_package(
        &mut self,
        group_id: u64,
        protocol_version: u16,
        key_package: &[u8],
    ) -> Result<(), ControlError> {
        if group_id == 0 {
            return Err(ControlError::PrepareGroupIdInvalid);
        }
        if protocol_version == 0 {
            return Err(ControlError::PrepareProtocolVersionInvalid);
        }
        validate_blob(key_package)?;
        if self.prepared_context.is_some()
            || self.key_package.is_some()
            || self.early_key_package.is_some()
            || !self.proposal_history.is_empty()
            || self.accepted_payload.is_some()
            || self.last_executed_transition_id.is_some()
        {
            return Err(ControlError::TransitionOverlap);
        }
        self.early_key_package = Some(EarlyKeyPackage {
            group_id,
            protocol_version,
            bytes: key_package.to_vec(),
        });
        self.advance_revision();
        Ok(())
    }

    pub fn begin_prepare(
        &self,
        context: PrepareContext,
        has_group: bool,
    ) -> Result<PrepareDecision, ControlError> {
        validate_prepare_context(context)?;
        if let Some(plan) = self.begin_early_prepare(context, has_group) {
            return Ok(PrepareDecision::Apply(plan));
        }
        if self.prepared_context == Some(context) {
            return self.begin_repeated_prepare(context, has_group);
        }
        if let Some(plan) = self.begin_groupless_superseding_prepare(context, has_group) {
            return Ok(PrepareDecision::Apply(plan));
        }
        if self
            .prepared_context
            .is_some_and(|prepared| prepared.transition_id == context.transition_id)
        {
            return Err(ControlError::PrepareContextConflict);
        }
        self.validate_new_prepare(context)?;
        let reset_group = context.epoch_id == 1;
        let key_package_action = self.prepare_key_package_action(reset_group, has_group);
        let cached_key_package = self.cached_key_package_for_action(key_package_action);
        Ok(PrepareDecision::Apply(PreparePlan {
            revision: self.revision,
            context,
            reset_group,
            early: false,
            new_context: true,
            key_package_action,
            cached_key_package,
        }))
    }

    fn begin_early_prepare(&self, context: PrepareContext, has_group: bool) -> Option<PreparePlan> {
        let early = self.early_key_package.as_ref()?;
        if has_group
            || self.prepared_context.is_some()
            || self.key_package.is_some()
            || !self.proposal_history.is_empty()
            || self.accepted_payload.is_some()
            || early.group_id != context.group_id
            || early.protocol_version != context.protocol_version
        {
            return None;
        }
        assert!(!early.bytes.is_empty());
        assert!(early.bytes.len() <= CONTROL_BLOB_BYTES_MAX);
        Some(PreparePlan {
            revision: self.revision,
            context,
            reset_group: false,
            early: true,
            new_context: true,
            key_package_action: PrepareKeyPackageAction::Cached,
            cached_key_package: Some(early.bytes.clone()),
        })
    }

    fn begin_groupless_superseding_prepare(
        &self,
        context: PrepareContext,
        has_group: bool,
    ) -> Option<PreparePlan> {
        if has_group || !self.proposal_history.is_empty() || self.accepted_payload.is_some() {
            return None;
        }
        let prepared = self.prepared_context?;
        if prepared.group_id != context.group_id
            || prepared.protocol_version != context.protocol_version
            || prepared.epoch_id >= context.epoch_id
        {
            return None;
        }
        let candidate = self.key_package.as_ref()?;
        if candidate.context != Some(prepared) {
            return None;
        }
        assert!(!candidate.bytes.is_empty());
        assert!(candidate.bytes.len() <= CONTROL_BLOB_BYTES_MAX);
        Some(PreparePlan {
            revision: self.revision,
            context,
            reset_group: false,
            early: false,
            new_context: true,
            key_package_action: PrepareKeyPackageAction::Cached,
            cached_key_package: Some(candidate.bytes.clone()),
        })
    }

    pub fn record_prepare(
        &mut self,
        plan: PreparePlan,
        generated_key_package: Option<&[u8]>,
    ) -> Result<Option<Vec<u8>>, ControlError> {
        self.validate_revision(plan.revision)?;
        let output = self.prepare_output(&plan, generated_key_package)?;
        if plan.new_context {
            self.commit_new_prepare(&plan);
        }
        self.commit_key_package(&plan, generated_key_package)?;
        self.advance_revision();
        Ok(output)
    }

    pub fn begin_proposals(&self, payload: &[u8]) -> Result<ProposalDecision, ControlError> {
        validate_bounded(payload, PROPOSALS_PAYLOAD_BYTES_MAX)?;
        let transition_id = self
            .prepared_transition_id()
            .ok_or(ControlError::TransitionNotPrepared)?;
        if self.accepted_payload.is_some() {
            return Err(ControlError::TransitionOverlap);
        }
        for record in &self.proposal_history {
            if record.payload == payload {
                let candidate = self
                    .latest_proposal_candidate
                    .as_ref()
                    .expect("proposal history must retain its latest candidate");
                return Ok(ProposalDecision::Replay {
                    candidate: candidate.clone(),
                });
            }
        }
        self.proposal_history_bytes_after(payload.len())?;
        Ok(ProposalDecision::Process(ProposalPlan {
            revision: self.revision,
            transition_id,
            payload: payload.to_vec(),
        }))
    }

    pub fn record_proposals(
        &mut self,
        plan: ProposalPlan,
        candidate: &[u8],
    ) -> Result<Vec<u8>, ControlError> {
        self.validate_revision(plan.revision)?;
        validate_transition_blob(candidate)?;
        if self.prepared_transition_id() != Some(plan.transition_id) {
            return Err(ControlError::PlanMismatch);
        }
        let input_bytes = self.proposal_history_bytes_after(plan.payload.len())?;
        self.proposal_history_input_bytes = input_bytes;
        self.proposal_history.push(ProposalRecord {
            payload: plan.payload,
        });
        self.latest_proposal_candidate = Some(candidate.to_vec());
        self.advance_revision();
        Ok(candidate.to_vec())
    }

    pub fn begin_accepted_payload(
        &self,
        transition_id: u16,
        kind: AcceptedPayloadKind,
        payload: &[u8],
    ) -> Result<AcceptedPayloadDecision, ControlError> {
        validate_transition_blob(payload)?;
        if let Some(accepted) = self.accepted_payload.as_ref() {
            if accepted.transition_id == transition_id
                && accepted.kind == kind
                && accepted.payload == payload
            {
                return Ok(AcceptedPayloadDecision::Replay {
                    output: accepted.output,
                });
            }
            return Err(ControlError::TransitionOverlap);
        }
        if self.prepared_transition_id() != Some(transition_id) {
            return Err(ControlError::TransitionNotPrepared);
        }
        Ok(AcceptedPayloadDecision::Process(AcceptedPayloadPlan {
            revision: self.revision,
            transition_id,
            kind,
            payload: payload.to_vec(),
        }))
    }

    pub fn record_accepted_payload(
        &mut self,
        plan: AcceptedPayloadPlan,
    ) -> Result<TransitionOutput, ControlError> {
        self.validate_revision(plan.revision)?;
        if self.prepared_transition_id() != Some(plan.transition_id) {
            return Err(ControlError::PlanMismatch);
        }
        let output = transition_output(plan.transition_id);
        self.key_package = None;
        self.clear_proposal_history();
        self.accepted_payload = Some(AcceptedPayloadRecord {
            transition_id: plan.transition_id,
            kind: plan.kind,
            payload: plan.payload,
            output,
        });
        self.advance_revision();
        Ok(output)
    }

    pub fn begin_execute(&self, transition_id: u16) -> Result<ExecuteDecision, ControlError> {
        if self.last_executed_transition_id == Some(transition_id) {
            return Ok(ExecuteDecision::Replay);
        }
        let Some(accepted) = self.accepted_payload.as_ref() else {
            return Err(ControlError::TransitionNotPrepared);
        };
        if accepted.transition_id != transition_id {
            return Err(ControlError::TransitionNotPrepared);
        }
        Ok(ExecuteDecision::Apply(ExecutePlan {
            revision: self.revision,
            transition_id,
        }))
    }

    pub fn record_execute(&mut self, plan: ExecutePlan) -> Result<(), ControlError> {
        self.validate_revision(plan.revision)?;
        let Some(accepted) = self.accepted_payload.as_ref() else {
            return Err(ControlError::PlanMismatch);
        };
        if accepted.transition_id != plan.transition_id {
            return Err(ControlError::PlanMismatch);
        }
        self.prepared_context = None;
        self.key_package = None;
        self.clear_proposal_history();
        self.accepted_payload = None;
        self.last_executed_transition_id = Some(plan.transition_id);
        self.advance_revision();
        Ok(())
    }

    pub fn recover(&mut self, key_package: Option<&[u8]>) -> Result<(), ControlError> {
        if let Some(bytes) = key_package {
            validate_blob(bytes)?;
        }
        let recovery_context = self.prepared_context;
        self.clear_state();
        if let Some(bytes) = key_package {
            self.key_package = Some(CachedKeyPackage {
                context: recovery_context,
                bytes: bytes.to_vec(),
            });
        }
        self.advance_revision();
        Ok(())
    }

    pub fn reset(&mut self) {
        self.clear_state();
        self.advance_revision();
    }

    fn begin_repeated_prepare(
        &self,
        context: PrepareContext,
        has_group: bool,
    ) -> Result<PrepareDecision, ControlError> {
        if self.prepared_context != Some(context) {
            return Err(ControlError::PrepareContextConflict);
        }
        if let Some(candidate) = self.key_package.as_ref()
            && candidate.context != Some(context)
        {
            return Err(ControlError::PrepareContextConflict);
        }
        if has_group && self.group_created_in(context) {
            return Ok(PrepareDecision::Apply(PreparePlan {
                revision: self.revision,
                context,
                reset_group: true,
                early: false,
                new_context: true,
                key_package_action: PrepareKeyPackageAction::Generate,
                cached_key_package: None,
            }));
        }
        if has_group {
            return Ok(PrepareDecision::Replay { key_package: None });
        }
        if let Some(candidate) = self.key_package.as_ref() {
            return Ok(PrepareDecision::Replay {
                key_package: Some(candidate.bytes.clone()),
            });
        }
        Ok(PrepareDecision::Apply(PreparePlan {
            revision: self.revision,
            context,
            reset_group: false,
            early: false,
            new_context: false,
            key_package_action: PrepareKeyPackageAction::Generate,
            cached_key_package: None,
        }))
    }

    fn group_created_in(&self, context: PrepareContext) -> bool {
        context.epoch_id == 1
            && self
                .accepted_payload
                .as_ref()
                .is_some_and(|accepted| accepted.transition_id == context.transition_id)
    }

    fn validate_new_prepare(&self, context: PrepareContext) -> Result<(), ControlError> {
        if context.epoch_id == 1 {
            return Ok(());
        }
        if !self.proposal_history.is_empty() {
            return Err(ControlError::TransitionOverlap);
        }
        if self
            .accepted_payload
            .as_ref()
            .is_some_and(|accepted| accepted.transition_id == 0)
        {
            return Ok(());
        }
        if self.prepared_context.is_some() || self.accepted_payload.is_some() {
            return Err(ControlError::TransitionOverlap);
        }
        Ok(())
    }

    fn prepare_key_package_action(
        &self,
        reset_group: bool,
        has_group: bool,
    ) -> PrepareKeyPackageAction {
        if reset_group {
            return PrepareKeyPackageAction::Generate;
        }
        if has_group {
            return PrepareKeyPackageAction::None;
        }
        if self.key_package.is_some() {
            return PrepareKeyPackageAction::Cached;
        }
        PrepareKeyPackageAction::Generate
    }

    fn cached_key_package_for_action(&self, action: PrepareKeyPackageAction) -> Option<Vec<u8>> {
        if action != PrepareKeyPackageAction::Cached {
            return None;
        }
        self.key_package
            .as_ref()
            .map(|candidate| candidate.bytes.clone())
    }

    fn prepare_output(
        &self,
        plan: &PreparePlan,
        generated_key_package: Option<&[u8]>,
    ) -> Result<Option<Vec<u8>>, ControlError> {
        match plan.key_package_action {
            PrepareKeyPackageAction::None => {
                if generated_key_package.is_some() {
                    return Err(ControlError::PlanMismatch);
                }
                Ok(None)
            }
            PrepareKeyPackageAction::Generate => {
                let bytes = generated_key_package.ok_or(ControlError::PlanMismatch)?;
                validate_blob(bytes)?;
                Ok(Some(bytes.to_vec()))
            }
            PrepareKeyPackageAction::Cached => {
                if generated_key_package.is_some() {
                    return Err(ControlError::PlanMismatch);
                }
                let bytes = plan
                    .cached_key_package
                    .as_ref()
                    .ok_or(ControlError::PlanMismatch)?;
                Ok(Some(bytes.clone()))
            }
        }
    }

    fn commit_new_prepare(&mut self, plan: &PreparePlan) {
        self.early_key_package = None;
        if plan.reset_group {
            self.clear_state();
        } else {
            self.clear_proposal_history();
            if self
                .accepted_payload
                .as_ref()
                .is_some_and(|accepted| accepted.transition_id == 0)
            {
                self.accepted_payload = None;
            }
            self.last_executed_transition_id = None;
        }
        self.prepared_context = Some(plan.context);
    }

    fn commit_key_package(
        &mut self,
        plan: &PreparePlan,
        generated_key_package: Option<&[u8]>,
    ) -> Result<(), ControlError> {
        match plan.key_package_action {
            PrepareKeyPackageAction::None => {
                self.key_package = None;
            }
            PrepareKeyPackageAction::Generate => {
                self.key_package = generated_key_package.map(|bytes| CachedKeyPackage {
                    context: Some(plan.context),
                    bytes: bytes.to_vec(),
                });
            }
            PrepareKeyPackageAction::Cached => {
                let bytes = plan
                    .cached_key_package
                    .as_ref()
                    .ok_or(ControlError::PlanMismatch)?;
                self.key_package = Some(CachedKeyPackage {
                    context: Some(plan.context),
                    bytes: bytes.clone(),
                });
            }
        }
        Ok(())
    }

    fn proposal_history_bytes_after(&self, payload_bytes: usize) -> Result<usize, ControlError> {
        if self.proposal_history.len() >= PROPOSAL_HISTORY_FRAMES_MAX {
            return Err(ControlError::ProposalHistoryFrameLimit);
        }
        let Some(total) = self.proposal_history_input_bytes.checked_add(payload_bytes) else {
            return Err(ControlError::ProposalHistoryByteLimit);
        };
        if total > PROPOSAL_HISTORY_BYTES_MAX {
            return Err(ControlError::ProposalHistoryByteLimit);
        }
        Ok(total)
    }

    fn validate_revision(&self, revision: u64) -> Result<(), ControlError> {
        if self.revision != revision {
            return Err(ControlError::PlanStale);
        }
        Ok(())
    }

    fn clear_proposal_history(&mut self) {
        self.proposal_history.clear();
        self.proposal_history_input_bytes = 0;
        self.latest_proposal_candidate = None;
    }

    fn clear_state(&mut self) {
        self.prepared_context = None;
        self.key_package = None;
        self.early_key_package = None;
        self.clear_proposal_history();
        self.accepted_payload = None;
        self.last_executed_transition_id = None;
    }

    fn advance_revision(&mut self) {
        assert!(self.revision < u64::MAX);
        self.revision += 1;
    }
}

fn validate_bounded(payload: &[u8], bytes_max: usize) -> Result<(), ControlError> {
    if payload.is_empty() {
        return Err(ControlError::PayloadEmpty);
    }
    if payload.len() > bytes_max {
        return Err(ControlError::PayloadTooLarge);
    }
    Ok(())
}

fn validate_blob(payload: &[u8]) -> Result<(), ControlError> {
    validate_bounded(payload, CONTROL_BLOB_BYTES_MAX)
}

fn validate_transition_blob(payload: &[u8]) -> Result<(), ControlError> {
    validate_bounded(payload, TRANSITION_BLOB_BYTES_MAX)
}

fn validate_prepare_context(context: PrepareContext) -> Result<(), ControlError> {
    if context.epoch_id == 0 {
        return Err(ControlError::PrepareEpochInvalid);
    }
    if context.protocol_version == 0 {
        return Err(ControlError::PrepareProtocolVersionInvalid);
    }
    if context.group_id == 0 {
        return Err(ControlError::PrepareGroupIdInvalid);
    }
    Ok(())
}

fn transition_output(transition_id: u16) -> TransitionOutput {
    if transition_id == 0 {
        TransitionOutput::None
    } else {
        TransitionOutput::Ready(transition_id)
    }
}

const _: () = assert!(PROPOSAL_HISTORY_FRAMES_MAX > 0);
const _: () = assert!(PROPOSAL_HISTORY_FRAMES_MAX == 1_024);
const _: () = assert!(CONTROL_BLOB_BYTES_MAX == 262_143);
const _: () = assert!(SERVER_BINARY_PAYLOAD_BYTES_MAX == 262_141);
const _: () = assert!(MLS_FRAME_BYTES_MAX == 4_194_304);
const _: () = assert!(MLS_INPUT_BYTES_MAX == 1_048_576);
const _: () = assert!(PROPOSALS_PAYLOAD_BYTES_MAX < MLS_SERVER_BINARY_PAYLOAD_BYTES_MAX);
const _: () = assert!(COMMIT_WELCOME_BYTES_MAX == 4_194_303);
const _: () = assert!(MLS_SERVER_BINARY_PAYLOAD_BYTES_MAX == 4_194_301);
const _: () = assert!(TRANSITION_BLOB_BYTES_MAX == 4_194_299);
const _: () = assert!(PROPOSAL_STATE_BYTES_MAX == 8_388_600);
