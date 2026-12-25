// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap, HashSet};
use std::time::Duration;

use crate::sfu::forward::channel_owners::LifecycleFenceError;

use super::proto::Request;

const CONTROL_LIFECYCLE_FENCE_TTL: Duration = Duration::from_secs(60 * 60);
const CONTROL_LIFECYCLE_EXPIRY_PURGE_MAX: usize = 256;

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct ControlSessionRetirementKey {
    channel_id: u64,
    user_id: u64,
    session_id: String,
}

impl ControlSessionRetirementKey {
    pub(super) fn new(channel_id: u64, user_id: u64, session_id: String) -> Self {
        Self {
            channel_id,
            user_id,
            session_id,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ControlSessionLifecycleState {
    Vacant,
    Active,
    Retired,
}

struct ControlSessionLifecycleFence {
    generation: u64,
    state: ControlSessionLifecycleState,
    pending_adds: HashSet<u64>,
    expires_at: Option<Duration>,
    expiry_id: Option<u64>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ControlChannelLifecycleState {
    Pending { reactivation_required: bool },
    Active,
    Retired,
}

struct ControlChannelLifecycleFence {
    sequence: u64,
    state: ControlChannelLifecycleState,
    pending_activations: HashSet<u64>,
    materialized_sequence: Option<u64>,
    retired_sequence: Option<u64>,
    expires_at: Option<Duration>,
    expiry_id: Option<u64>,
}

pub(super) struct ControlLifecycleFences {
    channels_max: usize,
    sessions_max: usize,
    channels: HashMap<u64, ControlChannelLifecycleFence>,
    sessions: HashMap<ControlSessionRetirementKey, ControlSessionLifecycleFence>,
    sessions_by_channel: HashMap<u64, HashSet<ControlSessionRetirementKey>>,
    channel_expiries: BTreeMap<(Duration, u64), u64>,
    session_expiries: BTreeMap<(Duration, u64), ControlSessionRetirementKey>,
    next_expiry_id: u64,
    purge_channel_next: bool,
}

impl ControlLifecycleFences {
    pub(super) fn new(channels_max: usize, sessions_max: usize) -> Self {
        assert!(channels_max > 0);
        assert!(sessions_max > 0);
        Self {
            channels_max,
            sessions_max,
            channels: HashMap::new(),
            sessions: HashMap::new(),
            sessions_by_channel: HashMap::new(),
            channel_expiries: BTreeMap::new(),
            session_expiries: BTreeMap::new(),
            next_expiry_id: 0,
            purge_channel_next: false,
        }
    }
}

pub(super) struct ControlChannelLifecycleObservation {
    pub(super) channel_id: u64,
    pub(super) sequence: u64,
    pub(super) retired: bool,
    pub(super) now: Duration,
}

impl ControlLifecycleFences {
    pub(super) fn purge(&mut self, now: Duration) {
        for _ in 0..CONTROL_LIFECYCLE_EXPIRY_PURGE_MAX {
            if !self.purge_next(now) {
                break;
            }
            self.purge_channel_next = !self.purge_channel_next;
        }
    }

    fn purge_next(&mut self, now: Duration) -> bool {
        if self.purge_channel_next {
            if self.purge_one_channel(now) {
                return true;
            }
            return self.purge_one_session(now);
        }
        if self.purge_one_session(now) {
            return true;
        }
        self.purge_one_channel(now)
    }

    fn purge_one_channel(&mut self, now: Duration) -> bool {
        let Some((&(expires_at, expiry_id), _)) = self.channel_expiries.first_key_value() else {
            return false;
        };
        if now < expires_at {
            return false;
        }
        let (_, channel_id) = self
            .channel_expiries
            .pop_first()
            .expect("observed control channel expiry remains present");
        let is_current = match self.channels.get(&channel_id) {
            Some(fence) => fence.expiry_id == Some(expiry_id),
            None => false,
        };
        if is_current {
            self.channels.remove(&channel_id);
        }
        true
    }

    fn purge_one_session(&mut self, now: Duration) -> bool {
        let Some((&(expires_at, expiry_id), _)) = self.session_expiries.first_key_value() else {
            return false;
        };
        if now < expires_at {
            return false;
        }
        let (_, key) = self
            .session_expiries
            .pop_first()
            .expect("observed control session expiry remains present");
        let is_current = match self.sessions.get(&key) {
            Some(fence) => fence.expiry_id == Some(expiry_id),
            None => false,
        };
        if is_current {
            assert!(self.sessions.remove(&key).is_some());
            self.remove_session_index(&key);
        }
        true
    }

    fn next_expiry_id(&mut self) -> u64 {
        self.next_expiry_id = self
            .next_expiry_id
            .checked_add(1)
            .expect("control lifecycle expiry identifier exhausted");
        self.next_expiry_id
    }

    fn remove_channel_expiry(&mut self, channel_id: u64) {
        let Some(fence) = self.channels.get_mut(&channel_id) else {
            return;
        };
        let expires_at = fence.expires_at.take();
        let expiry_id = fence.expiry_id.take();
        match (expires_at, expiry_id) {
            (Some(expires_at), Some(expiry_id)) => {
                assert!(
                    self.channel_expiries
                        .remove(&(expires_at, expiry_id))
                        .is_some()
                );
            }
            (None, None) => {}
            _ => unreachable!("control channel expiry fields share presence"),
        }
    }

    fn remove_session_expiry(&mut self, key: &ControlSessionRetirementKey) {
        let Some(fence) = self.sessions.get_mut(key) else {
            return;
        };
        let expires_at = fence.expires_at.take();
        let expiry_id = fence.expiry_id.take();
        match (expires_at, expiry_id) {
            (Some(expires_at), Some(expiry_id)) => {
                assert!(
                    self.session_expiries
                        .remove(&(expires_at, expiry_id))
                        .is_some()
                );
            }
            (None, None) => {}
            _ => unreachable!("control session expiry fields share presence"),
        }
    }

    fn insert_session_index(&mut self, key: &ControlSessionRetirementKey) {
        let channel_sessions = self.sessions_by_channel.entry(key.channel_id).or_default();
        assert!(channel_sessions.insert(key.clone()));
        assert!(channel_sessions.len() <= self.sessions_max);
    }

    fn remove_session_index(&mut self, key: &ControlSessionRetirementKey) {
        let Some(channel_sessions) = self.sessions_by_channel.get_mut(&key.channel_id) else {
            unreachable!("control session fence must be indexed by channel")
        };
        assert!(channel_sessions.remove(key));
        if channel_sessions.is_empty() {
            assert!(self.sessions_by_channel.remove(&key.channel_id).is_some());
        }
    }

    fn remove_session_fence(&mut self, key: &ControlSessionRetirementKey) {
        self.remove_session_expiry(key);
        assert!(self.sessions.remove(key).is_some());
        self.remove_session_index(key);
    }

    fn remove_channel_session_fences(&mut self, channel_id: u64) {
        let Some(keys) = self.sessions_by_channel.remove(&channel_id) else {
            return;
        };
        assert!(keys.len() <= self.sessions_max);
        for key in keys {
            self.remove_session_expiry(&key);
            assert!(self.sessions.remove(&key).is_some());
        }
    }

    pub(super) fn observe_channel(
        &mut self,
        observation: ControlChannelLifecycleObservation,
    ) -> Result<(), LifecycleFenceError> {
        let ControlChannelLifecycleObservation {
            channel_id,
            sequence,
            retired,
            now,
        } = observation;
        match self.channels.get(&channel_id) {
            Some(existing) if existing.sequence > sequence => {
                return Err(LifecycleFenceError::Stale);
            }
            _ => {}
        }
        if !self.channels.contains_key(&channel_id) && self.channels.len() >= self.channels_max {
            return Err(LifecycleFenceError::CapacityExhausted);
        }
        let mut pending_activations = self
            .channels
            .get(&channel_id)
            .map(|fence| fence.pending_activations.clone())
            .unwrap_or_default();
        let materialized_sequence = self
            .channels
            .get(&channel_id)
            .and_then(|fence| fence.materialized_sequence);
        let mut retired_sequence = self
            .channels
            .get(&channel_id)
            .and_then(|fence| fence.retired_sequence);
        if retired {
            pending_activations.clear();
            retired_sequence = Some(sequence);
        } else {
            pending_activations.insert(sequence);
        }
        self.remove_channel_expiry(channel_id);
        let expiry_id = self.next_expiry_id();
        let expires_at = now + CONTROL_LIFECYCLE_FENCE_TTL;
        assert!(
            self.channel_expiries
                .insert((expires_at, expiry_id), channel_id)
                .is_none()
        );
        self.channels.insert(
            channel_id,
            ControlChannelLifecycleFence {
                sequence,
                state: ControlChannelLifecycleState::Retired,
                pending_activations,
                materialized_sequence,
                retired_sequence,
                expires_at: Some(expires_at),
                expiry_id: Some(expiry_id),
            },
        );
        self.reconcile_channel_state(channel_id);
        Ok(())
    }

    pub(super) fn commit_channel_active(&mut self, channel_id: u64, sequence: u64) -> bool {
        let Some(fence) = self.channels.get_mut(&channel_id) else {
            return false;
        };
        let retired_after_activation = fence
            .retired_sequence
            .is_some_and(|retired| retired >= sequence);
        fence.pending_activations.remove(&sequence);
        if !retired_after_activation {
            fence.materialized_sequence = Some(match fence.materialized_sequence {
                Some(materialized) => materialized.max(sequence),
                None => sequence,
            });
        }
        self.reconcile_channel_state(channel_id);
        !retired_after_activation
    }

    pub(super) fn commit_channel_destroy(&mut self, channel_id: u64, sequence: u64) -> bool {
        let Some(fence) = self.channels.get(&channel_id) else {
            return false;
        };
        if fence.sequence != sequence {
            return false;
        }
        if fence.state != ControlChannelLifecycleState::Retired {
            return false;
        }
        if !fence.pending_activations.is_empty() {
            return false;
        }
        if fence.retired_sequence != Some(sequence) {
            return false;
        }
        self.remove_channel_session_fences(channel_id);
        let fence = self
            .channels
            .get_mut(&channel_id)
            .expect("committed control channel retirement remains present");
        fence.materialized_sequence = None;
        true
    }

    fn reconcile_channel_state(&mut self, channel_id: u64) {
        let resolution = self
            .channels
            .get(&channel_id)
            .and_then(resolve_control_channel_state);
        let Some((sequence, state)) = resolution else {
            self.remove_channel_expiry(channel_id);
            assert!(self.channels.remove(&channel_id).is_some());
            return;
        };
        if state == ControlChannelLifecycleState::Active {
            self.remove_channel_expiry(channel_id);
        }
        let fence = self
            .channels
            .get_mut(&channel_id)
            .expect("resolved control channel lifecycle remains present");
        fence.sequence = sequence;
        fence.state = state;
    }

    pub(super) fn channel_command_permitted(
        &self,
        channel_id: u64,
        sequence: u64,
    ) -> Result<(), LifecycleFenceError> {
        match self.channels.get(&channel_id) {
            Some(fence) if fence.sequence > sequence => Err(LifecycleFenceError::Stale),
            Some(fence)
                if matches!(
                    fence.state,
                    ControlChannelLifecycleState::Retired
                        | ControlChannelLifecycleState::Pending {
                            reactivation_required: true
                        }
                ) =>
            {
                Err(LifecycleFenceError::Retired)
            }
            _ => Ok(()),
        }
    }

    pub(super) fn session_add_permitted(
        &mut self,
        sequence: u64,
        key: &ControlSessionRetirementKey,
        generation: u64,
        now: Duration,
    ) -> Result<(), LifecycleFenceError> {
        self.channel_command_permitted(key.channel_id, sequence)?;
        self.session_generation_permitted(key, generation)?;
        if !self.channels.contains_key(&key.channel_id) {
            self.observe_channel(ControlChannelLifecycleObservation {
                channel_id: key.channel_id,
                sequence,
                retired: false,
                now,
            })?;
        }
        if let Some(fence) = self.sessions.get_mut(key) {
            fence.pending_adds.insert(sequence);
            return Ok(());
        }
        if self.sessions.len() >= self.sessions_max {
            self.rollback_channel_activation(key.channel_id, sequence);
            return Err(LifecycleFenceError::CapacityExhausted);
        }
        let expiry_id = self.next_expiry_id();
        let expires_at = now + CONTROL_LIFECYCLE_FENCE_TTL;
        assert!(
            self.session_expiries
                .insert((expires_at, expiry_id), key.clone())
                .is_none()
        );
        assert!(
            self.sessions
                .insert(
                    key.clone(),
                    ControlSessionLifecycleFence {
                        generation: 0,
                        state: ControlSessionLifecycleState::Vacant,
                        pending_adds: HashSet::from([sequence]),
                        expires_at: Some(expires_at),
                        expiry_id: Some(expiry_id),
                    },
                )
                .is_none()
        );
        self.insert_session_index(key);
        Ok(())
    }

    fn session_generation_permitted(
        &self,
        key: &ControlSessionRetirementKey,
        generation: u64,
    ) -> Result<(), LifecycleFenceError> {
        match self.sessions.get(key) {
            Some(fence)
                if fence.state != ControlSessionLifecycleState::Vacant
                    && fence.generation >= generation =>
            {
                return Err(LifecycleFenceError::Stale);
            }
            _ => {}
        }
        Ok(())
    }

    pub(super) fn session_add_activation_request(
        &self,
        request: &Request,
    ) -> Result<Option<Request>, LifecycleFenceError> {
        let Request::AddSession {
            channel_id,
            user_id,
            session_id,
            generation,
            ..
        } = request
        else {
            return Ok(None);
        };
        let key = ControlSessionRetirementKey::new(*channel_id, *user_id, session_id.clone());
        self.session_generation_permitted(&key, *generation)?;
        let Some(fence) = self.channels.get(channel_id) else {
            return Ok(None);
        };
        if !matches!(
            fence.state,
            ControlChannelLifecycleState::Retired
                | ControlChannelLifecycleState::Pending {
                    reactivation_required: true
                }
        ) {
            return Ok(None);
        }
        Ok(Some(Request::CreateChannel {
            channel_id: *channel_id,
        }))
    }

    pub(super) fn observe_session_retirement(
        &mut self,
        key: ControlSessionRetirementKey,
        generation: u64,
        now: Duration,
    ) -> Result<(), LifecycleFenceError> {
        if !self.sessions.contains_key(&key) && self.sessions.len() >= self.sessions_max {
            return Err(LifecycleFenceError::CapacityExhausted);
        }
        let previous_generation = self.sessions.get(&key).map(|fence| fence.generation);
        let insert_index = previous_generation.is_none();
        self.remove_session_expiry(&key);
        let effective_generation = match previous_generation {
            Some(previous) => previous.max(generation),
            None => generation,
        };
        let expiry_id = self.next_expiry_id();
        let expires_at = now + CONTROL_LIFECYCLE_FENCE_TTL;
        assert!(
            self.session_expiries
                .insert((expires_at, expiry_id), key.clone())
                .is_none()
        );
        self.sessions.insert(
            key.clone(),
            ControlSessionLifecycleFence {
                generation: effective_generation,
                state: ControlSessionLifecycleState::Retired,
                pending_adds: HashSet::new(),
                expires_at: Some(expires_at),
                expiry_id: Some(expiry_id),
            },
        );
        if insert_index {
            self.insert_session_index(&key);
        }
        Ok(())
    }

    pub(super) fn commit_session_add(
        &mut self,
        key: &ControlSessionRetirementKey,
        generation: u64,
        sequence: u64,
    ) -> bool {
        let channel_survives = self.commit_channel_active(key.channel_id, sequence);
        let Some(fence) = self.sessions.get_mut(key) else {
            return false;
        };
        fence.pending_adds.remove(&sequence);
        if !channel_survives {
            self.remove_vacant_session_if_unclaimed(key);
            return false;
        }
        let stale =
            fence.state != ControlSessionLifecycleState::Vacant && fence.generation >= generation;
        if stale {
            return false;
        }
        self.remove_session_expiry(key);
        let fence = self
            .sessions
            .get_mut(key)
            .expect("reserved session lifecycle remains present");
        fence.generation = generation;
        fence.state = ControlSessionLifecycleState::Active;
        true
    }

    fn remove_vacant_session_if_unclaimed(&mut self, key: &ControlSessionRetirementKey) {
        let remove = self.sessions.get(key).is_some_and(|fence| {
            fence.state == ControlSessionLifecycleState::Vacant && fence.pending_adds.is_empty()
        });
        if remove {
            self.remove_session_fence(key);
        }
    }

    pub(super) fn rollback_channel_activation(&mut self, channel_id: u64, sequence: u64) {
        let Some(fence) = self.channels.get_mut(&channel_id) else {
            return;
        };
        fence.pending_activations.remove(&sequence);
        self.reconcile_channel_state(channel_id);
    }

    pub(super) fn rollback_session_add(
        &mut self,
        key: &ControlSessionRetirementKey,
        sequence: u64,
    ) {
        let Some(fence) = self.sessions.get_mut(key) else {
            return;
        };
        fence.pending_adds.remove(&sequence);
        self.remove_vacant_session_if_unclaimed(key);
        self.rollback_channel_activation(key.channel_id, sequence);
    }
}

fn resolve_control_channel_state(
    fence: &ControlChannelLifecycleFence,
) -> Option<(u64, ControlChannelLifecycleState)> {
    let pending = fence.pending_activations.iter().copied().max();
    let committed = match (fence.materialized_sequence, fence.retired_sequence) {
        (Some(active), Some(retired)) if active > retired => {
            Some((active, ControlChannelLifecycleState::Active))
        }
        (Some(_), Some(retired)) => Some((retired, ControlChannelLifecycleState::Retired)),
        (Some(active), None) => Some((active, ControlChannelLifecycleState::Active)),
        (None, Some(retired)) => Some((retired, ControlChannelLifecycleState::Retired)),
        (None, None) => None,
    };
    match (pending, committed) {
        (Some(pending), Some((committed, state))) if committed >= pending => {
            Some((committed, state))
        }
        (Some(pending), committed) => Some((
            pending,
            ControlChannelLifecycleState::Pending {
                reactivation_required: committed
                    .is_some_and(|(_, state)| state == ControlChannelLifecycleState::Retired),
            },
        )),
        (None, committed) => committed,
    }
}
