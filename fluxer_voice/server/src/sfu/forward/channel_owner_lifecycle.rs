// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct SessionRetirementKey {
    channel: Arc<str>,
    session: SessionKey,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum SessionLifecycleState {
    Vacant,
    Active,
    Retired,
}

struct SessionLifecycleFence {
    generation: u64,
    state: SessionLifecycleState,
    pending_adds: HashSet<u64>,
    expires_at: Option<Duration>,
    expiry_id: Option<u64>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ChannelLifecycleState {
    Pending { reactivation_required: bool },
    Active,
    Retired,
}

struct ChannelLifecycleFence {
    sequence: u64,
    state: ChannelLifecycleState,
    pending_activations: HashSet<u64>,
    materialized_sequence: Option<u64>,
    retired_sequence: Option<u64>,
    expires_at: Option<Duration>,
    expiry_id: Option<u64>,
}

pub(super) struct WorkerLifecycleFences {
    channels_max: usize,
    sessions_max: usize,
    channels: HashMap<Arc<str>, ChannelLifecycleFence>,
    sessions: HashMap<SessionRetirementKey, SessionLifecycleFence>,
    sessions_by_channel: HashMap<Arc<str>, HashSet<SessionRetirementKey>>,
    channel_expiries: BTreeMap<(Duration, u64), Arc<str>>,
    session_expiries: BTreeMap<(Duration, u64), SessionRetirementKey>,
    next_expiry_id: u64,
    purge_channel_next: bool,
}

impl WorkerLifecycleFences {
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

impl ChannelOwners {
    pub fn observe_channel_create(
        &self,
        channel: &str,
        sequence: u64,
    ) -> Result<(), LifecycleFenceError> {
        assert!(!channel.is_empty());
        assert!(sequence > 0);
        let now = self.lifecycle_started_at.elapsed();
        let mut fences = lock_worker_lifecycle_fences(&self.lifecycle_fences);
        purge_worker_lifecycle_fences(&mut fences, now);
        observe_worker_channel_lifecycle(
            &mut fences,
            ChannelLifecycleObservation {
                channel,
                sequence,
                retired: false,
                now,
            },
        )
    }

    pub fn observe_channel_destroy(
        &self,
        channel: &str,
        sequence: u64,
    ) -> Result<(), LifecycleFenceError> {
        assert!(!channel.is_empty());
        assert!(sequence > 0);
        let now = self.lifecycle_started_at.elapsed();
        let mut fences = lock_worker_lifecycle_fences(&self.lifecycle_fences);
        purge_worker_lifecycle_fences(&mut fences, now);
        observe_worker_channel_lifecycle(
            &mut fences,
            ChannelLifecycleObservation {
                channel,
                sequence,
                retired: true,
                now,
            },
        )
    }

    pub fn channel_command_permitted(
        &self,
        channel: &str,
        sequence: u64,
    ) -> Result<(), LifecycleFenceError> {
        assert!(!channel.is_empty());
        assert!(sequence > 0);
        let now = self.lifecycle_started_at.elapsed();
        let mut fences = lock_worker_lifecycle_fences(&self.lifecycle_fences);
        purge_worker_lifecycle_fences(&mut fences, now);
        match fences.channels.get(channel) {
            Some(fence) if fence.sequence > sequence => Err(LifecycleFenceError::Stale),
            Some(fence)
                if matches!(
                    fence.state,
                    ChannelLifecycleState::Retired
                        | ChannelLifecycleState::Pending {
                            reactivation_required: true
                        }
                ) =>
            {
                Err(LifecycleFenceError::Retired)
            }
            _ => Ok(()),
        }
    }

    pub fn session_add_permitted(
        &self,
        channel: &str,
        key: &SessionKey,
        sequence: u64,
        generation: u64,
    ) -> Result<(), LifecycleFenceError> {
        assert!(!channel.is_empty());
        assert!(sequence > 0);
        let now = self.lifecycle_started_at.elapsed();
        let mut fences = lock_worker_lifecycle_fences(&self.lifecycle_fences);
        purge_worker_lifecycle_fences(&mut fences, now);
        let retirement_key = SessionRetirementKey {
            channel: Arc::from(channel),
            session: key.clone(),
        };
        worker_session_add_permitted(&mut fences, retirement_key, sequence, generation, now)
    }

    pub fn commit_session_add(
        &self,
        channel: &str,
        key: &SessionKey,
        generation: u64,
        sequence: u64,
    ) -> bool {
        let mut fences = lock_worker_lifecycle_fences(&self.lifecycle_fences);
        let retirement_key = SessionRetirementKey {
            channel: Arc::from(channel),
            session: key.clone(),
        };
        commit_worker_session_add(&mut fences, &retirement_key, generation, sequence)
    }

    pub fn commit_channel_active(&self, channel: &str, sequence: u64) -> bool {
        let mut fences = lock_worker_lifecycle_fences(&self.lifecycle_fences);
        commit_worker_channel_active(&mut fences, channel, sequence)
    }

    pub fn commit_channel_destroy(&self, channel: &str, sequence: u64) -> bool {
        let mut fences = lock_worker_lifecycle_fences(&self.lifecycle_fences);
        commit_worker_channel_destroy(&mut fences, channel, sequence)
    }

    pub fn rollback_session_add(&self, channel: &str, key: &SessionKey, sequence: u64) {
        let mut fences = lock_worker_lifecycle_fences(&self.lifecycle_fences);
        let retirement_key = SessionRetirementKey {
            channel: Arc::from(channel),
            session: key.clone(),
        };
        if let Some(fence) = fences.sessions.get_mut(&retirement_key) {
            fence.pending_adds.remove(&sequence);
        }
        remove_vacant_worker_session_if_unclaimed(&mut fences, &retirement_key);
        rollback_worker_channel_activation(&mut fences, channel, sequence);
    }

    pub fn retire_session(
        &self,
        channel: &str,
        key: &SessionKey,
        generation: u64,
    ) -> Result<(), LifecycleFenceError> {
        let now = self.lifecycle_started_at.elapsed();
        let mut fences = lock_worker_lifecycle_fences(&self.lifecycle_fences);
        purge_worker_lifecycle_fences(&mut fences, now);
        let retirement_key = SessionRetirementKey {
            channel: Arc::from(channel),
            session: key.clone(),
        };
        if let Some(existing_generation) = fences
            .sessions
            .get(&retirement_key)
            .map(|fence| fence.generation)
        {
            return replace_session_lifecycle_fence(
                &mut fences,
                retirement_key.clone(),
                existing_generation.max(generation),
                now,
            );
        }
        replace_session_lifecycle_fence(&mut fences, retirement_key, generation, now)
    }
}

fn lock_worker_lifecycle_fences(
    fences: &std::sync::Mutex<WorkerLifecycleFences>,
) -> std::sync::MutexGuard<'_, WorkerLifecycleFences> {
    fences.lock().expect("worker lifecycle fence lock poisoned")
}

fn purge_worker_lifecycle_fences(fences: &mut WorkerLifecycleFences, now: Duration) {
    for _ in 0..WORKER_LIFECYCLE_EXPIRY_PURGE_MAX {
        let purged = if fences.purge_channel_next {
            let channel_purged = purge_one_worker_channel_fence(fences, now);
            channel_purged || purge_one_worker_session_fence(fences, now)
        } else {
            let session_purged = purge_one_worker_session_fence(fences, now);
            session_purged || purge_one_worker_channel_fence(fences, now)
        };
        if !purged {
            break;
        }
        fences.purge_channel_next = !fences.purge_channel_next;
    }
}

fn purge_one_worker_channel_fence(fences: &mut WorkerLifecycleFences, now: Duration) -> bool {
    let Some((&(expires_at, expiry_id), _)) = fences.channel_expiries.first_key_value() else {
        return false;
    };
    if now < expires_at {
        return false;
    }
    let (_, channel) = fences
        .channel_expiries
        .pop_first()
        .expect("observed channel lifecycle expiry remains present");
    if fences
        .channels
        .get(&channel)
        .is_some_and(|fence| fence.expiry_id == Some(expiry_id))
    {
        fences.channels.remove(&channel);
    }
    true
}

fn purge_one_worker_session_fence(fences: &mut WorkerLifecycleFences, now: Duration) -> bool {
    let Some((&(expires_at, expiry_id), _)) = fences.session_expiries.first_key_value() else {
        return false;
    };
    if now < expires_at {
        return false;
    }
    let (_, retirement_key) = fences
        .session_expiries
        .pop_first()
        .expect("observed session lifecycle expiry remains present");
    if fences
        .sessions
        .get(&retirement_key)
        .is_some_and(|fence| fence.expiry_id == Some(expiry_id))
    {
        assert!(fences.sessions.remove(&retirement_key).is_some());
        remove_worker_session_index(fences, &retirement_key);
    }
    true
}

fn next_worker_lifecycle_expiry_id(fences: &mut WorkerLifecycleFences) -> u64 {
    fences.next_expiry_id = fences
        .next_expiry_id
        .checked_add(1)
        .expect("worker lifecycle expiry identifier exhausted");
    fences.next_expiry_id
}

struct ChannelLifecycleObservation<'a> {
    channel: &'a str,
    sequence: u64,
    retired: bool,
    now: Duration,
}

fn replace_channel_lifecycle_fence(
    fences: &mut WorkerLifecycleFences,
    observation: ChannelLifecycleObservation<'_>,
) {
    let ChannelLifecycleObservation {
        channel,
        sequence,
        retired,
        now,
    } = observation;
    let mut pending_activations = fences
        .channels
        .get(channel)
        .map(|fence| fence.pending_activations.clone())
        .unwrap_or_default();
    let materialized_sequence = fences
        .channels
        .get(channel)
        .and_then(|fence| fence.materialized_sequence);
    let mut retired_sequence = fences
        .channels
        .get(channel)
        .and_then(|fence| fence.retired_sequence);
    if retired {
        pending_activations.clear();
        retired_sequence = Some(sequence);
    } else {
        pending_activations.insert(sequence);
    }
    remove_channel_lifecycle_expiry(fences, channel);
    let expiry_id = next_worker_lifecycle_expiry_id(fences);
    let expires_at = now + WORKER_LIFECYCLE_FENCE_TTL;
    let channel: Arc<str> = Arc::from(channel);
    assert!(
        fences
            .channel_expiries
            .insert((expires_at, expiry_id), Arc::clone(&channel))
            .is_none()
    );
    fences.channels.insert(
        Arc::clone(&channel),
        ChannelLifecycleFence {
            sequence,
            state: ChannelLifecycleState::Retired,
            pending_activations,
            materialized_sequence,
            retired_sequence,
            expires_at: Some(expires_at),
            expiry_id: Some(expiry_id),
        },
    );
    reconcile_worker_channel_state(fences, &channel);
}

fn remove_channel_lifecycle_expiry(fences: &mut WorkerLifecycleFences, channel: &str) {
    let Some(fence) = fences.channels.get_mut(channel) else {
        return;
    };
    let expires_at = fence.expires_at.take();
    let expiry_id = fence.expiry_id.take();
    match (expires_at, expiry_id) {
        (Some(expires_at), Some(expiry_id)) => {
            assert!(
                fences
                    .channel_expiries
                    .remove(&(expires_at, expiry_id))
                    .is_some()
            );
        }
        (None, None) => {}
        _ => unreachable!("worker channel expiry fields share presence"),
    }
}

fn commit_worker_channel_active(
    fences: &mut WorkerLifecycleFences,
    channel: &str,
    sequence: u64,
) -> bool {
    let Some(fence) = fences.channels.get_mut(channel) else {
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
    reconcile_worker_channel_state(fences, channel);
    !retired_after_activation
}

fn commit_worker_session_add(
    fences: &mut WorkerLifecycleFences,
    retirement_key: &SessionRetirementKey,
    generation: u64,
    sequence: u64,
) -> bool {
    let channel_survives =
        commit_worker_channel_active(fences, retirement_key.channel.as_ref(), sequence);
    let Some(fence) = fences.sessions.get_mut(retirement_key) else {
        return false;
    };
    fence.pending_adds.remove(&sequence);
    if !channel_survives {
        remove_vacant_worker_session_if_unclaimed(fences, retirement_key);
        return false;
    }
    if fence.state != SessionLifecycleState::Vacant && fence.generation >= generation {
        return false;
    }
    remove_session_lifecycle_expiry(fences, retirement_key);
    let fence = fences
        .sessions
        .get_mut(retirement_key)
        .expect("reserved worker session lifecycle remains present");
    fence.generation = generation;
    fence.state = SessionLifecycleState::Active;
    true
}

fn rollback_worker_channel_activation(
    fences: &mut WorkerLifecycleFences,
    channel: &str,
    sequence: u64,
) {
    let Some(fence) = fences.channels.get_mut(channel) else {
        return;
    };
    fence.pending_activations.remove(&sequence);
    reconcile_worker_channel_state(fences, channel);
}

fn commit_worker_channel_destroy(
    fences: &mut WorkerLifecycleFences,
    channel: &str,
    sequence: u64,
) -> bool {
    let Some(fence) = fences.channels.get(channel) else {
        return false;
    };
    if fence.sequence != sequence {
        return false;
    }
    if fence.state != ChannelLifecycleState::Retired {
        return false;
    }
    if !fence.pending_activations.is_empty() {
        return false;
    }
    if fence.retired_sequence != Some(sequence) {
        return false;
    }
    remove_worker_channel_session_fences(fences, channel);
    let fence = fences
        .channels
        .get_mut(channel)
        .expect("committed worker channel retirement remains present");
    fence.materialized_sequence = None;
    true
}

fn reconcile_worker_channel_state(fences: &mut WorkerLifecycleFences, channel: &str) {
    let resolution = fences
        .channels
        .get(channel)
        .and_then(resolve_worker_channel_state);
    let Some((sequence, state)) = resolution else {
        remove_channel_lifecycle_expiry(fences, channel);
        assert!(fences.channels.remove(channel).is_some());
        return;
    };
    if state == ChannelLifecycleState::Active {
        remove_channel_lifecycle_expiry(fences, channel);
    }
    let fence = fences
        .channels
        .get_mut(channel)
        .expect("resolved worker channel lifecycle remains present");
    fence.sequence = sequence;
    fence.state = state;
}

fn resolve_worker_channel_state(
    fence: &ChannelLifecycleFence,
) -> Option<(u64, ChannelLifecycleState)> {
    let pending = fence.pending_activations.iter().copied().max();
    let committed = match (fence.materialized_sequence, fence.retired_sequence) {
        (Some(active), Some(retired)) if active > retired => {
            Some((active, ChannelLifecycleState::Active))
        }
        (Some(_), Some(retired)) => Some((retired, ChannelLifecycleState::Retired)),
        (Some(active), None) => Some((active, ChannelLifecycleState::Active)),
        (None, Some(retired)) => Some((retired, ChannelLifecycleState::Retired)),
        (None, None) => None,
    };
    match (pending, committed) {
        (Some(pending), Some((committed, state))) if committed >= pending => {
            Some((committed, state))
        }
        (Some(pending), committed) => Some((
            pending,
            ChannelLifecycleState::Pending {
                reactivation_required: committed
                    .is_some_and(|(_, state)| state == ChannelLifecycleState::Retired),
            },
        )),
        (None, committed) => committed,
    }
}

fn observe_worker_channel_lifecycle(
    fences: &mut WorkerLifecycleFences,
    observation: ChannelLifecycleObservation<'_>,
) -> Result<(), LifecycleFenceError> {
    if fences
        .channels
        .get(observation.channel)
        .is_some_and(|fence| fence.sequence > observation.sequence)
    {
        return Err(LifecycleFenceError::Stale);
    }
    if !fences.channels.contains_key(observation.channel)
        && fences.channels.len() >= fences.channels_max
    {
        return Err(LifecycleFenceError::CapacityExhausted);
    }
    replace_channel_lifecycle_fence(fences, observation);
    Ok(())
}

fn worker_session_add_permitted(
    fences: &mut WorkerLifecycleFences,
    retirement_key: SessionRetirementKey,
    sequence: u64,
    generation: u64,
    now: Duration,
) -> Result<(), LifecycleFenceError> {
    match fences.channels.get(retirement_key.channel.as_ref()) {
        Some(fence) if fence.sequence > sequence => return Err(LifecycleFenceError::Stale),
        Some(fence)
            if matches!(
                fence.state,
                ChannelLifecycleState::Retired
                    | ChannelLifecycleState::Pending {
                        reactivation_required: true
                    }
            ) =>
        {
            return Err(LifecycleFenceError::Retired);
        }
        _ => {}
    }
    let channel_reserved = !fences
        .channels
        .contains_key(retirement_key.channel.as_ref());
    if channel_reserved {
        observe_worker_channel_lifecycle(
            fences,
            ChannelLifecycleObservation {
                channel: retirement_key.channel.as_ref(),
                sequence,
                retired: false,
                now,
            },
        )?;
    }
    if let Some(fence) = fences.sessions.get_mut(&retirement_key) {
        if fence.state != SessionLifecycleState::Vacant && fence.generation >= generation {
            if channel_reserved {
                rollback_worker_channel_activation(
                    fences,
                    retirement_key.channel.as_ref(),
                    sequence,
                );
            }
            return Err(LifecycleFenceError::Stale);
        }
        fence.pending_adds.insert(sequence);
        return Ok(());
    }
    if fences.sessions.len() >= fences.sessions_max {
        if channel_reserved {
            rollback_worker_channel_activation(fences, retirement_key.channel.as_ref(), sequence);
        }
        return Err(LifecycleFenceError::CapacityExhausted);
    }
    let expiry_id = next_worker_lifecycle_expiry_id(fences);
    let expires_at = now + WORKER_LIFECYCLE_FENCE_TTL;
    assert!(
        fences
            .session_expiries
            .insert((expires_at, expiry_id), retirement_key.clone())
            .is_none()
    );
    assert!(
        fences
            .sessions
            .insert(
                retirement_key.clone(),
                SessionLifecycleFence {
                    generation: 0,
                    state: SessionLifecycleState::Vacant,
                    pending_adds: HashSet::from([sequence]),
                    expires_at: Some(expires_at),
                    expiry_id: Some(expiry_id),
                },
            )
            .is_none()
    );
    insert_worker_session_index(fences, &retirement_key);
    Ok(())
}

fn remove_session_lifecycle_expiry(
    fences: &mut WorkerLifecycleFences,
    retirement_key: &SessionRetirementKey,
) {
    let Some(fence) = fences.sessions.get_mut(retirement_key) else {
        return;
    };
    let expires_at = fence.expires_at.take();
    let expiry_id = fence.expiry_id.take();
    match (expires_at, expiry_id) {
        (Some(expires_at), Some(expiry_id)) => {
            assert!(
                fences
                    .session_expiries
                    .remove(&(expires_at, expiry_id))
                    .is_some()
            );
        }
        (None, None) => {}
        _ => unreachable!("worker session expiry fields share presence"),
    }
}

fn insert_worker_session_index(
    fences: &mut WorkerLifecycleFences,
    retirement_key: &SessionRetirementKey,
) {
    let channel_sessions = fences
        .sessions_by_channel
        .entry(Arc::clone(&retirement_key.channel))
        .or_default();
    assert!(channel_sessions.insert(retirement_key.clone()));
    assert!(channel_sessions.len() <= fences.sessions_max);
}

fn remove_worker_session_index(
    fences: &mut WorkerLifecycleFences,
    retirement_key: &SessionRetirementKey,
) {
    let Some(channel_sessions) = fences
        .sessions_by_channel
        .get_mut(retirement_key.channel.as_ref())
    else {
        unreachable!("worker session fence must be indexed by channel")
    };
    assert!(channel_sessions.remove(retirement_key));
    if channel_sessions.is_empty() {
        assert!(
            fences
                .sessions_by_channel
                .remove(retirement_key.channel.as_ref())
                .is_some()
        );
    }
}

fn remove_worker_session_fence(
    fences: &mut WorkerLifecycleFences,
    retirement_key: &SessionRetirementKey,
) {
    remove_session_lifecycle_expiry(fences, retirement_key);
    assert!(fences.sessions.remove(retirement_key).is_some());
    remove_worker_session_index(fences, retirement_key);
}

fn remove_worker_channel_session_fences(fences: &mut WorkerLifecycleFences, channel: &str) {
    let Some(keys) = fences.sessions_by_channel.remove(channel) else {
        return;
    };
    assert!(keys.len() <= fences.sessions_max);
    for key in keys {
        remove_session_lifecycle_expiry(fences, &key);
        assert!(fences.sessions.remove(&key).is_some());
    }
}

fn remove_vacant_worker_session_if_unclaimed(
    fences: &mut WorkerLifecycleFences,
    retirement_key: &SessionRetirementKey,
) {
    let remove = fences.sessions.get(retirement_key).is_some_and(|fence| {
        fence.state == SessionLifecycleState::Vacant && fence.pending_adds.is_empty()
    });
    if remove {
        remove_worker_session_fence(fences, retirement_key);
    }
}

fn replace_session_lifecycle_fence(
    fences: &mut WorkerLifecycleFences,
    retirement_key: SessionRetirementKey,
    generation: u64,
    now: Duration,
) -> Result<(), LifecycleFenceError> {
    if !fences.sessions.contains_key(&retirement_key)
        && fences.sessions.len() >= fences.sessions_max
    {
        return Err(LifecycleFenceError::CapacityExhausted);
    }
    let insert_index = !fences.sessions.contains_key(&retirement_key);
    let effective_generation = fences
        .sessions
        .get(&retirement_key)
        .map(|fence| fence.generation.max(generation))
        .unwrap_or(generation);
    remove_session_lifecycle_expiry(fences, &retirement_key);
    let expiry_id = next_worker_lifecycle_expiry_id(fences);
    let expires_at = now + WORKER_LIFECYCLE_FENCE_TTL;
    assert!(
        fences
            .session_expiries
            .insert((expires_at, expiry_id), retirement_key.clone())
            .is_none()
    );
    fences.sessions.insert(
        retirement_key.clone(),
        SessionLifecycleFence {
            generation: effective_generation,
            state: SessionLifecycleState::Retired,
            pending_adds: HashSet::new(),
            expires_at: Some(expires_at),
            expiry_id: Some(expiry_id),
        },
    );
    if insert_index {
        insert_worker_session_index(fences, &retirement_key);
    }
    Ok(())
}
