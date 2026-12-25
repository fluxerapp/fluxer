// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Instant;
use tokio::sync::{OwnedSemaphorePermit, Semaphore, TryAcquireError};

use crate::sfu::session::{
    DeclaredSsrcs, SESSION_ALIASES_MAX, Session, SessionError, SessionKey, TrackSource,
    VIDEO_LAYERS_MAX, VideoLayer, VideoLayerAssignment,
};

const VIDEO_ALIAS_CAPACITY: usize = VIDEO_LAYERS_MAX * 2 * 2;

#[derive(Clone)]
pub(crate) struct ProvisionedSessionCapacity {
    permits: Arc<Semaphore>,
    held: Arc<AtomicUsize>,
}

pub(crate) struct ProvisionedSessionPermit {
    owner: Arc<Semaphore>,
    held: Arc<AtomicUsize>,
    _permit: OwnedSemaphorePermit,
}

impl Drop for ProvisionedSessionPermit {
    fn drop(&mut self) {
        let previous = self.held.fetch_sub(1, Ordering::Relaxed);
        assert!(previous > 0);
    }
}

impl ProvisionedSessionCapacity {
    pub(crate) fn new(limit: usize) -> Self {
        assert!(limit > 0);
        Self {
            permits: Arc::new(Semaphore::new(limit)),
            held: Arc::default(),
        }
    }

    pub(crate) fn for_worker(&self) -> Self {
        Self {
            permits: Arc::clone(&self.permits),
            held: Arc::default(),
        }
    }

    pub(crate) fn held(&self) -> usize {
        self.held.load(Ordering::Relaxed)
    }

    pub(crate) fn try_acquire(&self) -> Result<ProvisionedSessionPermit, SessionError> {
        let owner = Arc::clone(&self.permits);
        let permit = match Arc::clone(&owner).try_acquire_owned() {
            Ok(permit) => permit,
            Err(TryAcquireError::NoPermits) => return Err(SessionError::CapacityExhausted),
            Err(TryAcquireError::Closed) => {
                unreachable!("provisioned session capacity is never closed")
            }
        };
        self.held.fetch_add(1, Ordering::Relaxed);
        Ok(ProvisionedSessionPermit {
            owner,
            held: Arc::clone(&self.held),
            _permit: permit,
        })
    }

    fn acquire_or_accept(
        &self,
        transferred: Option<ProvisionedSessionPermit>,
    ) -> Result<ProvisionedSessionPermit, SessionError> {
        let Some(permit) = transferred else {
            return self.try_acquire();
        };
        assert!(Arc::ptr_eq(&self.permits, &permit.owner));
        assert!(Arc::ptr_eq(&self.held, &permit.held));
        Ok(permit)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SessionHandle {
    slot: usize,
    generation: u64,
}

struct SessionSlot {
    generation: u64,
    session: Session,
    capacity_permit: ProvisionedSessionPermit,
}

pub struct SessionTable {
    capacity: ProvisionedSessionCapacity,
    by_ssrc: HashMap<u32, SessionHandle>,
    by_key: HashMap<SessionKey, SessionHandle>,
    slots: Vec<Option<SessionSlot>>,
    slot_generations: Vec<u64>,
    free_slots: Vec<usize>,
    active_slots: Vec<usize>,
    active_positions: Vec<usize>,
    aliases: HashMap<u32, Vec<u32>>,
}

pub struct RemovedSession {
    pub handle: SessionHandle,
    pub session: Session,
    pub(crate) capacity_permit: ProvisionedSessionPermit,
}

impl SessionTable {
    pub(crate) fn new(capacity: ProvisionedSessionCapacity) -> Self {
        Self {
            capacity,
            by_ssrc: HashMap::new(),
            by_key: HashMap::new(),
            slots: Vec::new(),
            slot_generations: Vec::new(),
            free_slots: Vec::new(),
            active_slots: Vec::new(),
            active_positions: Vec::new(),
            aliases: HashMap::new(),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.by_key.is_empty()
    }

    pub fn session_count(&self) -> usize {
        self.by_key.len()
    }

    pub(crate) fn insert(
        &mut self,
        session: Session,
        transferred_permit: Option<ProvisionedSessionPermit>,
    ) -> Result<(), SessionError> {
        if self.by_key.contains_key(&session.key) {
            return Err(SessionError::DuplicateSessionKey);
        }
        if self.by_ssrc.contains_key(&session.base_ssrc) {
            return Err(SessionError::DuplicateSsrc(session.base_ssrc));
        }
        assert!(session.base_ssrc != 0);
        let key = session.key.clone();
        let base_ssrc = session.base_ssrc;
        let capacity_permit = self.capacity.acquire_or_accept(transferred_permit)?;
        let handle = self.insert_slot(session, capacity_permit);
        assert!(self.by_ssrc.insert(base_ssrc, handle).is_none());
        assert!(self.by_key.insert(key, handle).is_none());
        Ok(())
    }

    fn insert_slot(
        &mut self,
        session: Session,
        capacity_permit: ProvisionedSessionPermit,
    ) -> SessionHandle {
        if let Some(slot) = self.free_slots.pop() {
            let generation = self.slot_generations[slot]
                .checked_add(1)
                .expect("session slot generation must not exhaust u64");
            self.slot_generations[slot] = generation;
            assert!(self.slots[slot].is_none());
            self.slots[slot] = Some(SessionSlot {
                generation,
                session,
                capacity_permit,
            });
            self.activate_slot(slot);
            return SessionHandle { slot, generation };
        }
        let slot = self.slots.len();
        let generation = 1;
        self.slot_generations.push(generation);
        self.active_positions.push(usize::MAX);
        self.slots.push(Some(SessionSlot {
            generation,
            session,
            capacity_permit,
        }));
        self.activate_slot(slot);
        SessionHandle { slot, generation }
    }

    fn activate_slot(&mut self, slot: usize) {
        assert!(slot < self.active_positions.len());
        assert_eq!(self.active_positions[slot], usize::MAX);
        self.active_positions[slot] = self.active_slots.len();
        self.active_slots.push(slot);
    }

    fn deactivate_slot(&mut self, slot: usize) {
        let position = std::mem::replace(&mut self.active_positions[slot], usize::MAX);
        assert_ne!(position, usize::MAX);
        let removed = self.active_slots.swap_remove(position);
        assert_eq!(removed, slot);
        if let Some(moved_slot) = self.active_slots.get(position).copied() {
            self.active_positions[moved_slot] = position;
        }
    }

    pub fn get_by_ssrc(&self, ssrc: u32) -> Option<&Session> {
        let handle = self.by_ssrc.get(&ssrc)?;
        self.get_handle(*handle)
    }

    pub fn handle_for_ssrc(&self, ssrc: u32) -> Option<SessionHandle> {
        self.by_ssrc.get(&ssrc).copied()
    }

    pub fn get_mut_by_ssrc(&mut self, ssrc: u32) -> Option<&mut Session> {
        let handle = *self.by_ssrc.get(&ssrc)?;
        self.get_handle_mut(handle)
    }

    pub fn get(&self, key: &SessionKey) -> Option<&Session> {
        let handle = self.by_key.get(key)?;
        self.get_handle(*handle)
    }

    pub fn iter_sessions(&self) -> impl Iterator<Item = &Session> {
        self.active_slots.iter().map(|slot| {
            &self.slots[*slot]
                .as_ref()
                .expect("active session slot must be occupied")
                .session
        })
    }

    pub fn user_session_keys(&self, user_id: &str) -> Vec<SessionKey> {
        self.by_key
            .keys()
            .filter(|key| &*key.user_id == user_id)
            .cloned()
            .collect()
    }

    pub fn get_mut(&mut self, key: &SessionKey) -> Option<&mut Session> {
        let handle = *self.by_key.get(key)?;
        self.get_handle_mut(handle)
    }

    pub fn handle_for_key(&self, key: &SessionKey) -> Option<SessionHandle> {
        self.by_key.get(key).copied()
    }

    pub fn get_handle(&self, handle: SessionHandle) -> Option<&Session> {
        let entry = self.slots.get(handle.slot)?.as_ref()?;
        if entry.generation == handle.generation {
            Some(&entry.session)
        } else {
            None
        }
    }

    pub fn get_handle_mut(&mut self, handle: SessionHandle) -> Option<&mut Session> {
        let entry = self.slots.get_mut(handle.slot)?.as_mut()?;
        if entry.generation == handle.generation {
            Some(&mut entry.session)
        } else {
            None
        }
    }

    pub fn remove(&mut self, key: &SessionKey) -> Option<RemovedSession> {
        let handle = self.by_key.remove(key)?;
        let slot = self
            .take_handle(handle)
            .expect("session key must reference a live session slot");
        let SessionSlot {
            generation,
            session,
            capacity_permit,
        } = slot;
        assert_eq!(generation, handle.generation);
        let base_ssrc = session.base_ssrc;
        assert_eq!(self.by_ssrc.remove(&base_ssrc), Some(handle));
        if let Some(aliases) = self.aliases.remove(&base_ssrc) {
            for alias in aliases {
                assert_eq!(self.by_ssrc.remove(&alias), Some(handle));
            }
        }
        Some(RemovedSession {
            handle,
            session,
            capacity_permit,
        })
    }

    fn take_handle(&mut self, handle: SessionHandle) -> Option<SessionSlot> {
        let entry = self.slots.get_mut(handle.slot)?.take()?;
        if entry.generation != handle.generation {
            self.slots[handle.slot] = Some(entry);
            return None;
        }
        self.deactivate_slot(handle.slot);
        self.free_slots.push(handle.slot);
        Some(entry)
    }

    pub fn remove_through_generation(
        &mut self,
        key: &SessionKey,
        generation: u64,
    ) -> Option<RemovedSession> {
        let session = self.get(key)?;
        if session.generation > generation {
            return None;
        }
        self.remove(key)
    }

    pub fn assign_video_layers(
        &mut self,
        key: &SessionKey,
        source: TrackSource,
        assignments: Vec<VideoLayerAssignment>,
        now: Instant,
    ) -> Result<(), SessionError> {
        assert!(source.is_video());
        let Some(session) = self.get(key) else {
            return Ok(());
        };
        let layers: Vec<VideoLayer> = assignments
            .into_iter()
            .map(|assignment| VideoLayer::new(assignment, now))
            .collect();
        let base_ssrc = session.base_ssrc;
        let desired_aliases = session_aliases(session, session.ssrcs, Some((source, &layers)))?;
        self.replace_aliases(base_ssrc, &desired_aliases)?;
        self.get_mut(key)
            .expect("session must remain live while assigning video layers")
            .set_video_layers(source, layers);
        Ok(())
    }

    pub fn declare_ssrcs(
        &mut self,
        key: &SessionKey,
        ssrcs: DeclaredSsrcs,
    ) -> Result<(), SessionError> {
        let Some(session) = self.get(key) else {
            return Ok(());
        };
        let base_ssrc = session.base_ssrc;
        let desired_aliases = session_aliases(session, ssrcs, None)?;
        self.replace_aliases(base_ssrc, &desired_aliases)?;
        self.get_mut(key)
            .expect("session must remain live while declaring ssrcs")
            .ssrcs = ssrcs;
        Ok(())
    }

    fn replace_aliases(
        &mut self,
        base_ssrc: u32,
        desired_aliases: &[u32],
    ) -> Result<(), SessionError> {
        let owner = self
            .by_ssrc
            .get(&base_ssrc)
            .copied()
            .ok_or(SessionError::NoSession(base_ssrc))?;
        for alias in desired_aliases {
            match self.by_ssrc.get(alias) {
                Some(existing) if *existing != owner => {
                    return Err(SessionError::DuplicateSsrc(*alias));
                }
                Some(_) | None => {}
            }
        }
        let previous_aliases = match self.aliases.get(&base_ssrc) {
            Some(aliases) => aliases.clone(),
            None => Vec::new(),
        };
        for alias in &previous_aliases {
            if !desired_aliases.contains(alias) {
                assert_eq!(self.by_ssrc.remove(alias), Some(owner));
            }
        }
        for alias in desired_aliases {
            if !previous_aliases.contains(alias) {
                assert!(self.by_ssrc.insert(*alias, owner).is_none());
            }
        }
        if desired_aliases.is_empty() {
            self.aliases.remove(&base_ssrc);
        } else {
            self.aliases.insert(base_ssrc, desired_aliases.to_vec());
        }
        Ok(())
    }
}

fn session_aliases(
    session: &Session,
    declared_ssrcs: DeclaredSsrcs,
    video_override: Option<(TrackSource, &[VideoLayer])>,
) -> Result<Vec<u32>, SessionError> {
    assert!(session.base_ssrc != 0);
    let mut aliases = Vec::with_capacity(SESSION_ALIASES_MAX);
    append_audio_alias(&mut aliases, session.base_ssrc, declared_ssrcs.audio)?;
    for alias in [
        declared_ssrcs.video,
        declared_ssrcs.rtx,
        declared_ssrcs.screen_audio,
        declared_ssrcs.screen_video,
    ] {
        append_alias(&mut aliases, session.base_ssrc, alias)?;
    }
    let mut video_alias_count = 0usize;
    for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
        let (layers, backup) = match video_override {
            Some((override_source, layers)) if override_source == source => (layers, None),
            _ if source == TrackSource::Camera => (
                session.video_layers_for(source),
                session.camera_backup_layer(),
            ),
            _ => (session.video_layers_for(source), None),
        };
        for layer in layers.iter().chain(backup) {
            video_alias_count = video_alias_count
                .checked_add(2)
                .expect("bounded video alias count must fit usize");
            append_alias(&mut aliases, session.base_ssrc, layer.ssrc)?;
            append_alias(&mut aliases, session.base_ssrc, layer.rtx_ssrc)?;
        }
    }
    assert!(video_alias_count <= VIDEO_ALIAS_CAPACITY);
    assert!(aliases.len() <= SESSION_ALIASES_MAX);
    Ok(aliases)
}

fn append_audio_alias(
    aliases: &mut Vec<u32>,
    base_ssrc: u32,
    audio_ssrc: u32,
) -> Result<(), SessionError> {
    assert!(base_ssrc != 0);
    assert!(aliases.len() <= SESSION_ALIASES_MAX);
    if audio_ssrc == 0 {
        return Ok(());
    }
    if audio_ssrc == base_ssrc {
        return Ok(());
    }
    append_alias(aliases, base_ssrc, audio_ssrc)
}

fn append_alias(
    aliases: &mut Vec<u32>,
    base_ssrc: u32,
    alias_ssrc: u32,
) -> Result<(), SessionError> {
    assert!(base_ssrc != 0);
    assert!(aliases.len() <= SESSION_ALIASES_MAX);
    if alias_ssrc == 0 {
        return Ok(());
    }
    if alias_ssrc == base_ssrc {
        return Err(SessionError::DuplicateSsrc(alias_ssrc));
    }
    if aliases.contains(&alias_ssrc) {
        return Err(SessionError::DuplicateSsrc(alias_ssrc));
    }
    if aliases.len() >= SESSION_ALIASES_MAX {
        return Err(SessionError::AliasesFull);
    }
    aliases.push(alias_ssrc);
    assert!(aliases.len() <= SESSION_ALIASES_MAX);
    Ok(())
}
