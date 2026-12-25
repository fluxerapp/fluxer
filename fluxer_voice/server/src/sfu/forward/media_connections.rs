// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap};

use crate::sfu::session_table::SessionHandle;

#[derive(Default)]
pub(super) struct ConnectedMediaSessions {
    connected_by_sequence: BTreeMap<u64, SessionHandle>,
    connected_sequence_by_handle: HashMap<SessionHandle, u64>,
    next_connected_sequence: u64,
    receivers_by_sequence: BTreeMap<u64, SessionHandle>,
    receiver_sequence_by_handle: HashMap<SessionHandle, u64>,
    next_receiver_sequence: u64,
}

impl ConnectedMediaSessions {
    pub(super) fn attach(&mut self, handle: SessionHandle, receive_enabled: bool) {
        self.detach(handle);
        self.next_connected_sequence = self
            .next_connected_sequence
            .checked_add(1)
            .expect("connected media session sequence exhausted");
        let sequence = self.next_connected_sequence;
        assert!(
            self.connected_sequence_by_handle
                .insert(handle, sequence)
                .is_none()
        );
        assert!(
            self.connected_by_sequence
                .insert(sequence, handle)
                .is_none()
        );
        if receive_enabled {
            self.enable_receive(handle);
        }
    }

    pub(super) fn detach(&mut self, handle: SessionHandle) {
        if let Some(sequence) = self.connected_sequence_by_handle.remove(&handle) {
            assert_eq!(self.connected_by_sequence.remove(&sequence), Some(handle));
        }
        self.disable_receive(handle);
    }

    pub(super) fn set_receive_enabled(&mut self, handle: SessionHandle, enabled: bool) {
        assert!(self.connected_sequence_by_handle.contains_key(&handle));
        if enabled {
            self.enable_receive(handle);
        } else {
            self.disable_receive(handle);
        }
    }

    fn enable_receive(&mut self, handle: SessionHandle) {
        if self.receiver_sequence_by_handle.contains_key(&handle) {
            return;
        }
        self.next_receiver_sequence = self
            .next_receiver_sequence
            .checked_add(1)
            .expect("media receiver delivery sequence exhausted");
        let sequence = self.next_receiver_sequence;
        assert!(
            self.receiver_sequence_by_handle
                .insert(handle, sequence)
                .is_none()
        );
        assert!(
            self.receivers_by_sequence
                .insert(sequence, handle)
                .is_none()
        );
    }

    fn disable_receive(&mut self, handle: SessionHandle) {
        let Some(sequence) = self.receiver_sequence_by_handle.remove(&handle) else {
            return;
        };
        assert_eq!(self.receivers_by_sequence.remove(&sequence), Some(handle));
    }

    pub(super) fn receiver_upper_sequence(&self) -> Option<u64> {
        self.receivers_by_sequence
            .last_key_value()
            .map(|(sequence, _)| *sequence)
    }

    pub(super) fn connected_upper_sequence(&self) -> Option<u64> {
        self.connected_by_sequence
            .last_key_value()
            .map(|(sequence, _)| *sequence)
    }

    pub(super) fn connected_after(
        &self,
        after: Option<u64>,
        through: u64,
    ) -> Option<(u64, SessionHandle)> {
        next_session_after(&self.connected_by_sequence, after, through)
    }

    pub(super) fn receiver_after(
        &self,
        after: Option<u64>,
        through: u64,
    ) -> Option<(u64, SessionHandle)> {
        next_session_after(&self.receivers_by_sequence, after, through)
    }

    pub(super) fn fill_receiver_page(
        &self,
        after: Option<u64>,
        through: u64,
        limit: usize,
        handles: &mut Vec<SessionHandle>,
    ) -> Option<u64> {
        assert!(limit > 0);
        assert!(handles.is_empty());
        assert!(handles.capacity() >= limit);
        let lower = after.map_or(std::ops::Bound::Unbounded, std::ops::Bound::Excluded);
        let mut next_after = None;
        for (sequence, handle) in self
            .receivers_by_sequence
            .range((lower, std::ops::Bound::Included(through)))
            .take(limit)
        {
            handles.push(*handle);
            next_after = Some(*sequence);
        }
        next_after
    }

    pub(super) fn connected_handles(&self) -> impl Iterator<Item = SessionHandle> + '_ {
        self.connected_by_sequence.values().copied()
    }
}

fn next_session_after(
    sessions: &BTreeMap<u64, SessionHandle>,
    after: Option<u64>,
    through: u64,
) -> Option<(u64, SessionHandle)> {
    let lower = after.map_or(std::ops::Bound::Unbounded, std::ops::Bound::Excluded);
    sessions
        .range((lower, std::ops::Bound::Included(through)))
        .next()
        .map(|(sequence, handle)| (*sequence, *handle))
}
