// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use crate::sfu::dave_seal::{DAVE_SEAL_HOLD_MAX, DaveSealAdmit};

impl Channel {
    pub(super) fn hold_dave_seal_for_joiner(
        &mut self,
        subscriber: &SessionKey,
        executed_at: Instant,
        now: Instant,
    ) {
        let until = now + DAVE_SEAL_HOLD_MAX;
        let owed: Vec<(SessionHandle, u64)> = self
            .sessions
            .iter_sessions()
            .filter(|publisher| publisher.key != *subscriber)
            .filter(|publisher| {
                publisher.dave_seal.observed() && !publisher.dave_seal.began_since(executed_at)
            })
            .filter_map(|publisher| {
                let handle = self.sessions.handle_for_key(&publisher.key)?;
                Some((handle, publisher.dave_seal.generation() + 1))
            })
            .collect();
        let session_count = self.sessions.session_count();
        let Some(session) = self.sessions.get_mut(subscriber) else {
            return;
        };
        for (publisher, required) in owed {
            session.dave_holds.hold(publisher, required, until);
        }
        assert!(session.dave_holds.len() < session_count);
        if let Some(expires_at) = session.dave_holds.expires_at() {
            self.note_dave_seal_expiry(expires_at);
        }
    }

    fn note_dave_seal_expiry(&mut self, expires_at: Instant) {
        let due = &mut self.maintenance.dave_holds_due;
        *due = Some(due.map_or(expires_at, |at| at.min(expires_at)));
    }

    pub(super) fn expire_dave_seal_holds(&mut self, now: Instant) {
        if self.maintenance.dave_holds_due.is_none_or(|at| now < at) {
            return;
        }
        let subscribers: Vec<SessionKey> = self
            .sessions
            .iter_sessions()
            .filter(|session| !session.dave_holds.is_empty())
            .map(|session| session.key.clone())
            .collect();
        let mut due: Option<Instant> = None;
        for subscriber in subscribers {
            let Some(session) = self.sessions.get_mut(&subscriber) else {
                continue;
            };
            let sweep = session.dave_holds.expire(now);
            if let Some(expires_at) = session.dave_holds.expires_at() {
                due = Some(due.map_or(expires_at, |at| at.min(expires_at)));
            }
            if sweep {
                self.request_pending_admission_keyframes(&subscriber, now);
            }
        }
        assert!(due.is_none_or(|at| now < at));
        self.maintenance.dave_holds_due = due;
    }

    pub(super) fn release_dave_seal_holds(
        &mut self,
        publisher: &SessionKey,
        generation: u64,
        now: Instant,
    ) {
        let Some(publisher) = self.sessions.handle_for_key(publisher) else {
            return;
        };
        let subscribers: Vec<SessionKey> = self
            .sessions
            .iter_sessions()
            .filter(|session| !session.dave_holds.is_empty())
            .map(|session| session.key.clone())
            .collect();
        for subscriber in subscribers {
            let sweep = self
                .sessions
                .get_mut(&subscriber)
                .is_some_and(|session| session.dave_holds.release(publisher, generation, now));
            if sweep {
                self.request_pending_admission_keyframes(&subscriber, now);
            }
        }
    }

    pub(super) fn forget_dave_seal_publisher(&mut self, publisher: SessionHandle) {
        let subscribers: Vec<SessionKey> = self
            .sessions
            .iter_sessions()
            .filter(|session| !session.dave_holds.is_empty())
            .map(|session| session.key.clone())
            .collect();
        for subscriber in subscribers {
            if let Some(session) = self.sessions.get_mut(&subscriber) {
                session.dave_holds.forget(publisher);
            }
        }
    }

    pub(super) fn dave_seal_holds_back(
        &self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
        now: Instant,
    ) -> bool {
        let Some(session) = self.sessions.get(subscriber) else {
            return false;
        };
        !session.dave_holds.is_empty()
            && self
                .sessions
                .handle_for_key(publisher)
                .is_some_and(|publisher| session.dave_holds.holds_back(publisher, now))
    }

    pub(super) fn admit_dave_seal(
        &mut self,
        subscriber: SessionHandle,
        publisher: SessionHandle,
        generation: u64,
        now: Instant,
    ) -> DaveSealAdmit {
        self.sessions
            .get_handle_mut(subscriber)
            .map_or(DaveSealAdmit::PASS, |session| {
                session.dave_holds.admit(publisher, generation, now)
            })
    }
}
