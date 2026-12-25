// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ops::Bound;

use super::{
    Channel, FORWARD_FANOUT_PAGE_MAX, ForwardFanoutProgress, ForwardFanoutRange, SessionHandle,
    SessionKey,
};

impl Channel {
    pub(super) fn traverse_fanout_targets(
        &self,
        range: &ForwardFanoutRange,
        publisher: &SessionKey,
        subscribers: &mut Vec<SessionHandle>,
    ) -> Option<ForwardFanoutProgress> {
        subscribers.clear();
        assert!(subscribers.capacity() >= FORWARD_FANOUT_PAGE_MAX);
        match range {
            ForwardFanoutRange::Broadcast {
                upper_bound, after, ..
            } => self.traverse_broadcast_targets(*upper_bound, *after, subscribers),
            ForwardFanoutRange::Explicit {
                upper_bound, after, ..
            } => {
                self.traverse_explicit_targets(publisher, upper_bound, after.as_ref(), subscribers)
            }
            ForwardFanoutRange::Targeted(targets) => {
                assert!(targets.len() <= FORWARD_FANOUT_PAGE_MAX);
                subscribers.extend_from_slice(targets);
                Some(ForwardFanoutProgress::Targeted)
            }
        }
    }

    fn traverse_broadcast_targets(
        &self,
        upper_bound: u64,
        after: Option<u64>,
        subscribers: &mut Vec<SessionHandle>,
    ) -> Option<ForwardFanoutProgress> {
        if after.is_some_and(|after| after >= upper_bound) {
            return None;
        }
        let next_after = self.sinks.connected_media.fill_receiver_page(
            after,
            upper_bound,
            FORWARD_FANOUT_PAGE_MAX,
            subscribers,
        );
        let has_more = next_after.is_some_and(|last| last < upper_bound);
        Some(ForwardFanoutProgress::Broadcast {
            next_after,
            has_more,
        })
    }

    fn traverse_explicit_targets(
        &self,
        publisher: &SessionKey,
        upper_bound: &SessionKey,
        after: Option<&SessionKey>,
        subscribers: &mut Vec<SessionHandle>,
    ) -> Option<ForwardFanoutProgress> {
        if after.is_some_and(|after| after >= upper_bound) {
            return None;
        }
        let publisher_subscribers = self.sinks.wants.get(publisher)?;
        let lower = after.map_or(Bound::Unbounded, Bound::Excluded);
        let mut last_subscriber = None;
        for (subscriber, _) in publisher_subscribers
            .range((lower, Bound::Included(upper_bound)))
            .take(FORWARD_FANOUT_PAGE_MAX)
        {
            last_subscriber = Some(subscriber);
            if let Some(handle) = self.sessions.handle_for_key(subscriber) {
                subscribers.push(handle);
            }
        }
        let next_after = last_subscriber.cloned();
        let has_more = next_after.as_ref().is_some_and(|last| last < upper_bound);
        Some(ForwardFanoutProgress::Explicit {
            next_after,
            has_more,
        })
    }
}
