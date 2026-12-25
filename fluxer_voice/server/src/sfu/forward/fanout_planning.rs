// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{
    Channel, ForwardFanoutContinuation, ForwardFanoutProgress, ForwardFanoutRange,
    PublisherMediaKey, SessionKey, TrackSource,
};

impl Channel {
    pub(super) fn fanout_start(
        &self,
        publisher: &SessionKey,
        source: TrackSource,
        broadcast_mic: bool,
    ) -> Option<ForwardFanoutRange> {
        let cursor_key = PublisherMediaKey {
            publisher: publisher.clone(),
            source,
        };
        if broadcast_mic {
            return self.broadcast_fanout_start(&cursor_key);
        }
        self.explicit_fanout_start(&cursor_key)
    }

    fn broadcast_fanout_start(&self, cursor_key: &PublisherMediaKey) -> Option<ForwardFanoutRange> {
        let upper_bound = self.sinks.connected_media.receiver_upper_sequence()?;
        let cursor = self.fanout.broadcast_start(cursor_key);
        if let Some(cursor) = cursor
            && cursor < upper_bound
        {
            return Some(ForwardFanoutRange::Broadcast {
                upper_bound,
                wrap_upper_bound: Some(cursor),
                after: Some(cursor),
            });
        }
        Some(ForwardFanoutRange::Broadcast {
            upper_bound,
            wrap_upper_bound: None,
            after: None,
        })
    }

    fn explicit_fanout_start(&self, cursor_key: &PublisherMediaKey) -> Option<ForwardFanoutRange> {
        let subscribers = self.sinks.wants.get(&cursor_key.publisher)?;
        let upper_bound = subscribers
            .last_key_value()
            .map(|(subscriber, _)| subscriber.clone())?;
        let cursor = self
            .fanout
            .explicit_start(cursor_key)
            .filter(|cursor| subscribers.contains_key(*cursor));
        if let Some(cursor) = cursor
            && cursor < &upper_bound
        {
            return Some(ForwardFanoutRange::Explicit {
                upper_bound,
                wrap_upper_bound: Some(cursor.clone()),
                after: Some(cursor.clone()),
            });
        }
        Some(ForwardFanoutRange::Explicit {
            upper_bound,
            wrap_upper_bound: None,
            after: None,
        })
    }

    pub(super) fn advance_fanout(
        &mut self,
        mut continuation: ForwardFanoutContinuation,
        progress: ForwardFanoutProgress,
    ) -> Option<ForwardFanoutContinuation> {
        let cursor_key = PublisherMediaKey {
            publisher: continuation.publisher.clone(),
            source: continuation.source,
        };
        match progress {
            ForwardFanoutProgress::Broadcast {
                next_after,
                has_more,
            } => self.advance_broadcast_fanout(
                &mut continuation.range,
                cursor_key,
                next_after,
                has_more,
            ),
            ForwardFanoutProgress::Explicit {
                next_after,
                has_more,
            } => self.advance_explicit_fanout(
                &mut continuation.range,
                cursor_key,
                next_after,
                has_more,
            ),
            ForwardFanoutProgress::Targeted => return None,
        }
        .then_some(continuation)
    }

    fn advance_broadcast_fanout(
        &mut self,
        range: &mut ForwardFanoutRange,
        cursor_key: PublisherMediaKey,
        next_after: Option<u64>,
        has_more: bool,
    ) -> bool {
        if let Some(next_after) = next_after {
            self.fanout
                .record_broadcast_progress(cursor_key, next_after);
        }
        let ForwardFanoutRange::Broadcast {
            upper_bound,
            wrap_upper_bound,
            after,
        } = range
        else {
            unreachable!("broadcast progress requires a broadcast range")
        };
        if has_more {
            *after = next_after;
            return true;
        }
        let Some(wrap_upper_bound) = wrap_upper_bound.take() else {
            return false;
        };
        *upper_bound = wrap_upper_bound;
        *after = None;
        true
    }

    fn advance_explicit_fanout(
        &mut self,
        range: &mut ForwardFanoutRange,
        cursor_key: PublisherMediaKey,
        next_after: Option<SessionKey>,
        has_more: bool,
    ) -> bool {
        if let Some(next_after) = &next_after {
            self.fanout
                .record_explicit_progress(cursor_key, next_after.clone());
        }
        let ForwardFanoutRange::Explicit {
            upper_bound,
            wrap_upper_bound,
            after,
        } = range
        else {
            unreachable!("explicit progress requires an explicit range")
        };
        if has_more {
            *after = next_after;
            return true;
        }
        let Some(wrap_upper_bound) = wrap_upper_bound.take() else {
            return false;
        };
        *upper_bound = wrap_upper_bound;
        *after = None;
        true
    }
}
