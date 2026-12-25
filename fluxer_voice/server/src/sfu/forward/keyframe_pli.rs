// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap};
use std::time::{Duration, Instant};

use super::{KEYFRAME_PLI_COALESCE_INTERVAL, NODE_KEYFRAME_TAG};

const KEYFRAME_PLI_TRACKING_MAX: usize = 65_536;
const KEYFRAME_PLI_STALE: Duration = Duration::from_secs(30);
const KEYFRAME_PLI_EXPIRY_PURGE_MAX: usize = 64;

struct KeyframePliEntry {
    last: Instant,
    expires_at: Instant,
    expiry_id: u64,
}

#[derive(Debug, Clone, Copy)]
struct NodeKeyframeTag {
    requested_at: Instant,
    latched: Option<(u32, Instant)>,
}

impl NodeKeyframeTag {
    fn stale(&self, now: Instant) -> bool {
        let since = self.latched.map_or(self.requested_at, |(_, at)| at);
        now.saturating_duration_since(since) >= KEYFRAME_PLI_STALE
    }
}

#[derive(Default)]
pub(super) struct KeyframePliTracker {
    entries: HashMap<u32, KeyframePliEntry>,
    expiries: BTreeMap<(Instant, u64), u32>,
    next_expiry_id: u64,
    intervals: HashMap<u32, Duration>,
    tags: HashMap<u32, NodeKeyframeTag>,
}

impl KeyframePliTracker {
    pub(super) fn set_coalesce_interval(&mut self, media_ssrc: u32, interval: Duration) {
        assert!(media_ssrc != 0);
        assert!(interval >= KEYFRAME_PLI_COALESCE_INTERVAL);
        self.intervals.insert(media_ssrc, interval);
    }

    pub(super) fn clear_coalesce_interval(&mut self, media_ssrc: u32) {
        self.intervals.remove(&media_ssrc);
    }

    pub(super) fn should_relay(&self, media_ssrc: u32, now: Instant) -> bool {
        if media_ssrc == 0 {
            return false;
        }
        let Some(entry) = self.entries.get(&media_ssrc) else {
            return true;
        };
        now.saturating_duration_since(entry.last)
            >= self
                .intervals
                .get(&media_ssrc)
                .copied()
                .unwrap_or(KEYFRAME_PLI_COALESCE_INTERVAL)
    }

    pub(super) fn relayed(&self, media_ssrc: u32) -> bool {
        self.entries.contains_key(&media_ssrc)
    }

    pub(super) fn node_requested_keyframe(
        &mut self,
        media_ssrc: u32,
        timestamp: u32,
        now: Instant,
    ) -> bool {
        let Some(tag) = self.tags.get_mut(&media_ssrc) else {
            return false;
        };
        if let Some((latched, _)) = tag.latched {
            return latched == timestamp && !tag.stale(now);
        }
        if now.saturating_duration_since(tag.requested_at) > NODE_KEYFRAME_TAG {
            return false;
        }
        tag.latched = Some((timestamp, now));
        true
    }

    pub(super) fn forget_relay(&mut self, media_ssrc: u32) {
        if let Some(entry) = self.entries.remove(&media_ssrc) {
            assert!(
                self.expiries
                    .remove(&(entry.expires_at, entry.expiry_id))
                    .is_some()
            );
        }
    }

    pub(super) fn forget_relay_before(&mut self, media_ssrc: u32, since: Instant) {
        if self
            .entries
            .get(&media_ssrc)
            .is_some_and(|entry| entry.last < since)
        {
            self.forget_relay(media_ssrc);
        }
    }

    fn tag_request(&mut self, media_ssrc: u32, now: Instant) {
        if !self.tags.contains_key(&media_ssrc) && self.tags.len() >= KEYFRAME_PLI_TRACKING_MAX {
            self.tags.retain(|_, tag| !tag.stale(now));
            if self.tags.len() >= KEYFRAME_PLI_TRACKING_MAX
                && let Some(oldest) = self
                    .tags
                    .iter()
                    .min_by_key(|(_, tag)| tag.requested_at)
                    .map(|(ssrc, _)| *ssrc)
            {
                self.tags.remove(&oldest);
            }
        }
        self.tags.insert(
            media_ssrc,
            NodeKeyframeTag {
                requested_at: now,
                latched: None,
            },
        );
    }

    pub(super) fn record_relay(&mut self, media_ssrc: u32, now: Instant) {
        assert!(media_ssrc != 0);
        self.forget_relay(media_ssrc);
        self.tag_request(media_ssrc, now);
        self.purge_expired(now);
        if self.entries.len() >= KEYFRAME_PLI_TRACKING_MAX {
            self.evict_oldest();
        }
        self.next_expiry_id = self
            .next_expiry_id
            .checked_add(1)
            .expect("keyframe PLI expiry identifier exhausted");
        let expiry_id = self.next_expiry_id;
        let expires_at = now + KEYFRAME_PLI_STALE;
        assert!(
            self.expiries
                .insert((expires_at, expiry_id), media_ssrc)
                .is_none()
        );
        assert!(
            self.entries
                .insert(
                    media_ssrc,
                    KeyframePliEntry {
                        last: now,
                        expires_at,
                        expiry_id,
                    },
                )
                .is_none()
        );
    }

    pub(super) fn remove(&mut self, media_ssrc: &u32) {
        self.forget_relay(*media_ssrc);
        self.tags.remove(media_ssrc);
    }

    pub(super) fn purge_expired(&mut self, now: Instant) {
        for _ in 0..KEYFRAME_PLI_EXPIRY_PURGE_MAX {
            let Some((&(expires_at, expiry_id), _)) = self.expiries.first_key_value() else {
                break;
            };
            if now < expires_at {
                break;
            }
            let (_, media_ssrc) = self
                .expiries
                .pop_first()
                .expect("observed keyframe PLI expiry remains present");
            if self
                .entries
                .get(&media_ssrc)
                .is_some_and(|entry| entry.expiry_id == expiry_id)
            {
                self.entries.remove(&media_ssrc);
            }
        }
    }

    pub(super) fn evict_oldest(&mut self) {
        let Some(((_, expiry_id), media_ssrc)) = self.expiries.pop_first() else {
            return;
        };
        if self
            .entries
            .get(&media_ssrc)
            .is_some_and(|entry| entry.expiry_id == expiry_id)
        {
            self.entries.remove(&media_ssrc);
        }
    }
}
