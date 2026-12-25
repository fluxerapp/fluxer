// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

impl Channel {
    pub(super) fn housekeeping_work_pending(&self, now: Instant) -> bool {
        self.tracking.expiry_phase.is_some() || self.broadcast_microphone.grace_due(now)
    }

    pub(super) fn advance_housekeeping(&mut self, now: Instant, limit: usize) -> usize {
        assert!(limit > 0);
        let grace_pending = self.broadcast_microphone.grace_due(now);
        let media_pending = self.tracking.expiry_phase.is_some();
        match (grace_pending, media_pending) {
            (true, true) => {
                if limit == 1 {
                    self.maintenance.housekeeping_grace_next =
                        !self.maintenance.housekeeping_grace_next;
                    if self.maintenance.housekeeping_grace_next {
                        return self.expire_broadcast_mic_grace(now, limit);
                    }
                    return self.advance_stale_media_tracking_expiry(now, limit);
                }
                let grace_limit = limit.div_ceil(2);
                let media_limit = limit - grace_limit;
                let grace_work = self.expire_broadcast_mic_grace(now, grace_limit);
                let media_work = self.advance_stale_media_tracking_expiry(now, media_limit);
                let completed = grace_work
                    .checked_add(media_work)
                    .expect("channel housekeeping work count overflow");
                assert!(completed <= limit);
                completed
            }
            (true, false) => self.expire_broadcast_mic_grace(now, limit),
            (false, true) => self.advance_stale_media_tracking_expiry(now, limit),
            (false, false) => 0,
        }
    }
}
