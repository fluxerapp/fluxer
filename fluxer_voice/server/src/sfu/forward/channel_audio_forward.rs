// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use std::cmp::Reverse;

use crate::qos::mode::QosMode;
use crate::sfu::qos::{ContentionAction, QosClass};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum AudioForwardStart {
    Forwarded,
    Capped,
    Waiting,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum MicAdmission {
    Admitted,
    NotSpeaking,
    Capped,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum FullUntil {
    Unknown,
    Change,
    Deadline(Instant),
}

type MicLiveness = Option<Option<Instant>>;

const SPEAKER_AGEING_STEP: Duration = Duration::from_secs(10);

#[derive(Debug, Clone, Copy)]
struct Waiter {
    start: u64,
    class: QosClass,
    heard_at: Option<Instant>,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct SpeakerQueueOrder {
    pub(super) mode: QosMode,
    pub(super) now: Instant,
}

type AgeingRank = (bool, i64, Reverse<Option<Instant>>, Reverse<u64>);

fn ageing_rank(waiter: &Waiter, now: Instant) -> AgeingRank {
    let Some(heard_at) = waiter.heard_at else {
        return (false, 0, Reverse(None), Reverse(waiter.start));
    };
    let waited = now.saturating_duration_since(heard_at);
    let steps = i64::try_from(waited.as_secs() / SPEAKER_AGEING_STEP.as_secs()).unwrap_or(i64::MAX);
    (
        true,
        i64::from(waiter.class.get()).saturating_add(steps),
        Reverse(Some(heard_at)),
        Reverse(waiter.start),
    )
}

pub(super) struct AudioForwardSlots {
    cap: Option<usize>,
    forwarded: HashSet<SessionKey>,
    waiting: BTreeMap<u64, SessionKey>,
    waiting_by_publisher: HashMap<SessionKey, Waiter>,
    next_start: u64,
    full_until: FullUntil,
    ageing_shadow: u64,
    ageing_applied: u64,
}

impl AudioForwardSlots {
    pub(super) fn new(cap: Option<u32>) -> Self {
        let cap = cap.map(|cap| usize::try_from(cap).expect("audio forward cap fits usize"));
        assert!(cap.is_none_or(|cap| cap > 0));
        Self {
            cap,
            forwarded: HashSet::new(),
            waiting: BTreeMap::new(),
            waiting_by_publisher: HashMap::new(),
            next_start: 0,
            full_until: FullUntil::Unknown,
            ageing_shadow: 0,
            ageing_applied: 0,
        }
    }

    pub(super) fn invalidate(&mut self) {
        self.full_until = FullUntil::Unknown;
    }

    fn take_ageing_differences(&mut self) -> (u64, u64) {
        let taken = (self.ageing_shadow, self.ageing_applied);
        self.ageing_shadow = 0;
        self.ageing_applied = 0;
        taken
    }

    fn still_full(&self, now: Instant) -> bool {
        match self.full_until {
            FullUntil::Unknown => false,
            FullUntil::Change => true,
            FullUntil::Deadline(deadline) => now < deadline,
        }
    }

    fn is_forwarded(&self, publisher: &SessionKey) -> bool {
        self.cap.is_none() || self.forwarded.contains(publisher)
    }

    fn start(
        &mut self,
        publisher: &SessionKey,
        priority: bool,
        class: QosClass,
        order: SpeakerQueueOrder,
        live: impl Fn(&SessionKey) -> MicLiveness,
    ) -> AudioForwardStart {
        let Some(cap) = self.cap else {
            return AudioForwardStart::Forwarded;
        };
        if self.forwarded.contains(publisher) {
            return AudioForwardStart::Forwarded;
        }
        if priority {
            self.leave_queue(publisher);
            self.forwarded.insert(publisher.clone());
            self.invalidate();
            return AudioForwardStart::Forwarded;
        }
        if let Some(waiter) = self.waiting_by_publisher.get_mut(publisher) {
            waiter.class = class;
            return AudioForwardStart::Waiting;
        }
        self.refill(&live, order);
        if self.forwarded.len() < cap {
            assert!(self.waiting.is_empty());
            self.forwarded.insert(publisher.clone());
            self.invalidate();
            return AudioForwardStart::Forwarded;
        }
        self.next_start = self
            .next_start
            .checked_add(1)
            .expect("audio forward start sequence exhausted");
        assert!(
            self.waiting
                .insert(self.next_start, publisher.clone())
                .is_none()
        );
        assert!(
            self.waiting_by_publisher
                .insert(
                    publisher.clone(),
                    Waiter {
                        start: self.next_start,
                        class,
                        heard_at: None,
                    }
                )
                .is_none()
        );
        AudioForwardStart::Capped
    }

    fn admit(
        &mut self,
        publisher: &SessionKey,
        order: SpeakerQueueOrder,
        live: impl Fn(&SessionKey) -> MicLiveness,
    ) -> bool {
        debug_assert!(!self.is_forwarded(publisher));
        let Some(waiter) = self.waiting_by_publisher.get_mut(publisher) else {
            return false;
        };
        waiter.heard_at.get_or_insert(order.now);
        if self.still_full(order.now) {
            return false;
        }
        self.refill(&live, order);
        self.forwarded.contains(publisher)
    }

    fn next_waiter(&mut self, order: SpeakerQueueOrder) -> Option<SessionKey> {
        let (_, legacy) = self.waiting.first_key_value()?;
        let legacy = legacy.clone();
        if order.mode == QosMode::Off {
            return Some(legacy);
        }
        let aged = self
            .waiting_by_publisher
            .iter()
            .max_by_key(|(_, waiter)| ageing_rank(waiter, order.now))
            .map(|(publisher, _)| publisher.clone())
            .expect("a waiting speaker is indexed");
        if aged == legacy {
            return Some(legacy);
        }
        if order.mode.orders_contention() {
            self.ageing_applied += 1;
            Some(aged)
        } else {
            self.ageing_shadow += 1;
            Some(legacy)
        }
    }

    fn refill(&mut self, live: &impl Fn(&SessionKey) -> MicLiveness, order: SpeakerQueueOrder) {
        let Some(cap) = self.cap else {
            return;
        };
        let mut earliest: Option<Instant> = None;
        let mut keep = |liveness: MicLiveness| match liveness {
            Some(deadline) => {
                earliest = match (earliest, deadline) {
                    (Some(current), Some(next)) => Some(current.min(next)),
                    (current, next) => current.or(next),
                };
                true
            }
            None => false,
        };
        self.forwarded.retain(|publisher| keep(live(publisher)));
        while self.forwarded.len() < cap {
            let Some(publisher) = self.next_waiter(order) else {
                break;
            };
            self.leave_queue(&publisher);
            if keep(live(&publisher)) {
                self.forwarded.insert(publisher);
            }
        }
        self.full_until = match (self.forwarded.len() >= cap, earliest) {
            (false, _) => FullUntil::Unknown,
            (true, Some(deadline)) => FullUntil::Deadline(deadline),
            (true, None) => FullUntil::Change,
        };
    }

    fn leave_queue(&mut self, publisher: &SessionKey) {
        if let Some(waiter) = self.waiting_by_publisher.remove(publisher) {
            assert!(self.waiting.remove(&waiter.start).is_some());
        }
    }

    fn release(&mut self, publisher: &SessionKey) {
        self.leave_queue(publisher);
        self.forwarded.remove(publisher);
        self.invalidate();
    }
}

fn mic_liveness(sessions: &SessionTable, key: &SessionKey, now: Instant) -> MicLiveness {
    let session = sessions.get(key)?;
    if !session.mic_audio_allowed(now) {
        return None;
    }
    Some(if session.speaking_active {
        None
    } else {
        session.speaking_grace_until
    })
}

pub(super) struct MicSpeakingChange {
    pub(super) speaking_changed: bool,
    pub(super) capped: bool,
}

impl Channel {
    pub(super) fn set_mic_speaking(
        &mut self,
        publisher: &SessionKey,
        active: bool,
        priority: bool,
        now: Instant,
    ) -> Option<MicSpeakingChange> {
        let session = self.sessions.get_mut(publisher)?;
        self.audio_forward.invalidate();
        let was_allowed = session.mic_audio_allowed(now);
        let speaking_changed = session.set_speaking(active, SPEAKING_SILENCE_GRACE, now);
        let was_priority = session.speaking_priority;
        session.speaking_priority = session.speaking_active && priority;
        let priority_changed = was_priority != session.speaking_priority;
        let allowed = session.mic_audio_allowed(now);
        if speaking_changed {
            self.record_speaking_edge(publisher, active);
        }
        if (speaking_changed || priority_changed) && self.remote.is_some() {
            self.span_speaking_edge(publisher);
        }
        if !active {
            self.audio_forward.leave_queue(publisher);
            return Some(MicSpeakingChange {
                speaking_changed,
                capped: false,
            });
        }
        if !was_allowed {
            self.audio_forward.release(publisher);
        }
        if !allowed {
            return Some(MicSpeakingChange {
                speaking_changed,
                capped: false,
            });
        }
        let class = self.qos_class(publisher);
        let order = SpeakerQueueOrder {
            mode: self.qos.room_mode(),
            now,
        };
        let sessions = &self.sessions;
        let start = self
            .audio_forward
            .start(publisher, priority, class, order, |key| {
                mic_liveness(sessions, key, now)
            });
        self.record_speaker_ageing(order.mode);
        Some(MicSpeakingChange {
            speaking_changed,
            capped: start == AudioForwardStart::Capped,
        })
    }

    pub(super) fn mic_forward_admission(
        &mut self,
        publisher: &SessionKey,
        voice: bool,
        now: Instant,
    ) -> MicAdmission {
        if voice {
            self.arm_mic_voice(publisher, now);
        }
        let allowed = self
            .sessions
            .get(publisher)
            .is_some_and(|session| session.mic_audio_allowed(now));
        if self.remote.is_some()
            && let Some(forwarded) = self.span_forwards(publisher)
        {
            let admitted = forwarded
                && (self.remote_publisher(publisher)
                    || self.remote_copy_shadowed(publisher)
                    || self.sessions.get(publisher).is_some_and(|session| {
                        session.mic_audio_allowed(now)
                            || self.span_defers(session.base_ssrc).is_some()
                    }));
            return match (admitted, allowed) {
                (true, _) => MicAdmission::Admitted,
                (false, true) => MicAdmission::Capped,
                (false, false) => MicAdmission::NotSpeaking,
            };
        }
        if !allowed {
            return MicAdmission::NotSpeaking;
        }
        if self.audio_forward.is_forwarded(publisher) {
            return MicAdmission::Admitted;
        }
        let order = SpeakerQueueOrder {
            mode: self.qos.room_mode(),
            now,
        };
        let sessions = &self.sessions;
        let admitted = self
            .audio_forward
            .admit(publisher, order, |key| mic_liveness(sessions, key, now));
        self.record_speaker_ageing(order.mode);
        if admitted {
            MicAdmission::Admitted
        } else {
            MicAdmission::Capped
        }
    }

    fn arm_mic_voice(&mut self, publisher: &SessionKey, now: Instant) {
        let Some(session) = self.sessions.get_mut(publisher) else {
            return;
        };
        let was_allowed = session.mic_audio_allowed(now);
        if !session.arm_voice_activity(SPEAKING_SILENCE_GRACE, now) {
            return;
        }
        self.audio_forward.invalidate();
        if was_allowed {
            return;
        }
        self.audio_forward.release(publisher);
        let class = self.qos_class(publisher);
        let order = SpeakerQueueOrder {
            mode: self.qos.room_mode(),
            now,
        };
        let sessions = &self.sessions;
        self.audio_forward
            .start(publisher, false, class, order, |key| {
                mic_liveness(sessions, key, now)
            });
        self.record_speaker_ageing(order.mode);
    }

    fn record_speaker_ageing(&mut self, mode: QosMode) {
        let (shadow, applied) = self.audio_forward.take_ageing_differences();
        if (shadow == 0 && applied == 0) || mode == QosMode::Off {
            return;
        }
        for _ in 0..shadow {
            self.qos
                .node()
                .record(ContentionAction::SpeakerAgeing, false);
        }
        for _ in 0..applied {
            self.qos
                .node()
                .record(ContentionAction::SpeakerAgeing, true);
        }
    }

    pub(super) fn mic_permissions_changed(&mut self) {
        self.audio_forward.invalidate();
    }

    pub(super) fn mic_forwarded(&self, publisher: &SessionKey) -> bool {
        self.audio_forward.is_forwarded(publisher)
    }

    pub(super) fn forget_audio_forward_slot(&mut self, publisher: &SessionKey) {
        self.audio_forward.release(publisher);
    }
}
