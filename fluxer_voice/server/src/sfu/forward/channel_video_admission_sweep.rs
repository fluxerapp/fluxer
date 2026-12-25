// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum VideoAdmissionSweepPhase {
    Subscribers,
    PublisherEstimates,
    PublisherLayerWants,
    Complete,
}

pub(super) struct SubscriberVideoAdmissionSnapshot {
    pub(super) subscriber: SessionKey,
    pub(super) demands: Vec<VideoDemand>,
    pub(super) audio_reserve: AudioReserve,
}

struct SubscriberVideoAdmissionScan {
    subscriber: SessionKey,
    subscriber_generation: u64,
    publisher_upper_bound: SessionKey,
    publisher_after: Option<SessionKey>,
    demands: Vec<VideoDemand>,
    has_video: bool,
    video_demands_truncated: bool,
    mic_reserve: AudioReserve,
    screen_audio_reserve: AudioReserve,
}

pub(super) struct VideoAdmissionSweep {
    revision: u64,
    phase: VideoAdmissionSweepPhase,
    subscriber_upper_bound: Option<SessionKey>,
    subscriber_after: Option<SessionKey>,
    subscriber_scan: Option<SubscriberVideoAdmissionScan>,
    publisher_estimate_upper_bound: Option<PublisherMediaKey>,
    publisher_estimate_after: Option<PublisherMediaKey>,
    publisher_layer_wants_upper_bound: Option<SessionKey>,
    publisher_layer_wants_after: Option<SessionKey>,
}

struct SubscriberSweepAdvance {
    examined: usize,
    applied: bool,
    changed_publishers: Vec<SessionKey>,
}

pub(super) struct VideoAdmissionSweepAdvance {
    pub(super) examined: usize,
    pub(super) changed_publishers: Vec<SessionKey>,
}

impl VideoAdmissionSweep {
    fn new(channel: &Channel) -> Self {
        Self {
            revision: channel.video.admission_revision,
            phase: VideoAdmissionSweepPhase::Subscribers,
            subscriber_upper_bound: channel
                .sinks
                .publishers_by_subscriber
                .last_key_value()
                .map(|(subscriber, _)| subscriber.clone()),
            subscriber_after: None,
            subscriber_scan: None,
            publisher_estimate_upper_bound: channel.feedback.bwe.last_sweep_key().cloned(),
            publisher_estimate_after: None,
            publisher_layer_wants_upper_bound: channel
                .sinks
                .wants
                .last_key_value()
                .map(|(publisher, _)| publisher.clone()),
            publisher_layer_wants_after: None,
        }
    }
}

impl Channel {
    pub(super) fn request_video_admission_reconciliation(&mut self) {
        self.video.reconciliation_requested = true;
    }

    pub(super) fn mark_video_admission_structure_changed(&mut self) {
        self.video.admission_revision = self
            .video
            .admission_revision
            .checked_add(1)
            .expect("video admission revision exhausted");
        self.request_video_admission_reconciliation();
    }

    pub(super) fn advance_video_admission_reconciliation(
        &mut self,
        now: Instant,
        limit: usize,
    ) -> VideoAdmissionSweepAdvance {
        assert!(limit > 0);
        self.start_video_admission_sweep();
        let Some(mut sweep) = self.video.admission_sweep.take() else {
            return VideoAdmissionSweepAdvance {
                examined: 0,
                changed_publishers: Vec::new(),
            };
        };
        if sweep.revision != self.video.admission_revision {
            assert!(self.video.reconciliation_requested);
            return VideoAdmissionSweepAdvance {
                examined: 0,
                changed_publishers: Vec::new(),
            };
        }
        let mut examined = 0usize;
        let mut changed_publishers = Vec::new();
        while examined < limit {
            match sweep.phase {
                VideoAdmissionSweepPhase::Subscribers => {
                    let remaining = limit - examined;
                    let advance = self.advance_video_subscriber_sweep(&mut sweep, remaining, now);
                    accumulate_admission_sweep_work(&mut examined, advance.examined, limit);
                    changed_publishers.extend(advance.changed_publishers);
                    if advance.applied {
                        break;
                    }
                }
                VideoAdmissionSweepPhase::PublisherEstimates => {
                    let work = self.advance_publisher_estimate_sweep(&mut sweep, now);
                    accumulate_admission_sweep_work(&mut examined, work, limit);
                }
                VideoAdmissionSweepPhase::PublisherLayerWants => {
                    let (work, publisher) = self.advance_publisher_layer_wants_sweep(&mut sweep);
                    accumulate_admission_sweep_work(&mut examined, work, limit);
                    changed_publishers.extend(publisher);
                }
                VideoAdmissionSweepPhase::Complete => break,
            }
        }
        if sweep.phase != VideoAdmissionSweepPhase::Complete {
            self.video.admission_sweep = Some(sweep);
        }
        changed_publishers.sort();
        changed_publishers.dedup();
        VideoAdmissionSweepAdvance {
            examined,
            changed_publishers,
        }
    }

    pub(super) fn video_admission_reconciliation_pending(&self) -> bool {
        self.video.reconciliation_requested || self.video.admission_sweep.is_some()
    }

    fn start_video_admission_sweep(&mut self) {
        if self.video.admission_sweep.is_some() || !self.video.reconciliation_requested {
            return;
        }
        self.video.reconciliation_requested = false;
        self.video.admission_sweep = Some(VideoAdmissionSweep::new(self));
    }

    fn advance_video_subscriber_sweep(
        &mut self,
        sweep: &mut VideoAdmissionSweep,
        limit: usize,
        now: Instant,
    ) -> SubscriberSweepAdvance {
        assert!(limit > 0);
        let mut examined = 0usize;
        while examined < limit {
            if let Some(scan) = sweep.subscriber_scan.as_mut() {
                if let Some(publisher) = self.next_video_admission_publisher(scan) {
                    scan.publisher_after = Some(publisher.clone());
                    self.observe_video_admission_publisher(scan, &publisher, now);
                    examined += 1;
                    continue;
                }
                let scan = sweep
                    .subscriber_scan
                    .take()
                    .expect("observed video admission subscriber scan remains present");
                examined += 1;
                if let Some(snapshot) = self.finish_video_admission_scan(scan) {
                    let (_, changed_publishers) =
                        self.reconcile_subscriber_video_admission_snapshot(snapshot, now);
                    return SubscriberSweepAdvance {
                        examined,
                        applied: true,
                        changed_publishers,
                    };
                }
                continue;
            }
            let Some(subscriber) = self.next_video_admission_subscriber(sweep) else {
                sweep.phase = VideoAdmissionSweepPhase::PublisherEstimates;
                break;
            };
            sweep.subscriber_after = Some(subscriber.clone());
            sweep.subscriber_scan = self.start_video_admission_subscriber_scan(subscriber);
            examined += 1;
        }
        SubscriberSweepAdvance {
            examined,
            applied: false,
            changed_publishers: Vec::new(),
        }
    }

    fn next_video_admission_subscriber(&self, sweep: &VideoAdmissionSweep) -> Option<SessionKey> {
        let upper_bound = sweep.subscriber_upper_bound.as_ref()?;
        let next = match sweep.subscriber_after.as_ref() {
            Some(after) => self
                .sinks
                .publishers_by_subscriber
                .range((std::ops::Bound::Excluded(after), std::ops::Bound::Unbounded))
                .next(),
            None => self.sinks.publishers_by_subscriber.first_key_value(),
        };
        next.filter(|(subscriber, _)| *subscriber <= upper_bound)
            .map(|(subscriber, _)| subscriber.clone())
    }

    fn start_video_admission_subscriber_scan(
        &self,
        subscriber: SessionKey,
    ) -> Option<SubscriberVideoAdmissionScan> {
        let session = self
            .sessions
            .get(&subscriber)
            .filter(|session| session.can_receive())?;
        let publishers = self.sinks.publishers_by_subscriber.get(&subscriber)?;
        let publisher_upper_bound = publishers.last()?.clone();
        let mic_reserve = self.broadcast_mic_reserve(&subscriber);
        Some(SubscriberVideoAdmissionScan {
            subscriber,
            subscriber_generation: session.generation,
            publisher_upper_bound,
            publisher_after: None,
            demands: Vec::new(),
            has_video: false,
            video_demands_truncated: false,
            mic_reserve,
            screen_audio_reserve: AudioReserve::default(),
        })
    }

    fn next_video_admission_publisher(
        &self,
        scan: &SubscriberVideoAdmissionScan,
    ) -> Option<SessionKey> {
        let publishers = self.sinks.publishers_by_subscriber.get(&scan.subscriber)?;
        let next = match scan.publisher_after.as_ref() {
            Some(after) => publishers
                .range((std::ops::Bound::Excluded(after), std::ops::Bound::Unbounded))
                .next(),
            None => publishers.first(),
        };
        next.filter(|publisher| *publisher <= &scan.publisher_upper_bound)
            .cloned()
    }

    fn observe_video_admission_publisher(
        &self,
        scan: &mut SubscriberVideoAdmissionScan,
        publisher: &SessionKey,
        now: Instant,
    ) {
        if publisher == &scan.subscriber {
            if let Some(wants) = self.current_sink_wants(publisher, &scan.subscriber) {
                scan.has_video |=
                    wants.wants(TrackSource::Camera) || wants.wants(TrackSource::ScreenVideo);
            }
            return;
        }
        self.observe_video_demands(scan, publisher);
        let Some(wants) = self
            .sinks
            .wants
            .get(publisher)
            .and_then(|subscribers| subscribers.get(&scan.subscriber))
        else {
            return;
        };
        let Some(session) = self.sessions.get(publisher) else {
            return;
        };
        if wants.wants(TrackSource::ScreenAudio) {
            let reserve = self.publisher_audio_reserve(session, TrackSource::ScreenAudio, now);
            Self::add_audio_reserve(
                &mut scan.screen_audio_reserve,
                reserve,
                self.feedback.bitrate_ceiling_bps,
            );
        }
    }

    fn observe_video_demands(
        &self,
        scan: &mut SubscriberVideoAdmissionScan,
        publisher: &SessionKey,
    ) {
        let Some(wants) = self.current_sink_wants(publisher, &scan.subscriber) else {
            return;
        };
        let wants_camera = wants.wants(TrackSource::Camera);
        let wants_screen = wants.wants(TrackSource::ScreenVideo);
        scan.has_video |= wants_camera || wants_screen;
        if scan.video_demands_truncated {
            return;
        }
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            if !wants.wants(source)
                || !self.video_source_is_active(publisher, source)
                || !self.egress_admits(publisher, &scan.subscriber, source)
            {
                continue;
            }
            if scan.demands.len() >= ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX {
                scan.video_demands_truncated = true;
                break;
            }
            scan.demands
                .push(VideoDemand::new(publisher.clone(), source));
        }
    }

    fn add_audio_reserve(
        total: &mut AudioReserve,
        reserve: Option<PublisherAudioReserve>,
        ceiling_bps: u32,
    ) {
        if let Some(reserve) = reserve {
            *total = total.combine(reserve.stream(), ceiling_bps);
        }
    }

    fn finish_video_admission_scan(
        &mut self,
        scan: SubscriberVideoAdmissionScan,
    ) -> Option<SubscriberVideoAdmissionSnapshot> {
        let session_is_current = self.sessions.get(&scan.subscriber).is_some_and(|session| {
            session.generation == scan.subscriber_generation && session.can_receive()
        });
        if !session_is_current {
            return None;
        }
        if !scan.has_video {
            self.refresh_sink_state(&scan.subscriber);
            return None;
        }
        if scan.video_demands_truncated {
            self.warn_video_demand_limit(&scan.subscriber);
        } else {
            self.video
                .active_stream_limit_warned
                .remove(&scan.subscriber);
        }
        Some(SubscriberVideoAdmissionSnapshot {
            subscriber: scan.subscriber,
            demands: scan.demands,
            audio_reserve: scan
                .mic_reserve
                .combine(scan.screen_audio_reserve, self.feedback.bitrate_ceiling_bps),
        })
    }

    fn warn_video_demand_limit(&mut self, subscriber: &SessionKey) {
        if !self
            .video
            .active_stream_limit_warned
            .insert(subscriber.clone())
        {
            return;
        }
        tracing::warn!(
            subscriber_user_id = subscriber.user_id.as_ref(),
            subscriber_session_id = subscriber.session_id.as_ref(),
            limit = ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX,
            "subscriber active video stream safety bound reached"
        );
    }

    fn advance_publisher_estimate_sweep(
        &mut self,
        sweep: &mut VideoAdmissionSweep,
        now: Instant,
    ) -> usize {
        let Some(upper_bound) = sweep.publisher_estimate_upper_bound.as_ref() else {
            sweep.phase = VideoAdmissionSweepPhase::PublisherLayerWants;
            return 0;
        };
        let Some(key) = self
            .feedback
            .bwe
            .next_sweep_key(sweep.publisher_estimate_after.as_ref(), upper_bound)
        else {
            sweep.phase = VideoAdmissionSweepPhase::PublisherLayerWants;
            return 0;
        };
        sweep.publisher_estimate_after = Some(key.clone());
        self.expire_stale_publisher_estimate(&key, now);
        1
    }

    fn advance_publisher_layer_wants_sweep(
        &self,
        sweep: &mut VideoAdmissionSweep,
    ) -> (usize, Option<SessionKey>) {
        let Some(upper_bound) = sweep.publisher_layer_wants_upper_bound.as_ref() else {
            sweep.phase = VideoAdmissionSweepPhase::Complete;
            return (0, None);
        };
        let next = match sweep.publisher_layer_wants_after.as_ref() {
            Some(after) => self
                .sinks
                .wants
                .range((std::ops::Bound::Excluded(after), std::ops::Bound::Unbounded))
                .next(),
            None => self.sinks.wants.first_key_value(),
        };
        let Some(publisher) = next
            .filter(|(publisher, _)| *publisher <= upper_bound)
            .map(|(publisher, _)| publisher.clone())
        else {
            sweep.phase = VideoAdmissionSweepPhase::Complete;
            return (0, None);
        };
        sweep.publisher_layer_wants_after = Some(publisher.clone());
        let has_simulcast = self.sessions.get(&publisher).is_some_and(|session| {
            session.has_simulcast(TrackSource::Camera)
                || session.has_simulcast(TrackSource::ScreenVideo)
        });
        (1, has_simulcast.then_some(publisher))
    }
}

fn accumulate_admission_sweep_work(examined: &mut usize, work: usize, limit: usize) {
    *examined = examined
        .checked_add(work)
        .expect("video admission sweep work count overflow");
    assert!(*examined <= limit);
}
