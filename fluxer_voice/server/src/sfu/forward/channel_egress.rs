// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use crate::sfu::egress_budget::{GuardedVideo, ReportedVideo, active_qualities, quality_ceiling};

impl Channel {
    pub(super) fn egress_admits(
        &self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
    ) -> bool {
        GuardedVideo::new(publisher.clone(), subscriber.clone(), source)
            .is_none_or(|video| self.video.egress.admits(&video))
    }

    pub(super) fn egress_quality_ceiling(
        &self,
        publisher: &Session,
        subscriber: &SessionKey,
        source: TrackSource,
    ) -> u8 {
        self.shed_quality_ceiling(publisher, subscriber, source)
            .min(self.receive_layer_cap(subscriber, &publisher.key, source))
    }

    pub(super) fn shed_quality_ceiling(
        &self,
        publisher: &Session,
        subscriber: &SessionKey,
        source: TrackSource,
    ) -> u8 {
        let Some(video) = GuardedVideo::new(publisher.key.clone(), subscriber.clone(), source)
        else {
            return u8::MAX;
        };
        quality_ceiling(
            publisher.video_layers_for(source),
            self.video.egress.steps_down(&video),
        )
        .min(self.qos_shed_ceiling(publisher, source))
    }

    pub(super) fn egress_report(&self, now: Instant) -> Vec<ReportedVideo> {
        let video_publishers = self.video_publishers();
        let mut videos = Vec::new();
        if video_publishers.is_empty() {
            return videos;
        }
        for (subscriber, publishers) in &self.sinks.publishers_by_subscriber {
            if !self
                .sessions
                .get(subscriber)
                .is_some_and(Session::can_receive)
            {
                continue;
            }
            let mut reported = 0usize;
            let mut report_publisher = |publisher: &SessionKey, sources: &[TrackSource]| {
                if publisher == subscriber || reported >= ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX {
                    return;
                }
                let Some(wants) = self.current_sink_wants(publisher, subscriber) else {
                    return;
                };
                let Some(session) = self.sessions.get(publisher) else {
                    return;
                };
                for &source in sources {
                    if reported >= ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX || !wants.wants(source) {
                        continue;
                    }
                    let video = GuardedVideo::new(publisher.clone(), subscriber.clone(), source)
                        .expect("camera and screen are guarded video sources");
                    videos.push(self.reported_video(video, session, wants.media_key(source), now));
                    reported += 1;
                }
            };
            if publishers.len() <= video_publishers.len() {
                for publisher in publishers {
                    if let Some(sources) = video_publishers.get(publisher) {
                        report_publisher(publisher, sources);
                    }
                }
            } else {
                for (publisher, sources) in &video_publishers {
                    if publishers.contains(*publisher) {
                        report_publisher(publisher, sources);
                    }
                }
            }
        }
        videos
    }

    fn video_publishers(&self) -> BTreeMap<&SessionKey, Vec<TrackSource>> {
        self.sinks
            .wants
            .keys()
            .filter_map(|publisher| {
                let sources: Vec<TrackSource> = [TrackSource::Camera, TrackSource::ScreenVideo]
                    .into_iter()
                    .filter(|source| self.video_source_is_active(publisher, *source))
                    .collect();
                (!sources.is_empty()).then_some((publisher, sources))
            })
            .collect()
    }

    fn reported_video(
        &self,
        video: GuardedVideo,
        publisher: &Session,
        media_key: SessionMediaKey,
        now: Instant,
    ) -> ReportedVideo {
        let source = video.source;
        let forwarded = self.video_is_admitted(&video.subscriber, &video.publisher, source);
        if !publisher.has_simulcast(source) {
            let rate_bps = publisher
                .egress_ssrc_for(source)
                .filter(|ssrc| *ssrc != 0)
                .map_or(0, |ssrc| self.observed_rate_bps(ssrc, now));
            return ReportedVideo {
                video,
                layers: 1,
                layer_index: 0,
                rate_bps: if forwarded { rate_bps } else { 0 },
                layer_rates_bps: vec![rate_bps],
            };
        }
        let layers = publisher.video_layers_for(source);
        let qualities = active_qualities(layers);
        let layer_rates_bps = if qualities.is_empty() {
            vec![
                publisher
                    .primary_layer(source)
                    .map_or(0, |layer| self.observed_rate_bps(layer.ssrc, now)),
            ]
        } else {
            qualities
                .iter()
                .map(|quality| {
                    layers
                        .iter()
                        .find(|layer| layer.active && layer.quality == *quality)
                        .map_or(0, |layer| self.observed_rate_bps(layer.ssrc, now))
                })
                .collect()
        };
        let layer = forwarding_rid_for(ForwardingRidQuery {
            layer_switch: &self.video.layer_switch,
            publisher,
            media_key,
            layers_pending: self.sinks.layers_pending.contains(&video.publisher),
            source,
            view: self.video_view(publisher, &video.subscriber, source),
        })
        .and_then(|rid| publisher.layer_by_rid(source, &rid));
        let layer_index = layer
            .and_then(|layer| {
                qualities
                    .iter()
                    .position(|quality| *quality == layer.quality)
            })
            .unwrap_or(0);
        let rate_bps = match layer {
            Some(layer) if forwarded => self.observed_rate_bps(layer.ssrc, now),
            _ => 0,
        };
        ReportedVideo {
            video,
            layers: u8::try_from(qualities.len().max(1)).expect("video layers fit u8"),
            layer_index: u8::try_from(layer_index).expect("video layer index fits u8"),
            rate_bps,
            layer_rates_bps,
        }
    }

    fn observed_rate_bps(&self, ssrc: u32, now: Instant) -> u64 {
        self.tracking
            .layer_rates
            .get(&ssrc)
            .and_then(|rate| rate.estimate(now))
            .map_or(0, u64::from)
    }
}
