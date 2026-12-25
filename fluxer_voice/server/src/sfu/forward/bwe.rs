// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::{Duration, Instant};

use crate::sfu::rtcp::publisher_remb;
use crate::sfu::session::{SessionKey, TrackSource};
use crate::sfu::session_table::SessionTable;
use crate::sfu::transport_quic::QuicHandle;

use super::{RtcpDatagram, VIDEO_REMB_CEILING_BPS, channel_ceiling_bps};

pub(super) fn elapsed_since(now: Instant, earlier: Instant, context: &str) -> Duration {
    now.checked_duration_since(earlier).expect(context)
}

#[derive(Debug, Clone, Copy)]
pub(super) enum SubscriberFeedback {
    Estimate(u32),
    Loss(u8),
}

pub(super) struct PublisherBweTarget {
    handle: QuicHandle,
    base_ssrc: u32,
    video_ssrc: u32,
    source: TrackSource,
    has_simulcast: bool,
}

impl PublisherBweTarget {
    pub(super) fn source(&self) -> TrackSource {
        self.source
    }

    pub(super) fn has_simulcast(&self) -> bool {
        self.has_simulcast
    }
}

const VIDEO_REMB_UNCONSTRAINED_CEILING_BPS: u32 = 10_000_000;

pub(super) fn video_remb_advice(target_bps: u32, estimator_ceiling: u32) -> u32 {
    let estimator_ceiling = channel_ceiling_bps(estimator_ceiling);
    let target_bps = target_bps.min(estimator_ceiling);
    if estimator_ceiling >= VIDEO_REMB_UNCONSTRAINED_CEILING_BPS && target_bps >= estimator_ceiling
    {
        return VIDEO_REMB_CEILING_BPS;
    }
    target_bps
}

pub(super) fn bwe_dispatch(target: PublisherBweTarget, bitrate_bps: u32) -> Option<RtcpDatagram> {
    assert!(bitrate_bps > 0);
    let datagram = publisher_remb(target.base_ssrc, target.video_ssrc, bitrate_bps)?;
    Some(RtcpDatagram::new(target.handle, datagram))
}

pub(super) fn dispatch_bwe(dispatch: RtcpDatagram) -> usize {
    dispatch.deliver();
    1
}

pub(super) fn publisher_bwe_target_for_source(
    sessions: &SessionTable,
    publisher: &SessionKey,
    source: TrackSource,
) -> Option<PublisherBweTarget> {
    if !source.is_video() {
        return None;
    }
    let session = sessions.get(publisher)?;
    let handle = session.quic.clone()?;
    let video_ssrc = session.egress_ssrc_for(source)?;
    if video_ssrc == 0 {
        return None;
    }
    Some(PublisherBweTarget {
        handle,
        base_ssrc: session.base_ssrc,
        video_ssrc,
        source,
        has_simulcast: session.has_simulcast(source),
    })
}
