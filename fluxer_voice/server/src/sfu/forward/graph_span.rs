// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use crate::migrate::dedupe::UnionVerdict;
use crate::migrate::ingest::{SpanIngest, SpanOrigin, SpanPacket, rtx_original_sequence};
use crate::migrate::snapshot::SsrcIndex;
use fluxer_voice_protocol::link::room::DedupeWindow;

#[derive(Clone, Copy)]
pub struct SpanIngressRequest<'a> {
    pub channel: &'a str,
    pub publisher: &'a SessionKey,
    pub rtx: bool,
    pub reliable: bool,
    pub ssrc: u32,
    pub sequence: u16,
    pub transport_cc: Option<u16>,
    pub payload: &'a [u8],
    pub packet: &'a Bytes,
}

impl SharedChannelGraphState {
    #[inline(always)]
    pub fn any_channel_spanned(&self) -> bool {
        self.spanned_channels
            .load(std::sync::atomic::Ordering::Relaxed)
            != 0
    }

    #[inline(always)]
    pub fn span_copy(&self, packet: &Bytes) -> Option<Bytes> {
        self.any_channel_spanned().then(|| packet.clone())
    }
}

impl Channel {
    #[inline]
    pub(super) fn span_defers(&self, ssrc: u32) -> Option<&Arc<str>> {
        self.span.as_deref()?.decider_for(ssrc)
    }

    #[inline]
    pub(super) fn span_link_origin(&self) -> bool {
        self.span.as_deref().is_some_and(SpanIngest::link_origin)
    }

    #[inline]
    pub(super) fn span_relayed(&self) -> bool {
        self.span.as_deref().is_some_and(SpanIngest::relayed)
    }
}

impl ChannelGraph {
    pub fn set_channel_span(&mut self, channel: &str, spanned: bool) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        match (spanned, entry.span.is_some()) {
            (true, false) => {
                entry.tracking.mic_sequences.clear();
                entry.span = Some(Box::new(SpanIngest::new(Arc::clone(
                    &self.spanned_channels,
                ))));
            }
            (false, true) => entry.span = None,
            _ => {}
        }
        true
    }

    pub fn channel_span_mut(&mut self, channel: &str) -> Option<&mut SpanIngest> {
        self.channels.get_mut(channel)?.span.as_deref_mut()
    }

    pub fn span_ingress(
        &mut self,
        request: SpanIngressRequest<'_>,
        now: Instant,
    ) -> Option<UnionVerdict> {
        let entry = self.channels.get_mut(request.channel)?;
        let span = entry.span.as_deref_mut()?;
        let (ssrc, sequence) = if request.rtx {
            let session = entry.sessions.get(request.publisher)?;
            let (_, _, primary) = session.rtx_layer_for_ssrc(request.ssrc)?;
            (primary, rtx_original_sequence(request.payload)?)
        } else {
            (request.ssrc, request.sequence)
        };
        let verdict = span.admit(
            SpanPacket {
                ssrc,
                sequence,
                rtx: request.rtx,
                reliable: request.reliable,
                packet: request.packet,
            },
            now,
        );
        if verdict == UnionVerdict::Alternate
            && let Some(remote) = entry.remote.as_deref_mut()
        {
            remote.send_alternates(span.take_sends());
        }
        if verdict != UnionVerdict::Forward
            && let Some(transport_sequence) = request.transport_cc
        {
            entry.observe_transport_cc(request.ssrc, transport_sequence, now);
        }
        Some(verdict)
    }

    pub fn span_defer(&mut self, channel: &str, ssrcs: &[u32], to: &Arc<str>) -> Vec<DedupeWindow> {
        let Some(span) = self.channel_span_mut(channel) else {
            return Vec::new();
        };
        ssrcs
            .iter()
            .filter(|ssrc| **ssrc != 0)
            .filter_map(|ssrc| span.defer_to(*ssrc, Arc::clone(to)))
            .collect()
    }

    pub fn span_decide(&mut self, channel: &str, ssrcs: &[u32], windows: &[DedupeWindow]) {
        let Some(span) = self.channel_span_mut(channel) else {
            return;
        };
        for ssrc in ssrcs.iter().copied().filter(|ssrc| *ssrc != 0) {
            let window = windows.iter().find(|window| window.ssrc == ssrc);
            span.take_decision(window, ssrc);
        }
    }

    pub fn span_forget(&mut self, channel: &str, ssrcs: &[u32]) {
        let Some(span) = self.channel_span_mut(channel) else {
            return;
        };
        for ssrc in ssrcs.iter().copied().filter(|ssrc| *ssrc != 0) {
            span.forget(ssrc);
        }
    }

    pub fn span_decider(&self, channel: &str, ssrc: u32) -> Option<Arc<str>> {
        self.channels.get(channel)?.span_defers(ssrc).cloned()
    }

    pub fn span_drops(&mut self, request: SpanIngressRequest<'_>, now: Instant) -> bool {
        self.span_ingress(request, now)
            .is_some_and(|verdict| verdict != UnionVerdict::Forward)
    }

    pub fn reserve_span_ssrcs(&self, channel: &str, ssrcs: &[u32]) -> Result<(), u32> {
        let routes = read_ssrc_routes(&self.ssrc_channel);
        if let Some(clash) = ssrcs.iter().copied().find(|ssrc| routes.contains_key(ssrc)) {
            return Err(clash);
        }
        drop(routes);
        if self.try_claim_ssrcs(channel, ssrcs) {
            return Ok(());
        }
        let routes = read_ssrc_routes(&self.ssrc_channel);
        Err(ssrcs
            .iter()
            .copied()
            .find(|ssrc| routes.contains_key(ssrc))
            .unwrap_or(ssrcs[0]))
    }

    pub fn release_span_ssrcs(&self, channel: &str, ssrcs: &[u32]) {
        for ssrc in ssrcs {
            self.unregister_ssrc(*ssrc, channel);
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum SpanLinkCopy {
    NotLocal,
    Drop,
    Decided {
        publisher: SessionKey,
        source: TrackSource,
    },
    Alternate,
}

impl ChannelGraph {
    pub(crate) fn span_link_copy(
        &mut self,
        channel: &str,
        from: &Arc<str>,
        meta: &mut IngestMeta,
        now: Instant,
    ) -> SpanLinkCopy {
        let Some(entry) = self.channels.get_mut(channel) else {
            return SpanLinkCopy::NotLocal;
        };
        if entry.span.is_none() {
            return SpanLinkCopy::NotLocal;
        }
        let Some(session) = entry.sessions.get_by_ssrc(meta.ssrc) else {
            return SpanLinkCopy::NotLocal;
        };
        if entry.remote_publisher(&session.key) {
            return SpanLinkCopy::NotLocal;
        }
        let Some(source) = session.source_for_ssrc(meta.ssrc) else {
            return SpanLinkCopy::Drop;
        };
        if source == TrackSource::Rtx {
            return SpanLinkCopy::Drop;
        }
        let publisher = session.key.clone();
        let negotiated = session.ingress_payload_type_matches(source, meta.ssrc, meta.payload_type);
        let local =
            remote_publisher::local_payload_type(session, source, meta.ssrc, meta.payload_type);
        let undelivered_keyframe = meta.keyframe
            && entry
                .feedback
                .history
                .find(&publisher, meta.ssrc, meta.sequence, now)
                .is_none();
        let span = entry
            .span
            .as_deref_mut()
            .expect("checked above that the channel is spanned");
        match span.decider_for(meta.ssrc) {
            Some(decider) if decider == from => {
                let Some(local) = local else {
                    return SpanLinkCopy::Drop;
                };
                meta.payload_type = local;
                SpanLinkCopy::Decided { publisher, source }
            }
            Some(_) => SpanLinkCopy::Drop,
            None if negotiated => SpanLinkCopy::Alternate,
            None => {
                let Some(local) = local else {
                    return SpanLinkCopy::Drop;
                };
                let packet = Bytes::new();
                let verdict = span.admit(
                    SpanPacket {
                        ssrc: meta.ssrc,
                        sequence: meta.sequence,
                        rtx: false,
                        reliable: false,
                        packet: &packet,
                    },
                    now,
                );
                let decided_before_the_handover =
                    verdict == UnionVerdict::Duplicate && undelivered_keyframe;
                if verdict != UnionVerdict::Forward && !decided_before_the_handover {
                    return SpanLinkCopy::Drop;
                }
                meta.payload_type = local;
                SpanLinkCopy::Decided { publisher, source }
            }
        }
    }

    pub(crate) fn span_admit_alternate(
        &mut self,
        request: SpanIngressRequest<'_>,
        now: Instant,
    ) -> bool {
        let Some(entry) = self.channels.get(request.channel) else {
            return false;
        };
        let primary = if request.rtx {
            entry
                .sessions
                .get(request.publisher)
                .and_then(|session| session.rtx_layer_for_ssrc(request.ssrc))
                .map(|(_, _, primary)| primary)
        } else {
            Some(request.ssrc)
        };
        let Some(primary) = primary else {
            return false;
        };
        if entry.span_defers(primary).is_some() {
            return false;
        }
        self.span_ingress(request, now) == Some(UnionVerdict::Forward)
    }

    pub(crate) fn span_alternate_publisher(&self, channel: &str, ssrc: u32) -> Option<SessionKey> {
        let entry = self.channels.get(channel)?;
        entry.span.as_ref()?;
        let session = entry.sessions.get_by_ssrc(ssrc)?;
        (!entry.remote_publisher(&session.key)).then(|| session.key.clone())
    }

    pub(crate) fn set_span_origin(&mut self, channel: &str, origin: SpanOrigin) {
        if let Some(span) = self.channel_span_mut(channel) {
            span.set_origin(origin);
        }
    }
}

pub struct GraphSsrcIndex<'a> {
    graph: &'a ChannelGraph,
}

impl<'a> GraphSsrcIndex<'a> {
    pub fn new(graph: &'a ChannelGraph) -> Self {
        Self { graph }
    }
}

impl SsrcIndex for GraphSsrcIndex<'_> {
    fn reserve_room_ssrcs(&mut self, room: &str, ssrcs: &[u32]) -> Result<(), u32> {
        self.graph.reserve_span_ssrcs(room, ssrcs)
    }

    fn release_room_ssrcs(&mut self, room: &str, ssrcs: &[u32]) {
        self.graph.release_span_ssrcs(room, ssrcs);
    }
}
