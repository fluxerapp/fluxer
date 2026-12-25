// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;

use bytes::Bytes;
use fluxer_voice_protocol::rtp::packet::{RtpCsrcs, RtpOneByteHeaderExtension};

use crate::sfu::media_write_epoch::{PublisherSinkEpoch, SinkMediaEpoch};
use crate::sfu::session::{SessionKey, TrackSource};
use crate::sfu::transport_quic::QuicHandle;

use super::{DownlinkTransportCcSender, PreparedVideoAdmission};

#[derive(Debug, Clone)]
pub enum EgressPayload {
    Bytes(Bytes),
    Shared(Arc<[u8]>),
    SharedSlice {
        payload: Arc<[u8]>,
        offset: usize,
        len: usize,
    },
}

impl EgressPayload {
    pub fn from_bytes(bytes: Bytes) -> Self {
        Self::Bytes(bytes)
    }

    pub fn from_shared(payload: Arc<[u8]>) -> Self {
        Self::Shared(payload)
    }

    pub fn len(&self) -> usize {
        self.as_slice().len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub fn as_slice(&self) -> &[u8] {
        match self {
            EgressPayload::Bytes(bytes) => bytes,
            EgressPayload::Shared(payload) => payload,
            EgressPayload::SharedSlice {
                payload,
                offset,
                len,
            } => &payload[*offset..*offset + *len],
        }
    }

    pub fn slice_from(&self, offset: usize) -> Option<Self> {
        if offset > self.len() {
            return None;
        }
        match self {
            EgressPayload::Bytes(bytes) => Some(Self::Bytes(bytes.slice(offset..))),
            EgressPayload::Shared(payload) => Some(Self::SharedSlice {
                payload: Arc::clone(payload),
                offset,
                len: payload.len() - offset,
            }),
            EgressPayload::SharedSlice {
                payload,
                offset: base,
                len,
            } => Some(Self::SharedSlice {
                payload: Arc::clone(payload),
                offset: base + offset,
                len: len - offset,
            }),
        }
    }
}

impl From<Bytes> for EgressPayload {
    fn from(bytes: Bytes) -> Self {
        Self::from_bytes(bytes)
    }
}

impl From<Arc<[u8]>> for EgressPayload {
    fn from(payload: Arc<[u8]>) -> Self {
        Self::from_shared(payload)
    }
}

impl PartialEq for EgressPayload {
    fn eq(&self, other: &Self) -> bool {
        self.as_slice() == other.as_slice()
    }
}

impl Eq for EgressPayload {}

impl PartialEq<Bytes> for EgressPayload {
    fn eq(&self, other: &Bytes) -> bool {
        self.as_slice() == other.as_ref()
    }
}

#[derive(Debug, Clone)]
pub enum EgressPayloadView<'a> {
    OwnedRef(&'a EgressPayload),
    Owned(EgressPayload),
}

impl EgressPayloadView<'_> {
    pub fn len(&self) -> usize {
        self.as_slice().len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub fn as_slice(&self) -> &[u8] {
        match self {
            EgressPayloadView::OwnedRef(payload) => payload.as_slice(),
            EgressPayloadView::Owned(payload) => payload.as_slice(),
        }
    }

    pub fn to_owned_payload(&self) -> EgressPayload {
        match self {
            EgressPayloadView::OwnedRef(payload) => (*payload).clone(),
            EgressPayloadView::Owned(payload) => payload.clone(),
        }
    }

    pub fn slice_from(self, offset: usize) -> Option<Self> {
        let payload = match self {
            EgressPayloadView::OwnedRef(payload) => payload.slice_from(offset)?,
            EgressPayloadView::Owned(payload) => payload.slice_from(offset)?,
        };
        Some(EgressPayloadView::Owned(payload))
    }
}

#[derive(Debug)]
pub(crate) struct EgressPacket {
    pub(crate) subscriber: SessionKey,
    pub(crate) subscriber_generation: u64,
    pub(crate) publisher: SessionKey,
    pub(crate) publisher_epoch: PublisherSinkEpoch,
    pub(crate) sink_media_epoch: SinkMediaEpoch,
    pub(crate) source: TrackSource,
    pub(crate) egress_ssrc: u32,
    pub(crate) rtx_ssrc: u32,
    pub(crate) payload_type: u8,
    pub(crate) sequence: u16,
    pub(crate) timestamp: u32,
    pub(crate) marker: bool,
    pub(crate) csrcs: RtpCsrcs,
    pub(crate) keyframe: bool,
    pub(crate) keyframe_start: bool,
    pub(crate) recovery_only: bool,
    pub(crate) admission: Option<PreparedVideoAdmission>,
    pub(crate) pacing_bps: u32,
    pub(crate) window_bps: u32,
    pub(crate) keyframe_bps: u32,
    pub(crate) header_extension: Option<RtpOneByteHeaderExtension>,
    pub(crate) transport_cc: Option<DownlinkTransportCcSender>,
    pub(crate) payload: EgressPayload,
}

pub(crate) struct RoutedEgressPacket<'a> {
    pub(crate) subscriber_quic: &'a QuicHandle,
    pub(crate) packet: EgressPacket,
}
