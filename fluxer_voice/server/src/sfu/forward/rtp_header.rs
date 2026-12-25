// SPDX-License-Identifier: AGPL-3.0-or-later

use bytes::Bytes;

use fluxer_voice_protocol::media_contract::{
    RTP_AUDIO_LEVEL_EXTENSION_ID, RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID,
    RTP_DYNAMIC_PAYLOAD_TYPE_MIN, RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX,
    RTP_REPAIRED_RID_EXTENSION_ID, RTP_RID_EXTENSION_ID, RTP_TRANSPORT_CC_EXTENSION_ID,
    RTP_TRANSPORT_CC_EXTENSION_LEN,
};
use fluxer_voice_protocol::rtp::packet::{RtpCsrcs, RtpFrame, RtpOneByteHeaderExtension};
use fluxer_voice_protocol::rtp::rtp_header_encode::build_rtp_header_bytes_with_csrcs_and_extensions;
use fluxer_voice_protocol::rtp::rtp_header_extension::transport_cc_extension;

const RTP_HEADER_LEN: usize = 12;
const RTP_EGRESS_PUBLISHER_EXTENSIONS_MAX: usize = RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX - 1;
const RTP_EGRESS_INTERPRETED_EXTENSION_PRIORITY: [u8; 4] = [
    RTP_AUDIO_LEVEL_EXTENSION_ID,
    RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID,
    RTP_RID_EXTENSION_ID,
    RTP_REPAIRED_RID_EXTENSION_ID,
];

const _: () = assert!(RTP_EGRESS_PUBLISHER_EXTENSIONS_MAX > 0);

pub const RTP_HEADER_LEN_MAX: usize =
    fluxer_voice_protocol::rtp::packet::RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX;

const _: () = assert!(RTP_HEADER_LEN_MAX <= u8::MAX as usize);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EgressRtpIdentity {
    pub payload_type: u8,
    pub sequence: u16,
    pub timestamp: u32,
    pub ssrc: u32,
    pub marker: bool,
    pub csrcs: RtpCsrcs,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EgressRtpHeader {
    bytes: [u8; RTP_HEADER_LEN_MAX],
    len: u8,
}

impl EgressRtpHeader {
    fn from_slice(bytes: &[u8]) -> Self {
        assert!(bytes.len() >= RTP_HEADER_LEN);
        assert!(bytes.len() <= RTP_HEADER_LEN_MAX);
        let mut out = Self {
            bytes: [0u8; RTP_HEADER_LEN_MAX],
            len: u8::try_from(bytes.len()).expect("bounded RTP header length must fit u8"),
        };
        out.bytes[..bytes.len()].copy_from_slice(bytes);
        out
    }

    pub fn as_slice(&self) -> &[u8] {
        let len = usize::from(self.len);
        assert!(len >= RTP_HEADER_LEN);
        assert!(len <= RTP_HEADER_LEN_MAX);
        &self.bytes[..len]
    }
}

pub fn build_egress_rtp_header(
    identity: EgressRtpIdentity,
    header_extension: Option<RtpOneByteHeaderExtension>,
    transport_cc: Option<RtpOneByteHeaderExtension>,
) -> Option<EgressRtpHeader> {
    let preserved = header_extension.and_then(|ext| ext.without_id(RTP_TRANSPORT_CC_EXTENSION_ID));
    let Some(transport_cc) = transport_cc else {
        return build_rtp_header_with_extension(identity, preserved);
    };
    let preserved = preserved.map(select_publisher_extensions_for_transport_cc);
    build_rtp_header_with_transport_cc(identity, preserved, transport_cc)
}

pub fn egress_rtp_header_len_max(
    csrcs: RtpCsrcs,
    header_extension: Option<RtpOneByteHeaderExtension>,
) -> Option<usize> {
    let transport_cc = transport_cc_extension(0).expect("a transport-cc extension encodes");
    let header = build_egress_rtp_header(
        EgressRtpIdentity {
            payload_type: RTP_DYNAMIC_PAYLOAD_TYPE_MIN,
            sequence: 0,
            timestamp: 0,
            ssrc: 1,
            marker: false,
            csrcs,
        },
        header_extension,
        Some(transport_cc),
    )?;
    Some(header.as_slice().len())
}

fn select_publisher_extensions_for_transport_cc(
    extensions: RtpOneByteHeaderExtension,
) -> RtpOneByteHeaderExtension {
    if extensions.extension_count() <= RTP_EGRESS_PUBLISHER_EXTENSIONS_MAX {
        return extensions;
    }
    let mut selected = None;
    for extension_id in RTP_EGRESS_INTERPRETED_EXTENSION_PRIORITY {
        let Some(extension) = extensions.extension_by_id(extension_id) else {
            continue;
        };
        append_selected_publisher_extension(&mut selected, extension);
        if selected_publisher_extensions_are_full(selected) {
            return selected.expect("full publisher RTP extension selection must exist");
        }
    }
    for index in 0..extensions.extension_count() {
        let extension = extensions
            .extension_at(index)
            .expect("bounded publisher RTP extension index");
        if RTP_EGRESS_INTERPRETED_EXTENSION_PRIORITY.contains(&extension.id) {
            continue;
        }
        append_selected_publisher_extension(&mut selected, extension);
        if selected_publisher_extensions_are_full(selected) {
            return selected.expect("full publisher RTP extension selection must exist");
        }
    }
    unreachable!("over-budget publisher RTP extensions must fill the egress selection")
}

fn append_selected_publisher_extension(
    selected: &mut Option<RtpOneByteHeaderExtension>,
    extension: RtpOneByteHeaderExtension,
) {
    let next = match selected.take() {
        Some(current) => current
            .append(extension)
            .expect("selected publisher RTP extensions remain unique and bounded"),
        None => extension,
    };
    assert!(next.extension_count() <= RTP_EGRESS_PUBLISHER_EXTENSIONS_MAX);
    *selected = Some(next);
}

fn selected_publisher_extensions_are_full(selected: Option<RtpOneByteHeaderExtension>) -> bool {
    selected.is_some_and(|extensions| {
        extensions.extension_count() == RTP_EGRESS_PUBLISHER_EXTENSIONS_MAX
    })
}

fn build_rtp_header_with_transport_cc(
    identity: EgressRtpIdentity,
    preserved: Option<RtpOneByteHeaderExtension>,
    transport_cc: RtpOneByteHeaderExtension,
) -> Option<EgressRtpHeader> {
    let EgressRtpIdentity {
        payload_type,
        sequence,
        timestamp,
        ssrc,
        marker,
        csrcs,
    } = identity;
    assert!(ssrc != 0);
    assert_eq!(transport_cc.id, RTP_TRANSPORT_CC_EXTENSION_ID);
    assert_eq!(transport_cc.extension_count(), 1);
    assert_eq!(transport_cc.value_len(), RTP_TRANSPORT_CC_EXTENSION_LEN);
    assert!(preserved.is_none_or(
        |extensions| extensions.extension_count() <= RTP_EGRESS_PUBLISHER_EXTENSIONS_MAX
    ));
    let frame = RtpFrame {
        payload_type,
        sequence,
        timestamp,
        ssrc,
        marker,
        header_extension: None,
        payload: Bytes::new(),
    };
    let header = match preserved {
        Some(preserved) => build_rtp_header_bytes_with_csrcs_and_extensions(
            &frame,
            csrcs,
            &[preserved, transport_cc],
        )
        .ok()?,
        None => {
            build_rtp_header_bytes_with_csrcs_and_extensions(&frame, csrcs, &[transport_cc]).ok()?
        }
    };
    Some(EgressRtpHeader::from_slice(header.as_slice()))
}

fn build_rtp_header_with_extension(
    identity: EgressRtpIdentity,
    header_extension: Option<RtpOneByteHeaderExtension>,
) -> Option<EgressRtpHeader> {
    let EgressRtpIdentity {
        payload_type,
        sequence,
        timestamp,
        ssrc,
        marker,
        csrcs,
    } = identity;
    assert!(ssrc != 0);
    let frame = RtpFrame {
        payload_type,
        sequence,
        timestamp,
        ssrc,
        marker,
        header_extension,
        payload: Bytes::new(),
    };
    let header = build_rtp_header_bytes_with_csrcs_and_extensions(
        &frame,
        csrcs,
        header_extension.as_slice(),
    )
    .ok()?;
    Some(EgressRtpHeader::from_slice(header.as_slice()))
}
