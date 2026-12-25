// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video_rtp::codec::VideoRtpCodec;
use crate::video_rtp::vp8::parse_vp8_payload_descriptor;
use crate::video_rtp::vp9::parse_vp9_payload_descriptor;

use super::keyframe_kind::av1_starting_obu_headers;
use super::layout::aggregated_units;
use super::{av1_obu, h264, h265};

const H264_STAP_A: u8 = 24;
const H264_FU_A: u8 = 28;
const H265_AP: u8 = 48;
const H265_FU: u8 = 49;
const H265_TSA_N: u8 = 2;
const H265_TSA_R: u8 = 3;
const H265_STSA_N: u8 = 4;
const H265_STSA_R: u8 = 5;

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum Layering {
    TemporalId(u8),
    ReferenceIdc(u8),
    Unknown,
}

impl Layering {
    pub const fn droppable(self, target_temporal_id: u8) -> bool {
        match self {
            Self::TemporalId(temporal_id) => temporal_id > target_temporal_id,
            Self::ReferenceIdc(reference_idc) => reference_idc == 0,
            Self::Unknown => false,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TemporalReach {
    Layer(u8),
    All,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct TemporalSwitchUp {
    pub requires: u8,
    pub reaches: TemporalReach,
}

pub fn packet_temporal_switch_up(codec: VideoRtpCodec, payload: &[u8]) -> Option<TemporalSwitchUp> {
    match codec {
        VideoRtpCodec::Vp8 => {
            let descriptor = parse_vp8_payload_descriptor(payload)?;
            let temporal_id = descriptor.temporal_id?;
            let requires = temporal_id.checked_sub(1)?;
            descriptor.layer_sync.then_some(TemporalSwitchUp {
                requires,
                reaches: TemporalReach::Layer(temporal_id),
            })
        }
        VideoRtpCodec::Vp9 => {
            let descriptor = parse_vp9_payload_descriptor(payload)?;
            let temporal_id = descriptor.temporal_id?;
            descriptor.switching_up.then_some(TemporalSwitchUp {
                requires: temporal_id,
                reaches: TemporalReach::All,
            })
        }
        VideoRtpCodec::H264 => None,
        VideoRtpCodec::H265 => h265_switch_up(payload),
        VideoRtpCodec::Av1 => match packet_layering(codec, payload) {
            Layering::TemporalId(0) => Some(TemporalSwitchUp {
                requires: 0,
                reaches: TemporalReach::All,
            }),
            Layering::TemporalId(_) | Layering::ReferenceIdc(_) | Layering::Unknown => None,
        },
    }
}

fn h265_switch_up(payload: &[u8]) -> Option<TemporalSwitchUp> {
    let header: [u8; 2] = payload.get(..2)?.try_into().ok()?;
    let (nal_type, unit_header) = match h265::nal_type(header[0]) {
        H265_AP => aggregated_units(&payload[2..])
            .map_while(|unit| unit.and_then(|unit| <[u8; 2]>::try_from(unit.get(..2)?).ok()))
            .find(|header: &[u8; 2]| h265::is_vcl(h265::nal_type(header[0])))
            .map(|header| (h265::nal_type(header[0]), header))?,
        H265_FU => (*payload.get(2)? & 0x3f, header),
        nal_type => (nal_type, header),
    };
    let temporal_id = h265::temporal_id(unit_header)?;
    let requires = temporal_id.checked_sub(1)?;
    match nal_type {
        H265_TSA_N | H265_TSA_R => Some(TemporalSwitchUp {
            requires,
            reaches: TemporalReach::All,
        }),
        H265_STSA_N | H265_STSA_R => Some(TemporalSwitchUp {
            requires,
            reaches: TemporalReach::Layer(temporal_id),
        }),
        _ => None,
    }
}

pub fn packet_layering(codec: VideoRtpCodec, payload: &[u8]) -> Layering {
    let layering = match codec {
        VideoRtpCodec::Vp8 => parse_vp8_payload_descriptor(payload)
            .and_then(|descriptor| descriptor.temporal_id)
            .map(Layering::TemporalId),
        VideoRtpCodec::Vp9 => parse_vp9_payload_descriptor(payload)
            .and_then(|descriptor| descriptor.temporal_id)
            .map(Layering::TemporalId),
        VideoRtpCodec::H264 => h264_layering(payload),
        VideoRtpCodec::H265 => h265_layering(payload),
        VideoRtpCodec::Av1 => av1_starting_obu_headers(payload)
            .find(|(header, _)| !av1_obu::is_dropped_by_receivers(av1_obu::obu_type(*header)))
            .and_then(|(_, extension)| extension)
            .map(|extension| Layering::TemporalId(av1_obu::temporal_id(extension))),
    };
    layering.unwrap_or(Layering::Unknown)
}

fn h264_layering(payload: &[u8]) -> Option<Layering> {
    let header = *payload.first()?;
    let reference = |header: u8| Layering::ReferenceIdc(h264::nal_ref_idc(header));
    match h264::nal_type(header) {
        H264_STAP_A => aggregated_units(&payload[1..])
            .map_while(|unit| unit.and_then(|unit| unit.first().copied()))
            .find(|header| h264::is_vcl(h264::nal_type(*header)))
            .map(reference),
        H264_FU_A => h264::is_vcl(h264::nal_type(*payload.get(1)?)).then(|| reference(header)),
        nal_type => h264::is_vcl(nal_type).then(|| reference(header)),
    }
}

fn h265_layering(payload: &[u8]) -> Option<Layering> {
    let header: [u8; 2] = payload.get(..2)?.try_into().ok()?;
    let temporal = |header: [u8; 2]| h265::temporal_id(header).map(Layering::TemporalId);
    match h265::nal_type(header[0]) {
        H265_AP => aggregated_units(&payload[2..])
            .map_while(|unit| unit.and_then(|unit| <[u8; 2]>::try_from(unit.get(..2)?).ok()))
            .find(|header: &[u8; 2]| h265::is_vcl(h265::nal_type(header[0])))
            .and_then(temporal),
        H265_FU => h265::is_vcl(*payload.get(2)? & 0x3f)
            .then(|| temporal(header))
            .flatten(),
        nal_type => h265::is_vcl(nal_type).then(|| temporal(header)).flatten(),
    }
}
