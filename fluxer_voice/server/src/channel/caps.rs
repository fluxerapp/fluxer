// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::signalling::{VoiceMediaSource, voice_camera_backup_rid};

use crate::auth::{Grants, MediaCaps};
use crate::config::{StandardScreen, VideoCeilings};
use crate::qos::policy::{
    Deny, PolicyFields, SourceLimits, long_edge_for_height, pixels_for_height,
};
use crate::sfu::control::proto::{AssignedStream, OfferedStream, StreamType};
use crate::signalling::ready::{StreamAssignment, StreamOffer};

pub use crate::sfu::ingress_limit::{
    CAMERA_INGRESS_BYTES_PER_SECOND_HARD_MAX, camera_ingress_bytes_per_second,
};

pub const VIDEO_LAYER_FLOOR_BPS: u64 = 40_000;
pub const CAMERA_USER_ALLOWANCE_MULTIPLIER: u64 = 2;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SourceCeilings {
    pub screen_bitrate_bps: u32,
    pub screen_framerate: u32,
    pub camera_bitrate_bps: u32,
    pub camera_framerate: u32,
}

impl From<&VideoCeilings> for SourceCeilings {
    fn from(ceilings: &VideoCeilings) -> Self {
        Self {
            screen_bitrate_bps: ceilings.screen.bitrate_bps,
            screen_framerate: ceilings.screen.framerate,
            camera_bitrate_bps: ceilings
                .camera
                .bitrate_bps
                .min(ceilings.channel_bitrate_bps),
            camera_framerate: ceilings.camera.framerate,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Grant {
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
    pub max_height: u32,
    pub max_pixels: u64,
    pub max_long_edge: u32,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GrantedOffer {
    pub offer: StreamOffer,
    pub grant: Grant,
}

pub fn grant(offer: &StreamOffer, caps: &MediaCaps, ceilings: &SourceCeilings) -> Grant {
    let (bitrate_cap, framerate_cap, max_height) = match offer.source {
        VoiceMediaSource::Camera => (
            u64::from(ceilings.camera_bitrate_bps),
            ceilings.camera_framerate.min(caps.camera_max_framerate),
            caps.camera_max_height,
        ),
        VoiceMediaSource::Screen => (
            u64::from(ceilings.screen_bitrate_bps).min(caps.screen_max_bitrate_bps),
            ceilings.screen_framerate.min(caps.screen_max_framerate),
            caps.screen_max_height,
        ),
    };
    let max_bitrate_bps = u32::try_from(offer.max_bitrate.min(bitrate_cap))
        .expect("a bitrate at or below a u32 ceiling fits in u32");
    Grant {
        max_bitrate_bps,
        max_framerate: offer.max_framerate.min(framerate_cap),
        max_height,
        max_pixels: pixels_for_height(max_height),
        max_long_edge: long_edge_for_height(max_height),
    }
}

fn bottom_up(offers: &[&StreamOffer]) -> Vec<usize> {
    let mut order: Vec<usize> = (0..offers.len()).collect();
    order.sort_by_key(|&index| (offers[index].quality, index));
    order
}

pub fn source_grants(
    offers: &[&StreamOffer],
    limits: SourceLimits,
    ceiling_bps: u64,
    ceiling_framerate: u32,
) -> Vec<Option<Grant>> {
    let mut grants = vec![None; offers.len()];
    let kept: Vec<usize> = bottom_up(offers)
        .into_iter()
        .take(usize::from(limits.max_layers))
        .collect();
    let mut remaining = limits.max_bitrate_bps.min(ceiling_bps);
    let framerate_cap = limits.max_framerate.min(ceiling_framerate);
    let height = limits.max_height();
    let top_primary = kept
        .iter()
        .rposition(|&index| !voice_camera_backup_rid(offers[index].source, &offers[index].rid));
    for (position, &index) in kept.iter().enumerate() {
        let offer = offers[index];
        let floored =
            Some(position) == top_primary || voice_camera_backup_rid(offer.source, &offer.rid);
        if floored && remaining < VIDEO_LAYER_FLOOR_BPS {
            continue;
        }
        let bitrate = offer.max_bitrate.min(remaining);
        remaining -= bitrate;
        let framerate = offer.max_framerate.min(framerate_cap);
        if bitrate == 0 || framerate == 0 {
            continue;
        }
        grants[index] = Some(Grant {
            max_bitrate_bps: u32::try_from(bitrate).unwrap_or(u32::MAX),
            max_framerate: framerate,
            max_height: height,
            max_pixels: limits.max_pixels,
            max_long_edge: limits.max_long_edge,
        });
    }
    grants
}

pub fn standard_screen_limits(screen: SourceLimits, standard: StandardScreen) -> SourceLimits {
    screen.min(SourceLimits::from_height(
        u64::from(standard.bitrate_bps),
        standard.framerate,
        standard.height,
    ))
}

pub fn camera_allowance_bps(camera_cap_bps: u64, others_granted_bps: u64) -> u64 {
    camera_cap_bps.min(
        camera_cap_bps
            .saturating_mul(CAMERA_USER_ALLOWANCE_MULTIPLIER)
            .saturating_sub(others_granted_bps),
    )
}

pub fn permitted(source: VoiceMediaSource, grants: &Grants, deny: Deny) -> bool {
    match source {
        VoiceMediaSource::Camera => grants.video && !deny.camera(),
        VoiceMediaSource::Screen => grants.stream && !deny.screen(),
    }
}

pub fn policy_offers(
    offers: &[StreamOffer],
    grants: &Grants,
    fields: &PolicyFields,
    ceilings: &SourceCeilings,
) -> Vec<GrantedOffer> {
    let mut granted: Vec<Option<(Grant, bool)>> = vec![None; offers.len()];
    for source in VoiceMediaSource::ALL.iter().copied() {
        if !permitted(source, grants, fields.deny) {
            continue;
        }
        let indices: Vec<usize> = offers
            .iter()
            .enumerate()
            .filter(|(_, offer)| offer.source == source)
            .map(|(index, _)| index)
            .collect();
        let of_source: Vec<&StreamOffer> = indices.iter().map(|&index| &offers[index]).collect();
        let (limits, ceiling_bps, ceiling_framerate) = match source {
            VoiceMediaSource::Camera => (
                fields.camera,
                u64::from(ceilings.camera_bitrate_bps),
                ceilings.camera_framerate,
            ),
            VoiceMediaSource::Screen => (
                fields.screen,
                u64::from(ceilings.screen_bitrate_bps),
                ceilings.screen_framerate,
            ),
        };
        for (index, grant) in indices.into_iter().zip(source_grants(
            &of_source,
            limits,
            ceiling_bps,
            ceiling_framerate,
        )) {
            granted[index] = Some(match grant {
                Some(grant) => (grant, true),
                None => (held_grant(&offers[index], limits, ceiling_framerate), false),
            });
        }
    }
    offers
        .iter()
        .zip(granted)
        .filter_map(|(offer, grant)| {
            grant.map(|(grant, sendable)| GrantedOffer {
                offer: StreamOffer {
                    active: offer.active && sendable,
                    ..offer.clone()
                },
                grant,
            })
        })
        .collect()
}

fn held_grant(offer: &StreamOffer, limits: SourceLimits, ceiling_framerate: u32) -> Grant {
    let bitrate = offer.max_bitrate.clamp(1, VIDEO_LAYER_FLOOR_BPS);
    Grant {
        max_bitrate_bps: u32::try_from(bitrate).expect("the layer floor fits in u32"),
        max_framerate: offer
            .max_framerate
            .min(limits.max_framerate.min(ceiling_framerate))
            .max(1),
        max_height: limits.max_height(),
        max_pixels: limits.max_pixels,
        max_long_edge: limits.max_long_edge,
    }
}

pub fn granted_offers(
    offers: &[StreamOffer],
    grants: &Grants,
    caps: &MediaCaps,
    ceilings: &SourceCeilings,
) -> Vec<GrantedOffer> {
    offers
        .iter()
        .filter(|offer| match offer.source {
            VoiceMediaSource::Camera => grants.video,
            VoiceMediaSource::Screen => grants.stream,
        })
        .map(|offer| GrantedOffer {
            offer: offer.clone(),
            grant: grant(offer, caps, ceilings),
        })
        .filter(|granted| granted.grant.max_bitrate_bps > 0 && granted.grant.max_framerate > 0)
        .collect()
}

fn stream_type(source: VoiceMediaSource) -> StreamType {
    match source {
        VoiceMediaSource::Camera => StreamType::Video,
        VoiceMediaSource::Screen => StreamType::Screen,
    }
}

pub fn offered_streams(granted: &[GrantedOffer]) -> Vec<OfferedStream> {
    granted
        .iter()
        .map(|granted| OfferedStream {
            stream_type: stream_type(granted.offer.source),
            rid: granted.offer.rid.clone(),
            quality: u32::from(granted.offer.quality),
            active: granted.offer.active,
            max_bitrate_bps: granted.grant.max_bitrate_bps,
            max_framerate: granted.grant.max_framerate,
        })
        .collect()
}

pub fn assignments(
    granted: &[GrantedOffer],
    assigned: &[AssignedStream],
) -> Option<Vec<StreamAssignment>> {
    if granted.len() != assigned.len() {
        return None;
    }
    granted
        .iter()
        .zip(assigned)
        .map(|(granted, assigned)| {
            let offer = &granted.offer;
            let matches = assigned.stream_type == stream_type(offer.source)
                && assigned.rid == offer.rid
                && assigned.max_bitrate_bps <= granted.grant.max_bitrate_bps
                && assigned.max_framerate <= granted.grant.max_framerate;
            matches.then(|| StreamAssignment {
                source: offer.source,
                rid: offer.rid.clone(),
                ssrc: assigned.ssrc,
                rtx_ssrc: assigned.rtx_ssrc,
                quality: offer.quality,
                active: offer.active,
                max_bitrate: u64::from(assigned.max_bitrate_bps),
                max_framerate: assigned.max_framerate,
                max_height: granted.grant.max_height,
                max_pixels: granted.grant.max_pixels,
                max_long_edge: granted.grant.max_long_edge,
            })
        })
        .collect()
}
