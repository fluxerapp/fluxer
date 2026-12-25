// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::signalling::VOICE_CAMERA_BACKUP_RID;

use crate::CoreError;
use crate::session::{
    AudioSource, LayerGrant, SsrcAssignment, SsrcKind, VideoTrack, is_valid_grant_set,
    is_valid_ssrc_set,
};

pub const VIDEO_LAYERS_PER_PUBLISHER_MAX: usize = 3;

pub const CAMERA_BACKUP_LAYER: u8 = VIDEO_LAYERS_PER_PUBLISHER_MAX as u8;

#[must_use]
pub const fn is_camera_backup_layer(track: VideoTrack, layer: u8) -> bool {
    matches!(track, VideoTrack::Camera) && layer == CAMERA_BACKUP_LAYER
}

pub const SCREEN_FRAMERATE_MAX: u32 = 120;

pub const CAMERA_FRAMERATE_MAX: u32 = 60;

const _: () = assert!(CAMERA_FRAMERATE_MAX < SCREEN_FRAMERATE_MAX);

#[must_use]
pub const fn framerate_max(track: VideoTrack) -> u32 {
    match track {
        VideoTrack::Camera => CAMERA_FRAMERATE_MAX,
        VideoTrack::Screen => SCREEN_FRAMERATE_MAX,
    }
}

pub const CAMERA_DIMENSIONS_MAX: (u32, u32) = (1_920, 1_080);

pub const SCREEN_PIXELS_MAX: u64 = 8_294_400;

pub const SCREEN_EDGE_MAX: u32 = 5_120;

const SCREEN_DIMENSIONS_DEFAULT: (u32, u32) = (3_840, 2_160);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LadderRung {
    pub rid: &'static str,
    pub quality: u8,
    pub scale_down_by: u32,
}

const CAMERA_LADDER: [LadderRung; VIDEO_LAYERS_PER_PUBLISHER_MAX] = [
    LadderRung {
        rid: "25",
        quality: 25,
        scale_down_by: 4,
    },
    LadderRung {
        rid: "50",
        quality: 50,
        scale_down_by: 2,
    },
    LadderRung {
        rid: "100",
        quality: 100,
        scale_down_by: 1,
    },
];

const SCREEN_LADDER: [LadderRung; 1] = [LadderRung {
    rid: "s100",
    quality: 100,
    scale_down_by: 1,
}];

#[must_use]
pub fn ladder(track: VideoTrack) -> &'static [LadderRung] {
    match track {
        VideoTrack::Camera => &CAMERA_LADDER,
        VideoTrack::Screen => &SCREEN_LADDER,
    }
}

#[must_use]
pub fn layer_rid(track: VideoTrack, layer: u8) -> Option<&'static str> {
    if is_camera_backup_layer(track, layer) {
        return Some(VOICE_CAMERA_BACKUP_RID);
    }
    ladder(track).get(usize::from(layer)).map(|rung| rung.rid)
}

#[must_use]
pub fn layer_for_rid(track: VideoTrack, rid: &str) -> Option<u8> {
    if track == VideoTrack::Camera && rid == VOICE_CAMERA_BACKUP_RID {
        return Some(CAMERA_BACKUP_LAYER);
    }
    let index = ladder(track).iter().position(|rung| rung.rid == rid)?;
    u8::try_from(index).ok()
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LayerPlan {
    pub track: VideoTrack,
    pub layer: u8,
    pub rid: &'static str,
    pub ssrc: u32,
    pub rtx_ssrc: Option<u32>,
    pub width: u32,
    pub height: u32,
    pub max_bitrate_bps: u32,
    pub framerate: u32,
}

fn even_dimension(value: f64) -> u32 {
    let rounded = value.round().clamp(0.0, f64::from(u32::MAX)) as u32;
    (rounded - rounded % 2).max(2)
}

pub(crate) fn fit_capture(track: VideoTrack, width: u32, height: u32) -> (u32, u32) {
    match track {
        VideoTrack::Camera => {
            let (max_width, max_height) = CAMERA_DIMENSIONS_MAX;
            if width == 0 || height == 0 {
                return CAMERA_DIMENSIONS_MAX;
            }
            let scale = 1f64
                .min(f64::from(max_width) / f64::from(width))
                .min(f64::from(max_height) / f64::from(height));
            (
                even_dimension(f64::from(width) * scale),
                even_dimension(f64::from(height) * scale),
            )
        }
        VideoTrack::Screen => {
            if width == 0 || height == 0 {
                return SCREEN_DIMENSIONS_DEFAULT;
            }
            let area = f64::from(width) * f64::from(height);
            let area_scale = (SCREEN_PIXELS_MAX as f64 / area).sqrt();
            let edge_scale = (f64::from(SCREEN_EDGE_MAX) / f64::from(width))
                .min(f64::from(SCREEN_EDGE_MAX) / f64::from(height));
            let scale = 1f64.min(area_scale).min(edge_scale);
            (
                even_dimension(f64::from(width) * scale),
                even_dimension(f64::from(height) * scale),
            )
        }
    }
}

fn clamp_framerate(track: VideoTrack, framerate: u32) -> u32 {
    if framerate == 0 {
        return framerate_max(track);
    }
    framerate.min(framerate_max(track))
}

#[must_use]
pub fn plan_layers(
    track: VideoTrack,
    capture: (u32, u32),
    framerate: u32,
    ssrcs: &[SsrcAssignment],
    grants: &[LayerGrant],
) -> Vec<LayerPlan> {
    let (width, height) = fit_capture(track, capture.0, capture.1);
    let framerate = clamp_framerate(track, framerate);
    let mut plans = Vec::with_capacity(VIDEO_LAYERS_PER_PUBLISHER_MAX);
    for (layer, rung) in ladder(track).iter().enumerate() {
        let layer = u8::try_from(layer).expect("a ladder has fewer than 256 rungs");
        let Some(grant) = grants
            .iter()
            .find(|grant| grant.track == track && grant.layer == layer)
        else {
            continue;
        };
        let find = |kind| {
            ssrcs
                .iter()
                .find(|assignment| assignment.kind == kind)
                .map(|assignment| assignment.ssrc)
        };
        let Some(ssrc) = find(SsrcKind::Video { track, layer }) else {
            continue;
        };
        let scale = f64::from(rung.scale_down_by);
        plans.push(LayerPlan {
            track,
            layer,
            rid: rung.rid,
            ssrc,
            rtx_ssrc: find(SsrcKind::Rtx { track, layer }),
            width: even_dimension(f64::from(width) / scale),
            height: even_dimension(f64::from(height) / scale),
            max_bitrate_bps: grant.max_bitrate_bps,
            framerate: framerate.min(grant.max_framerate).max(1),
        });
    }
    assert!(plans.len() <= VIDEO_LAYERS_PER_PUBLISHER_MAX);
    plans
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ReadyStream<'a> {
    pub track: VideoTrack,
    pub rid: &'a str,
    pub ssrc: u32,
    pub rtx_ssrc: u32,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
}

pub fn local_media_from_ready(
    ssrc: u32,
    screen_audio_ssrc: u32,
    streams: &[ReadyStream<'_>],
) -> Result<(Vec<SsrcAssignment>, Vec<LayerGrant>), CoreError> {
    let mut ssrcs = vec![SsrcAssignment {
        ssrc,
        kind: SsrcKind::Audio(AudioSource::Microphone),
    }];
    if screen_audio_ssrc != 0 {
        ssrcs.push(SsrcAssignment {
            ssrc: screen_audio_ssrc,
            kind: SsrcKind::Audio(AudioSource::ScreenAudio),
        });
    }
    let mut grants = Vec::with_capacity(streams.len());
    for stream in streams {
        let layer = layer_for_rid(stream.track, stream.rid).ok_or(CoreError::UnknownRid)?;
        if stream.rtx_ssrc == 0 {
            return Err(CoreError::InvalidLocalSsrcs);
        }
        let track = stream.track;
        ssrcs.push(SsrcAssignment {
            ssrc: stream.ssrc,
            kind: SsrcKind::Video { track, layer },
        });
        ssrcs.push(SsrcAssignment {
            ssrc: stream.rtx_ssrc,
            kind: SsrcKind::Rtx { track, layer },
        });
        grants.push(LayerGrant {
            track,
            layer,
            max_bitrate_bps: stream.max_bitrate_bps,
            max_framerate: stream.max_framerate,
        });
    }
    if !is_valid_ssrc_set(&ssrcs) {
        return Err(CoreError::InvalidLocalSsrcs);
    }
    if !is_valid_grant_set(&ssrcs, &grants) {
        return Err(CoreError::InvalidLocalGrants);
    }
    Ok((ssrcs, grants))
}
