// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::bwe::layer_wanted;
use crate::clock::{Micros, deadline_after};
use crate::send::ladder::{
    CAMERA_DIMENSIONS_MAX, SCREEN_EDGE_MAX, SCREEN_PIXELS_MAX, fit_capture, framerate_max,
    is_camera_backup_layer, ladder,
};
use crate::session::{
    AckLayer, DegradationPreference, EncodeLimits, EncoderSettings, LayerGrant, LayerLimit,
    LimitsAck, MediaLimits, SourceLimit, SsrcAssignment, SsrcKind, VIDEO_LAYERS_MAX, VideoTrack,
};

pub const ACK_INTERVAL: Duration = Duration::from_millis(500);

pub const ACK_APPLY_WAIT: Duration = Duration::from_secs(1);

pub const SINK_PIXEL_COUNT_FLOOR: u64 = 320 * 180;

pub const DEGRADE_BITS_PER_PIXEL_MILLI: u64 = 10;

pub const RESTORE_BITS_PER_PIXEL_MILLI: u64 = 20;

pub const DEGRADE_FRAMERATE_STEPS: [u32; 6] = [120, 60, 30, 15, 10, 5];

pub const DEGRADE_SHORT_EDGE_STEPS: [u32; 7] = [2_160, 1_440, 1_080, 720, 540, 360, 180];

const SCALE_STEPS: [(u64, u64); 9] = [
    (1, 1),
    (3, 4),
    (1, 2),
    (3, 8),
    (1, 4),
    (3, 16),
    (1, 8),
    (3, 32),
    (1, 16),
];

const DEGRADE_STEPS_MAX: usize = DEGRADE_FRAMERATE_STEPS.len() + DEGRADE_SHORT_EDGE_STEPS.len();

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct VideoFormat {
    pub width: u32,
    pub height: u32,
    pub framerate: u32,
}

impl VideoFormat {
    fn pixel_rate(self) -> u64 {
        u64::from(self.width) * u64::from(self.height) * u64::from(self.framerate)
    }
}

#[must_use]
pub fn bits_per_pixel_fits(format: VideoFormat, bps: u32, milli: u64) -> bool {
    u128::from(bps) * 1_000 >= u128::from(format.pixel_rate()) * u128::from(milli)
}

#[must_use]
pub fn next_framerate_step(framerate: u32) -> Option<u32> {
    DEGRADE_FRAMERATE_STEPS
        .iter()
        .copied()
        .find(|&step| step < framerate)
}

#[must_use]
pub fn next_size_step(width: u32, height: u32) -> Option<(u32, u32)> {
    let short_edge = width.min(height);
    let step = DEGRADE_SHORT_EDGE_STEPS
        .iter()
        .copied()
        .find(|&step| step < short_edge)?;
    assert!(step < short_edge);
    let scale = |edge: u32| -> u32 {
        let scaled = u64::from(edge) * u64::from(step) / u64::from(short_edge.max(1));
        (u32::try_from(scaled).unwrap_or(u32::MAX) & !1).max(2)
    };
    Some((scale(width), scale(height)))
}

#[must_use]
pub fn degrade_step(
    format: VideoFormat,
    preference: DegradationPreference,
    framerate_next: bool,
) -> Option<VideoFormat> {
    let framerate = next_framerate_step(format.framerate).map(|framerate| VideoFormat {
        framerate,
        ..format
    });
    let size = next_size_step(format.width, format.height).map(|(width, height)| VideoFormat {
        width,
        height,
        ..format
    });
    let framerate_first = match preference {
        DegradationPreference::MaintainResolution => true,
        DegradationPreference::MaintainFramerate => false,
        DegradationPreference::Balanced => framerate_next,
    };
    if framerate_first {
        framerate.or(size)
    } else {
        size.or(framerate)
    }
}

#[must_use]
pub fn degraded_format(
    format: VideoFormat,
    bps: u32,
    preference: DegradationPreference,
) -> VideoFormat {
    let mut current = format;
    let mut framerate_next = true;
    for _ in 0..DEGRADE_STEPS_MAX {
        if bits_per_pixel_fits(current, bps, DEGRADE_BITS_PER_PIXEL_MILLI) {
            break;
        }
        let Some(lowered) = degrade_step(current, preference, framerate_next) else {
            break;
        };
        framerate_next = lowered.framerate == current.framerate;
        current = lowered;
    }
    assert!(current.pixel_rate() <= format.pixel_rate());
    current
}

#[must_use]
pub fn fit_to_limits(size: (u32, u32), max_pixels: u64, max_long_edge: u32) -> (u32, u32) {
    let (width, height) = size;
    let pixels = u64::from(width) * u64::from(height);
    let long_edge = u64::from(width.max(height));
    let (numerator, denominator) = SCALE_STEPS
        .iter()
        .copied()
        .find(|&(numerator, denominator)| {
            let pixels_scaled = u128::from(pixels) * u128::from(numerator * numerator);
            let pixels_max = u128::from(max_pixels) * u128::from(denominator * denominator);
            pixels_scaled <= pixels_max
                && long_edge * numerator <= u64::from(max_long_edge) * denominator
        })
        .unwrap_or(SCALE_STEPS[SCALE_STEPS.len() - 1]);
    assert!(numerator <= denominator);
    let scale = |edge: u32| -> u32 {
        let scaled = u64::from(edge) * numerator / denominator;
        (u32::try_from(scaled).unwrap_or(u32::MAX) & !1).max(2)
    };
    (scale(width), scale(height))
}

#[must_use]
pub fn fit_encode_size(
    track: VideoTrack,
    capture: (u32, u32),
    limits: &EncodeLimits,
) -> (u32, u32) {
    let fitted = fit_capture(track, capture.0, capture.1);
    fit_to_limits(fitted, limits.max_pixels, limits.max_long_edge)
}

#[must_use]
pub fn sink_top_pixels(track: VideoTrack, quality: u8, pixels: u64) -> u64 {
    let rungs = ladder(track);
    let scale = (0..rungs.len())
        .rev()
        .find(|&layer| u8::try_from(layer).is_ok_and(|layer| layer_wanted(track, layer, quality)))
        .map_or(1, |layer| rungs[layer].scale_down_by);
    pixels.saturating_mul(u64::from(scale) * u64::from(scale))
}

fn source_bounds(track: VideoTrack) -> (u64, u32) {
    match track {
        VideoTrack::Camera => {
            let (width, height) = CAMERA_DIMENSIONS_MAX;
            (u64::from(width) * u64::from(height), width.max(height))
        }
        VideoTrack::Screen => (SCREEN_PIXELS_MAX, SCREEN_EDGE_MAX),
    }
}

fn track_index(track: VideoTrack) -> usize {
    match track {
        VideoTrack::Camera => 0,
        VideoTrack::Screen => 1,
    }
}

fn layer_fits(limit: &LayerLimit, active: bool, settings: Option<EncoderSettings>) -> bool {
    let Some(settings) = settings else {
        return true;
    };
    let pixels = u64::from(settings.width) * u64::from(settings.height);
    let long_edge = settings.width.max(settings.height);
    active
        && settings.bitrate_bps <= limit.grant.max_bitrate_bps
        && settings.framerate <= limit.grant.max_framerate
        && limit.max_pixels.is_none_or(|max| pixels <= max)
        && limit.max_long_edge.is_none_or(|max| long_edge <= max)
}

struct LocalLayer {
    limit: LayerLimit,
    ssrc: u32,
    settings: Option<EncoderSettings>,
}

pub(crate) struct LocalLimits {
    revision: u64,
    negotiated: bool,
    layers: Vec<LocalLayer>,
    sources: [SourceLimit; 2],
    sink_pixels: [Option<u64>; 2],
    published: [EncodeLimits; 2],
    ack_dirty: bool,
    ack_wait_until: Option<Micros>,
    ack_sent_at: Option<Micros>,
}

impl LocalLimits {
    pub(crate) fn new(ssrcs: &[SsrcAssignment], grants: &[LayerGrant]) -> Self {
        assert!(grants.len() <= usize::from(2 * VIDEO_LAYERS_MAX));
        let layers: Vec<LocalLayer> = grants
            .iter()
            .map(|grant| LocalLayer {
                limit: LayerLimit {
                    grant: *grant,
                    max_pixels: None,
                    max_long_edge: None,
                    active: true,
                },
                ssrc: primary_ssrc(ssrcs, grant.track, grant.layer),
                settings: None,
            })
            .collect();
        let sources = [VideoTrack::Camera, VideoTrack::Screen].map(|track| SourceLimit {
            track,
            degradation: DegradationPreference::for_track(track),
            active: true,
        });
        let mut limits = Self {
            revision: 0,
            negotiated: false,
            layers,
            sources,
            sink_pixels: [None; 2],
            published: [EncodeLimits {
                max_pixels: 0,
                max_long_edge: 0,
                max_framerate: 0,
                degradation: DegradationPreference::Balanced,
                active: false,
            }; 2],
            ack_dirty: false,
            ack_wait_until: None,
            ack_sent_at: None,
        };
        limits.published =
            [VideoTrack::Camera, VideoTrack::Screen].map(|track| limits.encode_limits(track));
        limits
    }

    pub(crate) fn negotiated(&self) -> bool {
        self.negotiated
    }

    pub(crate) fn revision(&self) -> u64 {
        self.revision
    }

    pub(crate) fn adopt_revision(&mut self, revision: u64) {
        if revision == self.revision {
            return;
        }
        self.revision = revision;
        self.ack_dirty = false;
        self.ack_wait_until = None;
        self.ack_sent_at = None;
    }

    pub(crate) fn replace(&mut self, revision: u64, limits: &MediaLimits<'_>, now: Micros) {
        assert!(!self.negotiated || revision > self.revision);
        assert!(limits.layers.len() == self.layers.len());
        for layer in &mut self.layers {
            let key = (layer.limit.grant.track, layer.limit.grant.layer);
            layer.limit = *limits
                .layers
                .iter()
                .find(|limit| (limit.grant.track, limit.grant.layer) == key)
                .expect("a valid limit set covers every local video layer");
        }
        for track in [VideoTrack::Camera, VideoTrack::Screen] {
            self.sources[track_index(track)] = limits
                .sources
                .iter()
                .copied()
                .find(|source| source.track == track)
                .unwrap_or(SourceLimit {
                    track,
                    degradation: DegradationPreference::for_track(track),
                    active: true,
                });
        }
        self.revision = revision;
        self.negotiated = true;
        self.ack_dirty = true;
        self.ack_wait_until = Some(deadline_after(now, ACK_APPLY_WAIT));
    }

    pub(crate) fn set_sink_pixels(&mut self, track: VideoTrack, pixels: Option<u64>) {
        self.sink_pixels[track_index(track)] = pixels;
    }

    pub(crate) fn encode_limits(&self, track: VideoTrack) -> EncodeLimits {
        let (mut max_pixels, mut max_long_edge) = source_bounds(track);
        let mut max_framerate = 0;
        let mut granted_framerate = 0;
        let mut any_active = false;
        for layer in self
            .layers
            .iter()
            .filter(|layer| layer.limit.grant.track == track)
        {
            let limit = layer.limit;
            granted_framerate = granted_framerate.max(limit.grant.max_framerate);
            if !limit.active || is_camera_backup_layer(track, limit.grant.layer) {
                continue;
            }
            any_active = true;
            max_framerate = max_framerate.max(limit.grant.max_framerate);
            let scale = ladder(track)
                .get(usize::from(limit.grant.layer))
                .map_or(1, |rung| rung.scale_down_by);
            if let Some(pixels) = limit.max_pixels {
                let scaled = pixels.saturating_mul(u64::from(scale) * u64::from(scale));
                max_pixels = max_pixels.min(scaled);
            }
            if let Some(edge) = limit.max_long_edge {
                max_long_edge = max_long_edge.min(edge.saturating_mul(scale));
            }
        }
        if let Some(pixels) = self.sink_pixels[track_index(track)] {
            max_pixels = max_pixels.min(pixels.max(SINK_PIXEL_COUNT_FLOOR));
        }
        if max_framerate == 0 {
            max_framerate = if granted_framerate == 0 {
                framerate_max(track)
            } else {
                granted_framerate
            };
        }
        let source = self.sources[track_index(track)];
        assert!(max_pixels > 0);
        assert!(max_long_edge > 0);
        EncodeLimits {
            max_pixels,
            max_long_edge,
            max_framerate,
            degradation: source.degradation,
            active: source.active && any_active,
        }
    }

    pub(crate) fn take_changed(&mut self) -> [Option<(VideoTrack, EncodeLimits)>; 2] {
        [VideoTrack::Camera, VideoTrack::Screen].map(|track| {
            let limits = self.encode_limits(track);
            let published = &mut self.published[track_index(track)];
            (*published != limits).then(|| {
                *published = limits;
                (track, limits)
            })
        })
    }

    pub(crate) fn encoder_configured(
        &mut self,
        track: VideoTrack,
        layer: u8,
        settings: Option<EncoderSettings>,
    ) -> Option<bool> {
        let local = self
            .layers
            .iter_mut()
            .find(|local| (local.limit.grant.track, local.limit.grant.layer) == (track, layer))?;
        let previous = local.settings;
        if previous == settings {
            return Some(false);
        }
        local.settings = settings;
        self.ack_dirty |= self.negotiated;
        let resized = matches!(
            (previous, settings),
            (Some(before), Some(after)) if (before.width, before.height) != (after.width, after.height)
        );
        Some(resized)
    }

    fn applied(&self) -> bool {
        self.layers.iter().all(|layer| {
            let source = self.sources[track_index(layer.limit.grant.track)];
            layer_fits(
                &layer.limit,
                layer.limit.active && source.active,
                layer.settings,
            )
        })
    }

    fn ack(&self) -> LimitsAck {
        let mut layers: Vec<AckLayer> = self
            .layers
            .iter()
            .filter_map(|layer| {
                layer.settings.map(|settings| AckLayer {
                    track: layer.limit.grant.track,
                    layer: layer.limit.grant.layer,
                    ssrc: layer.ssrc,
                    settings,
                })
            })
            .collect();
        layers.sort_by_key(|layer| (track_index(layer.track) == 0, layer.layer));
        LimitsAck {
            revision: self.revision,
            applied: self.applied(),
            layers,
        }
    }

    pub(crate) fn poll_ack(&mut self, now: Micros) -> Option<LimitsAck> {
        if !self.ack_dirty || !self.negotiated {
            return None;
        }
        let applied = self.applied();
        if !applied && self.ack_wait_until.is_some_and(|wait| now < wait) {
            return None;
        }
        if self
            .ack_sent_at
            .is_some_and(|sent| now < deadline_after(sent, ACK_INTERVAL))
        {
            return None;
        }
        self.ack_dirty = false;
        self.ack_wait_until = None;
        self.ack_sent_at = Some(now);
        Some(self.ack())
    }

    pub(crate) fn next_deadline(&self) -> Option<Micros> {
        if !self.ack_dirty || !self.negotiated {
            return None;
        }
        let interval = self
            .ack_sent_at
            .map(|sent| deadline_after(sent, ACK_INTERVAL));
        let wait = self.ack_wait_until.filter(|_| !self.applied());
        interval.into_iter().chain(wait).max()
    }
}

fn primary_ssrc(ssrcs: &[SsrcAssignment], track: VideoTrack, layer: u8) -> u32 {
    ssrcs
        .iter()
        .find(|assignment| assignment.kind == SsrcKind::Video { track, layer })
        .map(|assignment| assignment.ssrc)
        .expect("a valid grant set covers only assigned layers")
}
