// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::budget::{NodeBudget, SESSIONS_FLOOR};
use crate::limits::{
    CAMERA_BITRATE_BPS_DEFAULT, CAMERA_FRAMERATE_MAX, CHANNEL_BITRATE_CEILING_BPS_DEFAULT,
    SCREEN_BITRATE_BPS_DEFAULT, SCREEN_FRAMERATE_MAX,
};
use crate::sfu::ingress_limit::IngressCaps;
use crate::sfu::session::TrackSource;

#[derive(Debug, Clone, Copy)]
pub struct VideoSourceCeiling {
    pub bitrate_bps: u32,
    pub framerate: u32,
}

#[derive(Debug, Clone, Copy)]
pub struct VideoEncodeCeiling {
    pub camera: VideoSourceCeiling,
    pub screen: VideoSourceCeiling,
}

impl VideoEncodeCeiling {
    pub fn for_source(self, source: TrackSource) -> VideoSourceCeiling {
        match source {
            TrackSource::Camera => self.camera,
            TrackSource::ScreenVideo => self.screen,
            TrackSource::Mic | TrackSource::ScreenAudio | TrackSource::Rtx => {
                unreachable!("video encode ceiling requested for a track source without video")
            }
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct VoiceCaps {
    pub ingress: IngressCaps,
    pub video_bitrate_ceiling_bps: u32,
    pub video_encode_ceiling: VideoEncodeCeiling,
    pub audio_forward_max: Option<u32>,
}

impl Default for VoiceCaps {
    fn default() -> Self {
        Self {
            ingress: IngressCaps::default(),
            video_bitrate_ceiling_bps: CHANNEL_BITRATE_CEILING_BPS_DEFAULT,
            video_encode_ceiling: VideoEncodeCeiling {
                camera: VideoSourceCeiling {
                    bitrate_bps: CAMERA_BITRATE_BPS_DEFAULT,
                    framerate: CAMERA_FRAMERATE_MAX,
                },
                screen: VideoSourceCeiling {
                    bitrate_bps: SCREEN_BITRATE_BPS_DEFAULT,
                    framerate: SCREEN_FRAMERATE_MAX,
                },
            },
            audio_forward_max: None,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SfuResourcePolicy {
    pub provisioned_sessions_process_max: usize,
    pub established_session_tasks_process_max: usize,
    pub publisher_sink_maintenance_tasks_process_max: usize,
    pub reliable_keyframe_ingress_streams_process_max: usize,
    pub reliable_keyframe_egress_streams_process_max: usize,
    pub reliable_keyframe_write_tasks_process_max: usize,
    pub provisioned_channels_process_max: usize,
    pub lifecycle_channel_fences_process_max: usize,
    pub lifecycle_session_fences_process_max: usize,
}

impl SfuResourcePolicy {
    pub fn from_budget(budget: &NodeBudget) -> Self {
        assert!(budget.sessions >= SESSIONS_FLOOR);
        assert!(budget.keyframe_write_tasks <= budget.keyframe_egress_streams);
        Self {
            provisioned_sessions_process_max: budget.sessions,
            established_session_tasks_process_max: budget.sessions,
            publisher_sink_maintenance_tasks_process_max: budget.sessions,
            reliable_keyframe_ingress_streams_process_max: budget.keyframe_ingress_streams,
            reliable_keyframe_egress_streams_process_max: budget.keyframe_egress_streams,
            reliable_keyframe_write_tasks_process_max: budget.keyframe_write_tasks,
            provisioned_channels_process_max: budget.provisioned_channels,
            lifecycle_channel_fences_process_max: budget.lifecycle_channel_fences,
            lifecycle_session_fences_process_max: budget.lifecycle_session_fences,
        }
    }
}

pub const LINK_HANDLE_KEYFRAME_STREAMS: usize = 1_024;

impl SfuResourcePolicy {
    pub fn link_handle() -> Self {
        Self::from_budget(&NodeBudget::for_sessions(LINK_HANDLE_KEYFRAME_STREAMS))
    }
}
