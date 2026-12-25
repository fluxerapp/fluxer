// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video_rtp::av1_dependency_descriptor::{
    Av1DependencyDescriptorFrame, Av1FrameDependency, av1_dependency_descriptor_value,
};

use crate::rtp::{RtpOneByteHeaderExtension, VoiceRtpError};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Av1DependencyDescriptor {
    pub extension_id: u8,
    pub start_of_frame: bool,
    pub end_of_frame: bool,
    pub dependency: Av1FrameDependency,
}

pub fn av1_dependency_descriptor_extension(
    descriptor: Av1DependencyDescriptor,
) -> Result<RtpOneByteHeaderExtension, VoiceRtpError> {
    let Av1DependencyDescriptor {
        extension_id,
        start_of_frame,
        end_of_frame,
        dependency,
    } = descriptor;
    let value = av1_dependency_descriptor_value(Av1DependencyDescriptorFrame {
        start_of_frame,
        end_of_frame,
        dependency,
    });
    RtpOneByteHeaderExtension::new(extension_id, value.as_slice())
}
