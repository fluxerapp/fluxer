// SPDX-License-Identifier: AGPL-3.0-or-later

mod compression;
mod handoff;
mod iosurface;
mod ring;

pub use self::compression::{
    VT_BITRATE_BPS_DEFAULT, VT_BITRATE_BPS_MAX, VT_BITRATE_BPS_MIN, VT_COMPLETION_RING_CAPACITY,
    VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX, VT_TEMPORAL_LAYERS, VtBitstreamProbe,
    VtCompressionHandoff, VtCompressionSettings, VtPixelTransfer, videotoolbox_bitstream_probe,
    videotoolbox_color_supported, videotoolbox_ltr_recovery_probe,
};
pub use self::handoff::{
    ENCODER_FRAME_RATE_DEFAULT, ENCODER_FRAME_RATE_MAX, ENCODER_FRAME_RATE_MIN, EncodedBitstream,
    EncoderDims, EncoderError, EncoderFrameRate, HandoffSlot, HardwareEncodeCodec, PicParams,
};
pub use self::iosurface::{IoSurfaceError, OwnedIoSurface};
pub use self::ring::{EncoderInputRing, EncoderReady, FillSlotError, RingError, SlotState};
