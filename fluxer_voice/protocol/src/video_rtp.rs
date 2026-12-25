// SPDX-License-Identifier: AGPL-3.0-or-later

#![deny(clippy::too_many_lines)]

mod annex_b;
pub mod av1;
pub mod av1_dependency_descriptor;
pub mod av1_dependency_reader;
pub mod codec;
mod depacketizer;
pub mod depacketizer_payload_arena;
pub mod error;
pub mod h264;
pub mod h265;
pub mod rtp;
pub mod temporal;
pub mod vp8;
pub mod vp9;
