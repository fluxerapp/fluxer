// SPDX-License-Identifier: AGPL-3.0-or-later

#[cfg(target_os = "windows")]
pub mod keyed_hold;
#[cfg(target_os = "linux")]
pub mod linux;
#[cfg(target_os = "macos")]
pub mod mac;
pub mod snapshot;
pub mod surface;
#[cfg(target_os = "linux")]
pub mod surface_linux;
#[cfg(target_os = "macos")]
pub mod surface_mac;
#[cfg(target_os = "windows")]
pub mod surface_win;
#[cfg(target_os = "windows")]
pub mod win;

#[cfg(target_os = "linux")]
pub use self::surface_linux::{SurfaceChannel, SurfaceReceiver};
#[cfg(target_os = "macos")]
pub use self::surface_mac::{SurfaceChannel, SurfaceReceiver};
#[cfg(target_os = "windows")]
pub use self::surface_win::{SurfaceChannel, SurfaceReceiver};
