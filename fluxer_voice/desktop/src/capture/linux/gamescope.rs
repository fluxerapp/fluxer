// SPDX-License-Identifier: AGPL-3.0-or-later

use super::policy::SourceSelection;
use crate::capture::source_id::{NativeScreenSource, PortalSurface};

pub const GAMESCOPE_NODE_NAME: &str = "gamescope";
pub const VIDEO_SOURCE_CLASS: &str = "Video/Source";
const GAMESCOPE_DESKTOP: &str = "gamescope";

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VideoNode {
    pub id: u32,
    pub name: String,
    pub media_class: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct GamingModeEnv<'a> {
    pub current_desktop: Option<&'a str>,
    pub gamescope_wayland_display: Option<&'a str>,
}

impl GamingModeEnv<'_> {
    pub fn is_gaming_mode(&self) -> bool {
        let desktop = self.current_desktop.is_some_and(|desktop| {
            desktop
                .split(':')
                .any(|token| token.trim().eq_ignore_ascii_case(GAMESCOPE_DESKTOP))
        });
        let display = self
            .gamescope_wayland_display
            .is_some_and(|display| !display.trim().is_empty());
        desktop || display
    }
}

pub fn gamescope_node(nodes: &[VideoNode]) -> Option<u32> {
    nodes
        .iter()
        .filter(|node| node.name == GAMESCOPE_NODE_NAME && node.media_class == VIDEO_SOURCE_CLASS)
        .map(|node| node.id)
        .max()
}

pub fn detect_gamescope(
    env: GamingModeEnv<'_>,
    portal_missing: bool,
    nodes: &[VideoNode],
) -> Option<u32> {
    let node = gamescope_node(nodes)?;
    (env.is_gaming_mode() || portal_missing).then_some(node)
}

pub trait CaptureOpener {
    type Capture;
    type Error;

    fn portal(&mut self, selection: SourceSelection) -> Result<Self::Capture, Self::Error>;

    fn video_sources(&mut self) -> Result<Vec<VideoNode>, Self::Error>;

    fn gamescope(&mut self, node_id: u32) -> Result<Self::Capture, Self::Error>;

    fn portal_missing(error: &Self::Error) -> bool;

    fn gaming_mode_env(&self) -> GamingModeEnv<'_>;
}

#[derive(Debug, PartialEq, Eq)]
pub enum StartError<E> {
    Capture(E),
    NotLinuxSource,
    NoGamescopeNode,
}

pub fn start_source<O: CaptureOpener>(
    opener: &mut O,
    source: NativeScreenSource,
) -> Result<O::Capture, StartError<O::Error>> {
    let selection = match source {
        NativeScreenSource::Gamescope => {
            let nodes = opener.video_sources().map_err(StartError::Capture)?;
            let node = gamescope_node(&nodes).ok_or(StartError::NoGamescopeNode)?;
            return opener.gamescope(node).map_err(StartError::Capture);
        }
        NativeScreenSource::Portal(PortalSurface::Monitor) => SourceSelection::Monitor,
        NativeScreenSource::Portal(PortalSurface::Window) => SourceSelection::Window,
        NativeScreenSource::Portal(PortalSurface::Any) => SourceSelection::Any,
        NativeScreenSource::Desktop(_) => return Err(StartError::NotLinuxSource),
    };
    let error = match opener.portal(selection) {
        Ok(capture) => return Ok(capture),
        Err(error) => error,
    };
    if selection == SourceSelection::Window || !O::portal_missing(&error) {
        return Err(StartError::Capture(error));
    }
    let Ok(nodes) = opener.video_sources() else {
        return Err(StartError::Capture(error));
    };
    match detect_gamescope(opener.gaming_mode_env(), true, &nodes) {
        Some(node) => opener.gamescope(node).map_err(StartError::Capture),
        None => Err(StartError::Capture(error)),
    }
}
