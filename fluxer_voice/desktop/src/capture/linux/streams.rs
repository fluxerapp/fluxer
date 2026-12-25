// SPDX-License-Identifier: AGPL-3.0-or-later

use super::policy::{SOURCE_TYPE_MONITOR, SOURCE_TYPE_WINDOW};

pub const PORTAL_STREAMS_MAX: usize = 64;
pub const PORTAL_STREAM_PROPERTIES_MAX: usize = 64;
pub const PORTAL_STRING_BYTES_MAX: usize = 32 * 1024;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PortalSourceKind {
    Monitor,
    Window,
}

impl PortalSourceKind {
    pub const fn from_portal(source_type: u32) -> Option<Self> {
        match source_type {
            SOURCE_TYPE_MONITOR => Some(Self::Monitor),
            SOURCE_TYPE_WINDOW => Some(Self::Window),
            _ => None,
        }
    }

    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Monitor => "monitor",
            Self::Window => "window",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PortalStream {
    pub node_id: u32,
    pub kind: Option<PortalSourceKind>,
    pub mapping_id: Option<String>,
    pub size: Option<(u32, u32)>,
    pub position: Option<(i32, i32)>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidPortalStream(pub &'static str);

impl std::fmt::Display for InvalidPortalStream {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "invalid ScreenCast stream: {}", self.0)
    }
}

impl std::error::Error for InvalidPortalStream {}

#[derive(Debug, Default)]
pub struct PortalStreamBuilder {
    source_type: Option<u32>,
    mapping_id: Option<String>,
    size: Option<(u32, u32)>,
    position: Option<(i32, i32)>,
    properties: usize,
}

impl PortalStreamBuilder {
    fn count(&mut self) -> Result<(), InvalidPortalStream> {
        self.properties += 1;
        if self.properties > PORTAL_STREAM_PROPERTIES_MAX {
            return Err(InvalidPortalStream("too many stream properties"));
        }
        Ok(())
    }

    pub fn ignored_property(&mut self) -> Result<(), InvalidPortalStream> {
        self.count()
    }

    pub fn source_type(&mut self, value: u32) -> Result<(), InvalidPortalStream> {
        self.count()?;
        if self.source_type.replace(value).is_some() {
            return Err(InvalidPortalStream("duplicate source_type"));
        }
        Ok(())
    }

    pub fn mapping_id(&mut self, value: &str) -> Result<(), InvalidPortalStream> {
        self.count()?;
        if value.is_empty() || value.len() > PORTAL_STRING_BYTES_MAX {
            return Err(InvalidPortalStream("mapping_id is empty or too long"));
        }
        if self.mapping_id.replace(value.to_owned()).is_some() {
            return Err(InvalidPortalStream("duplicate mapping_id"));
        }
        Ok(())
    }

    pub fn size(&mut self, width: i32, height: i32) -> Result<(), InvalidPortalStream> {
        self.count()?;
        let width = u32::try_from(width).map_err(|_| InvalidPortalStream("negative width"))?;
        let height = u32::try_from(height).map_err(|_| InvalidPortalStream("negative height"))?;
        if (width == 0) != (height == 0) {
            return Err(InvalidPortalStream("only one size dimension is zero"));
        }
        if self.size.replace((width, height)).is_some() {
            return Err(InvalidPortalStream("duplicate size"));
        }
        Ok(())
    }

    pub fn position(&mut self, x: i32, y: i32) -> Result<(), InvalidPortalStream> {
        self.count()?;
        if self.position.replace((x, y)).is_some() {
            return Err(InvalidPortalStream("duplicate position"));
        }
        Ok(())
    }

    pub fn finish(self, node_id: u32) -> Result<PortalStream, InvalidPortalStream> {
        if node_id == 0 {
            return Err(InvalidPortalStream("node id is zero"));
        }
        let kind = match self.source_type {
            None => None,
            Some(source_type) => Some(
                PortalSourceKind::from_portal(source_type)
                    .ok_or(InvalidPortalStream("unknown source_type"))?,
            ),
        };
        Ok(PortalStream {
            node_id,
            kind,
            mapping_id: self.mapping_id,
            size: self
                .size
                .filter(|(width, height)| *width > 0 && *height > 0),
            position: self.position,
        })
    }
}

pub fn select_stream(streams: Vec<PortalStream>) -> Result<PortalStream, InvalidPortalStream> {
    if streams.len() > PORTAL_STREAMS_MAX {
        return Err(InvalidPortalStream("too many streams"));
    }
    for (index, stream) in streams.iter().enumerate() {
        if streams[..index]
            .iter()
            .any(|prior| prior.node_id == stream.node_id)
        {
            return Err(InvalidPortalStream("duplicate node id"));
        }
    }
    streams
        .into_iter()
        .next()
        .ok_or(InvalidPortalStream("no stream"))
}
