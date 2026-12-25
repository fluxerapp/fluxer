// SPDX-License-Identifier: AGPL-3.0-or-later

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScreenIdentity {
    Ordinal(u64),
    NativeHandle(u64),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DesktopSourceId {
    Screen(ScreenIdentity),
    Window(u64),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidSourceId(pub String);

impl std::fmt::Display for InvalidSourceId {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "invalid desktop capture source id {:?}", self.0)
    }
}

impl std::error::Error for InvalidSourceId {}

const SOURCE_ID_LENGTH_MAX: usize = 64;

impl DesktopSourceId {
    pub fn parse(source_id: &str) -> Result<Self, InvalidSourceId> {
        let invalid = || InvalidSourceId(source_id.chars().take(SOURCE_ID_LENGTH_MAX).collect());
        if source_id.len() > SOURCE_ID_LENGTH_MAX {
            return Err(invalid());
        }
        let mut parts = source_id.split(':');
        let kind = parts.next().ok_or_else(invalid)?;
        let token = parts.next().ok_or_else(invalid)?;
        let extra = parts.next().ok_or_else(invalid)?;
        if parts.next().is_some() {
            return Err(invalid());
        }
        if extra.is_empty() || !extra.bytes().all(|byte| byte.is_ascii_digit()) {
            return Err(invalid());
        }
        let (value, hexadecimal) = parse_token(token).ok_or_else(invalid)?;
        match kind {
            "screen" if hexadecimal => {
                if value == 0 {
                    return Err(invalid());
                }
                Ok(Self::Screen(ScreenIdentity::NativeHandle(value)))
            }
            "screen" => Ok(Self::Screen(ScreenIdentity::Ordinal(value))),
            "window" => {
                if value == 0 {
                    return Err(invalid());
                }
                Ok(Self::Window(value))
            }
            _ => Err(invalid()),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PortalSurface {
    Monitor,
    Window,
    Any,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NativeScreenSource {
    Desktop(DesktopSourceId),
    Portal(PortalSurface),
    Gamescope,
}

impl NativeScreenSource {
    pub fn parse(source_id: &str) -> Result<Self, InvalidSourceId> {
        let surface = match source_id {
            "portal:monitor:0" => PortalSurface::Monitor,
            "portal:window:0" => PortalSurface::Window,
            "portal:any:0" => PortalSurface::Any,
            "pipewire:gamescope:0" => return Ok(Self::Gamescope),
            other => return DesktopSourceId::parse(other).map(Self::Desktop),
        };
        Ok(Self::Portal(surface))
    }
}

fn parse_token(token: &str) -> Option<(u64, bool)> {
    if let Some(hex) = token
        .strip_prefix("0x")
        .or_else(|| token.strip_prefix("0X"))
    {
        if hex.is_empty() || !hex.bytes().all(|byte| byte.is_ascii_hexdigit()) {
            return None;
        }
        return u64::from_str_radix(hex, 16).ok().map(|value| (value, true));
    }
    if token.is_empty() || !token.bytes().all(|byte| byte.is_ascii_digit()) {
        return None;
    }
    token.parse::<u64>().ok().map(|value| (value, false))
}
