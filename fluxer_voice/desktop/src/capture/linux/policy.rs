// SPDX-License-Identifier: AGPL-3.0-or-later

pub const PORTAL_DESTINATION: &str = "org.freedesktop.portal.Desktop";
pub const PORTAL_PATH: &str = "/org/freedesktop/portal/desktop";
pub const SCREEN_CAST_INTERFACE: &str = "org.freedesktop.portal.ScreenCast";
pub const REQUEST_INTERFACE: &str = "org.freedesktop.portal.Request";
pub const SESSION_INTERFACE: &str = "org.freedesktop.portal.Session";
pub const PROPERTIES_INTERFACE: &str = "org.freedesktop.DBus.Properties";

pub const SCREEN_CAST_VERSION_MIN: u32 = 1;
pub const SCREEN_CAST_CURSOR_MODES_VERSION: u32 = 2;
pub const SCREEN_CAST_PERSIST_VERSION: u32 = 4;

pub const CURSOR_MODE_HIDDEN: u32 = 1;
pub const CURSOR_MODE_EMBEDDED: u32 = 2;
pub const SOURCE_TYPE_MONITOR: u32 = 1;
pub const SOURCE_TYPE_WINDOW: u32 = 2;
pub const PERSIST_MODE_PERSISTENT: u32 = 2;

pub const RESPONSE_SUCCESS: u32 = 0;
pub const RESPONSE_CANCELLED: u32 = 1;

pub const RESTORE_TOKEN_BYTES_MAX: usize = 512;
const WAYLAND_HANDLE_BYTES_MAX: usize = 256;
pub const HANDLE_TOKEN_RANDOM_BYTES: usize = 16;
const X11_HANDLE_BYTES_32: usize = 4;
const X11_HANDLE_BYTES_64: usize = 8;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ParentWindow {
    Unparented,
    X11(u64),
    Wayland(String),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidParentWindow(pub &'static str);

impl std::fmt::Display for InvalidParentWindow {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "invalid portal parent window: {}", self.0)
    }
}

impl std::error::Error for InvalidParentWindow {}

impl ParentWindow {
    pub fn x11(xid: u64) -> Result<Self, InvalidParentWindow> {
        if xid == 0 {
            return Err(InvalidParentWindow("the X11 window id is zero"));
        }
        if xid > u64::from(u32::MAX) {
            return Err(InvalidParentWindow("the X11 window id exceeds 32 bits"));
        }
        Ok(Self::X11(xid))
    }

    pub fn x11_from_native_handle(handle: &[u8]) -> Result<Self, InvalidParentWindow> {
        let xid = match handle.len() {
            X11_HANDLE_BYTES_32 => {
                let mut bytes = [0_u8; X11_HANDLE_BYTES_32];
                bytes.copy_from_slice(handle);
                u64::from(u32::from_ne_bytes(bytes))
            }
            X11_HANDLE_BYTES_64 => {
                let mut bytes = [0_u8; X11_HANDLE_BYTES_64];
                bytes.copy_from_slice(handle);
                u64::from_ne_bytes(bytes)
            }
            _ => {
                return Err(InvalidParentWindow(
                    "the X11 native window handle is neither 4 nor 8 bytes",
                ));
            }
        };
        Self::x11(xid)
    }

    pub fn wayland(handle: &str) -> Result<Self, InvalidParentWindow> {
        if handle.is_empty() {
            return Err(InvalidParentWindow("the Wayland handle is empty"));
        }
        if handle.len() > WAYLAND_HANDLE_BYTES_MAX {
            return Err(InvalidParentWindow("the Wayland handle is too long"));
        }
        if !handle.bytes().all(|byte| byte.is_ascii_graphic()) {
            return Err(InvalidParentWindow(
                "the Wayland handle has a non-printable byte",
            ));
        }
        Ok(Self::Wayland(handle.to_owned()))
    }

    pub fn identifier(&self) -> String {
        match self {
            Self::Unparented => String::new(),
            Self::X11(xid) => format!("x11:{xid:x}"),
            Self::Wayland(handle) => format!("wayland:{handle}"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SourceSelection {
    Monitor,
    Window,
    Any,
}

impl SourceSelection {
    const fn wanted_mask(self) -> u32 {
        match self {
            Self::Monitor => SOURCE_TYPE_MONITOR,
            Self::Window => SOURCE_TYPE_WINDOW,
            Self::Any => SOURCE_TYPE_MONITOR | SOURCE_TYPE_WINDOW,
        }
    }

    pub const fn portal_types(self, available: u32) -> Option<u32> {
        let mask = self.wanted_mask() & available;
        if mask == 0 {
            return None;
        }
        Some(mask)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CursorPlan {
    Omitted,
    Hidden,
    Embedded,
}

impl CursorPlan {
    pub const fn portal_mode(self) -> Option<u32> {
        match self {
            Self::Omitted => None,
            Self::Hidden => Some(CURSOR_MODE_HIDDEN),
            Self::Embedded => Some(CURSOR_MODE_EMBEDDED),
        }
    }

    pub const fn from_portal_mode(mode: u32) -> Option<Self> {
        match mode {
            CURSOR_MODE_HIDDEN => Some(Self::Hidden),
            CURSOR_MODE_EMBEDDED => Some(Self::Embedded),
            _ => None,
        }
    }
}

pub const fn choose_cursor_plan(
    version: u32,
    available_modes: u32,
    show_cursor: bool,
) -> CursorPlan {
    if version < SCREEN_CAST_CURSOR_MODES_VERSION {
        return CursorPlan::Omitted;
    }
    let embedded = available_modes & CURSOR_MODE_EMBEDDED != 0;
    let hidden = available_modes & CURSOR_MODE_HIDDEN != 0;
    match (show_cursor, embedded, hidden) {
        (true, true, _) | (false, true, false) => CursorPlan::Embedded,
        (_, _, true) => CursorPlan::Hidden,
        (_, false, false) => CursorPlan::Omitted,
    }
}

pub const fn supports_restore_tokens(version: u32) -> bool {
    version >= SCREEN_CAST_PERSIST_VERSION
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidRestoreToken;

impl std::fmt::Display for InvalidRestoreToken {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("invalid ScreenCast restore token")
    }
}

impl std::error::Error for InvalidRestoreToken {}

pub fn validate_restore_token(token: &str) -> Result<(), InvalidRestoreToken> {
    if token.is_empty() || token.len() > RESTORE_TOKEN_BYTES_MAX {
        return Err(InvalidRestoreToken);
    }
    if !token.bytes().all(|byte| byte.is_ascii_graphic()) {
        return Err(InvalidRestoreToken);
    }
    Ok(())
}

#[derive(Clone, PartialEq, Eq)]
pub struct RestoreToken(String);

impl RestoreToken {
    pub fn parse(token: &str) -> Result<Self, InvalidRestoreToken> {
        validate_restore_token(token)?;
        Ok(Self(token.to_owned()))
    }

    pub fn as_str(&self) -> &str {
        &self.0
    }

    pub fn into_string(self) -> String {
        self.0
    }
}

impl std::fmt::Debug for RestoreToken {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "RestoreToken({} bytes)", self.0.len())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TokenPlan<'a> {
    pub persist: bool,
    pub restore: Option<&'a RestoreToken>,
}

pub const fn plan_restore_token(
    version: u32,
    persist: bool,
    restore: Option<&RestoreToken>,
) -> TokenPlan<'_> {
    if !supports_restore_tokens(version) {
        return TokenPlan {
            persist: false,
            restore: None,
        };
    }
    TokenPlan { persist, restore }
}

pub fn issued_restore_token(persist: bool, issued: Option<&str>) -> Option<RestoreToken> {
    if !persist {
        return None;
    }
    issued.and_then(|token| RestoreToken::parse(token).ok())
}

pub fn handle_token(prefix: &str, random: &[u8; HANDLE_TOKEN_RANDOM_BYTES]) -> String {
    assert!(!prefix.is_empty());
    assert!(
        prefix
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
    );
    let mut token = String::with_capacity(prefix.len() + 1 + random.len() * 2);
    token.push_str(prefix);
    token.push('_');
    for byte in random {
        token.push(char::from(HEX_DIGITS[usize::from(byte >> 4)]));
        token.push(char::from(HEX_DIGITS[usize::from(byte & 0x0f)]));
    }
    token
}

const HEX_DIGITS: &[u8; 16] = b"0123456789abcdef";

fn sender_component(unique_name: &str) -> String {
    let trimmed = unique_name.strip_prefix(':').unwrap_or(unique_name);
    trimmed.replace('.', "_")
}

pub fn request_path(unique_name: &str, token: &str) -> String {
    format!(
        "/org/freedesktop/portal/desktop/request/{}/{token}",
        sender_component(unique_name)
    )
}

pub fn session_path(unique_name: &str, token: &str) -> String {
    format!(
        "/org/freedesktop/portal/desktop/session/{}/{token}",
        sender_component(unique_name)
    )
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PortalFailure {
    NoBackend(String),
    NoSourceType,
    Cancelled,
    Ended,
    NoStreams,
    Timeout,
    Protocol(String),
    Bus(String),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ShareFailureCode {
    PortalEmpty,
    Cancelled,
    Error,
}

impl ShareFailureCode {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::PortalEmpty => "portal-empty",
            Self::Cancelled => "cancelled",
            Self::Error => "error",
        }
    }
}

impl PortalFailure {
    pub const fn from_response_code(code: u32) -> Option<Self> {
        match code {
            RESPONSE_SUCCESS => None,
            RESPONSE_CANCELLED => Some(Self::Cancelled),
            _ => Some(Self::Ended),
        }
    }

    pub const fn code(&self) -> ShareFailureCode {
        match self {
            Self::NoBackend(_) | Self::NoSourceType | Self::Ended | Self::NoStreams => {
                ShareFailureCode::PortalEmpty
            }
            Self::Cancelled => ShareFailureCode::Cancelled,
            Self::Timeout | Self::Protocol(_) | Self::Bus(_) => ShareFailureCode::Error,
        }
    }
}

impl std::fmt::Display for PortalFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::NoBackend(reason) => write!(formatter, "no ScreenCast portal backend: {reason}"),
            Self::NoSourceType => formatter
                .write_str("the ScreenCast portal offers none of the requested source types"),
            Self::Cancelled => {
                formatter.write_str("the screen share was cancelled in the portal dialog")
            }
            Self::Ended => formatter.write_str("the ScreenCast portal ended the request"),
            Self::NoStreams => formatter.write_str("the ScreenCast portal returned no stream"),
            Self::Timeout => formatter.write_str("the ScreenCast portal did not answer in time"),
            Self::Protocol(reason) => {
                write!(formatter, "ScreenCast portal protocol error: {reason}")
            }
            Self::Bus(reason) => write!(formatter, "session bus error: {reason}"),
        }
    }
}
