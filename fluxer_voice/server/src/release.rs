// SPDX-License-Identifier: AGPL-3.0-or-later

pub const VERSION: &str = pick(option_env!("BUILD_VERSION"), env!("CARGO_PKG_VERSION"));
pub const COMMIT: &str = pick(option_env!("SOURCE_SHA"), "unknown");
pub const LABEL_BYTES_MAX: usize = 128;

const _: () = assert!(label_safe(VERSION), "BUILD_VERSION must be a short label");
const _: () = assert!(label_safe(COMMIT), "SOURCE_SHA must be a short label");

pub const fn pick<'a>(built: Option<&'a str>, fallback: &'a str) -> &'a str {
    match built {
        Some(value) if !value.is_empty() => value,
        _ => fallback,
    }
}

pub const fn label_safe(value: &str) -> bool {
    let bytes = value.as_bytes();
    if bytes.is_empty() || bytes.len() > LABEL_BYTES_MAX {
        return false;
    }
    let mut index = 0;
    while index < bytes.len() {
        let byte = bytes[index];
        if !(byte.is_ascii_alphanumeric() || matches!(byte, b'.' | b'-' | b'_' | b'+' | b'~')) {
            return false;
        }
        index += 1;
    }
    true
}
