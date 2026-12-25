// SPDX-License-Identifier: AGPL-3.0-or-later

pub const NATIVE_CAPTURE_MIN_MACOS: (i64, i64, i64) = (13, 0, 0);

pub const fn meets_floor(version: (i64, i64, i64), floor: (i64, i64, i64)) -> bool {
    if version.0 != floor.0 {
        return version.0 > floor.0;
    }
    if version.1 != floor.1 {
        return version.1 > floor.1;
    }
    version.2 >= floor.2
}

pub fn format_version(version: (i64, i64, i64)) -> String {
    if version.2 == 0 {
        format!("{}.{}", version.0, version.1)
    } else {
        format!("{}.{}.{}", version.0, version.1, version.2)
    }
}

pub fn current_macos_version() -> (i64, i64, i64) {
    let version = objc2_foundation::NSProcessInfo::processInfo().operatingSystemVersion();
    (
        version.majorVersion as i64,
        version.minorVersion as i64,
        version.patchVersion as i64,
    )
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SupportClassification {
    pub supported: bool,
    pub reason: String,
}

pub fn classify_support(detected: (i64, i64, i64)) -> SupportClassification {
    let floor = format_version(NATIVE_CAPTURE_MIN_MACOS);
    let detected_text = format_version(detected);
    if meets_floor(detected, NATIVE_CAPTURE_MIN_MACOS) {
        return SupportClassification {
            supported: true,
            reason: format!(
                "ScreenCaptureKit capture is supported on macOS {detected_text} (requires macOS {floor} or later)"
            ),
        };
    }
    SupportClassification {
        supported: false,
        reason: format!(
            "native screen capture requires macOS {floor} or later, this Mac runs macOS {detected_text}"
        ),
    }
}
