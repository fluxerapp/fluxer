// SPDX-License-Identifier: AGPL-3.0-or-later

use super::formats::{
    CaptureFormat, DMABUF_MODIFIERS_PER_FORMAT_MAX, DRM_FORMAT_MOD_INVALID, DRM_FORMAT_MOD_LINEAR,
    DmabufFormat, DmabufPolicy,
};
use super::layout::{DmabufFrameLayout, DmabufLayout};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DmabufFeedback {
    ImportFailed {
        format: CaptureFormat,
        modifier: u64,
    },
    HostMemoryRequired,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ImportableFormat {
    pub format: CaptureFormat,
    pub native_modifiers: Vec<u64>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DmabufImporter {
    Vaapi,
    Cuda,
}

impl DmabufImporter {
    const fn fallback_modifiers(self) -> &'static [u64] {
        match self {
            Self::Vaapi => &[DRM_FORMAT_MOD_LINEAR, DRM_FORMAT_MOD_INVALID],
            Self::Cuda => &[DRM_FORMAT_MOD_LINEAR],
        }
    }
}

pub fn importer_policy(importer: DmabufImporter, importable: &[ImportableFormat]) -> DmabufPolicy {
    let fallbacks = importer.fallback_modifiers();
    let formats: Vec<DmabufFormat> = CaptureFormat::ALL
        .iter()
        .filter_map(|&format| {
            let entry = importable.iter().find(|entry| entry.format == format)?;
            let mut modifiers = Vec::with_capacity(DMABUF_MODIFIERS_PER_FORMAT_MAX);
            for &modifier in entry.native_modifiers.iter().chain(fallbacks) {
                if modifiers.len() == DMABUF_MODIFIERS_PER_FORMAT_MAX {
                    break;
                }
                if !modifiers.contains(&modifier) {
                    modifiers.push(modifier);
                }
            }
            Some(DmabufFormat { format, modifiers })
        })
        .collect();
    if formats.is_empty() {
        return DmabufPolicy::Disabled;
    }
    let policy = DmabufPolicy::Formats(formats);
    assert!(policy.validate().is_ok());
    policy
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DmabufNegotiation {
    policy: DmabufPolicy,
}

impl DmabufNegotiation {
    pub fn new(policy: DmabufPolicy) -> Self {
        assert!(policy.validate().is_ok());
        Self { policy }
    }

    pub fn policy(&self) -> &DmabufPolicy {
        &self.policy
    }

    pub fn offered_modifiers(&self) -> usize {
        match &self.policy {
            DmabufPolicy::Disabled => 0,
            DmabufPolicy::Formats(formats) => {
                formats.iter().map(|format| format.modifiers.len()).sum()
            }
        }
    }

    pub fn apply(&mut self, feedback: DmabufFeedback) -> bool {
        let changed = match feedback {
            DmabufFeedback::HostMemoryRequired => {
                let enabled = matches!(self.policy, DmabufPolicy::Formats(_));
                self.policy = DmabufPolicy::Disabled;
                enabled
            }
            DmabufFeedback::ImportFailed { format, modifier } => {
                self.remove_modifier(format, modifier)
            }
        };
        assert!(self.policy.validate().is_ok());
        changed
    }

    fn remove_modifier(&mut self, format: CaptureFormat, modifier: u64) -> bool {
        let DmabufPolicy::Formats(formats) = &mut self.policy else {
            return false;
        };
        let Some(index) = formats.iter().position(|entry| entry.format == format) else {
            return false;
        };
        let entry = &mut formats[index];
        let before = entry.modifiers.len();
        entry.modifiers.retain(|offered| *offered != modifier);
        if entry.modifiers.len() == before {
            return false;
        }
        if entry.modifiers.is_empty() {
            formats.remove(index);
        }
        if formats.is_empty() {
            self.policy = DmabufPolicy::Disabled;
        }
        true
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LayoutVerdict {
    Import(DmabufLayout),
    Skip,
    HostMemoryRequired,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LayoutRejections {
    limit: u32,
    consecutive: u32,
}

impl LayoutRejections {
    pub const fn new(limit: u32) -> Self {
        assert!(limit > 0);
        Self {
            limit,
            consecutive: 0,
        }
    }

    pub fn judge(&mut self, frame: DmabufFrameLayout) -> LayoutVerdict {
        match frame {
            DmabufFrameLayout::Fits(layout) => {
                self.consecutive = 0;
                LayoutVerdict::Import(layout)
            }
            DmabufFrameLayout::Unusable => LayoutVerdict::Skip,
            DmabufFrameLayout::Misfit => {
                self.consecutive = self.consecutive.saturating_add(1);
                if self.consecutive == self.limit {
                    LayoutVerdict::HostMemoryRequired
                } else {
                    LayoutVerdict::Skip
                }
            }
        }
    }
}
