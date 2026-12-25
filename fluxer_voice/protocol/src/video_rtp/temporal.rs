// SPDX-License-Identifier: AGPL-3.0-or-later

pub const VIDEO_TEMPORAL_LAYERS_MAX: u8 = 3;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TemporalLayer {
    id: u8,
    count: u8,
}

impl TemporalLayer {
    pub const SINGLE: Self = Self { id: 0, count: 1 };

    pub const fn new(id: u8, count: u8) -> Option<Self> {
        if count == 0 || count > VIDEO_TEMPORAL_LAYERS_MAX || id >= count {
            return None;
        }
        Some(Self { id, count })
    }

    pub const fn id(self) -> u8 {
        self.id
    }

    pub const fn count(self) -> u8 {
        self.count
    }

    pub const fn is_layered(self) -> bool {
        self.count > 1
    }
}

impl Default for TemporalLayer {
    fn default() -> Self {
        Self::SINGLE
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TemporalPicture {
    pub temporal_id: u8,
    pub layer_sync: bool,
    pub tl0_pic_idx: u8,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct TemporalPictureTracker {
    tl0_pic_idx: u8,
    since_base: u8,
}

impl TemporalPictureTracker {
    pub const fn new() -> Self {
        Self {
            tl0_pic_idx: 0,
            since_base: 0,
        }
    }

    pub fn next(&mut self, layer: TemporalLayer) -> Option<TemporalPicture> {
        if !layer.is_layered() {
            *self = Self::new();
            return None;
        }
        let temporal_id = layer.id();
        let layer_sync = if temporal_id == 0 {
            self.tl0_pic_idx = self.tl0_pic_idx.wrapping_add(1);
            self.since_base = 0;
            false
        } else {
            let at_or_below = ((1u8 << (temporal_id + 1)) - 1) & !1;
            let sync = self.since_base & at_or_below == 0;
            self.since_base |= 1 << temporal_id;
            sync
        };
        Some(TemporalPicture {
            temporal_id,
            layer_sync,
            tl0_pic_idx: self.tl0_pic_idx,
        })
    }
}
