// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX;
use crate::video_rtp::temporal::TemporalLayer;

pub const AV1_DD_TEMPLATE_ID_KEY: u8 = 0;
pub const AV1_DD_TEMPLATE_ID_DELTA: u8 = 1;

const AV1_DD_DTI_NOT_PRESENT: u8 = 0;
const AV1_DD_DTI_DISCARDABLE: u8 = 1;
const AV1_DD_DTI_SWITCH: u8 = 2;
const AV1_DD_DTI_REQUIRED: u8 = 3;
const AV1_DD_NEXT_LAYER_SAME: u32 = 0;
const AV1_DD_NEXT_LAYER_TEMPORAL: u32 = 1;
const AV1_DD_NO_MORE_TEMPLATES: u32 = 3;
const AV1_DD_FDIFF_MAX: u16 = 1 << 12;
const AV1_DD_CHAIN_COUNT: u32 = 1;

struct Av1Template {
    temporal_id: u8,
    dtis: &'static [u8],
    frame_diff: Option<u8>,
    chain_diff: u8,
}

const fn template(
    temporal_id: u8,
    dtis: &'static [u8],
    frame_diff: Option<u8>,
    chain_diff: u8,
) -> Av1Template {
    Av1Template {
        temporal_id,
        dtis,
        frame_diff,
        chain_diff,
    }
}

const S: u8 = AV1_DD_DTI_SWITCH;
const D: u8 = AV1_DD_DTI_DISCARDABLE;
const R: u8 = AV1_DD_DTI_REQUIRED;
const N: u8 = AV1_DD_DTI_NOT_PRESENT;

const L1T1_TEMPLATES: [Av1Template; 2] =
    [template(0, &[S], None, 0), template(0, &[R], Some(1), 1)];

const L1T2_TEMPLATES: [Av1Template; 3] = [
    template(0, &[S, S], None, 0),
    template(0, &[S, S], Some(2), 2),
    template(1, &[N, D], Some(1), 1),
];

const L1T3_TEMPLATES: [Av1Template; 5] = [
    template(0, &[S, S, S], None, 0),
    template(0, &[S, S, S], Some(4), 4),
    template(1, &[N, D, S], Some(2), 2),
    template(2, &[N, N, D], Some(1), 1),
    template(2, &[N, N, D], Some(1), 3),
];

const L1T3_TEMPLATE_ID_UPPER_AFTER_BASE: u8 = 3;
const L1T3_TEMPLATE_ID_UPPER_AFTER_MIDDLE: u8 = 4;
const TEMPLATE_ID_MIDDLE: u8 = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Av1TemplateStructure {
    L1T1,
    L1T2,
    L1T3,
}

impl Av1TemplateStructure {
    pub const fn for_layer(layer: TemporalLayer) -> Self {
        match layer.count() {
            1 => Self::L1T1,
            2 => Self::L1T2,
            _ => Self::L1T3,
        }
    }

    const fn templates(self) -> &'static [Av1Template] {
        match self {
            Self::L1T1 => &L1T1_TEMPLATES,
            Self::L1T2 => &L1T2_TEMPLATES,
            Self::L1T3 => &L1T3_TEMPLATES,
        }
    }

    const fn decode_targets(self) -> usize {
        self.templates()[0].dtis.len()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Av1CustomDependency {
    pub frame_diff: Option<u16>,
    pub chain_diff: u8,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Av1FrameDependency {
    pub frame_number: u16,
    pub template_id: u8,
    pub structure: Option<Av1TemplateStructure>,
    pub custom: Option<Av1CustomDependency>,
}

impl Av1FrameDependency {
    pub const fn single_layer(frame_number: u16, keyframe: bool, template_structure: bool) -> Self {
        Self {
            frame_number,
            template_id: if keyframe {
                AV1_DD_TEMPLATE_ID_KEY
            } else {
                AV1_DD_TEMPLATE_ID_DELTA
            },
            structure: if template_structure {
                Some(Av1TemplateStructure::L1T1)
            } else {
                None
            },
            custom: None,
        }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Av1DependencyTracker {
    next_frame_number: u16,
    structure: Option<Av1TemplateStructure>,
    base: Option<u16>,
    middle: Option<u16>,
}

impl Av1DependencyTracker {
    pub const fn new() -> Self {
        Self {
            next_frame_number: 0,
            structure: None,
            base: None,
            middle: None,
        }
    }

    pub fn next(&mut self, keyframe: bool, layer: TemporalLayer) -> Av1FrameDependency {
        let frame_number = self.next_frame_number;
        self.next_frame_number = frame_number.wrapping_add(1);
        let structure = Av1TemplateStructure::for_layer(layer);
        if keyframe {
            self.structure = Some(structure);
            self.base = Some(frame_number);
            self.middle = None;
            return Av1FrameDependency {
                frame_number,
                template_id: AV1_DD_TEMPLATE_ID_KEY,
                structure: Some(structure),
                custom: None,
            };
        }
        let sends_structure = self.structure != Some(structure);
        self.structure = Some(structure);
        let since =
            |earlier: Option<u16>| earlier.map(|earlier| frame_number.wrapping_sub(earlier));
        let (template_id, reference) = match (structure, layer.id()) {
            (_, 0) => (AV1_DD_TEMPLATE_ID_DELTA, self.base),
            (Av1TemplateStructure::L1T3, 2) if self.middle.is_some() => {
                (L1T3_TEMPLATE_ID_UPPER_AFTER_MIDDLE, self.middle)
            }
            (Av1TemplateStructure::L1T3, 2) => (L1T3_TEMPLATE_ID_UPPER_AFTER_BASE, self.base),
            _ => (TEMPLATE_ID_MIDDLE, self.base),
        };
        let actual = since(self.base).map(|chain_diff| (since(reference), chain_diff));
        match layer.id() {
            0 => {
                self.base = Some(frame_number);
                self.middle = None;
            }
            1 if structure == Av1TemplateStructure::L1T3 => self.middle = Some(frame_number),
            _ => {}
        }
        let template = &structure.templates()[usize::from(template_id)];
        let custom = actual
            .filter(|_| !sends_structure)
            .and_then(|(frame_diff, chain_diff)| {
                let frame_diff = frame_diff.filter(|diff| (1..=AV1_DD_FDIFF_MAX).contains(diff));
                let chain_diff = u8::try_from(chain_diff).unwrap_or(0);
                let nominal = frame_diff == template.frame_diff.map(u16::from)
                    && chain_diff == template.chain_diff;
                (!nominal).then_some(Av1CustomDependency {
                    frame_diff,
                    chain_diff,
                })
            });
        Av1FrameDependency {
            frame_number,
            template_id,
            structure: sends_structure.then_some(structure),
            custom,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Av1DependencyDescriptorValue {
    value: [u8; RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX],
    len: usize,
}

impl Av1DependencyDescriptorValue {
    pub fn as_slice(&self) -> &[u8] {
        &self.value[..self.len]
    }

    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Av1DependencyDescriptorFrame {
    pub start_of_frame: bool,
    pub end_of_frame: bool,
    pub dependency: Av1FrameDependency,
}

pub fn av1_dependency_descriptor_value(
    frame: Av1DependencyDescriptorFrame,
) -> Av1DependencyDescriptorValue {
    let Av1DependencyDescriptorFrame {
        start_of_frame,
        end_of_frame,
        dependency,
    } = frame;
    assert!(dependency.template_id < 64);
    let mut writer = BitWriter::new();
    writer.write_bit(start_of_frame);
    writer.write_bit(end_of_frame);
    writer.write_bits(6, u32::from(dependency.template_id));
    writer.write_bits(16, u32::from(dependency.frame_number));
    let custom = dependency.custom.filter(|_| dependency.structure.is_none());
    if dependency.structure.is_none() && custom.is_none() {
        return writer.finish();
    }
    writer.write_bit(dependency.structure.is_some());
    writer.write_bit(false);
    writer.write_bit(false);
    writer.write_bit(custom.is_some());
    writer.write_bit(custom.is_some());
    if let Some(structure) = dependency.structure {
        write_template_structure(&mut writer, structure);
    }
    if let Some(custom) = custom {
        write_custom_dependency(&mut writer, custom);
    }
    writer.finish()
}

fn write_template_structure(writer: &mut BitWriter, structure: Av1TemplateStructure) {
    let templates = structure.templates();
    let decode_targets = structure.decode_targets();
    writer.write_bits(6, 0);
    writer.write_bits(5, (decode_targets - 1) as u32);
    for (index, template) in templates.iter().enumerate() {
        let next_layer = match templates.get(index + 1) {
            None => AV1_DD_NO_MORE_TEMPLATES,
            Some(next) if next.temporal_id == template.temporal_id => AV1_DD_NEXT_LAYER_SAME,
            Some(next) => {
                assert_eq!(next.temporal_id, template.temporal_id + 1);
                AV1_DD_NEXT_LAYER_TEMPORAL
            }
        };
        writer.write_bits(2, next_layer);
    }
    for template in templates {
        assert_eq!(template.dtis.len(), decode_targets);
        for dti in template.dtis {
            writer.write_bits(2, u32::from(*dti));
        }
    }
    for template in templates {
        if let Some(frame_diff) = template.frame_diff {
            writer.write_bit(true);
            writer.write_bits(4, u32::from(frame_diff - 1));
        }
        writer.write_bit(false);
    }
    writer.write_ns(decode_targets as u32 + 1, AV1_DD_CHAIN_COUNT);
    for _ in 0..decode_targets {
        writer.write_ns(AV1_DD_CHAIN_COUNT, 0);
    }
    for template in templates {
        writer.write_bits(4, u32::from(template.chain_diff));
    }
    writer.write_bit(false);
}

fn write_custom_dependency(writer: &mut BitWriter, custom: Av1CustomDependency) {
    if let Some(frame_diff) = custom.frame_diff {
        assert!((1..=AV1_DD_FDIFF_MAX).contains(&frame_diff));
        let minus_one = u32::from(frame_diff - 1);
        let size = (32 - minus_one.leading_zeros()).div_ceil(4).max(1);
        writer.write_bits(2, size);
        writer.write_bits((4 * size) as u8, minus_one);
    }
    writer.write_bits(2, 0);
    writer.write_bits(8, u32::from(custom.chain_diff));
}

struct BitWriter {
    value: [u8; RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX],
    bit_len: usize,
}

impl BitWriter {
    fn new() -> Self {
        Self {
            value: [0; RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX],
            bit_len: 0,
        }
    }

    fn write_bit(&mut self, bit: bool) {
        self.write_bits(1, u32::from(bit));
    }

    fn write_bits(&mut self, count: u8, value: u32) {
        assert!(count <= 24);
        assert!(self.bit_len + usize::from(count) <= RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX * 8);
        for offset in (0..count).rev() {
            let bit = (value >> offset) & 1;
            let byte_index = self.bit_len / 8;
            let bit_index = 7 - self.bit_len % 8;
            if bit != 0 {
                self.value[byte_index] |= 1 << bit_index;
            }
            self.bit_len += 1;
        }
    }

    fn write_ns(&mut self, n: u32, value: u32) {
        assert!(n > 0);
        assert!(value < n);
        if n == 1 {
            return;
        }
        let width = 32 - n.leading_zeros();
        let minimum = (1u32 << width) - n;
        if value < minimum {
            self.write_bits((width - 1) as u8, value);
            return;
        }
        self.write_bits(width as u8, value + minimum);
    }

    fn finish(self) -> Av1DependencyDescriptorValue {
        let len = self.bit_len.div_ceil(8);
        assert!(len > 0);
        assert!(len <= RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX);
        Av1DependencyDescriptorValue {
            value: self.value,
            len,
        }
    }
}
