// SPDX-License-Identifier: AGPL-3.0-or-later

use pipewire as pw;
use pw::spa;
use spa::param::video::VideoFormat;
use spa::pod::serialize::PodSerializer;
use spa::pod::{ChoiceValue, Object, Pod, Property, PropertyFlags, Value};
use spa::utils::{Choice, ChoiceEnum, ChoiceFlags, Fraction, Id, Rectangle, SpaTypes};

use super::super::crop::{
    BUFFER_METAS, BufferMeta, SPA_META_HEADER, SPA_META_HEADER_BYTES, SPA_META_REGION_BYTES,
    SPA_META_VIDEO_CROP,
};
use super::super::formats::{
    BufferTransport, CaptureFormat, DMABUF_MODIFIERS_PER_FORMAT_MAX, FormatOffer, modifier_to_spa,
};
use super::super::geometry::{CaptureGeometry, FrameSize};
use super::super::spa_pod;

const _: () = {
    assert!(spa_pod::SPA_TYPE_LONG == spa::sys::SPA_TYPE_Long);
    assert!(spa_pod::SPA_TYPE_OBJECT == spa::sys::SPA_TYPE_Object);
    assert!(spa_pod::SPA_TYPE_CHOICE == spa::sys::SPA_TYPE_Choice);
    assert!(spa_pod::SPA_CHOICE_NONE == spa::sys::SPA_CHOICE_None);
    assert!(spa_pod::SPA_CHOICE_ENUM == spa::sys::SPA_CHOICE_Enum);
    assert!(spa_pod::SPA_POD_PROP_FLAG_MANDATORY == spa::sys::SPA_POD_PROP_FLAG_MANDATORY);
    assert!(spa_pod::SPA_POD_PROP_FLAG_DONT_FIXATE == spa::sys::SPA_POD_PROP_FLAG_DONT_FIXATE);
    assert!(spa_pod::SPA_FORMAT_VIDEO_MODIFIER == spa::sys::SPA_FORMAT_VIDEO_modifier);
    assert!(SPA_META_HEADER == spa::sys::SPA_META_Header);
    assert!(SPA_META_VIDEO_CROP == spa::sys::SPA_META_VideoCrop);
    assert!(SPA_META_HEADER_BYTES == std::mem::size_of::<spa::sys::spa_meta_header>());
    assert!(SPA_META_REGION_BYTES == std::mem::size_of::<spa::sys::spa_meta_region>());
};

pub(super) const BUFFER_PARAMS: usize = 1 + BUFFER_METAS.len();

pub(super) const PIPEWIRE_VIDEO_BUFFER_COUNT: usize = 8;

pub(super) struct PodBytes(Vec<u8>);

impl PodBytes {
    pub(super) fn pod(&self) -> &Pod {
        Pod::from_bytes(&self.0).expect("a serialized pod parses back")
    }
}

fn serialize(value: &Value) -> Option<PodBytes> {
    let bytes = PodSerializer::serialize(std::io::Cursor::new(Vec::new()), value)
        .ok()?
        .0
        .into_inner();
    assert!(!bytes.is_empty());
    Some(PodBytes(bytes))
}

pub(super) const fn spa_format(format: CaptureFormat) -> VideoFormat {
    match format {
        CaptureFormat::Nv12 => VideoFormat::NV12,
        CaptureFormat::Bgrx => VideoFormat::BGRx,
        CaptureFormat::Bgra => VideoFormat::BGRA,
        CaptureFormat::Rgbx => VideoFormat::RGBx,
        CaptureFormat::Rgba => VideoFormat::RGBA,
    }
}

pub(super) fn capture_format(format: VideoFormat) -> Option<CaptureFormat> {
    CaptureFormat::ALL
        .into_iter()
        .find(|candidate| spa_format(*candidate) == format)
}

fn id_property(key: u32, id: u32) -> Property {
    Property {
        key,
        flags: PropertyFlags::empty(),
        value: Value::Id(Id(id)),
    }
}

fn modifier_property(modifiers: &[u64]) -> Property {
    assert!(!modifiers.is_empty());
    assert!(modifiers.len() <= DMABUF_MODIFIERS_PER_FORMAT_MAX);
    let alternatives: Vec<i64> = modifiers.iter().copied().map(modifier_to_spa).collect();
    Property {
        key: spa::sys::SPA_FORMAT_VIDEO_modifier,
        flags: PropertyFlags::MANDATORY | PropertyFlags::DONT_FIXATE,
        value: Value::Choice(ChoiceValue::Long(Choice(
            ChoiceFlags::empty(),
            ChoiceEnum::Enum {
                default: alternatives[0],
                alternatives,
            },
        ))),
    }
}

fn size_property(geometry: &CaptureGeometry) -> Property {
    let range = geometry.offered_sizes();
    let rectangle = |size: FrameSize| Rectangle {
        width: size.width,
        height: size.height,
    };
    Property {
        key: spa::sys::SPA_FORMAT_VIDEO_size,
        flags: PropertyFlags::empty(),
        value: Value::Choice(ChoiceValue::Rectangle(Choice(
            ChoiceFlags::empty(),
            ChoiceEnum::Range {
                default: rectangle(range.default),
                min: rectangle(range.min),
                max: rectangle(range.max),
            },
        ))),
    }
}

fn frame_rate_properties(max_frame_rate: u32) -> [Property; 2] {
    assert!(max_frame_rate > 0);
    [
        Property {
            key: spa::sys::SPA_FORMAT_VIDEO_framerate,
            flags: PropertyFlags::empty(),
            value: Value::Fraction(Fraction { num: 0, denom: 1 }),
        },
        Property {
            key: spa::sys::SPA_FORMAT_VIDEO_maxFramerate,
            flags: PropertyFlags::empty(),
            value: Value::Choice(ChoiceValue::Fraction(Choice(
                ChoiceFlags::empty(),
                ChoiceEnum::Range {
                    default: Fraction {
                        num: max_frame_rate,
                        denom: 1,
                    },
                    min: Fraction { num: 1, denom: 1 },
                    max: Fraction {
                        num: max_frame_rate,
                        denom: 1,
                    },
                },
            ))),
        },
    ]
}

pub(super) fn enum_format_pods(
    offers: &[FormatOffer],
    modifiers: impl Fn(CaptureFormat) -> Option<Vec<u64>>,
    geometry: &CaptureGeometry,
    max_frame_rate: u32,
) -> Option<Vec<PodBytes>> {
    let mut pods = Vec::with_capacity(offers.len());
    for offer in offers {
        let mut properties = vec![
            id_property(
                spa::sys::SPA_FORMAT_mediaType,
                spa::sys::SPA_MEDIA_TYPE_video,
            ),
            id_property(
                spa::sys::SPA_FORMAT_mediaSubtype,
                spa::sys::SPA_MEDIA_SUBTYPE_raw,
            ),
            id_property(
                spa::sys::SPA_FORMAT_VIDEO_format,
                spa_format(offer.format).as_raw(),
            ),
        ];
        if offer.dmabuf {
            properties.push(modifier_property(&modifiers(offer.format)?));
        }
        properties.push(size_property(geometry));
        properties.extend(frame_rate_properties(max_frame_rate));
        pods.push(serialize(&Value::Object(Object {
            type_: SpaTypes::ObjectParamFormat.as_raw(),
            id: spa::param::ParamType::EnumFormat.as_raw(),
            properties,
        }))?);
    }
    Some(pods)
}

fn data_type_mask(transport: BufferTransport) -> i32 {
    let bit = |data_type: spa::buffer::DataType| 1_i32 << data_type.as_raw();
    match transport {
        BufferTransport::Dmabuf => bit(spa::buffer::DataType::DmaBuf),
        BufferTransport::MappedMemory => {
            bit(spa::buffer::DataType::MemPtr) | bit(spa::buffer::DataType::MemFd)
        }
    }
}

fn meta_param(meta: BufferMeta) -> Option<PodBytes> {
    serialize(&Value::Object(Object {
        type_: SpaTypes::ObjectParamMeta.as_raw(),
        id: spa::param::ParamType::Meta.as_raw(),
        properties: vec![
            id_property(spa::sys::SPA_PARAM_META_type, meta.kind),
            Property {
                key: spa::sys::SPA_PARAM_META_size,
                flags: PropertyFlags::empty(),
                value: Value::Int(i32::try_from(meta.bytes).ok()?),
            },
        ],
    }))
}

pub(super) fn buffer_params(transport: BufferTransport) -> Option<[PodBytes; BUFFER_PARAMS]> {
    let buffers = serialize(&Value::Object(Object {
        type_: SpaTypes::ObjectParamBuffers.as_raw(),
        id: spa::param::ParamType::Buffers.as_raw(),
        properties: vec![
            Property {
                key: spa::sys::SPA_PARAM_BUFFERS_buffers,
                flags: PropertyFlags::empty(),
                value: Value::Choice(ChoiceValue::Int(Choice(
                    ChoiceFlags::empty(),
                    ChoiceEnum::Range {
                        default: PIPEWIRE_VIDEO_BUFFER_COUNT as i32,
                        min: 2,
                        max: PIPEWIRE_VIDEO_BUFFER_COUNT as i32,
                    },
                ))),
            },
            Property {
                key: spa::sys::SPA_PARAM_BUFFERS_dataType,
                flags: PropertyFlags::empty(),
                value: Value::Int(data_type_mask(transport)),
            },
        ],
    }))?;
    let [header, crop] = BUFFER_METAS;
    Some([buffers, meta_param(header)?, meta_param(crop)?])
}
