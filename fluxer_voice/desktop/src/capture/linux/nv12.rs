// SPDX-License-Identifier: AGPL-3.0-or-later

use super::formats::RgbLayout;
use super::geometry::FrameSize;

pub fn plane_required_bytes(row_bytes: usize, stride: usize, rows: usize) -> Option<usize> {
    if rows == 0 || stride < row_bytes {
        return None;
    }
    (rows - 1).checked_mul(stride)?.checked_add(row_bytes)
}

#[derive(Debug, Clone, Copy)]
pub struct StridedNv12<'a> {
    pub size: FrameSize,
    pub y_plane: &'a [u8],
    pub y_stride: usize,
    pub uv_plane: &'a [u8],
    pub uv_stride: usize,
}

pub fn pack_nv12(source: StridedNv12<'_>, dst: &mut [u8]) -> bool {
    let Some(total) = source.size.nv12_bytes() else {
        return false;
    };
    if dst.len() != total {
        return false;
    }
    let width = source.size.width as usize;
    let height = source.size.height as usize;
    let Some(y_required) = plane_required_bytes(width, source.y_stride, height) else {
        return false;
    };
    let Some(uv_required) = plane_required_bytes(width, source.uv_stride, height / 2) else {
        return false;
    };
    if source.y_plane.len() < y_required || source.uv_plane.len() < uv_required {
        return false;
    }
    let (dst_y, dst_uv) = dst.split_at_mut(width * height);
    copy_rows(dst_y, source.y_plane, width, source.y_stride, height);
    copy_rows(dst_uv, source.uv_plane, width, source.uv_stride, height / 2);
    true
}

fn copy_rows(dst: &mut [u8], src: &[u8], row_bytes: usize, src_stride: usize, rows: usize) {
    if src_stride == row_bytes {
        dst[..row_bytes * rows].copy_from_slice(&src[..row_bytes * rows]);
        return;
    }
    for (row, dst_row) in dst.chunks_exact_mut(row_bytes).take(rows).enumerate() {
        let offset = row * src_stride;
        dst_row.copy_from_slice(&src[offset..offset + row_bytes]);
    }
}

#[derive(Debug, Clone, Copy)]
pub struct RgbSource<'a> {
    pub pixels: &'a [u8],
    pub stride: usize,
    pub size: FrameSize,
    pub layout: RgbLayout,
}

impl RgbSource<'_> {
    fn is_valid_for(&self, dst: &[u8]) -> bool {
        let Some(total) = self.size.nv12_bytes() else {
            return false;
        };
        if dst.len() < total {
            return false;
        }
        let Some(row_bytes) = (self.size.width as usize).checked_mul(4) else {
            return false;
        };
        let Some(required) =
            plane_required_bytes(row_bytes, self.stride, self.size.height as usize)
        else {
            return false;
        };
        self.pixels.len() >= required
    }
}

pub const fn bt709_limited_luma(r: i32, g: i32, b: i32) -> u8 {
    let y = ((47 * r + 157 * g + 16 * b + 128) >> 8) + 16;
    if y < 0 {
        return 0;
    }
    if y > 255 {
        return 255;
    }
    y as u8
}

const fn clamp_sample(value: i32) -> u8 {
    if value < 0 {
        return 0;
    }
    if value > 255 {
        return 255;
    }
    value as u8
}

pub const fn bt709_limited_chroma(r: i32, g: i32, b: i32) -> (u8, u8) {
    let u = ((-26 * r - 86 * g + 112 * b + 128) >> 8) + 128;
    let v = ((112 * r - 102 * g - 10 * b + 128) >> 8) + 128;
    (clamp_sample(u), clamp_sample(v))
}

pub fn rgb_to_nv12_scalar(source: RgbSource<'_>, dst: &mut [u8]) -> bool {
    if !source.is_valid_for(dst) {
        return false;
    }
    let width = source.size.width as usize;
    let height = source.size.height as usize;
    let RgbLayout { red, green, blue } = source.layout;
    let (dst_y, dst_uv) = dst.split_at_mut(width * height);
    for row in 0..height {
        let src_row = &source.pixels[row * source.stride..row * source.stride + width * 4];
        let dst_row = &mut dst_y[row * width..(row + 1) * width];
        for (pixel, luma) in src_row.as_chunks::<4>().0.iter().zip(dst_row.iter_mut()) {
            *luma = bt709_limited_luma(
                i32::from(pixel[red]),
                i32::from(pixel[green]),
                i32::from(pixel[blue]),
            );
        }
    }
    for row in 0..height / 2 {
        let top = &source.pixels[(row * 2) * source.stride..];
        let bottom = &source.pixels[(row * 2 + 1) * source.stride..];
        let dst_row = &mut dst_uv[row * width..(row + 1) * width];
        for column in 0..width / 2 {
            let left = column * 8;
            let right = left + 4;
            let average = |channel: usize| {
                (i32::from(top[left + channel])
                    + i32::from(top[right + channel])
                    + i32::from(bottom[left + channel])
                    + i32::from(bottom[right + channel]))
                    >> 2
            };
            let (u, v) = bt709_limited_chroma(average(red), average(green), average(blue));
            dst_row[column * 2] = u;
            dst_row[column * 2 + 1] = v;
        }
    }
    true
}

#[cfg(target_os = "linux")]
fn bgr_to_nv12_simd(source: RgbSource<'_>, dst: &mut [u8]) -> bool {
    use dcv_color_primitives as dcp;
    let source_format = dcp::ImageFormat {
        pixel_format: dcp::PixelFormat::Bgra,
        color_space: dcp::ColorSpace::Rgb,
        num_planes: 1,
    };
    let destination_format = dcp::ImageFormat {
        pixel_format: dcp::PixelFormat::Nv12,
        color_space: dcp::ColorSpace::Bt709,
        num_planes: 2,
    };
    let width = source.size.width as usize;
    let luma = width * source.size.height as usize;
    let Some(total) = source.size.nv12_bytes() else {
        return false;
    };
    let (dst_y, dst_uv) = dst[..total].split_at_mut(luma);
    dcp::convert_image(
        source.size.width,
        source.size.height,
        &source_format,
        Some(&[source.stride]),
        &[source.pixels],
        &destination_format,
        Some(&[width, width]),
        &mut [dst_y, dst_uv],
    )
    .is_ok()
}

pub fn rgb_to_nv12(source: RgbSource<'_>, dst: &mut [u8]) -> bool {
    if !source.is_valid_for(dst) {
        return false;
    }
    #[cfg(target_os = "linux")]
    if source.layout.blue == 0 && bgr_to_nv12_simd(source, dst) {
        return true;
    }
    rgb_to_nv12_scalar(source, dst)
}

#[derive(Debug, Clone, Copy)]
struct SampleSpan {
    start: u32,
    len: u32,
}

fn build_spans(src_len: u32, dst_len: u32, spans: &mut Vec<SampleSpan>) {
    assert!(dst_len > 0);
    assert!(src_len >= dst_len);
    spans.clear();
    for index in 0..dst_len {
        let start = (u64::from(index) * u64::from(src_len) / u64::from(dst_len)) as u32;
        let end = ((u64::from(index) + 1) * u64::from(src_len) / u64::from(dst_len)) as u32;
        let end = end.min(src_len).max(start + 1);
        spans.push(SampleSpan {
            start,
            len: end - start,
        });
    }
    assert_eq!(spans.len(), dst_len as usize);
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ScaleGeometry {
    pub source: FrameSize,
    pub destination: FrameSize,
}

impl ScaleGeometry {
    pub fn new(source: FrameSize, destination: FrameSize) -> Option<Self> {
        if !source.is_even() || !destination.is_even() {
            return None;
        }
        if destination.width < 2 || destination.height < 2 {
            return None;
        }
        if !destination.fits_within(source) {
            return None;
        }
        source.nv12_bytes()?;
        destination.nv12_bytes()?;
        Some(Self {
            source,
            destination,
        })
    }
}

#[derive(Debug, Clone, Copy)]
pub struct StridedPlane<'a> {
    pub bytes: &'a [u8],
    pub stride: usize,
}

#[derive(Default)]
pub struct BoxDownscaler {
    geometry: Option<ScaleGeometry>,
    luma_columns: Vec<SampleSpan>,
    luma_rows: Vec<SampleSpan>,
    chroma_columns: Vec<SampleSpan>,
    chroma_rows: Vec<SampleSpan>,
    accumulator: Vec<u32>,
}

impl BoxDownscaler {
    pub fn rgb(
        &mut self,
        geometry: ScaleGeometry,
        source: StridedPlane<'_>,
        dst: &mut [u8],
    ) -> bool {
        let ScaleGeometry {
            source: from,
            destination,
        } = geometry;
        let row_bytes = from.width as usize * 4;
        if !plane_readable(source, row_bytes, from.height as usize) {
            return false;
        }
        if destination.rgba_bytes() != Some(dst.len()) {
            return false;
        }
        self.configure(geometry);
        box_downscale_plane(PlaneDownscale {
            source: source.bytes,
            source_stride: source.stride,
            source_row_bytes: row_bytes,
            destination: dst,
            destination_row_bytes: destination.width as usize * 4,
            columns: &self.luma_columns,
            rows: &self.luma_rows,
            channels: 4,
            accumulator: &mut self.accumulator,
        });
        true
    }

    pub fn nv12(
        &mut self,
        geometry: ScaleGeometry,
        luma: StridedPlane<'_>,
        chroma: StridedPlane<'_>,
        dst: &mut [u8],
    ) -> bool {
        let ScaleGeometry {
            source: from,
            destination,
        } = geometry;
        let row_bytes = from.width as usize;
        if !plane_readable(luma, row_bytes, from.height as usize)
            || !plane_readable(chroma, row_bytes, from.height as usize / 2)
        {
            return false;
        }
        if destination.nv12_bytes() != Some(dst.len()) {
            return false;
        }
        self.configure(geometry);
        let (dst_luma, dst_chroma) = dst.split_at_mut(destination.pixels() as usize);
        box_downscale_plane(PlaneDownscale {
            source: luma.bytes,
            source_stride: luma.stride,
            source_row_bytes: row_bytes,
            destination: dst_luma,
            destination_row_bytes: destination.width as usize,
            columns: &self.luma_columns,
            rows: &self.luma_rows,
            channels: 1,
            accumulator: &mut self.accumulator,
        });
        box_downscale_plane(PlaneDownscale {
            source: chroma.bytes,
            source_stride: chroma.stride,
            source_row_bytes: row_bytes,
            destination: dst_chroma,
            destination_row_bytes: destination.width as usize,
            columns: &self.chroma_columns,
            rows: &self.chroma_rows,
            channels: 2,
            accumulator: &mut self.accumulator,
        });
        true
    }

    fn configure(&mut self, geometry: ScaleGeometry) {
        if self.geometry == Some(geometry) {
            return;
        }
        let ScaleGeometry {
            source,
            destination,
        } = geometry;
        build_spans(source.width, destination.width, &mut self.luma_columns);
        build_spans(source.height, destination.height, &mut self.luma_rows);
        build_spans(
            source.width / 2,
            destination.width / 2,
            &mut self.chroma_columns,
        );
        build_spans(
            source.height / 2,
            destination.height / 2,
            &mut self.chroma_rows,
        );
        self.accumulator.clear();
        self.accumulator.resize(destination.width as usize * 4, 0);
        self.geometry = Some(geometry);
    }
}

fn plane_readable(plane: StridedPlane<'_>, row_bytes: usize, rows: usize) -> bool {
    plane_required_bytes(row_bytes, plane.stride, rows)
        .is_some_and(|required| plane.bytes.len() >= required)
}

struct PlaneDownscale<'a> {
    source: &'a [u8],
    source_stride: usize,
    source_row_bytes: usize,
    destination: &'a mut [u8],
    destination_row_bytes: usize,
    columns: &'a [SampleSpan],
    rows: &'a [SampleSpan],
    channels: usize,
    accumulator: &'a mut [u32],
}

fn box_downscale_plane(plane: PlaneDownscale<'_>) {
    let PlaneDownscale {
        source,
        source_stride,
        source_row_bytes,
        destination,
        destination_row_bytes,
        columns,
        rows,
        channels,
        accumulator,
    } = plane;
    let values = columns.len() * channels;
    assert!(values <= destination_row_bytes);
    assert!(values <= accumulator.len());
    let totals = &mut accumulator[..values];
    for (dst_row, row_span) in rows.iter().enumerate() {
        totals.fill(0);
        for src_row in row_span.start..row_span.start + row_span.len {
            let offset = src_row as usize * source_stride;
            let line = &source[offset..offset + source_row_bytes];
            for (sample, column) in columns.iter().enumerate() {
                let base = column.start as usize * channels;
                let span = &line[base..base + column.len as usize * channels];
                let total = &mut totals[sample * channels..(sample + 1) * channels];
                for pixel in span.chunks_exact(channels) {
                    for (sum, value) in total.iter_mut().zip(pixel) {
                        *sum += u32::from(*value);
                    }
                }
            }
        }
        let offset = dst_row * destination_row_bytes;
        let line = &mut destination[offset..offset + destination_row_bytes];
        for (sample, column) in columns.iter().enumerate() {
            let count = column.len * row_span.len;
            for channel in 0..channels {
                let total = totals[sample * channels + channel];
                line[sample * channels + channel] = ((total + count / 2) / count) as u8;
            }
        }
    }
}
