// SPDX-License-Identifier: AGPL-3.0-or-later

use super::formats::{
    ColorMatrix, ColorPrimaries, ColorRange, ColorTransfer, FrameColor, RgbLayout,
};
use super::geometry::FrameSize;
use crate::capture::tone_map::{
    SDR_WHITE_NITS_DEFAULT, bt1886_decode, bt2020_to_bt709, hlg_display_nits, hlg_scene_linear,
    pq_nits, shoulder, srgb_decode, srgb_encode,
};

const DECODE_STEPS: usize = 1024;
const ENCODE_STEPS: usize = 4096;
pub const BGRA_LAYOUT: RgbLayout = RgbLayout {
    red: 2,
    green: 1,
    blue: 0,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Signal {
    Pq,
    Hlg,
    Srgb,
    Bt1886,
}

#[derive(Debug, Clone, Copy)]
struct YuvMatrix {
    red: f32,
    blue: f32,
    limited: bool,
}

pub struct HdrToneMapper {
    source: FrameColor,
    signal: Signal,
    wide_gamut: bool,
    yuv: YuvMatrix,
    decode: Box<[f32]>,
    encode: Box<[u8]>,
}

impl HdrToneMapper {
    pub fn new(source: FrameColor) -> Self {
        let signal = match source.transfer {
            ColorTransfer::Pq => Signal::Pq,
            ColorTransfer::Hlg => Signal::Hlg,
            ColorTransfer::Bt709 => Signal::Bt1886,
            ColorTransfer::Srgb | ColorTransfer::Unspecified => Signal::Srgb,
        };
        let decode = (0..DECODE_STEPS)
            .map(|step| {
                let code = step as f32 / (DECODE_STEPS - 1) as f32;
                match signal {
                    Signal::Pq => pq_nits(code) / SDR_WHITE_NITS_DEFAULT,
                    Signal::Hlg => hlg_scene_linear(code),
                    Signal::Srgb => srgb_decode(code),
                    Signal::Bt1886 => bt1886_decode(code),
                }
            })
            .collect();
        let encode = (0..ENCODE_STEPS)
            .map(|step| {
                let linear = step as f32 / (ENCODE_STEPS - 1) as f32;
                (srgb_encode(linear) * 255.0 + 0.5) as u8
            })
            .collect();
        let wide_gamut = matches!(source.primaries, ColorPrimaries::Bt2020)
            || (matches!(source.primaries, ColorPrimaries::Unspecified) && source.is_hdr());
        let (red, blue) = match source.matrix {
            ColorMatrix::Bt2020Ncl => (0.2627, 0.0593),
            ColorMatrix::Bt709 => (0.2126, 0.0722),
            ColorMatrix::Bt601 => (0.299, 0.114),
            ColorMatrix::Unspecified if wide_gamut => (0.2627, 0.0593),
            ColorMatrix::Unspecified => (0.2126, 0.0722),
        };
        Self {
            source,
            signal,
            wide_gamut,
            yuv: YuvMatrix {
                red,
                blue,
                limited: !matches!(source.range, ColorRange::Full),
            },
            decode,
            encode,
        }
    }

    pub fn source(&self) -> FrameColor {
        self.source
    }

    fn decode(&self, signal: f32) -> f32 {
        let index = (signal.clamp(0.0, 1.0) * (DECODE_STEPS - 1) as f32 + 0.5) as usize;
        self.decode[index]
    }

    fn encode(&self, linear: f32) -> u8 {
        let index = (linear.clamp(0.0, 1.0) * (ENCODE_STEPS - 1) as f32 + 0.5) as usize;
        self.encode[index]
    }

    pub fn map(&self, signal: [f32; 3]) -> [u8; 3] {
        let decoded = signal.map(|channel| self.decode(channel));
        let relative = match self.signal {
            Signal::Hlg => hlg_display_nits(decoded).map(|nits| nits / SDR_WHITE_NITS_DEFAULT),
            Signal::Pq | Signal::Srgb | Signal::Bt1886 => decoded,
        };
        let bt709 = if self.wide_gamut {
            bt2020_to_bt709(relative)
        } else {
            relative
        };
        let mapped = match self.signal {
            Signal::Pq | Signal::Hlg => shoulder(bt709),
            Signal::Srgb | Signal::Bt1886 => bt709.map(|channel| channel.clamp(0.0, 1.0)),
        };
        mapped.map(|channel| self.encode(channel))
    }

    pub fn map_rgb_in_place(&self, pixels: &mut [u8], layout: RgbLayout) {
        for pixel in pixels.as_chunks_mut::<4>().0 {
            let signal = [pixel[layout.red], pixel[layout.green], pixel[layout.blue]]
                .map(|code| f32::from(code) / 255.0);
            let [red, green, blue] = self.map(signal);
            pixel[layout.red] = red;
            pixel[layout.green] = green;
            pixel[layout.blue] = blue;
        }
    }

    fn yuv_to_signal(&self, luma: u8, cb: u8, cr: u8) -> [f32; 3] {
        let YuvMatrix { red, blue, limited } = self.yuv;
        let (y, u, v) = if limited {
            (
                (f32::from(luma) - 16.0) / 219.0,
                (f32::from(cb) - 128.0) / 224.0,
                (f32::from(cr) - 128.0) / 224.0,
            )
        } else {
            (
                f32::from(luma) / 255.0,
                (f32::from(cb) - 128.0) / 255.0,
                (f32::from(cr) - 128.0) / 255.0,
            )
        };
        let r = y + 2.0 * (1.0 - red) * v;
        let b = y + 2.0 * (1.0 - blue) * u;
        let g = (y - red * r - blue * b) / (1.0 - red - blue);
        [r, g, b]
    }

    pub fn nv12_to_bgra(&self, nv12: &[u8], size: FrameSize, dst: &mut [u8]) -> bool {
        let width = size.width as usize;
        let height = size.height as usize;
        let luma_bytes = width * height;
        if size.nv12_bytes() != Some(nv12.len()) || size.rgba_bytes() != Some(dst.len()) {
            return false;
        }
        let (luma, chroma) = nv12.split_at(luma_bytes);
        for (row, line) in dst.chunks_exact_mut(width * 4).enumerate() {
            let chroma_row = &chroma[(row / 2) * width..(row / 2) * width + width];
            let luma_row = &luma[row * width..row * width + width];
            for (column, pixel) in line.as_chunks_mut::<4>().0.iter_mut().enumerate() {
                let pair = (column / 2) * 2;
                let signal =
                    self.yuv_to_signal(luma_row[column], chroma_row[pair], chroma_row[pair + 1]);
                let [red, green, blue] = self.map(signal);
                *pixel = [blue, green, red, 255];
            }
        }
        true
    }
}
