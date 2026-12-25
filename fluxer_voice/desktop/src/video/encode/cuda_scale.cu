// SPDX-License-Identifier: AGPL-3.0-or-later

typedef unsigned int u32;
typedef unsigned long long u64;

struct Taps {
  float x;
  float y;
  float z;
  float w;
};

static __attribute__((device)) inline u32 global_x() {
  return __nvvm_read_ptx_sreg_ctaid_x() * __nvvm_read_ptx_sreg_ntid_x() + __nvvm_read_ptx_sreg_tid_x();
}

static __attribute__((device)) inline u32 global_y() {
  return __nvvm_read_ptx_sreg_ctaid_y() * __nvvm_read_ptx_sreg_ntid_y() + __nvvm_read_ptx_sreg_tid_y();
}

static __attribute__((device)) inline Taps fetch(u64 texture, float x, float y) {
  Taps t;
  asm volatile("tex.2d.v4.f32.f32 {%0, %1, %2, %3}, [%4, {%5, %6}];"
               : "=f"(t.x), "=f"(t.y), "=f"(t.z), "=f"(t.w)
               : "l"(texture), "f"(x), "f"(y));
  return t;
}

static __attribute__((device)) inline u32 quantize(float value) {
  float scaled = value * 255.0f + 0.5f;
  scaled = __builtin_fminf(__builtin_fmaxf(scaled, 0.0f), 255.0f);
  return (u32)scaled;
}

static __attribute__((device)) inline float clamp_tap(float value, u32 low, u32 high) {
  return __builtin_fminf(__builtin_fmaxf(value, (float)low + 0.5f), (float)high - 0.5f);
}

struct Crop {
  u32 left;
  u32 top;
  u32 right;
  u32 bottom;
};

static __attribute__((device)) inline u32 sample(u64 texture, u32 x, u32 y, u32 left, u32 top,
                                                  Crop crop, float hscale, float vscale, float dx,
                                                  float dy) {
  float xi = (float)crop.left + ((float)(x - left) + 0.5f) * hscale;
  float yi = (float)crop.top + ((float)(y - top) + 0.5f) * vscale;
  float x0 = clamp_tap(xi - dx, crop.left, crop.right);
  float x1 = clamp_tap(xi + dx, crop.left, crop.right);
  float y0 = clamp_tap(yi - dy, crop.top, crop.bottom);
  float y1 = clamp_tap(yi + dy, crop.top, crop.bottom);
  Taps a = fetch(texture, x0, y0);
  Taps b = fetch(texture, x1, y0);
  Taps c = fetch(texture, x0, y1);
  Taps d = fetch(texture, x1, y1);
  u32 r = quantize((a.x + b.x + c.x + d.x) * 0.25f);
  u32 g = quantize((a.y + b.y + c.y + d.y) * 0.25f);
  u32 bl = quantize((a.z + b.z + c.z + d.z) * 0.25f);
  u32 al = quantize((a.w + b.w + c.w + d.w) * 0.25f);
  return r | (g << 8) | (bl << 16) | (al << 24);
}

#define SCALE_KERNEL(name, type)                                                          \
  extern "C" __attribute__((global)) void name(u64 texture, type *destination, u32 pitch,      \
                                               u32 width, u32 height, u32 left, u32 top,       \
                                               u32 right, u32 bottom, u32 crop_left,           \
                                               u32 crop_top, u32 crop_right, u32 crop_bottom,  \
                                               float hscale, float vscale, float dx, float dy, \
                                               u32 black) {                                    \
    u32 x = global_x();                                                                        \
    u32 y = global_y();                                                                        \
    if (x >= width || y >= height) {                                                           \
      return;                                                                                  \
    }                                                                                          \
    u32 value = black;                                                                         \
    if (x >= left && x < right && y >= top && y < bottom) {                                    \
      Crop crop = {crop_left, crop_top, crop_right, crop_bottom};                              \
      value = sample(texture, x, y, left, top, crop, hscale, vscale, dx, dy);                  \
    }                                                                                          \
    type *row = (type *)((char *)destination + (u64)y * pitch);                                \
    row[x] = (type)value;                                                                      \
  }

SCALE_KERNEL(fluxer_scale_c1, unsigned char)
SCALE_KERNEL(fluxer_scale_c2, unsigned short)
SCALE_KERNEL(fluxer_scale_c4, unsigned int)
