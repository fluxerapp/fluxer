// SPDX-License-Identifier: AGPL-3.0-or-later

use core::ffi::c_void;
use core::ptr::NonNull;

use objc2_core_foundation::{
    CFDictionary, CFRetained, kCFTypeDictionaryKeyCallBacks, kCFTypeDictionaryValueCallBacks,
};
use objc2_core_video::{
    CVPixelBuffer, CVPixelBufferCreate, CVPixelBufferGetHeight, CVPixelBufferGetIOSurface,
    CVPixelBufferGetPixelFormatType, CVPixelBufferGetPlaneCount, CVPixelBufferGetWidth,
    kCVPixelBufferIOSurfacePropertiesKey, kCVReturnSuccess,
};
use objc2_io_surface::IOSurfaceRef;

use crate::video::format::core_video::CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE;
use crate::video::format::{MAX_FRAME_HEIGHT, MAX_FRAME_WIDTH};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IoSurfaceError {
    DimensionsOutOfRange { width: u32, height: u32 },
    PropertyAllocationFailed,
    AttributeAllocationFailed,
    PixelBufferCreateFailed { status: i32 },
    PixelBufferMissing,
    SurfaceMissing,
}

impl core::fmt::Display for IoSurfaceError {
    fn fmt(&self, formatter: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            Self::DimensionsOutOfRange { width, height } => {
                write!(
                    formatter,
                    "IOSurface dimensions out of range: {width}x{height}"
                )
            }
            Self::PropertyAllocationFailed => {
                write!(formatter, "IOSurface property allocation failed")
            }
            Self::AttributeAllocationFailed => {
                write!(formatter, "CVPixelBuffer attribute allocation failed")
            }
            Self::PixelBufferCreateFailed { status } => {
                write!(
                    formatter,
                    "IOSurface-backed CVPixelBuffer creation failed: status={status}"
                )
            }
            Self::PixelBufferMissing => {
                write!(
                    formatter,
                    "IOSurface-backed CVPixelBuffer creation returned no buffer"
                )
            }
            Self::SurfaceMissing => {
                write!(
                    formatter,
                    "IOSurface-backed CVPixelBuffer returned no IOSurface"
                )
            }
        }
    }
}

impl std::error::Error for IoSurfaceError {}

pub struct OwnedIoSurface {
    pixel_buffer: CFRetained<CVPixelBuffer>,
}

unsafe impl Send for OwnedIoSurface {}
unsafe impl Sync for OwnedIoSurface {}

impl OwnedIoSurface {
    pub fn create_nv12(width: u32, height: u32) -> Result<Self, IoSurfaceError> {
        if width == 0 {
            return Err(IoSurfaceError::DimensionsOutOfRange { width, height });
        }
        if height == 0 {
            return Err(IoSurfaceError::DimensionsOutOfRange { width, height });
        }
        if width > MAX_FRAME_WIDTH {
            return Err(IoSurfaceError::DimensionsOutOfRange { width, height });
        }
        if height > MAX_FRAME_HEIGHT {
            return Err(IoSurfaceError::DimensionsOutOfRange { width, height });
        }
        if !width.is_multiple_of(2) {
            return Err(IoSurfaceError::DimensionsOutOfRange { width, height });
        }
        if !height.is_multiple_of(2) {
            return Err(IoSurfaceError::DimensionsOutOfRange { width, height });
        }
        let mut empty_keys: [*const c_void; 0] = [];
        let mut empty_values: [*const c_void; 0] = [];
        let iosurface_properties: CFRetained<CFDictionary> = unsafe {
            CFDictionary::new(
                None,
                empty_keys.as_mut_ptr(),
                empty_values.as_mut_ptr(),
                0,
                &kCFTypeDictionaryKeyCallBacks,
                &kCFTypeDictionaryValueCallBacks,
            )
        }
        .ok_or(IoSurfaceError::PropertyAllocationFailed)?;
        let iosurface_key: *const c_void =
            unsafe { kCVPixelBufferIOSurfacePropertiesKey } as *const _ as *const c_void;
        let iosurface_value: *const c_void = &*iosurface_properties as *const _ as *const c_void;
        let mut attribute_keys = [iosurface_key];
        let mut attribute_values = [iosurface_value];
        let attributes: CFRetained<CFDictionary> = unsafe {
            CFDictionary::new(
                None,
                attribute_keys.as_mut_ptr(),
                attribute_values.as_mut_ptr(),
                1,
                &kCFTypeDictionaryKeyCallBacks,
                &kCFTypeDictionaryValueCallBacks,
            )
        }
        .ok_or(IoSurfaceError::AttributeAllocationFailed)?;
        let mut pixel_buffer = core::ptr::null_mut();
        let output = NonNull::new(&mut pixel_buffer).expect("pixel buffer output pointer non-null");
        let status = unsafe {
            CVPixelBufferCreate(
                None,
                width as usize,
                height as usize,
                CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE,
                Some(&attributes),
                output,
            )
        };
        if status != kCVReturnSuccess {
            if let Some(pixel_buffer) = NonNull::new(pixel_buffer) {
                drop(unsafe { CFRetained::from_raw(pixel_buffer) });
            }
            return Err(IoSurfaceError::PixelBufferCreateFailed { status });
        }
        let pixel_buffer = NonNull::new(pixel_buffer).ok_or(IoSurfaceError::PixelBufferMissing)?;
        let pixel_buffer = unsafe { CFRetained::from_raw(pixel_buffer) };
        assert_eq!(CVPixelBufferGetWidth(&pixel_buffer), width as usize);
        assert_eq!(CVPixelBufferGetHeight(&pixel_buffer), height as usize);
        assert_eq!(
            CVPixelBufferGetPixelFormatType(&pixel_buffer),
            CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE
        );
        assert_eq!(CVPixelBufferGetPlaneCount(&pixel_buffer), 2);
        let owner = Self { pixel_buffer };
        if owner.surface_ptr().is_none() {
            return Err(IoSurfaceError::SurfaceMissing);
        }
        assert!(
            owner.surface_ptr().is_some(),
            "CVPixelBuffer owns IOSurface"
        );
        Ok(owner)
    }

    fn surface_ptr(&self) -> Option<NonNull<c_void>> {
        let surface = CVPixelBufferGetIOSurface(Some(&self.pixel_buffer))?;
        let raw: *const IOSurfaceRef = &*surface;
        NonNull::new(raw as *mut c_void)
    }

    pub fn surface(&self) -> &IOSurfaceRef {
        let surface = self
            .surface_ptr()
            .expect("owned CVPixelBuffer must retain its IOSurface");
        unsafe { surface.cast::<IOSurfaceRef>().as_ref() }
    }

    pub fn pixel_buffer(&self) -> &CVPixelBuffer {
        &self.pixel_buffer
    }
}

pub(crate) const IOSURFACE_SLOT_CAPACITY: usize = 8;

pub(crate) struct IoSurfaceSlots {
    slots: Vec<OwnedIoSurface>,
}

impl IoSurfaceSlots {
    pub(crate) fn create_nv12(width: u32, height: u32) -> Result<Self, IoSurfaceError> {
        let mut slots = Vec::with_capacity(IOSURFACE_SLOT_CAPACITY);
        for slot_index in 0..IOSURFACE_SLOT_CAPACITY {
            let surface = OwnedIoSurface::create_nv12(width, height)?;
            assert!(
                surface.surface_ptr().is_some(),
                "IOSurface pointer non-null"
            );
            assert!(slot_index < IOSURFACE_SLOT_CAPACITY, "slot index bounded");
            slots.push(surface);
        }
        assert_eq!(slots.len(), IOSURFACE_SLOT_CAPACITY);
        assert_eq!(slots.capacity(), IOSURFACE_SLOT_CAPACITY);
        Ok(Self { slots })
    }

    pub(crate) fn capacity(&self) -> usize {
        let capacity = self.slots.len();
        assert_eq!(capacity, IOSURFACE_SLOT_CAPACITY);
        assert_eq!(self.slots.capacity(), IOSURFACE_SLOT_CAPACITY);
        capacity
    }

    pub(crate) fn surface(&self, slot_index: u32) -> Option<&IOSurfaceRef> {
        let surface = self.slots.get(slot_index as usize)?;
        Some(surface.surface())
    }

    pub(crate) fn pixel_buffer(&self, slot_index: u32) -> Option<&CVPixelBuffer> {
        let surface = self.slots.get(slot_index as usize)?;
        Some(surface.pixel_buffer())
    }
}
