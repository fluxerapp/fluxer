// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::UnsafeCell;
use std::os::fd::{AsRawFd, BorrowedFd};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::ptr;
use std::sync::Arc;
use std::sync::atomic::{AtomicU32, Ordering};

use ffmpeg_sys_next as ff;

use super::ffmpeg::Frame;
use super::gpu::group_objects;
use crate::capture::linux::DmabufFrame;
use crate::capture::linux::formats::{
    CaptureFormat, DMABUF_PLANES_MAX, DRM_FORMAT_MOD_INVALID, FrameColor,
};

pub const DRM_OWNER_SLOTS: usize = 8;
const ALL_FREE: u32 = (1_u32 << DRM_OWNER_SLOTS) - 1;
const _: () = assert!(DRM_OWNER_SLOTS <= 32);
const _: () = assert!(DMABUF_PLANES_MAX == ff::AV_DRM_MAX_PLANES as usize);

pub struct DmabufInput<'a> {
    pub frame: &'a Arc<DmabufFrame>,
    pub format: CaptureFormat,
    pub source_color: FrameColor,
}

impl DmabufInput<'_> {
    pub fn extent(&self) -> (u32, u32) {
        let extent = self.frame.extent();
        (extent.width, extent.height)
    }

    pub fn visible(&self) -> (u32, u32) {
        let region = self.frame.region();
        (region.width(), region.height())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct ObjectIdentity {
    device: u64,
    inode: u64,
    size: u64,
}

fn object_identity(fd: BorrowedFd<'_>) -> Result<ObjectIdentity, String> {
    let raw = fd.as_raw_fd();
    let mut stat = std::mem::MaybeUninit::<libc::stat>::zeroed();
    if unsafe { libc::fstat(raw, stat.as_mut_ptr()) } != 0 {
        return Err(format!(
            "fstat on a DMA-BUF plane failed: {}",
            std::io::Error::last_os_error()
        ));
    }
    let stat = unsafe { stat.assume_init() };
    let size = unsafe { libc::lseek(raw, 0, libc::SEEK_END) };
    if size <= 0 {
        return Err("a DMA-BUF plane reports no size".to_owned());
    }
    Ok(ObjectIdentity {
        device: stat.st_dev,
        inode: stat.st_ino,
        size: size as u64,
    })
}

fn empty_descriptor() -> ff::AVDRMFrameDescriptor {
    let plane = ff::AVDRMPlaneDescriptor {
        object_index: 0,
        offset: 0,
        pitch: 0,
    };
    ff::AVDRMFrameDescriptor {
        nb_objects: 0,
        objects: [ff::AVDRMObjectDescriptor {
            fd: -1,
            size: 0,
            format_modifier: DRM_FORMAT_MOD_INVALID,
        }; DMABUF_PLANES_MAX],
        nb_layers: 0,
        layers: [ff::AVDRMLayerDescriptor {
            format: 0,
            nb_planes: 0,
            planes: [plane; DMABUF_PLANES_MAX],
        }; DMABUF_PLANES_MAX],
    }
}

pub fn descriptor(frame: &DmabufFrame) -> Result<ff::AVDRMFrameDescriptor, String> {
    let planes = frame.planes();
    if planes.is_empty() || planes.len() > DMABUF_PLANES_MAX {
        return Err(format!("a DMA-BUF frame has {} planes", planes.len()));
    }
    let mut identities = [ObjectIdentity {
        device: 0,
        inode: 0,
        size: 0,
    }; DMABUF_PLANES_MAX];
    for (plane, identity) in identities.iter_mut().enumerate().take(planes.len()) {
        *identity = object_identity(frame.plane_fd(plane))?;
    }
    let mut objects = identities;
    let (indices, object_count) = group_objects(&identities[..planes.len()], &mut objects);
    let mut descriptor = empty_descriptor();
    descriptor.nb_objects = object_count as i32;
    for (object, identity) in objects.iter().enumerate().take(object_count) {
        let plane = indices[..planes.len()]
            .iter()
            .position(|index| *index == object)
            .expect("every object came from a plane");
        descriptor.objects[object] = ff::AVDRMObjectDescriptor {
            fd: frame.plane_fd(plane).as_raw_fd(),
            size: usize::try_from(identity.size).map_err(|_| "a DMA-BUF object is too large")?,
            format_modifier: frame.modifier,
        };
    }
    descriptor.nb_layers = 1;
    let layer = &mut descriptor.layers[0];
    layer.format = frame.drm_format;
    layer.nb_planes = planes.len() as i32;
    for (index, plane) in planes.iter().enumerate() {
        let end = u64::from(plane.offset) + u64::from(plane.stride);
        if end > objects[indices[index]].size {
            return Err("a DMA-BUF plane lies outside its object".to_owned());
        }
        layer.planes[index] = ff::AVDRMPlaneDescriptor {
            object_index: indices[index] as i32,
            offset: plane.offset as isize,
            pitch: plane.stride as isize,
        };
    }
    Ok(descriptor)
}

struct OwnerSlot {
    slab: *const DrmOwnerSlab,
    index: usize,
    descriptor: UnsafeCell<ff::AVDRMFrameDescriptor>,
    frame: UnsafeCell<Option<Arc<DmabufFrame>>>,
}

pub(crate) struct DrmOwnerSlab {
    slots: [OwnerSlot; DRM_OWNER_SLOTS],
    free: AtomicU32,
}

unsafe impl Send for DrmOwnerSlab {}
unsafe impl Sync for DrmOwnerSlab {}

impl DrmOwnerSlab {
    pub(crate) fn new() -> Box<Self> {
        let mut slab = Box::new(Self {
            slots: std::array::from_fn(|index| OwnerSlot {
                slab: ptr::null(),
                index,
                descriptor: UnsafeCell::new(empty_descriptor()),
                frame: UnsafeCell::new(None),
            }),
            free: AtomicU32::new(ALL_FREE),
        });
        let address: *const Self = &*slab;
        for slot in &mut slab.slots {
            slot.slab = address;
        }
        slab
    }

    pub(crate) fn wrap(
        &self,
        frame: &Arc<DmabufFrame>,
        width: u32,
        height: u32,
        target: &Frame,
    ) -> Result<bool, String> {
        let target = target.as_ptr();
        let descriptor = descriptor(frame)?;
        let free = self.free.load(Ordering::Acquire);
        if free == 0 {
            return Ok(false);
        }
        let index = free.trailing_zeros() as usize;
        let mask = 1_u32 << index;
        let previous = self.free.fetch_and(!mask, Ordering::AcqRel);
        assert_ne!(previous & mask, 0, "a DRM owner slot is claimed once");
        let slot = &self.slots[index];
        unsafe {
            slot.descriptor.get().write(descriptor);
            assert!((*slot.frame.get()).is_none());
            *slot.frame.get() = Some(Arc::clone(frame));
        }
        let data = slot.descriptor.get().cast::<u8>();
        let buffer = unsafe {
            ff::av_buffer_create(
                data,
                std::mem::size_of::<ff::AVDRMFrameDescriptor>(),
                Some(release_owner),
                ptr::from_ref(slot).cast_mut().cast(),
                0,
            )
        };
        if buffer.is_null() {
            self.release(index);
            return Err("av_buffer_create for a DRM frame failed".to_owned());
        }
        unsafe {
            ff::av_frame_unref(target);
            (*target).format = ff::AVPixelFormat::AV_PIX_FMT_DRM_PRIME as i32;
            (*target).width = i32::try_from(width).map_err(|_| "width")?;
            (*target).height = i32::try_from(height).map_err(|_| "height")?;
            (*target).data[0] = data;
            (*target).buf[0] = buffer;
        }
        Ok(true)
    }

    fn release(&self, index: usize) {
        let slot = &self.slots[index];
        let frame = unsafe { (*slot.frame.get()).take() };
        assert!(
            frame.is_some(),
            "a released DRM owner slot still had a frame"
        );
        drop(frame);
        let mask = 1_u32 << index;
        let previous = self.free.fetch_or(mask, Ordering::AcqRel);
        assert_eq!(previous & mask, 0, "a DRM owner slot is released once");
    }
}

impl Drop for DrmOwnerSlab {
    fn drop(&mut self) {
        assert_eq!(
            self.free.load(Ordering::Acquire),
            ALL_FREE,
            "FFmpeg released every DMA-BUF before the importer"
        );
    }
}

unsafe extern "C" fn release_owner(opaque: *mut std::ffi::c_void, _data: *mut u8) {
    let released = catch_unwind(AssertUnwindSafe(|| {
        assert!(!opaque.is_null());
        let slot = unsafe { &*opaque.cast::<OwnerSlot>() };
        assert!(!slot.slab.is_null());
        let slab = unsafe { &*slot.slab };
        slab.release(slot.index);
    }));
    if released.is_err() {
        std::process::abort();
    }
}
