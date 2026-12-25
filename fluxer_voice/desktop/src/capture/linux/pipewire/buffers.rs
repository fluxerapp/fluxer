// SPDX-License-Identifier: AGPL-3.0-or-later

use std::os::fd::{AsFd, AsRawFd, BorrowedFd, FromRawFd, OwnedFd, RawFd};
use std::ptr::NonNull;
use std::sync::Arc;

use pipewire as pw;
use pw::spa;
use spa::buffer::meta::{MetaHeader, MetaHeaderFlags};
use spa::buffer::{ChunkFlags, Data, DataType};

use super::super::crop::MetaRegion;
use super::super::formats::{CaptureFormat, DMABUF_PLANES_MAX, DataKind};
use super::super::geometry::FrameSize;
use super::super::layout::{DmabufChunk, DmabufFrameLayout, plan_dmabuf_frame};
use super::super::sink::DmabufFds;
use super::pod::PIPEWIRE_VIDEO_BUFFER_COUNT;

pub(super) const SPA_BUFFER_DATAS_MAX: usize = 8;

#[derive(Clone, Copy)]
pub(super) struct ReturnedBuffer {
    raw: NonNull<pw::sys::pw_buffer>,
    generation: u64,
}

unsafe impl Send for ReturnedBuffer {}

impl ReturnedBuffer {
    pub(super) fn raw(self) -> *mut pw::sys::pw_buffer {
        self.raw.as_ptr()
    }
}

pub struct BufferRelease {
    sender: pw::channel::Sender<ReturnedBuffer>,
    returned: Option<ReturnedBuffer>,
}

impl Drop for BufferRelease {
    fn drop(&mut self) {
        if let Some(returned) = self.returned.take() {
            let _ = self.sender.send(returned);
        }
    }
}

struct RegistryEntry {
    raw: NonNull<pw::sys::pw_buffer>,
    generation: u64,
    source_fds: Vec<RawFd>,
    object_sizes: [u64; DMABUF_PLANES_MAX],
    fds: Arc<DmabufFds>,
    outstanding: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum RegistryError {
    NullBuffer,
    Duplicate,
    Capacity,
    Unknown,
    Planes,
    Fd,
    Outstanding,
}

impl std::fmt::Display for RegistryError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let message = match self {
            Self::NullBuffer => "PipeWire passed a null buffer",
            Self::Duplicate => "PipeWire added the same buffer twice",
            Self::Capacity => "PipeWire added more buffers than were negotiated",
            Self::Unknown => "PipeWire used a buffer it never added",
            Self::Planes => "PipeWire buffer planes are not DMA-BUF planes",
            Self::Fd => "a DMA-BUF plane fd could not be duplicated",
            Self::Outstanding => "a DMA-BUF buffer was dequeued while still lent out",
        };
        formatter.write_str(message)
    }
}

pub(super) struct DmabufRegistry {
    entries: Vec<RegistryEntry>,
    next_generation: u64,
    returns: pw::channel::Sender<ReturnedBuffer>,
}

unsafe fn buffer_datas<'a>(raw: NonNull<pw::sys::pw_buffer>) -> Option<&'a mut [Data]> {
    let buffer = unsafe { raw.as_ref().buffer };
    if buffer.is_null() {
        return None;
    }
    let count = usize::try_from(unsafe { (*buffer).n_datas }).ok()?;
    if count == 0 || count > SPA_BUFFER_DATAS_MAX {
        return None;
    }
    let datas = unsafe { (*buffer).datas };
    if datas.is_null() {
        return None;
    }
    Some(unsafe { std::slice::from_raw_parts_mut(datas.cast::<Data>(), count) })
}

fn duplicate_fd(fd: RawFd) -> Option<OwnedFd> {
    if fd < 0 {
        return None;
    }
    let duplicated = unsafe { libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, 3) };
    if duplicated < 0 {
        return None;
    }
    Some(unsafe { OwnedFd::from_raw_fd(duplicated) })
}

fn object_size(fd: BorrowedFd<'_>) -> u64 {
    let size = unsafe { libc::lseek(fd.as_raw_fd(), 0, libc::SEEK_END) };
    u64::try_from(size).unwrap_or(0)
}

impl DmabufRegistry {
    pub(super) fn new(returns: pw::channel::Sender<ReturnedBuffer>) -> Self {
        Self {
            entries: Vec::with_capacity(PIPEWIRE_VIDEO_BUFFER_COUNT),
            next_generation: 1,
            returns,
        }
    }

    pub(super) unsafe fn add(&mut self, raw: *mut pw::sys::pw_buffer) -> Result<(), RegistryError> {
        let raw = NonNull::new(raw).ok_or(RegistryError::NullBuffer)?;
        if self.entries.iter().any(|entry| entry.raw == raw) {
            return Err(RegistryError::Duplicate);
        }
        if self.entries.len() >= PIPEWIRE_VIDEO_BUFFER_COUNT {
            return Err(RegistryError::Capacity);
        }
        let datas = unsafe { buffer_datas(raw) }.ok_or(RegistryError::Planes)?;
        if datas.len() > DMABUF_PLANES_MAX {
            return Err(RegistryError::Planes);
        }
        let mut source_fds = Vec::with_capacity(datas.len());
        let mut fds = Vec::with_capacity(datas.len());
        let mut object_sizes = [0; DMABUF_PLANES_MAX];
        for (data, size) in datas.iter().zip(object_sizes.iter_mut()) {
            if data.type_() != DataType::DmaBuf {
                return Err(RegistryError::Planes);
            }
            let fd = data.fd();
            source_fds.push(fd);
            let duplicated = duplicate_fd(fd).ok_or(RegistryError::Fd)?;
            *size = object_size(duplicated.as_fd());
            fds.push(duplicated);
        }
        let generation = self.next_generation;
        self.next_generation += 1;
        self.entries.push(RegistryEntry {
            raw,
            generation,
            source_fds,
            object_sizes,
            fds: Arc::new(DmabufFds::new(fds)),
            outstanding: false,
        });
        Ok(())
    }

    pub(super) fn remove(&mut self, raw: *mut pw::sys::pw_buffer) -> Result<(), RegistryError> {
        let raw = NonNull::new(raw).ok_or(RegistryError::NullBuffer)?;
        let index = self
            .entries
            .iter()
            .position(|entry| entry.raw == raw)
            .ok_or(RegistryError::Unknown)?;
        self.entries.swap_remove(index);
        Ok(())
    }

    pub(super) fn clear(&mut self) {
        self.entries.clear();
    }

    pub(super) fn object_sizes(
        &self,
        raw: NonNull<pw::sys::pw_buffer>,
    ) -> Result<[u64; DMABUF_PLANES_MAX], RegistryError> {
        self.entries
            .iter()
            .find(|entry| entry.raw == raw)
            .map(|entry| entry.object_sizes)
            .ok_or(RegistryError::Unknown)
    }

    pub(super) fn lend(
        &mut self,
        raw: NonNull<pw::sys::pw_buffer>,
        datas: &[Data],
    ) -> Result<(Arc<DmabufFds>, BufferRelease), RegistryError> {
        let entry = self
            .entries
            .iter_mut()
            .find(|entry| entry.raw == raw)
            .ok_or(RegistryError::Unknown)?;
        if entry.outstanding {
            return Err(RegistryError::Outstanding);
        }
        if datas.len() != entry.source_fds.len()
            || datas
                .iter()
                .zip(&entry.source_fds)
                .any(|(data, fd)| data.fd() != *fd)
        {
            return Err(RegistryError::Planes);
        }
        entry.outstanding = true;
        Ok((
            Arc::clone(&entry.fds),
            BufferRelease {
                sender: self.returns.clone(),
                returned: Some(ReturnedBuffer {
                    raw,
                    generation: entry.generation,
                }),
            },
        ))
    }

    pub(super) fn take_back(&mut self, returned: ReturnedBuffer) -> bool {
        let Some(entry) = self
            .entries
            .iter_mut()
            .find(|entry| entry.raw == returned.raw && entry.generation == returned.generation)
        else {
            return false;
        };
        if !entry.outstanding {
            return false;
        }
        entry.outstanding = false;
        true
    }
}

pub(super) fn data_kinds(datas: &[Data], kinds: &mut [DataKind; SPA_BUFFER_DATAS_MAX]) -> usize {
    let count = datas.len().min(SPA_BUFFER_DATAS_MAX);
    for (kind, data) in kinds.iter_mut().zip(datas) {
        *kind = match data.type_() {
            DataType::MemPtr => DataKind::MemPtr,
            DataType::MemFd => DataKind::MemFd,
            DataType::DmaBuf => DataKind::DmaBuf,
            _ => DataKind::Other,
        };
    }
    count
}

pub(super) struct DequeuedBuffer<'stream> {
    raw: NonNull<pw::sys::pw_buffer>,
    stream: &'stream pw::stream::Stream,
    requeue: bool,
}

impl<'stream> DequeuedBuffer<'stream> {
    pub(super) fn dequeue(stream: &'stream pw::stream::Stream) -> Option<Self> {
        let raw = NonNull::new(unsafe { stream.dequeue_raw_buffer() })?;
        Some(Self {
            raw,
            stream,
            requeue: true,
        })
    }

    pub(super) fn raw(&self) -> NonNull<pw::sys::pw_buffer> {
        self.raw
    }

    pub(super) fn datas(&mut self) -> Option<&mut [Data]> {
        unsafe { buffer_datas(self.raw) }
    }

    pub(super) fn header(&self) -> Option<&MetaHeader> {
        let buffer = unsafe { self.raw.as_ref().buffer };
        if buffer.is_null() || unsafe { (*buffer).n_metas } == 0 {
            return None;
        }
        let meta = unsafe {
            spa::sys::spa_buffer_find_meta_data(
                buffer,
                spa::sys::SPA_META_Header,
                std::mem::size_of::<spa::sys::spa_meta_header>(),
            )
        };
        if meta.is_null() {
            return None;
        }
        Some(unsafe { &*meta.cast::<MetaHeader>() })
    }

    pub(super) fn video_crop(&self) -> Option<MetaRegion> {
        let buffer = unsafe { self.raw.as_ref().buffer };
        if buffer.is_null() || unsafe { (*buffer).n_metas } == 0 {
            return None;
        }
        let meta = unsafe {
            spa::sys::spa_buffer_find_meta_data(
                buffer,
                spa::sys::SPA_META_VideoCrop,
                std::mem::size_of::<spa::sys::spa_meta_region>(),
            )
        };
        if meta.is_null() {
            return None;
        }
        let region = unsafe { meta.cast::<spa::sys::spa_meta_region>().read_unaligned() }.region;
        Some(MetaRegion {
            x: region.position.x,
            y: region.position.y,
            width: region.size.width,
            height: region.size.height,
        })
    }

    pub(super) fn lend(mut self) {
        self.requeue = false;
    }
}

impl Drop for DequeuedBuffer<'_> {
    fn drop(&mut self) {
        if self.requeue {
            unsafe { self.stream.queue_raw_buffer(self.raw.as_ptr()) };
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum FrameTimestamp {
    Valid(i64),
    Missing,
    Invalid,
}

pub(super) fn frame_timestamp(header: Option<&MetaHeader>) -> FrameTimestamp {
    let Some(header) = header else {
        return FrameTimestamp::Missing;
    };
    if header
        .flags()
        .intersects(MetaHeaderFlags::CORRUPTED | MetaHeaderFlags::GAP)
    {
        return FrameTimestamp::Invalid;
    }
    let timestamp_us = header.pts() / 1_000;
    if timestamp_us <= 0 {
        return FrameTimestamp::Missing;
    }
    FrameTimestamp::Valid(timestamp_us)
}

pub(super) fn monotonic_now_us() -> i64 {
    let mut now = libc::timespec {
        tv_sec: 0,
        tv_nsec: 0,
    };
    let rc = unsafe { libc::clock_gettime(libc::CLOCK_MONOTONIC, &mut now) };
    assert_eq!(rc, 0, "CLOCK_MONOTONIC is always readable");
    now.tv_sec * 1_000_000 + now.tv_nsec / 1_000
}

fn plane_chunk(data: &Data, object_size: u64) -> Option<DmabufChunk> {
    if data.type_() != DataType::DmaBuf || data.fd() < 0 || data.as_raw().chunk.is_null() {
        return None;
    }
    let chunk = data.chunk();
    if chunk.flags().contains(ChunkFlags::CORRUPTED) {
        return None;
    }
    Some(DmabufChunk {
        offset: chunk.offset(),
        stride: chunk.stride(),
        maxsize: data.as_raw().maxsize,
        object_size,
    })
}

pub(super) fn dmabuf_layout(
    datas: &[Data],
    object_sizes: &[u64; DMABUF_PLANES_MAX],
    format: CaptureFormat,
    size: FrameSize,
    modifier: u64,
) -> DmabufFrameLayout {
    if datas.len() > DMABUF_PLANES_MAX {
        return DmabufFrameLayout::Misfit;
    }
    let mut planes = [None; DMABUF_PLANES_MAX];
    for ((plane, data), object_size) in planes.iter_mut().zip(datas).zip(object_sizes) {
        *plane = plane_chunk(data, *object_size);
    }
    plan_dmabuf_frame(&planes[..datas.len()], format, size, modifier)
}
