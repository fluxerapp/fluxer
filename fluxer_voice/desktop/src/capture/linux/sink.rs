// SPDX-License-Identifier: AGPL-3.0-or-later

use std::os::fd::{AsFd, BorrowedFd, OwnedFd};
use std::sync::Arc;

use super::crop::region_fits;
use super::formats::DMABUF_PLANES_MAX;
use super::frame::{
    LinuxFrameMetadata, LinuxVideoPreparation, MailboxFrame, NewestFrameMailbox, SinkOutcome,
};
use super::geometry::FrameSize;
use super::pipewire::BufferRelease;
use super::pool::PooledBuffer;
use crate::preview::surface::SurfaceIdentity;
use crate::video::format::VideoRect;

pub use super::layout::DmabufPlane;

pub struct DmabufFds {
    fds: Vec<OwnedFd>,
}

impl DmabufFds {
    pub(super) fn new(fds: Vec<OwnedFd>) -> Self {
        assert!(!fds.is_empty());
        assert!(fds.len() <= DMABUF_PLANES_MAX);
        Self { fds }
    }

    pub fn len(&self) -> usize {
        self.fds.len()
    }

    pub fn is_empty(&self) -> bool {
        self.fds.is_empty()
    }
}

pub struct DmabufFrame {
    pub drm_format: u32,
    pub modifier: u64,
    extent: FrameSize,
    region: VideoRect,
    planes: [DmabufPlane; DMABUF_PLANES_MAX],
    plane_count: usize,
    fds: Arc<DmabufFds>,
    _release: BufferRelease,
}

unsafe impl Sync for DmabufFrame {}

impl DmabufFrame {
    pub(super) fn new(
        drm_format: u32,
        modifier: u64,
        extent: FrameSize,
        region: VideoRect,
        planes: &[DmabufPlane],
        fds: Arc<DmabufFds>,
        release: BufferRelease,
    ) -> Self {
        assert!(region_fits(region, extent));
        assert!(!planes.is_empty());
        assert!(planes.len() <= DMABUF_PLANES_MAX);
        assert!(planes.iter().all(|plane| plane.fd_index < fds.len()));
        let mut stored = [DmabufPlane {
            fd_index: 0,
            offset: 0,
            stride: 0,
        }; DMABUF_PLANES_MAX];
        stored[..planes.len()].copy_from_slice(planes);
        Self {
            drm_format,
            modifier,
            extent,
            region,
            planes: stored,
            plane_count: planes.len(),
            fds,
            _release: release,
        }
    }

    pub fn extent(&self) -> FrameSize {
        self.extent
    }

    pub fn region(&self) -> VideoRect {
        self.region
    }

    pub fn planes(&self) -> &[DmabufPlane] {
        &self.planes[..self.plane_count]
    }

    pub fn identity(&self) -> SurfaceIdentity {
        SurfaceIdentity::pooled(&self.fds)
    }

    pub fn unique_fds(&self) -> Vec<BorrowedFd<'_>> {
        self.fds.fds.iter().map(AsFd::as_fd).collect()
    }

    pub fn plane_fd(&self, plane: usize) -> BorrowedFd<'_> {
        let plane = self.planes()[plane];
        self.fds.fds[plane.fd_index].as_fd()
    }
}

pub enum LinuxFramePayload {
    Nv12(PooledBuffer),
    Dmabuf(Arc<DmabufFrame>),
}

pub struct LinuxScreenFrame {
    pub metadata: LinuxFrameMetadata,
    pub payload: LinuxFramePayload,
}

impl MailboxFrame for LinuxScreenFrame {
    fn metadata(&self) -> &LinuxFrameMetadata {
        &self.metadata
    }
}

pub trait LinuxFrameSink: Send + Sync {
    fn prepare(&self, preparation: &LinuxVideoPreparation) -> Result<(), String>;
    fn offer(&self, frame: LinuxScreenFrame) -> SinkOutcome;
}

impl LinuxFrameSink for NewestFrameMailbox<LinuxScreenFrame> {
    fn prepare(&self, preparation: &LinuxVideoPreparation) -> Result<(), String> {
        NewestFrameMailbox::prepare(self, preparation)
    }

    fn offer(&self, frame: LinuxScreenFrame) -> SinkOutcome {
        NewestFrameMailbox::offer(self, frame)
    }
}
