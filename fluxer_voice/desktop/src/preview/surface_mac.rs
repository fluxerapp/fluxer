// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::ffi::CString;

use mach2::bootstrap::{bootstrap_check_in, bootstrap_look_up, bootstrap_port};
use mach2::kern_return::KERN_SUCCESS;
use mach2::mach_port::{mach_port_deallocate, mach_port_mod_refs};
use mach2::message::{
    MACH_MSG_PORT_DESCRIPTOR, MACH_MSG_SUCCESS, MACH_MSG_TIMEOUT_NONE, MACH_MSG_TRAILER_FORMAT_0,
    MACH_MSG_TYPE_COPY_SEND, MACH_MSG_TYPE_MOVE_SEND, MACH_MSGH_BITS, MACH_MSGH_BITS_COMPLEX,
    MACH_RCV_MSG, MACH_RCV_TIMED_OUT, MACH_RCV_TIMEOUT, MACH_RCV_TRAILER_AUDIT, MACH_SEND_MSG,
    audit_token_t, mach_msg, mach_msg_audit_trailer_t, mach_msg_body_t, mach_msg_destroy,
    mach_msg_header_t, mach_msg_option_t, mach_msg_port_descriptor_t, mach_msg_size_t,
};
use mach2::port::{MACH_PORT_NULL, MACH_PORT_QLIMIT_LARGE, MACH_PORT_RIGHT_RECEIVE, mach_port_t};
use mach2::traps::mach_task_self;
use objc2_core_foundation::CFRetained;
use objc2_io_surface::IOSurfaceRef;

use super::surface::{PREVIEW_SURFACE_SLOTS_MAX, SurfaceError};

pub const PREVIEW_MESSAGE_ID: i32 = 0x4656_5053;
const SERVICE_PREFIX: &str = "com.fluxer.voice.preview";
const PENDING_MAX: usize = PREVIEW_SURFACE_SLOTS_MAX * 2;
const DRAIN_MAX: usize = PENDING_MAX * 4;
const MACH_PORT_LIMITS_INFO: i32 = 1;
const MACH_PORT_LIMITS_INFO_COUNT: u32 = 1;

unsafe extern "C" {
    fn mach_port_set_attributes(
        task: mach_port_t,
        name: mach_port_t,
        flavor: i32,
        info: *mut i32,
        count: u32,
    ) -> i32;
}

#[link(name = "bsm", kind = "dylib")]
unsafe extern "C" {
    fn audit_token_to_pid(token: audit_token_t) -> libc::pid_t;
}

#[repr(C)]
#[derive(Clone, Copy)]
struct SurfaceMessage {
    header: mach_msg_header_t,
    body: mach_msg_body_t,
    port: mach_msg_port_descriptor_t,
    slot: u32,
}

#[repr(C)]
#[derive(Clone, Copy)]
struct SurfaceReceipt {
    message: SurfaceMessage,
    trailer: mach_msg_audit_trailer_t,
}

const fn rcv_trailer_type(kind: u32) -> mach_msg_option_t {
    ((kind & 0xf) << 28) as mach_msg_option_t
}

const fn rcv_trailer_elements(kind: u32) -> mach_msg_option_t {
    ((kind & 0xf) << 24) as mach_msg_option_t
}

fn deallocate(port: mach_port_t) {
    if port != MACH_PORT_NULL {
        unsafe { mach_port_deallocate(mach_task_self(), port) };
    }
}

pub struct SurfaceChannel {
    service: mach_port_t,
}

unsafe impl Send for SurfaceChannel {}

impl SurfaceChannel {
    pub fn connect(endpoint: &str) -> Result<Self, SurfaceError> {
        if !endpoint.starts_with(SERVICE_PREFIX) {
            return Err(SurfaceError::Endpoint(endpoint.to_owned()));
        }
        let name =
            CString::new(endpoint).map_err(|_| SurfaceError::Endpoint(endpoint.to_owned()))?;
        let mut service = MACH_PORT_NULL;
        let kr = unsafe { bootstrap_look_up(bootstrap_port, name.as_ptr(), &mut service) };
        if kr != KERN_SUCCESS || service == MACH_PORT_NULL {
            return Err(SurfaceError::Channel(format!("bootstrap_look_up {kr:#x}")));
        }
        Ok(Self { service })
    }

    pub fn send(&mut self, slot: u32, surface: &IOSurfaceRef) -> Result<(), SurfaceError> {
        let port = surface.create_mach_port();
        if port == MACH_PORT_NULL {
            return Err(SurfaceError::Export("IOSurfaceCreateMachPort".to_owned()));
        }
        let mut message = SurfaceMessage {
            header: mach_msg_header_t {
                msgh_bits: MACH_MSGH_BITS(MACH_MSG_TYPE_COPY_SEND, 0) | MACH_MSGH_BITS_COMPLEX,
                msgh_size: size_of::<SurfaceMessage>() as mach_msg_size_t,
                msgh_remote_port: self.service,
                msgh_local_port: MACH_PORT_NULL,
                msgh_voucher_port: MACH_PORT_NULL,
                msgh_id: PREVIEW_MESSAGE_ID,
            },
            body: mach_msg_body_t {
                msgh_descriptor_count: 1,
            },
            port: mach_msg_port_descriptor_t::new(port, MACH_MSG_TYPE_MOVE_SEND),
            slot,
        };
        let kr = unsafe {
            mach_msg(
                &mut message.header,
                MACH_SEND_MSG,
                size_of::<SurfaceMessage>() as mach_msg_size_t,
                0,
                MACH_PORT_NULL,
                MACH_MSG_TIMEOUT_NONE,
                MACH_PORT_NULL,
            )
        };
        if kr != MACH_MSG_SUCCESS {
            deallocate(port);
            return Err(SurfaceError::Channel(format!("mach_msg send {kr:#x}")));
        }
        Ok(())
    }
}

impl Drop for SurfaceChannel {
    fn drop(&mut self) {
        deallocate(self.service);
    }
}

pub struct SurfaceReceiver {
    receive: mach_port_t,
    endpoint: String,
    peer_pid: i32,
    pending: VecDeque<(u32, mach_port_t)>,
    taken: Vec<(u32, CFRetained<IOSurfaceRef>)>,
}

unsafe impl Send for SurfaceReceiver {}

impl SurfaceReceiver {
    pub fn bind(peer_pid: i32) -> Result<Self, SurfaceError> {
        let nonce = (u64::from(unsafe { libc::arc4random() }) << 32)
            | u64::from(unsafe { libc::arc4random() });
        let endpoint = format!("{SERVICE_PREFIX}.{}.{nonce:016x}", std::process::id());
        let name = CString::new(endpoint.as_str())
            .map_err(|_| SurfaceError::Endpoint(endpoint.clone()))?;
        let mut receive = MACH_PORT_NULL;
        let kr = unsafe { bootstrap_check_in(bootstrap_port, name.as_ptr(), &mut receive) };
        if kr != KERN_SUCCESS || receive == MACH_PORT_NULL {
            return Err(SurfaceError::Channel(format!("bootstrap_check_in {kr:#x}")));
        }
        let mut limits = [MACH_PORT_QLIMIT_LARGE as i32];
        let kr = unsafe {
            mach_port_set_attributes(
                mach_task_self(),
                receive,
                MACH_PORT_LIMITS_INFO,
                limits.as_mut_ptr(),
                MACH_PORT_LIMITS_INFO_COUNT,
            )
        };
        if kr != KERN_SUCCESS {
            unsafe { mach_port_mod_refs(mach_task_self(), receive, MACH_PORT_RIGHT_RECEIVE, -1) };
            return Err(SurfaceError::Channel(format!(
                "mach_port_set_attributes {kr:#x}"
            )));
        }
        Ok(Self {
            receive,
            endpoint,
            peer_pid,
            pending: VecDeque::with_capacity(PENDING_MAX),
            taken: Vec::with_capacity(PREVIEW_SURFACE_SLOTS_MAX),
        })
    }

    #[must_use]
    pub fn endpoint(&self) -> &str {
        &self.endpoint
    }

    pub fn set_peer(&mut self, peer_pid: i32) {
        if peer_pid != self.peer_pid {
            self.peer_pid = peer_pid;
            for (_, port) in self.pending.drain(..) {
                deallocate(port);
            }
        }
    }

    fn drain(&mut self) {
        for _ in 0..DRAIN_MAX {
            let mut receipt: SurfaceReceipt = unsafe { std::mem::zeroed() };
            let kr = unsafe {
                mach_msg(
                    &mut receipt.message.header,
                    MACH_RCV_MSG
                        | MACH_RCV_TIMEOUT
                        | rcv_trailer_type(MACH_MSG_TRAILER_FORMAT_0)
                        | rcv_trailer_elements(MACH_RCV_TRAILER_AUDIT),
                    0,
                    size_of::<SurfaceReceipt>() as mach_msg_size_t,
                    self.receive,
                    0,
                    MACH_PORT_NULL,
                )
            };
            if kr == MACH_RCV_TIMED_OUT {
                return;
            }
            if kr != MACH_MSG_SUCCESS {
                continue;
            }
            let header = receipt.message.header;
            let sender_pid = unsafe { audit_token_to_pid(receipt.trailer.msgh_audit) };
            let well_formed = header.msgh_id == PREVIEW_MESSAGE_ID
                && header.msgh_bits & MACH_MSGH_BITS_COMPLEX != 0
                && header.msgh_size as usize == size_of::<SurfaceMessage>()
                && receipt.message.body.msgh_descriptor_count == 1
                && u32::from(receipt.message.port.type_) == MACH_MSG_PORT_DESCRIPTOR
                && receipt.message.slot != 0
                && sender_pid == self.peer_pid;
            if !well_formed {
                unsafe { mach_msg_destroy(&mut receipt.message.header) };
                continue;
            }
            if self.pending.len() == PENDING_MAX
                && let Some((_, oldest)) = self.pending.pop_front()
            {
                deallocate(oldest);
            }
            self.pending
                .push_back((receipt.message.slot, receipt.message.port.name));
        }
    }

    pub fn take(&mut self, slot: u32) -> Result<*const IOSurfaceRef, SurfaceError> {
        self.drain();
        let Some(index) = self
            .pending
            .iter()
            .position(|(pending, _)| *pending == slot)
        else {
            return Err(SurfaceError::Channel(format!("no surface for slot {slot}")));
        };
        let (_, port) = self.pending.remove(index).expect("the index is in range");
        let surface = IOSurfaceRef::lookup_from_mach_port(port);
        deallocate(port);
        let surface = surface
            .ok_or_else(|| SurfaceError::Export("IOSurfaceLookupFromMachPort".to_owned()))?;
        let raw: *const IOSurfaceRef = &*surface;
        self.release(slot);
        if self.taken.len() == PREVIEW_SURFACE_SLOTS_MAX {
            self.taken.remove(0);
        }
        self.taken.push((slot, surface));
        Ok(raw)
    }

    pub fn release(&mut self, slot: u32) {
        self.taken.retain(|(taken, _)| *taken != slot);
    }

    #[must_use]
    pub fn held(&self) -> usize {
        self.taken.len()
    }
}

impl Drop for SurfaceReceiver {
    fn drop(&mut self) {
        for (_, port) in self.pending.drain(..) {
            deallocate(port);
        }
        self.taken.clear();
        unsafe { mach_port_mod_refs(mach_task_self(), self.receive, MACH_PORT_RIGHT_RECEIVE, -1) };
    }
}
