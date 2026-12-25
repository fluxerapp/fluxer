// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    DATAGRAM_MEDIA, DATAGRAM_RTCP, DATAGRAM_RTX, MEDIA_DATAGRAM_KIND_LEN, MEDIA_DATAGRAM_LEN_MAX,
};

use super::LinkWireError;

pub const LINK_DATAGRAM_HEADER_BYTES: usize = 6;
pub const LINK_DATAGRAM_FLAG_ALTERNATE: u8 = 1 << 0;
pub const LINK_DATAGRAM_FLAGS_KNOWN: u8 = LINK_DATAGRAM_FLAG_ALTERNATE;
pub const LINK_DATAGRAM_PAYLOAD_LEN_MAX: usize = MEDIA_DATAGRAM_LEN_MAX - MEDIA_DATAGRAM_KIND_LEN;
pub const LINK_DATAGRAM_LEN_MAX: usize = LINK_DATAGRAM_HEADER_BYTES + LINK_DATAGRAM_PAYLOAD_LEN_MAX;

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum LinkDatagramKind {
    Media,
    Rtx,
    Rtcp,
}

impl LinkDatagramKind {
    pub const fn byte(self) -> u8 {
        match self {
            Self::Media => DATAGRAM_MEDIA,
            Self::Rtx => DATAGRAM_RTX,
            Self::Rtcp => DATAGRAM_RTCP,
        }
    }

    pub const fn from_byte(byte: u8) -> Option<Self> {
        match byte {
            DATAGRAM_MEDIA => Some(Self::Media),
            DATAGRAM_RTX => Some(Self::Rtx),
            DATAGRAM_RTCP => Some(Self::Rtcp),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct LinkDatagramHeader {
    pub kind: LinkDatagramKind,
    pub alternate: bool,
    pub room_tag: u32,
}

impl LinkDatagramHeader {
    pub fn write(self, out: &mut [u8; LINK_DATAGRAM_HEADER_BYTES]) {
        out[0] = self.kind.byte();
        out[1] = if self.alternate {
            LINK_DATAGRAM_FLAG_ALTERNATE
        } else {
            0
        };
        out[2..6].copy_from_slice(&self.room_tag.to_be_bytes());
    }

    pub fn encode(self, payload: &[u8]) -> Result<Vec<u8>, LinkWireError> {
        if payload.is_empty() || payload.len() > LINK_DATAGRAM_PAYLOAD_LEN_MAX {
            return Err(LinkWireError::TooLarge(payload.len() as u64));
        }
        let mut header = [0u8; LINK_DATAGRAM_HEADER_BYTES];
        self.write(&mut header);
        let mut out = Vec::with_capacity(LINK_DATAGRAM_HEADER_BYTES + payload.len());
        out.extend_from_slice(&header);
        out.extend_from_slice(payload);
        Ok(out)
    }

    pub fn decode(datagram: &[u8]) -> Result<(Self, &[u8]), LinkWireError> {
        if datagram.len() <= LINK_DATAGRAM_HEADER_BYTES || datagram.len() > LINK_DATAGRAM_LEN_MAX {
            return Err(LinkWireError::TooLarge(datagram.len() as u64));
        }
        let kind = LinkDatagramKind::from_byte(datagram[0])
            .ok_or(LinkWireError::OutOfRange("datagram.kind"))?;
        let flags = datagram[1];
        if flags & !LINK_DATAGRAM_FLAGS_KNOWN != 0 {
            return Err(LinkWireError::OutOfRange("datagram.flags"));
        }
        let room_tag = u32::from_be_bytes(datagram[2..6].try_into().expect("four tag bytes"));
        if room_tag == 0 {
            return Err(LinkWireError::OutOfRange("datagram.room_tag"));
        }
        Ok((
            Self {
                kind,
                alternate: flags & LINK_DATAGRAM_FLAG_ALTERNATE != 0,
                room_tag,
            },
            &datagram[LINK_DATAGRAM_HEADER_BYTES..],
        ))
    }
}
