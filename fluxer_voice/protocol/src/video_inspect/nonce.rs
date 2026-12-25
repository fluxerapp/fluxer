// SPDX-License-Identifier: AGPL-3.0-or-later

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum NonceOrder {
    Newer,
    Repeated,
    Older,
}

pub const fn dave_nonce_serial_newer(candidate: u32, last: u32) -> bool {
    let distance = candidate.wrapping_sub(last);
    distance != 0 && distance < 1 << 31
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct DaveNonceOrder {
    last: Option<u32>,
}

impl DaveNonceOrder {
    pub const fn new() -> Self {
        Self { last: None }
    }

    pub const fn last(&self) -> Option<u32> {
        self.last
    }

    pub fn reset(&mut self) {
        self.last = None;
    }

    pub fn observe(&mut self, nonce: u32) -> NonceOrder {
        match self.last {
            Some(last) if last == nonce => NonceOrder::Repeated,
            Some(last) if !dave_nonce_serial_newer(nonce, last) => NonceOrder::Older,
            _ => {
                self.last = Some(nonce);
                NonceOrder::Newer
            }
        }
    }
}
