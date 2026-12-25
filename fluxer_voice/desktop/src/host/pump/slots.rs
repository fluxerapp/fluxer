// SPDX-License-Identifier: AGPL-3.0-or-later

pub const PLAYOUT_SLOT_IDLE_MICROS: u64 = 1_000_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SlotClaim {
    Free,
    Evict(usize),
    Refused,
}

pub fn claim_slot(holders: &[u64], capacity: usize, now: u64) -> SlotClaim {
    if holders.len() < capacity {
        return SlotClaim::Free;
    }
    let mut idlest: Option<usize> = None;
    let mut index = 0;
    while index < holders.len() {
        let last = holders[index];
        if now.saturating_sub(last) >= PLAYOUT_SLOT_IDLE_MICROS {
            let older = match idlest {
                None => true,
                Some(best) => last < holders[best],
            };
            if older {
                idlest = Some(index);
            }
        }
        index += 1;
    }
    match idlest {
        Some(index) => SlotClaim::Evict(index),
        None => SlotClaim::Refused,
    }
}
