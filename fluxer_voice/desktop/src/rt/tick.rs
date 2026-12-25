// SPDX-License-Identifier: AGPL-3.0-or-later

pub trait MonotonicClock: Send + Sync {
    fn now_ns(&self) -> u64;
}

pub fn mul_div_u64(num: u64, mul: u64, div: u64) -> u64 {
    assert!(div != 0);
    let product = u128::from(num) * u128::from(mul);
    let result = product / u128::from(div);
    assert!(result <= u128::from(u64::MAX));
    result as u64
}
