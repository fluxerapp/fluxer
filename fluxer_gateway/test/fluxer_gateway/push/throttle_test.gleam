// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/push/throttle
import gleam/float

pub fn probability_is_zero_while_accepts_keep_up_test() {
  let assert True = throttle.probability_of(10, 5) == 0.0
  let assert True = throttle.probability_of(0, 0) == 0.0
}

pub fn probability_is_capped_test() {
  let assert True = throttle.probability_of(1000, 0) == throttle.max_rejection
}

pub fn probability_formula_test() {
  let p = throttle.probability_of(9, 2)
  let assert True = float.loosely_equals(p, 0.5, 0.000001)
}
