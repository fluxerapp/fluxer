// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/gateway/opcode

pub fn unknown_codes_test() {
  assert opcode.from_int(17) == opcode.Unknown
  assert opcode.from_int(-1) == opcode.Unknown
}
