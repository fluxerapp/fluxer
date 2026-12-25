// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2011, The WebRTC project authors. All rights reserved.
//
// Redistribution and use in source and binary forms, with or without
// modification, are permitted provided that the following conditions are
// met:
//
//   * Redistributions of source code must retain the above copyright
//     notice, this list of conditions and the following disclaimer.
//
//   * Redistributions in binary form must reproduce the above copyright
//     notice, this list of conditions and the following disclaimer in
//     the documentation and/or other materials provided with the
//     distribution.
//
//   * Neither the name of Google nor the names of its contributors may
//     be used to endorse or promote products derived from this software
//     without specific prior written permission.
//
// THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
// "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
// LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
// A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
// HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
// SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
// LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
// DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
// THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
// (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
// OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

pub(super) const RANDOM_MEDIA_MAX: usize = 12;
pub(super) const RANDOM_FEC_MAX: usize = 6;

pub(super) const RANDOM_MASKS: [[[u16; RANDOM_FEC_MAX]; RANDOM_FEC_MAX]; RANDOM_MEDIA_MAX] = [
    [
        [0b1, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
    ],
    [
        [0b11, 0, 0, 0, 0, 0],
        [0b11, 0b01, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
    ],
    [
        [0b111, 0, 0, 0, 0, 0],
        [0b011, 0b101, 0, 0, 0, 0],
        [0b011, 0b101, 0b110, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
    ],
    [
        [0b1111, 0, 0, 0, 0, 0],
        [0b0011, 0b1101, 0, 0, 0, 0],
        [0b0011, 0b1101, 0b0110, 0, 0, 0],
        [0b0011, 0b0101, 0b1100, 0b1010, 0, 0],
        [0, 0, 0, 0, 0, 0],
        [0, 0, 0, 0, 0, 0],
    ],
    [
        [0b11111, 0, 0, 0, 0, 0],
        [0b10101, 0b01011, 0, 0, 0, 0],
        [0b01101, 0b10011, 0b01010, 0, 0, 0],
        [0b10011, 0b01101, 0b01010, 0b10100, 0, 0],
        [0b00011, 0b01100, 0b11000, 0b00101, 0b10010, 0],
        [0, 0, 0, 0, 0, 0],
    ],
    [
        [0b111111, 0, 0, 0, 0, 0],
        [0b010101, 0b101011, 0, 0, 0, 0],
        [0b001011, 0b010110, 0b100101, 0, 0, 0],
        [0b010101, 0b011010, 0b100110, 0b101001, 0, 0],
        [0b010101, 0b100001, 0b100110, 0b001001, 0b011010, 0],
        [0b011001, 0b100110, 0b001010, 0b101000, 0b010101, 0b000111],
    ],
    [
        [0b1111111, 0, 0, 0, 0, 0],
        [0b0101011, 0b1010101, 0, 0, 0, 0],
        [0b0001011, 0b1010101, 0b0100110, 0, 0, 0],
        [0b0001011, 0b1010101, 0b0100110, 0b0111000, 0, 0],
        [0b0110000, 0b0001101, 0b1011000, 0b0100011, 0b1000110, 0],
        [
            0b0110001, 0b1010010, 0b0100110, 0b0001011, 0b0000101, 0b1001100,
        ],
    ],
    [
        [0b11111111, 0, 0, 0, 0, 0],
        [0b01010101, 0b10101011, 0, 0, 0, 0],
        [0b10100011, 0b01001001, 0b01010110, 0, 0, 0],
        [0b10100010, 0b00101101, 0b01010110, 0b10010001, 0, 0],
        [
            0b00110001, 0b01001001, 0b11010100, 0b10001010, 0b00100110, 0,
        ],
        [
            0b10000101, 0b01001010, 0b10001001, 0b01010100, 0b00100011, 0b00110010,
        ],
    ],
    [
        [0b111111111, 0, 0, 0, 0, 0],
        [0b101010101, 0b010101011, 0, 0, 0, 0],
        [0b010100101, 0b000010011, 0b101001010, 0, 0, 0],
        [0b001000101, 0b010010011, 0b101001010, 0b100100100, 0, 0],
        [
            0b000110001,
            0b010100100,
            0b101001001,
            0b110000010,
            0b000011010,
            0,
        ],
        [
            0b100100001,
            0b011100100,
            0b110001010,
            0b001011000,
            0b000010110,
            0b010010001,
        ],
    ],
    [
        [0b1111111111, 0, 0, 0, 0, 0],
        [0b0101010101, 0b1010101011, 0, 0, 0, 0],
        [0b1000100101, 0b0010010011, 0b0101001010, 0, 0, 0],
        [0b0001010011, 0b0101001100, 0b1010000101, 0b0010101010, 0, 0],
        [
            0b0001010011,
            0b0101001100,
            0b1010000101,
            0b0010101010,
            0b1100010000,
            0,
        ],
        [
            0b0001110000,
            0b0011001100,
            0b1100001000,
            0b1010100010,
            0b0100010001,
            0b0000000111,
        ],
    ],
    [
        [0b11111111111, 0, 0, 0, 0, 0],
        [0b01100110111, 0b10111011001, 0, 0, 0, 0],
        [0b01101010011, 0b01010001111, 0b10001101101, 0, 0, 0],
        [
            0b01100100011,
            0b11010001100,
            0b10011010010,
            0b10100110100,
            0,
            0,
        ],
        [
            0b00101100001,
            0b10011000100,
            0b10001101000,
            0b10000110010,
            0b01110000010,
            0,
        ],
        [
            0b01000100110,
            0b01010001010,
            0b10100110000,
            0b10010000101,
            0b10101001000,
            0b01001010001,
        ],
    ],
    [
        [0b111111111111, 0, 0, 0, 0, 0],
        [0b001100110111, 0b110111001001, 0, 0, 0, 0],
        [0b000111011001, 0b100011110010, 0b011000111100, 0, 0, 0],
        [
            0b010011010001,
            0b110100101000,
            0b101101000100,
            0b101010100010,
            0,
            0,
        ],
        [
            0b011011001010,
            0b010000100110,
            0b001100110000,
            0b010101000001,
            0b110010010000,
            0,
        ],
        [
            0b001010001010,
            0b100010100011,
            0b000110000100,
            0b110001001000,
            0b011100010000,
            0b000001110100,
        ],
    ],
];
