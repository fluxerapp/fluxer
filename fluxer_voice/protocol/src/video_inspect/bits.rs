// SPDX-License-Identifier: AGPL-3.0-or-later

pub(crate) const EXP_GOLOMB_LEADING_ZEROS_MAX: u32 = 31;

pub(crate) struct BitReader<'a> {
    bytes: &'a [u8],
    byte: usize,
    bit: u8,
    zeros: u8,
    emulation: bool,
}

impl<'a> BitReader<'a> {
    pub(crate) const fn rbsp(bytes: &'a [u8]) -> Self {
        Self {
            bytes,
            byte: 0,
            bit: 0,
            zeros: 0,
            emulation: true,
        }
    }

    pub(crate) const fn plain(bytes: &'a [u8]) -> Self {
        Self {
            bytes,
            byte: 0,
            bit: 0,
            zeros: 0,
            emulation: false,
        }
    }

    fn current(&mut self) -> Option<u8> {
        if self.bit == 0 && self.emulation && self.zeros >= 2 && *self.bytes.get(self.byte)? == 0x03
        {
            self.byte += 1;
            self.zeros = 0;
        }
        self.bytes.get(self.byte).copied()
    }

    pub(crate) fn bit(&mut self) -> Option<u32> {
        let byte = self.current()?;
        let value = (byte >> (7 - self.bit)) & 1;
        self.bit += 1;
        if self.bit == 8 {
            self.bit = 0;
            self.byte += 1;
            self.zeros = if byte == 0 {
                self.zeros.saturating_add(1)
            } else {
                0
            };
        }
        Some(u32::from(value))
    }

    pub(crate) fn bits(&mut self, count: u32) -> Option<u32> {
        assert!(count <= 32);
        let mut value = 0u32;
        for _ in 0..count {
            value = (value << 1) | self.bit()?;
        }
        Some(value)
    }

    pub(crate) fn flag(&mut self) -> Option<bool> {
        self.bit().map(|bit| bit == 1)
    }

    pub(crate) fn skip(&mut self, count: u32) -> Option<()> {
        for _ in 0..count {
            self.bit()?;
        }
        Some(())
    }

    pub(crate) fn ue(&mut self) -> Option<u32> {
        let mut zeros = 0u32;
        while self.bit()? == 0 {
            zeros += 1;
            if zeros > EXP_GOLOMB_LEADING_ZEROS_MAX {
                return None;
            }
        }
        if zeros == 0 {
            return Some(0);
        }
        let suffix = self.bits(zeros)?;
        u32::try_from((1u64 << zeros) - 1 + u64::from(suffix)).ok()
    }

    pub(crate) fn ue_max(&mut self, max: u32) -> Option<u32> {
        self.ue().filter(|value| *value <= max)
    }

    pub(crate) fn se(&mut self) -> Option<i64> {
        let code = i64::from(self.ue()?);
        Some(if code % 2 == 1 {
            (code + 1) / 2
        } else {
            -(code / 2)
        })
    }

    pub(crate) fn uvlc(&mut self) -> Option<u32> {
        let mut zeros = 0u32;
        while self.bit()? == 0 {
            zeros += 1;
            if zeros >= 32 {
                return Some(u32::MAX);
            }
        }
        if zeros == 0 {
            return Some(0);
        }
        let suffix = self.bits(zeros)?;
        u32::try_from((1u64 << zeros) - 1 + u64::from(suffix)).ok()
    }
}
