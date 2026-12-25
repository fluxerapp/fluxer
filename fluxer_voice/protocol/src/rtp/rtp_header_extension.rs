// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    RTP_AUDIO_LEVEL_EXTENSION_ID, RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX,
    RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX, RTP_REPAIRED_RID_EXTENSION_ID, RTP_RID_EXTENSION_ID,
    RTP_TRANSPORT_CC_EXTENSION_ID, RTP_TRANSPORT_CC_EXTENSION_LEN,
};
use crate::signalling::VOICE_RTP_RID_BYTES_MAX;

use crate::rtp::VoiceRtpError;
use crate::rtp::packet::{
    RTP_ONE_BYTE_EXTENSION_ID_MAX, RTP_ONE_BYTE_EXTENSION_ID_MIN, RtpOneByteHeaderExtension,
    RtpOneByteHeaderExtensionValue,
};

const _: () = assert!(VOICE_RTP_RID_BYTES_MAX <= RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX);

impl RtpOneByteHeaderExtension {
    pub fn new(id: u8, value: &[u8]) -> Result<Self, VoiceRtpError> {
        if !(RTP_ONE_BYTE_EXTENSION_ID_MIN..=RTP_ONE_BYTE_EXTENSION_ID_MAX).contains(&id) {
            return Err(VoiceRtpError::RtpHeaderExtensionId { id });
        }
        if value.is_empty() {
            return Err(VoiceRtpError::RtpHeaderExtensionLen { len: 0 });
        }
        if value.len() > RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX {
            return Err(VoiceRtpError::RtpHeaderExtensionLen { len: value.len() });
        }
        let mut stored = [0u8; RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX];
        stored[..value.len()].copy_from_slice(value);
        assert!(id >= RTP_ONE_BYTE_EXTENSION_ID_MIN);
        assert!(id <= RTP_ONE_BYTE_EXTENSION_ID_MAX);
        assert!(!value.is_empty());
        Ok(Self {
            id,
            len: u8::try_from(value.len())
                .expect("bounded RTP header extension length must fit u8"),
            value: stored,
            additional: [RtpOneByteHeaderExtensionValue::EMPTY;
                RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX - 1],
            additional_len: 0,
        })
    }

    pub fn extension_count(&self) -> usize {
        1 + usize::from(self.additional_len)
    }

    pub fn extension_at(&self, index: usize) -> Option<Self> {
        if index == 0 {
            return Some(Self::single(self.id, self.len, self.value));
        }
        let additional_index = index.checked_sub(1)?;
        if additional_index >= usize::from(self.additional_len) {
            return None;
        }
        let value = self.additional[additional_index];
        Some(Self::single(value.id, value.len, value.value))
    }

    pub fn extension_by_id(&self, id: u8) -> Option<Self> {
        for index in 0..self.extension_count() {
            let extension = self
                .extension_at(index)
                .expect("bounded RTP extension index");
            if extension.id == id {
                return Some(extension);
            }
        }
        None
    }

    pub fn append(mut self, extensions: Self) -> Result<Self, VoiceRtpError> {
        for index in 0..extensions.extension_count() {
            let extension = extensions
                .extension_at(index)
                .expect("bounded RTP extension index");
            self.push(extension)?;
        }
        Ok(self)
    }

    pub fn without_id(self, id: u8) -> Option<Self> {
        let mut retained: Option<Self> = None;
        for index in 0..self.extension_count() {
            let extension = self
                .extension_at(index)
                .expect("bounded RTP extension index");
            if extension.id == id {
                continue;
            }
            retained = Some(match retained {
                Some(current) => current
                    .append(extension)
                    .expect("retained RTP extensions preserve bounded uniqueness"),
                None => extension,
            });
        }
        retained
    }

    pub fn replace_id(self, current_id: u8, replacement_id: u8) -> Result<Self, VoiceRtpError> {
        if !(RTP_ONE_BYTE_EXTENSION_ID_MIN..=RTP_ONE_BYTE_EXTENSION_ID_MAX).contains(&current_id) {
            return Err(VoiceRtpError::RtpHeaderExtensionId { id: current_id });
        }
        if !(RTP_ONE_BYTE_EXTENSION_ID_MIN..=RTP_ONE_BYTE_EXTENSION_ID_MAX)
            .contains(&replacement_id)
        {
            return Err(VoiceRtpError::RtpHeaderExtensionId { id: replacement_id });
        }
        let mut replaced: Option<Self> = None;
        for index in 0..self.extension_count() {
            let extension = self
                .extension_at(index)
                .expect("bounded RTP extension index");
            let extension = if extension.id == current_id {
                Self::new(replacement_id, extension.value_slice())?
            } else {
                extension
            };
            replaced = Some(match replaced {
                Some(current) => current.append(extension)?,
                None => extension,
            });
        }
        replaced.ok_or(VoiceRtpError::Unmarshal)
    }

    pub fn value(self) -> [u8; RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX] {
        self.value
    }

    pub fn value_len(self) -> usize {
        usize::from(self.len)
    }

    pub fn value_slice(&self) -> &[u8] {
        &self.value[..usize::from(self.len)]
    }

    fn single(id: u8, len: u8, value: [u8; RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX]) -> Self {
        assert!(id >= RTP_ONE_BYTE_EXTENSION_ID_MIN);
        assert!(id <= RTP_ONE_BYTE_EXTENSION_ID_MAX);
        assert!(len > 0);
        assert!(usize::from(len) <= RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX);
        Self {
            id,
            len,
            value,
            additional: [RtpOneByteHeaderExtensionValue::EMPTY;
                RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX - 1],
            additional_len: 0,
        }
    }

    fn push(&mut self, extension: Self) -> Result<(), VoiceRtpError> {
        assert_eq!(extension.extension_count(), 1);
        if self.extension_by_id(extension.id).is_some() {
            return Err(VoiceRtpError::DuplicateRtpHeaderExtensionId { id: extension.id });
        }
        let count = self.extension_count();
        if count >= RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX {
            return Err(VoiceRtpError::TooManyRtpHeaderExtensions {
                len: count + 1,
                limit: RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX,
            });
        }
        self.additional[count - 1] = RtpOneByteHeaderExtensionValue {
            id: extension.id,
            len: extension.len,
            value: extension.value,
        };
        self.additional_len += 1;
        assert!(self.extension_count() <= RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX);
        Ok(())
    }
}

pub fn transport_cc_extension(sequence: u16) -> Result<RtpOneByteHeaderExtension, VoiceRtpError> {
    RtpOneByteHeaderExtension::new(RTP_TRANSPORT_CC_EXTENSION_ID, &sequence.to_be_bytes())
}

pub fn transport_cc_sequence(extension: RtpOneByteHeaderExtension) -> Result<u16, VoiceRtpError> {
    if extension.id != RTP_TRANSPORT_CC_EXTENSION_ID {
        return Err(VoiceRtpError::RtpHeaderExtensionId { id: extension.id });
    }
    if extension.value_len() != RTP_TRANSPORT_CC_EXTENSION_LEN {
        return Err(VoiceRtpError::RtpHeaderExtensionLen {
            len: extension.value_len(),
        });
    }
    let value = extension.value();
    Ok(u16::from_be_bytes([value[0], value[1]]))
}

pub fn audio_level_dbov(samples: &[i16]) -> u8 {
    if samples.is_empty() {
        return 127;
    }
    let sum_squares = samples.iter().fold(0u128, |sum, sample| {
        let sample = i64::from(*sample);
        let magnitude = u128::from(sample.unsigned_abs());
        sum + magnitude * magnitude
    });
    if sum_squares == 0 {
        return 127;
    }
    let mean_square = sum_squares as f64 / samples.len() as f64;
    let rms = mean_square.sqrt();
    let dbov = -20.0 * (rms / f64::from(i16::MAX)).log10();
    dbov.round().clamp(0.0, 127.0) as u8
}

pub fn audio_level_dbov_f32(samples: &[f32]) -> u8 {
    if samples.is_empty() {
        return 127;
    }
    let mut sum_squares = 0.0f64;
    for sample in samples {
        assert!(sample.is_finite(), "audio level sample must be finite");
        assert!(
            (-1.0..=1.0).contains(sample),
            "audio level sample must be normalized"
        );
        let sample = f64::from(*sample);
        sum_squares += sample * sample;
    }
    if sum_squares == 0.0 {
        return 127;
    }
    let mean_square = sum_squares / samples.len() as f64;
    let rms = mean_square.sqrt();
    let dbov = -20.0 * rms.log10();
    dbov.round().clamp(0.0, 127.0) as u8
}

pub fn audio_level_extension(level: u8) -> Result<RtpOneByteHeaderExtension, VoiceRtpError> {
    if level > 127 {
        return Err(VoiceRtpError::AudioLevelOutOfRange { level });
    }
    RtpOneByteHeaderExtension::new(RTP_AUDIO_LEVEL_EXTENSION_ID, &[level])
}

pub fn audio_level_from_extension(
    extension: RtpOneByteHeaderExtension,
) -> Result<u8, VoiceRtpError> {
    if extension.id != RTP_AUDIO_LEVEL_EXTENSION_ID {
        return Err(VoiceRtpError::RtpHeaderExtensionId { id: extension.id });
    }
    if extension.value_len() != 1 {
        return Err(VoiceRtpError::RtpHeaderExtensionLen {
            len: extension.value_len(),
        });
    }
    let value = extension.value()[0];
    if value & 0x80 != 0 {
        return Err(VoiceRtpError::AudioLevelVoiceActivityBit);
    }
    Ok(value & 0x7F)
}

pub fn audio_voice_activity(extensions: RtpOneByteHeaderExtension) -> bool {
    extensions
        .extension_by_id(RTP_AUDIO_LEVEL_EXTENSION_ID)
        .filter(|extension| extension.value_len() == 1)
        .is_some_and(|extension| extension.value()[0] & 0x80 != 0)
}

fn validate_rid_value(rid: &[u8]) -> Result<(), VoiceRtpError> {
    if rid.is_empty() || rid.len() > VOICE_RTP_RID_BYTES_MAX {
        return Err(VoiceRtpError::RtpHeaderExtensionLen { len: rid.len() });
    }
    Ok(())
}

pub fn rid_extension(rid: &[u8]) -> Result<RtpOneByteHeaderExtension, VoiceRtpError> {
    validate_rid_value(rid)?;
    RtpOneByteHeaderExtension::new(RTP_RID_EXTENSION_ID, rid)
}

pub fn repaired_rid_extension(rid: &[u8]) -> Result<RtpOneByteHeaderExtension, VoiceRtpError> {
    validate_rid_value(rid)?;
    RtpOneByteHeaderExtension::new(RTP_REPAIRED_RID_EXTENSION_ID, rid)
}

pub fn repaired_rid_from_rid(
    rid: RtpOneByteHeaderExtension,
) -> Result<RtpOneByteHeaderExtension, VoiceRtpError> {
    if rid.id != RTP_RID_EXTENSION_ID {
        return Err(VoiceRtpError::RtpHeaderExtensionId { id: rid.id });
    }
    repaired_rid_extension(rid.value_slice())
}
