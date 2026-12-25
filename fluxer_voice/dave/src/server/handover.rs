// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::migrate::{
    VOICE_MIGRATE_HPKE_PUBLIC_KEY_BYTES, voice_migrate_id_valid, voice_migrate_room_valid,
};
use hpke::aead::ChaCha20Poly1305;
use hpke::hybrid_array::typenum::Unsigned;
use hpke::kdf::HkdfSha256;
use hpke::kem::XWing;
use hpke::{Deserializable, Kem, OpModeR, OpModeS, Serializable};
use serde::{Deserialize, Serialize};
use zeroize::Zeroizing;

use super::replica::bytes;
use super::{DaveFault, DaveResult};
use crate::sys::safe::{ExternalSender, SIGNATURE_PRIVATE_KEY_BYTES_MAX};

pub const HANDOVER_INFO_PREFIX: &str = "fluxer_voice_external_sender:";
pub const HANDOVER_TAG_BYTES: usize = 16;
pub const HANDOVER_PUBLIC_KEY_BYTES: usize = VOICE_MIGRATE_HPKE_PUBLIC_KEY_BYTES;
pub const HANDOVER_ENC_BYTES: usize = 1_120;
pub const HANDOVER_CIPHERTEXT_BYTES_MAX: usize =
    SIGNATURE_PRIVATE_KEY_BYTES_MAX + HANDOVER_TAG_BYTES;

const HANDOVER_AAD_DOMAIN: &[u8] = b"fluxer_voice_external_sender_key:";

type HandoverKem = XWing;

struct HandoverRng;

impl hpke::rand_core::TryRng for HandoverRng {
    type Error = hpke::rand_core::Infallible;

    fn try_next_u32(&mut self) -> Result<u32, Self::Error> {
        let mut bytes = [0u8; 4];
        self.try_fill_bytes(&mut bytes)?;
        Ok(u32::from_le_bytes(bytes))
    }

    fn try_next_u64(&mut self) -> Result<u64, Self::Error> {
        let mut bytes = [0u8; 8];
        self.try_fill_bytes(&mut bytes)?;
        Ok(u64::from_le_bytes(bytes))
    }

    fn try_fill_bytes(&mut self, bytes: &mut [u8]) -> Result<(), Self::Error> {
        assert!(
            crate::sys::safe::random_bytes(bytes),
            "OpenSSL could not draw handover randomness"
        );
        Ok(())
    }
}

impl hpke::rand_core::TryCryptoRng for HandoverRng {}
type PrivateKey = <HandoverKem as Kem>::PrivateKey;
type PublicKey = <HandoverKem as Kem>::PublicKey;
type EncappedKey = <HandoverKem as Kem>::EncappedKey;

const _: () = assert!(<PublicKey as Serializable>::OutputSize::USIZE == HANDOVER_PUBLIC_KEY_BYTES);
const _: () = assert!(<EncappedKey as Serializable>::OutputSize::USIZE == HANDOVER_ENC_BYTES);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct HandoverContext<'a> {
    pub room: &'a str,
    pub move_id: &'a str,
    pub home_epoch: u64,
}

impl HandoverContext<'_> {
    pub fn info(&self) -> Vec<u8> {
        format!(
            "{HANDOVER_INFO_PREFIX}{}:{}:{}",
            self.room, self.move_id, self.home_epoch
        )
        .into_bytes()
    }

    fn checked_info(&self) -> DaveResult<Vec<u8>> {
        let valid = voice_migrate_room_valid(self.room)
            && voice_migrate_id_valid(self.move_id)
            && self.home_epoch >= 1;
        valid.then(|| self.info()).ok_or(DaveFault::HandoverRefused)
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SealTo<'a> {
    pub recipient: &'a [u8; HANDOVER_PUBLIC_KEY_BYTES],
    pub context: HandoverContext<'a>,
}

#[derive(Clone, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SealedExternalSender {
    pub version: u16,
    pub user_id: u64,
    #[serde(with = "bytes::fixed")]
    pub enc: [u8; HANDOVER_ENC_BYTES],
    #[serde(with = "bytes")]
    pub ciphertext: Vec<u8>,
}

impl std::fmt::Debug for SealedExternalSender {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("SealedExternalSender")
            .field("version", &self.version)
            .field("user_id", &self.user_id)
            .field("ciphertext_bytes", &self.ciphertext.len())
            .finish_non_exhaustive()
    }
}

impl SealedExternalSender {
    pub fn seal(sender: &ExternalSender, to: SealTo<'_>) -> DaveResult<Self> {
        let info = to.context.checked_info()?;
        let recipient =
            PublicKey::from_bytes(to.recipient).map_err(|_| DaveFault::HandoverRefused)?;
        let private_key = sender
            .export_private_key()
            .ok_or(DaveFault::ExternalSenderUnavailable)?;
        let aad = aad(sender.version(), sender.user_id());
        let (enc, ciphertext) =
            hpke::single_shot_seal_with_rng::<ChaCha20Poly1305, HkdfSha256, HandoverKem>(
                &OpModeS::Base,
                &recipient,
                &info,
                &private_key,
                &aad,
                &mut HandoverRng,
            )
            .map_err(|_| DaveFault::HandoverRefused)?;
        let mut enc_bytes = [0u8; HANDOVER_ENC_BYTES];
        enc.write_exact(&mut enc_bytes);
        Ok(Self {
            version: sender.version(),
            user_id: sender.user_id(),
            enc: enc_bytes,
            ciphertext,
        })
    }

    fn valid(&self) -> bool {
        self.version != 0
            && self.user_id != 0
            && self.ciphertext.len() > HANDOVER_TAG_BYTES
            && self.ciphertext.len() <= HANDOVER_CIPHERTEXT_BYTES_MAX
    }
}

fn aad(version: u16, user_id: u64) -> Vec<u8> {
    let mut aad = Vec::with_capacity(HANDOVER_AAD_DOMAIN.len() + 10);
    aad.extend_from_slice(HANDOVER_AAD_DOMAIN);
    aad.extend_from_slice(&version.to_be_bytes());
    aad.extend_from_slice(&user_id.to_be_bytes());
    aad
}

pub struct HandoverKeyPair {
    private: PrivateKey,
    public: [u8; HANDOVER_PUBLIC_KEY_BYTES],
}

impl std::fmt::Debug for HandoverKeyPair {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("HandoverKeyPair")
            .field("public_bytes", &self.public.len())
            .finish_non_exhaustive()
    }
}

impl HandoverKeyPair {
    pub fn generate() -> Self {
        let (private, public) = HandoverKem::gen_keypair_with_rng(&mut HandoverRng);
        let mut bytes = [0u8; HANDOVER_PUBLIC_KEY_BYTES];
        public.write_exact(&mut bytes);
        Self {
            private,
            public: bytes,
        }
    }

    pub fn public_key(&self) -> [u8; HANDOVER_PUBLIC_KEY_BYTES] {
        self.public
    }

    pub fn open(
        &self,
        sealed: &SealedExternalSender,
        context: HandoverContext<'_>,
    ) -> DaveResult<ExternalSender> {
        let info = context.checked_info()?;
        if !sealed.valid() {
            return Err(DaveFault::HandoverRefused);
        }
        let enc = EncappedKey::from_bytes(&sealed.enc).map_err(|_| DaveFault::HandoverRefused)?;
        let private_key = Zeroizing::new(
            hpke::single_shot_open::<ChaCha20Poly1305, HkdfSha256, HandoverKem>(
                &OpModeR::Base,
                &self.private,
                &enc,
                &info,
                &sealed.ciphertext,
                &aad(sealed.version, sealed.user_id),
            )
            .map_err(|_| DaveFault::HandoverRefused)?,
        );
        ExternalSender::import(sealed.version, sealed.user_id, &private_key)
            .ok_or(DaveFault::HandoverRefused)
    }
}
