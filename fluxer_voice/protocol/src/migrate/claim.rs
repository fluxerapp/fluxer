// SPDX-License-Identifier: AGPL-3.0-or-later

use base64::Engine;
use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use hkdf::Hkdf;
use hmac::{Hmac, KeyInit, Mac};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use sha2::Sha256;
use subtle::ConstantTimeEq;
use zeroize::Zeroize;

use super::wire::IdentifyMove;
use super::{MigrateWireError, check, voice_migrate_conn_valid, voice_migrate_id_valid};
use crate::qos::wire_enum;

pub const VOICE_MIGRATE_CLAIM_FIELD: &str = "mig";
pub const VOICE_MIGRATE_CLAIM_VERSION: u16 = 1;
pub const VOICE_MIGRATE_CLAIM_BYTES_MAX: usize = 192;
pub const VOICE_MOVE_PROOF_INFO: &[u8] = b"fluxer-voice-move";
pub const VOICE_MOVE_PROOF_SEED_BYTES: usize = 32;
pub const VOICE_MOVE_PROOF_BYTES: usize = 32;
pub const VOICE_MOVE_PROOF_TEXT_BYTES: usize = VOICE_MOVE_PROOF_BYTES.div_ceil(3) * 4 - 1;

type HmacSha256 = Hmac<Sha256>;

wire_enum!(MigrateClaimKind {
    Join => "join",
    Move => "move",
    Rescue => "rescue",
});

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MigrateClaim {
    pub v: u16,
    pub kind: MigrateClaimKind,
    pub conn: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub owner_epoch: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub move_id: Option<String>,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, thiserror::Error)]
pub enum MoveAdmissionRefusal {
    #[error("the token has no move claim")]
    NotAMoveToken,
    #[error("the Identify move does not match the token claim")]
    ClaimMismatch,
    #[error("the token connection does not match the claim")]
    ConnectionMismatch,
    #[error("the token owner epoch does not match the imported peer")]
    OwnerEpochMismatch,
    #[error("the move proof does not verify")]
    Proof,
}

impl MigrateClaim {
    pub fn from_value(value: &Value) -> Result<Self, MigrateWireError> {
        if let Some(version) = value.get("v").and_then(Value::as_u64)
            && version != u64::from(VOICE_MIGRATE_CLAIM_VERSION)
        {
            return Err(MigrateWireError::Version(version));
        }
        let claim: Self =
            serde_json::from_value(value.clone()).map_err(MigrateWireError::malformed)?;
        claim.validate()?;
        Ok(claim)
    }

    pub fn to_value(&self) -> Value {
        serde_json::to_value(self).expect("a migrate claim always serialises")
    }

    pub fn validate(&self) -> Result<(), MigrateWireError> {
        if self.v != VOICE_MIGRATE_CLAIM_VERSION {
            return Err(MigrateWireError::Version(u64::from(self.v)));
        }
        check(voice_migrate_conn_valid(&self.conn), "conn")?;
        match self.kind {
            MigrateClaimKind::Join => {
                check(self.move_id.is_none(), "move_id")?;
                check(self.owner_epoch.is_none(), "owner_epoch")?;
            }
            MigrateClaimKind::Move | MigrateClaimKind::Rescue => {
                check(
                    self.move_id.as_deref().is_some_and(voice_migrate_id_valid),
                    "move_id",
                )?;
                check(self.owner_epoch.is_some(), "owner_epoch")?;
            }
        }
        let size = serde_json::to_vec(self)
            .expect("a migrate claim always serialises")
            .len();
        if size > VOICE_MIGRATE_CLAIM_BYTES_MAX {
            return Err(MigrateWireError::TooLarge(size));
        }
        Ok(())
    }

    pub const fn is_move(&self) -> bool {
        !matches!(self.kind, MigrateClaimKind::Join)
    }

    pub fn admits(
        &self,
        token_conn: &str,
        identify: Option<&IdentifyMove>,
        imported: Option<ImportedMover<'_>>,
    ) -> Result<(), MoveAdmissionRefusal> {
        if self.conn != token_conn {
            return Err(MoveAdmissionRefusal::ConnectionMismatch);
        }
        let Some(identify) = identify else {
            return if self.is_move() {
                Err(MoveAdmissionRefusal::ClaimMismatch)
            } else {
                Ok(())
            };
        };
        if !self.is_move() {
            return Err(MoveAdmissionRefusal::NotAMoveToken);
        }
        let kind_matches = identify.kind.claim_kind() == self.kind;
        if !kind_matches || self.move_id.as_deref() != Some(identify.move_id.as_str()) {
            return Err(MoveAdmissionRefusal::ClaimMismatch);
        }
        let Some(imported) = imported else {
            return Err(MoveAdmissionRefusal::Proof);
        };
        if self.owner_epoch != Some(imported.owner_epoch) {
            return Err(MoveAdmissionRefusal::OwnerEpochMismatch);
        }
        if imported.seed.verify(&identify.move_id, &identify.proof) {
            Ok(())
        } else {
            Err(MoveAdmissionRefusal::Proof)
        }
    }
}

#[derive(Clone, Copy, Debug)]
pub struct ImportedMover<'a> {
    pub owner_epoch: u64,
    pub seed: &'a MoveProofSeed,
}

#[derive(Clone)]
pub struct MoveProofSeed([u8; VOICE_MOVE_PROOF_SEED_BYTES]);

impl PartialEq for MoveProofSeed {
    fn eq(&self, other: &Self) -> bool {
        self.0.ct_eq(&other.0).into()
    }
}

impl Eq for MoveProofSeed {}

impl Serialize for MoveProofSeed {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        crate::link::bytes_field::fixed::serialize(&self.0, serializer)
    }
}

impl<'de> Deserialize<'de> for MoveProofSeed {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        crate::link::bytes_field::fixed::deserialize(deserializer).map(Self)
    }
}

impl Drop for MoveProofSeed {
    fn drop(&mut self) {
        self.0.zeroize();
    }
}

impl std::fmt::Debug for MoveProofSeed {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("MoveProofSeed(..)")
    }
}

impl MoveProofSeed {
    pub fn derive(resume_credential: &[u8]) -> Self {
        let mut seed = [0u8; VOICE_MOVE_PROOF_SEED_BYTES];
        Hkdf::<Sha256>::new(None, resume_credential)
            .expand(VOICE_MOVE_PROOF_INFO, &mut seed)
            .expect("32 bytes is a valid HKDF-SHA256 output length");
        Self(seed)
    }

    pub const fn from_bytes(bytes: [u8; VOICE_MOVE_PROOF_SEED_BYTES]) -> Self {
        Self(bytes)
    }

    pub const fn as_bytes(&self) -> &[u8; VOICE_MOVE_PROOF_SEED_BYTES] {
        &self.0
    }

    fn mac(&self, move_id: &str) -> HmacSha256 {
        let mut mac = HmacSha256::new_from_slice(&self.0).expect("HMAC takes any key length");
        mac.update(move_id.as_bytes());
        mac
    }

    pub fn proof(&self, move_id: &str) -> String {
        URL_SAFE_NO_PAD.encode(self.mac(move_id).finalize().into_bytes())
    }

    pub fn verify(&self, move_id: &str, proof: &str) -> bool {
        let Ok(bytes) = URL_SAFE_NO_PAD.decode(proof) else {
            return false;
        };
        bytes.len() == VOICE_MOVE_PROOF_BYTES && self.mac(move_id).verify_slice(&bytes).is_ok()
    }
}
