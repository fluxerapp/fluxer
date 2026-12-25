// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::dave::{
    CipherUpdate, CipherUpdateSink, DaveRemoteCipher, KEY_RATCHET_SECRET_BYTES, KeyRatchetSecret,
};
use fluxer_voice_client_core::{
    CommitOutcome, DaveBackend, DaveCipher, DaveCodec, IdentityHandle, MediaKind,
};
use fluxer_voice_protocol::media_contract::VOICE_VIDEO_PROTECTION_OVERHEAD_BYTES_MAX;
use js_sys::Uint8Array;
use wasm_bindgen::prelude::*;
use zeroize::Zeroizing;

#[wasm_bindgen]
extern "C" {
    pub type JsDaveMls;

    #[wasm_bindgen(method)]
    fn protocol_version(this: &JsDaveMls) -> u16;

    #[wasm_bindgen(method)]
    fn init(
        this: &JsDaveMls,
        version: u16,
        group_id: u64,
        self_user_id: &str,
        identity: u32,
    ) -> bool;

    #[wasm_bindgen(method)]
    fn set_external_sender(this: &JsDaveMls, package: &[u8]) -> bool;

    #[wasm_bindgen(method)]
    fn process_proposals(this: &JsDaveMls, proposals: &[u8], roster: &[u64]) -> Option<Vec<u8>>;

    #[wasm_bindgen(method)]
    fn process_commit(this: &JsDaveMls, commit: &[u8]) -> u8;

    #[wasm_bindgen(method)]
    fn process_welcome(this: &JsDaveMls, welcome: &[u8], roster: &[u64]) -> bool;

    #[wasm_bindgen(method)]
    fn key_package(this: &JsDaveMls) -> Option<Vec<u8>>;

    #[wasm_bindgen(method)]
    fn epoch_authenticator(this: &JsDaveMls) -> Option<Vec<u8>>;

    #[wasm_bindgen(method)]
    fn stream_preview_secret(this: &JsDaveMls) -> Option<Vec<u8>>;

    #[wasm_bindgen(method)]
    fn peer_public_key(this: &JsDaveMls, user_id: u64) -> Option<Vec<u8>>;

    #[wasm_bindgen(method)]
    fn key_ratchet(this: &JsDaveMls, user_id: u64) -> Option<Vec<u8>>;

    #[wasm_bindgen(method)]
    fn members(this: &JsDaveMls) -> Vec<u64>;

    #[wasm_bindgen(method, catch)]
    fn free(this: &JsDaveMls) -> Result<(), JsValue>;

    pub type JsDaveCipher;

    #[wasm_bindgen(method)]
    fn set_send_ratchet(this: &JsDaveCipher, cipher_suite: u16, base_secret: &[u8]) -> bool;

    #[wasm_bindgen(method)]
    fn transition_recv(
        this: &JsDaveCipher,
        user_id: u64,
        transition_id: u16,
        cipher_suite: u16,
        base_secret: &[u8],
    );

    #[wasm_bindgen(method)]
    fn retain_senders(this: &JsDaveCipher, members: &[u64]);

    #[wasm_bindgen(method)]
    fn assign_ssrc_codec(this: &JsDaveCipher, ssrc: u32, codec: u8) -> bool;

    #[wasm_bindgen(method)]
    fn encrypt(
        this: &JsDaveCipher,
        media: u8,
        ssrc: u32,
        codec: u8,
        frame: &[u8],
        out: &Uint8Array,
    ) -> i32;

    #[wasm_bindgen(method)]
    fn decrypt(this: &JsDaveCipher, user_id: u64, media: u8, frame: &[u8], out: &Uint8Array)
    -> i32;

    #[wasm_bindgen(method, catch)]
    fn free(this: &JsDaveCipher) -> Result<(), JsValue>;
}

pub(crate) const COMMIT_APPLIED: u8 = 0;
pub(crate) const COMMIT_IGNORED: u8 = 1;

pub(crate) const fn codec_id(codec: DaveCodec) -> u8 {
    match codec {
        DaveCodec::Opus => 1,
        DaveCodec::Vp8 => 2,
        DaveCodec::Vp9 => 3,
        DaveCodec::H264 => 4,
        DaveCodec::H265 => 5,
        DaveCodec::Av1 => 6,
    }
}

pub(crate) const fn media_id(media: MediaKind) -> u8 {
    match media {
        MediaKind::Audio => 0,
        MediaKind::Video => 1,
    }
}

pub(crate) const fn commit_outcome(code: u8) -> CommitOutcome {
    match code {
        COMMIT_APPLIED => CommitOutcome::Applied,
        COMMIT_IGNORED => CommitOutcome::Ignored,
        _ => CommitOutcome::Failed,
    }
}

#[derive(Debug, PartialEq, Eq)]
enum Written {
    Bytes,
    Needs(usize),
    Failed,
}

fn write_tail(out: &mut Vec<u8>, reserve: usize, write: impl FnOnce(&mut [u8]) -> i32) -> Written {
    let start = out.len();
    if out.try_reserve(reserve).is_err() {
        return Written::Failed;
    }
    out.resize(start + reserve, 0);
    let code = write(&mut out[start..]);
    match usize::try_from(code) {
        Ok(written) if written > 0 && written <= reserve => {
            out.truncate(start + written);
            Written::Bytes
        }
        Ok(_) => {
            out.truncate(start);
            Written::Failed
        }
        Err(_) => {
            out.truncate(start);
            Written::Needs(code.unsigned_abs() as usize)
        }
    }
}

fn transform_into(
    out: &mut Vec<u8>,
    reserve: usize,
    mut write: impl FnMut(&mut [u8]) -> i32,
) -> bool {
    match write_tail(out, reserve, &mut write) {
        Written::Bytes => true,
        Written::Failed => false,
        Written::Needs(needed) => write_tail(out, needed, write) == Written::Bytes,
    }
}

fn js_view(write: impl Fn(&Uint8Array) -> i32) -> impl FnMut(&mut [u8]) -> i32 {
    move |tail| {
        let view = unsafe { Uint8Array::view_mut_raw(tail.as_mut_ptr(), tail.len()) };
        write(&view)
    }
}

fn fill(out: &mut Vec<u8>, bytes: Option<Vec<u8>>) -> bool {
    match bytes {
        Some(bytes) => {
            out.extend_from_slice(&bytes);
            true
        }
        None => false,
    }
}

pub(crate) fn key_ratchet_from_js(bytes: Zeroizing<Vec<u8>>) -> Option<KeyRatchetSecret> {
    if bytes.len() != 2 + KEY_RATCHET_SECRET_BYTES {
        return None;
    }
    Some(KeyRatchetSecret {
        cipher_suite: u16::from_le_bytes([bytes[0], bytes[1]]),
        base_secret: Zeroizing::new(bytes[2..].to_vec()),
    })
}

pub(crate) struct WebDaveMls {
    js: JsDaveMls,
    updates: CipherUpdateSink,
}

impl WebDaveMls {
    pub(crate) fn new(js: JsDaveMls, updates: CipherUpdateSink) -> Self {
        Self { js, updates }
    }

    fn key_ratchet(&self, user_id: u64) -> Option<KeyRatchetSecret> {
        key_ratchet_from_js(Zeroizing::new(self.js.key_ratchet(user_id)?))
    }

    fn retain_members(&self) {
        self.updates.push(CipherUpdate::Retain(self.js.members()));
    }
}

impl Drop for WebDaveMls {
    fn drop(&mut self) {
        let _released = self.js.free();
    }
}

impl DaveBackend for WebDaveMls {
    fn protocol_version(&self) -> u16 {
        self.js.protocol_version()
    }

    fn init(
        &mut self,
        version: u16,
        group_id: u64,
        self_user_id: &str,
        identity: IdentityHandle,
    ) -> bool {
        self.js.init(version, group_id, self_user_id, identity.0)
    }

    fn set_external_sender(&mut self, package: &[u8]) {
        self.js.set_external_sender(package);
    }

    fn process_proposals(&mut self, proposals: &[u8], roster: &[u64], out: &mut Vec<u8>) -> bool {
        fill(out, self.js.process_proposals(proposals, roster))
    }

    fn process_commit(&mut self, commit: &[u8]) -> CommitOutcome {
        let outcome = commit_outcome(self.js.process_commit(commit));
        if outcome == CommitOutcome::Applied {
            self.retain_members();
        }
        outcome
    }

    fn process_welcome(&mut self, welcome: &[u8], roster: &[u64]) -> bool {
        let joined = self.js.process_welcome(welcome, roster);
        if joined {
            self.retain_members();
        }
        joined
    }

    fn key_package(&mut self, out: &mut Vec<u8>) -> bool {
        fill(out, self.js.key_package())
    }

    fn epoch_authenticator(&self, out: &mut Vec<u8>) -> bool {
        fill(out, self.js.epoch_authenticator())
    }

    fn stream_preview_secret(&self, out: &mut Vec<u8>) -> bool {
        let export = self.js.stream_preview_secret().map(Zeroizing::new);
        match export {
            Some(export) => {
                out.extend_from_slice(&export);
                true
            }
            None => false,
        }
    }

    fn peer_public_key(&self, user_id: u64, out: &mut Vec<u8>) -> bool {
        fill(out, self.js.peer_public_key(user_id))
    }

    fn members(&self, out: &mut Vec<u64>) {
        out.extend(self.js.members());
    }

    fn apply_send_ratchet(&mut self, user_id: u64) -> bool {
        let Some(ratchet) = self.key_ratchet(user_id) else {
            return false;
        };
        self.updates.push(CipherUpdate::Send(ratchet));
        true
    }

    fn apply_recv_ratchet(&mut self, user_id: u64, transition_id: u16) -> bool {
        let Some(ratchet) = self.key_ratchet(user_id) else {
            return false;
        };
        self.updates.push(CipherUpdate::Recv {
            user_id,
            transition_id,
            ratchet,
        });
        true
    }
}

impl DaveCipher for WebDaveMls {
    fn assign_ssrc_codec(&mut self, _ssrc: u32, _codec: DaveCodec) {}

    fn encrypt(
        &mut self,
        _media: MediaKind,
        _ssrc: u32,
        _codec: DaveCodec,
        _frame: &[u8],
        _out: &mut Vec<u8>,
    ) -> bool {
        false
    }

    fn decrypt(
        &mut self,
        _user_id: u64,
        _media: MediaKind,
        _frame: &[u8],
        _out: &mut Vec<u8>,
    ) -> bool {
        false
    }
}

pub(crate) struct WebDaveCipher {
    js: JsDaveCipher,
}

impl WebDaveCipher {
    pub(crate) fn new(js: JsDaveCipher) -> Self {
        Self { js }
    }
}

impl Drop for WebDaveCipher {
    fn drop(&mut self) {
        let _released = self.js.free();
    }
}

impl DaveCipher for WebDaveCipher {
    fn assign_ssrc_codec(&mut self, ssrc: u32, codec: DaveCodec) {
        self.js.assign_ssrc_codec(ssrc, codec_id(codec));
    }

    fn encrypt(
        &mut self,
        media: MediaKind,
        ssrc: u32,
        codec: DaveCodec,
        frame: &[u8],
        out: &mut Vec<u8>,
    ) -> bool {
        let (media, codec) = (media_id(media), codec_id(codec));
        transform_into(
            out,
            frame.len() + VOICE_VIDEO_PROTECTION_OVERHEAD_BYTES_MAX,
            js_view(|view| self.js.encrypt(media, ssrc, codec, frame, view)),
        )
    }

    fn decrypt(&mut self, user_id: u64, media: MediaKind, frame: &[u8], out: &mut Vec<u8>) -> bool {
        let media = media_id(media);
        transform_into(
            out,
            frame.len(),
            js_view(|view| self.js.decrypt(user_id, media, frame, view)),
        )
    }
}

impl DaveRemoteCipher for WebDaveCipher {
    fn set_send_ratchet(&mut self, ratchet: &KeyRatchetSecret) -> bool {
        self.js
            .set_send_ratchet(ratchet.cipher_suite, &ratchet.base_secret)
    }

    fn transition_recv(&mut self, user_id: u64, transition_id: u16, ratchet: &KeyRatchetSecret) {
        self.js.transition_recv(
            user_id,
            transition_id,
            ratchet.cipher_suite,
            &ratchet.base_secret,
        );
    }

    fn retain_senders(&mut self, members: &[u64]) {
        self.js.retain_senders(members);
    }
}
