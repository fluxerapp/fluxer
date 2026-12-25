// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::collections::btree_map::Entry;
use std::rc::Rc;

use fluxer_voice_dave::sys::ffi::{DAVECodec, DAVEMediaType};
use fluxer_voice_dave::sys::safe::{
    CODEC_AV1, CODEC_H264, CODEC_H265, CODEC_OPUS, CODEC_VP8, CODEC_VP9, Decryptor, Encryptor,
    KeyRatchet, MEDIA_TYPE_AUDIO, MEDIA_TYPE_VIDEO, OutboundLane, RosterEntry, Session,
    SignatureKey, max_supported_protocol_version, processed_frame_len,
};
use zeroize::Zeroizing;

use super::{
    CipherUpdate, CipherUpdateSink, CommitOutcome, DaveBackend, DaveBackendFactory, DaveCipher,
    DaveCodec, DaveGroup, DaveGroupHost, DaveHostThread, DaveRemoteCipher, IdentityHandle,
    KeyRatchetSecret, MediaKind,
};
use crate::session::ROSTER_CONNECTIONS_MAX;

const MLS_MEMBERS_MAX: usize = ROSTER_CONNECTIONS_MAX + 1;

pub struct NativeDaveFactory {
    identity: IdentityHandle,
    key: Rc<SignatureKey>,
}

impl NativeDaveFactory {
    #[must_use]
    pub fn new(identity: IdentityHandle, key: SignatureKey) -> Self {
        Self {
            identity,
            key: Rc::new(key),
        }
    }

    #[must_use]
    pub fn ephemeral(identity: IdentityHandle) -> Option<Self> {
        let key = SignatureKey::generate(max_supported_protocol_version())?;
        Some(Self::new(identity, key))
    }

    #[must_use]
    pub fn public_key(&self) -> Option<Vec<u8>> {
        self.key.public_key()
    }
}

impl DaveBackendFactory for NativeDaveFactory {
    fn create(&mut self) -> Option<Box<dyn DaveBackend>> {
        let backend = NativeDaveBackend {
            mls: NativeMls::new(self.identity, Rc::clone(&self.key))?,
            cipher: NativeCipher::default(),
        };
        Some(Box::new(backend))
    }

    fn spawn_host(
        &mut self,
        self_user_id: u64,
        wake: Box<dyn Fn() + Send>,
    ) -> Option<(DaveHostThread, Box<dyn DaveRemoteCipher>)> {
        let identity = self.identity;
        let private_key = self.key.export().map(Zeroizing::new);
        let build = move || {
            let key = SignatureKey::import(max_supported_protocol_version(), &private_key?)?;
            let updates = CipherUpdateSink::default();
            let backend = HostedNativeMls {
                mls: NativeMls::new(identity, Rc::new(key))?,
                updates: updates.clone(),
            };
            let group = DaveGroup::new(self_user_id, identity, Box::new(backend));
            Some(DaveGroupHost::new(group, updates))
        };
        let host = DaveHostThread::spawn(build, wake);
        Some((host, Box::new(NativeRemoteCipher::default())))
    }
}

struct NativeMls {
    identity: IdentityHandle,
    key: Rc<SignatureKey>,
    session: Session,
    roster: BTreeMap<u64, Vec<u8>>,
}

impl NativeMls {
    fn new(identity: IdentityHandle, key: Rc<SignatureKey>) -> Option<Self> {
        Some(Self {
            identity,
            key,
            session: Session::new()?,
            roster: BTreeMap::new(),
        })
    }

    fn merge_roster(&mut self, entries: Vec<RosterEntry>) -> bool {
        if entries.len() > MLS_MEMBERS_MAX {
            return false;
        }
        for entry in entries {
            if entry.identity.is_empty() {
                self.roster.remove(&entry.user_id);
            } else {
                self.roster.insert(entry.user_id, entry.identity);
            }
        }
        self.roster.len() <= MLS_MEMBERS_MAX
    }

    fn members(&self) -> Vec<u64> {
        self.roster.keys().copied().collect()
    }

    fn init(
        &mut self,
        version: u16,
        group_id: u64,
        self_user_id: &str,
        identity: IdentityHandle,
    ) -> bool {
        if identity != self.identity {
            return false;
        }
        self.roster.clear();
        self.session
            .init_with_key(version, group_id, self_user_id, &self.key)
    }

    fn process_proposals(&mut self, proposals: &[u8], roster: &[u64], out: &mut Vec<u8>) -> bool {
        let Some(commit_welcome) = self
            .session
            .process_proposals(proposals, &user_id_strings(roster))
        else {
            return false;
        };
        out.extend_from_slice(&commit_welcome);
        true
    }

    fn process_commit(&mut self, commit: &[u8]) -> CommitOutcome {
        let Some(result) = self.session.process_commit(commit) else {
            return CommitOutcome::Failed;
        };
        if result.is_ignored() {
            return CommitOutcome::Ignored;
        }
        if result.is_failed() {
            return CommitOutcome::Failed;
        }
        let Some(entries) = result.roster() else {
            return CommitOutcome::Failed;
        };
        if self.merge_roster(entries) {
            CommitOutcome::Applied
        } else {
            CommitOutcome::Failed
        }
    }

    fn process_welcome(&mut self, welcome: &[u8], roster: &[u64]) -> bool {
        let Some(result) = self
            .session
            .process_welcome(welcome, &user_id_strings(roster))
        else {
            return false;
        };
        let Some(entries) = result.roster() else {
            return false;
        };
        self.roster.clear();
        self.merge_roster(entries)
    }

    fn key_package(&mut self, out: &mut Vec<u8>) -> bool {
        let Some(key_package) = self.session.marshalled_key_package() else {
            return false;
        };
        out.extend_from_slice(&key_package);
        true
    }

    fn epoch_authenticator(&self, out: &mut Vec<u8>) -> bool {
        let Some(authenticator) = self.session.last_epoch_authenticator() else {
            return false;
        };
        out.extend_from_slice(&authenticator);
        true
    }

    fn stream_preview_secret(&self, out: &mut Vec<u8>) -> bool {
        let Some(export) = self.session.stream_preview_secret() else {
            return false;
        };
        out.extend_from_slice(&export);
        true
    }

    fn peer_public_key(&self, user_id: u64, out: &mut Vec<u8>) -> bool {
        let Some(public_key) = self.roster.get(&user_id) else {
            return false;
        };
        out.extend_from_slice(public_key);
        true
    }

    fn send_ratchet(&self, user_id: u64) -> Option<KeyRatchet> {
        self.session.key_ratchet(&user_id.to_string())
    }

    fn recv_ratchet(&self, user_id: u64) -> Option<KeyRatchet> {
        if !self.roster.contains_key(&user_id) {
            return None;
        }
        self.session.key_ratchet(&user_id.to_string())
    }
}

struct SenderDecryptors {
    audio: Decryptor,
    video: Decryptor,
}

impl SenderDecryptors {
    fn try_new() -> Option<Self> {
        Some(Self {
            audio: Decryptor::try_new()?,
            video: Decryptor::try_new()?,
        })
    }

    fn transition_to_key_ratchet(&mut self, ratchet: &KeyRatchet) -> bool {
        let audio = self.audio.transition_to_key_ratchet(ratchet);
        let video = self.video.transition_to_key_ratchet(ratchet);
        audio && video
    }

    fn for_media(&mut self, media: MediaKind) -> &mut Decryptor {
        match media {
            MediaKind::Audio => &mut self.audio,
            MediaKind::Video => &mut self.video,
        }
    }
}

#[derive(Default)]
struct NativeCipher {
    encryptor: Option<Encryptor>,
    decryptors: BTreeMap<u64, SenderDecryptors>,
}

impl NativeCipher {
    fn set_send_ratchet(&mut self, ratchet: &KeyRatchet) -> bool {
        if self.encryptor.is_none() {
            self.encryptor = Encryptor::try_new();
        }
        self.encryptor
            .as_mut()
            .is_some_and(|encryptor| encryptor.set_key_ratchet(ratchet))
    }

    fn transition_recv(&mut self, user_id: u64, ratchet: &KeyRatchet) -> bool {
        let decryptor = match self.decryptors.entry(user_id) {
            Entry::Occupied(entry) => entry.into_mut(),
            Entry::Vacant(entry) => {
                let Some(decryptor) = SenderDecryptors::try_new() else {
                    return false;
                };
                entry.insert(decryptor)
            }
        };
        decryptor.transition_to_key_ratchet(ratchet)
    }

    fn retain_senders(&mut self, members: &[u64]) {
        let mut members = members.to_vec();
        members.sort_unstable();
        self.decryptors
            .retain(|user_id, _| members.binary_search(user_id).is_ok());
    }
}

pub struct NativeDaveBackend {
    mls: NativeMls,
    cipher: NativeCipher,
}

fn ffi_codec(codec: DaveCodec) -> DAVECodec {
    match codec {
        DaveCodec::Opus => CODEC_OPUS,
        DaveCodec::Vp8 => CODEC_VP8,
        DaveCodec::Vp9 => CODEC_VP9,
        DaveCodec::H264 => CODEC_H264,
        DaveCodec::H265 => CODEC_H265,
        DaveCodec::Av1 => CODEC_AV1,
    }
}

fn ffi_media(media: MediaKind) -> DAVEMediaType {
    match media {
        MediaKind::Audio => MEDIA_TYPE_AUDIO,
        MediaKind::Video => MEDIA_TYPE_VIDEO,
    }
}

fn lane(media: MediaKind) -> OutboundLane {
    match media {
        MediaKind::Audio => OutboundLane::Microphone,
        MediaKind::Video => OutboundLane::CameraVideo,
    }
}

fn user_id_strings(user_ids: &[u64]) -> Vec<String> {
    user_ids.iter().map(u64::to_string).collect()
}

impl DaveBackend for NativeDaveBackend {
    fn protocol_version(&self) -> u16 {
        max_supported_protocol_version()
    }

    fn init(
        &mut self,
        version: u16,
        group_id: u64,
        self_user_id: &str,
        identity: IdentityHandle,
    ) -> bool {
        self.mls.init(version, group_id, self_user_id, identity)
    }

    fn set_external_sender(&mut self, package: &[u8]) {
        self.mls.session.set_external_sender(package);
    }

    fn process_proposals(&mut self, proposals: &[u8], roster: &[u64], out: &mut Vec<u8>) -> bool {
        self.mls.process_proposals(proposals, roster, out)
    }

    fn process_commit(&mut self, commit: &[u8]) -> CommitOutcome {
        let outcome = self.mls.process_commit(commit);
        if outcome == CommitOutcome::Applied {
            self.cipher.retain_senders(&self.mls.members());
        }
        outcome
    }

    fn process_welcome(&mut self, welcome: &[u8], roster: &[u64]) -> bool {
        let joined = self.mls.process_welcome(welcome, roster);
        if joined {
            self.cipher.retain_senders(&self.mls.members());
        }
        joined
    }

    fn key_package(&mut self, out: &mut Vec<u8>) -> bool {
        self.mls.key_package(out)
    }

    fn epoch_authenticator(&self, out: &mut Vec<u8>) -> bool {
        self.mls.epoch_authenticator(out)
    }

    fn stream_preview_secret(&self, out: &mut Vec<u8>) -> bool {
        self.mls.stream_preview_secret(out)
    }

    fn peer_public_key(&self, user_id: u64, out: &mut Vec<u8>) -> bool {
        self.mls.peer_public_key(user_id, out)
    }

    fn members(&self, out: &mut Vec<u64>) {
        out.extend(self.mls.roster.keys());
    }

    fn apply_send_ratchet(&mut self, user_id: u64) -> bool {
        self.mls
            .send_ratchet(user_id)
            .is_some_and(|ratchet| self.cipher.set_send_ratchet(&ratchet))
    }

    fn apply_recv_ratchet(&mut self, user_id: u64, _transition_id: u16) -> bool {
        self.mls
            .recv_ratchet(user_id)
            .is_some_and(|ratchet| self.cipher.transition_recv(user_id, &ratchet))
    }
}

impl DaveCipher for NativeDaveBackend {
    fn assign_ssrc_codec(&mut self, _ssrc: u32, _codec: DaveCodec) {}

    fn encrypt(
        &mut self,
        media: MediaKind,
        ssrc: u32,
        codec: DaveCodec,
        frame: &[u8],
        out: &mut Vec<u8>,
    ) -> bool {
        self.cipher.encrypt(media, ssrc, codec, frame, out)
    }

    fn decrypt(&mut self, user_id: u64, media: MediaKind, frame: &[u8], out: &mut Vec<u8>) -> bool {
        self.cipher.decrypt(user_id, media, frame, out)
    }
}

struct HostedNativeMls {
    mls: NativeMls,
    updates: CipherUpdateSink,
}

impl HostedNativeMls {
    fn retain_members(&self) {
        self.updates.push(CipherUpdate::Retain(self.mls.members()));
    }
}

fn handed_on(ratchet: &KeyRatchet) -> Option<KeyRatchetSecret> {
    let (cipher_suite, base_secret) = ratchet.export()?;
    Some(KeyRatchetSecret {
        cipher_suite,
        base_secret,
    })
}

impl DaveBackend for HostedNativeMls {
    fn protocol_version(&self) -> u16 {
        max_supported_protocol_version()
    }

    fn init(
        &mut self,
        version: u16,
        group_id: u64,
        self_user_id: &str,
        identity: IdentityHandle,
    ) -> bool {
        self.mls.init(version, group_id, self_user_id, identity)
    }

    fn set_external_sender(&mut self, package: &[u8]) {
        self.mls.session.set_external_sender(package);
    }

    fn process_proposals(&mut self, proposals: &[u8], roster: &[u64], out: &mut Vec<u8>) -> bool {
        self.mls.process_proposals(proposals, roster, out)
    }

    fn process_commit(&mut self, commit: &[u8]) -> CommitOutcome {
        let outcome = self.mls.process_commit(commit);
        if outcome == CommitOutcome::Applied {
            self.retain_members();
        }
        outcome
    }

    fn process_welcome(&mut self, welcome: &[u8], roster: &[u64]) -> bool {
        let joined = self.mls.process_welcome(welcome, roster);
        if joined {
            self.retain_members();
        }
        joined
    }

    fn key_package(&mut self, out: &mut Vec<u8>) -> bool {
        self.mls.key_package(out)
    }

    fn epoch_authenticator(&self, out: &mut Vec<u8>) -> bool {
        self.mls.epoch_authenticator(out)
    }

    fn stream_preview_secret(&self, out: &mut Vec<u8>) -> bool {
        self.mls.stream_preview_secret(out)
    }

    fn peer_public_key(&self, user_id: u64, out: &mut Vec<u8>) -> bool {
        self.mls.peer_public_key(user_id, out)
    }

    fn members(&self, out: &mut Vec<u64>) {
        out.extend(self.mls.roster.keys());
    }

    fn apply_send_ratchet(&mut self, user_id: u64) -> bool {
        let Some(ratchet) = self.mls.send_ratchet(user_id).as_ref().and_then(handed_on) else {
            return false;
        };
        self.updates.push(CipherUpdate::Send(ratchet));
        true
    }

    fn apply_recv_ratchet(&mut self, user_id: u64, transition_id: u16) -> bool {
        let Some(ratchet) = self.mls.recv_ratchet(user_id).as_ref().and_then(handed_on) else {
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

impl DaveCipher for HostedNativeMls {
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

#[derive(Default)]
pub struct NativeRemoteCipher {
    cipher: NativeCipher,
}

impl DaveRemoteCipher for NativeRemoteCipher {
    fn set_send_ratchet(&mut self, ratchet: &KeyRatchetSecret) -> bool {
        KeyRatchet::from_cipher_suite(ratchet.cipher_suite, &ratchet.base_secret)
            .is_some_and(|ratchet| self.cipher.set_send_ratchet(&ratchet))
    }

    fn transition_recv(&mut self, user_id: u64, _transition_id: u16, ratchet: &KeyRatchetSecret) {
        if let Some(ratchet) =
            KeyRatchet::from_cipher_suite(ratchet.cipher_suite, &ratchet.base_secret)
        {
            let _refused_ratchet_leaves_frames_unopened =
                self.cipher.transition_recv(user_id, &ratchet);
        }
    }

    fn retain_senders(&mut self, members: &[u64]) {
        self.cipher.retain_senders(members);
    }
}

impl DaveCipher for NativeRemoteCipher {
    fn assign_ssrc_codec(&mut self, _ssrc: u32, _codec: DaveCodec) {}

    fn encrypt(
        &mut self,
        media: MediaKind,
        ssrc: u32,
        codec: DaveCodec,
        frame: &[u8],
        out: &mut Vec<u8>,
    ) -> bool {
        self.cipher.encrypt(media, ssrc, codec, frame, out)
    }

    fn decrypt(&mut self, user_id: u64, media: MediaKind, frame: &[u8], out: &mut Vec<u8>) -> bool {
        self.cipher.decrypt(user_id, media, frame, out)
    }
}

impl NativeCipher {
    fn encrypt(
        &mut self,
        media: MediaKind,
        ssrc: u32,
        codec: DaveCodec,
        frame: &[u8],
        out: &mut Vec<u8>,
    ) -> bool {
        let Some(encryptor) = self.encryptor.as_mut() else {
            return false;
        };
        let codec = ffi_codec(codec);
        let processed = processed_frame_len(codec, frame);
        let Some(capacity) = encryptor.max_ciphertext_byte_size(ffi_media(media), processed) else {
            return false;
        };
        let capacity = capacity.max(frame.len());
        out.clear();
        if out.try_reserve_exact(capacity).is_err() {
            return false;
        }
        let Ok(written) = encryptor.encrypt_into(
            lane(media),
            codec,
            ssrc,
            processed,
            frame,
            out.spare_capacity_mut(),
        ) else {
            return false;
        };
        assert!(written <= out.capacity());
        unsafe { out.set_len(written) };
        true
    }

    fn decrypt(&mut self, user_id: u64, media: MediaKind, frame: &[u8], out: &mut Vec<u8>) -> bool {
        let Some(decryptor) = self
            .decryptors
            .get_mut(&user_id)
            .map(|decryptors| decryptors.for_media(media))
        else {
            return false;
        };
        out.clear();
        if out.try_reserve_exact(frame.len()).is_err() {
            return false;
        }
        let Ok(written) = decryptor.decrypt_into(ffi_media(media), frame, out.spare_capacity_mut())
        else {
            return false;
        };
        assert!(written <= out.capacity());
        unsafe { out.set_len(written) };
        true
    }
}
