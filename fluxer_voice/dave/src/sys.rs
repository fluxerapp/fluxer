// SPDX-License-Identifier: AGPL-3.0-or-later

#[allow(non_upper_case_globals, non_camel_case_types, non_snake_case)]
pub mod ffi {
    include!(concat!(env!("OUT_DIR"), "/bindings.rs"));
}

pub mod safe {
    use super::ffi;
    use std::ffi::CString;
    use std::mem::MaybeUninit;
    use std::os::raw::{c_char, c_int, c_void};
    use std::panic::{AssertUnwindSafe, catch_unwind};
    use std::ptr;
    use std::sync::OnceLock;

    use zeroize::{Zeroize, Zeroizing};

    pub const CODEC_OPUS: ffi::DAVECodec = ffi::DAVE_CODEC_OPUS;
    pub const CODEC_VP8: ffi::DAVECodec = ffi::DAVE_CODEC_VP8;
    pub const CODEC_VP9: ffi::DAVECodec = ffi::DAVE_CODEC_VP9;
    pub const CODEC_H264: ffi::DAVECodec = ffi::DAVE_CODEC_H264;
    pub const CODEC_H265: ffi::DAVECodec = ffi::DAVE_CODEC_H265;
    pub const CODEC_AV1: ffi::DAVECodec = ffi::DAVE_CODEC_AV1;

    pub const MEDIA_TYPE_AUDIO: ffi::DAVEMediaType = ffi::DAVE_MEDIA_TYPE_AUDIO;
    pub const MEDIA_TYPE_VIDEO: ffi::DAVEMediaType = ffi::DAVE_MEDIA_TYPE_VIDEO;

    pub const DAVE_LOG_FILE_MAX_BYTES: usize = 512;
    pub const DAVE_LOG_MESSAGE_MAX_BYTES: usize = 4096;
    pub const DAVE_MLS_INPUT_BYTES_MAX: usize = ffi::DAVE_EXT_MLS_INPUT_BYTES_MAX as usize;
    pub const PROPOSAL_SETS_MAX: usize = ffi::DAVE_EXT_PROPOSAL_SETS_MAX as usize;
    pub const DAVE_MLS_TRANSITION_INPUT_BYTES_MAX: usize =
        ffi::DAVE_EXT_MLS_TRANSITION_INPUT_BYTES_MAX as usize;
    const _: () = assert!(DAVE_MLS_INPUT_BYTES_MAX == crate::transition::MLS_INPUT_BYTES_MAX);
    const _: () =
        assert!(DAVE_MLS_TRANSITION_INPUT_BYTES_MAX == crate::transition::MLS_FRAME_BYTES_MAX);
    pub const DAVE_FFI_BUFFER_BYTES_MAX: usize = 16 * 1024 * 1024;
    pub const DAVE_OUTBOUND_AUDIO_FRAME_BYTES_MAX: usize =
        ffi::DAVE_EXT_AUDIO_FRAME_BYTES_MAX as usize;
    pub const DAVE_OUTBOUND_VIDEO_FRAME_BYTES_MAX: usize =
        ffi::DAVE_EXT_VIDEO_FRAME_BYTES_MAX as usize;
    pub const DAVE_PROTECTION_OVERHEAD_BYTES_MAX: usize =
        ffi::DAVE_EXT_PROTECTION_OVERHEAD_BYTES_MAX as usize;
    pub const DAVE_INBOUND_AUDIO_PROTOCOL_FRAME_BYTES_MAX: usize =
        DAVE_OUTBOUND_AUDIO_FRAME_BYTES_MAX + DAVE_PROTECTION_OVERHEAD_BYTES_MAX;
    pub const DAVE_INBOUND_VIDEO_PROTOCOL_FRAME_BYTES_MAX: usize =
        DAVE_OUTBOUND_VIDEO_FRAME_BYTES_MAX + DAVE_PROTECTION_OVERHEAD_BYTES_MAX;
    const _: () = assert!(DAVE_INBOUND_VIDEO_PROTOCOL_FRAME_BYTES_MAX <= DAVE_FFI_BUFFER_BYTES_MAX);
    pub const DAVE_RECOGNIZED_IDS_FFI_BYTES_MAX: usize = DAVE_FFI_BUFFER_BYTES_MAX;
    pub const DAVE_ROSTER_OUTPUT_BYTES_MAX: usize = DAVE_FFI_BUFFER_BYTES_MAX;
    pub const DAVE_ROSTER_IDENTITY_BYTES_MAX: usize = crate::identity::DAVE_PUBLIC_KEY_BYTES;
    pub const DAVE_USER_ID_STRING_BYTES_MAX: usize = 20;
    pub const SIGNATURE_PRIVATE_KEY_BYTES_MAX: usize = crate::identity::DAVE_PRIVATE_KEY_BYTES;
    pub const COMPOSITE_SIGNATURE_PRIVATE_KEY_BYTES: usize =
        crate::identity::DAVE_PRIVATE_KEY_BYTES;
    pub const COMPOSITE_SIGNATURE_BYTES_MAX: usize = crate::identity::DAVE_SELF_SIGNATURE_BYTES_MAX;
    pub const KEY_RATCHET_SECRET_BYTES: usize = ffi::DAVE_EXT_KEY_RATCHET_SECRET_BYTES as usize;
    pub const MLS_REFERENCE_BYTES: usize = 48;
    pub const STREAM_PREVIEW_SECRET_BYTES: usize = 48;
    pub const STREAM_PREVIEW_EXPORT_BYTES: usize = 8 + STREAM_PREVIEW_SECRET_BYTES;
    type DaveLogSink = Box<dyn Fn(DaveLogRecord) + Send + Sync + 'static>;

    static PROCESS_LOG_SINK: OnceLock<DaveLogSink> = OnceLock::new();

    #[derive(Clone, Copy, Debug, Eq, PartialEq)]
    pub struct DaveLogSinkAlreadyInstalledError;

    impl core::fmt::Display for DaveLogSinkAlreadyInstalledError {
        fn fmt(&self, formatter: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
            formatter.write_str("DAVE process log sink is already installed")
        }
    }

    impl std::error::Error for DaveLogSinkAlreadyInstalledError {}

    #[derive(Clone, Copy, Debug, Eq, PartialEq)]
    pub enum DaveLogSeverity {
        Verbose,
        Info,
        Warning,
        Error,
        None,
        Unknown,
    }

    impl DaveLogSeverity {
        pub fn as_str(self) -> &'static str {
            match self {
                Self::Verbose => "verbose",
                Self::Info => "info",
                Self::Warning => "warning",
                Self::Error => "error",
                Self::None => "none",
                Self::Unknown => "unknown",
            }
        }
    }

    pub struct DaveLogRecord {
        pub severity: DaveLogSeverity,
        pub file: String,
        pub line: i32,
        pub message: String,
    }

    pub fn install_process_log_sink<F>(sink: F) -> Result<(), DaveLogSinkAlreadyInstalledError>
    where
        F: Fn(DaveLogRecord) + Send + Sync + 'static,
    {
        PROCESS_LOG_SINK
            .set(Box::new(sink))
            .map_err(|_| DaveLogSinkAlreadyInstalledError)?;
        unsafe { ffi::daveSetLogSinkCallback(Some(dave_log_sink_callback)) };
        Ok(())
    }

    pub fn max_supported_protocol_version() -> u16 {
        unsafe { ffi::daveMaxSupportedProtocolVersion() }
    }

    fn log_severity(severity: ffi::DAVELoggingSeverity) -> DaveLogSeverity {
        match severity {
            ffi::DAVE_LOGGING_SEVERITY_VERBOSE => DaveLogSeverity::Verbose,
            ffi::DAVE_LOGGING_SEVERITY_INFO => DaveLogSeverity::Info,
            ffi::DAVE_LOGGING_SEVERITY_WARNING => DaveLogSeverity::Warning,
            ffi::DAVE_LOGGING_SEVERITY_ERROR => DaveLogSeverity::Error,
            ffi::DAVE_LOGGING_SEVERITY_NONE => DaveLogSeverity::None,
            _ => DaveLogSeverity::Unknown,
        }
    }

    fn truncate_to_char_boundary(value: &mut String, max_bytes: usize) {
        assert!(max_bytes > 0, "DAVE log string cap must be non-zero");
        if value.len() <= max_bytes {
            return;
        }
        let mut end = max_bytes;
        while !value.is_char_boundary(end) {
            end -= 1;
        }
        value.truncate(end);
    }

    fn bounded_c_string_or_empty(value: *const c_char, max_bytes: usize) -> String {
        assert!(max_bytes > 0, "DAVE log string cap must be non-zero");
        if value.is_null() {
            return String::new();
        }
        let mut len = 0usize;
        while len < max_bytes {
            let byte = unsafe { *value.add(len) };
            if byte == 0 {
                break;
            }
            len += 1;
        }
        let bytes = unsafe { std::slice::from_raw_parts(value.cast::<u8>(), len) };
        let mut result = String::from_utf8_lossy(bytes).into_owned();
        truncate_to_char_boundary(&mut result, max_bytes);
        result
    }

    unsafe extern "C" fn dave_log_sink_callback(
        severity: ffi::DAVELoggingSeverity,
        file: *const c_char,
        line: c_int,
        message: *const c_char,
    ) {
        let Some(sink) = PROCESS_LOG_SINK.get() else {
            return;
        };
        let record = DaveLogRecord {
            severity: log_severity(severity),
            file: bounded_c_string_or_empty(file, DAVE_LOG_FILE_MAX_BYTES),
            line,
            message: bounded_c_string_or_empty(message, DAVE_LOG_MESSAGE_MAX_BYTES),
        };
        if catch_unwind(AssertUnwindSafe(|| sink(record))).is_err() {
            std::process::abort();
        }
    }

    fn c_string(value: &str) -> Option<CString> {
        CString::new(value).ok()
    }

    fn recognized_ids(user_ids: &[String]) -> Option<(Vec<CString>, Vec<*const c_char>)> {
        let owned_slots_bytes = user_ids.len().checked_mul(std::mem::size_of::<CString>())?;
        let pointer_slots_bytes = user_ids
            .len()
            .checked_mul(std::mem::size_of::<*const c_char>())?;
        let mut ffi_bytes = owned_slots_bytes.checked_add(pointer_slots_bytes)?;
        if ffi_bytes > DAVE_RECOGNIZED_IDS_FFI_BYTES_MAX {
            return None;
        }
        let mut owned = Vec::new();
        owned.try_reserve_exact(user_ids.len()).ok()?;
        for user_id in user_ids {
            let recognized_id = recognized_id(user_id.as_str())?;
            ffi_bytes = ffi_bytes.checked_add(recognized_id.as_bytes_with_nul().len())?;
            if ffi_bytes > DAVE_RECOGNIZED_IDS_FFI_BYTES_MAX {
                return None;
            }
            owned.push(recognized_id);
        }
        let mut ptrs = Vec::new();
        ptrs.try_reserve_exact(owned.len()).ok()?;
        for recognized_id in &owned {
            ptrs.push(recognized_id.as_ptr());
        }
        Some((owned, ptrs))
    }

    fn recognized_id(user_id: &str) -> Option<CString> {
        if user_id.is_empty() || user_id.len() > DAVE_USER_ID_STRING_BYTES_MAX {
            return None;
        }
        if !user_id.bytes().all(|byte| byte.is_ascii_digit()) {
            return None;
        }
        user_id.parse::<u64>().ok()?;
        c_string(user_id)
    }

    fn process_proposals_raw(
        handle: ffi::DAVESessionHandle,
        proposals: &[u8],
        mut ptrs: Vec<*const c_char>,
    ) -> Option<Vec<u8>> {
        let mut data: *mut u8 = ptr::null_mut();
        let mut len: usize = 0;
        unsafe {
            ffi::daveSessionProcessProposals(
                handle,
                proposals.as_ptr(),
                proposals.len(),
                ptrs.as_mut_ptr(),
                ptrs.len(),
                &mut data,
                &mut len,
            );
        }
        copy_and_free_checked(data, len)
    }

    pub struct Session {
        handle: ffi::DAVESessionHandle,
    }

    unsafe impl Send for Session {}

    impl Session {
        pub fn new() -> Option<Self> {
            let handle = unsafe {
                ffi::daveSessionCreate(ptr::null_mut(), ptr::null(), None, ptr::null_mut())
            };
            if handle.is_null() {
                None
            } else {
                Some(Self { handle })
            }
        }

        pub fn init(&mut self, version: u16, group_id: u64, self_user_id: &str) -> bool {
            let Some(uid) = c_string(self_user_id) else {
                return false;
            };
            unsafe { ffi::daveSessionInit(self.handle, version, group_id, uid.as_ptr()) };
            true
        }

        pub fn init_with_key(
            &mut self,
            version: u16,
            group_id: u64,
            self_user_id: &str,
            key: &SignatureKey,
        ) -> bool {
            if self_user_id.is_empty() {
                return false;
            }
            let Some(uid) = c_string(self_user_id) else {
                return false;
            };
            unsafe {
                ffi::daveExtSessionInitWithKey(
                    self.handle,
                    version,
                    group_id,
                    uid.as_ptr(),
                    key.handle,
                ) == 0
            }
        }

        pub fn set_external_sender(&mut self, package: &[u8]) {
            if package.is_empty() || package.len() > DAVE_MLS_INPUT_BYTES_MAX {
                return;
            }
            unsafe {
                ffi::daveSessionSetExternalSender(self.handle, package.as_ptr(), package.len())
            };
        }

        pub fn process_proposals(
            &mut self,
            proposals: &[u8],
            recognized_user_ids: &[String],
        ) -> Option<Vec<u8>> {
            if proposals.is_empty() || proposals.len() > DAVE_MLS_INPUT_BYTES_MAX {
                return None;
            }
            let recognized = recognized_ids(recognized_user_ids)?;
            process_proposals_raw(self.handle, proposals, recognized.1)
        }

        pub fn process_commit(&mut self, commit: &[u8]) -> Option<CommitResult> {
            if commit.is_empty() || commit.len() > DAVE_MLS_TRANSITION_INPUT_BYTES_MAX {
                return None;
            }
            let handle = unsafe {
                ffi::daveSessionProcessCommit(self.handle, commit.as_ptr(), commit.len())
            };
            if handle.is_null() {
                None
            } else {
                Some(CommitResult { handle })
            }
        }

        pub fn process_welcome(
            &mut self,
            welcome: &[u8],
            recognized_user_ids: &[String],
        ) -> Option<WelcomeResult> {
            if welcome.is_empty() || welcome.len() > DAVE_MLS_TRANSITION_INPUT_BYTES_MAX {
                return None;
            }
            let (_owned, mut ptrs) = recognized_ids(recognized_user_ids)?;
            let handle = unsafe {
                ffi::daveSessionProcessWelcome(
                    self.handle,
                    welcome.as_ptr(),
                    welcome.len(),
                    ptrs.as_mut_ptr(),
                    ptrs.len(),
                )
            };
            if handle.is_null() {
                None
            } else {
                Some(WelcomeResult { handle })
            }
        }

        pub fn marshalled_key_package(&mut self) -> Option<Vec<u8>> {
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            unsafe {
                ffi::daveSessionGetMarshalledKeyPackage(self.handle, &mut data, &mut len);
            }
            copy_and_free_checked(data, len)
        }

        pub fn key_ratchet(&self, user_id: &str) -> Option<KeyRatchet> {
            let uid = c_string(user_id)?;
            let handle = unsafe { ffi::daveSessionGetKeyRatchet(self.handle, uid.as_ptr()) };
            if handle.is_null() {
                None
            } else {
                Some(KeyRatchet { handle })
            }
        }

        pub fn last_epoch_authenticator(&self) -> Option<Vec<u8>> {
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            unsafe {
                ffi::daveSessionGetLastEpochAuthenticator(self.handle, &mut data, &mut len);
            }
            copy_and_free_checked(data, len)
        }

        pub fn stream_preview_secret(&self) -> Option<Zeroizing<Vec<u8>>> {
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            unsafe {
                ffi::daveSessionGetStreamPreviewSecret(self.handle, &mut data, &mut len);
            }
            copy_secret_and_free(data, len, STREAM_PREVIEW_EXPORT_BYTES)
                .filter(|secret| secret.len() == STREAM_PREVIEW_EXPORT_BYTES)
        }
    }

    impl Drop for Session {
        fn drop(&mut self) {
            unsafe { ffi::daveSessionDestroy(self.handle) };
        }
    }

    pub struct SignatureKey {
        handle: ffi::DaveExtSignatureKeyHandle,
    }

    unsafe impl Send for SignatureKey {}

    impl SignatureKey {
        pub fn generate(version: u16) -> Option<Self> {
            let handle = unsafe { ffi::daveExtSignatureKeyCreate(version) };
            if handle.is_null() {
                None
            } else {
                Some(Self { handle })
            }
        }

        pub fn import(version: u16, private_key: &[u8]) -> Option<Self> {
            if private_key.len() != COMPOSITE_SIGNATURE_PRIVATE_KEY_BYTES {
                return None;
            }
            let handle = unsafe {
                ffi::daveExtSignatureKeyImport(version, private_key.as_ptr(), private_key.len())
            };
            if handle.is_null() {
                None
            } else {
                Some(Self { handle })
            }
        }

        pub fn export(&self) -> Option<Vec<u8>> {
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            let code = unsafe { ffi::daveExtSignatureKeyExport(self.handle, &mut data, &mut len) };
            let private_key =
                copy_and_free_checked_with_len_max(data, len, SIGNATURE_PRIVATE_KEY_BYTES_MAX);
            if code != 0 {
                return None;
            }
            private_key.filter(|bytes| !bytes.is_empty())
        }

        pub fn public_key(&self) -> Option<Vec<u8>> {
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            let code =
                unsafe { ffi::daveExtSignatureKeyPublicKey(self.handle, &mut data, &mut len) };
            let public_key =
                copy_and_free_checked_with_len_max(data, len, DAVE_ROSTER_IDENTITY_BYTES_MAX);
            if code != 0 {
                return None;
            }
            public_key.filter(|bytes| !bytes.is_empty())
        }

        pub fn self_sign(&self, static_client_session_id: &str) -> Option<Vec<u8>> {
            let session_id = CString::new(static_client_session_id).ok()?;
            if session_id.as_bytes().is_empty() {
                return None;
            }
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            let code = unsafe {
                ffi::daveExtSignatureKeySelfSign(
                    self.handle,
                    session_id.as_ptr(),
                    &mut data,
                    &mut len,
                )
            };
            let signature =
                copy_and_free_checked_with_len_max(data, len, COMPOSITE_SIGNATURE_BYTES_MAX);
            if code != 0 {
                return None;
            }
            signature.filter(|bytes| !bytes.is_empty())
        }
    }

    impl Drop for SignatureKey {
        fn drop(&mut self) {
            unsafe { ffi::daveExtSignatureKeyDestroy(self.handle) };
        }
    }

    #[derive(Clone, Debug, Default, Eq, PartialEq)]
    pub struct LeafKeys {
        pub signature_key: Vec<u8>,
        pub encryption_key: Vec<u8>,
    }

    impl LeafKeys {
        pub fn shares_a_key_with(&self, other: &LeafKeys) -> bool {
            self.signature_key == other.signature_key || self.encryption_key == other.encryption_key
        }
    }

    pub fn key_package_leaf_keys(key_package: &[u8]) -> Option<LeafKeys> {
        if key_package.is_empty() || key_package.len() > DAVE_MLS_INPUT_BYTES_MAX {
            return None;
        }
        let mut signature_data: *mut u8 = ptr::null_mut();
        let mut signature_len: usize = 0;
        let mut encryption_data: *mut u8 = ptr::null_mut();
        let mut encryption_len: usize = 0;
        let code = unsafe {
            ffi::daveExtKeyPackageLeafKeys(
                key_package.as_ptr(),
                key_package.len(),
                &mut signature_data,
                &mut signature_len,
                &mut encryption_data,
                &mut encryption_len,
            )
        };
        let signature_key = copy_and_free_checked_with_len_max(
            signature_data,
            signature_len,
            DAVE_ROSTER_IDENTITY_BYTES_MAX,
        );
        let encryption_key = copy_and_free_checked_with_len_max(
            encryption_data,
            encryption_len,
            DAVE_ROSTER_IDENTITY_BYTES_MAX,
        );
        if code != 0 {
            return None;
        }
        Some(LeafKeys {
            signature_key: signature_key.filter(|bytes| !bytes.is_empty())?,
            encryption_key: encryption_key.filter(|bytes| !bytes.is_empty())?,
        })
    }

    pub struct KeyRatchet {
        handle: ffi::DAVEKeyRatchetHandle,
    }

    unsafe impl Send for KeyRatchet {}

    impl KeyRatchet {
        pub fn from_base_secret(version: u16, base_secret: &[u8]) -> Option<Self> {
            if base_secret.len() != KEY_RATCHET_SECRET_BYTES {
                return None;
            }
            let handle = unsafe {
                ffi::daveExtKeyRatchetCreate(version, base_secret.as_ptr(), base_secret.len())
            };
            if handle.is_null() {
                None
            } else {
                Some(Self { handle })
            }
        }

        pub fn from_cipher_suite(cipher_suite: u16, base_secret: &[u8]) -> Option<Self> {
            if base_secret.len() != KEY_RATCHET_SECRET_BYTES {
                return None;
            }
            let handle = unsafe {
                ffi::daveExtKeyRatchetCreateForSuite(
                    cipher_suite,
                    base_secret.as_ptr(),
                    base_secret.len(),
                )
            };
            if handle.is_null() {
                None
            } else {
                Some(Self { handle })
            }
        }

        pub fn export(&self) -> Option<(u16, Zeroizing<Vec<u8>>)> {
            let mut cipher_suite = 0;
            let mut base_secret = Zeroizing::new(vec![0; KEY_RATCHET_SECRET_BYTES]);
            let exported = unsafe {
                ffi::daveExtKeyRatchetExport(
                    self.handle,
                    &mut cipher_suite,
                    base_secret.as_mut_ptr(),
                    base_secret.len(),
                )
            };
            (exported == 0).then_some((cipher_suite, base_secret))
        }

        pub fn as_raw(&self) -> ffi::DAVEKeyRatchetHandle {
            self.handle
        }
    }

    impl Drop for KeyRatchet {
        fn drop(&mut self) {
            unsafe { ffi::daveKeyRatchetDestroy(self.handle) };
        }
    }

    pub struct CommitResult {
        handle: ffi::DAVECommitResultHandle,
    }

    #[derive(Clone, Debug, Eq, PartialEq)]
    pub struct RosterEntry {
        pub user_id: u64,
        pub identity: Vec<u8>,
    }

    fn roster_from_member_ids<F>(
        member_ids: Vec<u64>,
        mut read_identity: F,
    ) -> Option<Vec<RosterEntry>>
    where
        F: FnMut(u64) -> Option<Vec<u8>>,
    {
        let member_id_bytes = member_ids.len().checked_mul(std::mem::size_of::<u64>())?;
        let roster_entry_bytes = member_ids
            .len()
            .checked_mul(std::mem::size_of::<RosterEntry>())?;
        let mut output_bytes = member_id_bytes.checked_add(roster_entry_bytes)?;
        if output_bytes > DAVE_ROSTER_OUTPUT_BYTES_MAX {
            return None;
        }
        let mut roster = Vec::new();
        roster.try_reserve_exact(member_ids.len()).ok()?;
        for user_id in member_ids {
            let identity = read_identity(user_id)?;
            output_bytes = output_bytes.checked_add(identity.len())?;
            if output_bytes > DAVE_ROSTER_OUTPUT_BYTES_MAX {
                return None;
            }
            roster.push(RosterEntry { user_id, identity });
        }
        Some(roster)
    }

    impl CommitResult {
        pub fn is_failed(&self) -> bool {
            unsafe { ffi::daveCommitResultIsFailed(self.handle) }
        }

        pub fn is_ignored(&self) -> bool {
            unsafe { ffi::daveCommitResultIsIgnored(self.handle) }
        }

        pub fn roster_member_ids(&self) -> Option<Vec<u64>> {
            let mut data: *mut u64 = ptr::null_mut();
            let mut len: usize = 0;
            unsafe {
                ffi::daveCommitResultGetRosterMemberIds(self.handle, &mut data, &mut len);
            }
            copy_and_free_checked(data, len)
        }

        pub fn roster(&self) -> Option<Vec<RosterEntry>> {
            let member_ids = self.roster_member_ids()?;
            roster_from_member_ids(member_ids, |user_id| {
                let mut data: *mut u8 = ptr::null_mut();
                let mut len: usize = 0;
                unsafe {
                    ffi::daveCommitResultGetRosterMemberSignature(
                        self.handle,
                        user_id,
                        &mut data,
                        &mut len,
                    );
                }
                copy_and_free_checked_with_len_max(data, len, DAVE_ROSTER_IDENTITY_BYTES_MAX)
            })
        }
    }

    impl Drop for CommitResult {
        fn drop(&mut self) {
            unsafe { ffi::daveCommitResultDestroy(self.handle) };
        }
    }

    pub struct WelcomeResult {
        handle: ffi::DAVEWelcomeResultHandle,
    }

    impl WelcomeResult {
        pub fn roster_member_ids(&self) -> Option<Vec<u64>> {
            let mut data: *mut u64 = ptr::null_mut();
            let mut len: usize = 0;
            unsafe {
                ffi::daveWelcomeResultGetRosterMemberIds(self.handle, &mut data, &mut len);
            }
            copy_and_free_checked(data, len)
        }

        pub fn roster(&self) -> Option<Vec<RosterEntry>> {
            let member_ids = self.roster_member_ids()?;
            roster_from_member_ids(member_ids, |user_id| {
                let mut data: *mut u8 = ptr::null_mut();
                let mut len: usize = 0;
                unsafe {
                    ffi::daveWelcomeResultGetRosterMemberSignature(
                        self.handle,
                        user_id,
                        &mut data,
                        &mut len,
                    );
                }
                copy_and_free_checked_with_len_max(data, len, DAVE_ROSTER_IDENTITY_BYTES_MAX)
            })
        }
    }

    impl Drop for WelcomeResult {
        fn drop(&mut self) {
            unsafe { ffi::daveWelcomeResultDestroy(self.handle) };
        }
    }

    pub struct Encryptor {
        handle: ffi::DaveExtOutboundEncryptorHandle,
    }

    #[derive(Clone, Copy, Debug, Eq, PartialEq)]
    pub enum OutboundLane {
        Microphone,
        ScreenAudio,
        CameraVideo,
        ScreenVideo,
    }

    impl OutboundLane {
        pub fn media_type(self) -> ffi::DAVEMediaType {
            match self {
                Self::Microphone | Self::ScreenAudio => MEDIA_TYPE_AUDIO,
                Self::CameraVideo | Self::ScreenVideo => MEDIA_TYPE_VIDEO,
            }
        }

        fn as_ffi(self) -> ffi::DaveExtOutboundLane {
            match self {
                Self::Microphone => ffi::DAVE_EXT_OUTBOUND_LANE_MICROPHONE,
                Self::ScreenAudio => ffi::DAVE_EXT_OUTBOUND_LANE_SCREEN_AUDIO,
                Self::CameraVideo => ffi::DAVE_EXT_OUTBOUND_LANE_CAMERA_VIDEO,
                Self::ScreenVideo => ffi::DAVE_EXT_OUTBOUND_LANE_SCREEN_VIDEO,
            }
        }

        fn accepts_codec(self, codec: ffi::DAVECodec) -> bool {
            match self {
                Self::Microphone | Self::ScreenAudio => codec == CODEC_OPUS,
                Self::CameraVideo | Self::ScreenVideo => matches!(
                    codec,
                    CODEC_VP8 | CODEC_VP9 | CODEC_H264 | CODEC_H265 | CODEC_AV1
                ),
            }
        }

        fn frame_bytes_max(self) -> usize {
            match self {
                Self::Microphone | Self::ScreenAudio => DAVE_OUTBOUND_AUDIO_FRAME_BYTES_MAX,
                Self::CameraVideo | Self::ScreenVideo => DAVE_OUTBOUND_VIDEO_FRAME_BYTES_MAX,
            }
        }
    }

    #[derive(Clone, Copy, Debug, Eq, PartialEq)]
    pub enum EncryptError {
        OutputBuffer,
        Encryption,
        MissingKeyRatchet,
        MissingCryptor,
        TooManyAttempts,
        Busy,
        GenerationWindowExhausted,
        Configuration,
        Unknown,
    }

    unsafe impl Send for Encryptor {}
    unsafe impl Sync for Encryptor {}

    impl Encryptor {
        pub fn try_new() -> Option<Self> {
            let handle = unsafe { ffi::daveExtEncryptorCreate() };
            if handle.is_null() {
                None
            } else {
                Some(Self { handle })
            }
        }

        pub fn new() -> Self {
            Self::try_new().expect("DAVE encryptor create returned null")
        }

        pub fn set_key_ratchet(&mut self, ratchet: &KeyRatchet) -> bool {
            unsafe { ffi::daveExtEncryptorSetKeyRatchet(self.handle, ratchet.as_raw()) == 0 }
        }

        pub fn max_ciphertext_byte_size(
            &self,
            media_type: ffi::DAVEMediaType,
            frame_len: usize,
        ) -> Option<usize> {
            match media_type {
                MEDIA_TYPE_AUDIO | MEDIA_TYPE_VIDEO => {}
                _ => return None,
            }
            if frame_len == 0 {
                return None;
            }
            if frame_len > DAVE_FFI_BUFFER_BYTES_MAX {
                return None;
            }
            let capacity = unsafe {
                ffi::daveExtEncryptorGetMaxCiphertextByteSize(self.handle, media_type, frame_len)
            };
            if capacity == 0 || capacity > DAVE_FFI_BUFFER_BYTES_MAX {
                return None;
            }
            Some(capacity)
        }

        pub fn encrypt_into(
            &self,
            lane: OutboundLane,
            codec: ffi::DAVECodec,
            ssrc: u32,
            processed_frame_len: usize,
            frame: &[u8],
            out: &mut [MaybeUninit<u8>],
        ) -> Result<usize, EncryptError> {
            if !valid_encrypt_request(lane, codec, ssrc, processed_frame_len, frame) {
                return Err(EncryptError::Configuration);
            }
            let media_type = lane.media_type();
            let capacity = self.encrypt_capacity(media_type, processed_frame_len, frame.len())?;
            if out.len() < capacity {
                return Err(EncryptError::OutputBuffer);
            }
            let mut written: usize = 0;
            let code = unsafe {
                ffi::daveExtEncryptorEncrypt(
                    self.handle,
                    lane.as_ffi(),
                    codec,
                    ssrc,
                    frame.as_ptr(),
                    frame.len(),
                    out.as_mut_ptr().cast::<u8>(),
                    capacity,
                    &mut written,
                )
            };
            if let Some(error) = encrypt_error_from_code(code) {
                return Err(error);
            }
            if written > capacity || written < processed_frame_len {
                return Err(EncryptError::OutputBuffer);
            }
            debug_assert!(written <= capacity, "ciphertext fits the computed buffer");
            debug_assert!(
                written >= processed_frame_len,
                "ciphertext covers the processed frame"
            );
            Ok(written)
        }

        fn encrypt_capacity(
            &self,
            media_type: ffi::DAVEMediaType,
            processed_frame_len: usize,
            frame_len: usize,
        ) -> Result<usize, EncryptError> {
            if frame_len > DAVE_FFI_BUFFER_BYTES_MAX {
                return Err(EncryptError::OutputBuffer);
            }
            let processed_capacity = self
                .max_ciphertext_byte_size(media_type, processed_frame_len)
                .ok_or(EncryptError::OutputBuffer)?;
            Ok(processed_capacity.max(frame_len))
        }
    }

    pub fn processed_frame_len(codec: ffi::DAVECodec, frame: &[u8]) -> usize {
        if !matches!(codec, CODEC_H264 | CODEC_H265) {
            return frame.len();
        }
        let short_codes = memchr::memchr_iter(1, frame)
            .filter(|&i| {
                i >= 2 && frame[i - 2] == 0 && frame[i - 1] == 0 && (i == 2 || frame[i - 3] != 0)
            })
            .count();
        frame.len() + short_codes
    }

    fn valid_encrypt_request(
        lane: OutboundLane,
        codec: ffi::DAVECodec,
        ssrc: u32,
        processed_frame_len: usize,
        frame: &[u8],
    ) -> bool {
        if !lane.accepts_codec(codec) || ssrc == 0 || frame.is_empty() {
            return false;
        }
        if processed_frame_len == 0 || processed_frame_len > lane.frame_bytes_max() {
            return false;
        }
        frame.len() <= lane.frame_bytes_max()
    }

    fn encrypt_error_from_code(code: ffi::DaveExtEncryptorResultCode) -> Option<EncryptError> {
        match code {
            ffi::DAVE_EXT_ENCRYPTOR_RESULT_CODE_SUCCESS => None,
            ffi::DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE => {
                Some(EncryptError::Encryption)
            }
            ffi::DAVE_EXT_ENCRYPTOR_RESULT_CODE_MISSING_KEY_RATCHET => {
                Some(EncryptError::MissingKeyRatchet)
            }
            ffi::DAVE_EXT_ENCRYPTOR_RESULT_CODE_MISSING_CRYPTOR => {
                Some(EncryptError::MissingCryptor)
            }
            ffi::DAVE_EXT_ENCRYPTOR_RESULT_CODE_TOO_MANY_ATTEMPTS => {
                Some(EncryptError::TooManyAttempts)
            }
            ffi::DAVE_EXT_ENCRYPTOR_RESULT_CODE_BUSY => Some(EncryptError::Busy),
            ffi::DAVE_EXT_ENCRYPTOR_RESULT_CODE_GENERATION_WINDOW_EXHAUSTED => {
                Some(EncryptError::GenerationWindowExhausted)
            }
            _ => Some(EncryptError::Unknown),
        }
    }

    impl Default for Encryptor {
        fn default() -> Self {
            Self::new()
        }
    }

    impl Drop for Encryptor {
        fn drop(&mut self) {
            unsafe { ffi::daveExtEncryptorDestroy(self.handle) };
        }
    }

    pub struct Decryptor {
        handle: ffi::DAVEDecryptorHandle,
    }

    #[derive(Clone, Copy, Debug, Eq, PartialEq)]
    pub enum DecryptError {
        OutputBuffer,
        Decryption,
        MissingKeyRatchet,
        InvalidNonce,
        MissingCryptor,
        Configuration,
        Unknown,
    }

    unsafe impl Send for Decryptor {}

    impl Decryptor {
        pub fn try_new() -> Option<Self> {
            let handle = unsafe { ffi::daveExtDecryptorCreate() };
            if handle.is_null() {
                None
            } else {
                Some(Self { handle })
            }
        }

        pub fn new() -> Self {
            Self::try_new().expect("DAVE decryptor create returned null")
        }

        pub fn transition_to_key_ratchet(&mut self, ratchet: &KeyRatchet) -> bool {
            unsafe {
                ffi::daveExtDecryptorTransitionToKeyRatchet(self.handle, ratchet.as_raw()) == 0
            }
        }

        pub fn decrypt_into(
            &mut self,
            media_type: ffi::DAVEMediaType,
            encrypted_frame: &[u8],
            out: &mut [MaybeUninit<u8>],
        ) -> Result<usize, DecryptError> {
            let capacity = self.decrypt_capacity(media_type, encrypted_frame.len())?;
            if out.len() < capacity {
                return Err(DecryptError::OutputBuffer);
            }
            let mut written: usize = 0;
            let code = unsafe {
                ffi::daveExtDecryptorDecrypt(
                    self.handle,
                    media_type,
                    encrypted_frame.as_ptr(),
                    encrypted_frame.len(),
                    out.as_mut_ptr().cast::<u8>(),
                    capacity,
                    &mut written,
                )
            };
            if let Some(error) = decrypt_error_from_code(code) {
                return Err(error);
            }
            if written == 0 || written > capacity || written > encrypted_frame.len() {
                return Err(DecryptError::OutputBuffer);
            }
            debug_assert!(written <= capacity, "plaintext fits the computed buffer");
            debug_assert!(
                written <= encrypted_frame.len(),
                "plaintext is never larger than ciphertext"
            );
            Ok(written)
        }

        fn decrypt_capacity(
            &self,
            media_type: ffi::DAVEMediaType,
            encrypted_frame_len: usize,
        ) -> Result<usize, DecryptError> {
            let frame_bytes_max = decrypt_frame_bytes_max(media_type)?;
            if encrypted_frame_len == 0 {
                return Err(DecryptError::Configuration);
            }
            if encrypted_frame_len > frame_bytes_max {
                return Err(DecryptError::OutputBuffer);
            }
            let capacity = unsafe {
                ffi::daveExtDecryptorGetMaxPlaintextByteSize(
                    self.handle,
                    media_type,
                    encrypted_frame_len,
                )
            };
            if capacity == 0 || capacity > frame_bytes_max {
                return Err(DecryptError::OutputBuffer);
            }
            Ok(capacity)
        }
    }

    fn decrypt_frame_bytes_max(media_type: ffi::DAVEMediaType) -> Result<usize, DecryptError> {
        match media_type {
            MEDIA_TYPE_AUDIO => Ok(DAVE_INBOUND_AUDIO_PROTOCOL_FRAME_BYTES_MAX),
            MEDIA_TYPE_VIDEO => Ok(DAVE_INBOUND_VIDEO_PROTOCOL_FRAME_BYTES_MAX),
            _ => Err(DecryptError::Configuration),
        }
    }

    fn decrypt_error_from_code(code: ffi::DAVEDecryptorResultCode) -> Option<DecryptError> {
        match code {
            ffi::DAVE_DECRYPTOR_RESULT_CODE_SUCCESS => None,
            ffi::DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE => Some(DecryptError::Decryption),
            ffi::DAVE_DECRYPTOR_RESULT_CODE_MISSING_KEY_RATCHET => {
                Some(DecryptError::MissingKeyRatchet)
            }
            ffi::DAVE_DECRYPTOR_RESULT_CODE_INVALID_NONCE => Some(DecryptError::InvalidNonce),
            ffi::DAVE_DECRYPTOR_RESULT_CODE_MISSING_CRYPTOR => Some(DecryptError::MissingCryptor),
            _ => Some(DecryptError::Unknown),
        }
    }

    impl Default for Decryptor {
        fn default() -> Self {
            Self::new()
        }
    }

    impl Drop for Decryptor {
        fn drop(&mut self) {
            unsafe { ffi::daveDecryptorDestroy(self.handle) };
        }
    }

    pub struct ExternalSender {
        handle: ffi::DaveExtExternalSenderHandle,
        version: u16,
        user_id: u64,
    }

    unsafe impl Send for ExternalSender {}

    impl core::fmt::Debug for ExternalSender {
        fn fmt(&self, formatter: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
            formatter
                .debug_struct("ExternalSender")
                .field("version", &self.version)
                .field("user_id", &self.user_id)
                .finish_non_exhaustive()
        }
    }

    impl ExternalSender {
        pub fn new(version: u16, user_id: u64) -> Option<Self> {
            let handle = unsafe { ffi::daveExtExternalSenderCreate(version, user_id) };
            Self::from_handle(handle, version, user_id)
        }

        pub fn import(version: u16, user_id: u64, private_key: &[u8]) -> Option<Self> {
            if version == 0
                || user_id == 0
                || private_key.len() != COMPOSITE_SIGNATURE_PRIVATE_KEY_BYTES
            {
                return None;
            }
            let handle = unsafe {
                ffi::daveExtExternalSenderImport(
                    version,
                    user_id,
                    private_key.as_ptr(),
                    private_key.len(),
                )
            };
            Self::from_handle(handle, version, user_id)
        }

        fn from_handle(
            handle: ffi::DaveExtExternalSenderHandle,
            version: u16,
            user_id: u64,
        ) -> Option<Self> {
            if handle.is_null() {
                None
            } else {
                Some(Self {
                    handle,
                    version,
                    user_id,
                })
            }
        }

        pub fn version(&self) -> u16 {
            self.version
        }

        pub fn user_id(&self) -> u64 {
            self.user_id
        }

        pub fn export_private_key(&self) -> Option<Zeroizing<Vec<u8>>> {
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            let code =
                unsafe { ffi::daveExtExternalSenderExport(self.handle, &mut data, &mut len) };
            let private_key = copy_secret_and_free(data, len, SIGNATURE_PRIVATE_KEY_BYTES_MAX);
            if code != 0 {
                return None;
            }
            private_key.filter(|bytes| !bytes.is_empty())
        }

        pub fn marshalled_package(&self) -> Option<Vec<u8>> {
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            unsafe {
                ffi::daveExtExternalSenderMarshalledPackage(self.handle, &mut data, &mut len);
            }
            copy_and_free_checked(data, len)
        }

        pub fn empty_proposals(&self) -> Option<Vec<u8>> {
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            let code = unsafe {
                ffi::daveExtExternalSenderEmptyProposals(self.handle, &mut data, &mut len)
            };
            let proposals = copy_and_free_checked(data, len);
            if code != 0 {
                return None;
            }
            let proposals = proposals?;
            if proposals.is_empty() {
                return None;
            }
            Some(proposals)
        }

        pub fn add_proposal(
            &self,
            group_id: u64,
            epoch: u64,
            expected_user_id: u64,
            key_package: &[u8],
        ) -> Option<Vec<u8>> {
            if expected_user_id == 0
                || key_package.is_empty()
                || key_package.len() > DAVE_MLS_INPUT_BYTES_MAX
            {
                return None;
            }
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            let code = unsafe {
                ffi::daveExtExternalSenderAddProposal(
                    self.handle,
                    group_id,
                    epoch,
                    expected_user_id,
                    key_package.as_ptr(),
                    key_package.len(),
                    &mut data,
                    &mut len,
                )
            };
            let proposals = copy_and_free_checked(data, len);
            if code != 0 {
                return None;
            }
            proposals
        }

        pub fn remove_proposal(
            &self,
            group_id: u64,
            epoch: u64,
            removed_leaf_index: u32,
        ) -> Option<Vec<u8>> {
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            let code = unsafe {
                ffi::daveExtExternalSenderRemoveProposal(
                    self.handle,
                    group_id,
                    epoch,
                    removed_leaf_index,
                    &mut data,
                    &mut len,
                )
            };
            let proposals = copy_and_free_checked(data, len);
            if code != 0 {
                return None;
            }
            proposals
        }

        pub fn proposal_metadata(&self, proposals: &[u8]) -> Option<ProposalMetadata> {
            if proposals.is_empty() || proposals.len() > DAVE_MLS_INPUT_BYTES_MAX {
                return None;
            }
            let mut proposal_refs_data: *mut u8 = ptr::null_mut();
            let mut proposal_refs_len: usize = 0;
            let mut welcome_refs_data: *mut u8 = ptr::null_mut();
            let mut welcome_refs_len: usize = 0;
            let code = unsafe {
                ffi::daveExtExternalSenderProposalMetadata(
                    self.handle,
                    proposals.as_ptr(),
                    proposals.len(),
                    &mut proposal_refs_data,
                    &mut proposal_refs_len,
                    &mut welcome_refs_data,
                    &mut welcome_refs_len,
                )
            };
            let proposal_refs = copy_and_free_checked(proposal_refs_data, proposal_refs_len);
            let welcome_refs = copy_and_free_checked(welcome_refs_data, welcome_refs_len);
            if code != 0 {
                return None;
            }
            Some(ProposalMetadata {
                proposal_refs: proposal_refs?,
                welcome_refs: welcome_refs?,
            })
        }

        pub fn merge_proposals(&self, proposal_sets: &[&[u8]]) -> Option<Vec<u8>> {
            if proposal_sets.is_empty() || proposal_sets.len() > PROPOSAL_SETS_MAX {
                return None;
            }
            let mut total_bytes = 0usize;
            let mut pointers = Vec::with_capacity(proposal_sets.len());
            let mut lengths = Vec::with_capacity(proposal_sets.len());
            for proposal_set in proposal_sets {
                if proposal_set.is_empty() {
                    return None;
                }
                total_bytes = total_bytes.checked_add(proposal_set.len())?;
                if total_bytes > DAVE_MLS_INPUT_BYTES_MAX {
                    return None;
                }
                pointers.push(proposal_set.as_ptr());
                lengths.push(proposal_set.len());
            }
            let mut data: *mut u8 = ptr::null_mut();
            let mut len: usize = 0;
            let code = unsafe {
                ffi::daveExtExternalSenderMergeProposals(
                    self.handle,
                    pointers.as_ptr(),
                    lengths.as_ptr(),
                    proposal_sets.len(),
                    &mut data,
                    &mut len,
                )
            };
            let proposals = copy_and_free_checked(data, len);
            if code != 0 {
                return None;
            }
            let proposals = proposals?;
            if proposals.is_empty() {
                return None;
            }
            Some(proposals)
        }
    }

    impl Drop for ExternalSender {
        fn drop(&mut self) {
            unsafe { ffi::daveExtExternalSenderDestroy(self.handle) };
        }
    }

    pub struct ProposalMetadata {
        pub proposal_refs: Vec<u8>,
        pub welcome_refs: Vec<u8>,
    }

    #[derive(Clone, Debug, Eq, PartialEq)]
    pub struct PathLeaf {
        pub valid: bool,
        pub user_id: u64,
        pub keys: LeafKeys,
    }

    pub struct CommitWelcomeFrame {
        pub commit: Vec<u8>,
        pub welcome: Vec<u8>,
        pub group_id: u64,
        pub epoch: u64,
        pub sender_leaf_index: u64,
        pub proposal_count: u32,
        pub proposal_refs: Vec<u8>,
        pub welcome_refs: Vec<u8>,
        pub path_leaf: Option<PathLeaf>,
    }

    #[derive(Clone, Debug, Eq, PartialEq)]
    pub struct CommitHeader {
        pub group_id: u64,
        pub epoch: u64,
        pub sender_leaf_index: u64,
        pub proposal_refs: Vec<u8>,
    }

    const MLS_VERSION_10: u16 = 1;
    const MLS_WIRE_FORMAT_PUBLIC_MESSAGE: u16 = 1;
    const MLS_SENDER_TYPE_MEMBER: u8 = 1;
    const MLS_CONTENT_TYPE_COMMIT: u8 = 3;
    const MLS_PROPOSAL_OR_REF_REFERENCE: u8 = 2;

    struct TlsReader<'a> {
        bytes: &'a [u8],
    }

    impl<'a> TlsReader<'a> {
        fn take(&mut self, len: usize) -> Option<&'a [u8]> {
            let (head, rest) = self.bytes.split_at_checked(len)?;
            self.bytes = rest;
            Some(head)
        }

        fn u8(&mut self) -> Option<u8> {
            Some(self.take(1)?[0])
        }

        fn u16(&mut self) -> Option<u16> {
            Some(u16::from_be_bytes(self.take(2)?.try_into().ok()?))
        }

        fn u32(&mut self) -> Option<u32> {
            Some(u32::from_be_bytes(self.take(4)?.try_into().ok()?))
        }

        fn u64(&mut self) -> Option<u64> {
            Some(u64::from_be_bytes(self.take(8)?.try_into().ok()?))
        }

        fn varint(&mut self) -> Option<usize> {
            let first = *self.bytes.first()?;
            let len = match first >> 6 {
                0 => 1,
                1 => 2,
                2 => 4,
                _ => return None,
            };
            let value = self
                .take(len)?
                .iter()
                .fold(0usize, |value, byte| (value << 8) | usize::from(*byte));
            Some(value & ((1usize << (8 * len - 2)) - 1))
        }

        fn opaque(&mut self) -> Option<&'a [u8]> {
            let len = self.varint()?;
            self.take(len)
        }
    }

    pub fn peek_commit_header(commit_welcome: &[u8]) -> Option<CommitHeader> {
        if commit_welcome.len() > crate::transition::COMMIT_WELCOME_BYTES_MAX {
            return None;
        }
        let mut reader = TlsReader {
            bytes: commit_welcome,
        };
        if reader.u16()? != MLS_VERSION_10 || reader.u16()? != MLS_WIRE_FORMAT_PUBLIC_MESSAGE {
            return None;
        }
        let group_id = u64::from_be_bytes(reader.opaque()?.try_into().ok()?);
        let epoch = reader.u64()?;
        if group_id == 0 || reader.u8()? != MLS_SENDER_TYPE_MEMBER {
            return None;
        }
        let sender_leaf_index = u64::from(reader.u32()?);
        reader.opaque()?;
        if reader.u8()? != MLS_CONTENT_TYPE_COMMIT {
            return None;
        }
        let mut proposals = TlsReader {
            bytes: reader.opaque()?,
        };
        let mut references = Vec::new();
        while !proposals.bytes.is_empty() {
            if proposals.u8()? != MLS_PROPOSAL_OR_REF_REFERENCE {
                return None;
            }
            let reference = proposals.opaque()?;
            if reference.len() != MLS_REFERENCE_BYTES {
                return None;
            }
            references.push(<[u8; MLS_REFERENCE_BYTES]>::try_from(reference).ok()?);
        }
        let count = references.len();
        references.sort_unstable();
        references.dedup();
        if references.len() != count {
            return None;
        }
        Some(CommitHeader {
            group_id,
            epoch,
            sender_leaf_index,
            proposal_refs: references.concat(),
        })
    }

    pub fn parse_commit_welcome(commit_welcome: &[u8]) -> Option<CommitWelcomeFrame> {
        parse_group_commit_welcome(max_supported_protocol_version(), commit_welcome)
    }

    pub fn parse_group_commit_welcome(
        protocol_version: u16,
        commit_welcome: &[u8],
    ) -> Option<CommitWelcomeFrame> {
        if commit_welcome.is_empty()
            || commit_welcome.len() > crate::transition::COMMIT_WELCOME_BYTES_MAX
        {
            return None;
        }
        let mut commit_data: *mut u8 = ptr::null_mut();
        let mut commit_len: usize = 0;
        let mut welcome_data: *mut u8 = ptr::null_mut();
        let mut welcome_len: usize = 0;
        let mut group_id = 0;
        let mut epoch = 0;
        let mut sender_leaf_index = u64::MAX;
        let mut proposal_count = 0;
        let mut proposal_refs_data: *mut u8 = ptr::null_mut();
        let mut proposal_refs_len: usize = 0;
        let mut welcome_refs_data: *mut u8 = ptr::null_mut();
        let mut welcome_refs_len: usize = 0;
        let mut path = ffi::DaveExtPathLeaf {
            present: 0,
            valid: 0,
            userId: 0,
        };
        let mut path_signature_data: *mut u8 = ptr::null_mut();
        let mut path_signature_len: usize = 0;
        let mut path_encryption_data: *mut u8 = ptr::null_mut();
        let mut path_encryption_len: usize = 0;
        let code = unsafe {
            ffi::daveExtSplitCommitWelcome(
                protocol_version,
                commit_welcome.as_ptr(),
                commit_welcome.len(),
                &mut commit_data,
                &mut commit_len,
                &mut welcome_data,
                &mut welcome_len,
                &mut group_id,
                &mut epoch,
                &mut sender_leaf_index,
                &mut proposal_count,
                &mut proposal_refs_data,
                &mut proposal_refs_len,
                &mut welcome_refs_data,
                &mut welcome_refs_len,
                &mut path,
                &mut path_signature_data,
                &mut path_signature_len,
                &mut path_encryption_data,
                &mut path_encryption_len,
            )
        };
        let commit = copy_and_free_checked(commit_data, commit_len);
        let welcome = copy_and_free_checked(welcome_data, welcome_len);
        let proposal_refs = copy_and_free_checked(proposal_refs_data, proposal_refs_len);
        let welcome_refs = copy_and_free_checked(welcome_refs_data, welcome_refs_len);
        let path_signature_key = copy_and_free_checked_with_len_max(
            path_signature_data,
            path_signature_len,
            DAVE_ROSTER_IDENTITY_BYTES_MAX,
        );
        let path_encryption_key = copy_and_free_checked_with_len_max(
            path_encryption_data,
            path_encryption_len,
            DAVE_ROSTER_IDENTITY_BYTES_MAX,
        );
        if code != 0 {
            return None;
        }
        let path_leaf = if path.present == 0 {
            None
        } else {
            Some(PathLeaf {
                valid: path.valid != 0,
                user_id: path.userId,
                keys: LeafKeys {
                    signature_key: path_signature_key?,
                    encryption_key: path_encryption_key?,
                },
            })
        };
        Some(CommitWelcomeFrame {
            path_leaf,
            commit: commit?,
            welcome: welcome?,
            group_id,
            epoch,
            sender_leaf_index,
            proposal_count,
            proposal_refs: proposal_refs?,
            welcome_refs: welcome_refs?,
        })
    }

    pub fn welcomes_for_members(
        protocol_version: u16,
        welcome: &[u8],
        new_members: &[&[u8]],
    ) -> Option<Vec<Vec<u8>>> {
        if welcome.is_empty()
            || welcome.len() > DAVE_MLS_TRANSITION_INPUT_BYTES_MAX
            || new_members.is_empty()
            || new_members.len() > PROPOSAL_SETS_MAX
            || new_members
                .iter()
                .any(|member| member.len() != MLS_REFERENCE_BYTES)
        {
            return None;
        }
        let flat: Vec<u8> = new_members.concat();
        let mut data: Vec<*mut u8> = vec![ptr::null_mut(); new_members.len()];
        let mut lengths: Vec<usize> = vec![0; new_members.len()];
        let code = unsafe {
            ffi::daveExtWelcomeForMembers(
                protocol_version,
                welcome.as_ptr(),
                welcome.len(),
                flat.as_ptr(),
                new_members.len(),
                data.as_mut_ptr(),
                lengths.as_mut_ptr(),
            )
        };
        let welcomes: Vec<Option<Vec<u8>>> = data
            .into_iter()
            .zip(lengths)
            .map(|(data, len)| copy_and_free_checked_with_len_max(data, len, welcome.len()))
            .collect();
        if code != 0 {
            return None;
        }
        welcomes
            .into_iter()
            .map(|trimmed| trimmed.filter(|bytes| !bytes.is_empty()))
            .collect()
    }

    pub fn random_bytes(bytes: &mut [u8]) -> bool {
        unsafe { ffi::daveExtRandomBytes(bytes.as_mut_ptr(), bytes.len()) == 0 }
    }

    pub fn welcome_merge(welcomes: &[&[u8]]) -> Option<Vec<u8>> {
        if !(2..=PROPOSAL_SETS_MAX).contains(&welcomes.len())
            || welcomes.iter().any(|welcome| {
                welcome.is_empty() || welcome.len() > DAVE_MLS_TRANSITION_INPUT_BYTES_MAX
            })
        {
            return None;
        }
        let data: Vec<*const u8> = welcomes.iter().map(|welcome| welcome.as_ptr()).collect();
        let lengths: Vec<usize> = welcomes.iter().map(|welcome| welcome.len()).collect();
        let mut merged: *mut u8 = ptr::null_mut();
        let mut merged_len: usize = 0;
        let code = unsafe {
            ffi::daveExtWelcomeMerge(
                data.as_ptr(),
                lengths.as_ptr(),
                welcomes.len(),
                &mut merged,
                &mut merged_len,
            )
        };
        let merged = copy_and_free_checked_with_len_max(
            merged,
            merged_len,
            DAVE_MLS_TRANSITION_INPUT_BYTES_MAX,
        );
        if code != 0 {
            return None;
        }
        merged.filter(|bytes| !bytes.is_empty())
    }

    pub fn welcome_split(welcome: &[u8], members: usize) -> Option<Vec<Vec<u8>>> {
        if welcome.is_empty()
            || welcome.len() > DAVE_MLS_TRANSITION_INPUT_BYTES_MAX
            || !(2..=PROPOSAL_SETS_MAX).contains(&members)
        {
            return None;
        }
        let mut data: Vec<*mut u8> = vec![ptr::null_mut(); members];
        let mut lengths: Vec<usize> = vec![0; members];
        let code = unsafe {
            ffi::daveExtWelcomeSplit(
                welcome.as_ptr(),
                welcome.len(),
                members,
                data.as_mut_ptr(),
                lengths.as_mut_ptr(),
            )
        };
        let welcomes: Vec<Option<Vec<u8>>> = data
            .into_iter()
            .zip(lengths)
            .map(|(data, len)| copy_and_free_checked_with_len_max(data, len, welcome.len()))
            .collect();
        if code != 0 {
            return None;
        }
        welcomes
            .into_iter()
            .map(|trimmed| trimmed.filter(|bytes| !bytes.is_empty()))
            .collect()
    }

    fn checked_ffi_buffer_bytes<T>(len: usize) -> Option<usize> {
        let size = std::mem::size_of::<T>();
        assert!(size > 0, "ffi buffer element type must not be zero-sized");
        let bytes = len.checked_mul(size)?;
        if bytes > DAVE_FFI_BUFFER_BYTES_MAX {
            return None;
        }
        if bytes > isize::MAX as usize {
            return None;
        }
        Some(bytes)
    }

    fn copy_secret_and_free(
        data: *mut u8,
        len: usize,
        len_max: usize,
    ) -> Option<Zeroizing<Vec<u8>>> {
        if data.is_null() {
            return (len == 0).then(|| Zeroizing::new(Vec::new()));
        }
        let secret = unsafe { std::slice::from_raw_parts_mut(data, len) };
        let mut out = Zeroizing::new(Vec::new());
        let copied = len <= len_max && out.try_reserve_exact(len).is_ok();
        if copied {
            out.extend_from_slice(secret);
        }
        secret.zeroize();
        unsafe { ffi::daveFree(data as *mut c_void) };
        copied.then_some(out)
    }

    fn copy_and_free_checked<T: Copy>(data: *mut T, len: usize) -> Option<Vec<T>> {
        copy_and_free_checked_with_len_max(data, len, usize::MAX)
    }

    fn copy_and_free_checked_with_len_max<T: Copy>(
        data: *mut T,
        len: usize,
        len_max: usize,
    ) -> Option<Vec<T>> {
        if data.is_null() {
            if len == 0 {
                return Some(Vec::new());
            }
            return None;
        }
        if len == 0 {
            unsafe { ffi::daveFree(data as *mut c_void) };
            return Some(Vec::new());
        }
        if len > len_max {
            unsafe { ffi::daveFree(data as *mut c_void) };
            return None;
        }
        if checked_ffi_buffer_bytes::<T>(len).is_none() {
            unsafe { ffi::daveFree(data as *mut c_void) };
            return None;
        }
        let mut out = Vec::new();
        if out.try_reserve_exact(len).is_err() {
            unsafe { ffi::daveFree(data as *mut c_void) };
            return None;
        }
        unsafe {
            ptr::copy_nonoverlapping(data, out.as_mut_ptr(), len);
            out.set_len(len);
        }
        unsafe { ffi::daveFree(data as *mut c_void) };
        Some(out)
    }
}
