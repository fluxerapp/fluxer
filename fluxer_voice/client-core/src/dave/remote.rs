// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::RefCell;
use std::collections::{BTreeMap, VecDeque};
use std::rc::Rc;

use fluxer_voice_dave::transition::{
    MLS_FRAME_BYTES_MAX, PROPOSALS_PAYLOAD_BYTES_MAX, WEBSOCKET_FRAME_BYTES_MAX,
};
use zeroize::Zeroizing;

use super::group::{EnteredBy, FrameProtection};
use super::{
    DaveCipher, DaveCodec, DaveGroup, DaveInbound, DaveOutbound, GroupEvent, GroupFailure,
    MediaKind, STREAM_PREVIEW_SECRET_BYTES, StreamPreviewSecret,
};
use crate::session::{MediaError, ROSTER_CONNECTIONS_MAX};

pub const KEY_RATCHET_SECRET_BYTES: usize = 48;

const MEMBERS_MAX: usize = ROSTER_CONNECTIONS_MAX + 1;
const EVENTS_MAX: usize = 16;
const PUBLIC_KEY_BYTES_MAX: usize = 4096;
const AUTHENTICATOR_BYTES_MAX: usize = 1024;
const UPDATES_MAX: usize = 2 * MEMBERS_MAX + 2;

#[derive(Clone, PartialEq, Eq)]
pub struct KeyRatchetSecret {
    pub cipher_suite: u16,
    pub base_secret: Zeroizing<Vec<u8>>,
}

impl std::fmt::Debug for KeyRatchetSecret {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("KeyRatchetSecret")
            .field("cipher_suite", &self.cipher_suite)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CipherUpdate {
    Retain(Vec<u64>),
    Send(KeyRatchetSecret),
    Recv {
        user_id: u64,
        transition_id: u16,
        ratchet: KeyRatchetSecret,
    },
}

#[derive(Clone, Default)]
pub struct CipherUpdateSink(Rc<RefCell<Vec<CipherUpdate>>>);

impl CipherUpdateSink {
    pub fn push(&self, update: CipherUpdate) {
        let mut updates = self.0.borrow_mut();
        assert!(updates.len() < UPDATES_MAX);
        updates.push(update);
    }

    fn take(&self) -> Vec<CipherUpdate> {
        std::mem::take(&mut *self.0.borrow_mut())
    }
}

pub trait DaveRemoteCipher: DaveCipher {
    fn set_send_ratchet(&mut self, ratchet: &KeyRatchetSecret) -> bool;
    fn transition_recv(&mut self, user_id: u64, transition_id: u16, ratchet: &KeyRatchetSecret);
    fn retain_senders(&mut self, members: &[u64]);
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct GroupSnapshot {
    pub keyed: bool,
    pub has_group: bool,
    pub epoch: u64,
    pub protocol_version: u16,
    pub epochs_entered: u64,
    pub entered_by: Option<EnteredBy>,
    pub prepared: Option<(u16, u64)>,
}

impl GroupSnapshot {
    #[must_use]
    pub fn matches_epoch(&self, epoch: u64, transition_id: u16) -> bool {
        if self.epoch != 0 && self.epoch == epoch {
            return true;
        }
        if transition_id == 0 {
            return false;
        }
        let ahead = self.entered_by.is_some_and(|entered| {
            entered.transition_id == transition_id && entered.from_epoch == epoch
        });
        let behind = self.epoch != 0
            && self
                .prepared
                .is_some_and(|prepared| prepared == (transition_id, epoch));
        ahead || behind
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OwnedDaveInbound {
    ExecuteTransition {
        transition_id: u16,
    },
    PrepareEpoch {
        transition_id: u16,
        epoch_id: u64,
        protocol_version: u16,
    },
    ExternalSenderPackage(Vec<u8>),
    Proposals(Vec<u8>),
    AnnounceCommit {
        transition_id: u16,
        commit: Vec<u8>,
    },
    Welcome {
        transition_id: u16,
        welcome: Vec<u8>,
    },
}

impl OwnedDaveInbound {
    #[must_use]
    pub fn new(input: DaveInbound<'_>) -> Self {
        match input {
            DaveInbound::ExecuteTransition { transition_id } => {
                Self::ExecuteTransition { transition_id }
            }
            DaveInbound::PrepareEpoch {
                transition_id,
                epoch_id,
                protocol_version,
            } => Self::PrepareEpoch {
                transition_id,
                epoch_id,
                protocol_version,
            },
            DaveInbound::ExternalSenderPackage(bytes) => {
                Self::ExternalSenderPackage(bytes.to_vec())
            }
            DaveInbound::Proposals(bytes) => Self::Proposals(bytes.to_vec()),
            DaveInbound::AnnounceCommit {
                transition_id,
                commit,
            } => Self::AnnounceCommit {
                transition_id,
                commit: commit.to_vec(),
            },
            DaveInbound::Welcome {
                transition_id,
                welcome,
            } => Self::Welcome {
                transition_id,
                welcome: welcome.to_vec(),
            },
        }
    }

    #[must_use]
    pub fn as_inbound(&self) -> DaveInbound<'_> {
        match self {
            Self::ExecuteTransition { transition_id } => DaveInbound::ExecuteTransition {
                transition_id: *transition_id,
            },
            Self::PrepareEpoch {
                transition_id,
                epoch_id,
                protocol_version,
            } => DaveInbound::PrepareEpoch {
                transition_id: *transition_id,
                epoch_id: *epoch_id,
                protocol_version: *protocol_version,
            },
            Self::ExternalSenderPackage(bytes) => DaveInbound::ExternalSenderPackage(bytes),
            Self::Proposals(bytes) => DaveInbound::Proposals(bytes),
            Self::AnnounceCommit {
                transition_id,
                commit,
            } => DaveInbound::AnnounceCommit {
                transition_id: *transition_id,
                commit,
            },
            Self::Welcome {
                transition_id,
                welcome,
            } => DaveInbound::Welcome {
                transition_id: *transition_id,
                welcome,
            },
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DaveJobKind {
    SetCallGroupId(u64),
    EarlyKeyPackage {
        protocol_version: u16,
    },
    Message {
        input: OwnedDaveInbound,
        roster: Vec<u64>,
    },
    SendRatchetRefused {
        recover: Option<u16>,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DaveJob {
    pub seq: u64,
    pub kind: DaveJobKind,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DaveEffects {
    pub seq: u64,
    pub accepted: bool,
    pub entered: u64,
    pub updates: Vec<CipherUpdate>,
    pub peer_keys: Option<Vec<(u64, Vec<u8>)>>,
    pub events: Vec<GroupEvent>,
    pub snapshot: GroupSnapshot,
}

pub struct DaveGroupHost {
    group: DaveGroup,
    updates: CipherUpdateSink,
    next_seq: u64,
    scratch: Vec<u8>,
}

impl DaveGroupHost {
    #[must_use]
    pub fn new(group: DaveGroup, updates: CipherUpdateSink) -> Self {
        Self {
            group,
            updates,
            next_seq: 0,
            scratch: Vec::new(),
        }
    }

    #[must_use]
    pub fn next_seq(&self) -> u64 {
        self.next_seq
    }

    pub fn run(&mut self, job: &DaveJob) -> DaveEffects {
        assert_eq!(job.seq, self.next_seq, "DAVE jobs run in order");
        self.next_seq += 1;
        let entered_before = self.group.epochs_entered();
        let mut events = Vec::new();
        let mut roster: &[u64] = &[];
        let accepted = match &job.kind {
            DaveJobKind::SetCallGroupId(group_id) => self.group.set_call_group_id(*group_id),
            DaveJobKind::EarlyKeyPackage { protocol_version } => self
                .group
                .send_early_key_package(*protocol_version, &mut events),
            DaveJobKind::Message {
                input,
                roster: expected,
            } => {
                roster = expected.as_slice();
                self.group.handle(input.as_inbound(), expected, &mut events)
            }
            DaveJobKind::SendRatchetRefused { recover } => {
                self.group.send_ratchet_refused(*recover, &mut events);
                true
            }
        };
        assert!(events.len() <= EVENTS_MAX);
        let peer_keys = events
            .contains(&GroupEvent::MembersChanged)
            .then(|| self.peer_keys(roster));
        DaveEffects {
            seq: job.seq,
            accepted,
            entered: self.group.epochs_entered() - entered_before,
            updates: self.updates.take(),
            peer_keys,
            events,
            snapshot: self.group.snapshot(),
        }
    }

    fn peer_keys(&mut self, roster: &[u64]) -> Vec<(u64, Vec<u8>)> {
        let mut keys = Vec::with_capacity(roster.len());
        for &user_id in roster {
            if self.group.peer_public_key(user_id, &mut self.scratch) {
                keys.push((user_id, self.scratch.clone()));
            }
        }
        keys
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EffectsError {
    OutOfOrder,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AppliedEffects {
    pub message: Option<(bool, u64)>,
    pub jobs: Vec<DaveJob>,
}

struct InFlight {
    seq: u64,
    kind: DaveJobKind,
    stands_for: u64,
    void: bool,
}

pub struct RemoteGroup {
    group_id: Option<u64>,
    cipher: Box<dyn DaveRemoteCipher>,
    snapshot: GroupSnapshot,
    epochs_entered: u64,
    peer_keys: BTreeMap<u64, Vec<u8>>,
    next_seq: u64,
    in_flight: VecDeque<InFlight>,
    frames: FrameProtection,
}

impl RemoteGroup {
    #[must_use]
    pub fn new(cipher: Box<dyn DaveRemoteCipher>) -> Self {
        Self {
            group_id: None,
            cipher,
            snapshot: GroupSnapshot::default(),
            epochs_entered: 0,
            peer_keys: BTreeMap::new(),
            next_seq: 0,
            in_flight: VecDeque::new(),
            frames: FrameProtection::new(),
        }
    }

    fn job(&mut self, kind: DaveJobKind) -> DaveJob {
        let stands_for = self.next_seq;
        self.job_standing_for(kind, stands_for)
    }

    fn job_standing_for(&mut self, kind: DaveJobKind, stands_for: u64) -> DaveJob {
        let seq = self.next_seq;
        self.next_seq += 1;
        assert!(stands_for <= seq);
        self.in_flight.push_back(InFlight {
            seq,
            kind: kind.clone(),
            stands_for,
            void: false,
        });
        DaveJob { seq, kind }
    }

    #[must_use]
    pub fn jobs_in_flight(&self) -> usize {
        self.in_flight.len()
    }

    #[must_use]
    pub fn next_seq(&self) -> u64 {
        self.next_seq
    }

    #[must_use]
    pub fn applied_before(&self, watermark: u64) -> bool {
        self.in_flight.iter().all(|job| job.stands_for >= watermark)
    }

    pub fn set_call_group_id(&mut self, group_id: u64) -> (bool, Option<DaveJob>) {
        if group_id == 0 {
            return (false, None);
        }
        match self.group_id {
            Some(held) => (held == group_id, None),
            None => {
                self.group_id = Some(group_id);
                (true, Some(self.job(DaveJobKind::SetCallGroupId(group_id))))
            }
        }
    }

    pub fn send_early_key_package(&mut self, protocol_version: u16) -> DaveJob {
        self.job(DaveJobKind::EarlyKeyPackage { protocol_version })
    }

    pub fn handle(&mut self, input: DaveInbound<'_>, roster: &[u64]) -> DaveJob {
        self.job(DaveJobKind::Message {
            input: OwnedDaveInbound::new(input),
            roster: roster.to_vec(),
        })
    }

    pub fn apply(
        &mut self,
        effects: DaveEffects,
        events: &mut Vec<GroupEvent>,
    ) -> Result<AppliedEffects, EffectsError> {
        if self
            .in_flight
            .front()
            .is_none_or(|job| job.seq != effects.seq)
        {
            return Err(EffectsError::OutOfOrder);
        }
        let job = self
            .in_flight
            .pop_front()
            .expect("the oldest job in flight answers these effects");
        if job.void {
            return Ok(AppliedEffects {
                message: None,
                jobs: Vec::new(),
            });
        }
        self.epochs_entered += effects.entered;
        let message = matches!(job.kind, DaveJobKind::Message { .. })
            .then_some((effects.accepted, effects.entered));
        let mut refused = false;
        for update in &effects.updates {
            match update {
                CipherUpdate::Retain(members) => self.cipher.retain_senders(members),
                CipherUpdate::Send(ratchet) => refused |= !self.cipher.set_send_ratchet(ratchet),
                CipherUpdate::Recv {
                    user_id,
                    transition_id,
                    ratchet,
                } => self
                    .cipher
                    .transition_recv(*user_id, *transition_id, ratchet),
            }
        }
        if refused {
            let jobs = self.refuse_send_ratchet(&job, effects, events);
            return Ok(AppliedEffects { message, jobs });
        }
        self.snapshot = effects.snapshot;
        if !self.snapshot.keyed && !self.snapshot.has_group {
            self.frames.clear();
            self.peer_keys.clear();
        }
        if let Some(keys) = effects.peer_keys {
            self.peer_keys = keys.into_iter().collect();
        }
        events.extend(effects.events);
        Ok(AppliedEffects {
            message,
            jobs: Vec::new(),
        })
    }

    fn refuse_send_ratchet(
        &mut self,
        job: &InFlight,
        effects: DaveEffects,
        events: &mut Vec<GroupEvent>,
    ) -> Vec<DaveJob> {
        let recover = match &job.kind {
            DaveJobKind::Message {
                input:
                    OwnedDaveInbound::AnnounceCommit { transition_id, .. }
                    | OwnedDaveInbound::Welcome { transition_id, .. },
                ..
            } => Some(*transition_id),
            _ => None,
        };
        self.snapshot = GroupSnapshot::default();
        self.frames.clear();
        self.peer_keys.clear();
        events.extend(
            effects
                .events
                .into_iter()
                .filter(|event| *event != GroupEvent::Keyed),
        );
        let again: Vec<(DaveJobKind, u64)> = self
            .in_flight
            .iter_mut()
            .filter(|behind| !behind.void)
            .map(|behind| {
                behind.void = true;
                (behind.kind.clone(), behind.stands_for)
            })
            .collect();
        let mut jobs = Vec::with_capacity(again.len() + 1);
        jobs.push(
            self.job_standing_for(DaveJobKind::SendRatchetRefused { recover }, job.stands_for),
        );
        for (kind, stands_for) in again {
            jobs.push(self.job_standing_for(kind, stands_for));
        }
        jobs
    }

    #[must_use]
    pub fn is_keyed(&self) -> bool {
        self.snapshot.keyed
    }

    #[must_use]
    pub fn can_open(&self) -> bool {
        self.snapshot.has_group
    }

    #[must_use]
    pub fn epoch(&self) -> u64 {
        self.snapshot.epoch
    }

    #[must_use]
    pub fn protocol_version(&self) -> u16 {
        self.snapshot.protocol_version
    }

    #[must_use]
    pub fn epochs_entered(&self) -> u64 {
        self.epochs_entered
    }

    #[must_use]
    pub fn matches_epoch(&self, epoch: u64, transition_id: u16) -> bool {
        self.snapshot.matches_epoch(epoch, transition_id)
    }

    pub fn peer_public_key(&self, user_id: u64, out: &mut Vec<u8>) -> bool {
        out.clear();
        if !self.snapshot.has_group {
            return false;
        }
        let Some(key) = self.peer_keys.get(&user_id) else {
            return false;
        };
        out.extend_from_slice(key);
        !out.is_empty()
    }

    pub fn seal(
        &mut self,
        media: MediaKind,
        ssrc: u32,
        codec: DaveCodec,
        frame: &[u8],
    ) -> Result<&[u8], MediaError> {
        if !self.snapshot.keyed {
            return Err(MediaError::NotKeyed);
        }
        let cipher: &mut dyn DaveCipher = &mut *self.cipher;
        self.frames.seal(cipher, media, ssrc, codec, frame)
    }

    pub fn open(&mut self, user_id: u64, codec: DaveCodec, frame: &[u8]) -> Option<&[u8]> {
        if !self.snapshot.has_group {
            return None;
        }
        let cipher: &mut dyn DaveCipher = &mut *self.cipher;
        self.frames.open(cipher, user_id, codec, frame)
    }

    pub fn swap_opened(&mut self, spare: Vec<u8>) -> Vec<u8> {
        self.frames.swap_opened(spare)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[error("malformed DAVE {0}")]
pub struct DecodeError(&'static str);

const JOB_SET_CALL_GROUP_ID: u8 = 0;
const JOB_EARLY_KEY_PACKAGE: u8 = 1;
const JOB_MESSAGE: u8 = 2;
const JOB_SEND_RATCHET_REFUSED: u8 = 3;

const INBOUND_EXECUTE: u8 = 0;
const INBOUND_PREPARE: u8 = 1;
const INBOUND_EXTERNAL_SENDER: u8 = 2;
const INBOUND_PROPOSALS: u8 = 3;
const INBOUND_COMMIT: u8 = 4;
const INBOUND_WELCOME: u8 = 5;

const UPDATE_RETAIN: u8 = 0;
const UPDATE_SEND: u8 = 1;
const UPDATE_RECV: u8 = 2;

const EVENT_KEY_PACKAGE: u8 = 0;
const EVENT_COMMIT_WELCOME: u8 = 1;
const EVENT_TRANSITION_READY: u8 = 2;
const EVENT_INVALID_COMMIT_WELCOME: u8 = 3;
const EVENT_KEYED: u8 = 4;
const EVENT_FAILED: u8 = 5;
const EVENT_EPOCH_AUTHENTICATOR: u8 = 6;
const EVENT_MEMBERS_CHANGED: u8 = 7;
const EVENT_STREAM_PREVIEW_SECRET: u8 = 8;

const FAILURE_BACKEND_UNAVAILABLE: u8 = 0;
const FAILURE_MLS_REJECTED: u8 = 1;
const FAILURE_RESET: u8 = 2;

const SNAPSHOT_KEYED: u8 = 1;
const SNAPSHOT_HAS_GROUP: u8 = 2;
const SNAPSHOT_ENTERED_BY: u8 = 4;
const SNAPSHOT_PREPARED: u8 = 8;

struct Writer(Vec<u8>);

impl Writer {
    fn u8(&mut self, value: u8) {
        self.0.push(value);
    }

    fn u16(&mut self, value: u16) {
        self.0.extend_from_slice(&value.to_le_bytes());
    }

    fn u64(&mut self, value: u64) {
        self.0.extend_from_slice(&value.to_le_bytes());
    }

    fn count(&mut self, count: usize) {
        let count = u32::try_from(count).expect("a DAVE count fits u32");
        self.0.extend_from_slice(&count.to_le_bytes());
    }

    fn bytes(&mut self, bytes: &[u8]) {
        self.count(bytes.len());
        self.0.extend_from_slice(bytes);
    }

    fn ids(&mut self, ids: &[u64]) {
        self.count(ids.len());
        for &id in ids {
            self.u64(id);
        }
    }

    fn ratchet(&mut self, ratchet: &KeyRatchetSecret) {
        self.u16(ratchet.cipher_suite);
        self.bytes(&ratchet.base_secret);
    }
}

struct Reader<'a> {
    bytes: &'a [u8],
    what: &'static str,
}

impl<'a> Reader<'a> {
    fn take(&mut self, len: usize) -> Result<&'a [u8], DecodeError> {
        if self.bytes.len() < len {
            return Err(DecodeError(self.what));
        }
        let (head, tail) = self.bytes.split_at(len);
        self.bytes = tail;
        Ok(head)
    }

    fn u8(&mut self) -> Result<u8, DecodeError> {
        Ok(self.take(1)?[0])
    }

    fn u16(&mut self) -> Result<u16, DecodeError> {
        let bytes = self.take(2)?;
        Ok(u16::from_le_bytes([bytes[0], bytes[1]]))
    }

    fn u64(&mut self) -> Result<u64, DecodeError> {
        let mut bytes = [0; 8];
        bytes.copy_from_slice(self.take(8)?);
        Ok(u64::from_le_bytes(bytes))
    }

    fn count(&mut self, max: usize) -> Result<usize, DecodeError> {
        let mut bytes = [0; 4];
        bytes.copy_from_slice(self.take(4)?);
        let count =
            usize::try_from(u32::from_le_bytes(bytes)).map_err(|_| DecodeError(self.what))?;
        if count > max {
            return Err(DecodeError(self.what));
        }
        Ok(count)
    }

    fn bytes(&mut self, max: usize) -> Result<Vec<u8>, DecodeError> {
        let len = self.count(max)?;
        Ok(self.take(len)?.to_vec())
    }

    fn ids(&mut self) -> Result<Vec<u64>, DecodeError> {
        let count = self.count(MEMBERS_MAX)?;
        if self.bytes.len() < count * 8 {
            return Err(DecodeError(self.what));
        }
        (0..count).map(|_| self.u64()).collect()
    }

    fn flag(&mut self) -> Result<bool, DecodeError> {
        match self.u8()? {
            0 => Ok(false),
            1 => Ok(true),
            _ => Err(DecodeError(self.what)),
        }
    }

    fn ratchet(&mut self) -> Result<KeyRatchetSecret, DecodeError> {
        let cipher_suite = self.u16()?;
        let base_secret = Zeroizing::new(self.bytes(KEY_RATCHET_SECRET_BYTES)?);
        if base_secret.len() != KEY_RATCHET_SECRET_BYTES {
            return Err(DecodeError(self.what));
        }
        Ok(KeyRatchetSecret {
            cipher_suite,
            base_secret,
        })
    }

    fn finish(self) -> Result<(), DecodeError> {
        if self.bytes.is_empty() {
            Ok(())
        } else {
            Err(DecodeError(self.what))
        }
    }
}

impl DaveJob {
    #[must_use]
    pub fn encode(&self) -> Vec<u8> {
        let mut out = Writer(Vec::new());
        out.u64(self.seq);
        match &self.kind {
            DaveJobKind::SetCallGroupId(group_id) => {
                out.u8(JOB_SET_CALL_GROUP_ID);
                out.u64(*group_id);
            }
            DaveJobKind::EarlyKeyPackage { protocol_version } => {
                out.u8(JOB_EARLY_KEY_PACKAGE);
                out.u16(*protocol_version);
            }
            DaveJobKind::Message { input, roster } => {
                out.u8(JOB_MESSAGE);
                encode_inbound(&mut out, input);
                out.ids(roster);
            }
            DaveJobKind::SendRatchetRefused { recover } => {
                out.u8(JOB_SEND_RATCHET_REFUSED);
                out.u8(u8::from(recover.is_some()));
                out.u16(recover.unwrap_or(0));
            }
        }
        out.0
    }

    pub fn decode(bytes: &[u8]) -> Result<Self, DecodeError> {
        let mut input = Reader { bytes, what: "job" };
        let seq = input.u64()?;
        let kind = match input.u8()? {
            JOB_SET_CALL_GROUP_ID => DaveJobKind::SetCallGroupId(input.u64()?),
            JOB_EARLY_KEY_PACKAGE => DaveJobKind::EarlyKeyPackage {
                protocol_version: input.u16()?,
            },
            JOB_MESSAGE => {
                let message = decode_inbound(&mut input)?;
                DaveJobKind::Message {
                    input: message,
                    roster: input.ids()?,
                }
            }
            JOB_SEND_RATCHET_REFUSED => {
                let refused_in_payload = input.flag()?;
                let transition_id = input.u16()?;
                if !refused_in_payload && transition_id != 0 {
                    return Err(DecodeError("job"));
                }
                DaveJobKind::SendRatchetRefused {
                    recover: refused_in_payload.then_some(transition_id),
                }
            }
            _ => return Err(DecodeError("job")),
        };
        input.finish()?;
        Ok(Self { seq, kind })
    }
}

fn encode_inbound(out: &mut Writer, input: &OwnedDaveInbound) {
    match input {
        OwnedDaveInbound::ExecuteTransition { transition_id } => {
            out.u8(INBOUND_EXECUTE);
            out.u16(*transition_id);
        }
        OwnedDaveInbound::PrepareEpoch {
            transition_id,
            epoch_id,
            protocol_version,
        } => {
            out.u8(INBOUND_PREPARE);
            out.u16(*transition_id);
            out.u64(*epoch_id);
            out.u16(*protocol_version);
        }
        OwnedDaveInbound::ExternalSenderPackage(bytes) => {
            out.u8(INBOUND_EXTERNAL_SENDER);
            out.bytes(bytes);
        }
        OwnedDaveInbound::Proposals(bytes) => {
            out.u8(INBOUND_PROPOSALS);
            out.bytes(bytes);
        }
        OwnedDaveInbound::AnnounceCommit {
            transition_id,
            commit,
        } => {
            out.u8(INBOUND_COMMIT);
            out.u16(*transition_id);
            out.bytes(commit);
        }
        OwnedDaveInbound::Welcome {
            transition_id,
            welcome,
        } => {
            out.u8(INBOUND_WELCOME);
            out.u16(*transition_id);
            out.bytes(welcome);
        }
    }
}

fn decode_inbound(input: &mut Reader<'_>) -> Result<OwnedDaveInbound, DecodeError> {
    Ok(match input.u8()? {
        INBOUND_EXECUTE => OwnedDaveInbound::ExecuteTransition {
            transition_id: input.u16()?,
        },
        INBOUND_PREPARE => OwnedDaveInbound::PrepareEpoch {
            transition_id: input.u16()?,
            epoch_id: input.u64()?,
            protocol_version: input.u16()?,
        },
        INBOUND_EXTERNAL_SENDER => {
            OwnedDaveInbound::ExternalSenderPackage(input.bytes(WEBSOCKET_FRAME_BYTES_MAX)?)
        }
        INBOUND_PROPOSALS => OwnedDaveInbound::Proposals(input.bytes(PROPOSALS_PAYLOAD_BYTES_MAX)?),
        INBOUND_COMMIT => OwnedDaveInbound::AnnounceCommit {
            transition_id: input.u16()?,
            commit: input.bytes(MLS_FRAME_BYTES_MAX)?,
        },
        INBOUND_WELCOME => OwnedDaveInbound::Welcome {
            transition_id: input.u16()?,
            welcome: input.bytes(MLS_FRAME_BYTES_MAX)?,
        },
        _ => return Err(DecodeError("job")),
    })
}

impl DaveEffects {
    #[must_use]
    pub fn encode(&self) -> Vec<u8> {
        let mut out = Writer(Vec::new());
        out.u64(self.seq);
        out.u8(u8::from(self.accepted));
        out.u64(self.entered);
        encode_snapshot(&mut out, &self.snapshot);
        out.count(self.updates.len());
        for update in &self.updates {
            match update {
                CipherUpdate::Retain(members) => {
                    out.u8(UPDATE_RETAIN);
                    out.ids(members);
                }
                CipherUpdate::Send(ratchet) => {
                    out.u8(UPDATE_SEND);
                    out.ratchet(ratchet);
                }
                CipherUpdate::Recv {
                    user_id,
                    transition_id,
                    ratchet,
                } => {
                    out.u8(UPDATE_RECV);
                    out.u64(*user_id);
                    out.u16(*transition_id);
                    out.ratchet(ratchet);
                }
            }
        }
        match &self.peer_keys {
            None => out.u8(0),
            Some(keys) => {
                out.u8(1);
                out.count(keys.len());
                for (user_id, key) in keys {
                    out.u64(*user_id);
                    out.bytes(key);
                }
            }
        }
        out.count(self.events.len());
        for event in &self.events {
            encode_event(&mut out, event);
        }
        out.0
    }

    pub fn decode(bytes: &[u8]) -> Result<Self, DecodeError> {
        let mut input = Reader {
            bytes,
            what: "effects",
        };
        let seq = input.u64()?;
        let accepted = input.flag()?;
        let entered = input.u64()?;
        let snapshot = decode_snapshot(&mut input)?;
        let update_count = input.count(UPDATES_MAX)?;
        let mut updates = Vec::with_capacity(update_count.min(input.bytes.len()));
        for _ in 0..update_count {
            updates.push(match input.u8()? {
                UPDATE_RETAIN => CipherUpdate::Retain(input.ids()?),
                UPDATE_SEND => CipherUpdate::Send(input.ratchet()?),
                UPDATE_RECV => CipherUpdate::Recv {
                    user_id: input.u64()?,
                    transition_id: input.u16()?,
                    ratchet: input.ratchet()?,
                },
                _ => return Err(DecodeError("effects")),
            });
        }
        let peer_keys = if input.flag()? {
            let count = input.count(MEMBERS_MAX)?;
            let mut keys = Vec::with_capacity(count.min(input.bytes.len()));
            for _ in 0..count {
                keys.push((input.u64()?, input.bytes(PUBLIC_KEY_BYTES_MAX)?));
            }
            Some(keys)
        } else {
            None
        };
        let event_count = input.count(EVENTS_MAX)?;
        let mut events = Vec::with_capacity(event_count);
        for _ in 0..event_count {
            events.push(decode_event(&mut input)?);
        }
        input.finish()?;
        Ok(Self {
            seq,
            accepted,
            entered,
            updates,
            peer_keys,
            events,
            snapshot,
        })
    }
}

fn encode_snapshot(out: &mut Writer, snapshot: &GroupSnapshot) {
    let mut flags = 0;
    if snapshot.keyed {
        flags |= SNAPSHOT_KEYED;
    }
    if snapshot.has_group {
        flags |= SNAPSHOT_HAS_GROUP;
    }
    if snapshot.entered_by.is_some() {
        flags |= SNAPSHOT_ENTERED_BY;
    }
    if snapshot.prepared.is_some() {
        flags |= SNAPSHOT_PREPARED;
    }
    out.u8(flags);
    out.u64(snapshot.epoch);
    out.u16(snapshot.protocol_version);
    out.u64(snapshot.epochs_entered);
    if let Some(entered) = snapshot.entered_by {
        out.u16(entered.transition_id);
        out.u64(entered.from_epoch);
    }
    if let Some((transition_id, epoch)) = snapshot.prepared {
        out.u16(transition_id);
        out.u64(epoch);
    }
}

fn decode_snapshot(input: &mut Reader<'_>) -> Result<GroupSnapshot, DecodeError> {
    let flags = input.u8()?;
    if flags & !(SNAPSHOT_KEYED | SNAPSHOT_HAS_GROUP | SNAPSHOT_ENTERED_BY | SNAPSHOT_PREPARED) != 0
    {
        return Err(DecodeError("effects"));
    }
    let epoch = input.u64()?;
    let protocol_version = input.u16()?;
    let epochs_entered = input.u64()?;
    let entered_by = if flags & SNAPSHOT_ENTERED_BY == 0 {
        None
    } else {
        Some(EnteredBy {
            transition_id: input.u16()?,
            from_epoch: input.u64()?,
        })
    };
    let prepared = if flags & SNAPSHOT_PREPARED == 0 {
        None
    } else {
        Some((input.u16()?, input.u64()?))
    };
    Ok(GroupSnapshot {
        keyed: flags & SNAPSHOT_KEYED != 0,
        has_group: flags & SNAPSHOT_HAS_GROUP != 0,
        epoch,
        protocol_version,
        epochs_entered,
        entered_by,
        prepared,
    })
}

fn encode_event(out: &mut Writer, event: &GroupEvent) {
    match event {
        GroupEvent::Outbound(DaveOutbound::KeyPackage(bytes)) => {
            out.u8(EVENT_KEY_PACKAGE);
            out.bytes(bytes);
        }
        GroupEvent::Outbound(DaveOutbound::CommitWelcome(bytes)) => {
            out.u8(EVENT_COMMIT_WELCOME);
            out.bytes(bytes);
        }
        GroupEvent::Outbound(DaveOutbound::TransitionReady { transition_id }) => {
            out.u8(EVENT_TRANSITION_READY);
            out.u16(*transition_id);
        }
        GroupEvent::Outbound(DaveOutbound::InvalidCommitWelcome { transition_id }) => {
            out.u8(EVENT_INVALID_COMMIT_WELCOME);
            out.u16(*transition_id);
        }
        GroupEvent::Keyed => out.u8(EVENT_KEYED),
        GroupEvent::Failed(reason) => {
            out.u8(EVENT_FAILED);
            out.u8(match reason {
                GroupFailure::BackendUnavailable => FAILURE_BACKEND_UNAVAILABLE,
                GroupFailure::MlsRejected => FAILURE_MLS_REJECTED,
                GroupFailure::Reset => FAILURE_RESET,
            });
        }
        GroupEvent::EpochAuthenticator(bytes) => {
            out.u8(EVENT_EPOCH_AUTHENTICATOR);
            out.bytes(bytes);
        }
        GroupEvent::MembersChanged => out.u8(EVENT_MEMBERS_CHANGED),
        GroupEvent::StreamPreviewSecret(secret) => {
            out.u8(EVENT_STREAM_PREVIEW_SECRET);
            out.u64(secret.epoch);
            out.bytes(&secret.secret);
            out.u8(u8::from(secret.members_added));
        }
    }
}

fn decode_event(input: &mut Reader<'_>) -> Result<GroupEvent, DecodeError> {
    Ok(match input.u8()? {
        EVENT_KEY_PACKAGE => GroupEvent::Outbound(DaveOutbound::KeyPackage(
            input.bytes(WEBSOCKET_FRAME_BYTES_MAX)?,
        )),
        EVENT_COMMIT_WELCOME => GroupEvent::Outbound(DaveOutbound::CommitWelcome(
            input.bytes(MLS_FRAME_BYTES_MAX)?,
        )),
        EVENT_TRANSITION_READY => GroupEvent::Outbound(DaveOutbound::TransitionReady {
            transition_id: input.u16()?,
        }),
        EVENT_INVALID_COMMIT_WELCOME => GroupEvent::Outbound(DaveOutbound::InvalidCommitWelcome {
            transition_id: input.u16()?,
        }),
        EVENT_KEYED => GroupEvent::Keyed,
        EVENT_FAILED => GroupEvent::Failed(match input.u8()? {
            FAILURE_BACKEND_UNAVAILABLE => GroupFailure::BackendUnavailable,
            FAILURE_MLS_REJECTED => GroupFailure::MlsRejected,
            FAILURE_RESET => GroupFailure::Reset,
            _ => return Err(DecodeError("effects")),
        }),
        EVENT_EPOCH_AUTHENTICATOR => {
            GroupEvent::EpochAuthenticator(input.bytes(AUTHENTICATOR_BYTES_MAX)?)
        }
        EVENT_MEMBERS_CHANGED => GroupEvent::MembersChanged,
        EVENT_STREAM_PREVIEW_SECRET => {
            let epoch = input.u64()?;
            let secret = Zeroizing::new(input.bytes(STREAM_PREVIEW_SECRET_BYTES)?);
            if secret.len() != STREAM_PREVIEW_SECRET_BYTES {
                return Err(DecodeError("effects"));
            }
            let members_added = match input.u8()? {
                0 => false,
                1 => true,
                _ => return Err(DecodeError("effects")),
            };
            GroupEvent::StreamPreviewSecret(StreamPreviewSecret {
                epoch,
                secret,
                members_added,
            })
        }
        _ => return Err(DecodeError("effects")),
    })
}
