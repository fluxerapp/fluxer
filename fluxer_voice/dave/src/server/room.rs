// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::{Arc, Mutex};

use fluxer_voice_protocol::link::snapshot::DaveGroupMirror;

use super::handover::{HandoverContext, HandoverKeyPair, SealTo, SealedExternalSender};
use super::mirror::{CallMirror, GroupMirror};
use super::peers::Roster;
use super::replica::{self, Replication, Role, StepOp, StepWire, roster_digest};
use super::state::{SharedSender, sender_id};
use super::{
    DaveFault, DaveGroup, DaveInput, DaveOutput, DaveResult, DaveRuntime, DaveTimer, Payload,
};

#[must_use]
#[derive(Debug, Default)]
pub struct Demotion {
    pub cancels: Vec<DaveOutput>,
    pub replication: Replication,
}

pub struct DaveRoom {
    call: DaveRuntime,
    role: Role,
    replicating: bool,
    step_seq: u64,
    replication: Replication,
}

impl DaveRoom {
    pub fn new(dave_group_id: &str, protocol_version: u16) -> DaveResult<Self> {
        Ok(Self::with(DaveRuntime::new(
            dave_group_id,
            protocol_version,
        )?))
    }

    fn with(call: DaveRuntime) -> Self {
        Self {
            call,
            role: Role::Sequencer,
            replicating: false,
            step_seq: 0,
            replication: Replication::default(),
        }
    }

    pub fn call(&self) -> &DaveRuntime {
        &self.call
    }

    pub fn group(&self) -> &DaveGroup {
        self.call.room()
    }

    pub fn role(&self) -> Role {
        self.role
    }

    pub fn step_seq(&self) -> u64 {
        self.step_seq
    }

    pub fn replicating(&self) -> bool {
        self.replicating
    }

    pub fn timer_armed(&self, timer: DaveTimer) -> bool {
        self.call.timer_armed(timer)
    }

    pub fn step(&mut self, input: DaveInput<'_>, roster: &Roster) -> DaveResult<Vec<DaveOutput>> {
        self.sequencer()?;
        if !self.replicating {
            let outputs = self.call.step(input, roster)?;
            self.step_seq += 1;
            return Ok(outputs);
        }
        self.call.begin_record();
        let outputs = self.call.step(input, roster);
        let signed = self.call.end_record();
        let outputs = outputs?;
        self.record(StepOp::of(&input), roster, signed);
        Ok(outputs)
    }

    pub fn close(&mut self) {
        self.call.close();
    }

    pub fn start_replication(&mut self) {
        self.replicating = true;
    }

    pub fn stop_replication(&mut self) {
        self.replicating = false;
        self.replication = Replication::default();
    }

    pub fn take_replication(&mut self) -> Replication {
        std::mem::take(&mut self.replication)
    }

    pub fn apply(&mut self, step: &[u8], roster: &Roster) -> DaveResult {
        if self.role != Role::Replica {
            return Err(DaveFault::NotReplica);
        }
        let step = StepWire::decode(step)?;
        if Some(step.seq) != self.step_seq.checked_add(1) {
            return Err(DaveFault::ReplicaGap);
        }
        if roster_digest(roster) != step.roster {
            return Err(DaveFault::ReplicaDiverged);
        }
        let tape = step.tape();
        self.call.replay(&step.op, tape, roster)?;
        self.step_seq = step.seq;
        Ok(())
    }

    pub fn promote(&mut self) -> Vec<DaveOutput> {
        if self.role == Role::Sequencer {
            return Vec::new();
        }
        self.role = Role::Sequencer;
        self.call.rearm()
    }

    pub fn demote(&mut self) -> Demotion {
        if self.role == Role::Replica {
            return Demotion::default();
        }
        self.role = Role::Replica;
        let replication = self.take_replication();
        self.stop_replication();
        Demotion {
            cancels: self.call.disarm(),
            replication,
        }
    }

    pub fn export(&self, schema: u16, seal: Option<SealTo<'_>>) -> DaveResult<DaveGroupMirror> {
        let sealed_sender = match seal {
            Some(to) => {
                let sender = self.call.room().require_sender()?;
                Some(SealedExternalSender::seal(&sender, to)?)
            }
            None => None,
        };
        let call = GroupMirror::export(
            &self.call,
            Some(CallMirror {
                step_seq: self.step_seq,
                sealed_sender,
            }),
        );
        Ok(DaveGroupMirror {
            protocol_version: call.protocol_version(),
            epoch: call.epoch(),
            mirror: call.encode(schema)?,
        })
    }

    pub fn import(
        mirror: &DaveGroupMirror,
        key: &HandoverKeyPair,
        context: HandoverContext<'_>,
    ) -> DaveResult<Self> {
        let (call, extras) = decode_mirror(mirror)?;
        let sealed = extras.sealed_sender.ok_or(DaveFault::HandoverRefused)?;
        let sender = key.open(&sealed, context)?;
        if sender.user_id() != sender_id(&call.group_id().to_string()) {
            return Err(DaveFault::HandoverRefused);
        }
        let package = Payload::from(
            sender
                .marshalled_package()
                .ok_or(DaveFault::ExternalSenderUnavailable)?,
        );
        let sender: SharedSender = Arc::new(Mutex::new(sender));
        let mut room = Self::with(call.import(sender, &package)?);
        room.role = Role::Replica;
        room.step_seq = extras.step_seq;
        Ok(room)
    }

    pub fn resync(&mut self, mirror: &DaveGroupMirror) -> DaveResult {
        if self.role != Role::Replica {
            return Err(DaveFault::NotReplica);
        }
        let sender = self
            .call
            .room()
            .sender
            .clone()
            .ok_or(DaveFault::ExternalSenderClosed)?;
        let package = self.call.room().package.clone();
        let (call, extras) = decode_mirror(mirror)?;
        if call.group_id() != self.call.room().group_id {
            return Err(DaveFault::InvalidGroupId);
        }
        let mut room = Self::with(call.import(sender, &package)?);
        room.role = Role::Replica;
        room.step_seq = extras.step_seq;
        *self = room;
        Ok(())
    }

    fn record(&mut self, op: StepOp, roster: &Roster, signed: Vec<replica::Signed>) {
        let seq = self.step_seq + 1;
        self.step_seq = seq;
        if !self.replicating {
            return;
        }
        let step = StepWire::new(seq, roster, op, signed);
        match step.encode() {
            Some(bytes) => self.replication.steps.push(bytes),
            None => self.replication.resync = true,
        }
    }

    fn sequencer(&self) -> DaveResult {
        match self.role {
            Role::Sequencer => Ok(()),
            Role::Replica => Err(DaveFault::NotSequencer),
        }
    }
}

fn decode_mirror(entry: &DaveGroupMirror) -> DaveResult<(GroupMirror, CallMirror)> {
    if entry.protocol_version == 0 {
        return Err(DaveFault::InvalidProtocolVersion);
    }
    let mut decoded = GroupMirror::decode(&entry.mirror)?;
    if decoded.protocol_version() != entry.protocol_version || decoded.epoch() != entry.epoch {
        return Err(DaveFault::MirrorInvalid);
    }
    let extras = decoded.take_call().ok_or(DaveFault::MirrorInvalid)?;
    Ok((decoded, extras))
}
