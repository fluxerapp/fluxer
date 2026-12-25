// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, VecDeque};
use std::time::Duration;

use serde::{Deserialize, Serialize};

use super::peers::{PeerView, Roster};
use super::replica::{Signed, StepOp, Tape};
use super::{
    DaveClose, DaveEffect, DaveFault, DaveFrame, DaveGroup, DaveResult, PeerKey, commit, early,
    key_package, membership, removal, replacement, transition,
};

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DaveTimer {
    Transition,
    Commit,
    Rotation,
    EarlyKeyPackages,
    Replacement,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DaveInput<'a> {
    MemberJoined { key: &'a str },
    MemberLeft { key: &'a str, peer: &'a PeerView },
    MemberReplaced { key: &'a str, peer: &'a PeerView },
    Drive { key: &'a str },
    KeyPackage { key: &'a str, key_package: &'a [u8] },
    EarlyKeyPackage { key: &'a str, key_package: &'a [u8] },
    CommitWelcome { key: &'a str, payload: &'a [u8] },
    TransitionReady { key: &'a str, transition_id: u16 },
    InvalidCommitWelcome { key: &'a str, transition_id: u16 },
    TimerExpired { timer: DaveTimer, generation: u64 },
    AnnounceReset { key: &'a str },
    HoldRounds,
    ReleaseRounds,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum DaveOutput {
    Deliver {
        to: PeerKey,
        frame: DaveFrame,
    },
    Close {
        to: PeerKey,
        close: DaveClose,
    },
    ArmTimer {
        timer: DaveTimer,
        generation: u64,
        after: Duration,
    },
    CancelTimer {
        timer: DaveTimer,
    },
    RoundStarted {
        proposals: usize,
    },
    Keyed {
        key: PeerKey,
    },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct ArmedTimer {
    pub generation: u64,
    pub transition_id: u16,
    pub after: Duration,
}

pub struct DaveRuntime {
    room: DaveGroup,
    timers: BTreeMap<DaveTimer, ArmedTimer>,
    next_generation: u64,
}

impl DaveRuntime {
    pub fn new(dave_group_id: &str, protocol_version: u16) -> DaveResult<Self> {
        Ok(Self {
            room: DaveGroup::new(dave_group_id, protocol_version)?,
            timers: BTreeMap::new(),
            next_generation: 0,
        })
    }

    pub(crate) fn from_parts(
        room: DaveGroup,
        timers: BTreeMap<DaveTimer, ArmedTimer>,
        next_generation: u64,
    ) -> DaveResult<Self> {
        if timers
            .values()
            .any(|armed| armed.generation == 0 || armed.generation > next_generation)
        {
            return Err(DaveFault::MirrorInvalid);
        }
        Ok(Self {
            room,
            timers,
            next_generation,
        })
    }

    pub(crate) fn timers(&self) -> &BTreeMap<DaveTimer, ArmedTimer> {
        &self.timers
    }

    pub(crate) fn next_generation(&self) -> u64 {
        self.next_generation
    }

    pub fn room(&self) -> &DaveGroup {
        &self.room
    }

    pub(crate) fn begin_record(&self) {
        *self.room.tape.borrow_mut() = Tape::Record(Vec::new());
    }

    pub(crate) fn end_record(&self) -> Vec<Signed> {
        match std::mem::take(&mut *self.room.tape.borrow_mut()) {
            Tape::Record(signed) => signed,
            Tape::Off | Tape::Replay(_) => Vec::new(),
        }
    }

    pub(crate) fn replay(
        &mut self,
        op: &StepOp,
        signed: VecDeque<Signed>,
        roster: &Roster,
    ) -> DaveResult {
        *self.room.tape.borrow_mut() = Tape::Replay(signed);
        let result = op.with_input(|input| self.step(input, roster));
        let rest = std::mem::take(&mut *self.room.tape.borrow_mut());
        result?;
        match rest {
            Tape::Replay(rest) if rest.is_empty() => Ok(()),
            _ => Err(DaveFault::ReplicaDiverged),
        }
    }

    pub(crate) fn rearm(&self) -> Vec<DaveOutput> {
        self.timers
            .iter()
            .map(|(timer, armed)| DaveOutput::ArmTimer {
                timer: *timer,
                generation: armed.generation,
                after: armed.after,
            })
            .collect()
    }

    pub(crate) fn disarm(&self) -> Vec<DaveOutput> {
        self.timers
            .keys()
            .map(|timer| DaveOutput::CancelTimer { timer: *timer })
            .collect()
    }

    pub fn timer_armed(&self, timer: DaveTimer) -> bool {
        self.timers.contains_key(&timer)
    }

    pub fn close(&mut self) -> Vec<DaveOutput> {
        let outputs = std::mem::take(&mut self.timers)
            .into_keys()
            .map(|timer| DaveOutput::CancelTimer { timer })
            .collect();
        self.room.close();
        outputs
    }

    pub fn step(&mut self, input: DaveInput<'_>, roster: &Roster) -> DaveResult<Vec<DaveOutput>> {
        let mut effects = Vec::new();
        let room = &mut self.room;
        match input {
            DaveInput::MemberJoined { key } => {
                membership::add_peer(key, roster, room, &mut effects)?;
                early::joined(key, room);
            }
            DaveInput::MemberLeft { key, peer } => {
                early::left(key, room);
                removal::remove_peer(key, peer, roster, room, &mut effects)?
            }
            DaveInput::MemberReplaced { key, peer } => {
                early::left(key, room);
                removal::replace_peer(key, peer, roster, room, &mut effects)?
            }
            DaveInput::Drive { key } => membership::drive(key, roster, room, &mut effects)?,
            DaveInput::KeyPackage { key, key_package } => {
                key_package::key_package(key, key_package, roster, room, &mut effects)?
            }
            DaveInput::EarlyKeyPackage { key, key_package } => {
                early::early_key_package(key, key_package, roster, room, &mut effects)?
            }
            DaveInput::CommitWelcome { key, payload } => {
                commit::commit_welcome_payload(key, payload, roster, room, &mut effects)?
            }
            DaveInput::TransitionReady { key, transition_id } => {
                transition::transition_ready(key, transition_id, room, roster, &mut effects)?
            }
            DaveInput::InvalidCommitWelcome { key, transition_id } => {
                removal::invalid_commit_welcome(key, transition_id, roster, room, &mut effects)?
            }
            DaveInput::TimerExpired { timer, generation } => {
                self.expire(timer, generation, roster, &mut effects)?
            }
            DaveInput::AnnounceReset { key } => {
                key_package::announce_reset(key, roster, room, &mut effects);
            }
            DaveInput::HoldRounds => room.rounds_held = true,
            DaveInput::ReleaseRounds => {
                if std::mem::replace(&mut room.rounds_held, false) {
                    early::drain(roster, room, &mut effects)?;
                    key_package::deliver_next_pending_key(room, roster, &mut effects)?;
                }
            }
        }
        early::drain(roster, &mut self.room, &mut effects)?;
        Ok(self.settle(effects))
    }

    fn expire(
        &mut self,
        timer: DaveTimer,
        generation: u64,
        roster: &Roster,
        effects: &mut Vec<DaveEffect>,
    ) -> DaveResult {
        let Some(armed) = self.timers.get(&timer).copied() else {
            return Ok(());
        };
        if armed.generation != generation {
            return Ok(());
        }
        self.timers.remove(&timer);
        let room = &mut self.room;
        match timer {
            DaveTimer::Transition => transition::expire(armed.transition_id, room, roster, effects),
            DaveTimer::Commit => {
                transition::expire_commit(armed.transition_id, room, roster, effects)
            }
            DaveTimer::Rotation => commit::rotate(room, roster, effects),
            DaveTimer::EarlyKeyPackages => {
                early::expire(room, effects);
                Ok(())
            }
            DaveTimer::Replacement => replacement::expire(room, roster, effects),
        }
    }

    fn settle(&mut self, effects: Vec<DaveEffect>) -> Vec<DaveOutput> {
        let mut outputs = Vec::with_capacity(effects.len());
        for effect in effects {
            let output = match effect {
                DaveEffect::Deliver { to, frame } => Some(DaveOutput::Deliver { to, frame }),
                DaveEffect::Close { to, close } => Some(DaveOutput::Close { to, close }),
                DaveEffect::ArmTransitionTimer {
                    transition_id,
                    after,
                } => Some(self.arm(DaveTimer::Transition, transition_id, after)),
                DaveEffect::ArmCommitTimer {
                    transition_id,
                    after,
                } => Some(self.arm(DaveTimer::Commit, transition_id, after)),
                DaveEffect::ArmRotationTimer { after } => {
                    Some(self.arm(DaveTimer::Rotation, 0, after))
                }
                DaveEffect::ArmEarlyKeyPackageTimer { after } => {
                    Some(self.arm(DaveTimer::EarlyKeyPackages, 0, after))
                }
                DaveEffect::ArmReplacementTimer { after } => {
                    Some(self.arm(DaveTimer::Replacement, 0, after))
                }
                DaveEffect::CancelTransitionTimer => self.cancel(DaveTimer::Transition),
                DaveEffect::CancelCommitTimer => self.cancel(DaveTimer::Commit),
                DaveEffect::CancelRotationTimer => self.cancel(DaveTimer::Rotation),
                DaveEffect::RoundStarted { proposals } => {
                    Some(DaveOutput::RoundStarted { proposals })
                }
                DaveEffect::Keyed { key } => Some(DaveOutput::Keyed { key }),
            };
            outputs.extend(output);
        }
        outputs
    }

    fn arm(&mut self, timer: DaveTimer, transition_id: u16, after: Duration) -> DaveOutput {
        self.next_generation += 1;
        let generation = self.next_generation;
        self.timers.insert(
            timer,
            ArmedTimer {
                generation,
                transition_id,
                after,
            },
        );
        DaveOutput::ArmTimer {
            timer,
            generation,
            after,
        }
    }

    fn cancel(&mut self, timer: DaveTimer) -> Option<DaveOutput> {
        self.timers
            .remove(&timer)
            .map(|_| DaveOutput::CancelTimer { timer })
    }
}
