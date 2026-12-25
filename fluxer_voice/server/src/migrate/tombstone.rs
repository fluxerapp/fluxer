// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::migrate::voice_move_tombstone_ms;
use fluxer_voice_protocol::migrate::wire::{Move, MovePhase, MoveReason, MoveTarget};

use fluxer_voice_protocol::signalling::VoiceCloseCode;

use crate::signalling::resume::RESUME_WINDOW;

pub const TOMBSTONE_LIFETIME: Duration =
    Duration::from_millis(voice_move_tombstone_ms(RESUME_WINDOW.as_millis() as u64));
pub const TOMBSTONES_MAX: usize = 65_536;

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Tombstone {
    pub move_id: Arc<str>,
    pub reason: MoveReason,
    pub target: MoveTarget,
    pub until: Instant,
}

#[derive(Debug, Eq, PartialEq)]
pub enum LateResume {
    Redirect {
        redirect: Move,
        close: VoiceCloseCode,
    },
    Rejoin {
        close: VoiceCloseCode,
    },
}

#[derive(Debug, Default)]
pub struct Tombstones {
    entries: BTreeMap<String, Tombstone>,
}

impl Tombstones {
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn bury(
        &mut self,
        conn: &str,
        move_id: Arc<str>,
        reason: MoveReason,
        target: MoveTarget,
        now: Instant,
    ) {
        self.sweep(now);
        if self.entries.len() >= TOMBSTONES_MAX && !self.entries.contains_key(conn) {
            let oldest = self
                .entries
                .iter()
                .min_by_key(|(_, tombstone)| tombstone.until)
                .map(|(conn, _)| conn.clone());
            if let Some(oldest) = oldest {
                self.entries.remove(&oldest);
            }
        }
        self.entries.insert(
            conn.to_owned(),
            Tombstone {
                move_id,
                reason,
                target,
                until: now + TOMBSTONE_LIFETIME,
            },
        );
    }

    pub fn exhume(&mut self, conn: &str) -> Option<Tombstone> {
        self.entries.remove(conn)
    }

    pub fn sweep(&mut self, now: Instant) -> usize {
        let before = self.entries.len();
        self.entries.retain(|_, tombstone| tombstone.until > now);
        before - self.entries.len()
    }

    pub fn next_expiry(&self) -> Option<Instant> {
        self.entries.values().map(|tombstone| tombstone.until).min()
    }

    pub fn resume(&mut self, conn: &str, negotiated: bool, now: Instant) -> Option<LateResume> {
        let tombstone = self.entries.get(conn)?;
        if tombstone.until <= now {
            self.entries.remove(conn);
            return None;
        }
        if !negotiated {
            return Some(LateResume::Rejoin {
                close: VoiceCloseCode::SessionNoLongerValid,
            });
        }
        let left = tombstone.until.saturating_duration_since(now).as_millis();
        Some(LateResume::Redirect {
            redirect: Move {
                move_id: tombstone.move_id.to_string(),
                phase: MovePhase::Redirect,
                target: Some(tombstone.target.clone()),
                deadline_ms: Some(u32::try_from(left).unwrap_or(u32::MAX).clamp(
                    1,
                    fluxer_voice_protocol::migrate::wire::VOICE_MOVE_DEADLINE_MS_MAX,
                )),
                reason: tombstone.reason,
            },
            close: VoiceCloseCode::VoiceSessionMoved,
        })
    }
}
