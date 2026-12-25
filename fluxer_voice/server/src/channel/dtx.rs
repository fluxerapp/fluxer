// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::signalling::{VOICE_AUDIO_DTX_ENABLED_FIELD, VoiceOpcode};
use serde_json::json;

use crate::channel::api::RosterKey;
use crate::channel::room::Room;

impl Room {
    pub(super) fn audio_dtx_enabled(&self) -> bool {
        self.roster.without_audio_dtx() == 0
            && !self.roster.has_remote()
            && self.span.is_none()
            && !self.mode.is_stage()
    }

    pub(super) fn settle_audio_dtx(&mut self) {
        let enabled = self.audio_dtx_enabled();
        let changed = self.audio_dtx != Some(enabled);
        self.audio_dtx = Some(enabled);
        let waiting = std::mem::take(&mut self.roster.audio_dtx_joined);
        let candidates: Vec<RosterKey> = if changed {
            self.roster
                .peers()
                .filter(|peer| peer.audio_dtx)
                .map(|peer| peer.entry.key.clone())
                .collect()
        } else {
            waiting.into_iter().collect()
        };
        if changed {
            tracing::debug!(
                event = "voice_room_audio_dtx",
                room = self.id.0.as_str(),
                enabled,
                publishers = candidates.len(),
                "voice room audio dtx changed"
            );
        }
        for key in candidates {
            let Some(peer) = self.roster.get(&key) else {
                continue;
            };
            if peer.roster_pending {
                self.roster.audio_dtx_joined.insert(key);
                continue;
            }
            self.deliver_to(
                &key,
                VoiceOpcode::AudioDtx,
                json!({ VOICE_AUDIO_DTX_ENABLED_FIELD: enabled }),
            );
        }
    }
}
