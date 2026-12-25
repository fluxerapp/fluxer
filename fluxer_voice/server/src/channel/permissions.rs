// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::stage::{StageFacts, StageRole};

use crate::auth::ConnectClaims;
use crate::channel::api::{ChannelEvent, MediaPermissions, RosterKey};
use crate::channel::attach::session_permissions;
use crate::channel::room::{MEDIA_MUTATION_DEADLINE, Room};
use crate::control::pending::ControlVersions;
use crate::qos::policy::Deny;
use crate::sfu::api::Request;
use crate::signalling::api::SessionMessage;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct MediaGrant {
    pub speak: bool,
    pub video: bool,
    pub stream: bool,
    pub subscribe: bool,
    pub mute: bool,
    pub deaf: bool,
    pub priority_speaker: bool,
    pub deny: Deny,
    pub stage_role: Option<StageRole>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct GrantUpdate {
    pub speak: Option<bool>,
    pub video: Option<bool>,
    pub stream: Option<bool>,
    pub subscribe: Option<bool>,
    pub mute: Option<bool>,
    pub deaf: Option<bool>,
    pub priority_speaker: Option<bool>,
    pub stage_role: Option<StageRole>,
}

impl GrantUpdate {
    pub fn overlay(self, newer: Self) -> Self {
        Self {
            speak: newer.speak.or(self.speak),
            video: newer.video.or(self.video),
            stream: newer.stream.or(self.stream),
            subscribe: newer.subscribe.or(self.subscribe),
            mute: newer.mute.or(self.mute),
            deaf: newer.deaf.or(self.deaf),
            priority_speaker: newer.priority_speaker.or(self.priority_speaker),
            stage_role: newer.stage_role.or(self.stage_role),
        }
    }

    pub fn without_subscribe(self) -> Self {
        Self {
            subscribe: None,
            ..self
        }
    }

    pub fn subscribe_only(self) -> Self {
        Self {
            subscribe: self.subscribe,
            ..Self::default()
        }
    }
}

impl MediaGrant {
    pub fn from_claims(claims: &ConnectClaims) -> Self {
        Self {
            speak: claims.grants.speak,
            video: claims.grants.video,
            stream: claims.grants.stream,
            subscribe: claims.grants.subscribe,
            mute: claims.mute,
            deaf: claims.deaf,
            priority_speaker: claims.grants.priority_speaker,
            deny: Deny::default(),
            stage_role: StageFacts::from_metadata(&claims.metadata, &claims.room)
                .ok()
                .filter(|facts| facts.is_stage())
                .map(StageFacts::role),
        }
    }

    pub fn permissions(self) -> MediaPermissions {
        let hearing = !self.deaf;
        let publishing = hearing && self.stage_role.is_none_or(StageRole::publishes);
        MediaPermissions {
            publish_mic: self.speak && !self.mute && publishing && !self.deny.mic(),
            publish_camera: self.video && publishing && !self.deny.camera(),
            publish_screen: self.stream && publishing && !self.deny.screen(),
            receive: self.subscribe && hearing,
        }
    }

    pub fn listed(self) -> bool {
        self.stage_role.is_none_or(StageRole::listed)
    }

    pub fn publish_deny(self) -> Deny {
        if self.stage_role.is_none_or(StageRole::publishes) {
            self.deny
        } else {
            Deny::new(Deny::ALL)
        }
    }

    pub fn soundshare(self) -> bool {
        self.permissions().publish_screen && !self.deny.screen_audio()
    }

    pub fn apply(self, update: GrantUpdate) -> Self {
        Self {
            speak: update.speak.unwrap_or(self.speak),
            video: update.video.unwrap_or(self.video),
            stream: update.stream.unwrap_or(self.stream),
            subscribe: update.subscribe.unwrap_or(self.subscribe),
            mute: update.mute.unwrap_or(self.mute),
            deaf: update.deaf.unwrap_or(self.deaf),
            priority_speaker: update.priority_speaker.unwrap_or(self.priority_speaker),
            deny: self.deny,
            stage_role: self
                .stage_role
                .map(|role| update.stage_role.unwrap_or(role)),
        }
    }
}

impl Room {
    pub(super) async fn update_participant(
        &mut self,
        user_id: u64,
        connection_id: Option<&str>,
        update: GrantUpdate,
        versions: ControlVersions,
    ) -> usize {
        let matches = |key: &RosterKey| {
            key.user_id == user_id
                && connection_id.is_none_or(|connection| connection == key.connection_id)
        };
        let mut matched = 0;
        if let Some(pending) = self
            .pending
            .as_mut()
            .filter(|pending| matches(&pending.entry.key))
        {
            matched += 1;
            if let Some(admitted) = pending.control.versions.admit(update, versions) {
                pending.entry.grant = pending.entry.grant.apply(admitted);
            }
        }
        let keys: Vec<RosterKey> = self.roster.keys().into_iter().filter(matches).collect();
        for key in keys {
            matched += 1;
            let Some(peer) = self.roster.get_mut(&key) else {
                continue;
            };
            let Some(admitted) = peer.control.versions.admit(update, versions) else {
                continue;
            };
            self.set_permissions(&key, admitted).await;
        }
        matched + self.span_update(matches, update, versions)
    }

    pub(super) async fn set_permissions(&mut self, key: &RosterKey, update: GrantUpdate) {
        self.set_grant(key, |grant| grant.apply(update)).await;
    }

    pub(super) async fn set_deny(&mut self, key: &RosterKey, deny: Deny) -> bool {
        let unchanged = self
            .roster
            .get(key)
            .is_none_or(|peer| peer.entry.grant.deny == deny);
        if unchanged {
            return false;
        }
        self.set_grant(key, |grant| MediaGrant { deny, ..grant })
            .await;
        true
    }

    async fn set_grant(&mut self, key: &RosterKey, change: impl FnOnce(MediaGrant) -> MediaGrant) {
        let generation = self.next_generation();
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let previous_grant = peer.entry.grant;
        let previous = previous_grant.permissions();
        peer.entry.grant = change(previous_grant);
        let restaged = (previous_grant.stage_role, peer.entry.grant.stage_role);
        let priority_revoked =
            previous_grant.priority_speaker && !peer.entry.grant.priority_speaker;
        peer.entry.permissions_generation = generation;
        let permissions = peer.entry.grant.permissions();
        let session_generation = peer.entry.generation;
        let dave_keyed = peer.dave_keyed;
        if let Some(session) = peer.session() {
            let _ =
                session.try_deliver(SessionMessage::Channel(ChannelEvent::PermissionsChanged {
                    key: key.clone(),
                    permissions,
                    permissions_generation: generation,
                }));
        }
        let request = Request::SetSessionPermissions {
            channel_id: self.channel_id,
            user_id: key.user_id,
            session_id: key.connection_id.clone(),
            session_generation,
            permissions_generation: generation,
            permissions: session_permissions(permissions, dave_keyed),
            dave_executed_at: None,
        };
        if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
            tracing::warn!(
                event = "voice_channel_permissions_media_refused",
                room = self.id.0.as_str(),
                code = code.as_str(),
                "voice channel permission update refused by media"
            );
        }
        self.roster.restage(key, restaged.0, restaged.1);
        self.stage_restaging(key, restaged.0, restaged.1);
        self.regate(key, previous, permissions).await;
        if priority_revoked {
            self.drop_priority(key).await;
        }
        if restaged.0 != restaged.1 {
            self.stage_role_changed(key, restaged.0, restaged.1).await;
        }
    }

    pub(super) fn dave_keyed(&mut self, key: &RosterKey, executed_at: Option<std::time::Instant>) {
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        if !peer.dave_keyed {
            peer.dave_keyed = true;
            self.dave_keyed_unsent.push((key.clone(), executed_at));
        }
    }

    pub(super) async fn flush_dave_keyed(&mut self) {
        for (key, executed_at) in std::mem::take(&mut self.dave_keyed_unsent) {
            let generation = self.next_generation();
            let Some(peer) = self.roster.get_mut(&key) else {
                continue;
            };
            assert!(peer.dave_keyed);
            peer.entry.permissions_generation = generation;
            let request = Request::SetSessionPermissions {
                channel_id: self.channel_id,
                user_id: key.user_id,
                session_id: key.connection_id.clone(),
                session_generation: peer.entry.generation,
                permissions_generation: generation,
                permissions: session_permissions(peer.entry.grant.permissions(), true),
                dave_executed_at: executed_at,
            };
            if let Err(code) = self.media(request, MEDIA_MUTATION_DEADLINE).await {
                tracing::warn!(
                    event = "voice_channel_dave_keyed_media_refused",
                    room = self.id.0.as_str(),
                    code = code.as_str(),
                    "voice channel keyed receive refused by media"
                );
            }
            if self.stage_hides(&key) {
                self.stage_mark_audience(&key).await;
            }
        }
    }
}
